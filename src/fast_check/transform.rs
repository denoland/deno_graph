// Copyright 2018-2024 the Deno authors. MIT license.

// for span methods, which actually make sense to use here in the transforms
#![allow(clippy::disallowed_methods)]
#![allow(clippy::disallowed_types)]

use std::collections::HashSet;
use std::sync::Arc;

use deno_ast::EmitOptions;
use deno_ast::JSStrExt;
use deno_ast::MediaType;
use deno_ast::ModuleSpecifier;
use deno_ast::SourceTextInfo;
use deno_ast::emit;
use deno_ast::oxc::allocator::Allocator;
use deno_ast::oxc::allocator::Box as OxcBox;
use deno_ast::oxc::allocator::CloneIn;
use deno_ast::oxc::allocator::Vec as OxcVec;
use deno_ast::oxc::ast::Comment;
use deno_ast::oxc::ast::CommentKind;
use deno_ast::oxc::ast::ast::*;
use deno_ast::oxc::ast::builder::AstBuilder;
use deno_ast::oxc::span::GetSpan;
use deno_ast::oxc::span::Ident;
use deno_ast::oxc::span::SPAN;
use deno_ast::oxc::span::Span;
use deno_ast::oxc::str::JSStr;
use indexmap::IndexMap;

use crate::ModuleGraph;
use crate::WorkspaceMember;
use crate::analysis::ModuleInfo;
use crate::ast::ParserModuleAnalyzer;
use crate::symbols::EsModuleInfo;
use crate::symbols::ExportDeclRef;
use crate::symbols::Symbol;
use crate::symbols::SymbolNodeRef;

use super::FastCheckDiagnostic;
use super::FastCheckDiagnosticRange;
use super::helpers::DeclMutabilityKind;
use super::helpers::ReturnStatementAnalysis;
use super::helpers::TSKeywordKind;
use super::helpers::analyze_return_stmts_in_function_body;
use super::helpers::any_type_ann;
use super::helpers::is_global_ident;
use super::helpers::is_void_type;
use super::helpers::maybe_lit_to_ts_type;
use super::helpers::object_freeze_call_arg;
use super::helpers::tpl_to_ts_type;
use super::helpers::ts_keyword_type;
use super::helpers::type_ann;
use super::range_finder::ModulePublicRanges;
use super::transform_dts::FastCheckDtsDiagnostic;
use super::transform_dts::FastCheckDtsTransformer;
use crate::symbols::helpers::ToId;
use crate::symbols::helpers::export_all_specifier_span;

/// Comments management for fast check transforms.
/// In OXC, comments are stored as `Vec<Comment>` in `Program.comments`.
pub struct CommentsMut<'a> {
  comments: OxcVec<'a, Comment>,
}

impl<'a> CommentsMut<'a> {
  pub fn new(
    allocator: &'a Allocator,
    comments: &[Comment],
    source_text: &str,
  ) -> Self {
    let mut filtered = OxcVec::new_in(&allocator);
    for c in comments {
      // Match the swc-based deno_graph: only keep JSDoc block comments and
      // `@ts-*` line comments. Everything else (notably `@deno-types`
      // pragmas) is dropped, otherwise it leaks into the fast check output
      // and can change how the emitted module resolves types (e.g. pulling
      // in a second `@types/react` instance and breaking assignability).
      let content_span = c.content_span();
      let text =
        &source_text[content_span.start as usize..content_span.end as usize];
      let keep = match c.kind {
        CommentKind::Line => text.trim_start().starts_with("@ts-"),
        CommentKind::SingleLineBlock | CommentKind::MultiLineBlock => {
          text.starts_with('*')
        }
        CommentKind::HtmlOpen | CommentKind::HtmlClose => false,
      };
      if keep {
        filtered.push(c.clone_in_with_semantic_ids(allocator));
      }
    }
    Self { comments: filtered }
  }

  pub fn remove_leading(&mut self, span: Span) {
    // Remove comments attached to the given span start position
    self.comments.retain(|c| c.attached_to != span.start);
  }

  /// Re-anchor `@ts-ignore` / `@ts-expect-error` line comments that sit in an
  /// interior position (e.g. inside a function's parameter list) to the start
  /// of their enclosing top-level statement.
  ///
  /// `oxc_codegen` only emits comments at statement/declaration boundaries, so
  /// an error-suppression directive written mid-signature would otherwise be
  /// dropped and the error it was suppressing would resurface. The fast check
  /// emit collapses signatures onto a single line, so hoisting the directive to
  /// a leading comment of the statement still suppresses the same error.
  pub fn reanchor_interior_ts_directives(
    &mut self,
    body: &[Statement<'a>],
    param_spans: &[Span],
    source_text: &str,
  ) {
    for c in self.comments.iter_mut() {
      if c.kind != CommentKind::Line {
        continue;
      }
      let content_span = c.content_span();
      let text = source_text
        [content_span.start as usize..content_span.end as usize]
        .trim_start();
      if !text.starts_with("@ts-ignore")
        && !text.starts_with("@ts-expect-error")
      {
        continue;
      }
      // Only hoist directives that sit inside a function/method parameter
      // list. `oxc_codegen` doesn't emit comments on parameters, and the
      // emitted signature is collapsed onto a single line, so re-anchoring
      // the directive to the enclosing top-level statement keeps it
      // suppressing the same error. Directives elsewhere (e.g. on a class
      // member spanning its own line) can't be safely hoisted this way, so
      // they're left untouched.
      if !param_spans
        .iter()
        .any(|p| c.span.start >= p.start && c.span.end <= p.end)
      {
        continue;
      }
      for stmt in body {
        let span = stmt.span();
        if c.span.start > span.start && c.span.end <= span.end {
          c.attached_to = span.start;
          break;
        }
      }
    }
  }

  pub fn into_comments(self) -> OxcVec<'a, Comment> {
    self.comments
  }
}

/// Collects the spans of every function/method parameter list in the program.
/// Used to detect `@ts-*` directives written inside a signature, which
/// `oxc_codegen` would otherwise drop (it doesn't emit comments on parameters).
fn collect_formal_parameter_spans(program: &Program<'_>) -> Vec<Span> {
  use deno_ast::oxc::ast::ast::FormalParameters;
  use deno_ast::oxc::ast_visit::Visit;
  use deno_ast::oxc::ast_visit::walk;

  struct ParamSpanCollector {
    spans: Vec<Span>,
  }

  impl<'a> Visit<'a> for ParamSpanCollector {
    fn visit_formal_parameters(&mut self, params: &FormalParameters<'a>) {
      self.spans.push(params.span);
      walk::walk_formal_parameters(self, params);
    }
  }

  let mut collector = ParamSpanCollector { spans: Vec::new() };
  collector.visit_program(program);
  collector.spans
}

#[derive(Debug, Clone)]
pub struct FastCheckDtsModule {
  pub program_text: String,
  pub diagnostics: Vec<FastCheckDtsDiagnostic>,
}

#[derive(Debug)]
pub struct FastCheckModule {
  pub module_info: Arc<ModuleInfo>,
  pub text: Arc<str>,
  pub source_map: Arc<str>,
  pub dts: Option<FastCheckDtsModule>,
}

pub struct TransformOptions<'a> {
  pub workspace_members: &'a [WorkspaceMember],
  pub should_error_on_first_diagnostic: bool,
  pub dts: bool,
}

pub fn transform(
  graph: &ModuleGraph,
  es_module_info: &EsModuleInfo,
  public_ranges: &ModulePublicRanges,
  options: &TransformOptions,
) -> Result<FastCheckModule, Vec<FastCheckDiagnostic>> {
  let allocator = Allocator::default();
  let mut transformer = FastCheckTransformer::new(
    &allocator,
    graph,
    es_module_info,
    public_ranges,
    options.should_error_on_first_diagnostic,
  );
  let program = transformer.transform()?;
  if !transformer.diagnostics.is_empty() {
    return Err(transformer.diagnostics);
  }
  let specifier = es_module_info.specifier();
  let source_text = es_module_info.source_text();
  let text_info = es_module_info.source_text_info();

  let module_info = ParserModuleAnalyzer::module_info_from_program(
    es_module_info.media_type(),
    &program,
    text_info,
    source_text,
  );

  // now emit
  let emitted_source = emit(
    &program,
    source_text,
    specifier.as_str(),
    &EmitOptions {
      remove_comments: false,
      source_map: deno_ast::SourceMapOption::Separate,
      source_map_base: None,
      source_map_file: None,
      inline_sources: false,
      ascii_only: false,
    },
  )
  .map_err(|e| {
    vec![FastCheckDiagnostic::Emit {
      specifier: specifier.clone(),
      inner: Arc::new(e),
    }]
  })?;
  let emitted_text = emitted_source.text;

  let dts = if options.dts {
    let mut dts_transformer = FastCheckDtsTransformer::new(
      &allocator,
      text_info,
      public_ranges,
      specifier,
      es_module_info.scoping(),
    );

    let dts_program = dts_transformer.transform(program);

    let dts_emitted = emit(
      &dts_program,
      source_text,
      specifier.as_str(),
      &EmitOptions {
        remove_comments: false,
        source_map: deno_ast::SourceMapOption::None,
        source_map_base: None,
        source_map_file: None,
        inline_sources: false,
        ascii_only: false,
      },
    )
    .map_err(|e| {
      vec![FastCheckDiagnostic::Emit {
        specifier: specifier.clone(),
        inner: Arc::new(e),
      }]
    })?;

    Some(FastCheckDtsModule {
      program_text: dts_emitted.text,
      diagnostics: dts_transformer.diagnostics,
    })
  } else {
    None
  };

  Ok(FastCheckModule {
    module_info: module_info.into(),
    text: emitted_text.into(),
    dts,
    source_map: emitted_source.source_map.unwrap().into(),
  })
}

enum TransformItemResult {
  /// Retain the item as is.
  Retain,
  /// Remove the item.
  Remove,
}

impl TransformItemResult {
  fn from_retain(retain: bool) -> Self {
    if retain { Self::Retain } else { Self::Remove }
  }
}

/// OXC equivalent of SWC's Id type: (name, scope_id)
type Id = (String, usize);

struct FastCheckTransformer<'a> {
  allocator: &'a Allocator,
  graph: &'a ModuleGraph,
  specifier: &'a ModuleSpecifier,
  es_module_info: &'a EsModuleInfo<'a>,
  public_ranges: &'a ModulePublicRanges,
  media_type: MediaType,
  text_info: SourceTextInfo,
  should_error_on_first_diagnostic: bool,
  diagnostics: Vec<FastCheckDiagnostic>,
  expando_namespaces: IndexMap<Id, Vec<VariableDeclarator<'a>>>,
}

impl<'a> FastCheckTransformer<'a> {
  pub fn new(
    allocator: &'a Allocator,
    graph: &'a ModuleGraph,
    es_module_info: &'a EsModuleInfo<'a>,
    public_ranges: &'a ModulePublicRanges,
    should_error_on_first_diagnostic: bool,
  ) -> Self {
    Self {
      allocator,
      graph,
      specifier: es_module_info.specifier(),
      es_module_info,
      public_ranges,
      media_type: es_module_info.media_type(),
      text_info: es_module_info.source_text_info().clone(),
      should_error_on_first_diagnostic,
      diagnostics: Default::default(),
      expando_namespaces: Default::default(),
    }
  }

  pub fn transform(&mut self) -> Result<Program<'a>, Vec<FastCheckDiagnostic>> {
    let is_ambient = self.media_type.is_declaration();
    // Preserve semantic symbol/reference ids so `to_id` can resolve expando
    // object references against the analyzer's symbol table.
    let mut program = self
      .es_module_info
      .program()
      .clone_in_with_semantic_ids(self.allocator);
    let mut comments = CommentsMut::new(
      self.allocator,
      &program.comments,
      self.es_module_info.source_text(),
    );

    let body =
      std::mem::replace(&mut program.body, OxcVec::new_in(&self.allocator));
    let body_vec: Vec<Statement<'a>> = body.into_iter().collect();
    let new_body =
      self.transform_module_body(body_vec, &mut comments, is_ambient)?;
    program.body = OxcVec::from_iter_in(new_body, &self.allocator);
    let param_spans =
      collect_formal_parameter_spans(self.es_module_info.program());
    comments.reanchor_interior_ts_directives(
      &program.body,
      &param_spans,
      self.es_module_info.source_text(),
    );
    program.comments = comments.into_comments();
    Ok(program)
  }

  fn transform_module_body(
    &mut self,
    body: Vec<Statement<'a>>,
    comments: &mut CommentsMut<'a>,
    is_ambient: bool,
  ) -> Result<Vec<Statement<'a>>, Vec<FastCheckDiagnostic>> {
    let parent_expando_namespaces =
      std::mem::take(&mut self.expando_namespaces);
    let mut final_body = Vec::with_capacity(body.len());
    for mut item in body {
      let result = self.transform_item(&mut item, comments, is_ambient)?;
      match result {
        TransformItemResult::Retain => final_body.push(item),
        TransformItemResult::Remove => {
          comments.remove_leading(item.span());
        }
      }
    }

    // Add accumulated namespaces
    final_body.reserve(self.expando_namespaces.len());
    for (id, var_decls) in
      std::mem::take(&mut self.expando_namespaces).drain(..)
    {
      let swc_id = (id.0.clone(), id.1);
      let symbol = self.es_module_info.symbol_from_swc(&swc_id).unwrap();
      for decl in &var_decls {
        self.check_expando_property_diagnostics(decl, &id, symbol)?;
      }

      // typescript requires the export keyword to match the other
      // declarations so only add an export keyword if the other
      // decls have one and also we don't want to export something
      // that's not exported
      let has_export_keyword = symbol.decls().iter().any(|d| {
        d.maybe_node()
          .map(|n| n.has_export_keyword())
          .unwrap_or(false)
      });

      let mut decls_vec =
        OxcVec::with_capacity_in(var_decls.len(), &self.allocator);
      for d in var_decls {
        decls_vec.push(d);
      }

      let var_decl_inner = OxcBox::new_in(
        VariableDeclaration::new(
          SPAN,
          VariableDeclarationKind::Var,
          decls_vec,
          false,
          &AstBuilder::new(self.allocator),
        ),
        &self.allocator,
      );

      let export_named = Statement::new_export_declaration(
        SPAN,
        Declaration::VariableDeclaration(var_decl_inner),
        &AstBuilder::new(self.allocator),
      );

      let module_body = {
        let mut body = OxcVec::with_capacity_in(1, &self.allocator);
        body.push(export_named);
        body
      };

      let ts_module = TSNamespaceDeclaration::new(
        SPAN,
        BindingIdentifier::new(
          SPAN,
          Ident::from(self.allocator.alloc_str(&id.0)),
          &AstBuilder::new(self.allocator),
        ),
        TSNamespaceDeclarationBody::TSModuleBlock(OxcBox::new_in(
          TSModuleBlock::new(
            SPAN,
            OxcVec::new_in(&self.allocator),
            module_body,
            &AstBuilder::new(self.allocator),
          ),
          &self.allocator,
        )),
        TSNamespaceDeclarationKind::Namespace,
        false,
        &AstBuilder::new(self.allocator),
      );

      let ts_module_box = OxcBox::new_in(ts_module, &self.allocator);

      final_body.push(if has_export_keyword {
        Statement::new_export_declaration(
          SPAN,
          Declaration::TSNamespaceDeclaration(ts_module_box),
          &AstBuilder::new(self.allocator),
        )
      } else {
        Statement::TSNamespaceDeclaration(ts_module_box)
      });
    }

    self.expando_namespaces = parent_expando_namespaces;

    Ok(final_body)
  }

  fn check_expando_property_diagnostics(
    &mut self,
    decl: &VariableDeclarator<'a>,
    parent_id: &Id,
    parent_symbol: &Symbol,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    // In OXC we don't have the same visitor infrastructure, so we do a simpler check.
    // Walk the init expression looking for identifier references that match exports
    // of the parent symbol.
    if let Some(init) = &decl.init {
      let mut diagnostics: IndexMap<String, Span> = Default::default();
      collect_ident_refs_in_expr(init, &mut |name: &str, span: Span| {
        if parent_symbol.export(name).is_some() {
          diagnostics.insert(name.to_string(), span);
        }
      });
      for (reference_name, span) in diagnostics {
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedExpandoProperty {
            object_name: parent_id.0.to_string(),
            reference_name,
            range: self.source_range_to_range(span),
          },
        )?;
      }
    }
    Ok(())
  }

  fn transform_module_specifier(&mut self, src: &mut StringLiteral<'a>) {
    // only do this for relative specifiers (specifiers to specifiers within the package)
    // a specifier containing lone surrogates can't resolve to anything
    let Some(specifier) = src.value.as_str() else {
      return;
    };
    if !specifier.starts_with('.') {
      return;
    }
    let Some(resolved_specifier) =
      self
        .graph
        .resolve_dependency(specifier, self.specifier, true)
    else {
      return;
    };
    if let Some(relative) = self.specifier.make_relative(resolved_specifier) {
      if !relative.starts_with("../") {
        src.value =
          JSStr::from(self.allocator.alloc_str(&format!("./{}", relative)));
      } else {
        src.value = JSStr::from(self.allocator.alloc_str(&relative));
      }
      // the raw text no longer matches the value
      src.raw = None;
    }
  }

  fn transform_item(
    &mut self,
    item: &mut Statement<'a>,
    comments: &mut CommentsMut<'a>,
    is_ambient: bool,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    match item {
      Statement::ImportDeclaration(n) => {
        let n = n.as_mut();
        if let Some(specifiers) = &mut n.specifiers {
          specifiers.retain(|s| self.public_ranges.contains(&s.span()));
          let retain = !specifiers.is_empty();
          if retain {
            self.transform_module_specifier(&mut n.source);
          }
          Ok(TransformItemResult::from_retain(retain))
        } else {
          // Side-effect import (no specifiers), keep if in public ranges
          Ok(TransformItemResult::from_retain(
            self.public_ranges.contains(&n.span),
          ))
        }
      }
      Statement::ExportDeclaration(n) => {
        let n = n.as_mut();
        let export_decl_span = n.span;
        self.transform_decl_stmt(
          &mut n.declaration,
          comments,
          Some(export_decl_span),
          is_ambient,
        )
      }
      Statement::ExportNamedDeclaration(n) => {
        // `export { a, b }`
        n.specifiers
          .retain(|s| self.public_ranges.contains(&s.span()));
        Ok(TransformItemResult::from_retain(!n.specifiers.is_empty()))
      }
      Statement::ExportFromDeclaration(n) => {
        // `export { a, b } from "./mod.ts"`
        let n = n.as_mut();
        n.specifiers
          .retain(|s| self.public_ranges.contains(&s.span()));
        let retain = !n.specifiers.is_empty();
        if retain {
          self.transform_module_specifier(&mut n.source);
        }
        Ok(TransformItemResult::from_retain(retain))
      }
      Statement::ExportAllDeclaration(n) => {
        let n = n.as_mut();
        let retain = self.public_ranges.contains(&export_all_specifier_span(
          n,
          self.es_module_info.source_text(),
        ));
        if retain {
          self.transform_module_specifier(&mut n.source);
        }
        Ok(TransformItemResult::from_retain(retain))
      }
      Statement::ExportDefaultDeclaration(n) => {
        let n = n.as_mut();
        if !self.public_ranges.contains(&n.span) {
          return Ok(TransformItemResult::Remove);
        }

        let node_span = n.span;
        match &mut n.declaration {
          ExportDefaultDeclarationKind::FunctionDeclaration(func) => {
            let ident_span = func.id.as_ref().map(|i| i.span);
            self.transform_fn(
              func,
              ident_span,
              FunctionKind::DeclarationLike,
              self.public_ranges.is_impl_with_overloads(&node_span),
              is_ambient,
            )?;
            Ok(TransformItemResult::Retain)
          }
          ExportDefaultDeclarationKind::ClassDeclaration(class) => {
            self.transform_class(
              class, comments, /* has declare keyword */ false,
            )?;
            Ok(TransformItemResult::Retain)
          }
          ExportDefaultDeclarationKind::TSInterfaceDeclaration(_) => {
            Ok(TransformItemResult::Retain)
          }
          _ => {
            // Expression variant - corresponds to old ExportDefaultExpr
            if let Some(expr) = n.declaration.as_expression_mut() {
              if self.maybe_transform_expr_if_leavable(expr, None)?
                || is_expr_ident_or_member_idents(expr)
              {
                Ok(TransformItemResult::Retain)
              } else {
                self.mark_diagnostic(
                  FastCheckDiagnostic::UnsupportedDefaultExportExpr {
                    range: self.source_range_to_range(node_span),
                  },
                )?;
                Ok(TransformItemResult::Remove)
              }
            } else {
              Ok(TransformItemResult::Retain)
            }
          }
        }
      }
      Statement::TSExportAssignment(n) => {
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedTsExportAssignment {
            range: self.source_range_to_range(n.span),
          },
        )?;
        Ok(TransformItemResult::Remove)
      }
      Statement::TSNamespaceExportDeclaration(n) => {
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedTsNamespaceExport {
            range: self.source_range_to_range(n.span),
          },
        )?;
        Ok(TransformItemResult::Remove)
      }
      Statement::TSImportEqualsDeclaration(n) => {
        let n_span = n.span;
        match &n.module_reference {
          TSModuleReference::IdentifierReference(_)
          | TSModuleReference::QualifiedName(_) => {
            let retain = self.public_ranges.contains(&n_span);
            Ok(TransformItemResult::from_retain(retain))
          }
          TSModuleReference::ExternalModuleReference(_) => {
            self.mark_diagnostic(FastCheckDiagnostic::UnsupportedRequire {
              range: self.source_range_to_range(n_span),
            })?;
            Ok(TransformItemResult::Remove)
          }
        }
      }
      // Declaration statements (not exported)
      Statement::ClassDeclaration(n) => {
        let n_span = n.span;
        self.transform_decl_class(n, comments, None, is_ambient, n_span)
      }
      Statement::FunctionDeclaration(n) => {
        let n_span = n.span;
        self.transform_decl_fn(n, None, is_ambient, n_span)
      }
      Statement::VariableDeclaration(n) => {
        let n_span = n.span;
        if matches!(
          n.kind,
          VariableDeclarationKind::Using | VariableDeclarationKind::AwaitUsing
        ) {
          if self.public_ranges.contains(&n_span)
            || n
              .declarations
              .iter()
              .any(|d| self.public_ranges.contains(&d.span))
          {
            self.mark_diagnostic(FastCheckDiagnostic::UnsupportedUsing {
              range: self.source_range_to_range(
                n.declarations.first().map(|d| d.span).unwrap_or(n_span),
              ),
            })?;
          }
          return Ok(TransformItemResult::Remove);
        }
        let is_declare = n.declare;
        self.transform_var(n.as_mut(), is_ambient || is_declare, n_span)
      }
      Statement::TSInterfaceDeclaration(n) => Ok(
        TransformItemResult::from_retain(self.public_ranges.contains(&n.span)),
      ),
      Statement::TSTypeAliasDeclaration(n) => Ok(
        TransformItemResult::from_retain(self.public_ranges.contains(&n.span)),
      ),
      Statement::TSEnumDeclaration(n) => Ok(TransformItemResult::from_retain(
        self.public_ranges.contains(&n.span),
      )),
      Statement::TSNamespaceDeclaration(n) => {
        let n_span = n.span;
        self.transform_ts_module(n.as_mut(), &n_span, comments, is_ambient)
      }
      Statement::TSExternalModuleDeclaration(n) => {
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedAmbientModule {
            range: self.source_range_to_range(n.id.span),
          },
        )?;
        Ok(TransformItemResult::Remove)
      }
      Statement::TSGlobalDeclaration(n) => {
        self.mark_diagnostic(FastCheckDiagnostic::UnsupportedGlobalModule {
          range: self.source_range_to_range(n.span),
        })?;
        Ok(TransformItemResult::Remove)
      }
      Statement::ExpressionStatement(n) => match &mut n.expression {
        Expression::AssignmentExpression(assign_expr) => {
          self.transform_assign_expr(assign_expr.as_mut())
        }
        _ => Ok(TransformItemResult::Remove),
      },
      Statement::BlockStatement(_)
      | Statement::EmptyStatement(_)
      | Statement::DebuggerStatement(_)
      | Statement::WithStatement(_)
      | Statement::ReturnStatement(_)
      | Statement::LabeledStatement(_)
      | Statement::BreakStatement(_)
      | Statement::ContinueStatement(_)
      | Statement::IfStatement(_)
      | Statement::SwitchStatement(_)
      | Statement::ThrowStatement(_)
      | Statement::TryStatement(_)
      | Statement::WhileStatement(_)
      | Statement::DoWhileStatement(_)
      | Statement::ForStatement(_)
      | Statement::ForInStatement(_)
      | Statement::ForOfStatement(_) => Ok(TransformItemResult::Remove),
    }
  }

  /// Handle declaration statements that appear inside ExportNamedDeclaration
  fn transform_decl_stmt(
    &mut self,
    decl: &mut Declaration<'a>,
    comments: &mut CommentsMut<'a>,
    parent_span: Option<Span>,
    is_ambient: bool,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    let public_span = parent_span.unwrap_or_else(|| GetSpan::span(decl));
    match decl {
      Declaration::ClassDeclaration(n) => self.transform_decl_class(
        n,
        comments,
        parent_span,
        is_ambient,
        public_span,
      ),
      Declaration::FunctionDeclaration(n) => {
        self.transform_decl_fn(n, parent_span, is_ambient, public_span)
      }
      Declaration::VariableDeclaration(n) => {
        if matches!(
          n.kind,
          VariableDeclarationKind::Using | VariableDeclarationKind::AwaitUsing
        ) {
          if self.public_ranges.contains(&public_span)
            || n
              .declarations
              .iter()
              .any(|d| self.public_ranges.contains(&d.span))
          {
            self.mark_diagnostic(FastCheckDiagnostic::UnsupportedUsing {
              range: self.source_range_to_range(
                n.declarations
                  .first()
                  .map(|d| d.span)
                  .unwrap_or(public_span),
              ),
            })?;
          }
          return Ok(TransformItemResult::Remove);
        }
        let is_declare = n.declare;
        self.transform_var(n.as_mut(), is_ambient || is_declare, public_span)
      }
      Declaration::TSInterfaceDeclaration(_) => {
        Ok(TransformItemResult::from_retain(
          self.public_ranges.contains(&public_span),
        ))
      }
      Declaration::TSTypeAliasDeclaration(_) => {
        Ok(TransformItemResult::from_retain(
          self.public_ranges.contains(&public_span),
        ))
      }
      Declaration::TSEnumDeclaration(_) => {
        Ok(TransformItemResult::from_retain(
          self.public_ranges.contains(&public_span),
        ))
      }
      Declaration::TSNamespaceDeclaration(n) => {
        let is_declare = n.declare;
        self.transform_ts_module(
          n.as_mut(),
          &public_span,
          comments,
          is_ambient || is_declare,
        )
      }
      Declaration::TSExternalModuleDeclaration(n) => {
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedAmbientModule {
            range: self.source_range_to_range(n.id.span),
          },
        )?;
        Ok(TransformItemResult::Remove)
      }
      Declaration::TSGlobalDeclaration(_) => {
        self.mark_diagnostic(FastCheckDiagnostic::UnsupportedGlobalModule {
          range: self.source_range_to_range(public_span),
        })?;
        Ok(TransformItemResult::Remove)
      }
      Declaration::TSImportEqualsDeclaration(n) => {
        // `export import X = A.B`
        match &n.module_reference {
          TSModuleReference::IdentifierReference(_)
          | TSModuleReference::QualifiedName(_) => {
            Ok(TransformItemResult::from_retain(
              self.public_ranges.contains(&public_span),
            ))
          }
          TSModuleReference::ExternalModuleReference(_) => {
            self.mark_diagnostic(FastCheckDiagnostic::UnsupportedRequire {
              range: self.source_range_to_range(public_span),
            })?;
            Ok(TransformItemResult::Remove)
          }
        }
      }
    }
  }

  fn transform_decl_class(
    &mut self,
    n: &mut Class<'a>,
    comments: &mut CommentsMut<'a>,
    _parent_span: Option<Span>,
    is_ambient: bool,
    public_span: Span,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    if !self.public_ranges.contains(&public_span) {
      return Ok(TransformItemResult::Remove);
    }
    self.transform_class(n, comments, is_ambient || n.declare)?;
    Ok(TransformItemResult::Retain)
  }

  fn transform_decl_fn(
    &mut self,
    n: &mut Function<'a>,
    _parent_span: Option<Span>,
    is_ambient: bool,
    public_span: Span,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    if !self.public_ranges.contains(&public_span) {
      return Ok(TransformItemResult::Remove);
    }

    let is_overload = self.public_ranges.is_impl_with_overloads(&public_span);
    let ident_span = n.id.as_ref().map(|i| i.span);
    self.transform_fn(
      n,
      ident_span,
      FunctionKind::DeclarationLike,
      is_overload,
      is_ambient,
    )?;
    Ok(TransformItemResult::Retain)
  }

  fn transform_class(
    &mut self,
    n: &mut Class<'a>,
    comments: &mut CommentsMut<'a>,
    is_ambient: bool,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    if is_ambient {
      // ignore private computed members
      n.body
        .body
        .retain(|m| !is_ts_private_computed_class_element(m));
      return Ok(());
    }

    let mut members: Vec<ClassElement<'a>> =
      Vec::with_capacity(n.body.body.len());
    let mut had_private = false;
    if let Some(heritage) = &n.heritage
      && !is_expr_ident_or_member_idents(&heritage.expression)
    {
      let super_span = heritage.expression.span();
      self.mark_diagnostic(FastCheckDiagnostic::UnsupportedSuperClassExpr {
        range: self.source_range_to_range(super_span),
      })?;
    }
    let mut insert_members: Vec<ClassElement<'a>> = Vec::new();
    let mut had_private_constructor = false;
    let mut seen_ts_private_methods = HashSet::new();
    for mut member in
      std::mem::replace(&mut n.body.body, OxcVec::new_in(&self.allocator))
        .into_iter()
    {
      had_private = had_private
        || matches!(
          &member,
          ClassElement::PropertyDefinition(p) if p.key.is_private_identifier()
        )
        || matches!(
          &member,
          ClassElement::MethodDefinition(m) if m.key.is_private_identifier()
        )
        || matches!(
          &member,
          ClassElement::AccessorProperty(a) if a.key.is_private_identifier()
        );

      let mut retain = !is_ts_private_computed_class_element(&member);
      if retain {
        // do some extra checks to see whether it should be removed
        if let ClassElement::MethodDefinition(method) = &member {
          if method.kind == MethodDefinitionKind::Constructor {
            if method.accessibility == Some(TSAccessibility::Private) {
              if had_private_constructor {
                retain = false;
              } else if is_ambient || method.value.body.is_some() {
                had_private_constructor = true;
              } else {
                retain = false;
              }
            }
          } else if method.accessibility == Some(TSAccessibility::Private) {
            let key = property_key_to_string(&method.key);
            retain = match key {
              Some(key) => seen_ts_private_methods.insert(key),
              None => false,
            };
          }
        }
      }

      if retain {
        retain = self.transform_class_member(
          &mut member,
          &mut insert_members,
          is_ambient,
        )?;
      }

      if retain {
        // Decorators are runtime-only and aren't part of the fast check type
        // surface; drop them (and their now-unused imports) like swc does.
        match &mut member {
          ClassElement::MethodDefinition(m) => {
            m.decorators = OxcVec::new_in(&self.allocator);
            for param in m.value.params.items.iter_mut() {
              param.decorators = OxcVec::new_in(&self.allocator);
            }
          }
          ClassElement::PropertyDefinition(p) => {
            p.decorators = OxcVec::new_in(&self.allocator);
          }
          ClassElement::AccessorProperty(a) => {
            a.decorators = OxcVec::new_in(&self.allocator);
          }
          _ => {}
        }
        members.push(member);
      } else {
        comments.remove_leading(member.span());
      }
    }

    if had_private {
      // Insert a `#private!: unknown;` property definition
      insert_members.insert(
        0,
        ClassElement::PropertyDefinition(OxcBox::new_in(
          PropertyDefinition::new(
            SPAN,
            PropertyDefinitionType::PropertyDefinition,
            OxcVec::new_in(&self.allocator),
            PropertyKey::PrivateIdentifier(OxcBox::new_in(
              PrivateIdentifier::new(
                SPAN,
                Ident::from(self.allocator.alloc_str("private")),
                &AstBuilder::new(self.allocator),
              ),
              &self.allocator,
            )),
            Some(type_ann(
              self.allocator,
              ts_keyword_type(self.allocator, TSKeywordKind::Unknown),
            )),
            None,
            false,
            false,
            false,
            false,
            true,
            false,
            None,
            &AstBuilder::new(self.allocator),
          ),
          &self.allocator,
        )),
      );
    }

    let mut final_body = OxcVec::with_capacity_in(
      insert_members.len() + members.len(),
      &self.allocator,
    );
    for m in insert_members {
      final_body.push(m);
    }
    for m in members {
      final_body.push(m);
    }
    n.body.body = final_body;
    n.decorators = OxcVec::new_in(&self.allocator);
    Ok(())
  }

  fn transform_class_member(
    &mut self,
    member: &mut ClassElement<'a>,
    insert_members: &mut Vec<ClassElement<'a>>,
    is_ambient: bool,
  ) -> Result<bool, Vec<FastCheckDiagnostic>> {
    match member {
      ClassElement::MethodDefinition(n) => {
        if n.kind == MethodDefinitionKind::Constructor {
          return self.transform_constructor(
            n.as_mut(),
            insert_members,
            is_ambient,
          );
        }

        if n.key.is_private_identifier() {
          // `#`-private members are not part of the public API; they're
          // collapsed into a single `#private` declaration, so drop this one.
          return Ok(false);
        }

        if n.accessibility == Some(TSAccessibility::Private) {
          // Convert private method to private property definition
          *member = ClassElement::PropertyDefinition(OxcBox::new_in(
            PropertyDefinition::new(
              SPAN,
              PropertyDefinitionType::PropertyDefinition,
              OxcVec::new_in(&self.allocator),
              n.key.clone_in_with_semantic_ids(self.allocator),
              Some(any_type_ann(self.allocator)),
              None,
              n.r#static,
              true,
              false,
              n.optional,
              false,
              false,
              Some(TSAccessibility::Private),
              &AstBuilder::new(self.allocator),
            ),
            &self.allocator,
          ));
          return Ok(true);
        }
        let is_overload = self.public_ranges.is_impl_with_overloads(&n.span);
        let key_span = n.key.span();
        let method_kind = n.kind;
        self.transform_fn(
          &mut n.value,
          Some(key_span),
          match method_kind {
            MethodDefinitionKind::Method => FunctionKind::DeclarationLike,
            MethodDefinitionKind::Get => FunctionKind::Getter,
            MethodDefinitionKind::Set => FunctionKind::Setter,
            MethodDefinitionKind::Constructor => unreachable!(),
          },
          is_overload,
          is_ambient,
        )?;
        Ok(true)
      }
      ClassElement::PropertyDefinition(n) => {
        if n.key.is_private_identifier() {
          // `#`-private members are not part of the public API; they're
          // collapsed into a single `#private` declaration, so drop this one.
          return Ok(false);
        }
        if n.accessibility == Some(TSAccessibility::Private) {
          n.type_annotation = Some(any_type_ann(self.allocator));
          n.declare = true;
          n.definite = false;
          n.r#override = false;
          n.value = None;
          n.decorators.clear();
          return Ok(true);
        }
        if n.type_annotation.is_none() {
          let inferred_type = n.value.as_ref().and_then(|e| {
            self.maybe_infer_type_from_expr(
              e,
              match n.readonly {
                true => DeclMutabilityKind::Const,
                false => DeclMutabilityKind::Mutable,
              },
            )
          });
          match inferred_type {
            Some(t) => {
              n.type_annotation = Some(type_ann(self.allocator, t));
              n.value = None;
            }
            None => {
              let key_span = n.key.span();
              let is_value_leavable = match n.value.as_mut() {
                Some(init) => {
                  self.maybe_transform_expr_if_leavable(init, Some(key_span))?
                }
                None => false,
              };
              if !is_value_leavable {
                self.mark_diagnostic(
                  FastCheckDiagnostic::MissingExplicitType {
                    range: self.source_range_to_range(key_span),
                  },
                )?;
              }
            }
          }
        } else {
          n.value = None;
        }
        n.declare = n.value.is_none();
        n.definite = false;
        n.r#override = n.value.is_some() && n.r#override;
        n.decorators = OxcVec::new_in(&self.allocator);
        Ok(true)
      }
      ClassElement::AccessorProperty(n) => {
        if n.key.is_private_identifier() {
          return Ok(false);
        }
        let type_annotation = if n.accessibility
          == Some(TSAccessibility::Private)
        {
          any_type_ann(self.allocator)
        } else {
          match n.type_annotation.as_ref() {
            Some(ta) => ta.clone_in_with_semantic_ids(self.allocator),
            None => {
              let inferred_type = n.value.as_ref().and_then(|e| {
                self.maybe_infer_type_from_expr(e, DeclMutabilityKind::Mutable)
              });
              match inferred_type {
                Some(t) => type_ann(self.allocator, t),
                None => {
                  let key_span = n.key.span();
                  self.mark_diagnostic(
                    FastCheckDiagnostic::MissingExplicitType {
                      range: self.source_range_to_range(key_span),
                    },
                  )?;
                  any_type_ann(self.allocator)
                }
              }
            }
          }
        };
        // Convert accessor to property definition
        *member = ClassElement::PropertyDefinition(OxcBox::new_in(
          PropertyDefinition::new(
            n.span,
            PropertyDefinitionType::PropertyDefinition,
            OxcVec::new_in(&self.allocator),
            n.key.clone_in_with_semantic_ids(self.allocator),
            Some(type_annotation),
            None,
            n.r#static,
            true,
            false,
            false,
            false,
            false,
            n.accessibility,
            &AstBuilder::new(self.allocator),
          ),
          &self.allocator,
        ));
        Ok(true)
      }
      ClassElement::TSIndexSignature(_) => {
        // ok, as-is
        Ok(true)
      }
      ClassElement::StaticBlock(_) => Ok(false),
    }
  }

  fn transform_constructor(
    &mut self,
    n: &mut MethodDefinition<'a>,
    insert_members: &mut Vec<ClassElement<'a>>,
    _is_ambient: bool,
  ) -> Result<bool, Vec<FastCheckDiagnostic>> {
    if let Some(body) = &mut n.value.body {
      body.statements.retain_mut(|stmt| match stmt {
        Statement::ExpressionStatement(e) => match &mut e.expression {
          Expression::CallExpression(c) => {
            if !matches!(&c.callee, Expression::Super(_)) {
              return false;
            }
            for arg in c.arguments.iter_mut() {
              match arg {
                Argument::SpreadElement(spread) => {
                  spread.argument = paren_expr(
                    self.allocator,
                    array_as_never_array_expr(self.allocator),
                  );
                }
                _ => {
                  *arg = Argument::from(obj_as_never_expr(self.allocator));
                }
              }
            }
            true
          }
          _ => false,
        },
        _ => false,
      });
    }

    // Handle parameter properties (TSParamProp equivalent)
    // In OXC, FormalParameter has an `accessibility` field for parameter properties
    {
      let params = &mut n.value.params;
      for param in params.items.iter_mut() {
        if param.accessibility.is_some() {
          // This is a parameter property
          let is_optional = param.optional;
          let key = match &param.pattern {
            BindingPattern::BindingIdentifier(ident) => {
              PropertyKey::StaticIdentifier(OxcBox::new_in(
                IdentifierName::new(
                  ident.span,
                  ident.name,
                  &AstBuilder::new(self.allocator),
                ),
                &self.allocator,
              ))
            }
            BindingPattern::AssignmentPattern(assign) => match &assign.left {
              BindingPattern::BindingIdentifier(ident) => {
                PropertyKey::StaticIdentifier(OxcBox::new_in(
                  IdentifierName::new(
                    ident.span,
                    ident.name,
                    &AstBuilder::new(self.allocator),
                  ),
                  &self.allocator,
                ))
              }
              _ => {
                let left_span = assign.left.span();
                self.mark_diagnostic(
                  FastCheckDiagnostic::UnsupportedDestructuring {
                    range: self.source_range_to_range(left_span),
                  },
                )?;
                return Ok(false);
              }
            },
            _ => {
              let pat_span = param.pattern.span();
              self.mark_diagnostic(
                FastCheckDiagnostic::UnsupportedDestructuring {
                  range: self.source_range_to_range(pat_span),
                },
              )?;
              return Ok(false);
            }
          };

          let type_annotation =
            if param.accessibility == Some(TSAccessibility::Private) {
              Some(any_type_ann(self.allocator))
            } else {
              match &param.pattern {
                BindingPattern::BindingIdentifier(_) => {
                  let explicit = param
                    .type_annotation
                    .clone_in_with_semantic_ids(self.allocator);
                  // A parameter property with a default (`public r = 0`) stores
                  // the default in `param.initializer`. Infer the field type
                  // from it so the hoisted property isn't implicitly `any`.
                  explicit.or_else(|| {
                    param.initializer.as_ref().and_then(|init| {
                      self
                        .maybe_infer_type_from_expr(
                          init,
                          match param.readonly {
                            true => DeclMutabilityKind::Const,
                            false => DeclMutabilityKind::Mutable,
                          },
                        )
                        .map(|t| type_ann(self.allocator, t))
                    })
                  })
                }
                BindingPattern::AssignmentPattern(assign) => {
                  let explicit = param
                    .type_annotation
                    .clone_in_with_semantic_ids(self.allocator);
                  explicit.or_else(|| {
                    self
                      .maybe_infer_type_from_expr(
                        &assign.right,
                        match param.readonly {
                          true => DeclMutabilityKind::Const,
                          false => DeclMutabilityKind::Mutable,
                        },
                      )
                      .map(|t| type_ann(self.allocator, t))
                  })
                }
                _ => None,
              }
            };

          insert_members.push(ClassElement::PropertyDefinition(
            OxcBox::new_in(
              PropertyDefinition::new(
                SPAN,
                PropertyDefinitionType::PropertyDefinition,
                OxcVec::new_in(&self.allocator),
                key,
                type_annotation,
                None,
                false,
                true,
                false,
                is_optional,
                false,
                param.readonly,
                match param.accessibility {
                  Some(TSAccessibility::Public) => None,
                  other => other,
                },
                &AstBuilder::new(self.allocator),
              ),
              &self.allocator,
            ),
          ));

          // Convert parameter property to regular parameter
          param.accessibility = None;
          param.readonly = false;
          param.r#override = false;
        }
      }

      if n.accessibility == Some(TSAccessibility::Private) {
        n.value.params.as_mut().items = OxcVec::new_in(&self.allocator);
        n.value.params.as_mut().rest = None;
        return Ok(true);
      }

      let is_overload = self.public_ranges.is_impl_with_overloads(&n.span);
      if is_overload {
        let params = n.value.params.as_mut();
        let items_len = params.items.len();
        let has_rest = params.rest.is_some();
        let mut new_items =
          OxcVec::with_capacity_in(items_len, &self.allocator);
        for (i, _param) in params.items.iter().enumerate() {
          new_items.push(FormalParameter::new(
            SPAN,
            OxcVec::new_in(&self.allocator),
            BindingPattern::BindingIdentifier(OxcBox::new_in(
              BindingIdentifier::new(
                SPAN,
                Ident::from(self.allocator.alloc_str(&format!("param{}", i))),
                &AstBuilder::new(self.allocator),
              ),
              &self.allocator,
            )),
            Some(any_type_ann(self.allocator)),
            None,
            true,
            None,
            false,
            false,
            &AstBuilder::new(self.allocator),
          ));
        }
        params.items = new_items;
        if has_rest {
          let rest_idx = items_len;
          params.rest = Some(OxcBox::new_in(
            FormalParameterRest::new(
              SPAN,
              OxcVec::new_in(&self.allocator),
              BindingRestElement::new(
                SPAN,
                BindingPattern::BindingIdentifier(OxcBox::new_in(
                  BindingIdentifier::new(
                    SPAN,
                    Ident::from(
                      self.allocator.alloc_str(&format!("param{}", rest_idx)),
                    ),
                    &AstBuilder::new(self.allocator),
                  ),
                  &self.allocator,
                )),
                &AstBuilder::new(self.allocator),
              ),
              Some(any_type_ann(self.allocator)),
              &AstBuilder::new(self.allocator),
            ),
            &self.allocator,
          ));
        }
      }

      let params = n.value.params.as_mut();
      let optional_start_index = ParamsOptionalStartIndex::build(params);
      for (i, param) in params.items.iter_mut().enumerate() {
        self.handle_param_pattern(
          param,
          optional_start_index.is_optional_at_index(i),
        )?;
        param.decorators = OxcVec::new_in(&self.allocator);
      }
      empty_rest_param_pattern(self.allocator, params);
    }

    Ok(true)
  }

  fn transform_fn(
    &mut self,
    n: &mut Function<'a>,
    parent_id_span: Option<Span>,
    function_kind: FunctionKind,
    is_overload: bool,
    is_ambient: bool,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    if is_ambient {
      return Ok(()); // no need to do anything
    }
    if is_overload {
      {
        let params = n.params.as_mut();
        let items_len = params.items.len();
        let has_rest = params.rest.is_some();
        let mut new_items =
          OxcVec::with_capacity_in(items_len, &self.allocator);
        for (i, _param) in params.items.iter().enumerate() {
          new_items.push(FormalParameter::new(
            SPAN,
            OxcVec::new_in(&self.allocator),
            BindingPattern::BindingIdentifier(OxcBox::new_in(
              BindingIdentifier::new(
                SPAN,
                Ident::from(self.allocator.alloc_str(&format!("param{}", i))),
                &AstBuilder::new(self.allocator),
              ),
              &self.allocator,
            )),
            Some(any_type_ann(self.allocator)),
            None,
            true,
            None,
            false,
            false,
            &AstBuilder::new(self.allocator),
          ));
        }
        params.items = new_items;
        if has_rest {
          let rest_idx = items_len;
          params.rest = Some(OxcBox::new_in(
            FormalParameterRest::new(
              SPAN,
              OxcVec::new_in(&self.allocator),
              BindingRestElement::new(
                SPAN,
                BindingPattern::BindingIdentifier(OxcBox::new_in(
                  BindingIdentifier::new(
                    SPAN,
                    Ident::from(
                      self.allocator.alloc_str(&format!("param{}", rest_idx)),
                    ),
                    &AstBuilder::new(self.allocator),
                  ),
                  &self.allocator,
                )),
                &AstBuilder::new(self.allocator),
              ),
              Some(any_type_ann(self.allocator)),
              &AstBuilder::new(self.allocator),
            ),
            &self.allocator,
          ));
        }
      }
      n.return_type = Some(any_type_ann(self.allocator));
    }

    let missing_return_type = match function_kind {
      FunctionKind::DeclarationLike
      | FunctionKind::ExpressionLike
      | FunctionKind::Getter => n.return_type.is_none(),
      FunctionKind::Setter => {
        // Having a return type is actually invalid for a setter, but TypeScript
        // already catches that so we don't have to emit a diagnostic for it
        // here.
        false
      }
    };

    if missing_return_type {
      let span = parent_id_span.unwrap_or(n.span);
      if n.generator {
        self.mark_diagnostic(
          FastCheckDiagnostic::MissingExplicitReturnType {
            range: self.source_range_to_range(span),
            is_definitely_void_or_never: false,
            is_async: n.r#async,
          },
        )?;
      } else if let Some(body) = &mut n.body {
        self.transform_function_body_block_stmt(
          span,
          &mut n.return_type,
          body,
          function_kind,
          n.r#async,
        )?;
      }
    }

    if let Some(body) = &mut n.body {
      body.statements.clear();

      // push a return stmt to suppress type errors, if the function is not a
      // void function
      let return_expr = n.return_type.as_ref().and_then(|t| {
        replacement_return_value(self.allocator, &t.type_annotation)
      });
      if let Some(return_expr) = return_expr {
        body
          .statements
          .push(Statement::ReturnStatement(OxcBox::new_in(
            ReturnStatement::new(
              SPAN,
              Some(return_expr),
              &AstBuilder::new(self.allocator),
            ),
            &self.allocator,
          )));
      }
    }

    {
      let params = n.params.as_mut();
      let optional_start_index = ParamsOptionalStartIndex::build(params);
      for (i, param) in params.items.iter_mut().enumerate() {
        self.handle_param_pattern(
          param,
          optional_start_index.is_optional_at_index(i),
        )?;
        param.decorators = OxcVec::new_in(&self.allocator);
      }
      empty_rest_param_pattern(self.allocator, params);
    }

    n.r#async = false;
    n.generator = false;

    Ok(())
  }

  fn transform_arrow(
    &mut self,
    n: &mut ArrowFunctionExpression<'a>,
    parent_id_span: Option<Span>,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    let span = parent_id_span.unwrap_or(n.span);

    if n.return_type.is_none() {
      // arrow functions can not be generators, let's ignore

      match &mut n.body {
        ArrowFunctionBody::FunctionBody(body) => {
          // Arrow with block body
          self.transform_function_body_block_stmt(
            span,
            &mut n.return_type,
            body,
            FunctionKind::ExpressionLike,
            n.r#async,
          )?;
        }
        body => {
          // Arrow with expression body
          let expr = body.as_expression_mut().unwrap();
          let inferred_type =
            self.maybe_infer_type_from_expr(expr, DeclMutabilityKind::Mutable);
          match inferred_type {
            Some(t) => {
              let mut return_type_inner = t;
              if n.r#async {
                return_type_inner =
                  self.promise_wrap_type_owned(return_type_inner);
              }
              n.return_type = Some(type_ann(self.allocator, return_type_inner));
            }
            None => {
              let is_expr_leavable =
                self.maybe_transform_expr_if_leavable(expr, None)?;
              if !is_expr_leavable {
                self.mark_diagnostic(
                  FastCheckDiagnostic::MissingExplicitReturnType {
                    range: self.source_range_to_range(span),
                    is_definitely_void_or_never: false,
                    is_async: n.r#async,
                  },
                )?;
              }
            }
          }
        }
      }
    }

    if let Some(t) = &n.return_type {
      // there is an explicit return type, so we can clear the body
      let return_expr =
        replacement_return_value(self.allocator, &t.type_annotation);
      match return_expr {
        Some(e) => {
          // the body is replaced with the placeholder expression, so a block
          // body becomes a concise expression body
          n.body = ArrowFunctionBody::from(paren_expr(self.allocator, e));
        }
        None => {
          n.body = ArrowFunctionBody::FunctionBody(OxcBox::new_in(
            FunctionBody::new(
              SPAN,
              OxcVec::new_in(&self.allocator),
              OxcVec::new_in(&self.allocator),
              &AstBuilder::new(self.allocator),
            ),
            &self.allocator,
          ));
        }
      }

      // Only reset is_async if there is an explicit return type
      n.r#async = false;
    }

    {
      let params = n.params.as_mut();
      let optional_start_index = ParamsOptionalStartIndex::build(params);
      for (i, param) in params.items.iter_mut().enumerate() {
        self.handle_param_pattern(
          param,
          optional_start_index.is_optional_at_index(i),
        )?;
      }
      empty_rest_param_pattern(self.allocator, params);
    }

    Ok(())
  }

  fn transform_function_body_block_stmt(
    &mut self,
    span: Span,
    return_type: &mut Option<OxcBox<'a, TSTypeAnnotation<'a>>>,
    body: &mut FunctionBody<'a>,
    function_kind: FunctionKind,
    is_async: bool,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    let analysis = analyze_return_stmts_in_function_body(body);
    match (analysis, function_kind) {
      (_, FunctionKind::Setter) => unreachable!(),
      (ReturnStatementAnalysis::None, FunctionKind::DeclarationLike)
      | (ReturnStatementAnalysis::Void, FunctionKind::DeclarationLike)
      | (ReturnStatementAnalysis::Void, FunctionKind::ExpressionLike) => {
        *return_type = Some(type_ann(
          self.allocator,
          void_or_promise_void(self.allocator, is_async),
        ));
      }
      (ReturnStatementAnalysis::None, FunctionKind::ExpressionLike) => {
        self.mark_diagnostic(
          FastCheckDiagnostic::MissingExplicitReturnType {
            range: self.source_range_to_range(span),
            is_definitely_void_or_never: true,
            is_async,
          },
        )?;
      }
      (ReturnStatementAnalysis::Single, _) => {
        // TODO: infer return type based on return type
        self.mark_diagnostic(
          FastCheckDiagnostic::MissingExplicitReturnType {
            range: self.source_range_to_range(span),
            is_definitely_void_or_never: false,
            is_async,
          },
        )?;
      }
      (ReturnStatementAnalysis::None, FunctionKind::Getter)
      | (ReturnStatementAnalysis::Void, FunctionKind::Getter)
      | (ReturnStatementAnalysis::Multiple, _) => {
        self.mark_diagnostic(
          FastCheckDiagnostic::MissingExplicitReturnType {
            range: self.source_range_to_range(span),
            is_definitely_void_or_never: false,
            is_async,
          },
        )?;
      }
    }

    Ok(())
  }

  fn handle_param_pattern(
    &mut self,
    param: &mut FormalParameter<'a>,
    is_optional: bool,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    match &param.pattern {
      BindingPattern::BindingIdentifier(_ident) => {
        if param.type_annotation.is_none() {
          if let Some(initializer) = &param.initializer {
            // Try to infer type from the default value (e.g. `param = 2` → `param?: number`)
            let inferred_type = self.maybe_infer_type_from_expr(
              initializer,
              DeclMutabilityKind::Mutable,
            );
            match inferred_type {
              Some(t) => {
                let ta = type_ann(self.allocator, t);
                if !is_optional {
                  let inner_type = ta
                    .type_annotation
                    .clone_in_with_semantic_ids(self.allocator);
                  let union_type = TSType::TSUnionType(OxcBox::new_in(
                    TSUnionType::new(
                      SPAN,
                      {
                        let mut types =
                          OxcVec::with_capacity_in(2, &self.allocator);
                        types.push(inner_type);
                        types.push(TSType::TSUndefinedKeyword(OxcBox::new_in(
                          TSUndefinedKeyword::new(
                            SPAN,
                            &AstBuilder::new(self.allocator),
                          ),
                          &self.allocator,
                        )));
                        types
                      },
                      &AstBuilder::new(self.allocator),
                    ),
                    &self.allocator,
                  ));
                  param.type_annotation =
                    Some(type_ann(self.allocator, union_type));
                  param.optional = false;
                } else {
                  param.type_annotation = Some(ta);
                  param.optional = true;
                }
                param.initializer = None;
              }
              None => {
                let pat_span = param.pattern.span();
                let is_expr_leavable = self.maybe_transform_expr_if_leavable(
                  param.initializer.as_mut().unwrap(),
                  Some(pat_span),
                )?;
                if !is_expr_leavable {
                  self.mark_diagnostic(
                    FastCheckDiagnostic::MissingExplicitType {
                      range: self.source_range_to_range(pat_span),
                    },
                  )?;
                }
              }
            }
          } else {
            let pat_span = param.pattern.span();
            self.mark_diagnostic(FastCheckDiagnostic::MissingExplicitType {
              range: self.source_range_to_range(pat_span),
            })?;
          }
        } else if param.initializer.is_some() {
          // Typed parameter with a default value (e.g. `p: T = expr`). The
          // default is runtime-only, so drop it. If the parameter can be
          // trailing-optional, mark it optional; otherwise widen its type to
          // include `undefined`.
          param.initializer = None;
          if is_optional {
            param.optional = true;
          } else if let Some(ta) = param.type_annotation.take() {
            let inner_type = ta
              .type_annotation
              .clone_in_with_semantic_ids(self.allocator);
            let union_type = TSType::TSUnionType(OxcBox::new_in(
              TSUnionType::new(
                SPAN,
                {
                  let mut types = OxcVec::with_capacity_in(2, &self.allocator);
                  types.push(inner_type);
                  types.push(TSType::TSUndefinedKeyword(OxcBox::new_in(
                    TSUndefinedKeyword::new(
                      SPAN,
                      &AstBuilder::new(self.allocator),
                    ),
                    &self.allocator,
                  )));
                  types
                },
                &AstBuilder::new(self.allocator),
              ),
              &self.allocator,
            ));
            param.type_annotation = Some(type_ann(self.allocator, union_type));
          }
        }
      }
      BindingPattern::AssignmentPattern(_) => {
        self.handle_param_assignment_pattern(param, is_optional)?;
      }
      BindingPattern::ArrayPattern(_) => {
        self.handle_destructured_param_default(
          param,
          array_as_never_expr(self.allocator),
        )?;
        if let BindingPattern::ArrayPattern(p) = &mut param.pattern {
          p.elements = OxcVec::new_in(&self.allocator);
          p.rest = None;
        }
      }
      BindingPattern::ObjectPattern(_) => {
        self.handle_destructured_param_default(
          param,
          obj_as_never_expr(self.allocator),
        )?;
        if let BindingPattern::ObjectPattern(p) = &mut param.pattern {
          p.properties = OxcVec::new_in(&self.allocator);
          p.rest = None;
        }
      }
    }
    Ok(())
  }

  /// Handles the default value of a destructured (array/object) parameter. A
  /// leavable default is kept; a non-leavable one is replaced with the given
  /// `never` placeholder when the parameter is typed (so the param stays
  /// optional without referencing pruned bindings), otherwise an explicit type
  /// is required.
  fn handle_destructured_param_default(
    &mut self,
    param: &mut FormalParameter<'a>,
    never_placeholder: Expression<'a>,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    if param.type_annotation.is_some() {
      // Typed destructured param: the default is runtime-only. Replace it
      // unconditionally with a `never` placeholder (matching swc), so the
      // param stays optional without referencing pruned bindings.
      if param.initializer.is_some() {
        param.initializer =
          Some(OxcBox::new_in(never_placeholder, &self.allocator));
      }
    } else {
      // Untyped destructured param: a leavable default lets us avoid an
      // explicit type; otherwise the type can't be inferred.
      let is_init_leavable = match param.initializer.as_mut() {
        Some(init) => self.maybe_transform_expr_if_leavable(init, None)?,
        None => false,
      };
      if !is_init_leavable {
        let p_span = param.pattern.span();
        self.mark_diagnostic(FastCheckDiagnostic::MissingExplicitType {
          range: self.source_range_to_range(p_span),
        })?;
      }
    }
    Ok(())
  }

  fn handle_param_assignment_pattern(
    &mut self,
    param: &mut FormalParameter<'a>,
    is_optional: bool,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    // Determine the kind of the left side of the assignment pattern
    let left_kind =
      if let BindingPattern::AssignmentPattern(assign) = &param.pattern {
        match &assign.left {
          BindingPattern::BindingIdentifier(_) => 0u8,
          BindingPattern::ArrayPattern(_) => 1u8,
          BindingPattern::ObjectPattern(_) => 2u8,
          _ => 3u8,
        }
      } else {
        return Ok(());
      };

    let has_type_annotation = param.type_annotation.is_some();

    match left_kind {
      0 => {
        // BindingIdentifier case
        if !has_type_annotation {
          // Try to infer type from the right side
          let inferred_type =
            if let BindingPattern::AssignmentPattern(assign) = &param.pattern {
              self.maybe_infer_type_from_expr(
                &assign.right,
                DeclMutabilityKind::Mutable,
              )
            } else {
              None
            };
          match inferred_type {
            Some(t) => {
              let ta = type_ann(self.allocator, t);
              if !is_optional {
                let inner_type = ta
                  .type_annotation
                  .clone_in_with_semantic_ids(self.allocator);
                let union_type = TSType::TSUnionType(OxcBox::new_in(
                  TSUnionType::new(
                    SPAN,
                    {
                      let mut types =
                        OxcVec::with_capacity_in(2, &self.allocator);
                      types.push(inner_type);
                      types.push(TSType::TSUndefinedKeyword(OxcBox::new_in(
                        TSUndefinedKeyword::new(
                          SPAN,
                          &AstBuilder::new(self.allocator),
                        ),
                        &self.allocator,
                      )));
                      types
                    },
                    &AstBuilder::new(self.allocator),
                  ),
                  &self.allocator,
                ));
                param.type_annotation =
                  Some(type_ann(self.allocator, union_type));
                param.optional = false;
              } else {
                param.type_annotation = Some(ta);
                param.optional = true;
              }
              // Convert to plain ident pattern
              if let BindingPattern::AssignmentPattern(assign) = &param.pattern
              {
                let new_left =
                  assign.left.clone_in_with_semantic_ids(self.allocator);
                param.pattern = new_left;
              }
            }
            None => {
              let ident_span =
                if let BindingPattern::AssignmentPattern(assign) =
                  &param.pattern
                {
                  if let BindingPattern::BindingIdentifier(ident) = &assign.left
                  {
                    ident.span
                  } else {
                    SPAN
                  }
                } else {
                  SPAN
                };
              if let BindingPattern::AssignmentPattern(assign) =
                &mut param.pattern
              {
                let is_expr_leavable = self.maybe_transform_expr_if_leavable(
                  &mut assign.right,
                  Some(ident_span),
                )?;
                if !is_expr_leavable {
                  self.mark_diagnostic(
                    FastCheckDiagnostic::MissingExplicitType {
                      range: self.source_range_to_range(ident_span),
                    },
                  )?;
                }
              }
            }
          }
        } else {
          if !is_optional {
            if let Some(ta) = param.type_annotation.take() {
              let inner_type = ta
                .type_annotation
                .clone_in_with_semantic_ids(self.allocator);
              let union_type = TSType::TSUnionType(OxcBox::new_in(
                TSUnionType::new(
                  SPAN,
                  {
                    let mut types =
                      OxcVec::with_capacity_in(2, &self.allocator);
                    types.push(inner_type);
                    types.push(TSType::TSUndefinedKeyword(OxcBox::new_in(
                      TSUndefinedKeyword::new(
                        SPAN,
                        &AstBuilder::new(self.allocator),
                      ),
                      &self.allocator,
                    )));
                    types
                  },
                  &AstBuilder::new(self.allocator),
                ),
                &self.allocator,
              ));
              param.type_annotation =
                Some(type_ann(self.allocator, union_type));
            }
            param.optional = false;
          } else {
            param.optional = true;
          }
          if let BindingPattern::AssignmentPattern(assign) = &param.pattern {
            let new_left =
              assign.left.clone_in_with_semantic_ids(self.allocator);
            param.pattern = new_left;
          }
        }
      }
      1 => {
        // ArrayPattern case
        if !has_type_annotation {
          if let BindingPattern::AssignmentPattern(assign) = &mut param.pattern
            && !self
              .maybe_transform_expr_if_leavable(&mut assign.right, None)?
          {
            let p_span = assign.left.span();
            self.mark_diagnostic(FastCheckDiagnostic::MissingExplicitType {
              range: self.source_range_to_range(p_span),
            })?;
          }
        } else if let BindingPattern::AssignmentPattern(assign) =
          &mut param.pattern
        {
          assign.right = array_as_never_expr(self.allocator);
        }
        if let BindingPattern::AssignmentPattern(assign) = &mut param.pattern
          && let BindingPattern::ArrayPattern(p) = &mut assign.left
        {
          p.elements = OxcVec::new_in(&self.allocator);
          p.rest = None;
        }
      }
      2 => {
        // ObjectPattern case
        if !has_type_annotation {
          if let BindingPattern::AssignmentPattern(assign) = &mut param.pattern
            && !self
              .maybe_transform_expr_if_leavable(&mut assign.right, None)?
          {
            let p_span = assign.left.span();
            self.mark_diagnostic(FastCheckDiagnostic::MissingExplicitType {
              range: self.source_range_to_range(p_span),
            })?;
          }
        } else if let BindingPattern::AssignmentPattern(assign) =
          &mut param.pattern
        {
          assign.right = obj_as_never_expr(self.allocator);
        }
        if let BindingPattern::AssignmentPattern(assign) = &mut param.pattern
          && let BindingPattern::ObjectPattern(p) = &mut assign.left
        {
          p.properties = OxcVec::new_in(&self.allocator);
          p.rest = None;
        }
      }
      _ => {
        // AssignmentPattern or other unsupported
        let pat_span = param.pattern.span();
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedDestructuring {
            range: self.source_range_to_range(pat_span),
          },
        )?;
      }
    }

    Ok(())
  }

  fn transform_var(
    &mut self,
    n: &mut VariableDeclaration<'a>,
    is_ambient: bool,
    _public_span: Span,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    n.declarations
      .retain(|d| self.public_ranges.contains(&d.span));

    // don't need to do anything for ambient decls
    if !is_ambient {
      for decl in n.declarations.iter_mut() {
        self.transform_var_declarator(n.kind, decl)?;
      }
    }

    Ok(TransformItemResult::from_retain(!n.declarations.is_empty()))
  }

  fn transform_var_declarator(
    &mut self,
    decl_kind: VariableDeclarationKind,
    n: &mut VariableDeclarator<'a>,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    match &mut n.id {
      BindingPattern::BindingIdentifier(ident) => {
        if n.type_annotation.is_none() {
          let inferred_type = n.init.as_ref().and_then(|e| {
            self.maybe_infer_type_from_expr(
              e,
              match decl_kind {
                VariableDeclarationKind::Var | VariableDeclarationKind::Let => {
                  DeclMutabilityKind::Mutable
                }
                VariableDeclarationKind::Const => DeclMutabilityKind::Const,
                VariableDeclarationKind::Using
                | VariableDeclarationKind::AwaitUsing => {
                  DeclMutabilityKind::Mutable
                }
              },
            )
          });
          match inferred_type {
            Some(t) => {
              n.type_annotation = Some(type_ann(self.allocator, t));
              n.init = Some(obj_as_never_expr(self.allocator));
            }
            None => {
              let ident_span = ident.span;
              let is_init_leavable = match n.init.as_mut() {
                Some(init) => self
                  .maybe_transform_expr_if_leavable(init, Some(ident_span))?,
                None => false,
              };
              if !is_init_leavable {
                self.mark_diagnostic(
                  FastCheckDiagnostic::MissingExplicitType {
                    range: self.source_range_to_range(ident_span),
                  },
                )?;
              }
            }
          }
        } else {
          n.init = Some(obj_as_never_expr(self.allocator));
        }
      }
      BindingPattern::ArrayPattern(_)
      | BindingPattern::ObjectPattern(_)
      | BindingPattern::AssignmentPattern(_) => {
        let name_span = n.id.span();
        self.mark_diagnostic(
          FastCheckDiagnostic::UnsupportedDestructuring {
            range: self.source_range_to_range(name_span),
          },
        )?;
      }
    }

    Ok(())
  }

  fn transform_ts_module(
    &mut self,
    n: &mut TSNamespaceDeclaration<'a>,
    public_span: &Span,
    comments: &mut CommentsMut<'a>,
    is_ambient: bool,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    // `module Foo {}` is a deprecated spelling of `namespace Foo {}`
    n.kind = TSNamespaceDeclarationKind::Namespace;
    let ts_module_block = get_innermost_module_block(&mut n.body);

    // allow the above diagnostics to error before checking for a public range
    if !self.public_ranges.contains(public_span) {
      return Ok(TransformItemResult::Remove);
    }

    let body: Vec<Statement<'a>> = std::mem::replace(
      &mut ts_module_block.body,
      OxcVec::new_in(&self.allocator),
    )
    .into_iter()
    .collect();
    let new_body = self.transform_module_body(body, comments, is_ambient)?;
    ts_module_block.body = OxcVec::from_iter_in(new_body, &self.allocator);

    Ok(TransformItemResult::Retain)
  }

  // Keep expando properties. Example:
  //
  //   export function it() {}
  //   it.skip = () => {};
  //   it.prop = "value";
  //
  // Otherwise TS will error when calling `it.skip()`
  fn transform_assign_expr(
    &mut self,
    n: &mut AssignmentExpression<'a>,
  ) -> Result<TransformItemResult, Vec<FastCheckDiagnostic>> {
    if !self.public_ranges.contains(&n.span) {
      return Ok(TransformItemResult::Remove);
    }

    // it will be an expando property at this point, but we still need n.right
    // to be mutable, so transform before getting the expando property
    let right_span = n.right.span();
    let is_init_leavable =
      self.maybe_transform_expr_if_leavable(&mut n.right, Some(right_span))?;

    // Check if this is an expando property (obj.prop = expr or obj["prop"] = expr)
    let expando_info = self.get_expando_info(n);
    let Some((obj_id, prop_name, prop_span)) = expando_info else {
      return Ok(TransformItemResult::Remove);
    };

    if !is_init_leavable {
      // If the property is already declared in an existing namespace
      // (e.g. `declare namespace fn { export var prop: T; }`), then
      // we can safely skip this assignment without error since the
      // namespace already provides the type information.
      let already_declared = self
        .es_module_info
        .symbol_from_swc(&obj_id)
        .map(|symbol| symbol.export(&prop_name).is_some())
        .unwrap_or(false);
      if !already_declared {
        self.mark_diagnostic(FastCheckDiagnostic::MissingExplicitType {
          range: self.source_range_to_range(prop_span),
        })?;
      }
    } else {
      let var_decls = self.expando_namespaces.entry(obj_id).or_default();
      var_decls.push(VariableDeclarator::new(
        SPAN,
        BindingPattern::BindingIdentifier(OxcBox::new_in(
          BindingIdentifier::new(
            prop_span,
            Ident::from(self.allocator.alloc_str(&prop_name)),
            &AstBuilder::new(self.allocator),
          ),
          &self.allocator,
        )),
        None,
        Some(n.right.clone_in_with_semantic_ids(self.allocator)),
        false,
        &AstBuilder::new(self.allocator),
      ));
    }
    Ok(TransformItemResult::Remove)
  }

  /// Extract expando property info: (object_id, property_name, property_span).
  /// The object id is resolved via semantic scope info so it matches the
  /// declaring symbol's id.
  fn get_expando_info(
    &self,
    n: &AssignmentExpression<'a>,
  ) -> Option<(Id, String, Span)> {
    if n.operator != AssignmentOperator::Assign {
      return None;
    }
    let scoping = self.es_module_info.scoping();
    match &n.left {
      AssignmentTarget::StaticMemberExpression(member) => {
        let obj_id = match &member.object {
          Expression::Identifier(ident) => ident.to_id(scoping),
          _ => return None,
        };
        let prop_name = member.property.name.to_string();
        if !is_valid_js_ident(&prop_name) {
          return None;
        }
        Some((obj_id, prop_name, member.property.span))
      }
      AssignmentTarget::ComputedMemberExpression(member) => {
        let obj_id = match &member.object {
          Expression::Identifier(ident) => ident.to_id(scoping),
          _ => return None,
        };
        match &member.expression {
          Expression::StringLiteral(s) => {
            let prop_name = s.value.to_string_lossy();
            if !is_valid_js_ident(&prop_name) {
              return None;
            }
            Some((obj_id, prop_name, s.span))
          }
          _ => None,
        }
      }
      _ => None,
    }
  }

  fn mark_diagnostic(
    &mut self,
    diagnostic: FastCheckDiagnostic,
  ) -> Result<(), Vec<FastCheckDiagnostic>> {
    if self.should_error_on_first_diagnostic {
      Err(vec![diagnostic])
    } else {
      self.diagnostics.push(diagnostic);
      Ok(())
    }
  }

  fn source_range_to_range(&self, span: Span) -> FastCheckDiagnosticRange {
    FastCheckDiagnosticRange {
      specifier: self.specifier.clone(),
      text_info: self.text_info.clone(),
      range: span,
    }
  }

  fn maybe_transform_expr_if_leavable(
    &mut self,
    expr: &mut Expression<'a>,
    parent_id_span: Option<Span>,
  ) -> Result<bool, Vec<FastCheckDiagnostic>> {
    let es_module_info = self.es_module_info;
    let scoping = es_module_info.scoping();
    let mut recurse = |expr: &mut Expression<'a>| {
      self.maybe_transform_expr_if_leavable(expr, None)
    };

    let is_leavable = match expr {
      Expression::ThisExpression(_) => true,
      Expression::ArrayExpression(n) => {
        let mut is_leavable = true;
        for elem in n.elements.iter_mut() {
          is_leavable = match elem {
            ArrayExpressionElement::SpreadElement(spread) => {
              recurse(&mut spread.argument)?
            }
            ArrayExpressionElement::Elision(_) => true,
            _ => {
              if let Some(expr) = elem.as_expression_mut() {
                recurse(expr)?
              } else {
                true
              }
            }
          };
          if !is_leavable {
            break
          }
        }
        is_leavable
      },
      Expression::ObjectExpression(n) => {
        let mut is_leavable = true;
        for prop in n.properties.iter_mut() {
          is_leavable = match prop {
            ObjectPropertyKind::ObjectProperty(prop) => {
              if prop.shorthand {
                true
              } else if prop.method
                || matches!(prop.kind, PropertyKind::Get | PropertyKind::Set)
              {
                // methods, getters and setters are not leavable
                false
              } else if let Some(key) = prop.key.as_expression_mut() {
                // computed key (ex. `[key]: value`)
                recurse(key)? && recurse(&mut prop.value)?
              } else {
                recurse(&mut prop.value)?
              }
            }
            ObjectPropertyKind::SpreadProperty(spread) => {
              recurse(&mut spread.argument)?
            }
          };
          if !is_leavable {
            break;
          }
        }
        is_leavable
      }
      Expression::UnaryExpression(n) => recurse(&mut n.argument)?,
      Expression::UpdateExpression(_n) => true, // UpdateExpression.argument is SimpleAssignmentTarget, not Expression
      Expression::BinaryExpression(n) => recurse(&mut n.left)? && recurse(&mut n.right)?,
      // SWC models `||`/`&&`/`??` as binary expressions; they are leavable
      // when both operands are.
      Expression::LogicalExpression(n) => recurse(&mut n.left)? && recurse(&mut n.right)?,
      Expression::AssignmentExpression(_) | Expression::Super(_) => false,
      Expression::ConditionalExpression(n) => {
        recurse(&mut n.test)?
          && recurse(&mut n.consequent)?
          && recurse(&mut n.alternate)?
      }
      Expression::StaticMemberExpression(n) => {
        recurse(&mut n.object)?
      }
      Expression::ComputedMemberExpression(n) => {
        recurse(&mut n.object)? && recurse(&mut n.expression)?
      }
      Expression::PrivateFieldExpression(_) => false,
      Expression::Identifier(_) => true,
      Expression::CallExpression(n) => {
        // `Object.freeze(...)` has a well-known return type based on its
        // argument, so it can be left as-is when its argument can be
        if object_freeze_call_arg(n, scoping).is_some() {
          let arg = n.arguments[0].as_expression_mut().unwrap();
          recurse(arg)?
        } else {
          false
        }
      }
      Expression::NewExpression(n) => {
        // the type of `new SomeClass(...)` on a non-generic class declared
        // in this module is simply the class instance type
        if is_new_expr_of_non_generic_class(es_module_info, n) {
          let mut is_leavable = true;
          for arg in n.arguments.iter_mut() {
            is_leavable = match arg.as_expression_mut() {
              Some(arg) => recurse(arg)?,
              None => false, // spread
            };
            if !is_leavable {
              break;
            }
          }
          is_leavable
        } else {
          false
        }
      }
      Expression::SequenceExpression(_) => false,
      Expression::StringLiteral(_)
      | Expression::BooleanLiteral(_)
      | Expression::NullLiteral(_)
      | Expression::NumericLiteral(_)
      | Expression::BigIntLiteral(_)
      | Expression::RegExpLiteral(_) => true,
      Expression::AwaitExpression(n) => recurse(&mut n.argument)?,
      Expression::ParenthesizedExpression(n) => recurse(&mut n.expression)?,
      Expression::TSTypeAssertion(assertion) => {
        assertion.expression = paren_expr(self.allocator, obj_as_never_expr(self.allocator));
        true
      }
      Expression::TSAsExpression(assertion) => {
        if is_ts_const_type(&assertion.type_annotation) {
          // `as const` preserves the (literal) value, so recurse like a const
          // assertion instead of replacing it with `{} as never`.
          recurse(&mut assertion.expression)?
        } else {
          assertion.expression = paren_expr(self.allocator, obj_as_never_expr(self.allocator));
          true
        }
      }
      Expression::TSSatisfiesExpression(n) => recurse(&mut n.expression)?,
      Expression::TSNonNullExpression(n) => recurse(&mut n.expression)?,
      Expression::FunctionExpression(n) => {
        self.transform_fn(n, parent_id_span, FunctionKind::ExpressionLike, /* is overload */ false, /* is ambient */ false)?;
        true
      }
      Expression::ArrowFunctionExpression(n) => {
        self.transform_arrow(n, parent_id_span)?;
        true
      }
      Expression::ClassExpression(n) => {
        let empty_comments = OxcVec::new_in(&self.allocator);
        let mut comments =
          CommentsMut::new(self.allocator, &empty_comments, "");
        self.transform_class(n, &mut comments, false)?;
        true
      }
      Expression::TemplateLiteral(n) => {
        // Untagged template literals always produce strings and are leavable.
        let mut is_leavable = true;
        for expr in n.expressions.iter_mut() {
          is_leavable = recurse(expr)?;
          if !is_leavable {
            break;
          }
        }
        is_leavable
      }
      Expression::TaggedTemplateExpression(_)
      | Expression::YieldExpression(_)
      | Expression::ImportMeta(_)
      | Expression::NewTarget(_)
      | Expression::JSXElement(_)
      | Expression::JSXFragment(_)
      | Expression::TSInstantiationExpression(_)
      // todo(dsherret): probably could analyze this more
      | Expression::ChainExpression(_)
      | Expression::ImportExpression(_)
      | Expression::PrivateInExpression(_)
      | Expression::V8IntrinsicExpression(_) => false,
    };
    Ok(is_leavable)
  }

  fn maybe_infer_type_from_expr(
    &self,
    expr: &Expression<'a>,
    decl_kind: DeclMutabilityKind,
  ) -> Option<TSType<'a>> {
    match expr {
      Expression::TSTypeAssertion(n) => {
        infer_simple_type_from_type(self.allocator, &n.type_annotation)
      }
      Expression::TSAsExpression(n) => {
        if is_ts_const_type(&n.type_annotation) {
          // `as const` doesn't name a real type; leave the (literal) value in
          // place so its type is preserved by the expression itself.
          None
        } else {
          infer_simple_type_from_type(self.allocator, &n.type_annotation)
        }
      }
      Expression::StringLiteral(_)
      | Expression::BooleanLiteral(_)
      | Expression::NullLiteral(_)
      | Expression::NumericLiteral(_)
      | Expression::BigIntLiteral(_)
      | Expression::RegExpLiteral(_) => {
        maybe_lit_to_ts_type(self.allocator, expr, decl_kind)
      }
      Expression::CallExpression(call_expr) => {
        if self.is_call_expr_symbol_create(call_expr) {
          Some(TSType::TSTypeOperatorType(OxcBox::new_in(
            TSTypeOperator::new(
              SPAN,
              TSTypeOperatorOperator::Unique,
              TSType::TSTypeReference(OxcBox::new_in(
                super::helpers::type_ref(self.allocator, "symbol"),
                &self.allocator,
              )),
              &AstBuilder::new(self.allocator),
            ),
            &self.allocator,
          )))
        } else {
          None
        }
      }
      Expression::TemplateLiteral(tpl) => {
        Some(tpl_to_ts_type(self.allocator, tpl, decl_kind))
      }
      Expression::TSSatisfiesExpression(n) => {
        self.maybe_infer_type_from_expr(&n.expression, decl_kind)
      }
      Expression::ParenthesizedExpression(n) => {
        self.maybe_infer_type_from_expr(&n.expression, decl_kind)
      }
      _ => None,
    }
  }

  /// Looks if the call expr is `Symbol("example")` or `Symbol.for("example")`
  fn is_call_expr_symbol_create(&self, call_expr: &CallExpression<'a>) -> bool {
    let expr_ident = match &call_expr.callee {
      Expression::Identifier(ident) => ident,
      Expression::StaticMemberExpression(member_expr) => {
        let Expression::Identifier(ident) = &member_expr.object else {
          return false;
        };
        if member_expr.property.name != "for" {
          return false;
        }
        ident
      }
      _ => return false,
    };

    // `Symbol` must be the global, not a local binding with that name
    let is_symbol_global = expr_ident.name == "Symbol"
      && is_global_ident(expr_ident, self.es_module_info.scoping());
    if !is_symbol_global {
      return false;
    }
    // Symbol() with no args is valid
    if call_expr.arguments.is_empty() {
      return true;
    }
    // Symbol("description") with a single string arg is valid
    if call_expr.arguments.len() != 1 {
      return false;
    }
    let Some(arg) = call_expr.arguments.first() else {
      return false;
    };
    matches!(arg, Argument::StringLiteral(_))
  }

  fn promise_wrap_type_owned(&self, ty: TSType<'a>) -> TSType<'a> {
    // Check if it's already Promise<T>
    if let TSType::TSTypeReference(type_ref) = &ty
      && let TSTypeName::IdentifierReference(ident) = &type_ref.type_name
      && ident.name == "Promise"
      && let Some(type_args) = &type_ref.type_arguments
      && type_args.params.len() == 1
    {
      return ty;
    }

    let mut params = OxcVec::with_capacity_in(1, &self.allocator);
    params.push(ty);
    TSType::TSTypeReference(OxcBox::new_in(
      TSTypeReference::new(
        SPAN,
        TSTypeName::IdentifierReference(OxcBox::new_in(
          IdentifierReference::new(
            SPAN,
            Ident::from(self.allocator.alloc_str("Promise")),
            &AstBuilder::new(self.allocator),
          ),
          &self.allocator,
        )),
        Some(OxcBox::new_in(
          TSTypeParameterInstantiation::new(
            SPAN,
            params,
            &AstBuilder::new(self.allocator),
          ),
          &self.allocator,
        )),
        &AstBuilder::new(self.allocator),
      ),
      &self.allocator,
    ))
  }
}

enum FunctionKind {
  /// function declarations, class method declarations (both class decl and class expr)
  DeclarationLike,
  /// function expressions, arrow functions, object method shorthand properties
  ExpressionLike,
  /// getters, both on classes and object literals
  Getter,
  /// setters, both on classes and object literals
  Setter,
}

fn is_ts_private_computed_class_element(m: &ClassElement) -> bool {
  // a computed key (`[123]`, `[Symbol.iterator]`) is one written with
  // brackets, even when it is a literal
  match m {
    ClassElement::MethodDefinition(m) => {
      m.accessibility == Some(TSAccessibility::Private) && m.key.is_computed()
    }
    ClassElement::AccessorProperty(a) => {
      a.accessibility == Some(TSAccessibility::Private) && a.key.is_computed()
    }
    ClassElement::PropertyDefinition(p) => {
      p.accessibility == Some(TSAccessibility::Private) && p.key.is_computed()
    }
    _ => false,
  }
}

fn property_key_to_string(key: &PropertyKey) -> Option<String> {
  match key {
    PropertyKey::StaticIdentifier(ident) => Some(ident.name.to_string()),
    PropertyKey::StaticStringLiteral(s) | PropertyKey::StringLiteral(s) => {
      Some(s.value.to_string_lossy())
    }
    PropertyKey::StaticNumericLiteral(n) | PropertyKey::NumericLiteral(n) => {
      Some(n.value.to_string())
    }
    PropertyKey::StaticBigIntLiteral(n) | PropertyKey::BigIntLiteral(n) => {
      n.raw.as_ref().map(|r| r.to_string())
    }
    PropertyKey::PrivateIdentifier(p) => Some(p.name.to_string()),
    _ => None,
  }
}

fn void_or_promise_void<'a>(
  allocator: &'a Allocator,
  is_async: bool,
) -> TSType<'a> {
  let void_type = ts_keyword_type(allocator, TSKeywordKind::Void);
  if is_async {
    let mut params = OxcVec::with_capacity_in(1, &allocator);
    params.push(void_type);
    TSType::TSTypeReference(OxcBox::new_in(
      TSTypeReference::new(
        SPAN,
        TSTypeName::IdentifierReference(OxcBox::new_in(
          IdentifierReference::new(
            SPAN,
            Ident::from(allocator.alloc_str("Promise")),
            &AstBuilder::new(allocator),
          ),
          &allocator,
        )),
        Some(OxcBox::new_in(
          TSTypeParameterInstantiation::new(
            SPAN,
            params,
            &AstBuilder::new(allocator),
          ),
          &allocator,
        )),
        &AstBuilder::new(allocator),
      ),
      &allocator,
    ))
  } else {
    void_type
  }
}

fn replacement_return_value<'a>(
  allocator: &'a Allocator,
  ty: &TSType<'a>,
) -> Option<Expression<'a>> {
  if is_void_type(ty) {
    None
  } else {
    Some(obj_as_never_expr(allocator))
  }
}

/// Check if a TSType is the `const` type reference used in `as const`.
fn is_ts_const_type(ty: &TSType) -> bool {
  if let TSType::TSTypeReference(type_ref) = ty
    && let TSTypeName::IdentifierReference(ident) = &type_ref.type_name
  {
    return ident.name.as_str() == "const";
  }
  false
}

fn infer_simple_type_from_type<'a>(
  allocator: &'a Allocator,
  t: &TSType<'a>,
) -> Option<TSType<'a>> {
  match t {
    TSType::TSAnyKeyword(_)
    | TSType::TSBigIntKeyword(_)
    | TSType::TSBooleanKeyword(_)
    | TSType::TSNeverKeyword(_)
    | TSType::TSNullKeyword(_)
    | TSType::TSNumberKeyword(_)
    | TSType::TSObjectKeyword(_)
    | TSType::TSStringKeyword(_)
    | TSType::TSSymbolKeyword(_)
    | TSType::TSUndefinedKeyword(_)
    | TSType::TSUnknownKeyword(_)
    | TSType::TSVoidKeyword(_)
    | TSType::TSIntrinsicKeyword(_) => {
      Some(t.clone_in_with_semantic_ids(allocator))
    }
    TSType::TSThisType(_) => Some(t.clone_in_with_semantic_ids(allocator)),
    TSType::TSFunctionType(_) | TSType::TSConstructorType(_) => None,
    TSType::TSTypeReference(type_ref) => {
      let type_arguments = match &type_ref.type_arguments {
        Some(type_args) => {
          let mut params =
            OxcVec::with_capacity_in(type_args.params.len(), &allocator);
          for param in &type_args.params {
            params.push(infer_simple_type_from_type(allocator, param)?);
          }
          Some(OxcBox::new_in(
            TSTypeParameterInstantiation::new(
              type_args.span,
              params,
              &AstBuilder::new(allocator),
            ),
            &allocator,
          ))
        }
        None => None,
      };
      Some(TSType::TSTypeReference(OxcBox::new_in(
        TSTypeReference::new(
          type_ref.span,
          type_ref.type_name.clone_in_with_semantic_ids(allocator),
          type_arguments,
          &AstBuilder::new(allocator),
        ),
        &allocator,
      )))
    }
    TSType::TSTypeQuery(_) => None,
    TSType::TSTypeLiteral(t) => Some(TSType::TSTypeLiteral(
      t.clone_in_with_semantic_ids(allocator),
    )),
    TSType::TSTupleType(t) => {
      let mut elems =
        OxcVec::with_capacity_in(t.element_types.len(), &allocator);
      for elem in &t.element_types {
        // TSTupleElement shares the same structure as TSType via @inherit
        let elem_as_type = tuple_element_to_type(elem)?;
        let inferred = infer_simple_type_from_type(allocator, &elem_as_type)?;
        elems.push(super::helpers::ts_tuple_element(inferred));
      }
      Some(TSType::TSTupleType(OxcBox::new_in(
        TSTupleType::new(t.span, elems, &AstBuilder::new(allocator)),
        &allocator,
      )))
    }
    TSType::TSArrayType(t) => {
      infer_simple_type_from_type(allocator, &t.element_type).map(|inner| {
        TSType::TSArrayType(OxcBox::new_in(
          TSArrayType::new(t.span, inner, &AstBuilder::new(allocator)),
          &allocator,
        ))
      })
    }
    TSType::TSUnionType(t) => {
      let mut types = OxcVec::with_capacity_in(t.types.len(), &allocator);
      for ty in &t.types {
        let inferred_type = infer_simple_type_from_type(allocator, ty)?;
        types.push(inferred_type);
      }
      Some(TSType::TSUnionType(OxcBox::new_in(
        TSUnionType::new(t.span, types, &AstBuilder::new(allocator)),
        &allocator,
      )))
    }
    TSType::TSIntersectionType(t) => {
      let mut types = OxcVec::with_capacity_in(t.types.len(), &allocator);
      for ty in &t.types {
        let inferred_type = infer_simple_type_from_type(allocator, ty)?;
        types.push(inferred_type);
      }
      Some(TSType::TSIntersectionType(OxcBox::new_in(
        TSIntersectionType::new(t.span, types, &AstBuilder::new(allocator)),
        &allocator,
      )))
    }
    TSType::TSConditionalType(_) => None,
    TSType::TSInferType(_) => None,
    TSType::TSParenthesizedType(t) => {
      infer_simple_type_from_type(allocator, &t.type_annotation).map(|inner| {
        TSType::TSParenthesizedType(OxcBox::new_in(
          TSParenthesizedType::new(t.span, inner, &AstBuilder::new(allocator)),
          &allocator,
        ))
      })
    }
    TSType::TSTypeOperatorType(t) => {
      infer_simple_type_from_type(allocator, &t.type_annotation).map(|inner| {
        TSType::TSTypeOperatorType(OxcBox::new_in(
          TSTypeOperator::new(
            t.span,
            t.operator,
            inner,
            &AstBuilder::new(allocator),
          ),
          &allocator,
        ))
      })
    }
    TSType::TSIndexedAccessType(_) => None,
    TSType::TSMappedType(_) => None,
    TSType::TSLiteralType(t) => match &t.literal {
      TSLiteral::NumericLiteral(_)
      | TSLiteral::StringLiteral(_)
      | TSLiteral::BooleanLiteral(_)
      | TSLiteral::BigIntLiteral(_) => Some(TSType::TSLiteralType(
        t.clone_in_with_semantic_ids(allocator),
      )),
      TSLiteral::TemplateLiteral(_) | TSLiteral::UnaryExpression(_) => None,
    },
    TSType::TSTypePredicate(_) | TSType::TSImportType(_) => None,
    TSType::TSNamedTupleMember(t) => {
      let inner = tuple_element_to_type_from_named(t)?;
      infer_simple_type_from_type(allocator, &inner).map(|inferred| {
        // Wrap back as named tuple member
        TSType::TSNamedTupleMember(OxcBox::new_in(
          TSNamedTupleMember::new(
            t.span,
            t.label.clone_in_with_semantic_ids(allocator),
            super::helpers::ts_tuple_element(inferred),
            t.optional,
            &AstBuilder::new(allocator),
          ),
          &allocator,
        ))
      })
    }
    TSType::TSTemplateLiteralType(_) => None,
    _ => None,
  }
}

/// Convert a TSTupleElement to a TSType for analysis purposes.
/// TSTupleElement inherits TSType variants via @inherit, so the non-unique variants
/// share the same discriminant layout and can be transmuted safely.
fn tuple_element_to_type<'a>(elem: &TSTupleElement<'a>) -> Option<TSType<'a>> {
  match elem {
    TSTupleElement::TSOptionalType(_) | TSTupleElement::TSRestType(_) => {
      // These don't have a direct TSType equivalent
      None
    }
    TSTupleElement::TSNamedTupleMember(t) => {
      tuple_element_to_type(&t.element_type)
    }
    // All other variants are inherited from TSType and share the same layout
    _ => Some(unsafe { std::mem::transmute_copy(elem) }),
  }
}

fn tuple_element_to_type_from_named<'a>(
  t: &TSNamedTupleMember<'a>,
) -> Option<TSType<'a>> {
  tuple_element_to_type(&t.element_type)
}

/// Holds when the first optional parameter occurs.
struct ParamsOptionalStartIndex(Option<usize>);

impl ParamsOptionalStartIndex {
  pub fn build(params: &FormalParameters<'_>) -> Self {
    fn is_param_optional(param: &FormalParameter) -> bool {
      param.optional
        || param.initializer.is_some()
        || matches!(&param.pattern, BindingPattern::AssignmentPattern(_))
    }

    let mut optional_start_index = None;
    for (i, param) in params.items.iter().enumerate() {
      if is_param_optional(param) {
        if optional_start_index.is_none() {
          optional_start_index = Some(i);
        }
      } else {
        optional_start_index = None;
      }
    }

    Self(optional_start_index)
  }

  pub fn is_optional_at_index(&self, index: usize) -> bool {
    self
      .0
      .as_ref()
      .map(|start_index| index >= *start_index)
      .unwrap_or(false)
  }
}

fn is_expr_ident_or_member_idents(expr: &Expression) -> bool {
  match expr {
    Expression::Identifier(_) => true,
    Expression::StaticMemberExpression(n) => {
      is_expr_ident_or_member_idents(&n.object)
    }
    Expression::ComputedMemberExpression(n) => {
      is_expr_ident_or_member_idents(&n.object)
        && is_expr_ident_or_member_idents(&n.expression)
    }
    _ => false,
  }
}

fn array_as_never_expr<'a>(allocator: &'a Allocator) -> Expression<'a> {
  expr_as_keyword_expr(
    allocator,
    empty_array_lit_expr(allocator),
    TSKeywordKind::Any, // We'll use the proper never keyword below
  )
}

fn obj_as_never_expr<'a>(allocator: &'a Allocator) -> Expression<'a> {
  as_expr(
    allocator,
    empty_obj_lit_expr(allocator),
    ts_never_type(allocator),
  )
}

fn array_as_never_array_expr<'a>(allocator: &'a Allocator) -> Expression<'a> {
  as_expr(
    allocator,
    empty_array_lit_expr(allocator),
    TSType::TSArrayType(OxcBox::new_in(
      TSArrayType::new(
        SPAN,
        ts_never_type(allocator),
        &AstBuilder::new(allocator),
      ),
      &allocator,
    )),
  )
}

fn ts_never_type<'a>(allocator: &'a Allocator) -> TSType<'a> {
  TSType::TSNeverKeyword(OxcBox::new_in(
    TSNeverKeyword::new(SPAN, &AstBuilder::new(allocator)),
    &allocator,
  ))
}

fn empty_array_lit_expr<'a>(allocator: &'a Allocator) -> Expression<'a> {
  Expression::ArrayExpression(OxcBox::new_in(
    ArrayExpression::new(
      SPAN,
      OxcVec::new_in(&allocator),
      &AstBuilder::new(allocator),
    ),
    &allocator,
  ))
}

fn empty_obj_lit_expr<'a>(allocator: &'a Allocator) -> Expression<'a> {
  Expression::ObjectExpression(OxcBox::new_in(
    ObjectExpression::new(
      SPAN,
      OxcVec::new_in(&allocator),
      &AstBuilder::new(allocator),
    ),
    &allocator,
  ))
}

fn expr_as_keyword_expr<'a>(
  allocator: &'a Allocator,
  expr: Expression<'a>,
  _keyword: TSKeywordKind,
) -> Expression<'a> {
  as_expr(allocator, expr, ts_never_type(allocator))
}

fn as_expr<'a>(
  allocator: &'a Allocator,
  expr: Expression<'a>,
  type_annotation: TSType<'a>,
) -> Expression<'a> {
  Expression::TSAsExpression(OxcBox::new_in(
    TSAsExpression::new(
      SPAN,
      expr,
      type_annotation,
      &AstBuilder::new(allocator),
    ),
    &allocator,
  ))
}

fn paren_expr<'a>(
  allocator: &'a Allocator,
  expr: Expression<'a>,
) -> Expression<'a> {
  Expression::ParenthesizedExpression(OxcBox::new_in(
    ParenthesizedExpression::new(SPAN, expr, &AstBuilder::new(allocator)),
    &allocator,
  ))
}

/// Simple check for valid JavaScript identifier.
fn is_valid_js_ident(s: &str) -> bool {
  if s.is_empty() {
    return false;
  }
  let mut chars = s.chars();
  let first = chars.next().unwrap();
  if !first.is_ascii_alphabetic() && first != '_' && first != '$' {
    return false;
  }
  if !chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '$') {
    return false;
  }
  // Reserved words (e.g. `for`) are not valid binding identifiers, so they
  // can't become expando namespace members. Matches swc's `is_valid_ident`.
  !deno_ast::oxc::syntax::keyword::is_reserved_keyword(s)
}

/// Walk an expression tree collecting identifier references.
fn collect_ident_refs_in_expr<'a>(
  expr: &Expression<'a>,
  callback: &mut dyn FnMut(&str, Span),
) {
  match expr {
    Expression::Identifier(ident) => {
      callback(&ident.name, ident.span);
    }
    Expression::ArrayExpression(n) => {
      for elem in &n.elements {
        if let Some(e) = elem.as_expression() {
          collect_ident_refs_in_expr(e, callback);
        }
      }
    }
    Expression::ObjectExpression(n) => {
      for prop in &n.properties {
        match prop {
          ObjectPropertyKind::ObjectProperty(p) => {
            collect_ident_refs_in_expr(&p.value, callback);
          }
          ObjectPropertyKind::SpreadProperty(s) => {
            collect_ident_refs_in_expr(&s.argument, callback);
          }
        }
      }
    }
    Expression::UnaryExpression(n) => {
      collect_ident_refs_in_expr(&n.argument, callback)
    }
    Expression::BinaryExpression(n) => {
      collect_ident_refs_in_expr(&n.left, callback);
      collect_ident_refs_in_expr(&n.right, callback);
    }
    Expression::ConditionalExpression(n) => {
      collect_ident_refs_in_expr(&n.test, callback);
      collect_ident_refs_in_expr(&n.consequent, callback);
      collect_ident_refs_in_expr(&n.alternate, callback);
    }
    Expression::CallExpression(n) => {
      collect_ident_refs_in_expr(&n.callee, callback);
      for arg in &n.arguments {
        if let Some(e) = arg.as_expression() {
          collect_ident_refs_in_expr(e, callback);
        }
      }
    }
    Expression::StaticMemberExpression(n) => {
      collect_ident_refs_in_expr(&n.object, callback);
    }
    Expression::ComputedMemberExpression(n) => {
      collect_ident_refs_in_expr(&n.object, callback);
      collect_ident_refs_in_expr(&n.expression, callback);
    }
    Expression::AssignmentExpression(n) => {
      collect_ident_refs_in_expr(&n.right, callback);
    }
    Expression::ParenthesizedExpression(n) => {
      collect_ident_refs_in_expr(&n.expression, callback);
    }
    Expression::AwaitExpression(n) => {
      collect_ident_refs_in_expr(&n.argument, callback);
    }
    Expression::TSAsExpression(n) => {
      collect_ident_refs_in_expr(&n.expression, callback);
    }
    Expression::TSTypeAssertion(n) => {
      collect_ident_refs_in_expr(&n.expression, callback);
    }
    Expression::TSNonNullExpression(n) => {
      collect_ident_refs_in_expr(&n.expression, callback);
    }
    Expression::ArrowFunctionExpression(n) => match &n.body {
      ArrowFunctionBody::FunctionBody(body) => {
        for stmt in &body.statements {
          if let Statement::ExpressionStatement(e) = stmt {
            collect_ident_refs_in_expr(&e.expression, callback);
          }
        }
      }
      body => {
        if let Some(e) = body.as_expression() {
          collect_ident_refs_in_expr(e, callback);
        }
      }
    },
    Expression::SequenceExpression(n) => {
      for expr in &n.expressions {
        collect_ident_refs_in_expr(expr, callback);
      }
    }
    _ => {}
  }
}

// Statement, ClassElement, PropertyKey, BindingPattern, etc. all implement GetSpan
// from the oxc_ast crate, which provides .span() methods.

// ImportDeclarationSpecifier, ExportSpecifier, ClassElement all implement
// GetSpan from the oxc_ast crate (imported via deno_ast::oxc::span::GetSpan).

/// Whether the `new` expression instantiates a class declared in this
/// module that has no type parameters, in which case its type is simply
/// the class instance type.
fn is_new_expr_of_non_generic_class(
  es_module_info: &EsModuleInfo,
  new_expr: &NewExpression,
) -> bool {
  if new_expr.type_arguments.is_some() {
    return false;
  }
  let Expression::Identifier(ident) = &new_expr.callee else {
    return false;
  };
  let Some(symbol) =
    es_module_info.symbol_from_swc(&ident.to_id(es_module_info.scoping()))
  else {
    return false;
  };
  symbol.decls().iter().any(|decl| match decl.maybe_node() {
    Some(SymbolNodeRef::ClassDecl(n)) => n.type_parameters.is_none(),
    Some(SymbolNodeRef::ExportDecl(_, ExportDeclRef::Class(n))) => {
      n.type_parameters.is_none()
    }
    _ => false,
  })
}

/// Empties a destructured rest parameter pattern (`...[a, b]: T` ->
/// `...[]: T`) since the bindings are not part of the public API and may
/// reference pruned declarations through default values.
fn empty_rest_param_pattern<'a>(
  allocator: &'a Allocator,
  params: &mut FormalParameters<'a>,
) {
  let Some(rest) = &mut params.rest else {
    return;
  };
  match &mut rest.rest.argument {
    BindingPattern::ArrayPattern(p) => {
      p.elements = OxcVec::new_in(&allocator);
      p.rest = None;
    }
    BindingPattern::ObjectPattern(p) => {
      p.properties = OxcVec::new_in(&allocator);
      p.rest = None;
    }
    BindingPattern::BindingIdentifier(_)
    | BindingPattern::AssignmentPattern(_) => {}
  }
}

fn get_innermost_module_block<'a, 'b>(
  body: &'b mut TSNamespaceDeclarationBody<'a>,
) -> &'b mut TSModuleBlock<'a> {
  match body {
    TSNamespaceDeclarationBody::TSModuleBlock(block) => block.as_mut(),
    TSNamespaceDeclarationBody::TSNamespaceDeclaration(decl) => {
      get_innermost_module_block(&mut decl.body)
    }
  }
}
