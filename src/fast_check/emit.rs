// Copyright 2018-2024 the Deno authors. MIT license.

//! Code generation for fast check modules.
//!
//! `oxc_codegen` only prints comments at a fixed set of positions (mostly
//! statement and member boundaries). A `// @ts-ignore` or
//! `// @ts-expect-error` directive written inside a type (heritage clause type
//! arguments, type parameter lists, parameter lists, type literals, ...) would
//! therefore be silently dropped, and the error it was suppressing would
//! resurface when type checking the fast check output.
//!
//! To keep those directives, the emit works as follows:
//!
//! 1. Before printing, each directive's text is swapped (in a copy of the
//!    program's source text) for a same-length marker. Markers that show up in
//!    the output were printed by codegen and get their original text back.
//! 2. Directives whose marker is missing were dropped by codegen. They're
//!    re-inserted, followed by a line break, right before the generated
//!    position of the token that followed them in the original source (looked
//!    up via the source map). The source map is then adjusted to account for
//!    the inserted lines.

use std::path::PathBuf;

use deno_ast::oxc::allocator::Allocator;
use deno_ast::oxc::ast::Comment;
use deno_ast::oxc::ast::CommentKind;
use deno_ast::oxc::ast::ast::Program;
use deno_ast::oxc::codegen::Codegen;
use deno_ast::oxc::codegen::CodegenOptions;
use deno_ast::oxc::codegen::CommentOptions;
use deno_ast::oxc::codegen::IndentChar;
use deno_ast::oxc::sourcemap::SourceMap;
use deno_ast::oxc::sourcemap::Token;

pub struct FastCheckEmit {
  pub text: String,
  /// The source map as a JSON string.
  pub source_map: String,
}

/// Emits a fast check (or fast check dts) program along with a source map
/// pointing back at the original source.
pub fn emit_program<'a>(
  allocator: &'a Allocator,
  program: &mut Program<'a>,
  file_name: &str,
) -> FastCheckEmit {
  let original_source = program.source_text;
  let directives = collect_ts_directives(&program.comments, original_source);

  let mut marked = Vec::new();
  if !directives.is_empty() {
    let (marked_source, was_marked) =
      mark_directives(original_source, &directives);
    program.source_text = allocator.alloc_str(&marked_source);
    marked = was_marked;
  }
  let ret = Codegen::new()
    .with_options(CodegenOptions {
      source_map_path: Some(PathBuf::from(file_name)),
      indent_char: IndentChar::Space,
      indent_width: 2,
      comments: CommentOptions::default(),
      ..Default::default()
    })
    .build(program);
  program.source_text = original_source;

  let mut source_map = ret.map.expect("source map was requested");
  // don't inline the original source
  source_map.set_source_contents(vec![None]);
  if directives.is_empty() {
    return FastCheckEmit {
      text: ret.code,
      source_map: source_map.to_json_string(),
    };
  }

  let (text, printed) = unmark_directives(&ret.code, &directives, &marked);
  let (text, source_map) = insert_dropped_directives(
    text,
    source_map,
    original_source,
    &directives,
    &printed,
  );
  FastCheckEmit {
    text,
    source_map: source_map.to_json_string(),
  }
}

struct TsDirective<'s> {
  /// Byte range of the whole comment (including `//`).
  start: usize,
  end: usize,
  text: &'s str,
}

fn collect_ts_directives<'s>(
  comments: &[Comment],
  source: &'s str,
) -> Vec<TsDirective<'s>> {
  let mut directives = comments
    .iter()
    .filter(|c| c.kind == CommentKind::Line)
    .filter_map(|c| {
      let start = c.span.start as usize;
      let end = c.span.end as usize;
      let text = source.get(start..end)?;
      let content = text.strip_prefix("//")?.trim_start();
      let is_directive = content.starts_with("@ts-ignore")
        || content.starts_with("@ts-expect-error");
      is_directive.then_some(TsDirective { start, end, text })
    })
    .collect::<Vec<_>>();
  directives.sort_by_key(|d| d.start);
  directives.dedup_by_key(|d| d.start);
  directives
}

/// Markers are `//\0<hex index>\0`, padded with `\0` to the directive's
/// length. NUL bytes never appear in codegen output otherwise.
const MARKER_PREFIX: &str = "//\0";

fn marker_for(index: usize, len: usize) -> Option<String> {
  let mut marker = format!("{MARKER_PREFIX}{index:x}\0");
  if marker.len() > len {
    return None;
  }
  while marker.len() < len {
    marker.push('\0');
  }
  Some(marker)
}

/// Replaces each directive in the source with a same-length marker so that
/// every other byte offset (and so every span in the AST) stays valid.
///
/// Also returns whether each directive could be marked.
fn mark_directives(
  source: &str,
  directives: &[TsDirective],
) -> (String, Vec<bool>) {
  let mut marked = Vec::with_capacity(directives.len());
  let mut result = String::with_capacity(source.len());
  let mut last = 0;
  for (index, directive) in directives.iter().enumerate() {
    result.push_str(&source[last..directive.start]);
    match marker_for(index, directive.end - directive.start) {
      Some(marker) => {
        result.push_str(&marker);
        marked.push(true);
      }
      None => {
        result.push_str(directive.text);
        marked.push(false);
      }
    }
    last = directive.end;
  }
  result.push_str(&source[last..]);
  (result, marked)
}

/// Restores the text of every directive codegen printed and reports which
/// ones were printed. Directives that couldn't be marked are reported as
/// printed so they're never inserted twice.
fn unmark_directives(
  code: &str,
  directives: &[TsDirective],
  marked: &[bool],
) -> (String, Vec<bool>) {
  let mut printed = marked.iter().map(|m| !m).collect::<Vec<_>>();
  let mut result = String::with_capacity(code.len());
  let mut rest = code;
  while let Some(pos) = rest.find(MARKER_PREFIX) {
    result.push_str(&rest[..pos]);
    let after = &rest[pos + MARKER_PREFIX.len()..];
    let digits_len = after.find('\0').unwrap_or(after.len());
    let index = usize::from_str_radix(&after[..digits_len], 16)
      .ok()
      .filter(|i| *i < directives.len());
    match index {
      Some(index) => {
        printed[index] = true;
        result.push_str(directives[index].text);
        let after_digits = &after[digits_len..];
        rest = after_digits.trim_start_matches('\0');
      }
      None => {
        // not one of ours
        result.push_str(MARKER_PREFIX);
        rest = after;
      }
    }
  }
  result.push_str(rest);
  (result, printed)
}

fn insert_dropped_directives<'m>(
  code: String,
  source_map: SourceMap<'m>,
  original_source: &str,
  directives: &[TsDirective],
  printed: &[bool],
) -> (String, SourceMap<'m>) {
  let source_lines = LineIndex::new(original_source);
  let tokens = source_map.get_tokens().collect::<Vec<_>>();

  // generated (line, utf-16 col) -> directive texts to insert there
  let mut insertions: Vec<(u32, u32, Vec<&str>)> = Vec::new();
  for (directive, printed) in directives.iter().zip(printed) {
    if *printed {
      continue;
    }
    let Some(next_token_pos) = next_token_start(original_source, directive.end)
    else {
      continue;
    };
    let (src_line, src_col) =
      source_lines.line_and_utf16_col(original_source, next_token_pos);
    // Find where the token following the directive ended up. If that exact
    // token has no mapping (ex. keywords and punctuators), fall back to the
    // closest mapped token after it on the same line in the original source.
    // If nothing on that line survived (ex. it was in a removed function
    // body), the directive is dropped.
    let Some(target) = tokens
      .iter()
      .filter(|t| {
        t.get_source_id() == Some(0)
          && t.get_src_line() == src_line
          && t.get_src_col() >= src_col
      })
      .min_by_key(|t| (t.get_src_col(), t.get_dst_line(), t.get_dst_col()))
    else {
      continue;
    };
    let key = (target.get_dst_line(), target.get_dst_col());
    match insertions.iter_mut().find(|(l, c, _)| (*l, *c) == key) {
      Some((_, _, texts)) => texts.push(directive.text),
      None => insertions.push((key.0, key.1, vec![directive.text])),
    }
  }
  if insertions.is_empty() {
    return (code, source_map);
  }
  insertions.sort_by_key(|(l, c, _)| (*l, *c));

  // insert the text
  let code_lines = LineIndex::new(&code);
  let mut new_code = String::with_capacity(
    code.len()
      + insertions
        .iter()
        .flat_map(|(_, _, texts)| texts.iter().map(|t| t.len() + 1))
        .sum::<usize>(),
  );
  let mut last = 0;
  for (line, col, texts) in &insertions {
    let offset = code_lines.byte_offset(&code, *line, *col);
    new_code.push_str(&code[last..offset]);
    for text in texts {
      new_code.push_str(text);
      new_code.push('\n');
    }
    last = offset;
  }
  new_code.push_str(&code[last..]);

  // shift the source map's generated positions
  let mut lines_added_prefix = Vec::with_capacity(insertions.len() + 1);
  lines_added_prefix.push(0u32);
  for (_, _, texts) in &insertions {
    let prev = *lines_added_prefix.last().unwrap();
    lines_added_prefix.push(prev + texts.len() as u32);
  }
  let new_tokens = tokens
    .iter()
    .map(|t| {
      let (line, col) = (t.get_dst_line(), t.get_dst_col());
      let index =
        insertions.partition_point(|(l, c, _)| (*l, *c) <= (line, col));
      let new_col = match index.checked_sub(1).map(|i| &insertions[i]) {
        Some((l, c, _)) if *l == line => col - c,
        _ => col,
      };
      Token::new(
        line + lines_added_prefix[index],
        new_col,
        t.get_src_line(),
        t.get_src_col(),
        t.get_source_id(),
        t.get_name_id(),
      )
    })
    .collect::<Vec<_>>();
  let mut parts = source_map.into_parts();
  parts.tokens = new_tokens.into_boxed_slice();
  parts.token_chunks = None;
  (new_code, SourceMap::from_parts(parts))
}

/// Finds the start of the next token after `pos`, skipping whitespace and
/// comments.
fn next_token_start(source: &str, mut pos: usize) -> Option<usize> {
  loop {
    let rest = source.get(pos..)?;
    let trimmed = rest.trim_start();
    pos += rest.len() - trimmed.len();
    if trimmed.starts_with("//") {
      pos += trimmed
        .find(['\n', '\r', '\u{2028}', '\u{2029}'])
        .unwrap_or(trimmed.len());
    } else if let Some(after) = trimmed.strip_prefix("/*") {
      pos += after.find("*/")? + 4;
    } else if trimmed.is_empty() {
      return None;
    } else {
      return Some(pos);
    }
  }
}

/// Line starts computed the same way `oxc_codegen`'s source map builder does
/// (`\n`, `\r\n`, `\r`, U+2028 and U+2029 end a line), with columns counted in
/// UTF-16 code units.
struct LineIndex {
  line_starts: Vec<usize>,
}

impl LineIndex {
  fn new(text: &str) -> Self {
    let mut line_starts = vec![0];
    let bytes = text.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
      match bytes[i] {
        b'\n' => line_starts.push(i + 1),
        b'\r' => {
          if bytes.get(i + 1) == Some(&b'\n') {
            i += 1;
          }
          line_starts.push(i + 1);
        }
        // U+2028 / U+2029 are encoded as E2 80 A8 / E2 80 A9
        0xE2
          if bytes.get(i + 1) == Some(&0x80)
            && matches!(bytes.get(i + 2), Some(0xA8 | 0xA9)) =>
        {
          i += 2;
          line_starts.push(i + 1);
        }
        _ => {}
      }
      i += 1;
    }
    Self { line_starts }
  }

  fn line_and_utf16_col(&self, text: &str, pos: usize) -> (u32, u32) {
    let line = self.line_starts.partition_point(|s| *s <= pos) - 1;
    let col = text[self.line_starts[line]..pos].encode_utf16().count();
    (line as u32, col as u32)
  }

  fn byte_offset(&self, text: &str, line: u32, utf16_col: u32) -> usize {
    let Some(start) = self.line_starts.get(line as usize).copied() else {
      return text.len();
    };
    let mut col = 0;
    for (offset, ch) in text[start..].char_indices() {
      if col >= utf16_col as usize || matches!(ch, '\n' | '\r') {
        return start + offset;
      }
      col += ch.len_utf16();
    }
    text.len()
  }
}

#[cfg(test)]
mod test {
  use std::sync::Arc;

  use deno_ast::MediaType;
  use deno_ast::ModuleSpecifier;
  use deno_ast::ParseParams;
  use deno_ast::oxc::allocator::Allocator;
  use deno_ast::oxc::allocator::CloneIn;

  use super::*;

  fn emit(source: &str) -> FastCheckEmit {
    let allocator = Allocator::default();
    let parsed = deno_ast::parse_module(
      &allocator,
      ParseParams {
        specifier: ModuleSpecifier::parse("file:///mod.ts").unwrap(),
        text: Arc::from(source),
        media_type: MediaType::TypeScript,
        capture_tokens: false,
        scope_analysis: false,
        maybe_source_type: None,
      },
    )
    .unwrap();
    let mut program = parsed.program().clone_in(&allocator);
    emit_program(&allocator, &mut program, "file:///mod.ts")
  }

  fn word_at(text: &str, line: u32, col: u32) -> &str {
    let index = LineIndex::new(text);
    let start = index.byte_offset(text, line, col);
    let rest = &text[start..];
    let end = rest
      .find(|c: char| !(c.is_alphanumeric() || c == '_' || c == '$'))
      .unwrap_or(rest.len());
    &rest[..end]
  }

  /// Every mapped identifier must point at the same identifier in the
  /// original source.
  fn assert_mappings_valid(source: &str, emitted: &FastCheckEmit) {
    let map = SourceMap::from_json_string(&emitted.source_map).unwrap();
    let mut checked = 0;
    for token in map.get_tokens() {
      let original = word_at(source, token.get_src_line(), token.get_src_col());
      if original.is_empty() {
        continue;
      }
      let generated =
        word_at(&emitted.text, token.get_dst_line(), token.get_dst_col());
      assert_eq!(
        generated, original,
        "mapping {token:?} in:\n{}",
        emitted.text
      );
      checked += 1;
    }
    assert!(checked > 0);
  }

  #[test]
  fn keeps_statement_level_directives_once() {
    let source = "// @ts-ignore a\nexport const a: number = 1;\n// @ts-expect-error b\nexport const b: number = 2;\n";
    let emitted = emit(source);
    assert_eq!(
      emitted.text,
      "// @ts-ignore a\nexport const a: number = 1;\n// @ts-expect-error b\nexport const b: number = 2;\n"
    );
    assert_mappings_valid(source, &emitted);
  }

  #[test]
  fn inserts_interior_directives() {
    let source = r#"export interface Base<T extends "a"> { value: T; }
export interface Derived<T extends "a" | "b">
  extends Base<
    // @ts-ignore wider
    T
  >, Base<
    // @ts-expect-error é wider
    T
  > { other: T; }
export const ünicode = "é"; export type X = Base<
  // @ts-ignore third
  "b"
>;
"#;
    let emitted = emit(source);
    assert_eq!(
      emitted.text,
      r#"export interface Base<T extends "a"> {
  value: T;
}
export interface Derived<T extends "a" | "b"> extends Base<// @ts-ignore wider
T>, Base<// @ts-expect-error é wider
T> {
  other: T;
}
export const ünicode = "é";
export type X = Base<// @ts-ignore third
"b">;
"#
    );
    assert_mappings_valid(source, &emitted);
  }

  #[test]
  fn eof_directive_printed_once() {
    let source = "export const a = 1;\n// @ts-ignore trailing\n";
    let emitted = emit(source);
    assert_eq!(
      emitted.text,
      "export const a = 1;\n// @ts-ignore trailing\n"
    );
  }
}
