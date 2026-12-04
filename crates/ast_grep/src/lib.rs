/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Structural search with [ast-grep](https://ast-grep.github.io) patterns.
//!
//! ast-grep matches patterns against a tree-sitter syntax tree. ELP parses
//! Erlang with a tree-sitter grammar, so [`Erlang`] hands that same grammar to
//! ast-grep as a custom language: no grammar is loaded at runtime.
//!
//! Patterns follow the ast-grep syntax: `$NAME` matches a single node,
//! `$$$NAME` a possibly empty sequence of nodes, and `$_` / `$$$` match
//! without capturing. As in ast-grep, a metavariable name has only uppercase
//! letters, digits and `_`: a pattern with a name such as `$Fmt` is rejected.
//! A `$` inside a comment, a string (sigil and triple-quoted strings included)
//! or a quoted atom is matched literally. A pattern is either a single form
//! (`-behaviour($B).`) or a single expression without a trailing `.`
//! (`io:format($FMT, $ARGS)`): a pattern with several is rejected.

use std::borrow::Cow;
use std::iter;

use ast_grep_core::Language;
use ast_grep_core::Node;
use ast_grep_core::Pattern;
use ast_grep_core::PatternError;
use ast_grep_core::matcher::PatternBuilder;
use ast_grep_core::meta_var::MetaVarEnv;
use ast_grep_core::meta_var::MetaVariable;
use ast_grep_core::tree_sitter::LanguageExt;
use ast_grep_core::tree_sitter::StrDoc;
use ast_grep_core::tree_sitter::TSLanguage;
use elp_syntax::TextRange;
use elp_syntax::TextSize;
use thiserror::Error;

/// `$` starts a character literal in Erlang, so a pattern cannot be parsed with
/// its metavariables as written. Before parsing, each metavariable sigil is
/// replaced with this character: an uppercase Latin-1 letter, which turns the
/// metavariable into an Erlang variable (`$X` becomes `ÞX`).
const EXPANDO_CHAR: char = 'Þ';

/// Erlang, as an ast-grep language backed by ELP's tree-sitter grammar.
#[derive(Clone, Copy, Debug, Default)]
pub struct Erlang;

impl Language for Erlang {
    /// Rewrites metavariable sigils to [`EXPANDO_CHAR`], see [`rewrite_sigils`].
    fn pre_process_pattern<'q>(&self, query: &'q str) -> Cow<'q, str> {
        if !query.contains('$') {
            return Cow::Borrowed(query);
        }
        Cow::Owned(rewrite_sigils(query).pattern)
    }

    fn expando_char(&self) -> char {
        EXPANDO_CHAR
    }

    fn kind_to_id(&self, kind: &str) -> u16 {
        self.get_ts_language().id_for_node_kind(kind, true)
    }

    fn field_to_id(&self, field: &str) -> Option<u16> {
        self.get_ts_language()
            .field_id_for_name(field)
            .map(|id| id.get())
    }

    fn build_pattern(&self, builder: &PatternBuilder) -> Result<Pattern, PatternError> {
        builder.build(|src| StrDoc::try_new(src, *self))
    }
}

impl LanguageExt for Erlang {
    fn get_ts_language(&self) -> TSLanguage {
        tree_sitter_erlang::LANGUAGE.into()
    }
}

/// A pattern with its metavariable sigils rewritten to [`EXPANDO_CHAR`].
struct RewrittenPattern {
    pattern: String,
    /// Each metavariable as written, sigils included (`$X`, `$$$ARGS`).
    metavariables: Vec<String>,
}

/// A `$` run is a sigil when it is `$$$`, or when it is followed by an
/// uppercase letter or `_`; any other `$` is left alone, so character literals
/// such as `$a` or `$\n` keep their meaning. `$A` is therefore a metavariable,
/// never the character literal for `A`. Comments, strings and quoted atoms are
/// copied as written: searched files are not rewritten, so a `$` inside them
/// must stay a `$` to match.
fn rewrite_sigils(query: &str) -> RewrittenPattern {
    let mut pattern = String::with_capacity(query.len());
    let mut metavariables = Vec::new();
    let mut rest = query;
    while !rest.is_empty() {
        let after_dollars = rest.trim_start_matches('$');
        let dollars = rest.len() - after_dollars.len();
        if dollars == 3
            || (dollars > 0
                && after_dollars.starts_with(|c: char| c.is_ascii_uppercase() || c == '_'))
        {
            let name_len = after_dollars
                .find(|c: char| !(c.is_ascii_alphanumeric() || matches!(c, '_' | '@')))
                .unwrap_or(after_dollars.len());
            pattern.extend(iter::repeat_n(EXPANDO_CHAR, dollars));
            pattern.push_str(&after_dollars[..name_len]);
            metavariables.push(rest[..dollars + name_len].to_owned());
            rest = &after_dollars[name_len..];
            continue;
        }
        let len = match dollars {
            0 => literal_len(rest),
            // An odd run ends with a character literal, whose character
            // (`$"`, `$'`, `$%`, `$\"`) must not open a string, a quoted
            // atom or a comment.
            _ if dollars % 2 == 1 => dollars + char_literal_len(after_dollars),
            _ => dollars,
        };
        pattern.push_str(&rest[..len]);
        rest = &rest[len..];
    }
    RewrittenPattern {
        pattern,
        metavariables,
    }
}

/// The length of the character of a character literal, after its `$`.
fn char_literal_len(text: &str) -> usize {
    match text.strip_prefix('\\') {
        Some(escaped) => 1 + escape_len(escaped),
        None => text.chars().next().map_or(0, char::len_utf8),
    }
}

/// The length of the escape sequence `text` starts with, after its `\`. As in
/// the tree-sitter grammar: `^` and one character, `x` with two hex digits or
/// with hex digits in braces, one to three octal digits, or one character.
fn escape_len(text: &str) -> usize {
    let bytes = text.as_bytes();
    let hex_digits = |from: usize| {
        bytes[from..]
            .iter()
            .take_while(|b| b.is_ascii_hexdigit())
            .count()
    };
    match bytes.first() {
        None => 0,
        Some(b'^') => 1 + text[1..].chars().next().map_or(0, char::len_utf8),
        Some(b'x') if bytes.get(1) == Some(&b'{') => {
            let digits = hex_digits(2);
            if digits > 0 && bytes.get(2 + digits) == Some(&b'}') {
                3 + digits
            } else {
                1
            }
        }
        Some(b'x') if hex_digits(1) >= 2 => 3,
        Some(b'0'..=b'7') => bytes
            .iter()
            .take(3)
            .take_while(|b| matches!(b, b'0'..=b'7'))
            .count(),
        Some(_) => text.chars().next().map_or(0, char::len_utf8),
    }
}

/// The length of the comment, string or quoted atom `text` starts with, or of
/// its first character.
fn literal_len(text: &str) -> usize {
    match text.as_bytes().first() {
        None => 0,
        Some(b'%') => text.find('\n').unwrap_or(text.len()),
        Some(b'"' | b'\'') => quoted_len(text, true),
        Some(b'~') => {
            // Sigil strings: `~b` and `~s` (or no prefix) process escapes,
            // the verbatim `~B` and `~S` only escape their closing delimiter.
            let (prefix, escapes) = match text.as_bytes().get(1) {
                Some(b'b' | b's') => (2, true),
                Some(b'B' | b'S') => (2, false),
                _ => (1, true),
            };
            prefix + quoted_len(&text[prefix..], escapes)
        }
        Some(_) => text.chars().next().map_or(0, char::len_utf8),
    }
}

/// The length of the string `text` starts with: a triple-quoted string, or
/// the text from an opening delimiter to its closing one. Zero when `text`
/// does not start with a delimiter. With `escapes`, a `\` starts an escape
/// sequence (see [`escape_len`]); without, like the tree-sitter grammar's
/// verbatim sigil strings, it only escapes the closing delimiter.
fn quoted_len(text: &str, escapes: bool) -> usize {
    if let Some(len) = triple_quoted_len(text) {
        return len;
    }
    let Some(open) = text.chars().next() else {
        return 0;
    };
    let close = match open {
        '(' => ')',
        '[' => ']',
        '{' => '}',
        '<' => '>',
        '/' | '|' | '\'' | '"' | '`' | '#' => open,
        _ => return 0,
    };
    let mut i = open.len_utf8();
    while let Some(c) = text[i..].chars().next() {
        if c == '\\' {
            let escaped = &text[i + 1..];
            i += 1 + if escapes {
                escape_len(escaped)
            } else if escaped.starts_with(close) {
                close.len_utf8()
            } else {
                0
            };
            continue;
        }
        i += c.len_utf8();
        if c == close {
            return i;
        }
    }
    text.len()
}

/// The length of the triple-quoted string `text` starts with. It opens with
/// three or more `"` ending their line, and closes at the first line holding
/// the same `"` run after optional whitespace. Like the tree-sitter grammar,
/// anything else is not a triple-quoted string.
fn triple_quoted_len(text: &str) -> Option<usize> {
    let quotes = text.len() - text.trim_start_matches('"').len();
    if quotes < 3 {
        return None;
    }
    let (opening, body) = text[quotes..].split_once('\n')?;
    if !opening.trim().is_empty() {
        return None;
    }
    let mut offset = text.len() - body.len();
    for line in body.split_inclusive('\n') {
        let content = line.trim_start();
        if content.starts_with(&text[..quotes]) {
            return Some(offset + line.len() - content.len() + quotes);
        }
        offset += line.len();
    }
    None
}

#[derive(Debug, Error)]
pub enum AstGrepPatternError {
    #[error(transparent)]
    Invalid(PatternError),
    #[error("the pattern is not valid Erlang syntax: `{0}`")]
    Syntax(String),
    #[error("the pattern has no Erlang code: `{0}`")]
    Empty(String),
    #[error("the pattern must be a single expression or form, not several: `{0}`")]
    MultipleNodes(String),
    #[error(
        "`{0}` is not a valid metavariable: after its `$` sigils, a metavariable name has only uppercase letters, digits and `_`"
    )]
    MetaVariable(String),
}

/// A compiled ast-grep pattern for Erlang.
#[derive(Clone)]
pub struct AstGrepPattern {
    source: String,
    pattern: Pattern,
}

/// A node matching an [`AstGrepPattern`], with the metavariables it bound.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AstGrepMatch {
    pub range: TextRange,
    /// Sorted by name, then by position.
    pub bindings: Vec<AstGrepBinding>,
}

/// The text a metavariable bound to. A `$$$NAME` sequence binds the text
/// from its first node to its last one; an empty sequence binds nothing.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AstGrepBinding {
    /// The metavariable name, without its `$` sigils.
    pub name: String,
    pub text: String,
    pub range: TextRange,
}

impl AstGrepPattern {
    pub fn try_new(source: &str) -> Result<Self, AstGrepPatternError> {
        let rewritten = rewrite_sigils(source);
        if let Some(invalid) = rewritten.metavariables.into_iter().find(|metavariable| {
            Erlang
                .extract_meta_var(&metavariable.replace('$', &EXPANDO_CHAR.to_string()))
                .is_none()
        }) {
            return Err(AstGrepPatternError::MetaVariable(invalid));
        }
        if Erlang
            .ast_grep(&rewritten.pattern)
            .root()
            .get_inner_node()
            .has_error()
        {
            return Err(AstGrepPatternError::Syntax(source.to_owned()));
        }
        // ast-grep reports errors with the rewritten pattern: name the
        // pattern as written instead.
        let pattern = Pattern::try_new(source, Erlang).map_err(|err| match err {
            PatternError::Parse(_) => AstGrepPatternError::Syntax(source.to_owned()),
            PatternError::NoContent(_) => AstGrepPatternError::Empty(source.to_owned()),
            PatternError::MultipleNode(_) => AstGrepPatternError::MultipleNodes(source.to_owned()),
            err => AstGrepPatternError::Invalid(err),
        })?;
        Ok(Self {
            source: source.to_owned(),
            pattern,
        })
    }

    /// The pattern as the user wrote it.
    pub fn source(&self) -> &str {
        &self.source
    }

    /// Every node of `text` that matches, in pre-order: a match nested in
    /// another match is reported too.
    pub fn find_all(&self, text: &str) -> Vec<AstGrepMatch> {
        let root = Erlang.ast_grep(text);
        root.root()
            .find_all(&self.pattern)
            .map(|m| AstGrepMatch {
                range: to_text_range(m.range()),
                bindings: bindings(text, m.get_env()),
            })
            .collect()
    }
}

fn bindings(text: &str, env: &MetaVarEnv<'_, StrDoc<Erlang>>) -> Vec<AstGrepBinding> {
    let mut bindings: Vec<AstGrepBinding> = env
        .get_matched_variables()
        .filter_map(|var| match var {
            MetaVariable::Capture(name, _) => {
                let node = env.get_match(&name)?;
                Some(binding(text, name, node, node))
            }
            MetaVariable::MultiCapture(name) => {
                let nodes = env.get_multiple_matches(&name);
                let (first, last) = (nodes.first()?, nodes.last()?);
                Some(binding(text, name, first, last))
            }
            MetaVariable::Dropped(_) | MetaVariable::Multiple => None,
        })
        .collect();
    bindings.sort_by(|a, b| {
        a.name
            .cmp(&b.name)
            .then_with(|| a.range.start().cmp(&b.range.start()))
    });
    bindings
}

fn binding(
    text: &str,
    name: String,
    first: &Node<'_, StrDoc<Erlang>>,
    last: &Node<'_, StrDoc<Erlang>>,
) -> AstGrepBinding {
    let range = first.range().start..last.range().end;
    AstGrepBinding {
        name,
        text: text[range.clone()].to_owned(),
        range: to_text_range(range),
    }
}

fn to_text_range(range: std::ops::Range<usize>) -> TextRange {
    let offset = |o: usize| TextSize::from(u32::try_from(o).expect("should fit a file offset"));
    TextRange::new(offset(range.start), offset(range.end))
}

#[cfg(test)]
mod tests {
    use expect_test::Expect;
    use expect_test::expect;

    use super::*;

    /// Renders every match as its text, followed by its bindings.
    fn check(pattern: &str, text: &str, expected: Expect) {
        let pattern = AstGrepPattern::try_new(pattern).expect("pattern should compile");
        let actual = pattern
            .find_all(text)
            .iter()
            .map(|m| {
                let bindings = m
                    .bindings
                    .iter()
                    .map(|b| format!("  {} = {}\n", b.name, b.text))
                    .collect::<String>();
                format!("{}\n{bindings}", &text[m.range])
            })
            .collect::<String>();
        expected.assert_eq(&actual);
    }

    #[test]
    fn pre_process_pattern() {
        let actual = Erlang.pre_process_pattern("f($A, $$B, $$$C, $$$, $_, $a, $$, $\\n)");
        expect!["f(ÞA, ÞÞB, ÞÞÞC, ÞÞÞ, Þ_, $a, $$, $\\n)"].assert_eq(&actual);
    }

    #[test]
    fn remote_call() {
        check(
            "io:format($FMT, $ARGS)",
            r#"
-module(m).
f(X) ->
    io:format("~p", [X]),
    io:format("no args"),
    io:format(user, "~p", [X]).
"#,
            expect![[r#"
                io:format("~p", [X])
                  ARGS = [X]
                  FMT = "~p"
            "#]],
        );
    }

    #[test]
    fn sequence_metavariable() {
        check(
            "lists:foldl($F, $$$REST)",
            r#"
-module(m).
f(L) -> lists:foldl(fun erlang:'+'/2, 0, L).
"#,
            expect![[r#"
                lists:foldl(fun erlang:'+'/2, 0, L)
                  F = fun erlang:'+'/2
                  REST = 0, L
            "#]],
        );
    }

    /// A metavariable used twice only matches identical nodes.
    #[test]
    fn repeated_metavariable() {
        check(
            "$X = $X",
            r#"
-module(m).
f(A, B) ->
    A = A,
    A = B.
"#,
            expect![[r#"
                A = A
                  X = A
            "#]],
        );
    }

    #[test]
    fn form_pattern() {
        check(
            "-behaviour($B).",
            r#"
-module(m).
-behaviour(gen_server).
"#,
            expect![[r#"
                -behaviour(gen_server).
                  B = gen_server
            "#]],
        );
    }

    #[test]
    fn character_literal_is_not_a_metavariable() {
        check(
            "f($a)",
            r#"
-module(m).
g() -> f($a), f($b).
"#,
            expect![[r#"
                f($a)
            "#]],
        );
    }

    #[test]
    fn invalid_pattern() {
        let Err(err) = AstGrepPattern::try_new("foo(") else {
            panic!("an unbalanced pattern should be rejected");
        };
        expect!["the pattern is not valid Erlang syntax: `foo(`"].assert_eq(&err.to_string());
    }

    #[test]
    fn pre_process_pattern_skips_strings_and_quoted_atoms() {
        let actual = Erlang.pre_process_pattern(r#"f("$A \" $B", '$C', $", $', $\", $D)"#);
        expect![[r#"f("$A \" $B", '$C', $", $', $\", ÞD)"#]].assert_eq(&actual);
    }

    /// A `$` inside a string is matched literally, not as a metavariable.
    #[test]
    fn dollar_in_string() {
        check(
            r#"io:format("cost: $X", $ARGS)"#,
            r#"
-module(m).
f(A) ->
    io:format("cost: $X", [A]),
    io:format("cost: ~p", [A]).
"#,
            expect![[r#"
                io:format("cost: $X", [A])
                  ARGS = [A]
            "#]],
        );
    }

    #[test]
    fn pre_process_pattern_skips_comments_and_sigil_strings() {
        let actual = Erlang
            .pre_process_pattern(r#"f(~s[$A \] $B], ~S"$C\"", ~"$D", ~b<$E>, $%, $F) % it's $G"#);
        expect![[r#"f(~s[$A \] $B], ~S"$C\"", ~"$D", ~b<$E>, $%, ÞF) % it's $G"#]]
            .assert_eq(&actual);
    }

    /// A verbatim sigil string does not process escapes, but an escaped
    /// closing delimiter stays inside it.
    #[test]
    fn pre_process_pattern_verbatim_sigil_escaped_delimiter() {
        let actual = Erlang.pre_process_pattern(r#"f(~S"a\" $A", ~B(\n $B\)), ~S[\\]$C], $D)"#);
        expect![[r#"f(~S"a\" $A", ~B(\n $B\)), ~S[\\]$C], ÞD)"#]].assert_eq(&actual);
    }

    /// Multi-character escapes (`\^X`, `\x{...}`) stay inside their string or
    /// character literal, even when they hold its closing delimiter.
    #[test]
    fn pre_process_pattern_multi_character_escapes() {
        let actual = Erlang.pre_process_pattern(
            r#"f(~s{cost \x{24} $A}, "a\^" $B", "\x22 $C", $\^", $\x{22}, "\101 $D", $E)"#,
        );
        expect![[r#"f(~s{cost \x{24} $A}, "a\^" $B", "\x22 $C", $\^", $\x{22}, "\101 $D", ÞE)"#]]
            .assert_eq(&actual);
    }

    #[test]
    fn dollar_in_string_after_multi_character_escape() {
        check(
            r#"f(~s{cost \x{24} $A}, $B)"#,
            r#"
-module(m).
g(X) -> f(~s{cost \x{24} $A}, X), f(~s{cost \x{24} $B}, X).
"#,
            expect![[r#"
                f(~s{cost \x{24} $A}, X)
                  B = X
            "#]],
        );
    }

    #[test]
    fn dollar_in_verbatim_sigil_string_with_escaped_delimiter() {
        check(
            r#"f(~S"a\" $A", $B)"#,
            r#"
-module(m).
g(X) -> f(~S"a\" $A", X), f(~S"a\" $B", X).
"#,
            expect![[r#"
                f(~S"a\" $A", X)
                  B = X
            "#]],
        );
    }

    #[test]
    fn pre_process_pattern_skips_triple_quoted_strings() {
        let actual = Erlang
            .pre_process_pattern("f(\"\"\"\n  say \"$A\"\n  \"\"\", ~S\"\"\"\"\n$B\n\"\"\"\", $C)");
        expect!["f(\"\"\"\n  say \"$A\"\n  \"\"\", ~S\"\"\"\"\n$B\n\"\"\"\", ÞC)"]
            .assert_eq(&actual);
    }

    /// A `$` inside a sigil string is matched literally, not as a metavariable.
    #[test]
    fn dollar_in_sigil_string() {
        check(
            r#"io:format(~s[cost: $X], $ARGS)"#,
            r#"
-module(m).
f(A) ->
    io:format(~s[cost: $X], [A]),
    io:format(~s[cost: ~p], [A]).
"#,
            expect![[r#"
                io:format(~s[cost: $X], [A])
                  ARGS = [A]
            "#]],
        );
    }

    #[test]
    fn multiple_forms_are_rejected() {
        let Err(err) = AstGrepPattern::try_new("-behaviour($A). -behaviour($B).") else {
            panic!("a pattern with several forms should be rejected");
        };
        expect!["the pattern must be a single expression or form, not several: `-behaviour($A). -behaviour($B).`"]
            .assert_eq(&err.to_string());
    }

    #[test]
    fn lowercase_metavariable_is_rejected() {
        let errors = ["io:format($Fmt)", "f($$$args)"].map(|pattern| {
            let Err(err) = AstGrepPattern::try_new(pattern) else {
                panic!("a metavariable with a lowercase name should be rejected: {pattern}");
            };
            err.to_string()
        });
        expect![[r#"
            [
                "`$Fmt` is not a valid metavariable: after its `$` sigils, a metavariable name has only uppercase letters, digits and `_`",
                "`$$$args` is not a valid metavariable: after its `$` sigils, a metavariable name has only uppercase letters, digits and `_`",
            ]
        "#]]
        .assert_debug_eq(&errors);
    }
}
