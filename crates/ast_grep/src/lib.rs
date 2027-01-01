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
//!
//! [`AstGrepRule`] loads ast-grep [YAML rules](https://ast-grep.github.io/reference/yaml.html),
//! which combine patterns with node kinds, regular expressions and relations
//! such as `inside` or `has`. Their `language` must be `erlang`, and their
//! patterns are checked like any other pattern.
//!
//! A pattern given a rewrite template, or a rule with a `fix`, also reports
//! the replacement of each match: metavariables in the template stand for
//! what they matched (`maps:find($K, $M)`).

use std::borrow::Cow;
use std::collections::BTreeSet;
use std::iter;

use ast_grep_config::GlobalRules;
use ast_grep_config::RuleConfig;
pub use ast_grep_config::RuleConfigError as AstGrepRuleError;
pub use ast_grep_config::Severity as AstGrepSeverity;
use ast_grep_core::Language;
use ast_grep_core::Matcher;
use ast_grep_core::Node;
use ast_grep_core::NodeMatch;
use ast_grep_core::Pattern;
use ast_grep_core::PatternError;
use ast_grep_core::matcher::PatternBuilder;
use ast_grep_core::meta_var::MetaVarEnv;
use ast_grep_core::meta_var::MetaVariable;
use ast_grep_core::replacer::Replacer;
use ast_grep_core::tree_sitter::LanguageExt;
use ast_grep_core::tree_sitter::StrDoc;
use ast_grep_core::tree_sitter::TSLanguage;
use elp_syntax::TextRange;
use elp_syntax::TextSize;
use serde::Deserialize;
use thiserror::Error;

/// `$` starts a character literal in Erlang, so a pattern cannot be parsed with
/// its metavariables as written. Before parsing, each metavariable sigil is
/// replaced with this character: an uppercase Latin-1 letter, which turns the
/// metavariable into an Erlang variable (`$X` becomes `ÞX`).
const EXPANDO_CHAR: char = 'Þ';

/// Erlang, as an ast-grep language backed by ELP's tree-sitter grammar.
#[derive(Clone, Copy, Debug, Default, Deserialize)]
#[serde(try_from = "String")]
pub struct Erlang;

#[derive(Debug, Error)]
#[error("unsupported language `{0}`, expected `erlang`")]
pub struct UnsupportedLanguage(String);

/// The `language` of a YAML rule.
impl TryFrom<String> for Erlang {
    type Error = UnsupportedLanguage;

    fn try_from(language: String) -> Result<Self, Self::Error> {
        if language.eq_ignore_ascii_case("erlang") {
            Ok(Erlang)
        } else {
            Err(UnsupportedLanguage(language))
        }
    }
}

impl Language for Erlang {
    /// Rewrites metavariable sigils to [`EXPANDO_CHAR`], see [`rewrite_sigils`].
    fn pre_process_pattern<'q>(&self, query: &'q str) -> Cow<'q, str> {
        if !query.contains('$') {
            return Cow::Borrowed(query);
        }
        Cow::Owned(rewrite_sigils(query))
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

    /// Also called for the patterns of YAML rules, which ast-grep would
    /// otherwise accept with a syntax error or an invalid metavariable.
    fn build_pattern(&self, builder: &PatternBuilder) -> Result<Pattern, PatternError> {
        builder.build(|src| {
            check_pattern(src).map_err(|err| err.to_string())?;
            StrDoc::try_new(src, *self)
        })
    }
}

impl LanguageExt for Erlang {
    fn get_ts_language(&self) -> TSLanguage {
        tree_sitter_erlang::LANGUAGE.into()
    }
}

/// A `$` run is a sigil when it is `$$$`, or when it is followed by an
/// uppercase letter or `_`; any other `$` is left alone, so character literals
/// such as `$a` or `$\n` keep their meaning. `$A` is therefore a metavariable,
/// never the character literal for `A`. Comments, strings and quoted atoms are
/// copied as written: searched files are not rewritten, so a `$` inside them
/// must stay a `$` to match.
fn rewrite_sigils(query: &str) -> String {
    let mut pattern = String::with_capacity(query.len());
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
    pattern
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
    #[error("the rewrite uses `${0}`, which the pattern does not bind")]
    UndefinedRewriteVariable(String),
    #[error("the rewrite uses `{used}`, but the pattern binds `{bound}`")]
    RewriteVariableKind { used: String, bound: String },
}

/// Rejects a pattern, given with its sigils rewritten by [`rewrite_sigils`],
/// that has an invalid metavariable or is not valid Erlang syntax: either
/// would make it silently match nothing. A rewritten metavariable is an
/// Erlang variable starting with [`EXPANDO_CHAR`].
fn check_pattern(rewritten: &str) -> Result<(), AstGrepPatternError> {
    let root = Erlang.ast_grep(rewritten);
    let restore_sigils = |text: &str| text.replace(EXPANDO_CHAR, "$");
    if let Some(invalid) = root.root().dfs().find(|node| {
        let text = node.text();
        node.kind() == "var"
            && text.starts_with(EXPANDO_CHAR)
            && Erlang.extract_meta_var(&text).is_none()
    }) {
        return Err(AstGrepPatternError::MetaVariable(restore_sigils(
            &invalid.text(),
        )));
    }
    if root.root().get_inner_node().has_error() {
        return Err(AstGrepPatternError::Syntax(restore_sigils(rewritten)));
    }
    Ok(())
}

/// A compiled ast-grep pattern for Erlang.
#[derive(Clone)]
pub struct AstGrepPattern {
    source: String,
    pattern: Pattern,
    rewrite: Option<String>,
}

/// A node matching an [`AstGrepPattern`] or an [`AstGrepRule`], with the
/// metavariables it bound.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AstGrepMatch {
    pub range: TextRange,
    /// Sorted by name, then by position.
    pub bindings: Vec<AstGrepBinding>,
    pub rewrite: Option<AstGrepRewrite>,
}

/// What a match is rewritten to, and the range it replaces: the match itself,
/// unless a rule's `fix` expands it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AstGrepRewrite {
    pub range: TextRange,
    pub replacement: String,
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
        check_pattern(&rewrite_sigils(source))?;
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
            rewrite: None,
        })
    }

    /// Rewrites each match with `template`, in which metavariables stand for
    /// what they matched. Every metavariable of `template` must be bound by
    /// the pattern, and as the same kind: an unbound one, or a `$NAME` for a
    /// `$$$NAME` sequence (or the reverse), would be replaced by nothing.
    pub fn try_with_rewrite(self, template: &str) -> Result<Self, AstGrepPatternError> {
        let bound = pattern_captures(&self.source);
        if let Some(used) = template_captures(template)
            .into_iter()
            .filter(|used| !bound.contains(used))
            .min()
        {
            return Err(match bound.iter().find(|b| b.name == used.name) {
                Some(other_kind) => AstGrepPatternError::RewriteVariableKind {
                    used: used.written(),
                    bound: other_kind.written(),
                },
                None => AstGrepPatternError::UndefinedRewriteVariable(used.name),
            });
        }
        Ok(Self {
            rewrite: Some(template.to_owned()),
            ..self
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
            .map(|m| {
                let rewrite = self
                    .rewrite
                    .as_deref()
                    .map(|template| rewrite(&m, &self.pattern, template));
                to_match(text, &m, rewrite)
            })
            .collect()
    }
}

/// A capturing metavariable: `$NAME` binds a single node, `$$$NAME` a
/// sequence. ast-grep looks a template's metavariable up among the bindings
/// of its own kind only.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Capture {
    name: String,
    sequence: bool,
}

impl Capture {
    fn written(&self) -> String {
        let sigils = if self.sequence { "$$$" } else { "$" };
        format!("{sigils}{}", self.name)
    }
}

/// The metavariables a pattern binds.
fn pattern_captures(source: &str) -> BTreeSet<Capture> {
    let root = Erlang.ast_grep(rewrite_sigils(source));
    root.root()
        .dfs()
        .filter(|node| node.kind() == "var")
        .filter_map(|node| match Erlang.extract_meta_var(&node.text())? {
            MetaVariable::Capture(name, _) => Some(Capture {
                name,
                sequence: false,
            }),
            MetaVariable::MultiCapture(name) => Some(Capture {
                name,
                sequence: true,
            }),
            MetaVariable::Dropped(_) | MetaVariable::Multiple => None,
        })
        .collect()
}

/// The metavariables a rewrite template uses, read as ast-grep reads them:
/// a run of `$` (three make a sequence, the rest of a longer run is text)
/// followed by a name of uppercase letters, digits and `_`.
fn template_captures(template: &str) -> Vec<Capture> {
    let mut captures = Vec::new();
    let mut rest = template;
    while let Some(start) = rest.find('$') {
        let from_sigil = &rest[start..];
        let dollars = from_sigil.len() - from_sigil.trim_start_matches('$').len();
        let sigils = dollars.min(3);
        let after_sigils = &from_sigil[sigils..];
        let name_len = after_sigils
            .find(|c: char| !(c.is_ascii_uppercase() || c.is_ascii_digit() || c == '_'))
            .unwrap_or(after_sigils.len());
        if name_len == 0 {
            rest = &from_sigil[1..];
            continue;
        }
        captures.push(Capture {
            name: after_sigils[..name_len].to_owned(),
            sequence: sigils == 3,
        });
        rest = &after_sigils[name_len..];
    }
    captures
}

/// A compiled ast-grep YAML rule for Erlang.
pub struct AstGrepRule(RuleConfig<Erlang>);

/// A node matching an [`AstGrepRule`], with the rule's message for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AstGrepRuleMatch {
    pub matched: AstGrepMatch,
    /// The rule's `message`, with metavariables replaced by what they bound.
    pub message: String,
}

impl AstGrepRule {
    /// Every rule of a YAML document; rules are separated by `---`.
    pub fn from_yaml(yaml: &str) -> Result<Vec<Self>, AstGrepRuleError> {
        let rules = ast_grep_config::from_yaml_string::<Erlang>(yaml, &GlobalRules::default())?;
        Ok(rules.into_iter().map(Self).collect())
    }

    pub fn id(&self) -> &str {
        &self.0.id
    }

    pub fn severity(&self) -> &AstGrepSeverity {
        &self.0.severity
    }

    /// Whether the rule has a `fix` to rewrite its matches with.
    pub fn has_fix(&self) -> bool {
        !self.0.matcher.fixer.is_empty()
    }

    /// Every node of `text` that matches, in pre-order. With several fixes,
    /// the rule's first one rewrites.
    pub fn find_all(&self, text: &str) -> Vec<AstGrepRuleMatch> {
        let root = Erlang.ast_grep(text);
        let matcher = &self.0.matcher;
        root.root()
            .find_all(matcher)
            .map(|m| {
                let rewrite = matcher.fixer.first().map(|fix| rewrite(&m, matcher, fix));
                AstGrepRuleMatch {
                    matched: to_match(text, &m, rewrite),
                    message: self.0.get_message(&m),
                }
            })
            .collect()
    }
}

fn to_match(
    text: &str,
    m: &NodeMatch<'_, StrDoc<Erlang>>,
    rewrite: Option<AstGrepRewrite>,
) -> AstGrepMatch {
    AstGrepMatch {
        range: to_text_range(m.range()),
        bindings: bindings(text, m.get_env()),
        rewrite,
    }
}

fn rewrite(
    m: &NodeMatch<'_, StrDoc<Erlang>>,
    matcher: impl Matcher,
    replacer: &(impl Replacer<StrDoc<Erlang>> + ?Sized),
) -> AstGrepRewrite {
    let range = replacer.get_replaced_range(m, matcher);
    let replacement = replacer.generate_replacement(m);
    AstGrepRewrite {
        range: to_text_range(range),
        replacement: String::from_utf8_lossy(&replacement).into_owned(),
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

    /// Renders every match of the first rule as its text and message.
    fn check_rule(yaml: &str, text: &str, expected: Expect) {
        let rules = AstGrepRule::from_yaml(yaml).expect("rule should compile");
        let actual = rules[0]
            .find_all(text)
            .iter()
            .map(|m| format!("{}\n  {}\n", &text[m.matched.range], m.message))
            .collect::<String>();
        expected.assert_eq(&actual);
    }

    /// Renders every match as its text and what it is rewritten to.
    fn check_rewrite(pattern: &str, template: &str, text: &str, expected: Expect) {
        let pattern = AstGrepPattern::try_new(pattern)
            .expect("pattern should compile")
            .try_with_rewrite(template)
            .expect("rewrite should only use bound metavariables");
        let actual = pattern
            .find_all(text)
            .iter()
            .map(|m| {
                let rewrite = m.rewrite.as_ref().expect("match should have a rewrite");
                format!("{}\n  => {}\n", &text[rewrite.range], rewrite.replacement)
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

    #[test]
    fn rule_inside() {
        check_rule(
            r#"
id: io-format-in-handle-call
language: erlang
severity: warning
message: io:format in handle_call, format string $FMT
rule:
  pattern: io:format($FMT, $$$)
  inside:
    kind: function_clause
    has:
      field: name
      regex: ^handle_call$
    stopBy: end
"#,
            r#"
-module(m).
handle_call(Req, _From, State) ->
    io:format("call ~p", [Req]),
    {reply, ok, State}.
handle_cast(Req, State) ->
    io:format("cast ~p", [Req]),
    {noreply, State}.
"#,
            expect![[r#"
                io:format("call ~p", [Req])
                  io:format in handle_call, format string "call ~p"
            "#]],
        );
    }

    #[test]
    fn rule_kind_and_not() {
        check_rule(
            r#"
id: catch-all-clause
language: erlang
message: catch clause without an exception class
rule:
  kind: catch_clause
  not:
    has:
      kind: try_class
"#,
            r#"
-module(m).
f() ->
    try g()
    catch
        error:badarg -> badarg;
        Reason -> Reason
    end.
"#,
            expect![[r#"
                Reason -> Reason
                  catch clause without an exception class
            "#]],
        );
    }

    #[test]
    fn rule_constraints() {
        check_rule(
            r#"
id: deprecated-now
language: Erlang
message: $F is deprecated
rule:
  pattern: erlang:$F()
constraints:
  F:
    regex: ^(now|get_stacktrace)$
"#,
            r#"
-module(m).
f() -> {erlang:now(), erlang:monotonic_time(), erlang:get_stacktrace()}.
"#,
            expect![[r#"
                erlang:now()
                  now is deprecated
                erlang:get_stacktrace()
                  get_stacktrace is deprecated
            "#]],
        );
    }

    #[test]
    fn rule_wrong_language() {
        let Err(err) = AstGrepRule::from_yaml(
            r#"
id: x
language: elixir
rule:
  pattern: foo()
"#,
        ) else {
            panic!("a rule for another language should be rejected");
        };
        let chain = std::iter::successors(Some(&err as &dyn std::error::Error), |e| e.source())
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(": ");
        expect!["Fail to parse yaml as RuleConfig: unsupported language `elixir`, expected `erlang` at line 2 column 1"].assert_eq(&chain);
    }

    /// A rule pattern with a typo fails to load instead of matching nothing.
    #[test]
    fn rule_invalid_pattern() {
        let errors = ["foo(", "io:format($Fmt)", "f($$$args)"].map(|pattern| {
            let yaml = format!("id: x\nlanguage: erlang\nrule:\n  pattern: {pattern}\n");
            let Err(err) = AstGrepRule::from_yaml(&yaml) else {
                panic!("a rule with an invalid pattern should be rejected: {pattern}");
            };
            std::iter::successors(Some(&err as &dyn std::error::Error), |e| e.source())
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join(": ")
        });
        expect![[r#"
            [
                "Fail to parse yaml as Rule.: `rule` is not configured correctly.: Rule contains invalid pattern matcher.: Fails to parse the pattern query: `the pattern is not valid Erlang syntax: `foo(``",
                "Fail to parse yaml as Rule.: `rule` is not configured correctly.: Rule contains invalid pattern matcher.: Fails to parse the pattern query: ``$Fmt` is not a valid metavariable: after its `$` sigils, a metavariable name has only uppercase letters, digits and `_``",
                "Fail to parse yaml as Rule.: `rule` is not configured correctly.: Rule contains invalid pattern matcher.: Fails to parse the pattern query: ``$$$args` is not a valid metavariable: after its `$` sigils, a metavariable name has only uppercase letters, digits and `_``",
            ]
        "#]].assert_debug_eq(&errors);
    }

    #[test]
    fn rewrite_pattern() {
        check_rewrite(
            "maps:get($K, $M, undefined)",
            "maps:get($K, $M, none)",
            r#"
-module(m).
f(M) -> {maps:get(a, M, undefined), maps:get(b, M)}.
"#,
            expect![[r#"
                maps:get(a, M, undefined)
                  => maps:get(a, M, none)
            "#]],
        );
    }

    #[test]
    fn rewrite_sequence() {
        check_rewrite(
            "io:format($$$ARGS)",
            "io:fwrite($$$ARGS)",
            r#"
-module(m).
f(X) -> io:format("~p~n", [X]).
"#,
            expect![[r#"
                io:format("~p~n", [X])
                  => io:fwrite("~p~n", [X])
            "#]],
        );
    }

    #[test]
    fn rewrite_undefined_variable() {
        let pattern =
            AstGrepPattern::try_new("lists:append($A, $B)").expect("pattern should compile");
        let error = pattern
            .try_with_rewrite("$A ++ $C")
            .err()
            .expect("`$C` is not bound by the pattern");
        expect!["the rewrite uses `$C`, which the pattern does not bind"]
            .assert_eq(&error.to_string());
    }

    #[test]
    fn rewrite_single_for_sequence() {
        let pattern =
            AstGrepPattern::try_new("io:format($$$ARGS)").expect("pattern should compile");
        let error = pattern
            .try_with_rewrite("io:fwrite($ARGS)")
            .err()
            .expect("`$ARGS` is not bound: the pattern binds the sequence `$$$ARGS`");
        expect!["the rewrite uses `$ARGS`, but the pattern binds `$$$ARGS`"]
            .assert_eq(&error.to_string());
    }

    #[test]
    fn rewrite_sequence_for_single() {
        let pattern = AstGrepPattern::try_new("f($A)").expect("pattern should compile");
        let error = pattern
            .try_with_rewrite("g($$$A)")
            .err()
            .expect("`$$$A` is not bound: the pattern binds the single node `$A`");
        expect!["the rewrite uses `$$$A`, but the pattern binds `$A`"]
            .assert_eq(&error.to_string());
    }

    #[test]
    fn rewrite_dollar_runs() {
        let actual = template_captures("f($$A, $$$$B, $$$, $a, $1) ++ $")
            .iter()
            .map(Capture::written)
            .collect::<Vec<_>>();
        expect![[r#"
            [
                "$A",
                "$$$B",
                "$1",
            ]
        "#]]
        .assert_debug_eq(&actual);
    }

    #[test]
    fn rule_fix() {
        let rules = AstGrepRule::from_yaml(
            r#"
id: use-erlang-system-time
language: erlang
message: erlang:now/0 is deprecated
rule:
  pattern: erlang:now()
fix: erlang:system_time(microsecond)
"#,
        )
        .expect("rule should compile");
        let text = "-module(m).\nf() -> erlang:now().\n";
        let actual = rules[0]
            .find_all(text)
            .into_iter()
            .map(|m| {
                m.matched
                    .rewrite
                    .expect("match should have a rewrite")
                    .replacement
            })
            .collect::<Vec<_>>();
        expect![[r#"
            [
                "erlang:system_time(microsecond)",
            ]
        "#]]
        .assert_debug_eq(&actual);
    }
}
