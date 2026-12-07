/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Lossless written inputs for canonical macro expansion.
//! Definition replacements and call arguments remain tokens, including clauses,
//! guards and malformed input. This does not select definitions or expand forms.

use std::ops::Range;
use std::sync::Arc;

use elp_base_db::FileId;
use elp_base_db::InternedFileId;
use elp_base_db::RootQueryDb;
use elp_syntax::AstNode;
use elp_syntax::SmolStr;
use elp_syntax::SyntaxKind;
use elp_syntax::TextRange;
use elp_syntax::TextSize;
use elp_syntax::ast;
use hir::DefineId;
use hir::FormId;
use hir::Name;
use hir::PPDirective;
use hir::form_list::Form;

/// A lossless token measured relative to its physical form.
#[derive(Clone, Debug, PartialEq, Eq)]
struct MacroToken {
    kind: SyntaxKind,
    text: SmolStr,
    range: TextRange,
}

impl MacroToken {
    fn text(&self) -> &str {
        &self.text
    }
}

#[derive(Debug, PartialEq, Eq)]
struct TokenSpan {
    range: TextRange,
    tokens: Range<usize>,
}

#[derive(Debug, PartialEq, Eq)]
struct DefinitionData {
    define: DefineId,
    parameters: Option<Vec<SmolStr>>,
    replacement: TokenSpan,
}

#[derive(Debug, PartialEq, Eq)]
struct ArgumentData {
    spans: Vec<TokenSpan>,
    complete: bool,
}

#[derive(Debug, PartialEq, Eq)]
struct CallData {
    name: Name,
    range: TextRange,
    arguments: Option<ArgumentData>,
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) struct MacroInputData {
    tokens: Vec<MacroToken>,
    /// Populated only for a macro-defining form whose written inputs can be extracted.
    /// Identifies the defined macro by `DefineId` in the owning paired `FormList`;
    /// otherwise `None`.
    definition: Option<DefinitionData>,
    /// Calls in source order, indexed by the offset of their question mark.
    calls: Vec<CallData>,
}

fn form_macro_input(
    db: &dyn RootQueryDb,
    file_id: FileId,
    form_id: FormId<ast::Form>,
) -> Option<Arc<MacroInputData>> {
    form_macro_input_interned(db, InternedFileId::new(db, file_id), form_id)
}

#[salsa::tracked(returns(clone))]
fn form_macro_input_interned(
    db: &dyn RootQueryDb,
    fid: InternedFileId,
    form_id: FormId<ast::Form>,
) -> Option<Arc<MacroInputData>> {
    let file_id = fid.file_id(db);
    let parse = db.parse(file_id);
    let (form_list, form_id_map) = crate::file_form_list_with_source(db, file_id);
    form_id_map.range(form_id)?;
    let form = form_id.get(&parse.tree());
    let start = form.syntax().text_range().start();
    let tokens: Vec<_> = form
        .syntax()
        .descendants_with_tokens()
        .filter_map(|element| element.into_token())
        .map(|token| MacroToken {
            kind: token.kind(),
            text: SmolStr::new(token.text()),
            range: relative(token.text_range(), start),
        })
        .collect();
    let definition = match &form {
        ast::Form::PreprocessorDirective(ast::PreprocessorDirective::PpDefine(define)) => {
            form_id_map
                .lowered_form(form_id)
                .and_then(|idx| match form_list.get(idx) {
                    Form::PPDirective(PPDirective::Define(id)) => {
                        definition_data(*id, define, &tokens, start)
                    }
                    _ => None,
                })
        }
        _ => None,
    };
    let limit = tokens
        .iter()
        .rfind(|token| !token.kind.is_trivia())
        .filter(|token| matches!(token.kind, SyntaxKind::ANON_DOT | SyntaxKind::ANON_SEMI))
        .map_or(tokens.len(), |token| {
            tokens.partition_point(|candidate| candidate.range.start() < token.range.start())
        });
    let mut calls: Vec<CallData> = Vec::new();
    for (question, token) in tokens.iter().enumerate() {
        db.unwind_if_revision_cancelled();
        let Some(name_index) = macro_name_index(&tokens, question) else {
            continue;
        };
        let name = Name::resolve(tokens[name_index].text());
        let mut end = tokens[name_index].range.end();
        let arguments = next_non_trivia_index(&tokens, name_index)
            .filter(|&opening| opening < limit && tokens[opening].kind == SyntaxKind::ANON_LPAREN)
            .map(|opening| {
                let scanned = scan_macro_arguments(&tokens, opening, limit);
                end = tokens[scanned.call_end - 1].range.end();
                ArgumentData {
                    spans: scanned
                        .argument_ranges
                        .into_iter()
                        .map(|indices| token_span(&tokens, indices))
                        .collect(),
                    complete: scanned.closing_index.is_some(),
                }
            });
        let range = TextRange::new(token.range.start(), end);
        calls.push(CallData {
            name,
            range,
            arguments,
        });
    }
    Some(Arc::new(MacroInputData {
        tokens,
        definition,
        calls,
    }))
}

fn relative(range: TextRange, start: TextSize) -> TextRange {
    TextRange::new(range.start() - start, range.end() - start)
}

fn definition_data(
    define_id: DefineId,
    define: &ast::PpDefine,
    tokens: &[MacroToken],
    form_start: TextSize,
) -> Option<DefinitionData> {
    let lhs = define.lhs()?;
    let parameters = lhs.args().map(|args| {
        args.args()
            .map(|parameter| SmolStr::new(parameter.syntax().text().to_string()))
            .collect()
    });
    let lhs_end = lhs.syntax().text_range().end() - form_start;
    let separator = tokens
        .iter()
        .position(|token| token.kind == SyntaxKind::ANON_COMMA && token.range.start() >= lhs_end)?;
    let replacement_end = define
        .replacement()
        .map_or(tokens[separator].range.end(), |replacement| {
            replacement.syntax().text_range().end() - form_start
        });
    let end = tokens
        .iter()
        .enumerate()
        .skip(separator + 1)
        .find(|(_, token)| {
            token.range.start() >= replacement_end
                && matches!(token.kind, SyntaxKind::ANON_RPAREN | SyntaxKind::ANON_DOT)
        })
        .map_or(tokens.len(), |(index, _)| index);
    Some(DefinitionData {
        define: define_id,
        parameters,
        replacement: token_span(tokens, separator + 1..end),
    })
}

fn token_span(tokens: &[MacroToken], indices: Range<usize>) -> TokenSpan {
    let start = tokens[indices.start - 1].range.end();
    let end = tokens.get(indices.end).map_or_else(
        || tokens.last().map_or(start, |token| token.range.end()),
        |token| token.range.start(),
    );
    TokenSpan {
        range: TextRange::new(start, end),
        tokens: indices,
    }
}

pub(super) trait MacroTokenLike {
    fn kind(&self) -> SyntaxKind;
    fn text(&self) -> &str;
}

impl MacroTokenLike for MacroToken {
    fn kind(&self) -> SyntaxKind {
        self.kind
    }

    fn text(&self) -> &str {
        &self.text
    }
}

fn macro_name_index<T: MacroTokenLike>(tokens: &[T], question: usize) -> Option<usize> {
    if tokens[question].kind() != SyntaxKind::ANON_QMARK
        || tokens[..question]
            .iter()
            .rfind(|token| !token.kind().is_trivia())
            .is_some_and(|token| token.kind() == SyntaxKind::ANON_QMARK)
    {
        return None;
    }
    next_non_trivia_index(tokens, question)
        .filter(|&index| matches!(tokens[index].kind(), SyntaxKind::ATOM | SyntaxKind::VAR))
}

fn next_non_trivia_index<T: MacroTokenLike>(tokens: &[T], index: usize) -> Option<usize> {
    tokens[index + 1..]
        .iter()
        .position(|token| !token.kind().is_trivia())
        .map(|offset| index + offset + 1)
}

struct ScannedArguments {
    argument_ranges: Vec<Range<usize>>,
    closing_index: Option<usize>,
    call_end: usize,
}

enum ExpectedClose {
    Token(SyntaxKind),
    FunHead,
}

fn scan_macro_arguments<T: MacroTokenLike>(
    tokens: &[T],
    opening: usize,
    limit: usize,
) -> ScannedArguments {
    let mut expected_closes = Vec::new();
    let mut argument_ranges = Vec::new();
    let mut argument_start = opening + 1;
    let mut call_end = opening + 1;
    let mut closing_index = None;
    let mut saw_separator = false;
    let mut index = opening + 1;
    while index < limit.min(tokens.len()) {
        let token = &tokens[index];
        if !token.kind().is_trivia() {
            call_end = index + 1;
        }
        if matches!(expected_closes.last(), Some(ExpectedClose::FunHead)) {
            // EPP decides whether `fun(...)` opens a block after its parentheses.
            match token.kind() {
                SyntaxKind::ANON_WHEN | SyntaxKind::ANON_DASH_GT => {
                    expected_closes.pop();
                    expected_closes.push(ExpectedClose::Token(SyntaxKind::ANON_END));
                }
                SyntaxKind::ANON_COMMA | SyntaxKind::ANON_RPAREN => {
                    expected_closes.pop();
                }
                _ => {}
            }
        }
        if expected_closes.is_empty() {
            match token.kind() {
                SyntaxKind::ANON_COMMA => {
                    argument_ranges.push(argument_start..index);
                    argument_start = index + 1;
                    saw_separator = true;
                    index += 1;
                    continue;
                }
                SyntaxKind::ANON_RPAREN => {
                    if saw_separator || has_non_trivia(&tokens[argument_start..index]) {
                        argument_ranges.push(argument_start..index);
                    }
                    closing_index = Some(index);
                    break;
                }
                _ => {}
            }
        }
        if let Some(close) = opening_delimiter(tokens, index) {
            expected_closes.push(close);
        } else if matches!(expected_closes.last(), Some(ExpectedClose::Token(close)) if *close == token.kind())
        {
            expected_closes.pop();
        }
        index += 1;
    }
    if closing_index.is_none() && (saw_separator || has_non_trivia(&tokens[argument_start..index]))
    {
        argument_ranges.push(argument_start..index);
    }
    ScannedArguments {
        argument_ranges,
        closing_index,
        call_end,
    }
}

fn has_non_trivia<T: MacroTokenLike>(tokens: &[T]) -> bool {
    tokens.iter().any(|token| !token.kind().is_trivia())
}

fn opening_delimiter<T: MacroTokenLike>(tokens: &[T], index: usize) -> Option<ExpectedClose> {
    let token = &tokens[index];
    match token.kind() {
        SyntaxKind::ANON_LPAREN => Some(SyntaxKind::ANON_RPAREN),
        SyntaxKind::ANON_LBRACK => Some(SyntaxKind::ANON_RBRACK),
        SyntaxKind::ANON_LBRACE => Some(SyntaxKind::ANON_RRACE),
        SyntaxKind::ANON_LT_LT => Some(SyntaxKind::ANON_GT_GT),
        SyntaxKind::ANON_BEGIN
        | SyntaxKind::ANON_IF
        | SyntaxKind::ANON_CASE
        | SyntaxKind::ANON_MAYBE
        | SyntaxKind::ANON_RECEIVE
        | SyntaxKind::ANON_TRY => Some(SyntaxKind::ANON_END),
        SyntaxKind::ANON_FUN => return fun_delimiter(tokens, index),
        // Native `elp_epp:macro_arg/3` treats reserved `cond` as an unconditional
        // block opener. Keep that behaviour rather than treating it as an atom.
        _ if token.text() == "cond" => Some(SyntaxKind::ANON_END),
        _ => None,
    }
    .map(ExpectedClose::Token)
}

fn fun_delimiter<T: MacroTokenLike>(tokens: &[T], index: usize) -> Option<ExpectedClose> {
    let mut following = tokens[index + 1..]
        .iter()
        .filter(|token| !token.kind().is_trivia());
    match following.next().map(MacroTokenLike::kind) {
        Some(SyntaxKind::ANON_LPAREN) => Some(ExpectedClose::FunHead),
        Some(SyntaxKind::VAR)
            if following.next().map(MacroTokenLike::kind) == Some(SyntaxKind::ANON_LPAREN) =>
        {
            Some(ExpectedClose::Token(SyntaxKind::ANON_END))
        }
        _ => None,
    }
}

mod context;
pub use context::BuiltInMacroKind;
pub use context::ExpandedForm;
pub use context::ExpandedFunctionClause;
pub use context::ExpandedProjection;
pub use context::ExpandedTokenId;
pub use context::ExpandedTokenOrigin;
pub use context::ExpansionError;
pub use context::ExpansionId;
pub use context::FormExpansion;
pub use context::LocalFunctionDefinitions;
pub use context::MacroBoundary;
pub use context::MacroBoundaryIndex;
pub use context::MacroBoundaryKind;
pub use context::MacroContextError;
pub use context::ParsedExpandedForm;
pub use context::ParsedProjection;
pub use context::include_depth_errors;
pub(crate) use context::local_function_definitions;
pub use context::macro_directive_errors;
pub use context::test_only_form_ranges;

#[cfg(test)]
mod tests;
