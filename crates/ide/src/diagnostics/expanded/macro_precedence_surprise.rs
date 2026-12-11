/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

// Diagnostic: macro-precedence
//
// Warn when macro expansion changes expression grouping across a written
// macro call or argument boundary.

use elp_hir_expanded::macro_input::ExpansionError;
use elp_hir_expanded::macro_input::MacroBoundary;
use elp_hir_expanded::macro_input::MacroBoundaryIndex;
use elp_hir_expanded::macro_input::MacroBoundaryKind;
use elp_hir_expanded::macro_input::ParsedExpandedForm;
use elp_hir_expanded::macro_input::ParsedProjection;
use elp_hir_expanded::source::SourceRangePurpose;
use elp_ide_db::assists::Assist;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::elp_base_db::RootQueryDb;
use elp_syntax::SyntaxKind;
use elp_syntax::SyntaxNode;
use elp_syntax::TextRange;
use elp_syntax::algo;
use elp_syntax::ast;
use elp_syntax::ast::AstNode;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use itertools::Itertools;

use super::ExpandedDatabase;
use super::ExpandedGenericLinter;
use super::ExpandedLinterContext;
use crate::diagnostics::GenericLinterMatchContext;
use crate::diagnostics::macro_precedence_surprise::MacroPrecedenceSurpriseLinter;
use crate::diagnostics::macro_precedence_surprise::macro_argument_fix;
use crate::diagnostics::macro_precedence_surprise::macro_call_fix;

impl ExpandedGenericLinter for MacroPrecedenceSurpriseLinter {
    type Context = PrecedenceFix;

    fn matches(&self, ctx: &ExpandedLinterContext<'_>) -> Vec<PrecedenceMatch> {
        let forms = ctx.parsed_forms(|kind| {
            !matches!(
                kind,
                Some(
                    SyntaxKind::PP_DEFINE
                        | SyntaxKind::PP_IF
                        | SyntaxKind::PP_IFDEF
                        | SyntaxKind::PP_IFNDEF
                        | SyntaxKind::PP_ELIF
                        | SyntaxKind::PP_ELSE
                        | SyntaxKind::PP_ENDIF
                )
            )
        });
        let mut matches: Vec<_> = forms
            .filter_map(|parsed| ctx.form_result(boundary_escapes(ctx.db, ctx.file_id, &parsed)))
            .flatten()
            .collect();
        let argument_ranges: Vec<_> = matches
            .iter()
            .filter(|matched| matches!(matched.context, PrecedenceFix::Argument(_)))
            .map(|matched| matched.range.range)
            .collect();
        matches.retain(|matched| {
            let range = matched.range.range;
            !matches!(
                matched.context,
                PrecedenceFix::Call(_) | PrecedenceFix::UnparenthesizableCall
            ) || !argument_ranges
                .iter()
                .any(|argument| *argument != range && range.contains_range(*argument))
        });
        let mut by_range = FxHashMap::<TextRange, usize>::default();
        let mut unique = Vec::<PrecedenceMatch>::new();
        for matched in matches {
            let range = matched.range.range;
            if let Some(&index) = by_range.get(&range) {
                if let (PrecedenceFix::Argument(existing), PrecedenceFix::Argument(arg_ranges)) =
                    (&mut unique[index].context, matched.context)
                {
                    for arg_range in arg_ranges {
                        if !existing.contains(&arg_range) {
                            existing.push(arg_range);
                        }
                    }
                }
            } else {
                by_range.insert(range, unique.len());
                unique.push(matched);
            }
        }
        unique
    }

    fn fixes(
        &self,
        context: &Self::Context,
        range: TextRange,
        ctx: &ExpandedLinterContext<'_>,
    ) -> Option<Vec<Assist>> {
        match context {
            PrecedenceFix::ReportOnly | PrecedenceFix::UnparenthesizableCall => None,
            PrecedenceFix::Call(call_range) => {
                Some(vec![macro_call_fix(ctx.file_id, range, *call_range)])
            }
            PrecedenceFix::Argument(arg_ranges) => {
                Some(vec![macro_argument_fix(ctx.file_id, range, arg_ranges)])
            }
        }
    }
}

pub(super) enum PrecedenceFix {
    Call(TextRange),
    Argument(Vec<TextRange>),
    ReportOnly,
    UnparenthesizableCall,
}

type PrecedenceMatch = GenericLinterMatchContext<PrecedenceFix>;

#[derive(Clone, Copy, PartialEq, Eq)]
enum OperatorKind {
    Binary,
    Match,
    Unary,
}

struct Operator {
    kind: OperatorKind,
    token: TextRange,
    expression: TextRange,
    sealing_parentheses: Vec<(TextRange, TextRange)>,
    in_pattern: bool,
}

struct Escape<'form> {
    boundary: &'form MacroBoundary<'form>,
    written: FileRange,
    source: FileRange,
    occurrence: TextRange,
    operator: Operator,
    match_in_pattern: bool,
}

fn in_pattern(node: &SyntaxNode) -> bool {
    fn contains(pattern: Option<impl AstNode>, range: TextRange) -> bool {
        pattern.is_some_and(|pattern| pattern.syntax().text_range().contains_range(range))
    }

    let range = node.text_range();
    node.ancestors().skip(1).find_map(|ancestor| {
        Some(match ancestor.kind() {
            SyntaxKind::FUNCTION_CLAUSE => {
                contains(ast::FunctionClause::cast(ancestor)?.args(), range)
            }
            SyntaxKind::FUN_CLAUSE => contains(ast::FunClause::cast(ancestor)?.args(), range),
            SyntaxKind::CR_CLAUSE => contains(ast::CrClause::cast(ancestor)?.pat(), range),
            SyntaxKind::CATCH_CLAUSE => contains(ast::CatchClause::cast(ancestor)?.pat(), range),
            SyntaxKind::GENERATOR => contains(ast::Generator::cast(ancestor)?.lhs(), range),
            SyntaxKind::B_GENERATOR => contains(ast::BGenerator::cast(ancestor)?.lhs(), range),
            SyntaxKind::MAP_GENERATOR => contains(ast::MapGenerator::cast(ancestor)?.lhs(), range),
            SyntaxKind::MATCH_EXPR => {
                return contains(ast::MatchExpr::cast(ancestor)?.lhs(), range).then_some(true);
            }
            SyntaxKind::COND_MATCH_EXPR => {
                return contains(ast::CondMatchExpr::cast(ancestor)?.lhs(), range).then_some(true);
            }
            _ => return None,
        })
    }) == Some(true)
}

fn operators(parsed: &ParsedExpandedForm<'_>) -> Vec<Operator> {
    parsed
        .syntax()
        .descendants()
        .filter_map(ast::Expr::cast)
        .filter_map(|expr| {
            let (kind, token) = match &expr {
                ast::Expr::BinaryOpExpr(binary) => {
                    (OperatorKind::Binary, binary.op()?.1.text_range())
                }
                ast::Expr::MatchExpr(matched) => (
                    OperatorKind::Match,
                    matched
                        .syntax()
                        .children_with_tokens()
                        .filter_map(|element| element.into_token())
                        .find(|token| token.kind() == SyntaxKind::ANON_EQ)?
                        .text_range(),
                ),
                ast::Expr::UnaryOpExpr(unary) => (OperatorKind::Unary, unary.op()?.1.text_range()),
                ast::Expr::CatchExpr(caught) => (
                    OperatorKind::Unary,
                    caught.syntax().first_token()?.text_range(),
                ),
                _ => return None,
            };
            let sealing_parentheses = expr
                .syntax()
                .ancestors()
                .skip(1)
                .filter_map(ast::ParenExpr::cast)
                .filter_map(|paren| {
                    Some((
                        paren.syntax().first_token()?.text_range(),
                        paren.syntax().last_token()?.text_range(),
                    ))
                })
                .collect();
            Some(Operator {
                kind,
                token,
                expression: expr.syntax().text_range(),
                sealing_parentheses,
                in_pattern: in_pattern(expr.syntax()),
            })
        })
        .collect()
}

fn separator_escapes(
    boundaries: &MacroBoundaryIndex<'_>,
    projection: &ParsedProjection<'_>,
    list: &SyntaxNode,
    separator: SyntaxKind,
) -> Result<Vec<PrecedenceMatch>, ExpansionError> {
    let items = list
        .children_with_tokens()
        .filter(|element| !element.kind().is_trivia());
    let mut matches = Vec::new();
    for (left, token, right) in items.tuple_windows() {
        if token.kind() != separator || left.as_node().is_none() || right.as_node().is_none() {
            continue;
        }
        let separator_range = token.text_range();
        let Some(boundary) = boundaries.immediate_boundary(separator_range) else {
            continue;
        };
        let Some(occurrence) = boundaries
            .occurrence_ranges(boundary)?
            .into_iter()
            .find(|range| range.contains_range(separator_range))
        else {
            continue;
        };
        let splits_item = [left.text_range(), right.text_range()]
            .into_iter()
            .any(|item| {
                !occurrence.contains_range(item)
                    && occurrence
                        .intersect(item)
                        .is_some_and(|overlap| !overlap.is_empty())
            });
        if splits_item {
            matches.push(PrecedenceMatch {
                range: projection.expansion_range(boundary.outermost())?,
                context: PrecedenceFix::ReportOnly,
            });
        }
    }
    Ok(matches)
}

fn boundary_escapes(
    db: &ExpandedDatabase,
    file_id: FileId,
    parsed: &ParsedExpandedForm<'_>,
) -> Result<Vec<PrecedenceMatch>, ExpansionError> {
    let projection = parsed.projection();
    let boundaries = parsed.boundary_index();
    if boundaries.is_empty() {
        return Ok(Vec::new());
    }
    let mut exact_expressions = FxHashSet::default();
    let mut matches = Vec::new();
    for node in parsed.syntax().descendants() {
        if ast::Expr::can_cast(node.kind()) {
            exact_expressions.insert(node.text_range());
        }
        let separator = match node.kind() {
            SyntaxKind::GUARD => Some(SyntaxKind::ANON_SEMI),
            SyntaxKind::GUARD_CLAUSE
            | SyntaxKind::CLAUSE_BODY
            | SyntaxKind::BLOCK_EXPR
            | SyntaxKind::TRY_EXPR
            | SyntaxKind::TRY_AFTER
            | SyntaxKind::MAYBE_EXPR => Some(SyntaxKind::ANON_COMMA),
            SyntaxKind::EXPR_ARGS
                if node
                    .parent()
                    .is_some_and(|parent| parent.kind() == SyntaxKind::CALL) =>
            {
                Some(SyntaxKind::ANON_COMMA)
            }
            _ => None,
        };
        if let Some(separator) = separator {
            // A separator splice cannot be parenthesized. Keep this finding
            // ahead of any operator finding at the same call.
            matches.extend(
                separator_escapes(&boundaries, &projection, &node, separator)?
                    .into_iter()
                    .filter(|matched| matched.range.file_id == file_id),
            );
        }
    }
    let mut escapes: Vec<Escape<'_>> = Vec::new();
    for operator in operators(parsed) {
        let Some(boundary) = boundaries.immediate_boundary(operator.token) else {
            continue;
        };
        if projection
            .range(operator.expression, SourceRangePurpose::Substitutable)?
            .is_some()
        {
            continue;
        }
        if matches!(boundary.kind(), MacroBoundaryKind::Argument(_)) {
            let outer = projection.expansion_range(boundary.outermost())?;
            let parse = db.parse(outer.file_id);
            if let Some(call) =
                algo::find_node_at_range::<ast::MacroCallExpr>(parse.tree().syntax(), outer.range)
                && let Some(args) = call.args()
            {
                let mut within_argument = false;
                for argument in args.args() {
                    within_argument |= projection.range_origins_are_within_source(
                        operator.expression,
                        FileRange {
                            file_id: outer.file_id,
                            range: argument.syntax().text_range(),
                        },
                    )?;
                }
                if within_argument {
                    continue;
                }
            }
        }
        let mut sealed = false;
        for &(open, close) in &operator.sealing_parentheses {
            sealed |= parsed.range_is_from_definition(open, boundary)?
                && parsed.range_is_from_definition(close, boundary)?;
        }
        if sealed {
            continue;
        }
        let Some(occurrence) = boundaries
            .occurrence_ranges(boundary)?
            .into_iter()
            .find(|range| range.contains_range(operator.token))
        else {
            continue;
        };
        if exact_expressions.contains(&occurrence) || occurrence.contains_range(operator.expression)
        {
            continue;
        }
        let written = projection.boundary_range(boundary)?;
        let source = projection
            .range(occurrence, SourceRangePurpose::Substitutable)?
            .unwrap_or(written);
        let match_in_pattern = operator.kind == OperatorKind::Match && operator.in_pattern;
        if let Some(existing) = escapes.iter_mut().find(|escape| {
            escape.written == written
                && escape.boundary.kind() == boundary.kind()
                && escape.occurrence == occurrence
        }) {
            existing.match_in_pattern |= match_in_pattern;
            if operator.expression.len() < existing.operator.expression.len() {
                existing.operator = operator;
            }
        } else {
            escapes.push(Escape {
                boundary,
                written,
                source,
                occurrence,
                operator,
                match_in_pattern,
            });
        }
    }
    for escape in escapes {
        let outer = projection.expansion_range(escape.boundary.outermost())?;
        if outer.file_id != file_id || escape.source.file_id != file_id {
            continue;
        }
        let parse = db.parse(file_id);
        let call =
            algo::find_node_at_range::<ast::MacroCallExpr>(parse.tree().syntax(), outer.range);
        if call.as_ref().is_some_and(|call| {
            call.syntax()
                .ancestors()
                .any(|node| ast::PpDefine::can_cast(node.kind()))
        }) {
            continue;
        }
        let fix = match escape.boundary.kind() {
            _ if escape.match_in_pattern => PrecedenceFix::ReportOnly,
            MacroBoundaryKind::Call => {
                if call.as_ref().is_some_and(|call| in_pattern(call.syntax()))
                    && !escape.operator.in_pattern
                {
                    PrecedenceFix::UnparenthesizableCall
                } else {
                    let editable_call = if outer.range.contains_range(escape.source.range) {
                        escape.source.range
                    } else {
                        outer.range
                    };
                    PrecedenceFix::Call(editable_call)
                }
            }
            MacroBoundaryKind::Argument(_) => PrecedenceFix::Argument(vec![escape.source.range]),
        };
        let range = if escape.boundary.kind() == MacroBoundaryKind::Call
            || escape.operator.kind == OperatorKind::Match
        {
            outer.range
        } else {
            escape.source.range
        };
        matches.push(PrecedenceMatch {
            range: FileRange { file_id, range },
            context: fix,
        });
    }
    Ok(matches)
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use elp_ide_db::elp_base_db::LineEndings;
    use elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_ide_db::elp_base_db::fixture::Fixture;
    use elp_ide_db::elp_base_db::fixture::WithFixture;
    use elp_project_model::test_fixture::trim_indent;

    use super::super::*;
    use crate::tests::FileAnnotations;
    use crate::tests::assert_fixture_annotations;
    use crate::tests::convert_diagnostics_to_annotations;

    #[test]
    fn reports_file_macro_errors_and_lints_later_forms() {
        let source = r#"//- /app/src/main.erl
-module(main).
-define(M, 1 + 2).
-undef(FILE).
-file("skipped.erl",1).
undefined() -> ?FILE.
first() -> 3 * ?M.
-define(FILE, again).
-file("generated/next.erl",1).
-define(FILE(X,Y), X).
second() -> {?FILE, 4 * ?M}.
"#;
        let (db, fixture) = ExpandedDatabase::with_fixture(source);
        let file_id = fixture.files[0];
        let (diagnostics, unavailable) = native_diagnostics_with_unavailable(
            &db,
            &w0039_config(),
            &DiagnosticsTrigger::Cli,
            file_id,
        )
        .unwrap();
        assert!(unavailable.is_none());
        let text = db.file(file_id).text(&db);
        let mut errors: Vec<_> = diagnostics
            .normal
            .iter()
            .filter(|diagnostic| {
                matches!(diagnostic.code, DiagnosticCode::ExpandedErlangService(_))
            })
            .map(|diagnostic| {
                (
                    diagnostic.range.start(),
                    diagnostic.code.as_code(),
                    &text[diagnostic.range],
                )
            })
            .collect();
        errors.sort_by_key(|(offset, _, _)| *offset);
        assert_eq_expected!(
            vec![
                ("expanded:E1501".to_owned(), r#"-file("skipped.erl",1)."#),
                ("expanded:E1507".to_owned(), "?FILE"),
                ("expanded:E1513".to_owned(), "-define(FILE(X,Y), X)."),
            ],
            errors
                .into_iter()
                .map(|(_, code, source)| (code, source))
                .collect::<Vec<_>>()
        );
        assert_eq_expected!(
            2,
            diagnostics
                .normal
                .iter()
                .filter(|diagnostic| diagnostic.code == DiagnosticCode::MacroPrecedenceEscape)
                .count()
        );
    }

    #[test]
    fn reports_module_macro_errors_and_lints_later_forms() {
        let (db, fixture) = ExpandedDatabase::with_fixture(
            r#"//- /app/src/main.erl
-define(ADD, 1 + 2).
early() -> ?MODULE.
-define(MODULE_STRING, wrong).
-module(?MISSING).
-module(recovered).
-module(duplicate).
-define(MODULE(X), X).
later() -> {?MODULE, ?MODULE_STRING, 3 * ?ADD}.
"#,
        );
        let file_id = fixture.files[0];
        let (diagnostics, unavailable) = native_diagnostics_with_unavailable(
            &db,
            &w0039_config(),
            &DiagnosticsTrigger::Cli,
            file_id,
        )
        .unwrap();
        assert!(unavailable.is_none());
        let text = db.file(file_id).text(&db);
        let mut reports: Vec<_> = diagnostics.normal.iter().collect();
        reports.sort_by_key(|diagnostic| diagnostic.range.start());
        assert_eq_expected!(
            vec![
                ("expanded:E1507".to_owned(), "?MODULE"),
                (
                    "expanded:E1513".to_owned(),
                    "-define(MODULE_STRING, wrong).",
                ),
                ("expanded:P1798".to_owned(), "-module(?MISSING)."),
                ("expanded:L1202".to_owned(), "-module(duplicate)."),
                ("expanded:E1513".to_owned(), "-define(MODULE(X), X)."),
                ("W0039".to_owned(), "?ADD"),
            ],
            reports
                .into_iter()
                .map(|diagnostic| { (diagnostic.code.as_code(), &text[diagnostic.range]) })
                .collect::<Vec<_>>()
        );
    }

    fn w0039_config() -> DiagnosticsConfig {
        DiagnosticsConfig::default()
            .configure_diagnostics(&LintConfig::default(), &["W0039".to_owned()], &[])
            .expect("W0039 is a valid configured code")
    }

    fn fixture_diagnostics(db: &ExpandedDatabase, file_id: FileId) -> Vec<Diagnostic> {
        native_diagnostics(db, &w0039_config(), &DiagnosticsTrigger::Cli, file_id)
            .expect("expanded lint fixture must be supported")
            .normal
    }

    #[track_caller]
    fn check_fixture(source: &str) -> (ExpandedDatabase, Fixture, Vec<Diagnostic>) {
        let (db, fixture) = ExpandedDatabase::with_fixture(source);
        let file_id = fixture.file_id();
        let diagnostics = fixture_diagnostics(&db, file_id);
        let actual = convert_diagnostics_to_annotations(diagnostics.clone());
        let files = [FileAnnotations::new(&fixture, file_id, actual)];
        assert_fixture_annotations(&db, source, fixture.files.len(), &files);
        (db, fixture, diagnostics)
    }

    #[track_caller]
    fn check_diagnostics(source: &str) {
        check_fixture(source);
    }

    #[track_caller]
    fn check_fix(before: &str, after: &str) -> Diagnostic {
        let (db, fixture, diagnostics) = check_fixture(before);
        let pos = fixture.position();
        let (diagnostic, fix) = diagnostics
            .iter()
            .find_map(|diagnostic| {
                let fix = diagnostic.fixes.iter().flatten().find(|fix| {
                    fix.id.0 == "macro_precedence_add_parens"
                        && fix.target.contains_inclusive(pos.offset)
                })?;
                Some((diagnostic, fix))
            })
            .expect("expected a parenthesis fix at the fixture cursor");
        let change = fix.source_change.as_ref().expect("fix must edit source");
        assert_eq_expected!(1, change.source_file_edits.len());
        let mut edited = db.file(pos.file_id).text(&db).to_string();
        change.source_file_edits[&pos.file_id].apply(&mut edited);
        assert_eq_expected!(trim_indent(after), edited);
        assert_eq_expected!(Vec::<String>::new(), slices(&edited));
        diagnostic.clone()
    }

    fn diagnostics(source: &str) -> Vec<Diagnostic> {
        let (db, fixture) = ExpandedDatabase::with_fixture(source);
        fixture_diagnostics(&db, fixture.file_id())
    }

    fn slices(source: &str) -> Vec<String> {
        diagnostics(source)
            .iter()
            .map(|diagnostic| {
                source[usize::from(diagnostic.range.start())..usize::from(diagnostic.range.end())]
                    .to_owned()
            })
            .collect()
    }

    #[test]
    fn reports_within_file() {
        check_diagnostics(
            r#"
             -module(main).
             -define(MYOP(B,C), B + C).
             foo(A,B,C) -> A * ?MYOP(B,C).
             %%                ^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                         | 💡 Add parens to macro call
             %%                         | 💡 <suppression>
             bar(B,C) -> ?MYOP(B,C).
            "#,
        )
    }

    #[test]
    fn reports_current_ranges_after_source_edits() {
        let source = "-module(main).\n-define(ADD, 1 + 2).\nf() -> 3 * ?ADD.\n";
        let (mut db, fixture) = ExpandedDatabase::with_fixture(source);
        let file_id = fixture.file_id();
        let diagnostic_range = |db: &ExpandedDatabase| {
            let diagnostics = fixture_diagnostics(db, file_id);
            assert_eq_expected!(1, diagnostics.len());
            diagnostics[0].range
        };
        let before = diagnostic_range(&db);
        let prefix = "% Shift the written call.\n";
        let shifted = format!("{prefix}{source}");
        db.file(file_id).set_contents(
            &mut db,
            Some((Arc::from(shifted.as_str()), LineEndings::Unix)),
        );
        let after = diagnostic_range(&db);
        let expected = before + elp_syntax::TextSize::of(prefix);
        assert_eq_expected!(expected, after);
        assert_eq_expected!("?ADD", &shifted.as_str()[after]);

        let fixed = shifted.replace("1 + 2", "(1 + 2)");
        db.file(file_id)
            .set_contents(&mut db, Some((Arc::from(fixed), LineEndings::Unix)));
        assert!(fixture_diagnostics(&db, file_id).is_empty());
    }

    #[test]
    fn only_lints_the_selected_preprocessor_branch() {
        check_diagnostics(
            r#"
             -module(main).
             -define(ADD(A,B), A + B).
             -if(?MODULE =:= main).
             foo(A,B,C) -> A * ?ADD(B,C).
             %%                ^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                         | 💡 Add parens to macro call
             %%                         | 💡 <suppression>
             -else.
             foo(A,B,C) -> A * ?UNDEFINED(B,C).
             -endif.
            "#,
        );
    }

    #[test]
    fn fine_if_parens_1() {
        check_diagnostics(
            r#"
             -module(main).
             -define(MYOP(B,C), (B + C)).
             foo(A,B,C) -> A * ?MYOP(B,C).
            "#,
        )
    }

    #[test]
    fn fine_if_parens_2() {
        check_diagnostics(
            r#"
             -module(main).
             -define(MYOP(B,C), B + C).
             foo(A,B,C) -> A * (?MYOP(B,C)).
            "#,
        )
    }

    #[test]
    fn nested_macros() {
        check_diagnostics(
            r#"
             -module(main).
             -define(MYOPA(B,C), B + C).
             -define(MYOPB(B,C), ?MYOPA(B, C)).
             -define(MYOPC(B,C), ?MYOPB(B, C)).
             foo(A,B,C) -> A * ?MYOPC(B,C).
             %%                ^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                          | 💡 Add parens to macro call
             %%                          | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn with_fix_1() {
        let diagnostic = check_fix(
            r#"
             -module(main).
             -define(MYOP(B,C), B + C).
             foo(A,B,C) -> A * ?M~YOP(B,C).
             %%                ^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                          | 💡 Add parens to macro call
             %%                          | 💡 <suppression>
            "#,
            r#"
             -module(main).
             -define(MYOP(B,C), B + C).
             foo(A,B,C) -> A * (?MYOP(B,C)).
            "#,
        );
        assert_eq_expected!(Some(Severity::Warning), diagnostic.cli_severity);
        assert_eq_expected!(
            DiagnosticCode::MacroPrecedenceEscape.as_uri(),
            diagnostic.code_doc_uri
        );
        assert!(
            diagnostic.tag.is_none()
                && diagnostic.related_info.is_none()
                && diagnostic.extra.is_none()
        );
        assert!(diagnostic.categories.is_empty());
    }

    #[test]
    fn match_in_macro_arg_binop() {
        check_diagnostics(
            r#"
             -module(main).
             -define(RATE(TPS, Interval), round(TPS * Interval)).
             test() -> ?RATE(_TPS = 30, 60).
             %%        ^^^^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                           | 💡 Add parens to macro argument
             %%                           | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn match_in_macro_arg_binop_with_fix() {
        check_fix(
            r#"
             -module(main).
             -define(RATE(TPS, Interval), round(TPS * Interval)).
             test() -> ?R~ATE(_TPS = 30, 60).
             %%        ^^^^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                            | 💡 Add parens to macro argument
             %%                            | 💡 <suppression>
            "#,
            r#"
             -module(main).
             -define(RATE(TPS, Interval), round(TPS * Interval)).
             test() -> ?RATE((_TPS = 30), 60).
            "#,
        );
    }

    #[test]
    fn match_in_macro_arg_binop_fine_if_parens() {
        check_diagnostics(
            r#"
             -module(main).
             -define(RATE(TPS, Interval), round(TPS * Interval)).
             test() -> ?RATE((_TPS = 30), 60).
            "#,
        )
    }

    #[test]
    fn match_in_multiple_macro_args_with_one_fix() {
        check_fix(
            r#"
             -module(main).
             -define(MUL(A,B), {A * 2, B * 3}).
             test() -> ?M~UL(A = 1, B = 2).
             %%        ^^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                         | 💡 Add parens to macro arguments
             %%                         | 💡 <suppression>
            "#,
            r#"
             -module(main).
             -define(MUL(A,B), {A * 2, B * 3}).
             test() -> ?MUL((A = 1), (B = 2)).
            "#,
        );
    }

    #[test]
    fn match_in_multiple_macro_args_leaves_safe_arg_alone() {
        check_fix(
            r#"
             -module(main).
             -define(MUL(A,B,C), {A * 2, B, C * 3}).
             test() -> ?M~UL(X = 1, Y = 2, Z = 3).
             %%        ^^^^^^^^^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                                | 💡 Add parens to macro arguments
             %%                                | 💡 <suppression>
            "#,
            r#"
             -module(main).
             -define(MUL(A,B,C), {A * 2, B, C * 3}).
             test() -> ?MUL((X = 1), Y = 2, (Z = 3)).
            "#,
        );
    }

    #[test]
    fn in_guard() {
        check_diagnostics(
            r#"
             -module(main).
             -define(IS_FROBBABLE(X), is_tuple(X), element(1, X) =:= frob).
             foo(A) ->
               case A of
                  X when is_map(X) orelse ?IS_FROBBABLE(X) -> ok
             %%                           ^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
             %%                                           | 💡 <suppression>
               end.
            "#,
        );
    }

    #[test]
    fn guard_macro_can_supply_whole_tests() {
        check_diagnostics(
            r#"
            -module(main).
            -define(GUARDS(X), is_tuple(X), element(1, X) =:= frob).
            -define(TUPLE_TAG(X), element(1, X) =:= frob).
            f(X) when X =/= undefined, ?GUARDS(X) -> ok.
            g(X) when is_map(X) orelse ?TUPLE_TAG(X) -> ok.
            "#,
        );
    }

    #[test]
    fn guard_separator_escape_has_no_parenthesis_fix_when_an_operator_also_crosses() {
        check_diagnostics(
            r#"
            -module(main).
            -define(GUARDS(X), is_tuple(X), element(1, X) + 2).
            f(X) when is_map(X) orelse ?GUARDS(X) * 3 > 0 -> ok.
            %%                         ^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                   | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn guard_macro_can_split_an_alternative() {
        check_diagnostics(
            r#"
            -module(main).
            -define(CHECKS(X), is_tuple(X); is_list(X)).
            with_andalso(X) when X =/= [] andalso ?CHECKS(X) -> ok.
            %%                                    ^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                              | 💡 <suppression>
            with_comma(X) when X =/= [], ?CHECKS(X) -> ok.
            %%                           ^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                     | 💡 <suppression>
            whole_alternatives(X) when is_map(X); ?CHECKS(X) -> ok.
            "#,
        );
    }

    #[test]
    fn catch_macro_can_capture_a_following_operation() {
        check_fix(
            r#"
            -module(main).
            -define(RECOVER(X), catch X).
            f() -> ?~RECOVER(maybe_fail()) + 1.
            %%     ^^^^^^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                           | 💡 Add parens to macro call
            %%                           | 💡 <suppression>
            "#,
            r#"
            -module(main).
            -define(RECOVER(X), catch X).
            f() -> (?RECOVER(maybe_fail())) + 1.
            "#,
        );
        check_diagnostics(
            r#"
            -module(main).
            -define(RECOVER(X), catch X).
            -define(PROTECTED(X), (catch X)).
            complete() -> ?RECOVER(maybe_fail()).
            protected() -> ?PROTECTED(maybe_fail()) + 1.
            "#,
        );
    }

    #[test]
    fn body_macro_can_split_the_right_hand_side_of_an_assignment() {
        check_diagnostics(
            r#"
            -module(main).
            -define(VALUE(X), check(X), value(X)).
            -define(BLOCK_VALUE(X), begin check(X), value(X) end).
            in_clause(X) -> Result = ?VALUE(X), Result.
            %%                       ^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                | 💡 <suppression>
            in_block(X) -> begin Result = ?VALUE(X), Result end.
            %%                            ^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                     | 💡 <suppression>
            in_try(X) -> try Result = ?VALUE(X), Result catch _:_ -> error end.
            %%                        ^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                 | 💡 <suppression>
            in_after(X) -> try ok after Result = ?VALUE(X), cleanup(Result) end.
            %%                                   ^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                            | 💡 <suppression>
            in_maybe(X) -> maybe Result = ?VALUE(X), Result end.
            %%                            ^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                     | 💡 <suppression>
            whole_expressions(X) -> setup(), ?VALUE(X).
            whole_try_expressions(X) -> try ?VALUE(X) catch _:_ -> error end.
            whole_after_expressions(X) -> try ok after ?VALUE(X) end.
            whole_maybe_expressions(X) -> maybe ?VALUE(X) end.
            grouped_value(X) -> Result = ?BLOCK_VALUE(X), Result.
            "#,
        );
    }

    #[test]
    fn argument_macro_can_split_a_call_argument() {
        check_diagnostics(
            r#"
            -module(main).
            -define(PAIR, 1, 2).
            suffix() -> local(?PAIR + 3).
            %%                ^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                     | 💡 <suppression>
            prefix() -> remote:call(10 + ?PAIR).
            %%                           ^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                | 💡 <suppression>
            whole_arguments() -> local(0, ?PAIR, 3).
            "#,
        );
    }

    #[test]
    fn reports_a_comma_splice_alongside_an_unavailable_form() {
        let source = r#"
            //- /payd/src/payd.erl app:payd buck_target:cell//payd:lib deps:logging
            -module(payd).
            -include_lib("logging/include/log.hrl").
            start() -> ?LOG().
            -define(PAIR, 1, 2).
            local(_, _) -> ok.
            suffix() -> local(?PAIR + 3).
            %%                ^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                     | 💡 <suppression>
            //- /logging/include/log.hrl app:logging buck_target:cell//logging:lib
            -define(LOG(), ?UNDEFINED_LOG_LOCATION).
        "#;
        let (db, fixture) = ExpandedDatabase::with_fixture(source);
        let file_id = fixture.file_id();
        let config = w0039_config();
        let (diagnostics, unavailable) =
            native_diagnostics_with_unavailable(&db, &config, &DiagnosticsTrigger::Cli, file_id)
                .unwrap();
        assert!(matches!(
            unavailable,
            Some(ExpandedLintError::UnavailableForm {
                file_id: failed_file,
                error: ExpansionError::Context(elp_hir_expanded::macro_input::MacroContextError::Unresolved { name }),
            }) if failed_file == file_id && name.as_str() == "UNDEFINED_LOG_LOCATION"
        ));
        let actual = convert_diagnostics_to_annotations(diagnostics.normal);
        let files = [FileAnnotations::new(&fixture, file_id, actual)];
        assert_fixture_annotations(&db, source, fixture.files.len(), &files);
    }

    #[test]
    fn expanded_w0039_shared_physical_map_preserves_multibyte_skipped_forms_and_inner_fix() {
        check_fix(
            r#"
            % λ
            -module(main).
            -file("é.hrl",1).
            -define(ADD(A,B), A + B).
            -define(SCALE(X), 3 * X).
            f() -> ?~SCALE(?ADD(1,2)).
            %%     ^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                      | 💡 Add parens to macro call
            %%                      | 💡 <suppression>
            "#,
            r#"
            % λ
            -module(main).
            -file("é.hrl",1).
            -define(ADD(A,B), A + B).
            -define(SCALE(X), 3 * X).
            f() -> ?SCALE((?ADD(1,2))).
            "#,
        );
    }

    #[test]
    fn expanded_w0039_preserves_safe_grouping_and_associativity() {
        check_diagnostics(
            r#"
            -module(main).
            -define(PAREN, (1 + 2)).
            -define(ADD, 1 + 2).
            -define(MULTIPLY, 1 * 2).
            -define(IGNORE(X), ok).
            -define(BOR(X), X bor cc).
            -define(APPEND, [a] ++ [b]).

            definition_parens(A) -> A * ?PAREN.
            call_parens(A) -> A * (?ADD).
            left_associative(A) -> ?ADD + A.
            higher_precedence(A) -> A - ?MULTIPLY - 1.
            discarded_argument(A) -> ?IGNORE(A * ?ADD).
            safe_argument(F,G) -> ?BOR(F band G).
            right_associative(C) -> C ++ ?APPEND.
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_nested_call_and_argument_boundaries() {
        check_diagnostics(
            r#"
            -module(main).
            -define(ADD, 1 + 2).
            -define(NESTED, ?ADD).
            -define(BAND(X), X band cc).
            -define(OUTER(Y), ?BAND(Y)).
            -define(UNARY, a + b).
            -define(APPEND, [a] ++ [b]).
            -define(GUARD(X), P when X * 2 > 0).

            nested(A) -> A * ?NESTED.
            %%               ^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                      | 💡 Add parens to macro call
            %%                      | 💡 <suppression>

            argument(F,G) -> ?BAND(F bor G).
            %%                     ^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                            | 💡 Add parens to macro argument
            %%                            | 💡 <suppression>

            forwarded(F,G) -> ?OUTER(F bor G).
            %%                       ^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                              | 💡 Add parens to macro argument
            %%                              | 💡 <suppression>

            unary() -> - ?UNARY.
            %%           ^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                 | 💡 Add parens to macro call
            %%                 | 💡 <suppression>

            append(C) -> ?APPEND ++ C.
            %%           ^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                  | 💡 Add parens to macro call
            %%                  | 💡 <suppression>

            pattern(?ADD * 3) -> ok.
            %%      ^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%          | 💡 Add parens to macro call
            %%          | 💡 <suppression>

            -type t() :: ?ADD * 3.
            %%           ^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%               | 💡 Add parens to macro call
            %%               | 💡 <suppression>

            guard(V,A,B) -> case V of ?GUARD(A + B) -> ok end.
            %%                               ^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                                    | 💡 Add parens to macro argument
            %%                                    | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_argument_fix_preserves_physical_trivia() {
        check_fix(
            r#"
            -module(main).
            -define(M(A,B), A band B).
            f(F,G) -> ?M(x,   F~ bor G  ).
            %%                ^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                       | 💡 Add parens to macro argument
            %%                       | 💡 <suppression>
            "#,
            r#"
            -module(main).
            -define(M(A,B), A band B).
            f(F,G) -> ?M(x,   (F bor G)  ).
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_pattern_match_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1).
            f(?M + 2) -> A.
            %%^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%  | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_pattern_match_with_binary_operator_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1 + 2).
            f(?M * 3) -> A.
            %%^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%  | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_fun_head_pattern_match_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1).
            f() -> fun(?M + 2) -> A end.
            %%         ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%           | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_match_lhs_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1).

            parenthesized(X) -> (?M + 2) = X.
            %%                   ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                     | 💡 <suppression>

            f() -> ?M + 2 = foo.
            %%     ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%       | 💡 <suppression>

            match_rhs() -> X = ?M + 2.
            %%                 ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                   | 💡 Add parens to macro call
            %%                   | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_cond_match_lhs_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1).
            f() -> maybe ?M + 2 ?= foo() end.
            %%           ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%             | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_catch_pattern_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1).
            f() -> try ok catch ?M + 2 -> A end.
            %%                  ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                    | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_reports_generator_patterns_without_parenthesis_fix() {
        check_diagnostics(
            r#"
            -module(main).
            -define(M, A = 1).

            list(L) -> [ok || ?M + 2 <- L].
            %%                ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                  | 💡 <suppression>

            binary(B) -> [ok || <<(?M + 2)>> <= B].
            %%                     ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                       | 💡 <suppression>

            map(M) -> #{K => A || K := (?M + 2) <- M}.
            %%                          ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                            | 💡 <suppression>

            generator_rhs() -> [X || X <- ?M ++ [2]].
            %%                            ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                              | 💡 Add parens to macro call
            %%                              | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_nested_call_fix_changes_the_crossing_boundary() {
        check_fix(
            r#"
            -module(main).
            -define(ADD(A,B), A + B).
            -define(SCALE(X), 3 * X).
            f() -> ?~SCALE(?ADD(1,2)).
            %%     ^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                      | 💡 Add parens to macro call
            %%                      | 💡 <suppression>
            "#,
            r#"
            -module(main).
            -define(ADD(A,B), A + B).
            -define(SCALE(X), 3 * X).
            f() -> ?SCALE((?ADD(1,2))).
            "#,
        );
    }

    #[test]
    fn w0039_declarative_fixture_checks_both_fixes_on_both_backends() {
        let source = r#"
            -module(main).
            -define(ADD(B, C), B + C).
            -define(RATE(T, I), round(T * I)).
            -define(SAFE, (1 + 2)).
            call(A, B, C) -> A * ?ADD(B, C).
            %%                   ^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                            | 💡 Add parens to macro call
            %%                            | 💡 <suppression>
            argument() -> ?RATE(_T = 30, 60).
            %%            ^^^^^^^^^^^^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                             | 💡 Add parens to macro argument
            %%                             | 💡 <suppression>
            safe(A) -> A * ?SAFE.
        "#;
        let (expanded_db, expanded_fixture, expanded) = check_fixture(source);
        let (legacy_db, legacy_fixture) = RootDatabase::with_fixture(source);
        let legacy = crate::diagnostics::native_diagnostics(
            &legacy_db,
            &w0039_config(),
            &DiagnosticsTrigger::Cli,
            &Vec::new(),
            legacy_fixture.file_id(),
        )
        .normal;
        let files = [FileAnnotations::new(
            &legacy_fixture,
            legacy_fixture.file_id(),
            convert_diagnostics_to_annotations(legacy.clone()),
        )];
        assert_fixture_annotations(&legacy_db, source, legacy_fixture.files.len(), &files);

        let expected = trim_indent(
            r#"
            -module(main).
            -define(ADD(B, C), B + C).
            -define(RATE(T, I), round(T * I)).
            -define(SAFE, (1 + 2)).
            call(A, B, C) -> A * (?ADD(B, C)).
            argument() -> ?RATE((_T = 30), 60).
            safe(A) -> A * ?SAFE.
            "#,
        );
        for (file, mut text, mut diagnostics) in [
            (
                legacy_fixture.file_id(),
                legacy_db
                    .file(legacy_fixture.file_id())
                    .text(&legacy_db)
                    .to_string(),
                legacy,
            ),
            (
                expanded_fixture.file_id(),
                expanded_db
                    .file(expanded_fixture.file_id())
                    .text(&expanded_db)
                    .to_string(),
                expanded,
            ),
        ] {
            diagnostics.sort_by_key(|diagnostic| std::cmp::Reverse(diagnostic.range.start()));
            for diagnostic in diagnostics {
                let fix = diagnostic
                    .fixes
                    .as_ref()
                    .unwrap()
                    .iter()
                    .find(|fix| fix.id.0 == "macro_precedence_add_parens")
                    .unwrap();
                fix.source_change.as_ref().unwrap().source_file_edits[&file].apply(&mut text);
            }
            assert_eq_expected!(expected, text);
        }
    }

    #[test]
    fn expanded_w0039_same_base_legacy_metadata_and_fixes_agree() {
        use elp_ide_db::RootDatabase;

        for source in [
            r#"-module(main).
-define(M(A,B), A + B).
f(A,B,C) -> A * ?M(B,C).
"#,
            r#"-module(main).
-define(M, 1 + 2).
-define(N, ?M).
f(A) -> A * ?N.
"#,
            r#"-module(main).
-define(RATE(T,I), round(T * I)).
f() -> ?RATE(_T = 30, 60).
"#,
            r#"-module(main).
-define(M, (1 + 2)).
f(A) -> A * ?M.
"#,
        ] {
            let (db, fixture) = RootDatabase::with_fixture(source);
            let (expanded_db, expanded_fixture) = ExpandedDatabase::with_fixture(source);
            for severity in [None, Some(Severity::Error)] {
                let mut lint_config = LintConfig::default();
                lint_config.linters.insert(
                    DiagnosticCode::MacroPrecedenceEscape,
                    LinterConfig {
                        severity,
                        ..Default::default()
                    },
                );
                let config = DiagnosticsConfig::default()
                    .configure_diagnostics(&lint_config, &["W0039".to_owned()], &[])
                    .unwrap();
                let legacy = crate::diagnostics::native_diagnostics(
                    &db,
                    &config,
                    &DiagnosticsTrigger::Cli,
                    &Vec::new(),
                    fixture.file_id(),
                )
                .normal;
                let expanded = native_diagnostics(
                    &expanded_db,
                    &config,
                    &DiagnosticsTrigger::Cli,
                    expanded_fixture.file_id(),
                )
                .unwrap()
                .normal;
                assert_eq!(
                    format!("{legacy:?}"),
                    format!("{expanded:?}"),
                    "Legacy and Expanded agree on metadata and fixes with severity {severity:?}: {source}"
                );
            }
        }
    }

    #[test]
    fn expanded_w0039_repeated_arguments_and_findings_preserve_multiplicity() {
        check_fix(
            r#"
            -module(main).
            -define(M(X), X band X).
            f(F,G) -> ?M(F~ bor G).
            %%           ^^^^^^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                  | 💡 Add parens to macro argument
            %%                  | 💡 <suppression>
            "#,
            r#"
            -module(main).
            -define(M(X), X band X).
            f(F,G) -> ?M((F bor G)).
            "#,
        );
        check_diagnostics(
            r#"
            -module(main).
            -define(M, 3 - 1).
            f() -> 10 - 2 * ?M.
            %%              ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%                | 💡 Add parens to macro call
            %%                | 💡 <suppression>
            g() -> 2 * ?M.
            %%         ^^ warning: W0039: The macro expansion can have unexpected precedence here
            %%           | 💡 Add parens to macro call
            %%           | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn expanded_w0039_generated_sections_and_severity_follow_legacy_gates() {
        let source = concat!(
            "%% \x40partially-generated",
            r#"
-module(main).
-define(M, 1 + 2).
g(A) -> A * ?M.
% BEGIN MANUAL SECTION
f(A) -> A * ?M.
% END MANUAL SECTION
"#
        );
        let (db, fixture) = ExpandedDatabase::with_fixture(source);
        let mut lint = LintConfig::default();
        lint.linters.insert(
            DiagnosticCode::MacroPrecedenceEscape,
            LinterConfig {
                severity: Some(Severity::Error),
                ..Default::default()
            },
        );
        let mut config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint, &["W0039".to_owned()], &[])
            .unwrap();
        let result =
            native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, fixture.files[0]).unwrap();
        assert_eq_expected!(1, result.normal.len());
        assert_eq_expected!(Severity::Error, result.normal[0].severity);
        assert_eq_expected!(Some(Severity::Error), result.normal[0].cli_severity);
        assert!(result.normal[0].fixes.is_some());
        config.include_generated = true;
        let result =
            native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, fixture.files[0]).unwrap();
        assert_eq_expected!(2, result.normal.len());
        assert!(result.normal[0].fixes.is_none());
        assert!(result.normal[1].fixes.is_some());
    }

    #[test]
    fn expanded_w0039_missing_producer_preflight_precedes_semantic_queries() {
        let (db, fixture) = ExpandedDatabase::with_fixture(
            r#"//- expect_parse_errors
-module(main).
f( -> ?MISSING.
"#,
        );
        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&LintConfig::default(), &["W0081".to_owned()], &[])
            .unwrap();
        let result = native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, fixture.files[0]);
        let Err(error @ ExpandedLintError::UnsupportedDiagnostics { .. }) = result else {
            panic!("missing required producers must fail before W0039 semantic queries");
        };
        assert!(
            error
                .to_string()
                .starts_with("the Expanded HIR backend does not yet implement W0081"),
            "{error}"
        );
    }

    #[test]
    fn expanded_w0039_unknown_expansion_is_not_a_successful_empty_result() {
        let (db, fixture) = ExpandedDatabase::with_fixture(
            r#"-module(main).
f() -> ?MISSING.
"#,
        );
        let result = native_diagnostics(
            &db,
            &w0039_config(),
            &DiagnosticsTrigger::Cli,
            fixture.file_id(),
        );
        assert!(matches!(
            result,
            Err(ExpandedLintError::UnavailableForm { .. })
        ));
    }

    #[test]
    fn expanded_w0039_stringification_keeps_raw_arguments_out_of_precedence_analysis() {
        let source = r#"-module(main).
-define(S(X), ??X).
-define(M, 1 + 2).
f() -> {?S(?MISSING), 3 * ?M}.
"#;
        assert_eq_expected!(vec!["?M".to_owned()], slices(source));
        let result = diagnostics(source);
        let mut edited = source.to_owned();
        result[0].fixes.as_ref().unwrap()[0]
            .source_change
            .as_ref()
            .unwrap()
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        let expected = source.replace("3 * ?M", "3 * (?M)");
        assert_eq_expected!(expected, edited);
        assert!(diagnostics(&edited).is_empty());
        assert!(
            diagnostics(
                r#"-module(main).
-define(S(X), ??X).
f(A,B) -> ?S(A + B).
"#
            )
            .is_empty()
        );
    }

    #[test]
    fn expanded_w0039_configuration_suppression_and_fix_opt_out() {
        let source = r#"-module(main).
-define(M, 1 + 2).
f(A) -> A * ?M.
"#;
        let (db, fixture) = ExpandedDatabase::with_fixture(source);
        let mut config = DiagnosticsConfig::default()
            .configure_diagnostics(&LintConfig::default(), &["W0039".to_owned()], &[])
            .unwrap();
        config.include_fixes = false;
        let result =
            native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, fixture.files[0]).unwrap();
        assert_eq_expected!(1, result.normal.len());
        assert!(result.normal[0].fixes.is_none());
        config
            .disabled
            .insert(DiagnosticCode::MacroPrecedenceEscape);
        assert!(
            native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, fixture.files[0])
                .unwrap()
                .normal
                .is_empty()
        );
        check_diagnostics(
            r#"
            -module(main).
            -define(M, 1 + 2).
            % elp:ignore W0039
            f(A) -> A * ?M.
            "#,
        );
    }

    #[test]
    fn expanded_w0039_with_line_preserves_independent_physical_fixes() {
        let source = r#"-module(main).
-define(AT, ?LINE).
-define(M, 1 + 2).
f() -> {?AT, 3 * ?M}.
"#;
        let result = diagnostics(source);
        assert_eq_expected!(vec!["?M".to_owned()], slices(source));
        let fix = &result[0].fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let change = fix.source_change.as_ref().unwrap();
        assert_eq_expected!(1, change.source_file_edits.len());
        let mut edited = source.to_owned();
        change
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        let expected = source.replace("3 * ?M", "3 * (?M)");
        assert_eq_expected!(expected, edited);
        assert!(diagnostics(&edited).is_empty());
    }

    #[test]
    fn expanded_w0039_function_context_preserves_independent_physical_fixes() {
        let source = r#"-module(main).
-define(ARGS,A,B).
-define(M, 1 + 2).
f(?ARGS) -> {?FUNCTION_NAME, ?FUNCTION_ARITY, 3 * ?M}.
"#;
        let result = diagnostics(source);
        assert_eq_expected!(vec!["?M".to_owned()], slices(source));
        let fix = &result[0].fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let change = fix.source_change.as_ref().unwrap();
        assert_eq_expected!(1, change.source_file_edits.len());
        let mut edited = source.to_owned();
        change
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        let expected = source.replace("3 * ?M", "3 * (?M)");
        assert_eq_expected!(expected, edited);
        assert!(diagnostics(&edited).is_empty());
    }

    #[test]
    fn expanded_w0039_runtime_dictionary_preserves_independent_physical_fixes() {
        let source = r#"-module(main).
-define(M, 1 + 2).
f() -> {?MACHINE,?OTP_RELEASE,?'LINE',3 * ?M}.
"#;
        let result = diagnostics(source);
        assert_eq_expected!(vec!["?M".to_owned()], slices(source));
        let fix = &result[0].fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let mut edited = source.to_owned();
        fix.source_change
            .as_ref()
            .unwrap()
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        let expected = source.replace("3 * ?M", "3 * (?M)");
        assert_eq_expected!(expected, edited);
        assert!(diagnostics(&edited).is_empty());
    }

    #[test]
    fn expanded_w0039_configured_literals_preserve_independent_physical_fixes() {
        use elp_ide_db::elp_base_db::SourceDatabase;
        use elp_ide_db::elp_base_db::salsa::Setter;

        let fixture = r#"//- /src/main.erl macros:[{VALUE,'A + B'}]
-module(main).
-define(M, 1 + 2).
f() -> {?VALUE, 3 * ?M}.
"#;
        let (mut db, file) = ExpandedDatabase::with_single_file(fixture);
        let source = db.file(file).text(&db);
        let diagnostics = fixture_diagnostics(&db, file);
        assert_eq_expected!(1, diagnostics.len());
        let diagnostic = &diagnostics[0];
        assert_eq_expected!("?M", &source[diagnostic.range]);
        let fix = &diagnostic.fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let mut edited = source.to_string();
        fix.source_change.as_ref().unwrap().source_file_edits[&file].apply(&mut edited);
        let expected = source.replace("3 * ?M", "3 * (?M)");
        assert_eq_expected!(expected, edited);
        db.file(file).set_text(&mut db).to(Arc::from(edited));
        assert!(fixture_diagnostics(&db, file).is_empty());
    }

    #[test]
    fn expanded_w0039_configured_dictionary_keeps_independent_physical_fixes() {
        use elp_ide_db::elp_base_db::SourceDatabase;
        use elp_ide_db::elp_base_db::salsa::Setter;

        let fixture = r#"//- /src/main.erl macros:[{FUNCTION_NAME,configured,redefine}]
-module(main).
-define(M, 1 + 2).
f() -> {?'FUNCTION_NAME',?FUNCTION_NAME,3 * ?M}.
"#;
        let (mut db, file) = ExpandedDatabase::with_single_file(fixture);
        let source = db.file(file).text(&db);
        let diagnostics = fixture_diagnostics(&db, file);
        assert_eq_expected!(1, diagnostics.len());
        let diagnostic = &diagnostics[0];
        assert_eq_expected!("?M", &source[diagnostic.range]);
        let fix = &diagnostic.fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let mut edited = source.to_string();
        fix.source_change.as_ref().unwrap().source_file_edits[&file].apply(&mut edited);
        assert_eq_expected!(source.replace("3 * ?M", "3 * (?M)"), edited);
        db.file(file).set_text(&mut db).to(Arc::from(edited));
        assert!(fixture_diagnostics(&db, file).is_empty());
    }

    #[test]
    fn expanded_w0039_active_file_name_preserves_independent_physical_fixes() {
        let source = r#"-module(main).
-define(NAME, ?FILE).
-define(M, 1 + 2).
-file("generated/header.hrl",17).
f() -> {?NAME, 3 * ?M}.
"#;
        assert_eq_expected!(vec!["?M".to_owned()], slices(source));
        let result = diagnostics(source);
        let fix = &result[0].fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let mut edited = source.to_owned();
        fix.source_change
            .as_ref()
            .unwrap()
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        assert_eq_expected!(source.replace("3 * ?M", "3 * (?M)"), edited);
        assert!(diagnostics(&edited).is_empty());
    }

    #[test]
    fn expanded_w0039_module_context_preserves_independent_physical_fixes() {
        let source = r#"-module(chosen).
-define(PAIR,{?MODULE,?MODULE_STRING}).
-define(M,1 + 2).
f() -> {?PAIR,3 * ?M}.
"#;
        assert_eq_expected!(vec!["?M".to_owned()], slices(source));
        let result = diagnostics(source);
        let fix = &result[0].fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let mut edited = source.to_owned();
        fix.source_change
            .as_ref()
            .unwrap()
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        assert_eq_expected!(source.replace("3 * ?M", "3 * (?M)"), edited);
        assert!(diagnostics(&edited).is_empty());
    }

    #[test]
    fn expanded_w0039_standalone_header_context_preserves_physical_fixes() {
        let analyze = |source: &str| {
            let (db, fixture) = ExpandedDatabase::with_fixture(&format!(
                r#"//- /app/include/context.hrl
{source}"#
            ));
            let config = DiagnosticsConfig::default()
                .configure_diagnostics(&LintConfig::default(), &["W0039".to_owned()], &[])
                .unwrap();
            native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, fixture.files[0])
                .unwrap()
                .normal
        };
        let source = r#"-define(PAIR,{?MODULE,?MODULE_STRING}).
-define(M,1 + 2).
f() -> {?PAIR,3 * ?M}.
"#;
        let result = analyze(source);
        assert_eq_expected!(1, result.len());
        let fix = &result[0].fixes.as_ref().unwrap()[0];
        assert_eq_expected!("macro_precedence_add_parens", fix.id.0);
        let mut edited = source.to_owned();
        fix.source_change
            .as_ref()
            .unwrap()
            .source_file_edits
            .values()
            .next()
            .unwrap()
            .apply(&mut edited);
        assert_eq_expected!(source.replace("3 * ?M", "3 * (?M)"), edited);
        assert!(analyze(&edited).is_empty());
    }
}
