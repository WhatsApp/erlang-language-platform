/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Lint: unnecessary fold to build map
//!
//! warn on code of the form
//! lists:foldl(fun(K, Acc) -> Acc#{K => []} end, #{}, List)
//! and suggest
//! maps:from_keys(List, [])
//! when the value does not depend on `K` or `Acc`
//!
//! warn on code of the form
//! lists:foldl(fun({K,V}, Acc) -> Acc#{K => V} end, #{}, List)
//! and suggest
//! maps:from_list(List)

use std::sync::LazyLock;

use elp_ide_db::DiagnosticCode;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::source_change::SourceChangeBuilder;
use elp_ide_ssr::Match;
use elp_ide_ssr::PlaceholderMatch;
use elp_ide_ssr::SubId;
use elp_ide_ssr::is_placeholder_a_var_from_body;
use hir::AnyExprId;
use hir::Body;
use hir::Expr;
use hir::Semantic;
use hir::Var;

use crate::Assist;
use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::Severity;
use crate::diagnostics::SsrPatternsLinter;
use crate::fix;

pub(crate) struct UnnecessaryFoldToBuildMapLinter;

impl Linter for UnnecessaryFoldToBuildMapLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::UnnecessaryFoldToBuildMapFromList
    }

    fn description(&self) -> &'static str {
        "Unnecessary explicit fold to construct map."
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::WeakWarning
    }
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) enum PatternKind {
    FromList,
    FromKeys,
}

impl SsrPatternsLinter for UnnecessaryFoldToBuildMapLinter {
    type Context = PatternKind;

    fn patterns(&self) -> &'static [(String, Self::Context)] {
        static PATTERNS: LazyLock<Vec<(String, PatternKind)>> = LazyLock::new(|| {
            vec![
                (
                    format!(
                        "ssr: lists:foldl(fun({{{KEY_VAR},{VALUE_VAR}}}, {ACC_VAR}) -> {ACC_VAR}#{{{KEY_VAR} => {VALUE_VAR}}} end, #{{}}, {LIST_VAR})."
                    ),
                    PatternKind::FromList,
                ),
                (
                    format!(
                        "ssr: lists:foldl(fun({KEY_VAR}, {ACC_VAR}) -> {ACC_VAR}#{{{KEY_VAR} => {VALUE_VAR}}} end, #{{}}, {LIST_VAR})."
                    ),
                    PatternKind::FromKeys,
                ),
            ]
        });

        &PATTERNS
    }

    fn pattern_description(&self, context: &Self::Context) -> &'static str {
        match context {
            PatternKind::FromList => "Unnecessary explicit fold to construct map from list.",
            PatternKind::FromKeys => "Unnecessary explicit fold to construct map from keys.",
        }
    }

    fn is_match_valid(
        &self,
        context: &Self::Context,
        matched: &elp_ide_ssr::Match,
        ctx: &LinterContext,
    ) -> Option<bool> {
        // A comment inside a placeholder is spliced verbatim into the fix, so
        // only decline when a comment sits in the surrounding syntax the fix
        // rewrites away. The discarded placeholders are constrained to plain
        // variables below, so they cannot themselves carry a comment.
        if let Some(comments) = matched.comments_outside_placeholders(ctx.sema)
            && !comments.is_empty()
        {
            return None;
        }
        match context {
            PatternKind::FromList => from_list_match_is_valid(ctx.sema, matched),
            PatternKind::FromKeys => from_keys_match_is_valid(ctx.sema, matched),
        }
    }

    fn fixes(
        &self,
        context: &Self::Context,
        matched: &elp_ide_ssr::Match,
        ctx: &LinterContext,
    ) -> Option<Vec<Assist>> {
        match context {
            PatternKind::FromList => from_list_fixes(ctx.sema, ctx.file_id, matched),
            PatternKind::FromKeys => from_keys_fixes(ctx.sema, ctx.file_id, matched),
        }
    }
}

pub(crate) static LINTER: UnnecessaryFoldToBuildMapLinter = UnnecessaryFoldToBuildMapLinter;

static KEY_VAR: &str = "_@Key";
static VALUE_VAR: &str = "_@Value";
static ACC_VAR: &str = "_@Acc";
static LIST_VAR: &str = "_@List";

fn from_list_match_is_valid(sema: &Semantic, m: &Match) -> Option<bool> {
    let body_arc = m.matched_node_body.get_body(sema)?;
    let body = body_arc.as_ref();
    let key_matches = m.get_placeholder_matches(KEY_VAR)?;
    let key = key_matches.first()?;
    let value_matches = m.get_placeholder_matches(VALUE_VAR)?;
    let value = value_matches.first()?;
    let acc_matches = m.get_placeholder_matches(ACC_VAR)?;
    let acc = acc_matches.first()?;
    Some(
        is_placeholder_a_var_from_body(body, key)
            && is_placeholder_a_var_from_body(body, value)
            && is_placeholder_a_var_from_body(body, acc),
    )
}

fn from_keys_match_is_valid(sema: &Semantic, m: &Match) -> Option<bool> {
    let body_arc = m.matched_node_body.get_body(sema)?;
    let body = body_arc.as_ref();
    let key = m.get_placeholder_matches(KEY_VAR)?.first()?.is_var(body);
    let acc = m.get_placeholder_matches(ACC_VAR)?.first()?.is_var(body);
    let value = &m.get_placeholder_match(VALUE_VAR)?;
    let (Some(key_var), Some(acc_var)) = (key, acc) else {
        return Some(false);
    };
    Some(is_constant(body, value, &[key_var, acc_var]))
}

/// Whether the value is the same for every key, so that the rewrite can
/// evaluate it once: a literal, a variable that the fold fun does not bind, or
/// a tuple or list of those. The rewrite removes the fun, so the value must not
/// refer to `fun_vars`.
fn is_constant(body: &Body, matched: &PlaceholderMatch, fun_vars: &[Var]) -> bool {
    let Some(code_id) = matched.code_id() else {
        return false;
    };
    match code_id {
        SubId::AnyExprId(AnyExprId::Expr(expr_id)) => {
            is_constant_expr(body, body.exprs[*expr_id].clone(), fun_vars)
        }
        SubId::Var(var) => !fun_vars.contains(var),
        SubId::Atom(_) => true,
        _ => false,
    }
}

fn is_constant_expr(body: &Body, expr: Expr, fun_vars: &[Var]) -> bool {
    match expr {
        Expr::Var(var) => !fun_vars.contains(&var),
        Expr::Literal(_) => true,
        Expr::Tuple { exprs: tuple_elems } => tuple_elems
            .iter()
            .all(|elem_id| is_constant_expr(body, body.exprs[*elem_id].clone(), fun_vars)),
        Expr::List {
            exprs: list_elems,
            tail: list_tail,
        } => {
            list_tail
                .is_none_or(|tail_id| is_constant_expr(body, body.exprs[tail_id].clone(), fun_vars))
                && list_elems
                    .iter()
                    .all(|elem_id| is_constant_expr(body, body.exprs[*elem_id].clone(), fun_vars))
        }
        _ => false,
    }
}

fn from_list_fixes(sema: &Semantic, file_id: FileId, matched: &Match) -> Option<Vec<Assist>> {
    let unncessary_fold_range = matched.range.range;
    let list_arg = matched.placeholder_text(sema, LIST_VAR)?;
    let mut builder = SourceChangeBuilder::new(file_id);
    let efficient_last = format!("maps:from_list({list_arg})");
    builder.replace(unncessary_fold_range, efficient_last);
    let fixes = vec![fix(
        "unnecessary_fold_to_build_map_from_list",
        "Rewrite to use maps:from_list/1",
        builder.finish(),
        unncessary_fold_range,
    )];
    Some(fixes)
}

fn from_keys_fixes(sema: &Semantic, file_id: FileId, matched: &Match) -> Option<Vec<Assist>> {
    let unncessary_fold_range = matched.range.range;
    let list_arg = matched.placeholder_text(sema, LIST_VAR)?;
    let value = matched.placeholder_text(sema, VALUE_VAR)?;
    let mut builder = SourceChangeBuilder::new(file_id);
    let efficient_last = format!("maps:from_keys({list_arg}, {value})");
    builder.replace(unncessary_fold_range, efficient_last);
    let fixes = vec![fix(
        "unnecessary_fold_to_build_map_from_keys",
        "Rewrite to use maps:from_keys/2",
        builder.finish(),
        unncessary_fold_range,
    )];
    Some(fixes)
}

#[cfg(test)]
mod tests {

    use expect_test::Expect;
    use expect_test::expect;

    use crate::diagnostics::Diagnostic;
    use crate::diagnostics::DiagnosticCode;
    use crate::tests;

    fn filter(d: &Diagnostic) -> bool {
        d.code == DiagnosticCode::UnnecessaryFoldToBuildMapFromList
    }

    #[track_caller]
    fn check_diagnostics(fixture: &str) {
        tests::check_filtered_diagnostics(fixture, &filter)
    }

    #[track_caller]
    fn check_fix(fixture_before: &str, fixture_after: Expect) {
        tests::check_fix(fixture_before, fixture_after)
    }

    #[test]
    fn detects_unnecessary_fold_maps_from_keys() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K => []} end, #{}, List).
         %%          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ weak: W0035: Unnecessary explicit fold to construct map from keys.
         %%                                                                 | 💡 Rewrite to use maps:from_keys/2
         %%                                                                 | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn detects_unnecessary_fold_maps_from_list() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun({K,V}, Acc) -> Acc#{K => V} end, #{}, List).
         %%          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ weak: W0035: Unnecessary explicit fold to construct map from list.
         %%                                                                    | 💡 Rewrite to use maps:from_list/1
         %%                                                                    | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_keys_when_filtering() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun(key=K, Acc) -> Acc#{K => []} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_list_when_filtering() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun({key=K,V}, Acc) -> Acc#{K => V} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_keys_when_mapping() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K + 1 => []} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_keys_when_value_mentions_fun_variable() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K => K} end, #{}, List).

         % elp:ignore W0017 (undefined_function)
         gn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K => {value, [K]}} end, #{}, List).

         % elp:ignore W0017 (undefined_function)
         hn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K => Acc} end, #{}, List).

         % elp:ignore W0017 (undefined_function)
         jn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K => [a | K]} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_keys_when_fun_variable_shadows_outer_variable() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List, K) -> lists:foldl(fun(K, Acc) -> Acc#{K => K} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_keys_when_value_is_not_constant() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun(K, Acc) -> Acc#{K => erlang:localtime()} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_fold_maps_from_list_when_mapping() {
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl(fun({K,V}, Acc) -> Acc#{K => V + 1} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn fixes_unnecessary_fold_maps_from_keys_literal() {
        check_fix(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:fo~ldl(fun(K, Acc) -> Acc#{K => []} end, #{}, List).
            "#,
            expect![[r#"
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_keys(List, []).
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_fold_maps_from_keys_var() {
        check_fix(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List, Value) -> lists:fo~ldl(fun(K, Acc) -> Acc#{K => Value} end, #{}, List).
            "#,
            expect![[r#"
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List, Value) -> maps:from_keys(List, Value).
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_fold_maps_from_keys_composite() {
        check_fix(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List, Value) -> lists:fo~ldl(fun(K, Acc) -> Acc#{K => {value, Value}} end, #{}, List).
            "#,
            expect![[r#"
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List, Value) -> maps:from_keys(List, {value, Value}).
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_fold_maps_from_list() {
        check_fix(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:fo~ldl(fun({K,V}, Acc) -> Acc#{K => V} end, #{}, List).
            "#,
            expect![[r#"
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list(List).
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_fold_preserving_comment_in_list_arg() {
        // The comment is inside the list argument (a placeholder), spliced
        // verbatim into the fix, so it is preserved.
        check_fix(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn() -> lists:fo~ldl(fun({K,V}, Acc) -> Acc#{K => V} end, #{}, [{1, 2}, % keep me
                                                                        {3, 4}]).
         "#,
            expect![[r#"
                -module(unneccessary_fold_to_build_map).

                % elp:ignore W0017 (undefined_function)
                fn() -> maps:from_list([{1, 2}, % keep me
                                                                               {3, 4}]).
   "#]],
        )
    }

    #[test]
    fn ignores_unnecessary_fold_with_comment_in_structure() {
        // The comment is attached to the `lists:foldl(...)` scaffolding the fix
        // discards, outside every placeholder, so it would be lost -- decline.
        check_diagnostics(
            r#"
         //- /src/unneccessary_fold_to_build_map.erl
         -module(unneccessary_fold_to_build_map).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> lists:foldl( % keep me
                                 fun({K,V}, Acc) -> Acc#{K => V} end, #{}, List).
            "#,
        )
    }

    #[test]
    fn does_not_panic_for_macro_expanding_to_multiple_clauses() {
        // Regression test: a top-level macro that expands to several function
        // clauses used to make the SSR matcher index an expression id that was
        // out of bounds for the body it resolved against, panicking the whole
        // lint run.
        let fixture = r#"
         //- /src/main.erl
         -module(main).

         -define(CLAUSES,
                 f(a) -> ok;
                 f(B) -> {B}).

         ?CLAUSES.
            "#;
        check_diagnostics(fixture);
    }
}
