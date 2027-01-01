/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Lint: unnecessary_map_from_list_around_comprehension
//!
//! warn on code of the form `maps:from_list([{K,V} || {K,V} <- L])` and suggest `#{K => V || {K, V} <- L]}`
//!
//! on OTP 29 and later, also warn on the multi-valued form
//! `maps:from_list([{K1,V1}, {K2,V2} || X <- L])` and suggest `#{K1 => V1, K2 => V2 || X <- L}`

use std::sync::LazyLock;

use elp_ide_db::DiagnosticCode;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::source_change::SourceChangeBuilder;
use elp_ide_ssr::Match;
use elp_ide_ssr::SubId;
use elp_project_model::otp::Otp;
use elp_syntax::AstNode;
use elp_syntax::TextRange;
use hir::AnyExprId;
use hir::Body;
use hir::Expr;
use hir::ExprId;
use hir::Semantic;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;
use hir::fold::Strategy;

use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::Severity;
use crate::diagnostics::SsrPatternsLinter;
use crate::fix;

pub(crate) struct UnnecessaryMapFromListAroundComprehensionLinter;

impl Linter for UnnecessaryMapFromListAroundComprehensionLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::UnnecessaryMapFromListAroundComprehension
    }

    fn description(&self) -> &'static str {
        "Unnecessary intermediate list allocated."
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::WeakWarning
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum GeneratorStrictness {
    Strict,
    NonStrict,
}

/// What the list comprehension emits in each iteration.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum Template {
    /// One `{Key, Value}` tuple.
    Single,
    /// Two or more `{Key, Value}` tuples, as a multi-valued comprehension.
    Multi,
}

impl SsrPatternsLinter for UnnecessaryMapFromListAroundComprehensionLinter {
    type Context = (Template, GeneratorStrictness);

    fn strategy(&self) -> Strategy {
        Strategy {
            macros: MacroStrategy::DoNotExpand, // We don't want to rewrite across a macro boundary
            parens: ParenStrategy::InvisibleParens,
        }
    }

    fn patterns(&self) -> &'static [(String, Self::Context)] {
        static PATTERNS: LazyLock<Vec<(String, (Template, GeneratorStrictness))>> = LazyLock::new(
            || {
                let mut patterns = vec![
                    (
                        format!(
                            "ssr: maps:from_list([{{{KEY_VAR},{VALUE_VAR}}} || {BINDING_VAR} <- {GENERATOR_VAR}, {CONDS_GLOB}])."
                        ),
                        (Template::Single, GeneratorStrictness::NonStrict),
                    ),
                    (
                        format!(
                            "ssr: maps:from_list([{{{KEY_VAR},{VALUE_VAR}}} || {BINDING_VAR} <:- {GENERATOR_VAR}, {CONDS_GLOB}])."
                        ),
                        (Template::Single, GeneratorStrictness::Strict),
                    ),
                ];
                if Otp::supports_multi_valued_comprehensions() {
                    patterns.extend([
                        (
                            format!(
                                "ssr: maps:from_list([{PAIRS_GLOB} || {BINDING_VAR} <- {GENERATOR_VAR}, {CONDS_GLOB}])."
                            ),
                            (Template::Multi, GeneratorStrictness::NonStrict),
                        ),
                        (
                            format!(
                                "ssr: maps:from_list([{PAIRS_GLOB} || {BINDING_VAR} <:- {GENERATOR_VAR}, {CONDS_GLOB}])."
                            ),
                            (Template::Multi, GeneratorStrictness::Strict),
                        ),
                    ]);
                }
                patterns
            },
        );

        &PATTERNS
    }

    fn is_match_valid(
        &self,
        (template, _strictness): &Self::Context,
        matched: &Match,
        ctx: &LinterContext,
    ) -> Option<bool> {
        let template_ranges = match template {
            Template::Single => vec![
                matched.placeholder_range(KEY_VAR)?,
                matched.placeholder_range(VALUE_VAR)?,
            ],
            Template::Multi => {
                let body = matched.matched_node_body.get_body(ctx.sema)?;
                let Some(pairs) = template_pairs(&body, matched) else {
                    return Some(false);
                };
                pairs
                    .iter()
                    .flat_map(|(key, value)| [*key, *value])
                    .map(|id| Some(body.range_for_any(ctx.sema, AnyExprId::Expr(id))?.range))
                    .collect::<Option<Vec<_>>>()?
            }
        };
        Some(comments_are_kept(ctx.sema, matched, &template_ranges))
    }

    fn fixes(
        &self,
        (template, strictness): &Self::Context,
        matched: &Match,
        ctx: &LinterContext,
    ) -> Option<Vec<elp_ide_assists::Assist>> {
        let inefficient_comprehension_range = matched.range.range;
        let binding = matched.placeholder_text(ctx.sema, BINDING_VAR)?;
        let associations = match template {
            Template::Single => {
                let key = matched.placeholder_text(ctx.sema, KEY_VAR)?;
                let value = matched.placeholder_text(ctx.sema, VALUE_VAR)?;
                format!("{key} => {value}")
            }
            Template::Multi => {
                let body = matched.matched_node_body.get_body(ctx.sema)?;
                template_pairs(&body, matched)?
                    .iter()
                    .map(|(key, value)| {
                        let key = body.text_for_any(ctx.sema, AnyExprId::Expr(*key))?;
                        let value = body.text_for_any(ctx.sema, AnyExprId::Expr(*value))?;
                        Some(format!("{key} => {value}"))
                    })
                    .collect::<Option<Vec<_>>>()?
                    .join(", ")
            }
        };
        let generator = matched.placeholder_text(ctx.sema, GENERATOR_VAR)?;
        let conds = matched.placeholder_texts(ctx.sema, CONDS_GLOB)?;

        let mut builder = SourceChangeBuilder::new(ctx.file_id);
        let conds_str = if !conds.is_empty() {
            format!(", {}", conds.join(", "))
        } else {
            String::new()
        };
        let arrow = match strictness {
            GeneratorStrictness::Strict => "<:-",
            GeneratorStrictness::NonStrict => "<-",
        };
        let direct_comprehension =
            format!("#{{ {associations} || {binding} {arrow} {generator}{conds_str} }}");
        builder.replace(inefficient_comprehension_range, direct_comprehension);
        let fixes = vec![fix(
            "unnecessary_map_from_list_around_comprehension",
            "Rewrite to construct the map directly from the comprehension",
            builder.finish(),
            inefficient_comprehension_range,
        )];
        Some(fixes)
    }
}

/// The key and value of each element of a multi-valued template, when every
/// element is syntactically a `{Key, Value}` tuple. A single element is left to
/// the `Template::Single` patterns.
fn template_pairs(body: &Body, matched: &Match) -> Option<Vec<(ExprId, ExprId)>> {
    let elements = matched.placeholder_glob_subids(PAIRS_GLOB)?;
    if elements.len() < 2 {
        return None;
    }
    // Look through parentheses but not into macros, as the patterns do.
    let body = body.index_with_strategy(LINTER.strategy());
    elements
        .iter()
        .map(|element| {
            let SubId::AnyExprId(AnyExprId::Expr(expr_id)) = element else {
                return None;
            };
            let Expr::Tuple { exprs } = &body[*expr_id] else {
                return None;
            };
            let [key, value] = exprs.as_slice() else {
                return None;
            };
            Some((*key, *value))
        })
        .collect()
}

/// Whether the fix keeps every comment in the match. The fix copies the keys,
/// the values, the binding, the generator and each filter verbatim, and
/// rebuilds the syntax around them, so a comment anywhere else would be lost.
fn comments_are_kept(sema: &Semantic, matched: &Match, template_ranges: &[TextRange]) -> bool {
    let kept: Vec<TextRange> = template_ranges
        .iter()
        .copied()
        .chain(matched.placeholder_range(BINDING_VAR))
        .chain(matched.placeholder_range(GENERATOR_VAR))
        .chain(
            matched
                .placeholder_glob_ranges(sema, CONDS_GLOB)
                .unwrap_or_default(),
        )
        .collect();
    matched
        .comments(sema)
        .unwrap_or_default()
        .iter()
        .all(|comment| {
            let range = comment.syntax().text_range();
            kept.iter()
                .any(|kept_range| kept_range.contains_range(range))
        })
}

pub(crate) static LINTER: UnnecessaryMapFromListAroundComprehensionLinter =
    UnnecessaryMapFromListAroundComprehensionLinter;

static GENERATOR_VAR: &str = "_@Generator";
static BINDING_VAR: &str = "_@Binding";
static KEY_VAR: &str = "_@Key";
static VALUE_VAR: &str = "_@Value";
static PAIRS_GLOB: &str = "_@@Pairs";
static CONDS_GLOB: &str = "_@@Conds";

#[cfg(test)]
mod tests {

    use elp_project_model::otp::Otp;
    use expect_test::Expect;
    use expect_test::expect;

    use crate::diagnostics::Diagnostic;
    use crate::diagnostics::DiagnosticCode;
    use crate::tests;

    fn filter(d: &Diagnostic) -> bool {
        d.code == DiagnosticCode::UnnecessaryMapFromListAroundComprehension
    }

    #[track_caller]
    fn check_diagnostics(fixture: &str) {
        tests::check_filtered_diagnostics(fixture, &filter)
    }

    #[track_caller]
    fn check_fix(fixture_before: &str, fixture_after: Expect) {
        tests::check_fix(fixture_before, fixture_after)
    }

    #[track_caller]
    fn check_multi_valued_diagnostics(fixture: &str) {
        if Otp::supports_multi_valued_comprehensions() {
            check_diagnostics(fixture)
        }
    }

    #[track_caller]
    fn check_multi_valued_fix(fixture_before: &str, fixture_after: Expect) {
        if Otp::supports_multi_valued_comprehensions() {
            check_fix(fixture_before, fixture_after)
        }
    }

    #[test]
    fn ignores_when_element_is_not_syntactically_a_pair() {
        check_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([Pair || Pair <- List]).
            "#,
        )
    }

    #[test]
    fn detects_unnecessary_maps_from_list_around_comprehension_when_deconstructing_list_elem() {
        check_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K + 1, V + 2} || {K,V} <- List]).
         %%          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ weak: W0036: Unnecessary intermediate list allocated.
         %%                                                          | 💡 Rewrite to construct the map directly from the comprehension
         %%                                                          | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn detects_unnecessary_maps_from_list_around_comprehension_when_binding_whole_list_elem() {
        check_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{element(1, Pair) + 1, element(2, Pair) + 2} || Pair <- List]).
         %%          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ weak: W0036: Unnecessary intermediate list allocated.
         %%                                                                                       | 💡 Rewrite to construct the map directly from the comprehension
         %%                                                                                       | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_around_comprehension_when_deconstructing_list_elem() {
        check_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([{K + 1, V + 2} || {K,V} <- List]).
            "#,
            expect![[r#"
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> #{ K + 1 => V + 2 || {K,V} <- List }.
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_around_comprehension_when_binding_whole_list_elem() {
        check_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([{element(1, Pair) + 1, element(2, Pair) + 2} || Pair <- List]).
            "#,
            expect![[r#"
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> #{ element(1, Pair) + 1 => element(2, Pair) + 2 || Pair <- List }.
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_around_comprehension_with_guard() {
        check_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([{K + 1, V + 2} || {K,V} <- List, V > 8]).
            "#,
            expect![[r#"
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> #{ K + 1 => V + 2 || {K,V} <- List, V > 8 }.
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_around_comprehension_strict_with_guard() {
        check_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([{K + 1, V + 2} || {K,V} <:- List, V > 8]).
            "#,
            expect![[r#"
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> #{ K + 1 => V + 2 || {K,V} <:- List, V > 8 }.
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_preserving_comment_in_generator() {
        // The comment is inside the generator expression (a placeholder),
        // spliced verbatim into the fix, so it is preserved.
        check_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn() -> maps:from_l~ist([{K, V} || {K,V} <- [{1, 2}, % keep me
                                                      {3, 4}]]).
         "#,
            expect![[r#"
                -module(unnecessary_maps_from_list_around_comprehension).

                % elp:ignore W0017 (undefined_function)
                fn() -> #{ K => V || {K,V} <- [{1, 2}, % keep me
                                                             {3, 4}] }.
   "#]],
        )
    }

    #[test]
    fn ignores_unnecessary_maps_from_list_with_comment_in_structure() {
        // The comment is attached to the `maps:from_list(...)` wrapper the fix
        // discards, outside every placeholder, so it would be lost -- decline.
        check_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list( % keep me
                                    [{K, V} || {K,V} <- List]).
            "#,
        )
    }

    #[test]
    fn detects_unnecessary_maps_from_list_around_multi_valued_comprehension() {
        check_multi_valued_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K, V}, {V, K} || {K,V} <- List]).
         %%          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ weak: W0036: Unnecessary intermediate list allocated.
         %%                                                          | 💡 Rewrite to construct the map directly from the comprehension
         %%                                                          | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn ignores_multi_valued_comprehension_before_otp_29() {
        if !Otp::supports_multi_valued_comprehensions() {
            check_diagnostics(
                r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K, V}, {V, K} || {K,V} <- List]).
            "#,
            )
        }
    }

    #[test]
    fn ignores_multi_valued_comprehension_when_an_element_is_not_syntactically_a_pair() {
        check_multi_valued_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K, V}, Pair || {K,V} = Pair <- List]).
            "#,
        )
    }

    #[test]
    fn ignores_multi_valued_comprehension_with_comment_in_a_pair() {
        // The fix rebuilds each pair from its key and value, so a comment
        // between them would be lost -- decline.
        check_multi_valued_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K, % keep me
                                      V}, {V, K} || {K,V} <- List]).
            "#,
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_around_multi_valued_comprehension() {
        check_multi_valued_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([{K, V}, {V, K} || {K,V} <- List]).
         "#,
            expect![[r#"
                -module(unnecessary_maps_from_list_around_comprehension).

                % elp:ignore W0017 (undefined_function)
                fn(List) -> #{ K => V, V => K || {K,V} <- List }.
            "#]],
        )
    }

    #[test]
    fn fixes_unnecessary_maps_from_list_around_multi_valued_comprehension_strict_with_guard() {
        check_multi_valued_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([{K, V}, {V, K}, {K + V, V - K} || {K,V} <:- List, V > 8]).
         "#,
            expect![[r#"
                -module(unnecessary_maps_from_list_around_comprehension).

                % elp:ignore W0017 (undefined_function)
                fn(List) -> #{ K => V, V => K, K + V => V - K || {K,V} <:- List, V > 8 }.
            "#]],
        )
    }

    #[test]
    fn fixes_multi_valued_comprehension_preserving_comment_in_generator() {
        check_multi_valued_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn() -> maps:from_l~ist([{K, V}, {V, K} || {K,V} <- [{1, 2}, % keep me
                                                              {3, 4}]]).
         "#,
            expect![[r#"
                -module(unnecessary_maps_from_list_around_comprehension).

                % elp:ignore W0017 (undefined_function)
                fn() -> #{ K => V, V => K || {K,V} <- [{1, 2}, % keep me
                                                                     {3, 4}] }.
            "#]],
        )
    }

    #[test]
    fn fixes_multi_valued_comprehension_with_parenthesized_pair() {
        check_multi_valued_fix(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_l~ist([({K, V}), {V, K} || {K,V} <- List]).
         "#,
            expect![[r#"
                -module(unnecessary_maps_from_list_around_comprehension).

                % elp:ignore W0017 (undefined_function)
                fn(List) -> #{ K => V, V => K || {K,V} <- List }.
            "#]],
        )
    }

    #[test]
    fn ignores_multi_valued_comprehension_with_macro_element() {
        // The lint does not rewrite across a macro boundary.
        check_multi_valued_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).
         -define(PAIR(K, V), {K, V}).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([?PAIR(K, V), {V, K} || {K,V} <- List]).
            "#,
        )
    }

    #[test]
    fn ignores_multi_valued_comprehension_with_second_generator() {
        check_multi_valued_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(Ks, Vs) -> maps:from_list([{K, V}, {V, K} || K <- Ks, V <- Vs]).
            "#,
        )
    }

    #[test]
    fn ignores_multi_valued_comprehension_with_comment_between_filters() {
        // The fix copies each filter on its own, so a comment between two
        // filters would be lost -- decline.
        check_multi_valued_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K, V}, {V, K} || {K,V} <- List, K > 1, % keep me
                                                        V > 2]).
            "#,
        )
    }

    #[test]
    fn ignores_unnecessary_maps_from_list_with_comment_between_filters() {
        // The fix copies each filter on its own, so a comment between two
        // filters would be lost -- decline.
        check_diagnostics(
            r#"
         //- /src/unnecessary_maps_from_list_around_comprehension.erl
         -module(unnecessary_maps_from_list_around_comprehension).

         % elp:ignore W0017 (undefined_function)
         fn(List) -> maps:from_list([{K, V} || {K,V} <- List, K > 1, % keep me
                                                V > 2]).
            "#,
        )
    }
}
