/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

// Diagnostic: mutable-variable
//
// Diagnostic for detecting OTP mutable variable bug
// https://github.com/erlang/otp/issues/6873
//
// We are looking for a chain of match expressions where the
// constituent elements are already bound.
//
// ```erlang
// test() ->
//     Zero = 0,
//     One = 1,
//
//     Result = One = Zero,
//     ^^^^^^^^^^^^^^^^^^^
// ```
//

use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileRange;
use hir::AnyExpr;
use hir::Expr;
use hir::Semantic;
use hir::Strategy;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;

use crate::diagnostics::DiagnosticCode;
use crate::diagnostics::GenericLinter;
use crate::diagnostics::GenericLinterMatchContext;
use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::Severity;

pub(crate) struct MutableVariableLinter;

impl Linter for MutableVariableLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::MutableVarBug
    }

    fn description(&self) -> &'static str {
        "Possible mutable variable bug"
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::Error
    }

    fn should_process_generated_files(&self) -> bool {
        true
    }
}

impl GenericLinter for MutableVariableLinter {
    type Context = ();

    fn matches(&self, ctx: &LinterContext) -> Option<Vec<GenericLinterMatchContext<()>>> {
        let sema = ctx.sema;
        let file_id = ctx.file_id;
        let mut res = Vec::new();
        let bound_vars_by_function = sema.bound_vars_by_function(file_id);
        sema.def_map_local(file_id)
            .get_function_clauses()
            .for_each(|(_, def)| {
                if let Some(bound_vars) = bound_vars_by_function.get(&def.function_clause_id) {
                    for in_clause in def.in_clauses(sema, def) {
                        in_clause.fold_clause(
                            Strategy {
                                macros: MacroStrategy::Expand,
                                parens: ParenStrategy::InvisibleParens,
                            },
                            (),
                            &mut |acc, ctx| {
                                if let AnyExpr::Expr(Expr::Match { lhs: _, rhs }) = ctx.item
                                    && let Expr::Match { lhs, rhs: _ } = &in_clause[rhs]
                                    && bound_vars.contains(lhs)
                                    && let Some(range) = in_clause.range_for_any(ctx.item_id)
                                    && range.file_id == def.file.file_id
                                {
                                    res.push(GenericLinterMatchContext {
                                        range: FileRange {
                                            file_id: range.file_id,
                                            range: range.range,
                                        },
                                        context: (),
                                    });
                                };
                                acc
                            },
                        );
                    }
                }
            });
        Some(res)
    }
}

pub(crate) static LINTER: MutableVariableLinter = MutableVariableLinter;

#[cfg(test)]
mod tests {

    use crate::tests::check_diagnostics;

    #[test]
    fn mutable_variable_in_later_clause_of_macro_generated_function() {
        check_diagnostics(
            r#"
//- /src/test.erl
-module(test).
-define(P, p(a) -> ok; p(b) -> Zero = 0, One = 1, Result = One = Zero, Result).
%%                                                ^^^^^^^^^^^^^^^^^^^ error: W0005: Possible mutable variable bug
%%                                                                  | 💡 <suppression>
?P.
"#,
        );
    }

    #[test]
    fn mutable_variable_1() {
        check_diagnostics(
            r#"
//- /src/test.erl
-module(test).

-export([test/0]).

test() ->
    Zero = 0,
    One = 1,

    Result = One = Zero,
%%  ^^^^^^^^^^^^^^^^^^^ error: W0005: Possible mutable variable bug
%%                    | 💡 <suppression>

    Result.
"#,
        );
    }

    #[test]
    fn mutable_variable_multiple_clauses() {
        check_diagnostics(
            r#"
//- /src/test.erl
-module(test).

-export([push_eligible/2]).

push_eligible(ProductPlatform, _Pu) ->
        case ProductPlatform of
            ProductPlatform ->
                false;
            ProductPlatform ->
                false
        end,
    false;
push_eligible(_ProductPlatform, Pu) ->
    AppVersion = ABUserInfo = Pu,
%%  ^^^^^^^^^^ warning: W0007: match is redundant
%%           | 💡 Remove match
%%           | 💡 <suppression>
%%               ^^^^^^^^^^ warning: W0007: match is redundant
%%                        | 💡 Remove match
%%                        | 💡 <suppression>
    false.

"#,
        );
    }
}
