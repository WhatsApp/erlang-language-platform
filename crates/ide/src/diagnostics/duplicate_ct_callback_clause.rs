/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

// Diagnostic: duplicate-ct-callback-clause (W0100)
//
// Return a warning if two clauses of a Common Test `init_per_testcase/2`,
// `end_per_testcase/2`, `init_per_group/2` or `end_per_group/2` callback only
// differ in the test case or group name they match.

use std::borrow::Cow;

use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileRange;
use elp_syntax::AstNode;
use elp_syntax::TextRange;
use elp_syntax::ast;
use fxhash::FxHashMap;
use hir::FunctionDef;
use hir::Literal;
use hir::Name;
use hir::NameArity;
use hir::Pat;
use hir::Semantic;
use hir::known;

use crate::common_test;
use crate::diagnostics::DiagnosticCode;
use crate::diagnostics::GenericLinter;
use crate::diagnostics::GenericLinterMatchContext;
use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::Severity;

pub(crate) struct DuplicateCtCallbackClauseLinter;

impl Linter for DuplicateCtCallbackClauseLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::DuplicateCtCallbackClause
    }

    fn description(&self) -> &'static str {
        "Common Test callback clause only differs from an earlier one in the name it matches."
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::Warning
    }

    fn should_process_headers(&self) -> bool {
        false
    }

    fn should_process_generated_files(&self) -> bool {
        false
    }

    fn should_process_file_id(&self, sema: &Semantic, file_id: FileId) -> bool {
        sema.module_name(file_id)
            .is_some_and(|name| common_test::is_suite(&name))
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Context {
    callback: NameArity,
    name: Name,
    earlier_name: Name,
}

impl GenericLinter for DuplicateCtCallbackClauseLinter {
    type Context = Context;

    fn matches(&self, ctx: &LinterContext) -> Option<Vec<GenericLinterMatchContext<Context>>> {
        let sema = ctx.sema;
        let file_id = ctx.file_id;
        let def_map = sema.def_map_local(file_id);
        let res = [
            &known::init_per_testcase,
            &known::end_per_testcase,
            &known::init_per_group,
            &known::end_per_group,
        ]
        .into_iter()
        .filter_map(|name| def_map.get_function(&NameArity::new((*name).clone(), 2)))
        .flat_map(|fun_def| duplicate_clauses(sema, file_id, fun_def))
        .collect();
        Some(res)
    }

    fn match_description(&self, context: &Self::Context) -> Cow<'_, str> {
        Cow::Owned(format!(
            "This {} clause for '{}' is the same as the one for '{}', apart from the name it matches. Merge them into one clause.",
            context.callback, context.name, context.earlier_name
        ))
    }
}

pub static LINTER: DuplicateCtCallbackClauseLinter = DuplicateCtCallbackClauseLinter;

/// A clause whose first argument is an atom literal.
struct NamedClause {
    name: Name,
    name_range: TextRange,
    /// The clause without its function name and first argument: the
    /// non-trivia tokens of its other arguments, guard and body.
    rest: String,
}

/// The clauses that are the same as an earlier clause, apart from the atom
/// their first argument matches. Merging such a clause into the earlier one
/// moves it before the clauses in between, so only the leading run of clauses
/// that match an atom is considered, and a clause is not reported when one in
/// between matches the same atom.
fn duplicate_clauses(
    sema: &Semantic,
    file_id: FileId,
    fun_def: &FunctionDef,
) -> Vec<GenericLinterMatchContext<Context>> {
    let source_file = sema.parse(file_id).value;
    let fun_body = fun_def.in_function_body(sema, fun_def);
    let clauses: Vec<NamedClause> = fun_def
        .function_clauses
        .iter()
        .zip(fun_body.clauses())
        .map_while(|(clause, (clause_id, clause_body))| {
            if clause_body.from_macro.is_some() {
                return None;
            }
            let pat_id = clause_body.clause.pats.first()?;
            let Pat::Literal(Literal::Atom(atom)) = &fun_body.in_clause(clause_id)[*pat_id] else {
                return None;
            };
            let ast::FunctionOrMacroClause::FunctionClause(syntax) =
                clause.form_id.get(&source_file).clause()?
            else {
                return None;
            };
            let name_range = syntax.args()?.args().next()?.syntax().text_range();
            let skipped = [syntax.name()?.syntax().text_range(), name_range];
            let rest = syntax
                .syntax()
                .descendants_with_tokens()
                .filter_map(|element| element.into_token())
                .filter(|token| !token.kind().is_trivia())
                .filter(|token| {
                    !skipped
                        .iter()
                        .any(|range| range.contains_range(token.text_range()))
                })
                .map(|token| token.text().to_string())
                .collect::<Vec<_>>()
                .join(" ");
            Some(NamedClause {
                name: atom.as_name(),
                name_range,
                rest,
            })
        })
        .collect();

    let mut first_with_rest: FxHashMap<&str, usize> = FxHashMap::default();
    clauses
        .iter()
        .enumerate()
        .filter_map(|(idx, clause)| {
            let earlier = *first_with_rest.entry(&clause.rest).or_insert(idx);
            let in_between = clauses.get(earlier..idx)?;
            if idx == earlier || in_between.iter().any(|c| c.name == clause.name) {
                return None;
            }
            Some(GenericLinterMatchContext {
                range: FileRange {
                    file_id,
                    range: clause.name_range,
                },
                context: Context {
                    callback: fun_def.name.clone(),
                    name: clause.name.clone(),
                    earlier_name: clauses[earlier].name.clone(),
                },
            })
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use crate::diagnostics::DiagnosticCode;
    use crate::diagnostics::DiagnosticsConfig;
    use crate::tests::check_diagnostics_with_config;

    fn config() -> DiagnosticsConfig {
        DiagnosticsConfig::default()
            .disable(DiagnosticCode::UndefinedFunction)
            .disable(DiagnosticCode::RedundantCtCallback)
    }

    #[track_caller]
    fn check_diagnostics(fixture: &str) {
        check_diagnostics_with_config(config(), fixture)
    }

    #[test]
    fn duplicate_testcase_clauses_are_reported() {
        check_diagnostics(
            r#"
//- /test/main_SUITE.erl
-module(main_SUITE).
-export([init_per_testcase/2, end_per_testcase/2]).

init_per_testcase(a, Config) ->
    meck:new([m], [passthrough]),
    Config;
init_per_testcase(b, Config) ->
    Config;
   init_per_testcase(c, Config) ->
%%                   ^ warning: W0100: This init_per_testcase/2 clause for 'c' is the same as the one for 'a', apart from the name it matches. Merge them into one clause.
%%                   | 💡 <suppression>
    %% A comment does not make it different.
    meck:new([m],
             [passthrough]),
    Config;
init_per_testcase(_, Config) ->
    Config.

end_per_testcase(a, _Config) -> meck:unload(m);
   end_per_testcase(c, _Config) -> meck:unload(m);
%%                  ^ warning: W0100: This end_per_testcase/2 clause for 'c' is the same as the one for 'a', apart from the name it matches. Merge them into one clause.
%%                  | 💡 <suppression>
end_per_testcase(_, _Config) -> ok.
            "#,
        );
    }

    #[test]
    fn duplicate_group_clauses_are_reported() {
        check_diagnostics(
            r#"
//- /test/main_SUITE.erl
-module(main_SUITE).
-export([init_per_group/2, end_per_group/2]).

init_per_group(g1, Config) -> [{mode, fast} | Config];
   init_per_group(g2, Config) -> [{mode, fast} | Config];
%%                ^^ warning: W0100: This init_per_group/2 clause for 'g2' is the same as the one for 'g1', apart from the name it matches. Merge them into one clause.
%%                 | 💡 <suppression>
   init_per_group(g3, Config) -> [{mode, fast} | Config].
%%                ^^ warning: W0100: This init_per_group/2 clause for 'g3' is the same as the one for 'g1', apart from the name it matches. Merge them into one clause.
%%                 | 💡 <suppression>

end_per_group(_Group, _Config) -> ok.
            "#,
        );
    }

    #[test]
    fn clauses_that_differ_are_not_reported() {
        check_diagnostics(
            r#"
//- /test/main_SUITE.erl
-module(main_SUITE).
-export([init_per_testcase/2]).

init_per_testcase(a, Config) -> [{key, a} | Config];
init_per_testcase(b, Config) -> [{key, b} | Config];
init_per_testcase(c, Config) when is_list(Config) -> Config;
init_per_testcase(d, C) -> C;
init_per_testcase(e, Config) -> Config.
            "#,
        );
    }

    #[test]
    fn clauses_after_a_catch_all_are_not_reported() {
        check_diagnostics(
            r#"
//- /test/main_SUITE.erl
-module(main_SUITE).
-export([init_per_testcase/2]).

init_per_testcase(a, Config) -> [{key, value} | Config];
init_per_testcase(TestCase, Config) when TestCase =/= b -> Config;
init_per_testcase(b, Config) -> [{key, value} | Config].
            "#,
        );
    }

    #[test]
    fn clause_shadowed_in_between_is_not_reported() {
        check_diagnostics(
            r#"
//- /test/main_SUITE.erl
-module(main_SUITE).
-export([init_per_testcase/2]).

init_per_testcase(a, Config) -> [{key, value} | Config];
init_per_testcase(b, Config) when length(Config) > 1 -> Config;
init_per_testcase(b, Config) -> [{key, value} | Config].
            "#,
        );
    }

    #[test]
    fn non_suite_module_is_not_reported() {
        check_diagnostics(
            r#"
//- /src/helper.erl
-module(helper).
-export([init_per_testcase/2]).

init_per_testcase(a, Config) -> Config;
init_per_testcase(b, Config) -> Config.
            "#,
        );
    }
}
