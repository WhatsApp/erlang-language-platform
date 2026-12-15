/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_ide_db::elp_base_db::FileId;
use hir::Semantic;

use crate::FunctionMatch;
use crate::codemod_helpers::CheckCallCtx;
// @fb-only: use crate::diagnostics;
use crate::diagnostics::DiagnosticCode;
use crate::diagnostics::FunctionCallLinter;
use crate::diagnostics::Linter;
use crate::lazy_function_matches;

pub(crate) struct AtomsExhaustionLinter;

impl Linter for AtomsExhaustionLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::AtomsExhaustion
    }
    fn description(&self) -> &'static str {
        "Risk of atoms exhaustion."
    }
    fn should_process_generated_files(&self) -> bool {
        true
    }
    fn should_process_test_files(&self) -> bool {
        false
    }
    #[rustfmt::skip]
    // @fb-only: fn should_process_file_id(&self, sema: &Semantic, file_id: FileId) -> bool {
    fn should_process_file_id(&self, _sema: &Semantic, _file_id: FileId) -> bool { // @oss-only
        // @fb-only: diagnostics::meta_only::is_relevant_file(sema.db, file_id)
        true // @oss-only
    }
}

impl FunctionCallLinter for AtomsExhaustionLinter {
    type Context = ();

    fn matches_functions(&self) -> Vec<FunctionMatch> {
        lazy_function_matches![
            vec![
                FunctionMatch::mfa("erlang", "binary_to_atom", 1),
                FunctionMatch::mfa("erlang", "binary_to_atom", 2),
                FunctionMatch::mfa("erlang", "list_to_atom", 1),
                // T187850479: Make it configurable
                // FunctionMatch::mfa("erlang", "binary_to_term", 1),
                // FunctionMatch::mfa("erlang", "binary_to_term", 2),
            ]
            .into_iter()
            // @fb-only: .chain(diagnostics::meta_only::atoms_exhaustion_matches().into_iter())
            .collect::<Vec<_>>()
        ]
    }

    fn check_match(&self, context: &CheckCallCtx<'_, ()>) -> Option<Self::Context> {
        #[rustfmt::skip]
        // @fb-only: let sema = context.in_clause.sema;
        // @fb-only: let is_safe =
            // @fb-only: diagnostics::meta_only::atoms_exhaustion_is_safe(sema, context.in_clause, context.parents);
        let is_safe = false; // @oss-only
        if !is_safe {
            match context.args.as_slice() {
                [_, options] => {
                    let body = context.in_clause.body();
                    match &body[options].literal_list_contains_atom(context.in_clause, "safe") {
                        Some(true) => None,
                        _ => Some(()),
                    }
                }
                _ => Some(()),
            }
        } else {
            None
        }
    }
}

pub static LINTER: AtomsExhaustionLinter = AtomsExhaustionLinter;

#[cfg(test)]
mod tests {

    use crate::DiagnosticsConfig;
    use crate::diagnostics::DiagnosticCode;
    use crate::tests;

    #[test]
    fn test_list_to_atom() {
        tests::check_diagnostics(
            r#"
//- /src/main.erl
   -module(main).
   -export([main/0]).
   main() ->
     erlang:list_to_atom(foo),
%%   ^^^^^^^^^^^^^^^^^^^ warning: W0023: Risk of atoms exhaustion.
%%                     | 💡 <suppression>
     list_to_atom(foo).
%%   ^^^^^^^^^^^^ warning: W0023: Risk of atoms exhaustion.
%%              | 💡 <suppression>

//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
   -module(erlang).
   -export([list_to_atom/1]).
   list_to_atom(_) -> ok.
            "#,
        )
    }

    #[test]
    fn test_binary_to_atom() {
        tests::check_diagnostics(
            r#"
//- /src/main.erl
   -module(main).
   -export([main/0]).
   main() ->
     erlang:binary_to_atom(foo),
%%   ^^^^^^^^^^^^^^^^^^^^^ warning: W0023: Risk of atoms exhaustion.
%%                       | 💡 <suppression>
     binary_to_atom(foo).
%%   ^^^^^^^^^^^^^^ warning: W0023: Risk of atoms exhaustion.
%%                | 💡 <suppression>

//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
   -module(erlang).
   -export([binary_to_atom/1]).
   binary_to_atom(_) -> ok.
            "#,
        )
    }

    #[test]
    fn test_binary_to_atom_in_cast_macros() {
        tests::check_diagnostics_with_config(
            DiagnosticsConfig::default().disable(DiagnosticCode::UncheckedCast),
            r#"
//- /src/value_decoder.erl
-module(value_decoder).
-export([decode/2]).
-define(CHECKED_CAST(Expr, Type), (Expr :: Type)).
-define(UNCHECKED_CAST(Expr, Type), (Expr :> Type)).

decode(checked, Text) -> decode_checked(Text);
decode(unchecked, Text) -> decode_unchecked(Text).

decode_checked(Text) when is_list(Text) ->
    decode_checked(list_to_binary(Text));
decode_checked(Text) when is_binary(Text) ->
    ?CHECKED_CAST(binary_to_atom(string:lowercase(Text)), atom()).
%%  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ warning: W0023: Risk of atoms exhaustion.
%%                                                                | 💡 <suppression>

decode_unchecked(Text) when is_list(Text) ->
    decode_unchecked(list_to_binary(Text));
decode_unchecked(Text) when is_binary(Text) ->
    ?UNCHECKED_CAST(binary_to_atom(string:lowercase(Text)), atom()).
%%  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ warning: W0023: Risk of atoms exhaustion.
%%                                                                  | 💡 <suppression>

//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
-module(erlang).
-export([binary_to_atom/1, is_binary/1, is_list/1, list_to_binary/1]).
binary_to_atom(_) -> ok.
is_binary(_) -> true.
is_list(_) -> true.
list_to_binary(_) -> <<>>.

//- /opt/lib/stdlib-3.17/src/string.erl otp_app:/opt/lib/stdlib-3.17
-module(string).
-export([lowercase/1]).
lowercase(Text) -> Text.
            "#,
        )
    }

    #[test]
    fn test_binary_to_term() {
        tests::check_diagnostics(
            r#"
//- /src/main.erl
   -module(main).
   -export([main/0]).
   main() ->
     Foo = term_to_binary(foo),
     binary_to_term(Foo),
     Bar = term_to_binary(bar),
     erlang:binary_to_term(Bar).

//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
   -module(erlang).
   -export([binary_to_term/1, term_to_binary/1]).
   binary_to_term(_) -> ok.
   term_to_binary(_) -> ok.
            "#,
        )
    }

    #[test]
    fn test_binary_to_term_safe() {
        tests::check_diagnostics(
            r#"
//- /src/main.erl
   -module(main).
   -export([main/0]).
   main() ->
     Foo = term_to_binary(foo),
     binary_to_term(Foo, [safe]),

     Bar = term_to_binary(bar),
     erlang:binary_to_term(Bar, [safe]).

//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
   -module(erlang).
   -export([binary_to_term/2, term_to_binary/1]).
   binary_to_term(_, _) -> ok.
   term_to_binary(_) -> ok.
            "#,
        )
    }

    #[test]
    fn test_binary_to_term_unsafe() {
        tests::check_diagnostics(
            r#"
//- /src/main.erl
   -module(main).
   -export([main/0]).
   main() ->
     Foo = term_to_binary(foo),
     binary_to_term(Foo, []),
     Bar = term_to_binary(bar),
     erlang:binary_to_term(Bar, []).

//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
   -module(erlang).
   -export([binary_to_term/2, term_to_binary/1]).
   binary_to_term(_, _) -> ok.
   term_to_binary(_) -> ok.
            "#,
        )
    }
}
