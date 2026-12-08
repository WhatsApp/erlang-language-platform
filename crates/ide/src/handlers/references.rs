/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! This module implements a reference search.
//! First, the element at the cursor position must be either an `ast::Atom`
//! or `ast::Var`. We first try to resolve it as if it was a definition of a symbol
//! (e.g. module attribute), and if that fails, we try to treat it as a reference.
//! Either way, we obtain element's HIR.
//! After that, we collect files that might contain references and look
//! for text occurrences of the identifier. If there's an `ast::Name`
//! at the index that the match starts at and its tree parent is
//! resolved to the search element SymbolDefinition, we get a reference.

use elp_ide_db::ReferenceType;
use elp_ide_db::SymbolClass;
use elp_ide_db::SymbolDefinition;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::find_best_token;
use elp_syntax::AstNode;
use elp_syntax::TextRange;
use fxhash::FxHashMap;
use hir::Semantic;

use crate::FilePosition;
use crate::NavigationTarget;
use crate::ToNav;

#[derive(Debug, Clone)]
pub struct ReferenceSearchResult {
    pub declaration: NavigationTarget,
    pub references: FxHashMap<FileId, Vec<TextRange>>,
}

// Feature: Find All References
//
// Shows all references of the item at the cursor location
//
// |===
// | Editor  | Shortcut
//
// | VS Code | kbd:[Shift+Alt+F12]
// |===
pub(crate) fn find_all_refs(
    sema: &Semantic<'_>,
    position: FilePosition,
) -> Option<Vec<ReferenceSearchResult>> {
    let _p = tracing::info_span!("find_all_refs").entered();
    let search = move |def: SymbolDefinition| {
        let declaration = def.to_nav(sema.db);
        let usages = match def {
            SymbolDefinition::Function(_) => def.usages(sema).direct_only().all(),
            _ => def.usages(sema).all(),
        };

        let references = usages
            .into_iter()
            .map(|(file_id, refs)| {
                (
                    file_id,
                    refs.into_iter()
                        .map(|name| name.syntax().text_range())
                        .collect(),
                )
            })
            .collect();

        ReferenceSearchResult {
            declaration,
            references,
        }
    };

    let token = find_best_token(sema, position)?;

    match SymbolClass::classify(sema, token)? {
        SymbolClass::Definition(def) => Some(vec![search(def)]),
        SymbolClass::Reference {
            refs: _,
            typ: ReferenceType::Fuzzy,
        } => None,
        SymbolClass::Reference { refs, typ: _ } => Some(refs.iter().map(search).collect()),
    }
}

#[cfg(test)]
mod tests {
    use elp_ide_db::elp_base_db::FileRange;

    use crate::fixture;
    use crate::tests::check_file_ranges;

    fn check(fixture: &str) {
        let (analysis, fixture) = fixture::with_fixture(fixture);
        let annos = &mut fixture.annotations();
        if let Ok(Some(resolved)) = analysis.find_all_refs(fixture.position()) {
            for res in resolved {
                let def_name = match annos
                    .iter()
                    .position(|(range, _)| range == &res.declaration.file_range())
                {
                    Some(idx) => annos.remove(idx).1,
                    None => panic!("definition not found for:\n{res:#?}\nsearching:\n{annos:#?}"),
                };
                let key = def_name
                    .strip_prefix("def")
                    .expect("malformed definition key");

                let expected = take_by(annos, |(_, name)| name == key);
                let found_ranges = res
                    .references
                    .into_iter()
                    .flat_map(|(file_id, ranges)| {
                        ranges
                            .into_iter()
                            .map(move |range| FileRange { file_id, range })
                    })
                    .collect();
                check_file_ranges(found_ranges, expected)
            }
        }
        assert!(annos.is_empty());

        fn take_by<T>(vec: &mut Vec<T>, by: impl Fn(&T) -> bool) -> Vec<T> {
            let mut res = vec![];
            let mut i = 0;

            while i < vec.len() {
                if by(&vec[i]) {
                    let found = vec.swap_remove(i);
                    res.push(found);
                } else {
                    i += 1;
                }
            }

            res
        }
    }

    #[test]
    fn test_module_expr() {
        check(
            r#"
//- /src/main.erl
  -module(main).
%%^^^^^^^^^^^^^^def

main() -> main~.
%%        ^^^^
"#,
        );
    }

    #[test]
    fn test_module_type() {
        check(
            r#"
//- /src/main.erl
  -module(main).
%%^^^^^^^^^^^^^^def

-type main() :: main~.
%%              ^^^^
"#,
        );
    }

    #[test]
    fn test_module_from_definition() {
        check(
            r#"
//- /src/main.erl
  -module(main~).
%%^^^^^^^^^^^^^^def

//- /src/type.erl
-type main() :: main.
%%              ^^^^

//- /src/function.erl
main() -> main.
%%        ^^^^
"#,
        );
    }

    #[test]
    fn test_module_across_files() {
        check(
            r#"
//- /src/another.erl
  -module(another).
%%^^^^^^^^^^^^^^^^^def

//- /src/main.erl
foo() -> another~.
%%       ^^^^^^^

//- /src/third.erl
foo() -> another.
%%       ^^^^^^^
"#,
        );
    }

    #[test]
    fn test_type_in_macros() {
        check(
            r#"
//- /src/main.erl
-module(main).
-export_type([foo/0]).
%%            ^^^
-type foo~() :: ok.
%%    ^^^^^def
-define(CAST(Expr, Type), (Expr :: Type)).
f(X) -> ?CAST(X, foo()).
%%               ^^^
//- /src/other.erl
-module(other).
-define(FOO, main:foo()).
%%                ^^^
-spec g() -> ?FOO.
g() -> ok.
"#,
        );
    }

    #[test]
    fn test_type() {
        check(
            r#"
//- /src/main.erl
-type foo~() :: foo.
%%    ^^^^^def

-type bar() :: {foo(), baz(), foo(integer())}.
%%              ^^^
"#,
        );

        check(
            r#"
//- /src/main.erl
-type foo() :: foo.
%%    ^^^^^def

-type bar() :: {foo~(), baz(), foo(integer())}.
%%              ^^^
"#,
        );

        check(
            r#"
//- /src/main.erl
-export_type([foo/0]).
%%            ^^^

-type foo() :: foo.
%%    ^^^^^def

-type bar() :: foo~().
%%             ^^^

//- /src/another.erl
-type bar() :: {main:foo(), baz(), main:foo(integer())}.
%%                   ^^^
"#,
        )
    }

    #[test]
    fn test_record() {
        check(
            r#"
//- /src/main.erl
-record(foo~, {}).
%%      ^^^def

-type foo() :: #foo{}.
%%              ^^^


foo(#foo{}) ->
%%   ^^^
    #foo{},
%%   ^^^
    Var#foo{},
%%      ^^^
    Var#foo.field,
%%      ^^^
    #foo.field.
%%   ^^^
"#,
        );

        check(
            r#"
//- /src/main.erl
-record(foo, {}).
%%      ^^^def

-type foo() :: #foo~{}.
%%              ^^^

foo() -> #foo{}.
%%        ^^^
"#,
        );

        check(
            r#"
//- /src/main.hrl
-record(foo, {}).
%%      ^^^def

//- /src/main.erl
-include("main.hrl").
-type foo() :: #foo~{}.
%%              ^^^

//- /src/another.erl
-include("main.hrl").

foo() -> #foo{}.
%%        ^^^

//- /src/different_record.erl
-record(foo, {}).

should_not_match() -> #foo{}.
"#,
        );
    }

    #[test]
    fn test_record_transitive() {
        check(
            r#"
//- /src/main.erl
-module(main).
-include("header.hrl").

foo() -> #r~ec{}.
%%        ^^^

//- /src/other.erl
-module(other).
-include("header.hrl").

bar() -> #rec{}.
%%        ^^^


//- /src/header.hrl
-include("header_deep.hrl").

//- /src/header_deep.hrl
-record(rec, {}).
%%      ^^^def
"#,
        );
    }

    #[test]
    fn test_record_field() {
        check(
            r#"
//- /src/main.erl
-record(foo, {a, b~}).
%%               ^def

-type foo() :: #foo{b :: integer()}.
%%                  ^

foo(#foo{a = _, b = _}) ->
%%              ^
    #foo{a = 1, b = 2},
%%              ^
    Var#foo{b = 3},
%%          ^
    Var#foo.b,
%%          ^
    #foo.b.
%%       ^
"#,
        );

        check(
            r#"
//- /src/main.erl
-record(foo, {a}).
%%            ^def

-type foo() :: #foo{a = 1}.
%%                  ^

foo() -> #foo{a~ = 2}.
%%            ^
"#,
        );

        check(
            r#"
//- /src/main.hrl
-record(foo, {a}).
%%            ^def

//- /src/main.erl
-include("main.hrl").
-type foo() :: #foo{a~ :: integer()}.
%%                  ^

//- /src/another.erl
-include("main.hrl").

foo() -> #foo{a = 1}.
%%            ^

//- /src/different_record.erl
-record(foo, {a}).

should_not_match() -> #foo{a = 1}.
"#,
        );
    }

    #[test]
    fn test_function() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/0]).

          foo~() -> ok.
        %%^^^def

        bar() -> foo().
        %%       ^^^
        baz() -> foo(1).

        //- /src/another.erl

        -import(main, [foo/0]).
        "#,
        );

        check(
            r#"
        //- /src/main.erl

        -export([foo/0]).

          foo() -> ok.
        %%^^^def

        bar() -> foo().
        %%       ^^^
        baz() -> foo(1).

        //- /src/another.erl

        -import(main, [foo/0]).

        baz() -> main:foo~().
        %%            ^^^
        "#,
        );

        check(
            r#"
        -export([foo/0]).

        -spec foo~() -> ok.
          foo() -> ok.
        %%^^^def
        "#,
        );

        // Finding reference works from any clause,
        // the first clause is considered the "definition"
        check(
            r#"
        -export([foo/1]).

          foo~(1) -> ok;
        %%^^^def
        foo(2) -> error.
        "#,
        );

        check(
            r#"
        -export([foo/1]).

          foo(1) -> ok;
        %%^^^def
        foo~(2) -> error.
        "#,
        );
    }

    #[test]
    fn test_functions_dynamic_call() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/0]).
          foo~() -> ok.
        %%^^^def

        bar() -> apply(main, foo, []).
        %%                   ^^^
        baz() -> foo(1).

        //- /src/another.erl

        -import(main, [foo/0]).
        "#,
        );
    }

    #[test]
    fn test_functions_dynamic_call_from_macro() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/0]).
          foo~() -> ok.
        %%^^^def

        -define(APPLY, apply).
        -define(CALL(M, F, A), apply(M, F, A)).

        bar() ->
          ?APPLY(main, foo, []),
        %%             ^^^
          ?CALL(main, foo, []),
        %%            ^^^
          apply(main, foo, []).
        %%            ^^^
        baz() -> foo(1).
        "#,
        );
    }

    #[test]
    fn test_functions_meck_called_args() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/2]).
          foo~(A, B) -> {A, B}.
        %%^^^def

        check() ->
          meck:called(main, foo, [1, 2]).
        %%                  ^^^
        "#,
        );
    }

    #[test]
    fn test_functions_meck_delete_arity() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/2]).
          foo~(A, B) -> {A, B}.
        %%^^^def

        cleanup() ->
          meck:delete(main, foo, 2).
        %%                  ^^^
        "#,
        );
    }

    #[test]
    fn test_functions_meck_expect_fun_arity() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/2]).
          foo~(A, B) -> {A, B}.
        %%^^^def

        setup() ->
          meck:expect(main, foo, fun(_, _) -> ok end).
        %%                  ^^^
        "#,
        );
    }

    #[test]
    fn test_functions_meck_expect_capture_fun() {
        check(
            r#"
        //- /src/main.erl

        -export([foo/1]).
          foo~(A) -> A.
        %%^^^def

        setup() ->
          meck:expect(main, foo, fun erlang:self/1).
        %%                  ^^^
        "#,
        );
    }

    #[test]
    fn test_functions_no_false_ref_from_macro() {
        check(
            r#"
        //- /src/main.erl
        -export([foo/0]).
          foo~() -> ok.
        %%^^^def
        -define(APPLY, apply).
        -define(WRAP(X), {ok, X}).
        bar(X) ->
          ?WRAP(foo),
          ?APPLY(main, X, []).
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec() {
        check(
            r#"
        //- /src/main.erl

        -export([start_link/1]).
          start_link~(Arg) -> ok.
        %%^^^^^^^^^^def

        init([]) ->
            {ok, {#{}, [
                #{
                    id => worker,
                    start => {main, start_link, [arg]}
                %%                  ^^^^^^^^^^
                }
            ]}}.
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_module() {
        check(
            r#"
        //- /src/main.erl
          -module(main).
        %%^^^^^^^^^^^^^^def

        init([]) ->
            {ok, {#{}, [
                #{
                    id => worker,
                    start => {ma~in, start_link, [arg]}
                %%            ^^^^
                }
            ]}}.

        //- /src/another.erl
        -module(another).
        foo() -> main:bar().
        %%       ^^^^
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_module_macro() {
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -export([start_link/0]).
          start_link~() -> ok.
        %%^^^^^^^^^^def

        child_spec() ->
            #{id => main, start => {?MODULE, start_link, []}}.
        %%                                   ^^^^^^^^^^
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_built_by_macro() {
        check(
            r#"
        //- /src/sup.erl
        -module(sup).
        -define(CHILD(M, F), #{id => M, start => {M, F, []}}).

        init([]) ->
            {ok, {#{}, [?CHILD(worker, start_link)]}}.
        %%                             ^^^^^^^^^^

        //- /src/worker.erl
        -module(worker).
        -export([start_link/0]).
          start_link~() -> ok.
        %%^^^^^^^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_in_define() {
        check(
            r#"
        //- /src/sup.erl
        -module(sup).
        -define(WORKER, #{id => worker, start => {worker, start_link, []}}).
        %%                                                ^^^^^^^^^^
        init([]) ->
            {ok, {#{}, [?WORKER]}}.

        //- /src/worker.erl
        -module(worker).
        -export([start_link/0]).
          start_link~() -> ok.
        %%^^^^^^^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_same_module_and_function_name() {
        check(
            r#"
        //- /src/sup.erl
        -module(sup).
        init([]) ->
            {ok, {#{}, [#{id => w, start => {worker, worker, []}}]}}.
        %%                                           ^^^^^^

        //- /src/worker.erl
        -module(worker).
        -export([worker/0]).
          worker~() -> ok.
        %%^^^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_no_id() {
        // A map with `start => {M, F, A}` but without `id` should not
        // be recognised as a supervisor child spec.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -export([start_link/1]).
        start_link(Arg) -> ok.

        foo() ->
            #{
                start => {main, start_li~nk, [arg]}
            }.
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_mfa_in_start_args() {
        // The supervisor calls `proxy:start_link/1`; `{worker, run, []}` is
        // only its argument, so `run` is not a reference to `worker:run/0`.
        check(
            r#"
        //- /src/sup.erl
        -module(sup).
        init([]) ->
            {ok, {#{}, [#{id => w, start => {proxy, start_link, [{worker, r~un, []}]}}]}}.

        //- /src/worker.erl
        -module(worker).
        -export([run/0]).
        run() -> ok.
        "#,
        );
    }

    #[test]
    fn test_functions_supervisor_child_spec_unknown_key() {
        // A map with `id` and `start` but also an unknown key should
        // not be recognised as a supervisor child spec.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -export([start_link/1]).
        start_link(Arg) -> ok.

        foo() ->
            #{
                id => worker,
                start => {main, start_li~nk, [arg]},
                custom_key => value
            }.
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_state() {
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3, busy/3]).

        init([]) -> {ok, idle, #{}}.
        %%               ^^^^

        callback_mode() -> state_functions.

          idle~(cast, go, Data) -> {next_state, busy, Data}.
        %%^^^^def

        busy(cast, stop, Data) -> {next_state, idle, Data, []}.
        %%                                     ^^^^
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_next_state_from_maybe() {
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3, busy/3]).

        init([]) -> {ok, busy, #{}}.

        callback_mode() -> state_functions.

        busy(cast, Result, Data) ->
            maybe
                {ok, NextData} ?= Result,
                {next_state, idle, NextData}
        %%                   ^^^^
            else
                _ -> {next_state, idle, Data}
        %%                        ^^^^
            end.

          idle~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_handle_event_function() {
        // With `handle_event_function`, states are not function names.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, handle_event/4, idle/3]).

        init([]) -> {ok, idle, #{}}.

        callback_mode() -> handle_event_function.

        handle_event(cast, go, idle, Data) -> {next_state, idle, Data}.

          idle~(_, _, _) -> ok.
        %%^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_state_functions_not_returned() {
        // `callback_mode/0` mentions `state_functions` but does not return it.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, handle_event/4, idle/3]).

        init([]) -> {ok, idle, #{}}.

        callback_mode() -> logger:info(#{unused => state_functions}), handle_event_function.

        handle_event(cast, go, idle, Data) -> {next_state, idle, Data}.

          idle~(_, _, _) -> ok.
        %%^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_state_functions_from_case() {
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3]).

        init([]) -> {ok, idle, #{}}.
        %%               ^^^^

        callback_mode() ->
            case application:get_env(app, state_enter) of
                {ok, true} -> [state_functions, state_enter];
                _ -> state_functions
            end.

          idle~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_init_returned() {
        // Only an `ok` tuple that `init/1` returns names the initial state.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3, busy/3]).

        init(Args) ->
            case Args of
                [] -> {ok, idle, #{}};
        %%                 ^^^^
                _ -> {stop, bad_args}
            end.

        callback_mode() -> state_functions.

          idle~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_init_not_returned() {
        // An `ok` tuple that `init/1` builds but does not return names no state.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, busy/3]).

        init(Args) ->
            log({ok, busy, Args}),
            {stop, not_started}.

        callback_mode() -> state_functions.

          busy~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def

        log(_) -> ok.
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_next_state_not_returned() {
        // A `next_state` tuple that a function builds but does not return names no state.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3, busy/3]).

        init([]) -> {ok, idle, #{}}.

        callback_mode() -> state_functions.

        idle(cast, go, Data) ->
            log({next_state, busy, Data}),
            {keep_state, Data}.

          busy~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def

        log(_) -> ok.
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_next_state_in_define() {
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3, busy/3]).
        -define(GO(Data), {next_state, busy, Data}).
        %%                             ^^^^

        init([]) -> {ok, idle, #{}}.

        callback_mode() -> state_functions.

        idle(cast, go, Data) -> ?GO(Data).

          busy~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def
        "#,
        );
    }

    #[test]
    fn test_functions_gen_statem_not_a_transition() {
        // An `ok` tuple outside `init/1` does not name a state.
        check(
            r#"
        //- /src/main.erl
        -module(main).
        -behaviour(gen_statem).
        -export([init/1, callback_mode/0, idle/3, status/0]).

        init([]) -> {ok, idle, #{}}.
        %%               ^^^^

        callback_mode() -> [state_functions, state_enter].

          idle~(_, _, Data) -> {keep_state, Data}.
        %%^^^^def

        status() -> {ok, idle, now}.
        "#,
        );
    }

    #[test]
    fn test_functions_import_1() {
        check(
            r#"
//- /foo/src/main.erl app:foo
-module(main).
-import(another, [baz/1]).
foo() ->
    ba~z(3).
%%  ^^^
//- /foo/src/another.erl app:foo
   -module(another).
   -export([baz/1]).
   baz(0) -> zero.
%% ^^^def
"#,
        );
    }

    #[test]
    fn test_functions_import_2() {
        check(
            r#"
//- /foo/src/main.erl app:foo
-module(main).
foo() -> another:imp~orted().

//- /foo/src/another.erl app:foo
   -module(another).
   -import(baz, [imported/0]).

//- /foo/src/baz.erl app:foo
   -module(baz).

   -export([imported/0]).

   imported() -> ok.

"#,
        );
    }

    #[test]
    fn test_import_record_module() {
        // Cursor on the module name in import_record
        check(
            r#"
//- /foo/src/main.erl app:foo
-module(main).
-import_record(anot~her, [my_rec]).
%%             ^^^^^^^

//- /foo/src/another.erl app:foo
   -module(another).
%% ^^^^^^^^^^^^^^^^^def
-record(my_rec, {field}).
"#,
        );
    }

    #[test]
    fn test_import_record_record_name() {
        // Cursor on a record name in import_record, finds the definition
        check(
            r#"
//- /foo/src/main.erl app:foo
-module(main).
-import_record(another, [my_r~ec]).
%%                       ^^^^^^

//- /foo/src/another.erl app:foo
-module(another).
-export_record([my_rec]).
%%              ^^^^^^
-record(my_rec, {field}).
%%      ^^^^^^def
"#,
        );
    }

    #[test]
    fn test_macro() {
        check(
            r#"
//- /src/main.erl
-define(FOO~(X), X).
%%      ^^^^^^def

-type foo() :: ?FOO(integer()).
%%              ^^^

foo(?FOO(_), FOO) -> FOO, ?FOO(1).
%%   ^^^
%%                         ^^^

-ifdef(FOO).
%%     ^^^
-ifndef(FOO).
%%      ^^^
"#,
        );

        check(
            r#"
//- /src/main.hrl
-define(FOO, 1).
%%      ^^^def

//- /src/main.erl
-include("main.hrl").

foo() -> ?FOO~.
%%        ^^^

//- /src/another.erl
-include("main.hrl").

-type foo() :: ?FOO.
%%              ^^^

//- /src/no_include.erl
foo() -> ?FOO.

//- /src/another_macro.erl
-define(FOO, 2).

foo() -> ?FOO.
"#,
        );
    }

    #[test]
    fn test_var() {
        check(
            r#"
foo(Var~) ->
%%  ^^^def
    Var.
%%  ^^^
"#,
        );

        check(
            r#"
foo(Var) ->
%%  ^^^def
    Var~,
%%  ^^^
    Var.
%%  ^^^
"#,
        );

        check(
            r#"
foo() ->
    case {} of
        Var -> ok;
%%      ^^^def1
        _ ->
            Var = 1
%%          ^^^def2
    end,
    Var~.
%%  ^^^1
%%  ^^^2
"#,
        );
    }

    #[test]
    fn test_callback() {
        check(
            r#"
-callback foo~(integer()) -> ok.
%%        ^^^def
-callback foo() -> ok.

-optional_callbacks([foo/1]).
%%                   ^^^
-optional_callbacks([foo/0]).
"#,
        );
    }

    #[test]
    fn test_headers() {
        check(
            r#"
//- /foo/include/main.hrl app:foo include_path:/foo/include
%% ^file def
//- /foo/src/main.erl app:foo
-include("main.hrl~").
%%       ^^^^^^^^^^
//- /bar/src/another.erl app:bar
-include_lib("foo/include/main.hrl").
%%           ^^^^^^^^^^^^^^^^^^^^^^
"#,
        );
    }

    #[test]
    fn test_functions_only() {
        // T137651044: Reference results for function should only include functions
        check(
            r#"
//- /foo/src/main.erl app:foo
-module(main).
-import(another, [baz/1]).
foo() ->
    baz(3),
%%  ^^^
    another:b~az(5).
%%          ^^^
//- /foo/src/another.erl app:foo
   -module(another).
   -export([baz/1]).
   -spec baz(any()) -> any().
   baz(0) -> zero;
%% ^^^def
   baz(_) -> ok.

   other() -> baz(2).
%%            ^^^
"#,
        );
    }
}
