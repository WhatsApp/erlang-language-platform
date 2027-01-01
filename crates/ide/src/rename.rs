/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Renaming functionality.

use elp_ide_db::ReferenceClass;
use elp_ide_db::ReferenceType;
use elp_ide_db::RootDatabase;
use elp_ide_db::SymbolClass;
use elp_ide_db::SymbolDefinition;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FilePosition;
use elp_ide_db::rename::RenameError;
use elp_ide_db::rename::RenameResult;
use elp_ide_db::rename::SafetyChecks;
use elp_ide_db::rename::format_err;
use elp_ide_db::rename::rename_error;
use elp_ide_db::source_change::SourceChange;
use elp_syntax::AstNode;
use elp_syntax::AstPtr;
use elp_syntax::SyntaxNode;
use elp_syntax::algo;
use elp_syntax::ast;
use hir::AnyExprId;
use hir::AnyExprRef;
use hir::Body;
use hir::BodySourceMap;
use hir::Expr;
use hir::File;
use hir::InFile;
use hir::Pat;
use hir::Semantic;
use hir::VarDef;

// Feature: Rename
//
// Renames the item below the cursor and all of its references
//
// |===
// | Editor  | Shortcut
//
// | VS Code | kbd:[F2]
// |===
//
pub(crate) fn rename(
    db: &RootDatabase,
    position: FilePosition,
    new_name: &str,
) -> RenameResult<SourceChange> {
    let sema = Semantic::new(db);
    let file_id = position.file_id;
    let source_file = sema.parse(file_id);
    let syntax = source_file.value.syntax();
    let new_name = new_name.trim().to_string();

    let defs = find_definitions(&sema, syntax, position)?;

    let ops: RenameResult<Vec<SourceChange>> = defs
        .iter()
        .map(|def| def.rename(&sema, &new_name, &|_| false, SafetyChecks::Yes))
        .collect();

    ops?.into_iter()
        .reduce(|acc, elem| acc.merge(elem))
        .ok_or_else(|| format_err!("No references found at position"))
}

fn find_definitions(
    sema: &Semantic,
    syntax: &SyntaxNode,
    position: FilePosition,
) -> RenameResult<Vec<SymbolDefinition>> {
    if let Some(var) = algo::find_node_at_offset::<ast::Var>(syntax, position.offset)
        && sema.has_multiple_var_copies(InFile::new(position.file_id, &var))
    {
        rename_error!("Cannot rename a variable copied by a top-level macro");
    }

    // Try to find a macro name and classify it to resolve definitions (including across includes)
    if let Some(macro_name) = algo::find_node_at_offset::<ast::MacroName>(syntax, position.offset)
        && let Some(token) = macro_name.syntax().first_token()
    {
        let location = InFile {
            file_id: position.file_id,
            value: token,
        };
        match SymbolClass::classify(sema, location) {
            Some(SymbolClass::Definition(def)) => return Ok(vec![def]),
            Some(SymbolClass::Reference { refs, typ: _ }) => match refs {
                ReferenceClass::Definition(def) => return Ok(vec![def]),
                ReferenceClass::MultiMacro(defs) => {
                    return Ok(defs.into_iter().map(SymbolDefinition::Define).collect());
                }
                _ => {}
            },
            None => {}
        }
    }

    // If not a macro, try to find a general name
    let symbols =
        if let Some(name_like) = algo::find_node_at_offset::<ast::Name>(syntax, position.offset) {
            match &name_like {
                ast::Name::Var(var) => {
                    let def = sema.to_def::<ast::Var>(InFile {
                        file_id: position.file_id,
                        value: var,
                    });
                    if let Some(defs) = def {
                        match defs {
                            hir::DefinitionOrReference::Definition(def) => {
                                Some(Ok(vec![SymbolDefinition::Var(def)]))
                            }
                            hir::DefinitionOrReference::Reference(defs) => Some(Ok(defs
                                .into_iter()
                                .map(SymbolDefinition::Var)
                                .collect::<Vec<_>>())),
                        }
                    } else {
                        None
                    }
                }
                ast::Name::Atom(atom) => {
                    if let Some(token) = atom.syntax().first_token() {
                        let location = InFile {
                            file_id: position.file_id,
                            value: token,
                        };
                        match SymbolClass::classify(sema, location) {
                            Some(SymbolClass::Definition(def)) => Some(Ok(vec![def])),
                            Some(SymbolClass::Reference {
                                refs: _,
                                typ: ReferenceType::Fuzzy,
                            }) => None,
                            Some(SymbolClass::Reference { refs, typ: _ }) => match refs {
                                ReferenceClass::Definition(def) => Some(Ok(vec![def])),
                                ReferenceClass::MultiVar(defs) => Some(Ok(defs
                                    .into_iter()
                                    .map(SymbolDefinition::Var)
                                    .collect::<Vec<_>>())),
                                ReferenceClass::MultiMacro(_) => None,
                            },
                            None => None,
                        }
                    } else {
                        None
                    }
                }
                ast::Name::MacroCallExpr(_) => None,
            }
        } else {
            rename_error!("No references found at position")
        };

    if let Some(res) = symbols {
        res
    } else {
        rename_error!("No references found at position")
    }
}

/// Rename a variable.  Currently only in a function clause body, will
/// extend in future to other body types.
#[allow(unused)]
pub fn rename_var(
    sema: &Semantic,
    body: &Body,
    body_map: &BodySourceMap,
    file_id: FileId,
    var_to_rename: &AnyExprId,
    new_name: &String,
    parens_needed_in_context: &dyn Fn(&ast::Name) -> bool,
) -> Option<SourceChange> {
    let var = match &body.get_any(*var_to_rename) {
        AnyExprRef::Expr(Expr::Var(var)) => Some(var),
        AnyExprRef::Pat(Pat::Var(var)) => Some(var),
        _ => None,
    }?;
    let var_ast = body_map.any(*var_to_rename)?;
    let parse = sema.parse(file_id);
    let var_ast = ast::Var::cast(var_ast.to_node(&parse)?.syntax().clone())?;
    let var_def = VarDef {
        file: File { file_id },
        var: AstPtr::new(&var_ast),
        hir_var: *var,
    };
    let var_symbol = SymbolDefinition::Var(var_def);
    let source_change = var_symbol
        .rename(sema, new_name, parens_needed_in_context, SafetyChecks::Yes)
        .ok()?;
    Some(source_change)
}

#[cfg(test)]
pub(crate) mod tests {

    use elp_ide_db::RootDatabase;
    use elp_ide_db::elp_base_db::AnchoredPathBuf;
    use elp_ide_db::elp_base_db::FileId;
    use elp_ide_db::elp_base_db::VfsPath;
    use elp_ide_db::elp_base_db::assert_eq_text;
    use elp_ide_db::elp_base_db::fixture::Fixture;
    use elp_ide_db::elp_base_db::fixture::WithFixture as _;
    use elp_ide_db::source_change::FileSystemEdit;
    use elp_ide_db::text_edit::TextEdit;
    use elp_project_model::test_fixture::trim_indent;
    use elp_syntax::AstNode;
    use elp_syntax::algo;
    use elp_syntax::ast;
    use fxhash::FxHashSet;
    use hir::AnyExprId;
    use hir::InFile;
    use hir::Semantic;

    use super::rename_var;
    use crate::AnalysisHost;
    use crate::fixture;

    #[track_caller]
    pub(crate) fn check_rename(new_name: &str, fixture_before: &str, fixture_after_str: &str) {
        let fixture_after_str = &trim_indent(fixture_after_str);

        let (db_before, fixture) = RootDatabase::with_fixture(fixture_before);
        let host_before = AnalysisHost { db: db_before };
        let analysis = host_before.analysis();
        let position = fixture.position();

        let (db_after, fixture_after) = RootDatabase::with_fixture(fixture_after_str);
        let host_after = AnalysisHost { db: db_after };
        let analysis_after = host_after.analysis();

        let rename_result = analysis
            .rename(position, new_name)
            .unwrap_or_else(|err| panic!("Rename to '{new_name}' was cancelled: {err}"));
        match rename_result {
            Ok(source_change) => {
                let mut file_ids: FxHashSet<FileId> = FxHashSet::default();
                for edit in source_change.source_file_edits {
                    let mut text_edit_builder = TextEdit::builder();
                    let file_id = edit.0;
                    // New and old file_id are the same
                    file_ids.insert(file_id);
                    for indel in edit.1.into_iter() {
                        text_edit_builder.replace(indel.delete, indel.insert);
                    }
                    let mut result = analysis.file_text(file_id).unwrap().to_string();
                    let edit = text_edit_builder.finish();
                    edit.apply(&mut result);
                    let expected = analysis_after.file_text(file_id).unwrap().to_string();
                    assert_eq_text!(&*expected, &*result);
                }
                for op in source_change.file_system_edits {
                    let expected;
                    let new_file_id;
                    match op {
                        FileSystemEdit::CreateFile {
                            dst,
                            initial_contents,
                        } => {
                            let new_file =
                                find_new_file_id(&fixture_after, &dst).unwrap_or_else(|| {
                                    panic!(
                                        "Fixture after:could not find file created as '{}'",
                                        dst.path
                                    )
                                });
                            new_file_id = *new_file.1;
                            expected = initial_contents;
                            let actual = analysis_after.file_text(new_file_id).unwrap().to_string();
                            assert_eq_text!(&*expected, &*actual);
                        }
                        FileSystemEdit::MoveFile { src: _, dst } => {
                            let new_file =
                                find_new_file_id(&fixture_after, &dst).unwrap_or_else(|| {
                                    panic!(
                                        "Fixture after:could not find file renamed to '{}'",
                                        dst.path
                                    )
                                });
                            new_file_id = *new_file.1;
                            // We simply record the new file id for checking in `fixture_after``.
                            // The expected value will be updated by the new_file_edits below,
                            // and the result asserted there
                        }
                    }
                    file_ids.insert(new_file_id);
                }
                for (dst, op) in source_change.new_file_edits {
                    // When renaming a module, we move the original file, then apply fixup edits
                    // to the new file
                    let anchored_dst = AnchoredPathBuf {
                        anchor: dst.anchor,
                        path: dst.path,
                    };
                    let new_file =
                        find_new_file_id(&fixture_after, &anchored_dst).unwrap_or_else(|| {
                            panic!(
                                "Fixture after:could not find file created as '{}'",
                                anchored_dst.path
                            )
                        });

                    let mut text_edit_builder = TextEdit::builder();
                    let file_id = *new_file.1;
                    // New and old file_id are the same
                    file_ids.insert(file_id);
                    for indel in op.iter() {
                        text_edit_builder.replace(indel.delete, indel.insert.to_string());
                    }
                    let mut result = analysis.file_text(file_id).unwrap().to_string();
                    let edit = text_edit_builder.finish();
                    edit.apply(&mut result);
                    let expected = analysis_after.file_text(file_id).unwrap().to_string();
                    assert_eq_text!(&*expected, &*result);
                }
                // Check the balance of the expectations in the new fixture.
                for file_id in &fixture_after.files {
                    if !file_ids.contains(file_id) {
                        let actual = analysis_after.file_text(*file_id).unwrap().to_string();
                        let expected = if fixture.files.contains(file_id) {
                            analysis.file_text(*file_id).unwrap().to_string()
                        } else {
                            format!("File {:?} not present in original fixture", file_id)
                        };
                        assert_eq_text!(&*expected, &*actual);
                    }
                }
            }
            Err(err) => {
                if fixture_after_str.starts_with("error:") {
                    let error_message = fixture_after_str
                        .chars()
                        .skip("error:".len())
                        .collect::<String>();
                    assert_eq!(error_message.trim(), err.to_string());
                } else {
                    panic!("Rename to '{new_name}' failed unexpectedly: {err}")
                }
            }
        };
    }

    #[test]
    fn top_level_macro_argument_variable_rename_refuses_multiple_copies() {
        check_rename(
            "Renamed",
            r#"
//- /src/main.erl
-module(main).
-define(P(E), p(a, E) -> ok; p(b, E) -> ok).
?P(~X).
"#,
            "error: Cannot rename a variable copied by a top-level macro",
        );
    }

    fn find_new_file_id<'a>(
        fixture: &'a Fixture,
        dst: &'a AnchoredPathBuf,
    ) -> Option<(&'a VfsPath, &'a FileId)> {
        fixture
            .files_by_path
            .iter()
            .find(|(name, _)| name.as_path().unwrap().to_string().ends_with(&dst.path))
    }

    #[test]
    fn test_rename_var_1() {
        check_rename("Y", r#"main() -> I~ = 1."#, r#"main() -> Y = 1."#);
    }

    #[test]
    fn test_rename_var_2() {
        check_rename(
            "Y",
            r#"main() ->
                   I~ = 1,
                   I + 2."#,
            r#"main() ->
                   Y = 1,
                   Y + 2."#,
        );
    }

    #[test]
    fn test_rename_var_3() {
        check_rename(
            "Y",
            r#"main(X) ->
                   case X of
                     1 -> Z = 2;
                     2 -> Z = 3
                   end,
                   ~Z + 2."#,
            r#"main(X) ->
                   case X of
                     1 -> Y = 2;
                     2 -> Y = 3
                   end,
                   Y + 2."#,
        );
    }

    #[test]
    fn test_rename_var_4() {
        check_rename(
            "Y",
            r#"testz() ->
                   case rand:uniform(2) of
                       1 ->
                           Z = 1;
                       2 ->
                           ~Z = 2;
                       Z ->
                           ok
                   end,
                   Z."#,
            r#"testz() ->
                   case rand:uniform(2) of
                       1 ->
                           Y = 1;
                       2 ->
                           Y = 2;
                       Y ->
                           ok
                   end,
                   Y."#,
        );
    }

    #[test]
    fn test_rename_var_5() {
        check_rename(
            "YY",
            r#"main(_) ->
                   Y = 5,
                   AssertIs5 = fun (X) ->
                       ~Y = X,
                       erlang:display(Y)
                   end,
                   AssertIs5(2),
                   erlang:display(Y),
                   ok."#,
            r#"main(_) ->
                   YY = 5,
                   AssertIs5 = fun (X) ->
                       YY = X,
                       erlang:display(YY)
                   end,
                   AssertIs5(2),
                   erlang:display(YY),
                   ok."#,
        );
    }

    #[test]
    fn test_rename_var_6() {
        check_rename(
            "ZZ",
            r#"main(_) ->
                   Z = 2,
                   case 3 of
                       3 -> ~Z = 2
                   end."#,
            r#"main(_) ->
                   ZZ = 2,
                   case 3 of
                       3 -> ZZ = 2
                   end."#,
        );
    }

    #[test]
    fn test_rename_var_7() {
        check_rename(
            "Y",
            r#"main() ->
                   I = 1,
                   I~ + 2."#,
            r#"main() ->
                   Y = 1,
                   Y + 2."#,
        );
    }

    #[test]
    fn test_rename_var_name_clash_1() {
        check_rename(
            "Y",
            r#"main(Y) ->
                   I~ = 1,
                   I + Y."#,
            r#"error: Name 'Y' already in scope"#,
        );
    }

    #[test]
    fn test_rename_var_but_not_shadowed() {
        check_rename(
            "Z",
            r#"triples( Self, X, Y, none )->
                   [ Result || Result = { X~, Y, _} <- Self ]."#,
            r#"triples( Self, X, Y, none )->
                   [ Result || Result = { Z, Y, _} <- Self ]."#,
        );
    }

    // -----------------------------------------------------------------

    #[test]
    fn test_rename_local_function_no_calls() {
        check_rename(
            "new_fun",
            r#"trip~les( Self, X, Y, none )->
                   [ Result || Result = { X, Y, _} <- Self ]."#,
            r#"new_fun( Self, X, Y, none )->
                   [ Result || Result = { X, Y, _} <- Self ]."#,
        );
    }

    #[test]
    fn test_rename_local_function_with_calls_1() {
        check_rename(
            "new_fun",
            r#"fo~o() -> ok.
               bar() -> foo()."#,
            r#"new_fun() -> ok.
               bar() -> new_fun()."#,
        );
    }

    #[test]
    fn test_rename_local_function_with_calls_2() {
        check_rename(
            "new_fun",
            r#"fo~o() -> ok.
               bar() -> baz(),foo()."#,
            r#"new_fun() -> ok.
               bar() -> baz(),new_fun()."#,
        );
    }

    #[test]
    fn test_rename_local_function_with_calls_3() {
        check_rename(
            "new_fun",
            r#"fo~o(0) -> 0;
               foo(X) -> foo(X - 1).
               bar() -> foo(3)."#,
            r#"new_fun(0) -> 0;
               new_fun(X) -> new_fun(X - 1).
               bar() -> new_fun(3)."#,
        );
    }

    #[test]
    fn test_rename_local_function_with_calls_4() {
        check_rename(
            "new_fun",
            r#"test1() ->
                   ok.
               foo() -> te~st1()."#,
            r#"new_fun() ->
                   ok.
               foo() -> new_fun()."#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_name_clash_1() {
        check_rename(
            "new_fun",
            r#"fo~o() -> ok.
               new_fun() -> ok."#,
            r#"error: Function 'new_fun/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_name_clash_2() {
        check_rename(
            "foo",
            r#"foo() -> ok.
               b~ar() -> ok."#,
            r#"error: Function 'foo/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_name_clash_checks_arity() {
        check_rename(
            "new_fun",
            r#"fo~o() -> ok.
               new_fun(X) -> ok."#,
            r#"new_fun() -> ok.
               new_fun(X) -> ok."#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_name_clash_imported_function() {
        check_rename(
            "new_fun",
            r#"-import(bar, [new_fun/0]).
               fo~o() -> ok."#,
            r#"error: Function 'new_fun/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_name_clash_erlang_function() {
        check_rename(
            "alias",
            r#"fo~o() -> ok."#,
            r#"error: Function 'alias/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_local_function_also_name_in_macro() {
        check_rename(
            "new",
            r#"-define(FOO, foo).
               fo~o() -> ok.
               bar() -> ?FOO()"#,
            r#"-define(FOO, foo).
               new() -> ok.
               bar() -> ?FOO()"#,
        );
    }

    #[test]
    fn test_rename_local_var_trims_surrounding_spaces() {
        check_rename("  Aaa  ", r#"foo() -> V~ar = 3."#, r#"foo() -> Aaa = 3."#);
    }

    #[test]
    fn test_rename_local_function_trims_surrounding_spaces() {
        check_rename("  aaa  ", r#"fo~o() -> Var = 3."#, r#"aaa() -> Var = 3."#);
    }

    #[test]
    fn test_rename_local_var_fails_invalid_var_name() {
        check_rename(
            "aaa",
            r#"foo() -> V~ar = 3."#,
            r#"error: Invalid new variable name: 'aaa'"#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_invalid_function_name_1() {
        check_rename(
            "Foo",
            r#"fo~o() -> ok."#,
            r#"error: Invalid new function name: 'Foo'"#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_invalid_function_name_2() {
        check_rename(
            "TT TTT",
            r#"fo~o() -> ok."#,
            r#"error: Invalid new function name: 'TT TTT'"#,
        );
    }

    #[test]
    fn test_rename_local_function_fails_invalid_function_name_3() {
        check_rename(
            "TTT",
            r#"fo~o() -> ok."#,
            r#"error: Invalid new function name: 'TTT'"#,
        );
    }

    #[test]
    fn test_rename_var_d39578003_case_5() {
        check_rename(
            "_G",
            r#"main(_) ->
                  fun F() ->
                      case rand:uniform(2) of
                          1 -> F();
                          _ -> ok
                      end,
                      {_, _} = catch ~F = 3
                  end()."#,
            r#"main(_) ->
                  fun _G() ->
                      case rand:uniform(2) of
                          1 -> _G();
                          _ -> ok
                      end,
                      {_, _} = catch _G = 3
                  end()."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_1() {
        check_rename(
            "new_name",
            r#"foo() ->
                 Pid = erlang:spawn(fun noop_~group_leader/0),
                 ok.

               noop_group_leader() -> ok."#,
            r#"foo() ->
                 Pid = erlang:spawn(fun new_name/0),
                 ok.

               new_name() -> ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_2() {
        check_rename(
            "new_name",
            r#"foo() ->
                 Pid = erlang:spawn(fun noop_group_leader/0),
                 ok.

               noop_group_~leader() -> ok."#,
            r#"foo() ->
                 Pid = erlang:spawn(fun new_name/0),
                 ok.

               new_name() -> ok."#,
        );
    }

    #[test]
    fn test_rename_in_apply_1() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   apply(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   apply(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_apply_2() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   apply(baz, b~ar, []).
               bar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   apply(baz, new_name, []).
               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_apply_args_1() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   apply(baz, b~ar, [1]).
               bar(X) ->
                    ok.
               bar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   apply(baz, new_name, [1]).
               new_name(X) ->
                    ok.
               bar() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_apply_args_2() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo(XS) ->
                   apply(baz, b~ar, [1|XS]).
               bar(X) ->
                    ok.
               bar() ->
                    ok."#,
            r#"error: No references found at position"#,
        );
    }

    #[test]
    fn test_rename_in_apply_3() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   X = bar(),
                   apply(b~ar, []).
               bar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   X = new_name(),
                   apply(new_name, []).
               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_apply_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:apply(?MODULE, b~ar, []),
                   erlang:apply(bar, []).
               bar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:apply(?MODULE, new_name, []),
                   erlang:apply(new_name, []).
               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_apply_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   other_mod:apply(b~ar, []).
               bar() ->
                    ok."#,
            r#"error: No references found at position"#,
        );
    }

    #[test]
    fn test_rename_function_with_spec_1() {
        check_rename(
            "new_name",
            r#"
               -spec foo() -> ok.
               fo~o() ->
                    ok."#,
            r#"
               -spec new_name() -> ok.
               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_function_with_spec_2() {
        check_rename(
            "new_name",
            r#"
               -spec f~oo() -> ok.
               foo() ->
                    ok."#,
            r#"
               -spec new_name() -> ok.
               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_function_with_spec_3() {
        check_rename(
            "new_name",
            r#"
               -spec f~oo(any()) -> ok.
               foo(1) -> ok;
               foo(_) -> oops."#,
            r#"
               -spec new_name(any()) -> ok.
               new_name(1) -> ok;
               new_name(_) -> oops."#,
        );
    }

    #[test]
    fn test_rename_underscore_1() {
        check_rename(
            "NewName",
            r#"
               foo() ->
                    ~_ = foo(),
                    ok."#,
            r#"error: No references found at position"#,
        );
    }

    #[test]
    fn test_rename_underscore_2() {
        check_rename(
            "NewName",
            r#"
               foo(X) ->
                    ~_ = foo(1),
                    _ = foo(2),
                    X."#,
            r#"error: No references found at position"#,
        );
    }

    #[test]
    fn test_rename_case_1() {
        check_rename(
            "XX",
            r#"
               foo(X) ->
                 X2 = case X of
                   [X~0, X1] -> X0 + X1;
                   [] -> X0 = 1
                 end,
                 X0 + X2."#,
            r#"
               foo(X) ->
                 X2 = case X of
                   [XX, X1] -> XX + X1;
                   [] -> XX = 1
                 end,
                 XX + X2."#,
        );
    }

    #[test]
    fn test_rename_case_2() {
        check_rename(
            "XX",
            r#"
              foo() ->
                X~0 = 42,
                X1 = X0 + 1,
                [ X0 || X0 <- [X1] ]."#,
            r#"
              foo() ->
                XX = 42,
                X1 = XX + 1,
                [ X0 || X0 <- [X1] ]."#,
        );
    }

    #[test]
    fn test_rename_case_3() {
        check_rename(
            "XX",
            r#"
              foo() ->
                [ X1 || X1 <- [X~0 = 2] ],
                X1 = 3."#,
            r#"
              foo() ->
                [ X1 || X1 <- [XX = 2] ],
                X1 = 3."#,
        );
    }

    #[test]
    fn rename_export_function() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([foo/0]).
               foo() -> ok.
               bar() -> f~oo().

               //- /src/bar.erl
               -module(bar).
               another_fun() ->
                  baz:foo(),
                  ok.
            "#,
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([new_name/0]).
               new_name() -> ok.
               bar() -> new_name().

               //- /src/bar.erl
               -module(bar).
               another_fun() ->
                  baz:new_name(),
                  ok.
             "#,
        );
    }

    #[test]
    fn rename_export_function_2() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([foo/0]).
               foo() -> ok.
               bar() -> f~oo().

               //- /src/bar.erl
               -module(bar).
               -import(baz, [foo/0]).
               another_fun() ->
                  foo(),
                  ok.
            "#,
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([new_name/0]).
               new_name() -> ok.
               bar() -> new_name().

               //- /src/bar.erl
               -module(bar).
               -import(baz, [new_name/0]).
               another_fun() ->
                  new_name(),
                  ok.
             "#,
        );
    }

    #[test]
    fn rename_export_function_fails() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([foo/0]).
               foo() -> ok.
               bar() -> f~oo().

               //- /src/bar.erl
               -module(bar).
               -import(baz, [foo/0]).
               another_fun() ->
                  foo(),
                  ok.
               new_name() -> ok.
            "#,
            r#"error: Function 'new_name/0' already in scope in module 'bar'"#,
        );
    }

    #[test]
    fn rename_export_function_ok_no_local_import() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([foo/0]).
               foo() -> ok.
               bar() -> f~oo().

               //- /src/bar.erl
               -module(bar).
               another_fun() ->
                  baz:foo(),
                  ok.
               new_name() -> ok.
            "#,
            r#"
               //- /src/baz.erl
               -module(baz).
               -export([new_name/0]).
               new_name() -> ok.
               bar() -> new_name().

               //- /src/bar.erl
               -module(bar).
               another_fun() ->
                  baz:new_name(),
                  ok.
               new_name() -> ok.
           "#,
        );
    }

    #[test]
    fn rename_function_in_include() {
        // We do not have functions defined in our header files, but
        // confirm it does the right thing anyway
        check_rename(
            "new_name",
            r#"
             //- /src/main.hrl
               %% main.hrl
               -spec bar() -> ok.
               bar() -> ok.

             //- /src/main.erl
               %% main.erl
               -include("main.hrl").
               baz() -> ba~r().

             //- /src/another.erl
               %% another.erl
               -include("main.hrl").

               foo() -> bar().

             //- /src/different_bar.erl
               %% different_bar.erl
               bar() -> different.

               should_not_match() -> bar().
             "#,
            r#"
             //- /src/main.hrl
               %% main.hrl
               -spec new_name() -> ok.
               new_name() -> ok.

             //- /src/main.erl
               %% main.erl
               -include("main.hrl").
               baz() -> new_name().

             //- /src/another.erl
               %% another.erl
               -include("main.hrl").

               foo() -> new_name().

             //- /src/different_bar.erl
               %% different_bar.erl
               bar() -> different.

               should_not_match() -> bar().
             "#,
        );
    }

    #[test]
    fn test_rename_in_macro_rhs_1() {
        check_rename(
            "new_name",
            r#"
               -define(BAR(X), foo(X)).
               baz() -> ?BAR(3).
               fo~o(X) ->
                    X."#,
            r#"
               -define(BAR(X), new_name(X)).
               baz() -> ?BAR(3).
               new_name(X) ->
                    X."#,
        );
    }

    #[test]
    fn rename_with_macro() {
        check_rename(
            "NewName",
            r#"
             //- /src/main.hrl
             %% main.hrl
             -define(config,test_server:lookup_config).

             //- /src/main.erl
             %% main.erl
             -include("main.hrl").
             start_apps(Config) ->
                 PrivDir = ?config(priv_dir, Config),
                 {ok, A~pps} = {ok, [foo]},
                 [{apps, Apps}].
             "#,
            r#"
             //- /src/main.hrl
             %% main.hrl
             -define(config,test_server:lookup_config).

             //- /src/main.erl
             %% main.erl
             -include("main.hrl").
             start_apps(Config) ->
                 PrivDir = ?config(priv_dir, Config),
                 {ok, NewName} = {ok, [foo]},
                 [{apps, NewName}].
             "#,
        );
    }

    // Document that at the moment there are a few corner cases
    // where we incorrectly rename type definitions within a macro.
    // See T157498333
    #[test]
    fn rename_function_with_macro_type() {
        check_rename(
            "newFoo",
            r#"
            -module(main).
            -define(TY, foo()).
            -spec x(?TY) -> ok.
            x(_) -> foo().
            fo~o() -> ok.
             "#,
            r#"
            -module(main).
            -define(TY, newFoo()).
            -spec x(?TY) -> ok.
            x(_) -> newFoo().
            newFoo() -> ok.
             "#,
        );
    }

    // ---------------------------------
    // Renaming modules

    #[test]
    fn rename_module_fails_name_exists() {
        check_rename(
            "main_2",
            r#"
            //- /app_a/src/main.erl
            -module(ma~in).
            //- /app_a_/src/main_2.erl
            -module(main_2).
             "#,
            r#"error: module 'main_2' already exists"#,
        );
    }

    #[test]
    fn rename_module_fails_bad_name_1() {
        check_rename(
            "Main",
            r#"
            //- /app_a/src/main.erl
            -module(ma~in).
            //- /app_a_/src/main_2.erl
            -module(main_2).
             "#,
            r#"error: Invalid new module name: 'Main'"#,
        );
    }

    #[test]
    fn rename_module_simple() {
        check_rename(
            "main_2",
            r#"
            //- /app_a/src/main.erl
            -module(ma~in).
             "#,
            r#"
            //- /app_a/src/main_2.erl
            -module(main_2).
             "#,
        );
    }

    #[test]
    fn rename_module_fails_dup_name() {
        check_rename(
            "main_2",
            r#"
            //- /app_a/src/main_2.erl
            -module(main_2).
            -export([foo/0]).
            foo() -> ok.
            //- /app_a/src/main.erl
              -module(ma~in).
              -export([foo/0]).
              foo() -> ok.
              bar() -> main:foo().
              baz() -> main:bar().

            //- /app_a/src/other.erl
            -module(other).
            -export([bar/0]).
            bar() -> main:foo().
            "#,
            r#"error: module 'main_2' already exists"#,
        );
    }

    #[test]
    fn rename_module_with_usage_internal() {
        check_rename(
            "main_2",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export([foo/0]).
              foo() -> ok.
              bar() -> main:foo().
              baz() -> main:bar().

            //- /app_a/src/other.erl
            -module(other).
            -export([bar/0]).
            bar() -> main:foo().
            "#,
            //------------------
            r#"
            //- /app_a/src/main_2.erl
              -module(main_2).
              -export([foo/0]).
              foo() -> ok.
              bar() -> main_2:foo().
              baz() -> main_2:bar().

            //- /app_a/src/other.erl
            -module(other).
            -export([bar/0]).
            bar() -> main_2:foo().
            "#,
        );
    }
    #[test]
    fn rename_module_with_usage_type() {
        // TODO: check for compile errors in the fixture
        check_rename(
            "main_3",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export_type([foo/0]).
              -type foo() :: ok.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/0]).
              -spec bar() -> main:foo().
              bar() -> ok.
             "#,
            r#"
            //- /app_a/src/main_3.erl
              -module(main_3).
              -export_type([foo/0]).
              -type foo() :: ok.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/0]).
              -spec bar() -> main_3:foo().
              bar() -> ok.
             "#,
        );
    }

    #[test]
    fn rename_module_with_usage_record() {
        check_rename(
            "main_3",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export_type([foo/0]).
              -type foo() :: ok.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/0]).
              -spec bar() -> main:foo().
              bar() -> ok.
              -record(main, {field :: main:foo()}).
             "#,
            //------------------
            r#"
            //- /app_a/src/main_3.erl
              -module(main_3).
              -export_type([foo/0]).
              -type foo() :: ok.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/0]).
              -spec bar() -> main_3:foo().
              bar() -> ok.
              -record(main, {field :: main_3:foo()}).
             "#,
        );
    }

    #[test]
    fn rename_module_with_usage_fun_arg() {
        check_rename(
            "main_3",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export_type([foo/0]).
              -type foo() :: ok.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/0]).
              -spec bar() -> main:foo().
              bar() ->
               meck:new(main, [passthrough]),
               meck:new([other, main] , [passthrough]),
               meck:unload(main),
               apply(main, foo, []),
               ok.
              -record(main, {field :: main:foo()}).
             "#,
            //------------------
            r#"
            //- /app_a/src/main_3.erl
              -module(main_3).
              -export_type([foo/0]).
              -type foo() :: ok.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/0]).
              -spec bar() -> main_3:foo().
              bar() ->
               meck:new(main_3, [passthrough]),
               meck:new([other, main_3] , [passthrough]),
               meck:unload(main_3),
               apply(main_3, foo, []),
               ok.
              -record(main, {field :: main_3:foo()}).
             "#,
        );
    }

    #[test]
    fn rename_module_with_usage_fun() {
        check_rename(
            "main_3",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export([foo/1]).
              foo(X) -> {X}.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/1]).
              -spec bar(term()) -> ok.
              bar(UStrings) ->
                Jobs = [{fun main:foo/1, [U], []} || U <- UStrings],
                ok.
             "#,
            r#"
            //- /app_a/src/main_3.erl
              -module(main_3).
              -export([foo/1]).
              foo(X) -> {X}.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/1]).
              -spec bar(term()) -> ok.
              bar(UStrings) ->
                Jobs = [{fun main_3:foo/1, [U], []} || U <- UStrings],
                ok.
             "#,
        );
    }

    #[test]
    fn rename_module_with_usage_fun_as_module() {
        check_rename(
            "main_3",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export([main/1]).
              main(X) -> {X}.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/1]).
              -spec bar(term()) -> ok.
              bar(UStrings) ->
                Jobs = [{fun main:main/1, [U], []} || U <- UStrings],
                ok.
             "#,
            r#"
            //- /app_a/src/main_3.erl
              -module(main_3).
              -export([main/1]).
              main(X) -> {X}.
            //- /app_a/src/other.erl
              -module(other).
              -export([bar/1]).
              -spec bar(term()) -> ok.
              bar(UStrings) ->
                Jobs = [{fun main_3:main/1, [U], []} || U <- UStrings],
                ok.
             "#,
        );
    }

    #[test]
    fn rename_module_with_usage_define() {
        check_rename(
            "main_3",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export([foo/1]).
              foo(X) -> {X}.

            //- /app_a/src/definer.hrl
              -define(FOO(X), main:foo(X)).

            //- /app_a/src/other.erl
              -module(other).
              -include("definer.hrl").
              -export([bar/0]).
              -spec bar(term()) -> ok.
              bar(U) ->
                main:foo(U),
                ?FOO(U),
                ok.
             "#,
            //------------------
            r#"
            //- /app_a/src/main_3.erl
              -module(main_3).
              -export([foo/1]).
              foo(X) -> {X}.

            //- /app_a/src/definer.hrl
              -define(FOO(X), main_3:foo(X)).

            //- /app_a/src/other.erl
              -module(other).
              -include("definer.hrl").
              -export([bar/0]).
              -spec bar(term()) -> ok.
              bar(U) ->
                main_3:foo(U),
                ?FOO(U),
                ok.
             "#,
        );
    }

    // ---------------------------------

    #[track_caller]
    fn check_api_call(new_name: &str, fixture_before: &str, fixture_after_str: &str) {
        let fixture_after_str = &trim_indent(fixture_after_str);
        let analysis_after = fixture::multi_file(fixture_after_str);

        let (db, fixture) = RootDatabase::with_fixture(fixture_before);
        let position = fixture.position();
        let sema = Semantic::new(&db);

        let file_id = position.file_id;
        let source_file = sema.parse(file_id);
        let syntax = source_file.value.syntax();

        let var_ast = algo::find_node_at_offset::<ast::Var>(syntax, position.offset).unwrap();
        let expr_ast = ast::Expr::cast(var_ast.syntax().clone()).unwrap();
        let in_clause = sema
            .to_expr(InFile::new(position.file_id, &expr_ast))
            .unwrap();
        let body_map = in_clause.get_body_map();
        let body = in_clause.body();
        let rename_result = rename_var(
            &sema,
            &body,
            &body_map,
            position.file_id,
            &AnyExprId::Expr(in_clause.value),
            &new_name.to_string(),
            &|_| false,
        );

        match rename_result {
            Some(source_change) => {
                for edit in source_change.source_file_edits {
                    let mut text_edit_builder = TextEdit::builder();
                    let file_id = edit.0;
                    for indel in edit.1.into_iter() {
                        text_edit_builder.replace(indel.delete, indel.insert);
                    }
                    let mut result = sema.db.file(file_id).text(sema.db).to_string();
                    let edit = text_edit_builder.finish();
                    edit.apply(&mut result);
                    let expected = analysis_after.file_text(file_id).unwrap().to_string();
                    assert_eq_text!(&*expected, &*result);
                }
            }
            None => {
                panic!("Rename to '{new_name}' failed")
            }
        };
    }

    #[test]
    fn rename_var_api_call() {
        check_api_call(
            "NEW",
            r#"
            -module(main).
            a_fun(Arg) ->
              Ar~g + 1.
             "#,
            r#"
            -module(main).
            a_fun(NEW) ->
              NEW + 1.
             "#,
        );
    }

    #[test]
    fn test_rename_macro() {
        check_rename(
            "NEW_MACRO",
            r#"
            -define(OLD_~MACRO, value).
            foo() -> ?OLD_MACRO.
            "#,
            r#"
            -define(NEW_MACRO, value).
            foo() -> ?NEW_MACRO.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_from_reference() {
        check_rename(
            "NEW_MACRO",
            r#"
            -define(OLD_MACRO, value).
            foo() -> ?OLD_~MACRO.
            "#,
            r#"
            -define(NEW_MACRO, value).
            foo() -> ?NEW_MACRO.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_atom() {
        check_rename(
            "new_macro",
            r#"
            -define(old_~macro, value).
            foo() -> ?old_macro.
            "#,
            r#"
            -define(new_macro, value).
            foo() -> ?new_macro.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_atom_from_reference() {
        check_rename(
            "new_macro",
            r#"
            -define(old_macro, value).
            foo() -> ?old_~macro.
            "#,
            r#"
            -define(new_macro, value).
            foo() -> ?new_macro.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_from_definition_multi_file() {
        check_rename(
            "NEW_MACRO",
            r#"
            //- /src/common.hrl
            -define(OLD_~MACRO, value).

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?OLD_MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            bar() -> ?OLD_MACRO.
            "#,
            r#"
            //- /src/common.hrl
            -define(NEW_MACRO, value).

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?NEW_MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            bar() -> ?NEW_MACRO.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_from_usage_multi_file() {
        check_rename(
            "NEW_MACRO",
            r#"
            //- /src/common.hrl
            -define(OLD_MACRO, value).

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?OLD_~MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            bar() -> ?OLD_MACRO.
            "#,
            r#"
            //- /src/common.hrl
            -define(NEW_MACRO, value).

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?NEW_MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            bar() -> ?NEW_MACRO.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_name_clash() {
        check_rename(
            "EXISTING_MACRO",
            r#"
            -define(OLD_~MACRO, value1).
            -define(EXISTING_MACRO, value2).
            foo() -> ?OLD_MACRO.
            "#,
            r#"error: Macro 'EXISTING_MACRO' already in scope"#,
        );
    }

    #[test]
    fn test_rename_macro_from_usage_ifdef() {
        check_rename(
            "NEW_MACRO",
            r#"
            //- /src/common.hrl
            -ifndef(TEST).
                -define(OLD_MACRO, value1).
            -else.
                -define(OLD_MACRO, value2).
            -endif.

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?OLD_~MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            bar() -> ?OLD_MACRO.
            "#,
            r#"
            //- /src/common.hrl
            -ifndef(TEST).
                -define(NEW_MACRO, value1).
            -else.
                -define(OLD_MACRO, value2).
            -endif.

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?NEW_MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            bar() -> ?NEW_MACRO.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_name_clash_from_reference() {
        check_rename(
            "EXISTING_MACRO",
            r#"
            -define(OLD_MACRO, value1).
            -define(EXISTING_MACRO, value2).
            foo() -> ?OLD_~MACRO.
            "#,
            r#"error: Macro 'EXISTING_MACRO' already in scope"#,
        );
    }

    #[test]
    fn test_rename_macro_name_clash_from_reference_multi_file() {
        check_rename(
            "EXISTING_MACRO",
            r#"
            //- /src/common.hrl
            -define(OLD_MACRO, value1).

            //- /src/module_a.erl
            -module(module_a).
            -include("common.hrl").
            foo() -> ?OLD_~MACRO.

            //- /src/module_b.erl
            -module(module_b).
            -include("common.hrl").
            -define(EXISTING_MACRO, value3).
            bar() -> ?OLD_MACRO.
            "#,
            r#"error: Macro 'EXISTING_MACRO' already in scope"#,
        );
    }

    #[test]
    fn test_rename_macro_different_arity_ok() {
        check_rename(
            "EXISTING_MACRO",
            r#"
            -define(OLD_~MACRO, value1).
            -define(EXISTING_MACRO(X), X).
            foo() -> ?OLD_MACRO.
            "#,
            r#"
            -define(EXISTING_MACRO, value1).
            -define(EXISTING_MACRO(X), X).
            foo() -> ?EXISTING_MACRO.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_same_arity_conflict() {
        check_rename(
            "EXISTING_MACRO",
            r#"
            -define(OLD_~MACRO(X), X).
            -define(EXISTING_MACRO(Y), Y).
            foo() -> ?OLD_MACRO(1).
            "#,
            r#"error: Macro 'EXISTING_MACRO' already in scope"#,
        );
    }

    #[test]
    fn test_rename_in_rpc_call_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:call(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:call(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_rpc_call_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:call(node, ?MODULE, bar, [], timeout).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:call(node, ?MODULE, new_name, [], timeout).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_rpc_async_call() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:async_call(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:async_call(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_rpc_cast() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:cast(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:cast(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_rpc_multicall_3() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:multicall(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:multicall(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_rpc_multicall_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:multicall(?MODULE, bar, [], timeout).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:multicall(?MODULE, new_name, [], timeout).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_rpc_multicall_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   rpc:multicall([node1, node2], ?MODULE, bar, [], timeout).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   rpc:multicall([node1, node2], ?MODULE, new_name, [], timeout).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_function_exported() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   function_exported(?MODULE, bar, 0).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   function_exported(?MODULE, new_name, 0).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_function_exported() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:function_exported(?MODULE, bar, 0).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:function_exported(?MODULE, new_name, 0).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_is_builtin() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   is_builtin(?MODULE, bar, 0).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   is_builtin(?MODULE, new_name, 0).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_is_builtin() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:is_builtin(?MODULE, bar, 0).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:is_builtin(?MODULE, new_name, 0).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_hibernate() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   hibernate(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   hibernate(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_hibernate() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:hibernate(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:hibernate(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_link() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_link(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_link(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_link() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_link(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_link(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_link_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_link(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_link(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_link_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_link(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_link(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_monitor() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_monitor(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_monitor(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_monitor() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_monitor(?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_monitor(?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_monitor_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_monitor(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_monitor(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_monitor_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_monitor(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_monitor(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_opt() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_opt(?MODULE, bar, [], []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_opt(?MODULE, new_name, [], []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_opt() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_opt(?MODULE, bar, [], []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_opt(?MODULE, new_name, [], []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_opt_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_opt(node, ?MODULE, bar, [], []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_opt(node, ?MODULE, new_name, [], []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_opt_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_opt(node, ?MODULE, bar, [], []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_opt(node, ?MODULE, new_name, [], []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_spawn_request() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   spawn_request(node, ?MODULE, bar, [], []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   spawn_request(node, ?MODULE, new_name, [], []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erlang_spawn_request() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erlang:spawn_request(node, ?MODULE, bar, [], []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erlang:spawn_request(node, ?MODULE, new_name, [], []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_call_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erpc:call(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erpc:call(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_call_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erpc:call(node, ?MODULE, bar, [], timeout).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erpc:call(node, ?MODULE, new_name, [], timeout).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_cast() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erpc:cast(node, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erpc:cast(node, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_multicall_4() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erpc:multicall(nodes, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erpc:multicall(nodes, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_multicall_5() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erpc:multicall(nodes, ?MODULE, bar, [], timeout).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erpc:multicall(nodes, ?MODULE, new_name, [], timeout).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_multicast() {
        check_rename(
            "new_name",
            r#"
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   erpc:multicast(nodes, ?MODULE, bar, []).

               b~ar() ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   erpc:multicast(nodes, ?MODULE, new_name, []).

               new_name() ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_in_erpc_send_request() {
        check_rename(
            "new_name",
            r#"
                //- /src/baz.erl
                -module(baz).
                foo() ->
                    erpc:send_request(node, ?MODULE, bar, [], label, collection).

                b~ar() ->
                     ok."#,
            r#"
                -module(baz).
                foo() ->
                    erpc:send_request(node, ?MODULE, new_name, [], label, collection).

                new_name() ->
                     ok."#,
        );
    }

    // ---------------------------------
    // Type Renaming Tests
    // ---------------------------------

    #[test]
    fn test_rename_type_simple() {
        check_rename(
            "new_type",
            r#"
            -module(main).
            -type ol~d_type() :: ok.
            -spec foo(old_type()) -> ok.
            foo(_) -> ok.
            "#,
            r#"
            -module(main).
            -type new_type() :: ok.
            -spec foo(new_type()) -> ok.
            foo(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_type_with_arity() {
        check_rename(
            "new_type",
            r#"
            -module(main).
            -type old_~type(T) :: {ok, T}.
            -spec foo(old_type(integer())) -> ok.
            foo(_) -> ok.
            "#,
            r#"
            -module(main).
            -type new_type(T) :: {ok, T}.
            -spec foo(new_type(integer())) -> ok.
            foo(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_type_from_usage() {
        check_rename(
            "new_type",
            r#"
            -module(main).
            -type old_type() :: ok.
            -spec foo(old_~type()) -> ok.
            foo(_) -> ok.
            "#,
            r#"
            -module(main).
            -type new_type() :: ok.
            -spec foo(new_type()) -> ok.
            foo(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_opaque_type() {
        check_rename(
            "new_type",
            r#"
            -module(main).
            -opaque old_~type() :: {internal, term()}.
            -spec create() -> old_type().
            create() -> {internal, data}.
            "#,
            r#"
            -module(main).
            -opaque new_type() :: {internal, term()}.
            -spec create() -> new_type().
            create() -> {internal, data}.
            "#,
        );
    }

    #[test]
    fn test_rename_type_fails_name_clash() {
        check_rename(
            "existing_type",
            r#"
            -module(main).
            -type old_~type() :: ok.
            -type existing_type() :: error.
            "#,
            r#"error: Type 'existing_type/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_type_allows_different_arity() {
        check_rename(
            "existing_type",
            r#"
            -module(main).
            -type old_~type() :: ok.
            -type existing_type(T) :: {error, T}.
            "#,
            r#"
            -module(main).
            -type existing_type() :: ok.
            -type existing_type(T) :: {error, T}.
            "#,
        );
    }

    #[test]
    fn test_rename_type_invalid_name() {
        check_rename(
            "New_Type",
            r#"
            -module(main).
            -type old_~type() :: ok.
            "#,
            r#"error: Invalid new type name: 'New_Type'"#,
        );
    }

    #[test]
    fn test_rename_type_remote_reference() {
        check_rename(
            "new_type",
            r#"
            //- /src/module_a.erl
            -module(module_a).
            -export_type([old_~type/0]).
            -type old_type() :: {ok, term()}.

            //- /src/module_b.erl
            -module(module_b).
            -spec foo(module_a:old_type()) -> ok.
            foo(_) -> ok.
            "#,
            r#"
            //- /src/module_a.erl
            -module(module_a).
            -export_type([new_type/0]).
            -type new_type() :: {ok, term()}.

            //- /src/module_b.erl
            -module(module_b).
            -spec foo(module_a:new_type()) -> ok.
            foo(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_type_remote_reference_from_usage() {
        check_rename(
            "new_type",
            r#"
            //- /src/module_a.erl
            -module(module_a).
            -export_type([old_type/0]).
            -type old_type() :: {ok, term()}.

            //- /src/module_b.erl
            -module(module_b).
            -spec foo(module_a:old_~type()) -> ok.
            foo(_) -> ok.
            "#,
            r#"
            //- /src/module_a.erl
            -module(module_a).
            -export_type([new_type/0]).
            -type new_type() :: {ok, term()}.

            //- /src/module_b.erl
            -module(module_b).
            -spec foo(module_a:new_type()) -> ok.
            foo(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_type_from_header_multi_file() {
        check_rename(
            "new_type",
            r#"
            //- /src/types.hrl
            -type old_~type() :: {ok, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec foo(old_type()) -> ok.
            foo(_) -> ok.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -spec bar(old_type()) -> ok.
            bar(_) -> ok.
            "#,
            r#"
            //- /src/types.hrl
            -type new_type() :: {ok, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec foo(new_type()) -> ok.
            foo(_) -> ok.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -spec bar(new_type()) -> ok.
            bar(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_type_from_usage_in_header() {
        check_rename(
            "new_type",
            r#"
            //- /src/types.hrl
            -type old_type() :: {ok, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec foo(old_~type()) -> ok.
            foo(_) -> ok.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -spec bar(old_type()) -> ok.
            bar(_) -> ok.
            "#,
            r#"
            //- /src/types.hrl
            -type new_type() :: {ok, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec foo(new_type()) -> ok.
            foo(_) -> ok.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -spec bar(new_type()) -> ok.
            bar(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_type_name_clash_in_remote_module() {
        check_rename(
            "existing_type",
            r#"
            //- /src/module_a.erl
            -module(module_a).
            -export_type([old_type/0]).
            -type old_~type() :: {ok, term()}.

            //- /src/module_b.erl
            -module(module_b).
            -type existing_type() :: error.
            -spec foo(module_a:old_type()) -> ok.
            foo(_) -> ok.
            "#,
            r#"error: Type 'existing_type/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_type_name_clash_from_header_multi_file() {
        check_rename(
            "existing_type",
            r#"
            //- /src/types.hrl
            -type old_type() :: {ok, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec foo(old_~type()) -> ok.
            foo(_) -> ok.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -type existing_type() :: error.
            -spec bar(old_type()) -> ok.
            bar(_) -> ok.
            "#,
            r#"error: Type 'existing_type/0' already in scope"#,
        );
    }

    #[test]
    fn test_rename_opaque_type_from_header() {
        check_rename(
            "new_type",
            r#"
            //- /src/types.hrl
            -opaque old_~type() :: {internal, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec create() -> old_type().
            create() -> {internal, data}.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -spec use(old_type()) -> ok.
            use(_) -> ok.
            "#,
            r#"
            //- /src/types.hrl
            -opaque new_type() :: {internal, term()}.

            //- /src/module_a.erl
            -module(module_a).
            -include("types.hrl").
            -spec create() -> new_type().
            create() -> {internal, data}.

            //- /src/module_b.erl
            -module(module_b).
            -include("types.hrl").
            -spec use(new_type()) -> ok.
            use(_) -> ok.
            "#,
        );
    }

    #[test]
    fn test_rename_macro_separate_definitions() {
        check_rename(
            "NEW_MACRO",
            r#"
            //- /src/a.hrl
            -define(MACRO, ok).

            //- /src/a.erl
            -module(a).
            -include("a.hrl").
            foo() -> ?MACRO~.

            //- /src/b.hrl
            -define(MACRO, error).

            //- /src/b.erl
            -module(b).
            -include("b.hrl").
            bar() -> ?MACRO.
            "#,
            r#"
            //- /src/a.hrl
            -define(NEW_MACRO, ok).

            //- /src/a.erl
            -module(a).
            -include("a.hrl").
            foo() -> ?NEW_MACRO.

            //- /src/b.hrl
            -define(MACRO, error).

            //- /src/b.erl
            -module(b).
            -include("b.hrl").
            bar() -> ?MACRO.
            "#,
        );
    }

    // ---------------------------------
    // Native record field renaming (EEP 79 / OTP 29)
    // ---------------------------------

    #[test]
    fn test_rename_record_field_simple() {
        // Rename a record field - should update the definition
        // and all usages of the field
        check_rename(
            "new_field",
            r#"
            -record(my_rec, {ol~d_field, other}).
            foo() -> #my_rec{old_field = 1, other = 2}.
            bar(#my_rec{old_field = X}) -> X.
            baz(R) -> R#my_rec.old_field.
            "#,
            r#"
            -record(my_rec, {new_field, other}).
            foo() -> #my_rec{new_field = 1, other = 2}.
            bar(#my_rec{new_field = X}) -> X.
            baz(R) -> R#my_rec.new_field.
            "#,
        );
    }

    #[test]
    fn test_rename_record_field_in_spec() {
        // Rename a record field should update usages in type specs
        check_rename(
            "new_field",
            r#"
            -record(my_rec, {ol~d_field :: integer(), other :: atom()}).
            -type my_rec() :: #my_rec{old_field :: pos_integer()}.
            "#,
            r#"
            -record(my_rec, {new_field :: integer(), other :: atom()}).
            -type my_rec() :: #my_rec{new_field :: pos_integer()}.
            "#,
        );
    }

    // ---------------------------------
    // Native record renaming (EEP 79 / OTP 29)
    // ---------------------------------

    #[test]
    fn test_rename_native_record_local_usage() {
        // Rename a native record (EEP 79) that is used locally
        // and also exported via export_record
        check_rename(
            "new_rec",
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([my_rec]).
            -record #my_~rec{a, b}.
            foo() -> #my_rec{a = 1, b = 2}.
            bar(#my_rec{a = A}) -> A.
            "#,
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([new_rec]).
            -record #new_rec{a, b}.
            foo() -> #new_rec{a = 1, b = 2}.
            bar(#new_rec{a = A}) -> A.
            "#,
        );
    }

    #[test]
    fn test_rename_native_record_simple() {
        // Rename a record defined via -record, used as a native record
        // via import_record. The rename should update the definition,
        // the export_record, the import_record, and all usages.
        check_rename(
            "new_rec",
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([my_rec]).
            -record(my_~rec, {a, b}).

            //- /src/user.erl
            -module(user).
            -import_record(definer, [my_rec]).
            foo() -> #my_rec{a = 1, b = 2}.
            "#,
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([new_rec]).
            -record(new_rec, {a, b}).

            //- /src/user.erl
            -module(user).
            -import_record(definer, [new_rec]).
            foo() -> #new_rec{a = 1, b = 2}.
            "#,
        );
    }

    #[test]
    fn test_rename_native_record_unexported() {
        // Rename a record that is NOT exported via -export_record.
        // The rename should only affect the defining file.
        // Another module defines and exports a record with the same
        // name — it must not be touched by the rename.
        check_rename(
            "new_rec",
            r#"
            //- /src/definer.erl
            -module(definer).
            -record(my_~rec, {a, b}).
            foo() -> #my_rec{a = 1}.

            //- /src/other.erl
            -module(other).
            -export_record([my_rec]).
            -record(my_rec, {x, y}).
            bar() -> #my_rec{x = 1}.
            "#,
            r#"
            //- /src/definer.erl
            -module(definer).
            -record(new_rec, {a, b}).
            foo() -> #new_rec{a = 1}.

            //- /src/other.erl
            -module(other).
            -export_record([my_rec]).
            -record(my_rec, {x, y}).
            bar() -> #my_rec{x = 1}.
            "#,
        );
    }

    #[test]
    fn test_rename_native_record_from_import_record() {
        // Rename triggered from the record name in import_record
        check_rename(
            "new_rec",
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([my_rec]).
            -record(my_rec, {a, b}).

            //- /src/user.erl
            -module(user).
            -import_record(definer, [my_~rec]).
            foo() -> #my_rec{a = 1, b = 2}.
            "#,
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([new_rec]).
            -record(new_rec, {a, b}).

            //- /src/user.erl
            -module(user).
            -import_record(definer, [new_rec]).
            foo() -> #new_rec{a = 1, b = 2}.
            "#,
        );
    }

    #[test]
    fn test_rename_record_field_with_import_record() {
        // Rename a record field should also update usages
        // in modules that import the record
        check_rename(
            "new_field",
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([my_rec]).
            -record(my_rec, {ol~d_field, other}).

            //- /src/user.erl
            -module(user).
            -import_record(definer, [my_rec]).
            foo() -> #my_rec{old_field = 1, other = 2}.
            bar(#my_rec{old_field = X}) -> X.
            "#,
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([my_rec]).
            -record(my_rec, {new_field, other}).

            //- /src/user.erl
            -module(user).
            -import_record(definer, [my_rec]).
            foo() -> #my_rec{new_field = 1, other = 2}.
            bar(#my_rec{new_field = X}) -> X.
            "#,
        );
    }

    #[test]
    fn test_rename_native_record_multiple_importers() {
        // Rename should update all modules that import the record
        check_rename(
            "new_rec",
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([my_rec]).
            -record(my_~rec, {a, b}).

            //- /src/user1.erl
            -module(user1).
            -import_record(definer, [my_rec]).
            foo() -> #my_rec{a = 1, b = 2}.

            //- /src/user2.erl
            -module(user2).
            -import_record(definer, [my_rec]).
            bar(#my_rec{a = A}) -> A.
            "#,
            r#"
            //- /src/definer.erl
            -module(definer).
            -export_record([new_rec]).
            -record(new_rec, {a, b}).

            //- /src/user1.erl
            -module(user1).
            -import_record(definer, [new_rec]).
            foo() -> #new_rec{a = 1, b = 2}.

            //- /src/user2.erl
            -module(user2).
            -import_record(definer, [new_rec]).
            bar(#new_rec{a = A}) -> A.
            "#,
        );
    }

    #[test]
    fn test_rename_with_custom_dynamic_call_pattern() {
        check_rename(
            "new_name",
            r#"
               //- dynamic_call: my_rpc:call(_, Module, Function, Args)
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   my_rpc:call(node(), baz, bar, [1, 2]).

               b~ar(_, _) ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   my_rpc:call(node(), baz, new_name, [1, 2]).

               new_name(_, _) ->
                    ok."#,
        );
    }

    #[test]
    fn test_rename_with_two_custom_dynamic_call_patterns() {
        check_rename(
            "new_name",
            r#"
               //- dynamic_call: my_rpc:call(_, Module, Function, Args)
               //- dynamic_call: my_other_rpc:invoke(Module, Function, Args)
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   my_rpc:call(node(), baz, bar, [1, 2]),
                   my_other_rpc:invoke(baz, bar, [1, 2]).

               b~ar(_, _) ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   my_rpc:call(node(), baz, new_name, [1, 2]),
                   my_other_rpc:invoke(baz, new_name, [1, 2]).

               new_name(_, _) ->
                    ok."#,
        );
    }

    #[test]
    fn rename_module_in_meck_expect_list_arg() {
        check_rename(
            "renamed_mod",
            r#"
            //- /app_a/src/main.erl
              -module(ma~in).
              -export([foo/0]).
              foo() -> ok.
            //- /app_a/src/helper.erl
              -module(helper).
            //- /app_a/src/other.erl
              -module(other).
              -export([test/0]).
              test() ->
               meck:expect([main, helper], foo, fun() -> ok end),
               ok.
             "#,
            //------------------
            r#"
            //- /app_a/src/renamed_mod.erl
              -module(renamed_mod).
              -export([foo/0]).
              foo() -> ok.
            //- /app_a/src/helper.erl
              -module(helper).
            //- /app_a/src/other.erl
              -module(other).
              -export([test/0]).
              test() ->
               meck:expect([renamed_mod, helper], foo, fun() -> ok end),
               ok.
             "#,
        );
    }

    #[test]
    fn test_rename_function_with_list_form_dynamic_call_pattern() {
        check_rename(
            "new_name",
            r#"
               //- dynamic_call: my_multicall([Module], Function, Args)
               //- /src/baz.erl
               -module(baz).
               foo() ->
                   my_multicall([baz, other], bar, [1, 2]).

               b~ar(_, _) ->
                    ok."#,
            r#"
               -module(baz).
               foo() ->
                   my_multicall([baz, other], new_name, [1, 2]).

               new_name(_, _) ->
                    ok."#,
        );
    }
}
