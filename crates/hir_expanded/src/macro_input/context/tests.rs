/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::File;
use elp_base_db::SourceDatabase;
use elp_base_db::assert_eq_expected;
use elp_base_db::eetf;
use elp_base_db::fixture::WithFixture;
use salsa::Setter;

use super::*;
use crate::Database;

fn fixture(text: &str) -> (Database, FileId) {
    let (db, fixture) = Database::with_fixture(&format!(
        r#"//- /app/src/main.erl
{text}"#
    ));
    (db, fixture.files[0])
}

fn context(db: &Database, file: FileId) -> Arc<ContextData> {
    file_macro_contexts(db, file).unwrap()
}

fn macro_name(name: &str, arity: Option<u32>) -> MacroName {
    MacroName::new(Name::from_erlang_service(name), arity)
}

fn bindings(context: &ContextData, index: usize) -> Definitions {
    let form = context.form_id_map.forms().nth(index).unwrap();
    context.before_form(form).unwrap().unwrap()
}

fn replacement(
    db: &Database,
    context: &ContextData,
    index: usize,
    name: &str,
    arity: Option<u32>,
) -> String {
    let definitions = bindings(context, index);
    let (value, _) = resolve_definition(&definitions, macro_name(name, arity)).unwrap();
    let DefinitionValue::Written(definition) = value else {
        panic!("fixture resolves a written definition");
    };
    let (form_list, form_id_map) = db.file_form_list_with_source(definition.file_id);
    let form_id = form_list[definition.value].form_id.upcast();
    assert_eq!(
        form_list.find_define_form(&definition.value),
        form_id_map.lowered_form(form_id),
        "selected definition belongs to its owning source pair"
    );
    let input = form_macro_input(db, definition.file_id, form_id).unwrap();
    let span = &input.definition.as_ref().unwrap().replacement;
    input.tokens[span.tokens.clone()]
        .iter()
        .map(MacroToken::text)
        .collect()
}

#[test]
fn local_function_definitions_index_active_heads_without_lowering_bodies() {
    use hir::ExpandedClauseOrdinal;
    use hir::NameArity;

    let (db, file) = fixture(
        r#"-module(main).
-define(CLAUSES, generated(a) -> ok; generated(b) -> ok).
-ifdef(NEVER_DEFINED).
inactive() -> ok.
-else.
?CLAUSES.
-endif.
ordinary() -> ?UNRESOLVED."#,
    );
    let definitions = local_function_definitions(&db, file).unwrap();
    let forms: Vec<_> = definitions.function_forms().collect();
    let [generated, ordinary] = forms.as_slice() else {
        panic!("expected two active physical forms, got {forms:?}");
    };
    let functions: FxHashMap<_, _> = definitions.functions().collect();
    let name = |name, arity| NameArity::new(Name::from_erlang_service(name), arity);
    let expected_generated = [
        (*generated, ExpandedClauseOrdinal::new(0)),
        (*generated, ExpandedClauseOrdinal::new(1)),
    ];
    let expected_ordinary = [(*ordinary, ExpandedClauseOrdinal::new(0))];
    assert_eq_expected!(
        expected_generated.as_slice(),
        functions[&name("generated", 1)]
    );
    assert_eq_expected!(
        expected_ordinary.as_slice(),
        functions[&name("ordinary", 0)]
    );
    assert_eq_expected!(2, functions.len());
}

#[test]
fn local_function_definitions_index_clauses_generated_by_a_body_macro() {
    use hir::ExpandedClauseOrdinal;
    use hir::NameArity;

    use crate::macro_input::FormExpansion;

    let (db, file) = Database::with_single_file(
        r#"//- expect_parse_errors
//- /app/src/main.erl
-module(main).
-define(TAIL, ok; f(b) -> ok).
f(a) -> ?TAIL."#,
    );
    let definitions = db.def_map_local(file).unwrap();
    let form = definitions.function_forms().next().unwrap();
    let parsed = form.parsed_expanded_form(&db).unwrap();
    assert_eq_expected!(2, parsed.function_clauses().unwrap().count());
    let functions: FxHashMap<_, _> = definitions.functions().collect();
    let expected_clauses = [
        (form, ExpandedClauseOrdinal::new(0)),
        (form, ExpandedClauseOrdinal::new(1)),
    ];
    assert_eq_expected!(
        expected_clauses.as_slice(),
        functions[&NameArity::new(Name::from_erlang_service("f"), 1)]
    );
    assert_eq_expected!(None, definitions.head_error);
}

#[test]
fn local_function_definitions_keep_written_heads_when_body_expansion_fails() {
    use hir::ExpandedClauseOrdinal;
    use hir::NameArity;

    use crate::macro_input::FormExpansion;

    let (db, file) = fixture(
        r#"-module(main).
ordinary() -> ?UNRESOLVED."#,
    );
    let definitions = db.def_map_local(file).unwrap();
    let form = definitions.function_forms().next().unwrap();
    let functions: FxHashMap<_, _> = definitions.functions().collect();
    let expected_clauses = [(form, ExpandedClauseOrdinal::new(0))];
    assert_eq_expected!(
        expected_clauses.as_slice(),
        functions[&NameArity::new(Name::from_erlang_service("ordinary"), 0)]
    );
    assert_eq_expected!(None, definitions.head_error);
    assert!(matches!(
        form.parsed_expanded_form(&db),
        Err(ExpansionError::Context(MacroContextError::Unresolved { name }))
            if name.as_str() == "UNRESOLVED"
    ));
}

#[test]
fn local_function_definitions_stop_indexing_after_preprocessor_failure() {
    use hir::NameArity;

    use crate::macro_input::FormExpansion;

    for (directive, expected_error) in [
        (
            r#"-include("missing.hrl")."#,
            MacroContextError::IncludeResolution,
        ),
        (
            "-if(unknown()).\n-endif.",
            MacroContextError::ConditionalSelection,
        ),
    ] {
        let (db, file) = fixture(&format!(
            "-module(main).\nbefore() -> ok.\n{directive}\nafterwards() -> ok.\n-callback later() -> ok."
        ));
        let definitions = db.def_map_local(file).unwrap();
        let expected_name = NameArity::new(Name::from_erlang_service("before"), 0);
        let names: Vec<_> = definitions.functions().map(|(name, _)| name).collect();
        assert_eq_expected!(vec![&expected_name], names);
        assert!(!definitions.has_callbacks);
        let expected_head_error = Some(ExpansionError::Context(expected_error.clone()));
        assert_eq_expected!(expected_head_error, definitions.head_error);

        let forms: Vec<_> = definitions.function_forms().collect();
        let [before, after] = forms.as_slice() else {
            panic!("expected both physical function forms, got {forms:?}");
        };
        assert!(before.parsed_expanded_form(&db).is_ok());
        assert!(matches!(
            after.parsed_expanded_form(&db),
            Err(ExpansionError::Context(error)) if error == expected_error
        ));
    }
}

#[test]
fn expanded_function_imports_follow_the_incoming_header_condition() {
    use hir::NameArity;

    let (db, file) = fixture(
        r#"-module(main).
-define(LEVEL, 1 + 2).
-include("imports.hrl").
check() -> garbage_collect().
//- /app/src/imports.hrl
-if(?LEVEL * 3 =:= 7).
-import(erlang, [garbage_collect/0]).
-compile({no_auto_import, [garbage_collect/1]}).
-else.
-import(other, [garbage_collect/0]).
-endif.
"#,
    );
    let imports = expanded_function_imports(&db, file).unwrap();
    let name = Name::from_erlang_service("garbage_collect");
    assert_eq_expected!(
        Some(*known::erlang),
        imports.module(NameArity::new(name, 0))
    );
    assert_eq_expected!(None, imports.module(NameArity::new(name, 1)));
    assert_eq_expected!(
        Some(*known::erlang),
        imports.module(NameArity::new(name, 2))
    );
}

#[test]
fn guarded_self_include_can_add_imports_on_reentry() {
    let (db, file) = fixture(
        r#"-module(main).
-include("imports.hrl").
check() -> imported().
//- /app/src/imports.hrl
-ifndef(REENTERED).
-define(REENTERED, true).
-include("imports.hrl").
-else.
-import(other, [imported/0]).
-endif.
"#,
    );
    let imports = expanded_function_imports(&db, file).unwrap();
    let name = Name::from_erlang_service("imported");
    assert_eq_expected!(
        Some(Name::from_erlang_service("other")),
        imports.module(hir::NameArity::new(name, 0))
    );
    assert!(include_depth_errors(&db, file).unwrap().is_empty());
}

#[test]
fn snapshots_before_forms_and_undef_removes_all_overloads() {
    let (db, file) = fixture(
        r#"-module(main).
before() -> ?M.
-define(M, one).
middle() -> ?M.
-define(M(X), X).
-define(M(), zero).
both() -> {?M, ?M(), ?M(x)}.
-undef(M).
after_undef() -> ?M.
-define(M, two).
last() -> ?M."#,
    );
    let context = context(&db, file);
    for index in [1, 2] {
        assert!(matches!(
            resolve_definition(&bindings(&context, index), macro_name("M", None)),
            Err(MacroContextError::Unresolved { .. })
        ));
    }
    assert_eq_expected!(" one", replacement(&db, &context, 3, "M", None));
    assert_eq_expected!(" one", replacement(&db, &context, 6, "M", None));
    assert_eq_expected!(" zero", replacement(&db, &context, 6, "M", Some(0)));
    assert_eq_expected!(" X", replacement(&db, &context, 6, "M", Some(1)));
    assert!(matches!(
        resolve_definition(&bindings(&context, 6), macro_name("M", Some(2))),
        Err(MacroContextError::WrongArity { .. })
    ));
    for arity in [None, Some(0), Some(1)] {
        assert!(matches!(
            resolve_definition(&bindings(&context, 8), macro_name("M", arity)),
            Err(MacroContextError::Unresolved { .. })
        ));
    }
    assert_eq_expected!(" two", replacement(&db, &context, 10, "M", None));
}

#[test]
fn object_like_call_target_keeps_a_written_argument_suffix() {
    let (db, file) = fixture(
        r#"-module(main).
-define(M, target).
f() -> ?M(argument)."#,
    );
    let context = context(&db, file);
    let (_, consumes_arguments) =
        resolve_definition(&bindings(&context, 2), macro_name("M", Some(1))).unwrap();
    assert!(!consumes_arguments);
    assert_eq_expected!(" target", replacement(&db, &context, 2, "M", Some(1)));
}

#[test]
fn retains_configured_values_without_guessing_their_rendering() {
    let (mut db, file) = Database::with_single_file(
        r#"//- /app/src/main.erl macros:[FLAG,{CONFIG,actual_value}]
-module(main).
f() -> {?FLAG, ?CONFIG}."#,
    );
    let app = db.file_app(file).unwrap();
    let before = context(&db, file);
    let definitions = &bindings(&before, 1);
    assert!(matches!(
        resolve_definition(definitions, macro_name("FLAG", None))
            .unwrap()
            .0,
        DefinitionValue::Flag
    ));
    let (DefinitionValue::Configured(value), _) =
        resolve_definition(definitions, macro_name("CONFIG", None)).unwrap()
    else {
        panic!("configured term is retained")
    };
    assert_eq_expected!(Term::from(eetf::Atom::from("actual_value")), value);
    app.set_macros(&mut db).to(Arc::from([]));
    let current = context(&db, file);
    assert!(!Arc::ptr_eq(&before, &current));
    assert!(matches!(
        resolve_definition(&bindings(&current, 1), macro_name("CONFIG", None)),
        Err(MacroContextError::Unresolved { .. })
    ));
}

#[test]
fn written_definitions_retain_source_ordinals_and_invalidate_with_source() {
    let (mut db, file) = fixture(
        r#"-module(main).
-define(M, value).
f() -> ?M."#,
    );
    let before = context(&db, file);
    let (value, _) = resolve_definition(&bindings(&before, 2), macro_name("M", None)).unwrap();
    let DefinitionValue::Written(form_id) = value else {
        panic!("written definition expected")
    };
    let form = before.form_list[form_id.value].form_id.upcast();
    assert_eq_expected!(1, form.index());
    assert_eq_expected!(
        "-define(M, value).",
        &db.file(file).text(&db)[db.file_form_list_with_source(file).1.range(form).unwrap()]
    );
    assert_eq_expected!(" value", replacement(&db, &before, 2, "M", None));
    db.file(file).set_contents(
        &mut db,
        Some((
            Arc::from(
                r#"-module(main).
-define(M, changed).
f() -> ?M."#,
            ),
            elp_base_db::LineEndings::Unix,
        )),
    );
    assert_eq_expected!(
        "-define(M, changed).",
        &db.file(file).text(&db)[db.file_form_list_with_source(file).1.range(form).unwrap()]
    );
    let current = context(&db, file);
    assert!(!Arc::ptr_eq(&before, &current));
    assert_eq_expected!(" changed", replacement(&db, &current, 2, "M", None));
}

#[test]
fn unchanged_forms_share_definition_snapshots_and_queries() {
    let (db, file) = fixture(
        r#"-module(main).
-define(M, value).
f() -> ?M.
g() -> ?M."#,
    );
    let first = context(&db, file);
    let repeated = context(&db, file);
    assert!(Arc::ptr_eq(&first, &repeated));
    assert!(Arc::ptr_eq(
        &bindings(&first, 2).written,
        &bindings(&first, 3).written
    ));
    assert_eq_expected!(" value", replacement(&db, &first, 3, "M", None));
}

#[test]
fn uses_the_shared_preprocessor_decision_and_bindings() {
    let (db, file) = fixture(
        r#"-module(main).
-define(FLAG, true).
-ifdef(FLAG).
-define(M, yes).
-else.
-define(M, no).
-endif.
f() -> ?M."#,
    );
    let context = context(&db, file);
    let inactive = context.form_id_map.forms().nth(5).unwrap();
    assert!(matches!(
        context.before_form(inactive),
        Some(Err(MacroContextError::InactiveForm))
    ));
    assert_eq_expected!(" yes", replacement(&db, &context, 7, "M", None));
}

#[test]
fn equal_incoming_include_environments_reuse_header_analysis() {
    let (db, fixture) = Database::with_fixture(
        r#"
        //- /app/src/main.erl
        -module(main).
        -include("settings.hrl").
        -include("settings.hrl").
        f() -> ok.
        //- /app/src/settings.hrl
        -define(TEMP, ok).
        -undef(TEMP).
        "#,
    );
    let file = fixture.file_id();
    let context = file_macro_contexts(&db, file).unwrap();
    let environment = expanded_environment(&db, file, &context.values);
    assert!(Arc::ptr_eq(
        &context.analysis,
        &expanded_preprocessor_analysis(&db, InternedFileId::new(&db, file), environment)
    ));
    let mut included = context.form_list.includes();
    let (first, _) = included.next().unwrap();
    let (second, _) = included.next().unwrap();
    let first = context.analysis.include_env(first).unwrap();
    let second = context.analysis.include_env(second).unwrap();
    assert!(Arc::ptr_eq(
        &expanded_preprocessor_analysis(
            &db,
            InternedFileId::new(&db, fixture.files[1]),
            first.clone(),
        ),
        &expanded_preprocessor_analysis(
            &db,
            InternedFileId::new(&db, fixture.files[1]),
            second.clone(),
        )
    ));
}

#[test]
fn unsupported_contexts_are_not_empty_green_environments() {
    for (directive, unsupported) in [
        (
            r#"-include("header.hrl")."#,
            MacroContextError::IncludeResolution,
        ),
        (
            r#"-if(unknown()).
-endif."#,
            MacroContextError::ConditionalSelection,
        ),
    ] {
        let (db, file) = fixture(&format!(
            r#"-module(main).
{directive}
f() -> ?M."#
        ));
        let context = context(&db, file);
        assert!(
            matches!(context.before_form(context.form_id_map.forms().last().unwrap()).unwrap(), Err(reason) if reason == unsupported)
        );
    }
    let (mut db, file) = fixture(
        r#"-module(main).
f() -> ?M."#,
    );
    let app = db.file_app(file).unwrap();
    app.set_parse_transforms(&mut db)
        .to(Arc::from([Term::Atom(eetf::Atom {
            name: "transform".to_owned(),
        })]));
    assert!(matches!(
        file_macro_contexts(&db, file),
        Err(MacroContextError::ParseTransform)
    ));
    assert!(
        form_macro_input(
            &db,
            file,
            db.file_form_list_with_source(file)
                .1
                .forms()
                .nth(1)
                .unwrap()
        )
        .is_some(),
        "written input capture does not request semantic context snapshots"
    );
}

#[test]
fn before_states_include_skipped_forms_and_inputs_use_paired_define_ids() {
    let (mut db, file) = fixture(
        r#"-module(main).
-file("source.hrl",1).
-define(M, value).
f() -> ?M."#,
    );
    let paired = context(&db, file);
    assert_eq_expected!(4, paired.form_id_map.forms().count());
    assert!(
        paired
            .form_id_map
            .forms()
            .all(|form| paired.before_form(form).is_some())
    );
    assert_eq_expected!(3, paired.form_list.forms().len());
    let (id, define) = paired.form_list.define_attributes().next().unwrap();
    assert_eq_expected!(2, define.form_id.index());
    let (DefinitionValue::Written(selected), _) =
        resolve_definition(&bindings(&paired, 3), macro_name("M", None)).unwrap()
    else {
        panic!("selected definition is written");
    };
    assert_eq_expected!(file, selected.file_id);
    assert_eq_expected!(id, selected.value);
    let input = form_macro_input(&db, selected.file_id, define.form_id.upcast()).unwrap();
    assert_eq_expected!(
        Some(id),
        input
            .definition
            .as_ref()
            .map(|definition| definition.define)
    );
    assert_eq_expected!(" value", replacement(&db, &paired, 3, "M", None));
    let old_form = paired.form_id_map.forms().last().unwrap();
    db.file(file).set_contents(
        &mut db,
        Some((Arc::from(""), elp_base_db::LineEndings::Unix)),
    );
    let current = context(&db, file);
    assert!(
        current.before_form(old_form).is_none(),
        "physical before-state access is bounds checked against its own pair"
    );
}

#[test]
fn missing_project_and_invalid_configuration_are_explicit() {
    let mut db = Database::default();
    let file = FileId::from_raw(0);
    File::create(
        &db,
        file,
        elp_base_db::VfsPath::new_virtual_path("/main.erl".to_owned()),
        Some((Arc::from("f() -> ?M."), elp_base_db::LineEndings::Unix)),
    );
    let root = elp_base_db::SourceRootId(0);
    db.set_file_source_root(file, root);
    db.set_source_root_app(root, None);
    assert!(
        matches!(file_macro_contexts(&db, file), Err(MacroContextError::MissingProjectContext(id)) if id == file)
    );

    let (mut db, file) = fixture(
        r#"-module(main).
f() -> ?M."#,
    );
    let app = db.file_app(file).unwrap();
    app.set_macros(&mut db)
        .to(Arc::from([Term::Tuple(eetf::Tuple {
            elements: vec![Term::Atom(eetf::Atom {
                name: "BAD".to_owned(),
            })],
        })]));
    assert!(matches!(
        file_macro_contexts(&db, file),
        Err(MacroContextError::InvalidConfiguration)
    ));
}
