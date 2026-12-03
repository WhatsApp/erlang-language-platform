/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::assert_eq_expected;

use super::demand_tests::observed_fixture;
use super::*;

#[test]
fn literal_module_and_ordinary_forms_do_not_demand_lossless_inputs() {
    let (db, file, events) = observed_fixture(
        r#"-module(main).
-define(UNUSED,{large,unused,body}).
f() -> ok.
g() -> ok."#,
    );
    events.lock().unwrap().clear();
    let context = file_macro_availability_interned(&db, InternedFileId::new(&db, file)).unwrap();
    assert!(context.macro_defs.is_empty());
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("form_macro_input_interned"))
    );
    let (DefinitionValue::Predefined { value, .. }, _) = resolve_definition(
        &context
            .before_form(context.form_id_map.forms().last().unwrap())
            .unwrap()
            .unwrap(),
        BuiltInMacro::MODULE.name(),
    )
    .unwrap() else {
        panic!("module value is predefined");
    };
    let expected = BuiltInMacroValue::Atom(Name::from_erlang_service("main"));
    assert_eq_expected!(expected, value);
}

#[test]
fn nonliteral_module_reports_without_demanding_macro_inputs() {
    let (db, file, events) = observed_fixture(
        r#"-define(NAME,ignored).
-module(?NAME).
-module(chosen).
f() -> ok."#,
    );
    events.lock().unwrap().clear();
    let context = file_macro_availability_interned(&db, InternedFileId::new(&db, file)).unwrap();
    assert!(context.macro_defs.is_empty());
    assert!(matches!(
        context.directive_error(context.form_id_map.forms().nth(1).unwrap()),
        Some(DirectiveError::NonLiteralModule)
    ));
    let (DefinitionValue::Predefined { value, .. }, _) = resolve_definition(
        &context
            .before_form(context.form_id_map.forms().last().unwrap())
            .unwrap()
            .unwrap(),
        BuiltInMacro::MODULE.name(),
    )
    .unwrap() else {
        panic!("module value is predefined");
    };
    let expected = BuiltInMacroValue::Atom(Name::from_erlang_service("chosen"));
    assert_eq_expected!(expected, value);
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("file_macro_contexts_interned")
                || key.contains("form_macro_input_interned"))
    );
}

#[test]
fn physical_module_replacement_masks_written_overloads_in_the_same_environment() {
    let (db, file, _) = observed_fixture(
        r#"-undef(MODULE).
-define(MODULE,before).
-define(MODULE(X),X).
before_decl() -> {?'MODULE',?'MODULE'(payload)}.
-module(chosen).
after_decl() -> {?'MODULE',?'MODULE'(payload)}."#,
    );
    let context = file_macro_contexts(&db, file).unwrap();
    let before = context
        .before_form(context.form_id_map.forms().nth(3).unwrap())
        .unwrap()
        .unwrap();
    let after = context
        .before_form(context.form_id_map.forms().nth(5).unwrap())
        .unwrap()
        .unwrap();
    assert!(Arc::ptr_eq(&before.written, &after.written));
    assert!(!before.hidden_written.contains(&*known::MODULE));
    assert!(after.hidden_written.contains(&*known::MODULE));
    for (index, expected) in [
        (3, "before_decl ( ) -> { before , payload } ."),
        (5, "after_decl ( ) -> { chosen , chosen ( payload ) } ."),
    ] {
        let form = InFile::new(file, context.form_id_map.forms().nth(index).unwrap());
        let expanded = form.expanded_form(&db).unwrap();
        assert_eq_expected!(
            expected,
            expanded
                .tokens()
                .filter(|token| !token.kind().is_trivia())
                .map(|token| token.text())
                .collect::<Vec<_>>()
                .join(" ")
        );
    }
}
