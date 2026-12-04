/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::sync::Mutex;

use elp_base_db::LineEndings;
use elp_base_db::SourceDatabase;
use elp_base_db::assert_eq_expected;
use elp_base_db::eetf;
use elp_base_db::fixture::Fixture;
use salsa::Setter;

use super::*;
use crate::Database;

pub(super) fn observed_fixture(text: &str) -> (Database, FileId, Arc<Mutex<Vec<String>>>) {
    observed_fixture_with_metadata(&format!("//- /app/src/main.erl\n{text}"))
}

pub(super) fn observed_fixture_with_metadata(
    fixture: &str,
) -> (Database, FileId, Arc<Mutex<Vec<String>>>) {
    let (db, fixture, events) = observed_fixture_files(fixture);
    (db, fixture.files[0], events)
}

fn observed_fixture_files(fixture: &str) -> (Database, Fixture, Arc<Mutex<Vec<String>>>) {
    let events = Arc::new(Mutex::new(Vec::new()));
    let collected = events.clone();
    let mut db = Database::with_event_callback(move |event| {
        if let salsa::EventKind::WillExecute { database_key } = event.kind {
            collected.lock().unwrap().push(format!("{database_key:?}"));
        }
    });
    let (fixture, _, _) = Fixture::load(&mut db, fixture);
    (db, fixture, events)
}

#[test]
fn files_in_one_app_share_macro_values_and_invalidation() {
    let (mut db, fixture, events) = observed_fixture_files(
        r#"
        //- /app/src/first.erl macros:[{VALUE,initial},FLAG]
        -module(first).
        -if(?VALUE =:= initial orelse ?VALUE =:= updated).
        f() -> {?VALUE, ?FILE}.
        -endif.
        //- /app/src/second.erl
        -module(second).
        -if(?VALUE =:= initial orelse ?VALUE =:= updated).
        f() -> {?VALUE, ?FILE}.
        -endif.
        "#,
    );
    let app = db.file_app(fixture.files[0]).unwrap();
    assert_eq_expected!(Some(app), db.file_app(fixture.files[1]));
    events.lock().unwrap().clear();

    let check_values = |db: &Database, value, expected_file_computations| {
        for (&file, filename) in fixture.files.iter().zip(["first.erl", "second.erl"]) {
            let form = db
                .file_form_list_with_source(file)
                .1
                .forms()
                .nth(2)
                .unwrap();
            let expanded = InFile::new(file, form).expanded_form(db).unwrap();
            let filename = format!(r#""{filename}""#);
            let expected = vec!["f", "(", ")", "->", "{", value, ",", &filename, "}", "."];
            let actual: Vec<_> = expanded
                .tokens()
                .filter(|token| !token.kind().is_trivia())
                .map(|token| token.text())
                .collect();
            assert_eq_expected!(expected, actual);
        }
        let mut events = events.lock().unwrap();
        let app_computations = events
            .iter()
            .filter(|key| key.contains("app_macro_values"))
            .count();
        assert_eq_expected!(1, app_computations);
        let file_computations = events
            .iter()
            .filter(|key| key.contains("initial_macro_values"))
            .count();
        assert_eq_expected!(expected_file_computations, file_computations);
        events.clear();
    };

    check_values(&db, "initial", 2);
    let mut reordered = app.macros(&db).to_vec();
    reordered.reverse();
    app.set_macros(&mut db).to(reordered.clone().into());
    check_values(&db, "initial", 0);

    reordered[1] = Term::Tuple(eetf::Tuple {
        elements: vec![
            eetf::Atom::from("VALUE").into(),
            eetf::Atom::from("updated").into(),
        ],
    });
    app.set_macros(&mut db).to(reordered.into());
    check_values(&db, "updated", 2);
}

#[test]
fn context_does_not_request_lossless_definition_inputs() {
    let source = r#"-module(main).
-define(UNUSED, aa).
f() -> ok."#;
    let (mut db, file, events) = observed_fixture(source);
    let first = file_macro_contexts(&db, file).unwrap();
    assert!(
        events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("file_macro_contexts_interned"))
    );
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("form_macro_input_interned"))
    );
    events.lock().unwrap().clear();
    let repeated = file_macro_contexts(&db, file).unwrap();
    assert!(Arc::ptr_eq(&first, &repeated));
    assert!(
        events.lock().unwrap().is_empty(),
        "the repeated context uses its memo"
    );

    for text in [
        r#"-module(main).
-define(UNUSED, aa).
f() -> no."#,
        r#"-module(main).
-define(UNUSED, bb).
f() -> no."#,
        r#"-module(main).
-define(UNUSED, {much, longer, unused}).
f() -> no."#,
        r#"-module(main).
-define(NEW, 0).
-define(UNUSED, bb).
f() -> no."#,
    ] {
        events.lock().unwrap().clear();
        db.file(file)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let current = file_macro_contexts(&db, file).unwrap();
        assert!(
            !events
                .lock()
                .unwrap()
                .iter()
                .any(|key| key.contains("form_macro_input_interned")),
            "unused replacement/body changes do not request definition input"
        );
        assert!(
            current
                .form_id_map
                .forms()
                .all(|form| current.before_form(form).is_some()),
            "physical enumeration stays paired after edits"
        );
    }
    let (list, map) = db.file_form_list_with_source(file);
    let (id, definition) = list
        .define_attributes()
        .find(|(_, definition)| definition.name.name().as_str() == "UNUSED")
        .unwrap();
    let form = definition.form_id.upcast();
    assert_eq!(
        list.find_define_form(&id),
        map.lowered_form(form),
        "definition identity comes from the owning pair"
    );
    events.lock().unwrap().clear();
    let selected = form_macro_input(&db, file, form).unwrap();
    assert_eq!(
        Some(id),
        selected
            .definition
            .as_ref()
            .map(|definition| definition.define),
        "only the selected owning definition is captured"
    );
    assert!(
        events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("form_macro_input_interned"))
    );
    events.lock().unwrap().clear();
    let repeated = form_macro_input(&db, file, form).unwrap();
    assert!(Arc::ptr_eq(&selected, &repeated));
    assert!(events.lock().unwrap().is_empty());
}

#[test]
fn preprocessor_failures_keep_before_effect_ordering() {
    for (directive, expected) in [
        (
            r#"-include("x.hrl")."#,
            MacroContextError::IncludeResolution,
        ),
        (
            r#"-if(unknown()).
-endif."#,
            MacroContextError::ConditionalSelection,
        ),
    ] {
        let (db, file, events) = observed_fixture(&format!(
            r#"-module(main).
before() -> ok.
{directive}
afterwards() -> ok."#
        ));
        let context = file_macro_contexts(&db, file).unwrap();
        let before = context.form_id_map.forms().nth(1).unwrap();
        let after = context.form_id_map.forms().last().unwrap();
        assert!(context.before_form(before).unwrap().is_ok());
        assert!(matches!(context.before_form(after), Some(Err(error)) if error == expected));
        assert!(
            !events
                .lock()
                .unwrap()
                .iter()
                .any(|key| key.contains("form_macro_input_interned"))
        );
    }

    for directive in [
        "-define(M).",
        "-define(, value).",
        "-define(123, value).",
        "-define(M(X + Y), value).",
        "-define(BROKEN, {foo).",
        "-undef().",
    ] {
        let (db, file, events) = observed_fixture(&format!(
            r#"-module(main).
{directive}
f() -> ok."#
        ));
        let context = file_macro_contexts(&db, file).unwrap();
        assert!(context.form_id_map.forms().next().is_some());
        assert!(
            !events
                .lock()
                .unwrap()
                .iter()
                .any(|key| key.contains("form_macro_input_interned")),
            "preprocessor recovery should not request replacement tokens"
        );
    }
}

#[test]
fn selected_inputs_follow_source_and_reference_edits_without_demanding_unused_bodies() {
    let (mut db, file, events) = observed_fixture(
        r#"-module(main).
-define(A,7).
-define(B,9).
-define(UNUSED,8).
f() -> ?A."#,
    );
    for (source, reference, expected) in [
        (
            r#"-module(main).
-define(A,7).
-define(B,9).
-define(UNUSED,8).
f() -> ?A."#,
            "A",
            "f ( ) -> 7 .",
        ),
        (
            r#"-module(main).
-define(A,7).
-define(B,9).
-define(UNUSED,{much,longer,unused}).
f() -> ?A."#,
            "A",
            "f ( ) -> 7 .",
        ),
        (
            r#"-module(main).
g() -> ok.
-define(A,7).
-define(B,9).
-define(UNUSED,8).
f() -> ?B."#,
            "B",
            "f ( ) -> 9 .",
        ),
        (
            r#"-module(main).
g() -> ok.
-define(A,7).
-define(B,9).
-define(UNUSED,8).
f() -> ?UNUSED."#,
            "UNUSED",
            "f ( ) -> 8 .",
        ),
    ] {
        db.file(file)
            .set_contents(&mut db, Some((Arc::from(source), LineEndings::Unix)));
        events.lock().unwrap().clear();
        let (list, map) = db.file_form_list_with_source(file);
        let form = InFile::new(file, map.forms().last().unwrap());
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
        assert!(
            events
                .lock()
                .unwrap()
                .iter()
                .any(|key| key.contains("form_expansion"))
        );
        let (_, unused) = list
            .define_attributes()
            .find(|(_, definition)| definition.name.name().as_str() == "UNUSED")
            .unwrap();
        events.lock().unwrap().clear();
        form_macro_input(&db, file, unused.form_id.upcast()).unwrap();
        let requested = events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("form_macro_input_interned"));
        assert_eq_expected!(reference != "UNUSED", requested);
    }
}

#[test]
fn physical_file_replacement_masks_written_overloads_without_overwriting_shared_environment() {
    let (db, file, _) = observed_fixture(
        r#"-module(main).
-undef(FILE).
-define(FILE,before).
-define(FILE(X),X).
before_file() -> {?'FILE',?'FILE'(payload)}.
-file("next.erl",1).
after_file() -> {?FILE,?'FILE'(payload)}.
-undef(FILE).
-define(FILE,again).
last() -> ?FILE."#,
    );
    let context = file_macro_contexts(&db, file).unwrap();
    let before = context
        .before_form(context.form_id_map.forms().nth(4).unwrap())
        .unwrap()
        .unwrap();
    let after = context
        .before_form(context.form_id_map.forms().nth(6).unwrap())
        .unwrap()
        .unwrap();
    assert!(
        Arc::ptr_eq(&before.written, &after.written),
        "FILE changes the physical overlay, not the existing written environment snapshot"
    );
    assert!(!Arc::ptr_eq(&before.values, &after.values));
    assert!(!before.hidden_written.contains(&*known::FILE));
    assert!(after.hidden_written.contains(&*known::FILE));
    for (index, expected) in [
        (4, "before_file ( ) -> { before , payload } ."),
        (
            6,
            r#"after_file ( ) -> { "next.erl" , "next.erl" ( payload ) } ."#,
        ),
        (9, "last ( ) -> again ."),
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
