/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::LineEndings;
use elp_base_db::assert_eq_expected;
use salsa::Setter;

use super::super::demand_tests::observed_fixture;
use super::super::demand_tests::observed_fixture_with_metadata;
use super::*;

#[test]
fn selected_transitive_inputs_are_lazy_and_repeated_expansion_is_memoized() {
    let (db, file, events) = observed_fixture(
        r#"-module(main).
-define(INNER, 7).
-define(OUTER, ?INNER).
-define(UNUSED, {very, large, unused, replacement}).
f() -> ?OUTER."#,
    );
    let (list, map) = db.file_form_list_with_source(file);
    events.lock().unwrap().clear();
    let form = InFile::new(file, map.forms().last().unwrap());
    let expanded = form.expanded_form(&db).unwrap();
    assert!(expanded.text().contains('7'));
    assert_eq_expected!(2, expanded.expansions().count());
    let executed: Vec<_> = events
        .lock()
        .unwrap()
        .iter()
        .filter(|key| key.contains("form_macro_input_interned"))
        .cloned()
        .collect();
    assert_eq_expected!(3, executed.len());
    events.lock().unwrap().clear();
    let repeated = form.expanded_form(&db).unwrap();
    assert!(std::ptr::eq(expanded.data, repeated.data));
    assert!(events.lock().unwrap().is_empty());
    let (id, _) = list
        .define_attributes()
        .find(|(_, def)| def.name.name().as_str() == "UNUSED")
        .unwrap();
    definition_input(&db, InFile::new(file, id)).unwrap();
    let demanded: Vec<_> = events
        .lock()
        .unwrap()
        .iter()
        .filter(|key| key.contains("form_macro_input_interned"))
        .cloned()
        .collect();
    assert_eq_expected!(1, demanded.len());
    assert!(
        !executed.contains(&demanded[0]),
        "the unused definition has its own previously undemanded query identity"
    );
}

#[test]
fn file_directive_recovery_does_not_demand_definitions_for_direct_forms() {
    let (db, file, events) = observed_fixture(
        r#"-module(main).
-undef(FILE).
-file("skipped.erl",1).
f() -> ok."#,
    );
    let (_, map) = db.file_form_list_with_source(file);
    events.lock().unwrap().clear();
    assert!(matches!(
        InFile::new(file, map.forms().nth(2).unwrap()).expanded_form(&db),
        Err(ExpansionError::Directive(
            MacroContextError::FileDirectiveWithoutFile
        ))
    ));
    assert!(
        InFile::new(file, map.forms().last().unwrap())
            .expanded_form(&db)
            .is_ok()
    );
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("file_macro_defs_interned")
                || key.contains("form_macro_input_interned"))
    );
}

#[test]
fn direct_forms_preserve_errors_without_definition_or_lossless_input_demand() {
    let (db, file, events) = observed_fixture(
        r#"-module(main).
-define(UNUSED, 1).
f() -> ok."#,
    );
    let (_, map) = db.file_form_list_with_source(file);
    events.lock().unwrap().clear();
    let expanded = InFile::new(file, map.forms().last().unwrap())
        .expanded_form(&db)
        .unwrap();
    assert!(expanded.expansions().next().is_none());
    assert!(
        events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("file_macro_availability_interned"))
    );
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("file_macro_contexts_interned")
                || key.contains("file_macro_defs_interned")
                || key.contains("form_macro_input_interned"))
    );
    for directive in [
        r#"-include("x.hrl")."#,
        r#"-if(unknown()).
-endif."#,
        "-define(123, value).",
        "-undef().",
    ] {
        let (db, file, _) = observed_fixture(&format!(
            r#"-module(main).
{directive}
f() -> ok."#
        ));
        let full = file_macro_contexts(&db, file);
        let direct = file_macro_availability_interned(&db, InternedFileId::new(&db, file));
        match (full, direct) {
            (Ok(full), Ok(direct)) => {
                assert_eq!(
                    full.form_id_map
                        .forms()
                        .map(|form| full.before_form(form).unwrap().err())
                        .collect::<Vec<_>>(),
                    direct
                        .form_id_map
                        .forms()
                        .map(|form| direct.before_form(form).unwrap().err())
                        .collect::<Vec<_>>(),
                    "direct availability preserves physical before-effect errors"
                );
                if directive.starts_with("-include") || directive.starts_with("-if") {
                    assert!(
                        direct
                            .before_form(direct.form_id_map.forms().last().unwrap())
                            .unwrap()
                            .is_err()
                    );
                }
            }
            (Err(full), Err(direct)) => {
                assert_eq!(full, direct, "whole-file error priority is unchanged")
            }
            _ => panic!("full and direct error outcomes differ"),
        }
    }
}

#[test]
fn equivalent_configuration_reuses_expansion_and_projection() {
    let (mut db, file, events) = observed_fixture_with_metadata(
        r#"//- /app/src/main.erl macros:[X,Y]
-module(main).
-if(?X).
f() -> ok.
-endif."#,
    );
    let app = db.file_app(file).unwrap();
    let form = InFile::new(
        file,
        db.file_form_list_with_source(file)
            .1
            .forms()
            .nth(2)
            .unwrap(),
    );
    let before = file_macro_availability_interned(&db, InternedFileId::new(&db, file)).unwrap();
    let before_text = form.expanded_form(&db).unwrap().text();
    events.lock().unwrap().clear();
    let mut reordered = app.macros(&db).to_vec();
    reordered.reverse();
    app.set_macros(&mut db).to(reordered.into());
    let after = form.expanded_form(&db).unwrap();
    let current = file_macro_availability_interned(&db, InternedFileId::new(&db, file)).unwrap();
    assert_eq!(
        before, current,
        "configuration ordering has equal semantic availability"
    );
    {
        let events = events.lock().unwrap();
        assert!(
            !events.iter().any(|key| {
                key.contains("file_macro_availability_interned")
                    || key.contains("expanded_preprocessor_analysis")
                    || key.contains("form_expansion")
            }),
            "equivalent macro values should reuse preprocessing and expansion: {events:?}"
        );
    }
    assert_eq!(
        before_text,
        after.text(),
        "equivalent configuration preserves expansion"
    );
    let token = after.tokens().find(|token| token.text() == "ok").unwrap();
    assert!(
        after
            .projection()
            .token_range(token, SourceRangePurpose::Exact)
            .unwrap()
            .is_some()
    );
    db.file(file).set_contents(
        &mut db,
        Some((
            Arc::from(
                r#"-module(main).
-if(?X).
f() -> no.
-endif."#,
            ),
            LineEndings::Unix,
        )),
    );
    let current = form.expanded_form(&db).unwrap();
    assert!(current.text().contains("no"));
}
