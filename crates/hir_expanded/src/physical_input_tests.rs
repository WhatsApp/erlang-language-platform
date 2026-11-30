/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::sync::Arc;

use elp_base_db::LineEndings;
use elp_base_db::RootQueryDb;
use elp_base_db::SourceDatabase;
use elp_base_db::assert_eq_expected;
use elp_base_db::fixture::WithFixture;

use crate::Database;

#[test]
fn physical_forms_retain_written_source_order_and_exact_ranges() {
    let text = r#"f(X) -> (X);
f('quoted atom') -> ok.
g() -> other."#;
    let (db, fixture) = Database::with_fixture(&format!(
        r#"//- /app/src/main.erl
{text}"#
    ));
    let file = fixture.files[0];
    let locations = db.file_form_list_with_source(file).1;
    let forms = locations.forms().collect::<Vec<_>>();
    assert_eq_expected!(3, forms.len());
    assert_eq_expected!(
        vec!["f(X) -> (X);", "f('quoted atom') -> ok.", "g() -> other."],
        forms
            .iter()
            .map(|form| &text[locations.range(*form).unwrap()])
            .collect::<Vec<_>>()
    );
    for (expected_index, form) in forms.iter().enumerate() {
        assert_eq_expected!(expected_index, form.index());
    }
}

#[test]
fn physical_locations_preserve_parser_recovery_without_a_syntax_gate() {
    for text in [
        "",
        "f() -> (.",
        r#"f() -> ?M(one, two.
g() -> ok."#,
    ] {
        let (mut db, fixture) = Database::with_fixture(
            r#"//- /app/src/main.erl
f() -> ok."#,
        );
        let file = fixture.files[0];
        db.file(file)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let locations = db.file_form_list_with_source(file).1;
        assert_eq!(
            db.parse(file).tree().forms().count(),
            locations.forms().count(),
            "the location index follows the current parse, including recovery"
        );
        if !text.is_empty() {
            assert!(!db.parse(file).errors().is_empty());
        }
    }
}

#[test]
fn physical_ordinals_resolve_current_locations_and_queries_are_reused() {
    let (mut db, fixture) = Database::with_fixture(
        r#"//- /app/src/main.erl
f(X) -> (X)."#,
    );
    let file = fixture.files[0];
    let first = db.file_form_list_with_source(file).1;
    let form = first.forms().next().unwrap();
    let repeated = db.file_form_list_with_source(file).1;
    assert!(Arc::ptr_eq(&first, &repeated));
    db.file(file).set_contents(
        &mut db,
        Some((Arc::from("f(Longer) -> (Longer)."), LineEndings::Unix)),
    );
    let current = db.file_form_list_with_source(file).1;
    assert!(!Arc::ptr_eq(&first, &current));
    assert_eq_expected!(
        "f(Longer) -> (Longer).",
        &db.file(file).text(&db)[db.file_form_list_with_source(file).1.range(form).unwrap()]
    );
    db.file(file)
        .set_contents(&mut db, Some((Arc::from(""), LineEndings::Unix)));
    assert_eq_expected!(None, db.file_form_list_with_source(file).1.range(form));
}
