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
use std::sync::Mutex;

use elp_base_db::ExtraDynamicCallPatternsInput;
use elp_base_db::InternedFileId;
use elp_base_db::LineEndings;
use elp_base_db::RootQueryDb;
use elp_base_db::SourceDatabase;
use elp_base_db::assert_eq_expected;
use elp_base_db::fixture::Fixture;
use elp_base_db::fixture::WithFixture;
use elp_syntax::AstNode;

use super::FormIdx;
use super::FormList;
use crate::InFile;
use crate::db::DefDatabase;
use crate::test_db::TestDB;

#[salsa::tracked(returns(copy))]
fn observe_forms(db: &dyn DefDatabase, fid: InternedFileId) -> usize {
    db.file_form_list_interned(fid).forms().len()
}

#[salsa::tracked(returns(clone))]
fn observe_body(db: &dyn DefDatabase, fid: InternedFileId) -> Arc<crate::FunctionClauseBody> {
    let file_id = fid.file_id(db);
    let list = db.file_form_list(file_id);
    let (id, _) = list
        .function_clauses()
        .next()
        .expect("fixture has a function");
    db.function_form_body(InFile::new(file_id, id))
        .first_clause()
}

#[test]
fn skipped_trailing_forms_change_only_the_source_side() {
    let (mut db, file_id) = TestDB::with_single_file("f() -> ok.");
    let original = db.file_form_list(file_id);
    let source = db.parse(file_id).tree();
    let (_, mut prior_map) = FormList::from_source_with_map(&db, &source);
    for text in [
        r#"f() -> ok.
-file("x.hrl", 1)."#,
        r#"f() -> ok.
-file("longer.hrl", 1)."#,
    ] {
        db.file(file_id)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let current = db.file_form_list(file_id);
        assert_eq!(
            original, current,
            "every Legacy returned field stays equal for skipped trailing edits"
        );
        let source = db.parse(file_id).tree();
        let (raw, map) = FormList::from_source_with_map(&db, &source);
        assert_ne!(
            prior_map, map,
            "the source side tracks membership and skipped ranges"
        );
        let skipped = map.forms().last().unwrap();
        assert_eq_expected!(None, map.lowered_form(skipped));
        assert_eq_expected!(None, raw.find_form(&skipped.get(&source)));
        assert_eq!(
            map.range(skipped),
            Some(skipped.get(&source).syntax().text_range()),
            "inverse range matches its parse"
        );
        prior_map = map;
    }
}

#[test]
fn physical_and_typed_ordinals_follow_their_separate_edit_axes() {
    let (mut db, file_id) = TestDB::with_single_file(
        r#"-module(m).
-define(D, 1).
f() -> aa.
g() -> ok."#,
    );
    let cases = [
        (
            r#"-module(m).
-define(D, 1).
f() -> bb.
g() -> ok."#,
            2,
            0,
        ),
        (
            r#"
-module(m).
-define(D, 1).
f() -> {longer, body}.
g() -> ok."#,
            2,
            0,
        ),
        (
            r#"-module(m).
-define(D, 1).
-export([f/0]).
f() -> aa.
g() -> ok."#,
            3,
            0,
        ),
        (
            r#"-module(m).
-define(D, 1).
h() -> ok.
f() -> aa.
g() -> ok."#,
            3,
            1,
        ),
        (
            r#"-module(m).
-define(D, 1).
-file("x",1).
f() -> aa.
g() -> ok."#,
            3,
            0,
        ),
        (
            r#"-module(m).
f() -> aa.
g() -> ok."#,
            1,
            0,
        ),
        (
            r#"-module(m).
-define(D, 1).
g() -> ok.
f() -> aa."#,
            3,
            1,
        ),
    ];
    for (text, expected_physical, expected_category) in cases {
        db.file(file_id)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let source = db.parse(file_id).tree();
        let (list, map) = FormList::from_source_with_map(&db, &source);
        let (id, function) = list
            .function_clauses()
            .find(|(_, function)| function.name.name().as_str() == "f")
            .unwrap();
        assert_eq_expected!(expected_physical, function.form_id.index());
        assert_eq_expected!(expected_category, u32::from(id.into_raw()));
        assert_eq_expected!(
            Some(FormIdx::FunctionClause(id)),
            map.lowered_form(function.form_id.upcast())
        );
        assert_eq!(
            source.forms().count(),
            map.forms().count(),
            "all recovered forms share the existing enumeration"
        );
        for form in source.forms() {
            let ordinal = map.find_form(&form).unwrap();
            assert_eq!(
                list.find_form(&form),
                map.lowered_form(ordinal),
                "typed correspondence has the Legacy filter"
            );
        }
    }
    for text in [
        r#"-import(, [f/0]).
f() -> ok."#,
        r#"-import(m, [f/0]).
f() -> ok."#,
        r#"-file("x",1).
f() -> ok."#,
        r#"-export([f/0]).
f() -> ok."#,
        r#"garbage
f() -> (.
g() -> ok."#,
        r#"% λ
f() -> 'é'."#,
    ] {
        db.file(file_id)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let source = db.parse(file_id).tree();
        let (list, map) = FormList::from_source_with_map(&db, &source);
        assert_eq!(
            source.forms().count(),
            map.forms().count(),
            "uncast ERROR gaps do not acquire physical IDs"
        );
        for form in source.forms() {
            let ordinal = map.find_form(&form).unwrap();
            assert_eq!(
                list.find_form(&form),
                map.lowered_form(ordinal),
                "None/Some extraction remains filtered"
            );
            assert_eq!(
                Some(form.syntax().kind()),
                map.kind(ordinal),
                "same-slot kinds belong to the current parse"
            );
        }
    }
}

#[test]
fn define_and_directive_allocations_remain_separate_from_physical_ordinals() {
    let (mut db, file_id) = TestDB::with_single_file(
        r#"-module(m).
-define(D, 1).
f() -> ok."#,
    );
    for (text, expected_physical, expected_define_index, expected_directive_index) in [
        (
            r#"-module(m).
-define(D, 2).
f() -> ok."#,
            1,
            0,
            0,
        ),
        (
            r#"-module(m).
-undef(X).
-define(D, 1).
f() -> ok."#,
            2,
            0,
            1,
        ),
        (
            r#"-module(m).
-define(X, 0).
-define(D, 1).
f() -> ok."#,
            2,
            1,
            1,
        ),
        (
            r#"-module(m).
-file("x", 1).
-define(D, 1).
f() -> ok."#,
            2,
            0,
            0,
        ),
    ] {
        db.file(file_id)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let list = db.file_form_list(file_id);
        let (id, define) = list
            .define_attributes()
            .find(|(_, d)| d.name.name().as_str() == "D")
            .unwrap();
        assert_eq_expected!(expected_physical, define.form_id.index());
        assert_eq_expected!(expected_define_index, u32::from(id.into_raw()));
        let FormIdx::PPDirective(directive) = list.find_define_form(&id).unwrap() else {
            panic!("define is a directive")
        };
        assert_eq_expected!(expected_directive_index, u32::from(directive.into_raw()));
        assert_eq!(
            define
                .form_id
                .get(&db.parse(file_id).tree())
                .syntax()
                .text_range(),
            list.form_range(FormIdx::PPDirective(directive), &db, file_id),
            "Legacy form_range keeps its current-parse contract"
        );
    }
    for (text, expected_lowered) in [
        (
            r#"-undef().
f() -> ok."#,
            false,
        ),
        (
            r#"-undef(M).
f() -> ok."#,
            true,
        ),
    ] {
        db.file(file_id)
            .set_contents(&mut db, Some((Arc::from(text), LineEndings::Unix)));
        let source = db.parse(file_id).tree();
        let (_, map) = FormList::from_source_with_map(&db, &source);
        assert_eq_expected!(2, map.forms().count());
        assert_eq_expected!(
            expected_lowered,
            map.lowered_form(map.forms().next().unwrap()).is_some()
        );
    }
}

#[test]
fn legacy_backdating_does_not_hide_real_body_dependencies() {
    let events = Arc::new(Mutex::new(Vec::new()));
    let collected = events.clone();
    let mut db = TestDB::with_event_callback(move |event| match event.kind {
        salsa::EventKind::WillExecute { database_key } => collected
            .lock()
            .unwrap()
            .push((true, format!("{database_key:?}"))),
        salsa::EventKind::DidValidateMemoizedValue { database_key } => collected
            .lock()
            .unwrap()
            .push((false, format!("{database_key:?}"))),
        _ => {}
    });
    let (fixture, _, _) = Fixture::load(&mut db, "f() -> aa.");
    ExtraDynamicCallPatternsInput::set(&mut db, Arc::default());
    let file_id = fixture.files[0];
    let fid = InternedFileId::new(&db, file_id);
    observe_forms(&db, fid);
    let original = observe_body(&db, fid);
    assert!(
        events
            .lock()
            .unwrap()
            .iter()
            .any(|(execute, key)| *execute && key.contains("file_form_list_interned")),
        "capture the actual generated Legacy query identity"
    );
    events.lock().unwrap().clear();
    db.file(file_id).set_contents(
        &mut db,
        Some((
            Arc::from(
                r#"f() -> aa.
-file("x", 1)."#,
            ),
            LineEndings::Unix,
        )),
    );
    observe_forms(&db, fid);
    let observed = events.lock().unwrap().clone();
    assert!(
        observed
            .iter()
            .any(|(execute, key)| *execute && key.contains("file_form_list_interned")),
        "Legacy recomputes to discover equality"
    );
    assert!(
        observed
            .iter()
            .any(|(execute, key)| !*execute && key.contains("observe_forms")),
        "its consumer validates through logical backdating"
    );
    assert!(
        !observed
            .iter()
            .any(|(execute, key)| *execute && key.contains("observe_forms")),
        "equal output does not execute the consumer"
    );
    events.lock().unwrap().clear();
    db.file(file_id).set_contents(
        &mut db,
        Some((
            Arc::from(
                r#"f() -> bb.
-file("x", 1)."#,
            ),
            LineEndings::Unix,
        )),
    );
    observe_forms(&db, fid);
    let changed = observe_body(&db, fid);
    assert_ne!(
        original, changed,
        "a same-length body edit still reaches body lowering through parse"
    );
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|(execute, key)| *execute && key.contains("observe_forms")),
        "the structural result remains backdated"
    );
    events.lock().unwrap().clear();
    db.file(file_id).set_contents(
        &mut db,
        Some((
            Arc::from(
                r#"
f() -> bb.
-file("x", 1)."#,
            ),
            LineEndings::Unix,
        )),
    );
    let moved = observe_body(&db, fid);
    assert_eq!(
        changed, moved,
        "the typed body can backdate independently of its moved source map"
    );
    assert!(
        events
            .lock()
            .unwrap()
            .iter()
            .any(|(execute, key)| *execute && key.contains("function_form_body_with_source")),
        "the source-bearing body query actually executes"
    );
}

#[test]
fn form_pointers_resolve_the_same_forms_as_a_scan() {
    for text in [
        "",
        "-module(a).\n-define(X, 1).\nf() -> ?X.\ng() -> ok.\n",
        "//- expect_parse_errors\n-module(a).\nf( -> .\ng() -> ok.\nh() -> ok.\n",
        "% comment\n\nf() -> ok.\n% trailing\n",
        "f() -> \"é🎉\".\ng() -> ok.\n",
    ] {
        let (db, file_id) = TestDB::with_single_file(text);
        let source = db.parse(file_id).tree();
        let scanned: Vec<_> = source.forms().collect();
        assert_eq!(
            scanned.len(),
            db.file_form_pointers(file_id).len(),
            "one pointer per scanned form in {text:?}"
        );
        for (index, form) in scanned.iter().enumerate() {
            let id = super::FormId::<elp_syntax::ast::Form>::at_index(index);
            assert_eq!(
                form.syntax(),
                id.get_ast(&db, file_id).syntax(),
                "pointer {index} of {text:?} should resolve to the scanned form"
            );
            assert_eq!(
                form.syntax().text_range(),
                id.range(&db, file_id),
                "pointer {index} of {text:?} should report the scanned form's range"
            );
        }
    }
}
