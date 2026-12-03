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

use elp_base_db::File;
use elp_base_db::FileId;
use elp_base_db::LineEndings;
use elp_base_db::VfsPath;
use elp_base_db::assert_eq_expected;

use super::*;
use crate::Database;

fn source(db: &Database, id: u32, text: &str) -> File {
    File::create(
        db,
        FileId::from_raw(id),
        VfsPath::new_virtual_path(format!("/test{id}.erl")),
        Some((Arc::from(text), LineEndings::Unix)),
    )
}

fn inputs(db: &Database, id: u32) -> Vec<Arc<MacroInputData>> {
    let file_id = FileId::from_raw(id);
    db.file_form_list_with_source(file_id)
        .1
        .forms()
        .map(|form| form_macro_input(db, file_id, form).expect("written inputs are captured"))
        .collect()
}

fn span_text(input: &MacroInputData, span: &TokenSpan) -> String {
    input.tokens[span.tokens.clone()]
        .iter()
        .map(MacroToken::text)
        .collect()
}

// These cases track `elp_epp:macro_arg/3` in `erlang_service/src/elp_epp.erl`.
// Update them if the Erlang service changes how it collects `cond` macro arguments.
#[track_caller]
fn check_cond_arguments(text: &str, expected: &[(&str, Range<u32>)], expected_complete: bool) {
    let db = Database::default();
    source(&db, 0, text);
    let input = inputs(&db, 0).remove(0);
    let arguments = input.calls[0].arguments.as_ref().unwrap();
    assert_eq_expected!(expected_complete, arguments.complete);
    assert_eq_expected!(expected.len(), arguments.spans.len());
    for (span, (expected_text, expected_range)) in arguments.spans.iter().zip(expected) {
        let expected_range = TextRange::new(expected_range.start.into(), expected_range.end.into());
        assert_eq_expected!(expected_range, span.range);
        assert_eq_expected!(*expected_text, span_text(&input, span));
        assert_eq_expected!(*expected_text, &text[span.range]);
    }
}

#[test]
fn quoted_cond_is_an_ordinary_complete_macro_argument() {
    check_cond_arguments("f() -> ?M('cond').", &[("'cond'", 10..16)], true);
    check_cond_arguments(
        "f() -> ?M('cond', 'cond').",
        &[("'cond'", 10..16), (" 'cond'", 17..24)],
        true,
    );
}

#[test]
fn bare_cond_keeps_macro_arguments_incomplete_without_end() {
    check_cond_arguments("f() -> ?M(cond).", &[("cond)", 10..15)], false);
    check_cond_arguments("f() -> ?M(cond, tail).", &[("cond, tail)", 10..21)], false);
}

#[test]
fn balanced_cond_is_a_complete_macro_argument() {
    check_cond_arguments(
        "f() -> ?M(cond a, b end).",
        &[("cond a, b end", 10..23)],
        true,
    );
    check_cond_arguments(
        "f() -> ?M(cond a, b end, tail).",
        &[("cond a, b end", 10..23), (" tail", 24..29)],
        true,
    );
}

#[test]
fn retains_replacements_without_reparsing_them_as_expressions() {
    let cases = [
        ("-define(EXPR, A + B).", " A + B"),
        (
            "-define(FUNCTION_CLAUSES, foo() -> ok; bar(X) -> X).",
            " foo() -> ok; bar(X) -> X",
        ),
        (
            "-define(CR_CLAUSES, foo -> ok; bar -> error).",
            " foo -> ok; bar -> error",
        ),
        (
            "-define(GUARD_OR, X =:= foo; X =:= bar).",
            " X =:= foo; X =:= bar",
        ),
        (
            "-define(GUARD_AND, X =:= foo, Y =:= bar).",
            " X =:= foo, Y =:= bar",
        ),
        (
            "-define(EXPR_GUARD, X when X =:= foo).",
            " X when X =:= foo",
        ),
        ("-define(PARENS, ()).", " ()"),
        ("-define(EMPTY,).", ""),
        ("-define(F, foo(1) + bar).", " foo(1) + bar"),
        ("-define(A(X,Y), foo).", " foo"),
        (
            "-define(FIELD(Record), Record#record.field).",
            " Record#record.field",
        ),
        ("-define(BROKEN, {foo).", " {foo"),
    ];
    for (text, expected_text) in cases {
        let db = Database::default();
        source(&db, 0, text);
        let input = inputs(&db, 0).remove(0);
        let definition = input
            .definition
            .as_ref()
            .expect("written definition is retained");
        assert_eq_expected!(expected_text, span_text(&input, &definition.replacement));
        assert_eq_expected!(expected_text, &text[definition.replacement.range]);
    }
}

#[test]
fn preserves_token_spelling_trivia_and_physical_ranges() {
    let text = r#"first() -> ok.
-define(F,  {foo, 'quoted atom', % keep
 [<<"x">>]}  )."#;
    let db = Database::default();
    source(&db, 0, text);
    let input = inputs(&db, 0).remove(1);
    let replacement = &input.definition.as_ref().unwrap().replacement;
    assert_eq_expected!(
        r#"  {foo, 'quoted atom', % keep
 [<<"x">>]}  "#,
        span_text(&input, replacement)
    );
    let form_id_map = db.file_form_list_with_source(FileId::from_raw(0)).1;
    let form_start = form_id_map
        .range(form_id_map.forms().nth(1).unwrap())
        .unwrap()
        .start();
    for token in &input.tokens[replacement.tokens.clone()] {
        let range = TextRange::new(
            form_start + token.range.start(),
            form_start + token.range.end(),
        );
        assert_eq!(
            token.text(),
            &text[range],
            "token spelling matches its physical source slice"
        );
    }
}

#[test]
fn distinguishes_object_like_zero_arity_and_parameterized_definitions() {
    let db = Database::default();
    source(
        &db,
        0,
        r#"-define(M, value).
-define(M(), empty).
-define(M(X,Y), X + Y)."#,
    );
    let inputs = inputs(&db, 0);
    let definitions: Vec<_> = inputs
        .iter()
        .map(|input| input.definition.as_ref().unwrap())
        .collect();
    assert_eq_expected!(None, definitions[0].parameters.as_deref());
    assert_eq_expected!(Some(&[][..]), definitions[1].parameters.as_deref());
    assert_eq_expected!(
        Some(&[SmolStr::new("X"), SmolStr::new("Y")][..]),
        definitions[2].parameters.as_deref()
    );
    assert!(definitions.iter().all(|definition| {
        db.file_form_list_with_source(FileId::from_raw(0)).0[definition.define]
            .name
            .name()
            == "M"
    }));
}

#[test]
fn splits_only_top_level_commas_and_balances_epp_blocks_and_funs() {
    let db = Database::default();
    let arguments = [
        "{a, b}",
        "[c, d]",
        "<<1, 2>>",
        "nested(e, f)",
        "begin g, h end",
        "if X -> a, b end",
        "case X of a -> one; b -> two end",
        "receive a -> ok; b -> no after 0 -> timeout end",
        "try foo(a, b) of X -> X catch _:_ -> error end",
        "maybe X ?= foo(a, b), X end",
        "fun(X, Y) -> X end",
        "fun Named(X, Y) -> X end",
        "cond a, b end",
        "fun module:name/2",
        "tail",
    ];
    source(&db, 0, &format!("f() -> ?M({}).", arguments.join(", ")));
    let input = inputs(&db, 0).remove(0);
    let actual = input.calls[0].arguments.as_ref().unwrap();
    assert!(actual.complete);
    let expected: Vec<_> = arguments
        .iter()
        .enumerate()
        .map(|(i, argument)| {
            if i == 0 {
                argument.to_string()
            } else {
                format!(" {argument}")
            }
        })
        .collect();
    assert_eq_expected!(
        expected,
        actual
            .spans
            .iter()
            .map(|arg| span_text(&input, arg))
            .collect::<Vec<_>>()
    );
}

#[test]
fn retains_nested_calls_and_distinguishes_absent_empty_and_malformed_arguments() {
    let db = Database::default();
    source(
        &db,
        0,
        r#"f() -> {?MISSING, ?EMPTY(), ?OUTER(?INNER(a, b), % keep
 c), ?SIBLING(y)}."#,
    );
    let input = inputs(&db, 0).remove(0);
    let calls = &input.calls;
    assert_eq_expected!(
        vec!["MISSING", "EMPTY", "OUTER", "INNER", "SIBLING"],
        calls
            .iter()
            .map(|call| call.name.as_str())
            .collect::<Vec<_>>()
    );
    assert!(calls[0].arguments.is_none());
    assert_eq_expected!(0, calls[1].arguments.as_ref().unwrap().spans.len());
    assert!(calls[1].arguments.as_ref().unwrap().complete);
    assert_eq_expected!(
        vec![
            "?INNER(a, b)",
            r#" % keep
 c"#
        ],
        calls[2]
            .arguments
            .as_ref()
            .unwrap()
            .spans
            .iter()
            .map(|arg| span_text(&input, arg))
            .collect::<Vec<_>>()
    );
    assert!(calls[2].range.contains_range(calls[3].range));
    assert!(!calls[2].range.contains_range(calls[4].range));

    let malformed = Database::default();
    source(&malformed, 0, "f() -> ?M(,), ?BROKEN([a, ?NESTED(x)).");
    let input = inputs(&malformed, 0).remove(0);
    let calls = &input.calls;
    assert_eq_expected!(
        vec!["", ""],
        calls[0]
            .arguments
            .as_ref()
            .unwrap()
            .spans
            .iter()
            .map(|arg| span_text(&input, arg))
            .collect::<Vec<_>>()
    );
    assert!(calls[0].arguments.as_ref().unwrap().complete);
    assert!(!calls[1].arguments.as_ref().unwrap().complete);
    assert_eq_expected!(
        vec!["[a, ?NESTED(x))"],
        calls[1]
            .arguments
            .as_ref()
            .unwrap()
            .spans
            .iter()
            .map(|arg| span_text(&input, arg))
            .collect::<Vec<_>>()
    );
    assert!(calls[1].range.contains_range(calls[2].range));
}

#[test]
fn ignores_question_marks_inside_non_call_tokens_and_stringification() {
    let db = Database::default();
    source(
        &db,
        0,
        r#"-define(STRINGIFY(X), ??X).
f() -> "% ?STRING", '?QUOTED_ATOM', $?, % ?COMMENT
 ?REAL, ?'quoted macro'."#,
    );
    let inputs = inputs(&db, 0);
    assert_eq_expected!(0, inputs[0].calls.len());
    assert_eq_expected!(
        vec!["REAL", "quoted macro"],
        inputs[1]
            .calls
            .iter()
            .map(|call| call.name.as_str())
            .collect::<Vec<_>>()
    );
}

#[test]
fn incomplete_scans_stop_at_the_recovered_form_not_the_whole_file() {
    for (text, expected) in [
        (
            r#"f() -> ?M(one, two.
g() -> ok."#,
            vec!["one", " two"],
        ),
        (
            r#"f() -> ?M(one, two
g() -> ok.
h() -> ok."#,
            vec![
                "one",
                r#" two
g() -> ok"#,
            ],
        ),
        (
            r#"f(first) -> ?BROKEN([one);
f(second) -> ?NEXT."#,
            vec!["[one)"],
        ),
    ] {
        let db = Database::default();
        source(&db, 0, text);
        let input = inputs(&db, 0).remove(0);
        let args = input.calls[0].arguments.as_ref().unwrap();
        assert!(!args.complete);
        assert_eq_expected!(
            expected,
            args.spans
                .iter()
                .map(|arg| span_text(&input, arg))
                .collect::<Vec<_>>()
        );
    }
}

#[test]
fn unchanged_templates_are_form_relative_and_queries_are_reused() {
    let mut db = Database::default();
    let file = source(
        &db,
        0,
        r#"first() -> ok.
second() -> ?M(one, two)."#,
    );
    let before = inputs(&db, 0).remove(1);
    let repeated = form_macro_input(
        &db,
        FileId::from_raw(0),
        db.file_form_list_with_source(FileId::from_raw(0))
            .1
            .forms()
            .nth(1)
            .unwrap(),
    )
    .unwrap();
    let form_id_map = db.file_form_list_with_source(FileId::from_raw(0)).1;
    let before_range = form_id_map
        .range(form_id_map.forms().nth(1).unwrap())
        .unwrap();
    assert!(Arc::ptr_eq(&before, &repeated));
    file.set_contents(
        &mut db,
        Some((
            Arc::from(
                r#"first() -> {ok, longer}.
second() -> ?M(one, two)."#,
            ),
            LineEndings::Unix,
        )),
    );
    let after = inputs(&db, 0).remove(1);
    assert_eq!(
        before, after,
        "moving the form leaves its relative written inputs unchanged"
    );
    assert_ne!(before_range, {
        let form_id_map = db.file_form_list_with_source(FileId::from_raw(0)).1;
        form_id_map
            .range(form_id_map.forms().nth(1).unwrap())
            .unwrap()
    });
}
