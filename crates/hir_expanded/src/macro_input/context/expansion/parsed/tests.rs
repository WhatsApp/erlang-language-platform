/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::SourceDatabase;
use elp_base_db::assert_eq_expected;
use elp_base_db::fixture::WithFixture;
use salsa::Setter;

use super::super::super::demand_tests::observed_fixture;
use super::super::tests::last_form;
use super::super::tests::setup;
use super::*;

fn parsed<'db>(db: &'db Database, form: &InFile<FormId<ast::Form>>) -> ParsedExpandedForm<'db> {
    form.parsed_expanded_form(db).unwrap()
}

fn virtual_range(parsed: &ParsedExpandedForm<'_>, text: &str, nth: usize) -> TextRange {
    let source = parsed.syntax().text().to_string();
    let start = source
        .match_indices(text)
        .nth(nth)
        .unwrap_or_else(|| panic!("{text:?} occurrence {nth} is in {source:?}"))
        .0;
    TextRange::at(TextSize::from(start as u32), TextSize::of(text))
}

fn source_text(db: &Database, range: FileRange) -> String {
    db.file(range.file_id).text(db)[range.range].to_owned()
}

fn boundary<'form>(
    boundaries: &[MacroBoundary<'form>],
    name: &str,
    kind: MacroBoundaryKind,
) -> MacroBoundary<'form> {
    boundaries
        .iter()
        .find(|boundary| boundary.expansion().name() == name && boundary.kind() == kind)
        .cloned()
        .unwrap()
}

#[test]
fn expanded_parse_reuses_syntax_and_token_starts_and_invalidates_on_input_change() {
    let initial = r#"-define(V, 1).
f() -> ?V."#;
    let changed = r#"-define(V, 123).
f() -> ?V."#;
    let (mut db, file_id, form) = setup(initial);
    let first = parsed(&db, &form);
    let repeated = parsed(&db, &form);
    assert!(std::ptr::eq(first.data, repeated.data));
    assert_eq_expected!("f() ->  1 .", first.syntax().text().to_string());
    db.file(file_id).set_contents(
        &mut db,
        Some((Arc::from(initial), elp_base_db::LineEndings::Unix)),
    );
    let unchanged = parsed(&db, &form);
    assert_eq_expected!("f() ->  1 .", unchanged.syntax().text().to_string());
    db.file(file_id).set_contents(
        &mut db,
        Some((Arc::from(changed), elp_base_db::LineEndings::Unix)),
    );
    let current_form = InFile::new(
        file_id,
        db.file_form_list_with_source(file_id)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    let current = parsed(&db, &current_form);
    assert_eq_expected!("f() ->  123 .", current.syntax().text().to_string());
    let last = current.data.runs.len() - 1;
    assert_eq!(
        current.run_range(last).end(),
        current.syntax().text_range().end(),
        "the final token run ends at the end of the parsed syntax"
    );
}

#[test]
fn object_like_macro_call_target_has_no_argument_boundary() {
    let (db, _, form) = setup(
        r#"-define(TARGET, target).
f() -> ?TARGET(ok)."#,
    );
    let parsed = parsed(&db, &form);
    let boundaries = parsed.boundaries();
    assert_eq_expected!(1, boundaries.len());
    assert_eq_expected!("TARGET", boundaries[0].expansion().name());
    assert_eq_expected!(MacroBoundaryKind::Call, boundaries[0].kind());
}

#[test]
fn replacement_formed_call_records_the_following_written_argument() {
    let (db, _, form) = setup(
        r#"-define(APPLY(), ?F).
-define(F(X), X).
f() -> ?APPLY()(ok)."#,
    );
    let parsed = parsed(&db, &form);
    let ok = virtual_range(&parsed, "ok", 0);
    let immediate = parsed
        .immediate_boundary(ok)
        .expect("ok is an argument of F");
    assert_eq_expected!("F", immediate.expansion().name());
    assert_eq_expected!(MacroBoundaryKind::Argument(0), immediate.kind());
    assert_eq_expected!("APPLY", immediate.outermost().name());
    assert_eq_expected!(vec![ok], parsed.occurrence_ranges(&immediate).unwrap());
    assert_eq_expected!(
        "ok",
        source_text(&db, parsed.projection().boundary_range(&immediate).unwrap())
    );
}

#[test]
fn replacement_formed_call_preserves_an_empty_argument_slot() {
    let (db, _, form) = setup_recovered_source(
        r#"-define(APPLY(), ?F).
-define(F(A, B), B).
f() -> ?APPLY()( , ok)."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let empty = boundary(&parsed.boundaries(), "F", MacroBoundaryKind::Argument(0));
    assert!(empty.virtual_ranges().is_empty());
    assert_eq_expected!(
        " ",
        source_text(&db, projection.boundary_range(&empty).unwrap())
    );
    let ok = virtual_range(&parsed, "ok", 0);
    let immediate = parsed.immediate_boundary(ok).unwrap();
    assert_eq_expected!("F", immediate.expansion().name());
    assert_eq_expected!(MacroBoundaryKind::Argument(1), immediate.kind());
}

#[test]
fn replacement_formed_call_keeps_written_indices_after_a_composite_argument() {
    let (db, _, form) = setup(
        r#"-define(CALL(M, X), M(pre + X, kept)).
-define(F(A, B), {A, B}).
f() -> ?CALL(?F, ok)."#,
    );
    let parsed = parsed(&db, &form);
    let boundaries = parsed.boundaries();
    assert!(!boundaries.iter().any(|boundary| {
        boundary.expansion().name() == "F" && boundary.kind() == MacroBoundaryKind::Argument(0)
    }));
    let argument = boundary(&boundaries, "F", MacroBoundaryKind::Argument(1));
    let kept = virtual_range(&parsed, "kept", 0);
    assert_eq_expected!(vec![kept], parsed.occurrence_ranges(&argument).unwrap());
    assert_eq_expected!(
        "kept",
        source_text(&db, parsed.projection().boundary_range(&argument).unwrap())
    );
}

#[test]
fn binary_operator_has_call_boundary_definition_origin_and_call_display() {
    let (db, _, form) = setup(
        r#"-define(ADD(A, B), A + B).
f() -> ?ADD(1, 2) * 3."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let plus = virtual_range(&parsed, "+", 0);
    let immediate = parsed.immediate_boundary(plus).unwrap();
    assert_eq_expected!(MacroBoundaryKind::Call, immediate.kind());
    assert!(parsed.range_is_from_definition(plus, &immediate).unwrap());
    assert_eq_expected!(
        "?ADD(1, 2)",
        source_text(&db, projection.boundary_range(&immediate).unwrap())
    );
    assert_eq_expected!(
        None,
        projection.range(plus, SourceRangePurpose::Exact).unwrap(),
        "definition text is not use-site exact correspondence"
    );
    let display = projection
        .range(plus, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!("?ADD(1, 2)", source_text(&db, display));
    let boundaries = parsed.boundaries();
    let first = boundary(&boundaries, "ADD", MacroBoundaryKind::Argument(0));
    assert_eq_expected!(
        "1",
        source_text(&db, projection.boundary_range(&first).unwrap())
    );
    let one = virtual_range(&parsed, "1", 0);
    assert_eq_expected!(vec![one], parsed.occurrence_ranges(&first).unwrap());
    assert!(!parsed.range_is_from_definition(one, &first).unwrap());
    let exact = projection
        .range(one, SourceRangePurpose::Substitutable)
        .unwrap()
        .unwrap();
    assert_eq_expected!("1", source_text(&db, exact));
}

#[test]
fn nested_calls_contribute_to_their_containing_written_argument() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
-define(ADD(A, B), A + B).
f() -> ?ADD(?ID(1), 2)."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let boundaries = parsed.boundaries();
    let outer_argument = boundary(&boundaries, "ADD", MacroBoundaryKind::Argument(0));
    let one = virtual_range(&parsed, "1", 0);
    assert!(
        outer_argument
            .virtual_ranges()
            .iter()
            .any(|range| range.contains_range(one))
    );
    let inner = parsed.immediate_boundary(one).unwrap();
    assert_eq_expected!("ID", inner.expansion().name());
    assert_eq_expected!(MacroBoundaryKind::Argument(0), inner.kind());
    assert_eq_expected!("ADD", inner.outermost().name());
    let written = projection.boundary_range(&outer_argument).unwrap();
    assert_eq_expected!("?ID(1)", source_text(&db, written));
    assert!(
        projection
            .range_origins_are_within_source(one, written)
            .unwrap()
    );
    let plus = virtual_range(&parsed, "+", 0);
    assert!(
        !projection
            .range_origins_are_within_source(plus, written)
            .unwrap()
    );
}

#[test]
fn duplicated_argument_has_separate_occurrences_but_no_substitution() {
    let (db, _, form) = setup(
        r#"-define(DUP(X), X + X).
f() -> ?DUP(a)."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let boundaries = parsed.boundaries();
    let argument = boundary(&boundaries, "DUP", MacroBoundaryKind::Argument(0));
    assert_eq_expected!(2, parsed.occurrence_ranges(&argument).unwrap().len());
    let first = virtual_range(&parsed, "a", 0);
    let exact = projection
        .range(first, SourceRangePurpose::Exact)
        .unwrap()
        .unwrap();
    assert_eq_expected!("a", source_text(&db, exact));
    assert_eq_expected!(
        None,
        projection
            .range(first, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn boundary_index_reuses_the_boundary_for_repeated_argument_occurrences() {
    let (db, _, form) = setup(
        r#"-define(DUP(X), X + X).
f() -> {?DUP(a), ?DUP(b), plain}."#,
    );
    let parsed = parsed(&db, &form);
    let index = parsed.boundary_index();
    let first_a = virtual_range(&parsed, "a", 0);
    let second_a = virtual_range(&parsed, "a", 1);
    let first_b = virtual_range(&parsed, "b", 0);
    let second_b = virtual_range(&parsed, "b", 1);
    let argument_a = index.immediate_boundary(first_a).unwrap();
    let argument_b = index.immediate_boundary(first_b).unwrap();

    assert_eq_expected!(MacroBoundaryKind::Argument(0), argument_a.kind());
    assert_eq_expected!(MacroBoundaryKind::Argument(0), argument_b.kind());
    assert!(std::ptr::eq(
        argument_a,
        index.immediate_boundary(second_a).unwrap()
    ));
    assert!(!std::ptr::eq(argument_a, argument_b));
    assert_eq_expected!(
        vec![first_a, second_a],
        index.occurrence_ranges(argument_a).unwrap()
    );
    assert_eq_expected!(
        vec![first_b, second_b],
        index.occurrence_ranges(argument_b).unwrap()
    );
    let plus = virtual_range(&parsed, "+", 0);
    let call = index.immediate_boundary(plus).unwrap();
    assert_eq_expected!(MacroBoundaryKind::Call, call.kind());
    assert_eq!(
        argument_a.expansion, call.expansion,
        "the call and its argument share an expansion"
    );
    assert!(
        index
            .immediate_boundary(virtual_range(&parsed, "plain", 0))
            .is_none()
    );
}

fn setup_recovered_source(source: &str) -> (Database, FileId, InFile<FormId<ast::Form>>) {
    let (mut db, file, _) = setup("f() -> ok.");
    db.file(file).set_text(&mut db).to(Arc::from(source));
    assert!(!db.parse(file).errors().is_empty());
    let form = InFile::new(
        file,
        db.file_form_list_with_source(file)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    (db, file, form)
}

#[test]
fn substitution_agrees_with_per_run_uniqueness_for_coalesced_and_repeated_sources() {
    for source in [
        "f() -> {one, two, three}.",
        r#"-define(ID(X), X).
f() -> ?ID({one, two}) + three."#,
        r#"-define(DUP(X), X + X).
f() -> ?DUP({one, two})."#,
        r#"-define(MIX(A, B), A + B + A).
f() -> ?MIX({one, two}, three)."#,
    ] {
        let (db, _, form) = setup(source);
        let parsed = parsed(&db, &form);
        let projection = parsed.projection();
        let mut offsets: Vec<_> = parsed
            .syntax()
            .descendants_with_tokens()
            .filter_map(|element| element.into_token())
            .flat_map(|token| [token.text_range().start(), token.text_range().end()])
            .collect();
        offsets.sort_unstable();
        offsets.dedup();
        for (index, &start) in offsets.iter().enumerate() {
            for &end in &offsets[index..] {
                let range = TextRange::new(start, end);
                let per_run = projection
                    .range(range, SourceRangePurpose::Exact)
                    .unwrap()
                    .filter(|_| {
                        parsed.origins(range).all(|(_, token)| {
                            let Some(source) = token.source else {
                                return true;
                            };
                            parsed
                                .origins(parsed.syntax().text_range())
                                .filter_map(|(_, other)| other.source)
                                .filter(|other| other.form == source.form)
                                .filter_map(|other| other.range.intersect(source.range))
                                .filter(|overlap| !overlap.is_empty())
                                .count()
                                == 1
                        })
                    });
                assert_eq!(
                    per_run,
                    projection
                        .range(range, SourceRangePurpose::Substitutable)
                        .unwrap(),
                    "substitution must agree with per-run uniqueness for {source:?} at {range:?}"
                );
            }
        }
    }
}

#[test]
fn empty_written_arguments_preserve_indices_and_boundaries() {
    for (source, name, empty_index, retained_index) in [
        (
            r#"-define(SECOND(A, B), B).
f() -> ?SECOND(, ok)."#,
            "SECOND",
            0,
            1,
        ),
        (
            r#"-define(SECOND(A, B), B).
f() -> ?SECOND(  , ok)."#,
            "SECOND",
            0,
            1,
        ),
        (
            r#"-define(FIRST(A, B), A).
f() -> ?FIRST(ok,)."#,
            "FIRST",
            1,
            0,
        ),
    ] {
        let (db, _, form) = setup_recovered_source(source);
        let parsed = parsed(&db, &form);
        let projection = parsed.projection();
        let boundaries = parsed.boundaries();
        assert_eq_expected!(3, boundaries.len());
        let empty = boundary(&boundaries, name, MacroBoundaryKind::Argument(empty_index));
        assert!(empty.virtual_ranges().is_empty());
        assert!(
            source_text(&db, projection.boundary_range(&empty).unwrap())
                .trim()
                .is_empty()
        );
        let retained = boundary(
            &boundaries,
            name,
            MacroBoundaryKind::Argument(retained_index),
        );
        assert_eq_expected!(
            "ok",
            source_text(&db, projection.boundary_range(&retained).unwrap())
        );
        let ok = virtual_range(&parsed, "ok", 0);
        assert_eq_expected!(vec![ok], parsed.occurrence_ranges(&retained).unwrap());
    }
}

#[test]
fn forwarded_arguments_retain_outer_written_boundaries() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
-define(FORWARD(X), ?ID(X)).
f() -> ?FORWARD(ok)."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let boundaries = parsed.boundaries();
    let outer_argument = boundary(&boundaries, "FORWARD", MacroBoundaryKind::Argument(0));
    let ok = virtual_range(&parsed, "ok", 0);
    assert_eq_expected!(vec![ok], parsed.occurrence_ranges(&outer_argument).unwrap());
    let written = projection.boundary_range(&outer_argument).unwrap();
    assert_eq_expected!("ok", source_text(&db, written));
    assert!(
        projection
            .range_origins_are_within_source(ok, written)
            .unwrap()
    );
    let immediate = parsed.immediate_boundary(ok).unwrap();
    assert_eq_expected!("ID", immediate.expansion().name());
    assert_eq_expected!("FORWARD", immediate.outermost().name());
}

#[test]
fn three_level_forwarding_retains_every_argument_boundary() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
-define(MID(Y), ?ID(Y)).
-define(OUTER(Z), ?MID(Z)).
f() -> ?OUTER(ok)."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let boundaries = parsed.boundaries();
    let ok = virtual_range(&parsed, "ok", 0);
    for (name, written) in [("OUTER", "ok"), ("MID", "Z"), ("ID", "Y")] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(0));
        assert_eq_expected!(vec![ok], parsed.occurrence_ranges(&argument).unwrap());
        assert_eq_expected!(
            written,
            source_text(&db, projection.boundary_range(&argument).unwrap())
        );
    }
    let immediate = parsed.immediate_boundary(ok).unwrap();
    assert_eq_expected!("ID", immediate.expansion().name());
    assert_eq_expected!(MacroBoundaryKind::Argument(0), immediate.kind());
    assert_eq_expected!("OUTER", immediate.outermost().name());
    assert_eq_expected!(
        "ok",
        source_text(
            &db,
            projection
                .range(ok, SourceRangePurpose::Substitutable)
                .unwrap()
                .unwrap()
        )
    );
}

#[test]
fn three_level_forwarding_keeps_reordered_and_unused_arguments_distinct() {
    let (db, _, form) = setup(
        r#"-define(ID(X, Y), X + X).
-define(MID(A, B, C), ?ID(B, A)).
-define(OUTER(X, Y, Z), ?MID(Z, X, Y)).
f() -> ?OUTER(a, b, c)."#,
    );
    let parsed = parsed(&db, &form);
    let boundaries = parsed.boundaries();
    let first = virtual_range(&parsed, "a", 0);
    let second = virtual_range(&parsed, "a", 1);
    for (name, used, unused) in [
        ("OUTER", 0, vec![1, 2]),
        ("MID", 1, vec![0, 2]),
        ("ID", 0, vec![1]),
    ] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(used));
        assert_eq_expected!(
            vec![first, second],
            parsed.occurrence_ranges(&argument).unwrap()
        );
        for index in unused {
            assert!(
                boundary(&boundaries, name, MacroBoundaryKind::Argument(index))
                    .virtual_ranges()
                    .is_empty()
            );
        }
    }
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(first, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn three_level_forwarding_retains_generated_argument_tokens() {
    let (db, _, form) = setup(
        r#"-define(VALUE, ok).
-define(ID(X), X).
-define(MID(Y), ?ID(Y)).
-define(OUTER(Z), ?MID(Z)).
f() -> ?OUTER(?VALUE)."#,
    );
    let parsed = parsed(&db, &form);
    let boundaries = parsed.boundaries();
    let ok = virtual_range(&parsed, "ok", 0);
    let expected_occurrence = virtual_range(&parsed, " ok", 0);
    for name in ["OUTER", "MID", "ID"] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(0));
        assert_eq_expected!(
            vec![expected_occurrence],
            parsed.occurrence_ranges(&argument).unwrap()
        );
    }
    let immediate = parsed.immediate_boundary(ok).unwrap();
    assert_eq_expected!("VALUE", immediate.expansion().name());
    assert_eq_expected!(MacroBoundaryKind::Call, immediate.kind());
    assert_eq_expected!("OUTER", immediate.outermost().name());
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(ok, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn nested_operator_separates_duplicated_argument_occurrences() {
    let (db, _, form) = setup_recovered_source(
        r#"-define(PLUS, +).
-define(DUP(X), X ?PLUS X).
f() -> ?DUP(a)."#,
    );
    let parsed = parsed(&db, &form);
    let boundaries = parsed.boundaries();
    let argument = boundary(&boundaries, "DUP", MacroBoundaryKind::Argument(0));
    let first = virtual_range(&parsed, "a", 0);
    let second = virtual_range(&parsed, "a", 1);
    assert_eq_expected!(
        vec![first, second],
        parsed.occurrence_ranges(&argument).unwrap()
    );
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(first, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn nested_operator_within_written_argument_is_not_a_separator() {
    let (db, _, form) = setup_recovered_source(
        r#"-define(PLUS, +).
-define(ID(X), X).
f() -> ?ID(1 ?PLUS 2)."#,
    );
    let parsed = parsed(&db, &form);
    let boundaries = parsed.boundaries();
    let argument = boundary(&boundaries, "ID", MacroBoundaryKind::Argument(0));
    let expression = TextRange::new(
        virtual_range(&parsed, "1", 0).start(),
        virtual_range(&parsed, "2", 0).end(),
    );
    assert_eq_expected!(
        vec![expression],
        parsed.occurrence_ranges(&argument).unwrap()
    );
}

#[test]
fn stringification_retains_every_enclosing_argument_without_edit_authority() {
    let (db, _, form) = setup(
        r#"-define(STR(X), ??X).
-define(MID(Y), ?STR(Y)).
-define(OUTER(Z), ?MID(Z)).
f() -> ?OUTER(ok)."#,
    );
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let string = virtual_range(&parsed, r#""ok""#, 0);
    let boundaries = parsed.boundaries();
    for name in ["OUTER", "MID", "STR"] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(0));
        assert!(
            argument
                .virtual_ranges()
                .iter()
                .any(|range| range.contains_range(string))
        );
    }
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(string, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn configured_values_retain_every_forwarded_argument_without_edit_authority() {
    let (db, file) = Database::with_single_file(
        r#"//- /app/src/main.erl macros:[{VALUE,configured}]
-define(ID(X), X).
-define(MID(Y), ?ID(Y)).
-define(OUTER(Z), ?MID(Z)).
f() -> ?OUTER(?VALUE)."#,
    );
    let form = last_form(&db, file);
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let value = virtual_range(&parsed, "configured", 0);
    let boundaries = parsed.boundaries();
    for name in ["OUTER", "MID", "ID"] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(0));
        assert!(
            argument
                .virtual_ranges()
                .iter()
                .any(|range| range.contains_range(value))
        );
    }
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(value, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn builtin_line_retains_every_forwarded_argument_without_edit_authority() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
-define(MID(Y), ?ID(Y)).
-define(OUTER(Z), ?MID(Z)).
f() -> ?OUTER(?LINE)."#,
    );
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let value = virtual_range(&parsed, "0", 0);
    let boundaries = parsed.boundaries();
    for name in ["OUTER", "MID", "ID"] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(0));
        assert!(
            argument
                .virtual_ranges()
                .iter()
                .any(|range| range.contains_range(value))
        );
    }
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(value, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn function_builtin_retains_every_forwarded_argument_without_edit_authority() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
-define(MID(Y), ?ID(Y)).
-define(OUTER(Z), ?MID(Z)).
f() -> ?OUTER(?FUNCTION_ARITY)."#,
    );
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let value = virtual_range(&parsed, "0", 0);
    let boundaries = parsed.boundaries();
    for name in ["OUTER", "MID", "ID"] {
        let argument = boundary(&boundaries, name, MacroBoundaryKind::Argument(0));
        assert!(
            argument
                .virtual_ranges()
                .iter()
                .any(|range| range.contains_range(value))
        );
    }
    assert_eq_expected!(
        None,
        parsed
            .projection()
            .range(value, SourceRangePurpose::Substitutable)
            .unwrap()
    );
}

#[test]
fn mixed_and_partial_ranges_are_not_exact() {
    let (db, _, form) = setup(
        r#"-define(TWO, 2).
f() -> 1 + ?TWO."#,
    );
    let parsed = parsed(&db, &form);
    let projection = parsed.projection();
    let whole = TextRange::new(
        virtual_range(&parsed, "1", 0).start(),
        virtual_range(&parsed, "2", 0).end(),
    );
    assert_eq_expected!(
        None,
        projection.range(whole, SourceRangePurpose::Exact).unwrap()
    );
    let display = projection
        .range(whole, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!("?TWO", source_text(&db, display));
    let arrow = virtual_range(&parsed, "->", 0);
    let partial = TextRange::at(arrow.start(), TextSize::from(1));
    assert_eq_expected!(
        None,
        projection
            .range(partial, SourceRangePurpose::Exact)
            .unwrap()
    );
    assert!(
        projection
            .range(arrow, SourceRangePurpose::Substitutable)
            .unwrap()
            .is_some(),
        "the complete direct token is substitutable"
    );
}

#[test]
fn deleted_source_direct_parser_reports_missing_source() {
    let (mut db, file, form) = setup("f() -> ok.");
    db.file(file).set_contents(&mut db, None);
    assert!(matches!(
        form.parsed_expanded_form(&db),
        Err(ExpansionError::MissingSource(missing)) if missing == file
    ));
}

#[test]
fn parsed_storage_drops_token_arena_and_coalesces_equal_offset_mappings() {
    let (db, file, events) = observed_fixture("f() -> {one, two, three}.");
    let form = InFile::new(
        file,
        db.file_form_list_with_source(file)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    let parsed = form.parsed_expanded_form(&db).unwrap();
    assert!(
        !events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("form_expansion")),
        "parsing should leave the token query undemanded"
    );
    form.expanded_form(&db).unwrap();
    assert!(
        events
            .lock()
            .unwrap()
            .iter()
            .any(|key| key.contains("form_expansion"))
    );
    assert_eq_expected!(1, parsed.data.runs.len());
    assert_eq_expected!(1, parsed.data.sources.len());
    assert_eq_expected!(1, parsed.data.origins.len());
    let two = virtual_range(&parsed, "two", 0);
    let projection = parsed.projection();
    assert_eq_expected!(
        "two",
        source_text(
            &db,
            projection
                .range(two, SourceRangePurpose::Substitutable)
                .unwrap()
                .unwrap()
        )
    );
    let partial = TextRange::at(two.start(), TextSize::from(1));
    assert_eq_expected!(
        None,
        projection
            .range(partial, SourceRangePurpose::Exact)
            .unwrap()
    );
    assert_eq_expected!(
        "two",
        source_text(
            &db,
            projection
                .range(partial, SourceRangePurpose::Display)
                .unwrap()
                .unwrap()
        )
    );
    let end = TextRange::empty(parsed.syntax().text_range().end());
    assert_eq_expected!(
        ".",
        source_text(
            &db,
            projection
                .range(end, SourceRangePurpose::Display)
                .unwrap()
                .unwrap()
        )
    );
    assert_eq_expected!(
        None,
        projection.range(end, SourceRangePurpose::Exact).unwrap()
    );
}

#[test]
fn direct_forms_parse_without_boundaries() {
    let (db, _, form) = setup("f() -> ok.");
    let parsed = parsed(&db, &form);
    assert!(parsed.boundaries().is_empty());
    let ok = virtual_range(&parsed, "ok", 0);
    assert!(parsed.immediate_boundary(ok).is_none());
    let substitutable = parsed
        .projection()
        .range(ok, SourceRangePurpose::Substitutable)
        .unwrap()
        .unwrap();
    assert_eq_expected!("ok", source_text(&db, substitutable));
}

#[test]
fn expanded_dynamic_pattern_marker_is_not_stringification() {
    let (db, _, form) = setup("-define(DYN, :?).\nf(_ = ?DYN) -> ok.");
    let parsed = parsed(&db, &form);
    assert!(
        parsed
            .syntax()
            .descendants()
            .any(|node| node.kind() == SyntaxKind::DYN_PATTERN_MARKER)
    );
    assert_eq_expected!(1, parsed.function_clauses().unwrap().count());
}

#[test]
fn expanded_syntax_errors_are_explicit() {
    let (db, _, form) = setup(
        r#"-define(CLAUSE, a -> b).
f() -> ?CLAUSE."#,
    );
    assert!(matches!(
        form.expanded_form(&db).unwrap().parse(),
        Err(ExpansionError::ExpandedSyntax)
    ));
}

#[test]
fn range_projects_current_sources_after_an_edit() {
    let (mut db, file, form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(ok)."#,
    );
    let argument = |db: &Database, text, purpose| {
        let parsed = parsed(db, &form);
        parsed
            .projection()
            .range(virtual_range(&parsed, text, 0), purpose)
            .unwrap()
            .unwrap()
    };
    let before = argument(&db, "ok", SourceRangePurpose::Exact);
    assert_eq_expected!("ok", source_text(&db, before));
    db.file(file).set_text(&mut db).to(Arc::from(
        r#"% Move the physical form without changing its ordinal.
-define(ID(X), X).
f() -> ?ID(no)."#,
    ));
    for purpose in [
        SourceRangePurpose::Display,
        SourceRangePurpose::Exact,
        SourceRangePurpose::Substitutable,
    ] {
        let after = argument(&db, "no", purpose);
        assert_eq_expected!("no", source_text(&db, after));
        assert!(after.range.start() > before.range.start());
    }
}

#[test]
fn range_origin_containment_uses_the_current_written_call() {
    let (mut db, file, form) = setup(
        r#"-define(SUM, 1 + 2).
f() -> ?SUM."#,
    );
    let written_call = |db: &Database, last| {
        let parsed = parsed(db, &form);
        let projection = parsed.projection();
        let plus = virtual_range(&parsed, "+", 0);
        let call = parsed.immediate_boundary(plus).unwrap();
        let written = projection.boundary_range(&call).unwrap();
        let expanded = TextRange::new(
            virtual_range(&parsed, "1", 0).start(),
            virtual_range(&parsed, last, 0).end(),
        );
        assert!(
            projection
                .range_origins_are_within_source(expanded, written)
                .unwrap()
        );
        written
    };
    let before = written_call(&db, "2");
    db.file(file).set_text(&mut db).to(Arc::from(
        r#"-define(SUM, 1 + 300).
f() -> ?SUM."#,
    ));
    let after = written_call(&db, "300");
    assert!(after.range.start() > before.range.start());
}

#[test]
fn foreign_boundaries_are_rejected_before_and_after_an_edit() {
    let (mut db, file, form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(ok)."#,
    );
    let parsed = parsed(&db, &form);
    let (other_db, _, other_form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(ok)."#,
    );
    let other = self::parsed(&other_db, &other_form);
    let foreign = other.boundaries().into_iter().next().unwrap();
    assert!(matches!(
        parsed.occurrence_ranges(&foreign),
        Err(ExpansionError::ForeignExpansion)
    ));
    assert!(matches!(
        parsed.projection().boundary_range(&foreign),
        Err(ExpansionError::ForeignExpansion)
    ));
    db.file(file).set_text(&mut db).to(Arc::from(
        r#"-define(ID(X), X).
f() -> ?ID(no)."#,
    ));
    let current = self::parsed(&db, &form);
    assert!(matches!(
        current.projection().boundary_range(&foreign),
        Err(ExpansionError::ForeignExpansion)
    ));
    let boundary = current.boundaries().into_iter().next().unwrap();
    let written = current.projection().boundary_range(&boundary).unwrap();
    assert_eq_expected!("?ID(no)", source_text(&db, written));
}
