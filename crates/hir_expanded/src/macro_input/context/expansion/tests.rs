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
use elp_base_db::eetf::Atom;
use elp_base_db::eetf::FixInteger;
use elp_base_db::eetf::Tuple;
use elp_base_db::fixture::WithFixture;
use elp_erlang_service::Format;
use elp_erlang_service::ParseRequest;
use elp_syntax::unescape;
use salsa::Setter;

use super::*;

pub(super) fn setup(source: &str) -> (Database, FileId, InFile<FormId<ast::Form>>) {
    let (db, file) = Database::with_single_file(&format!("//- /app/src/main.erl\n{source}"));
    let form = last_form(&db, file);
    (db, file, form)
}

pub(super) fn last_form(db: &Database, file: FileId) -> InFile<FormId<ast::Form>> {
    InFile::new(
        file,
        db.file_form_list_with_source(file)
            .1
            .forms()
            .last()
            .unwrap(),
    )
}

fn significant<'form>(form: &'form ExpandedForm<'_>) -> Vec<&'form str> {
    form.tokens()
        .filter(|token| !token.kind().is_trivia())
        .map(ExpandedTokenId::text)
        .collect()
}

#[test]
fn parsed_expansion_contains_no_macro_nodes() {
    let (db, _, form) = setup(
        r#"-module(main).
-define(CALL(), erlang:garbage_collect()).
-define(SPELL(X), ??X).
f() -> {?CALL(), ?FUNCTION_NAME, ?FUNCTION_ARITY, ?SPELL(?NOT_EXPANDED), "?", '?', $?}."#,
    );
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let syntax = parsed.syntax();
    assert!(!syntax.descendants().any(|node| {
        ast::MacroCallExpr::can_cast(node.kind()) || ast::MacroString::can_cast(node.kind())
    }));
    let text = syntax.text().to_string();
    assert!(text.contains(r#""? NOT_EXPANDED""#), "{text}");
}

#[test]
fn lowers_all_clauses_from_one_expanded_form_with_projected_ranges() {
    let (db, file, form) = setup(
        r#"-module(main).
-define(CLAUSES, f(first) -> garbage_collect(); f(second) -> erlang:garbage_collect()).
?CLAUSES."#,
    );
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let clauses: Vec<_> = parsed.function_clauses().unwrap().collect();
    assert_eq_expected!(2, clauses.len());
    let written = db.file(file).text(&db);
    for (ordinal, clause) in clauses.iter().enumerate() {
        let function = clause.body();
        assert_eq_expected!(
            hir::BodyOrigin::ExpandedClause {
                form,
                ordinal: hir::ExpandedClauseOrdinal::new(ordinal),
            },
            function.body.origin
        );
        let call = function.clause.exprs[0];
        let hir::Expr::Call { target, .. } = &function.body[call] else {
            panic!("expected a lowered HIR call");
        };
        assert_eq_expected!(
            Some(SmolStr::new("erlang:garbage_collect/0")),
            target.label(0, &function.body)
        );
        let display = clause
            .project_expr(call, None, SourceRangePurpose::Display)
            .unwrap()
            .unwrap();
        assert_eq_expected!(file, display.file_id);
        assert_eq_expected!("?CLAUSES", &written[display.range]);
        assert_eq_expected!(
            None,
            clause
                .project_expr(call, None, SourceRangePurpose::Substitutable)
                .unwrap()
        );
    }
}

#[test]
fn lowers_a_written_call_with_a_substitutable_projected_range() {
    let (db, file, form) = setup("-module(main).\nf() -> erlang:garbage_collect().");
    let parsed = form.parsed_expanded_form(&db).unwrap();
    let clause = parsed.function_clauses().unwrap().next().unwrap();
    let call = clause.body().clause.exprs[0];
    let range = clause
        .project_expr(call, None, SourceRangePurpose::Substitutable)
        .unwrap()
        .unwrap();
    assert_eq_expected!(file, range.file_id);
    assert_eq_expected!(
        "erlang:garbage_collect()",
        &db.file(file).text(&db)[range.range]
    );
}

#[test]
fn lowers_a_clause_after_a_cyclic_include() {
    let (db, fixture) = Database::with_fixture(
        r#"
        //- /app/src/main.erl
        -module(main).
        -include("a.hrl").
        f() -> ?CALL().
        //- /app/src/a.hrl
        -include("b.hrl").
        -define(CALL(), imported()).
        //- /app/src/b.hrl
        -include("a.hrl").
        -import(other, [imported/0]).
        "#,
    );
    let parsed = last_form(&db, fixture.file_id())
        .parsed_expanded_form(&db)
        .unwrap();
    let clause = parsed.function_clauses().unwrap().next().unwrap();
    let function = clause.body();
    let hir::Expr::Call { target, .. } = &function.body[function.clause.exprs[0]] else {
        panic!("expected a lowered HIR call");
    };
    assert_eq_expected!(
        Some(SmolStr::new("other:imported/0")),
        target.label(0, &function.body)
    );
}

#[test]
fn rejects_expanding_a_definition_as_a_form() {
    let (db, _, form) = setup("-define(M, ok).");
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::MacroDefinition)
    ));
}

#[test]
fn expands_object_function_and_zero_arity_definitions() {
    let (db, _, form) = setup(
        r#"-define(A, ok).
-define(F(X), {X, ?A}).
-define(Z(), zero).
f() -> ?F(?Z())."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "{", "zero", ",", "ok", "}", "."],
        significant(&expanded)
    );
    assert_eq_expected!(
        vec!["F", "Z", "A"],
        expanded
            .expansions()
            .map(ExpansionId::name)
            .collect::<Vec<_>>()
    );
}

#[test]
fn nested_same_macro_arguments_do_not_create_false_recursion() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(?ID(ok))."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(vec!["f", "(", ")", "->", "ok", "."], significant(&expanded));
    assert_eq_expected!(2, expanded.expansions().count());
}

#[test]
fn copied_arguments_that_recreate_the_invocation_are_circular() {
    let (db, _, form) = setup(
        r#"-define(V(X), X(X) + 1).
f() -> ?V(?V)."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::CircularExpansion { .. })
    ));
}

#[test]
fn repeated_invocations_can_take_new_arguments_from_the_suffix() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(?ID)(?ID)(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(vec!["f", "(", ")", "->", "ok", "."], significant(&expanded));
    assert_eq_expected!(3, expanded.expansions().count());
}

#[test]
fn function_replacement_consumes_following_stream_but_object_replacement_is_isolated() {
    let (db, _, form) = setup(
        r#"-define(APPLY(), ?F).
-define(F(X), X).
f() -> ?APPLY()(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(vec!["f", "(", ")", "->", "ok", "."], significant(&expanded));
    let (db, _, form) = setup(
        r#"-define(ALIAS, ?F).
-define(F(X), X).
f() -> ?ALIAS(ok)."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::Context(
            MacroContextError::Unresolved { .. }
        ))
    ));
}

#[test]
fn object_call_target_keeps_its_written_suffix() {
    let (db, _, form) = setup(
        r#"-define(TARGET, target).
f() -> ?TARGET(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "target", "(", "ok", ")", "."],
        significant(&expanded)
    );
    assert_eq_expected!(None, expanded.expansions().next().unwrap().arity());
}

#[test]
fn balanced_blocks_and_nested_calls_are_raw_arguments() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(case ok of ok -> {one, two} end)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert!(expanded.text().contains("case ok of ok -> {one, two} end"));
    assert_eq_expected!(1, expanded.expansions().count());
}

#[test]
fn circular_expansion_wrong_arity_and_missing_definition_are_explicit() {
    let (db, _, form) = setup(
        r#"-define(A, ?B).
-define(B, ?A).
f() -> ?A."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::CircularExpansion { .. })
    ));
    let (db, _, form) = setup(
        r#"-define(F(X), X).
f() -> ?F()."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::Context(
            MacroContextError::WrongArity { .. }
        ))
    ));
    let (db, _, form) = setup("f() -> ?MISSING.");
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::Context(
            MacroContextError::Unresolved { .. }
        ))
    ));
}

#[test]
fn expansion_work_budget_returns_no_partial_success() {
    let definitions: String = (0..20)
        .map(|n| format!("-define(M{n}, {{?M{next},?M{next}}}).\n", next = n + 1))
        .collect();
    let (db, _, form) = setup(&format!("{definitions}-define(M20, ok).\nf() -> ?M0."));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionLimit)
    ));
}

#[test]
fn expands_many_mixed_shallow_macro_calls_in_one_form() {
    let rows = 4096;
    let calls = std::iter::repeat_n("?LINE,?VALUE,?APPLY()(item),?FUNCTION_NAME", rows)
        .collect::<Vec<_>>()
        .join(",");
    let (db, _, form) = setup(&format!(
        "-define(VALUE, ok).\n-define(APPLY(), ?ID).\n-define(ID(X), X).\nf() -> [{calls}]."
    ));
    let expanded = form.expanded_form(&db).unwrap();
    let values: Vec<_> = expanded
        .tokens()
        .filter(|token| matches!(token.kind(), SyntaxKind::ATOM | SyntaxKind::INTEGER))
        .skip(1)
        .map(ExpandedTokenId::text)
        .collect();
    let expected_values: Vec<_> = std::iter::repeat_n(["0", "ok", "item", "f"], rows)
        .flatten()
        .collect();
    assert_eq_expected!(expected_values, values);
    assert_eq_expected!(rows * 5, expanded.expansions().count());
}

#[test]
fn expansion_byte_budget_counts_large_copies() {
    let literal = "a".repeat(128 * 1024);
    let calls = std::iter::repeat_n("?A", 129).collect::<Vec<_>>().join(",");
    let (db, _, form) = setup(&format!("-define(A, \"{literal}\").\nf() -> [{calls}]."));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionLimit)
    ));
}

#[test]
fn expansion_work_budget_covers_argument_copies() {
    let literal = "a".repeat(128 * 1024);
    let copies = std::iter::repeat_n("X", 129).collect::<Vec<_>>().join(",");
    let (db, _, form) = setup(&format!(
        "-define(A(X), [{copies}]).\nf() -> ?A(\"{literal}\")."
    ));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionLimit)
    ));
}

#[test]
fn expansion_work_budget_covers_growing_argument_memberships() {
    let (db, _, form) = setup(
        r#"-define(A(X, Y), Y(Y, X)).
-define(B(X, Y), Y(Y, X)).
f() -> ?A(?A, ?B)."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionLimit)
    ));
}

#[test]
fn expansion_work_budget_covers_stringification() {
    let literal = "a".repeat(128 * 1024);
    let copies = std::iter::repeat_n("??X", 129)
        .collect::<Vec<_>>()
        .join(",");
    let (db, _, form) = setup(&format!(
        "-define(S(X), [{copies}]).\nf() -> ?S(\"{literal}\")."
    ));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionLimit)
    ));
}

#[test]
fn expansion_nesting_limit_is_independent_of_work_budget() {
    let definitions: String = (0..128)
        .map(|n| format!("-define(M{n}, ?M{}).\n", n + 1))
        .collect();
    let (db, _, form) = setup(&format!("{definitions}-define(M128, ok).\nf() -> ?M0."));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionDepthLimit)
    ));
}

#[test]
fn definition_and_argument_origins_have_separate_display_and_edit_correspondence() {
    let (db, _, form) = setup(
        r#"-define(DUP(X), {X,X}).
f() -> ?DUP(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let projection = expanded.projection();
    let definition = expanded.tokens().find(|token| token.text() == "{").unwrap();
    assert!(matches!(
        definition.origin(),
        ExpandedTokenOrigin::Definition { .. }
    ));
    assert!(
        projection
            .physical_token_source(definition)
            .unwrap()
            .is_some()
    );
    assert_eq_expected!(
        None,
        projection
            .token_range(definition, SourceRangePurpose::Exact)
            .unwrap()
    );
    assert_eq_expected!(
        None,
        projection
            .token_range(definition, SourceRangePurpose::Substitutable)
            .unwrap()
    );
    let argument = expanded
        .tokens()
        .find(|token| token.text() == "ok")
        .unwrap();
    assert!(matches!(
        argument.origin(),
        ExpandedTokenOrigin::Argument { .. }
    ));
    let exact = projection
        .token_range(argument, SourceRangePurpose::Exact)
        .unwrap()
        .unwrap();
    assert_eq_expected!("ok", &db.file(exact.file_id).text(&db)[exact.range]);
    assert_eq_expected!(
        None,
        projection
            .token_range(argument, SourceRangePurpose::Substitutable)
            .unwrap()
    );
    let display = projection
        .token_range(definition, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!(
        "?DUP(ok)",
        &db.file(display.file_id).text(&db)[display.range]
    );
}

#[test]
fn complete_argument_memberships_are_interned_without_conflating_mixed_inputs() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
-define(MID(A, B), ?ID({A, B})).
-define(OUTER(X, Y), ?MID(X, Y)).
f() -> ?OUTER(a, b)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    for (text, argument) in [("a", 0), ("b", 1)] {
        let token = expanded
            .tokens()
            .find(|token| token.text() == text)
            .unwrap();
        assert_eq_expected!(
            vec![("OUTER", argument), ("MID", argument), ("ID", 0)],
            token
                .argument_origins()
                .map(|(expansion, argument)| (expansion.name(), argument))
                .collect::<Vec<_>>()
        );
    }
    assert_eq_expected!(4, std::mem::size_of::<MembershipId>());
    let (db, _, form) = setup(
        r#"-define(DUP(X), {X, X}).
f() -> ?DUP(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let ids: Vec<_> = expanded
        .data
        .tokens
        .iter()
        .filter(|token| token.text == "ok")
        .map(|token| token.membership)
        .collect();
    assert_eq!(
        ids[0], ids[1],
        "duplicated tokens share the complete membership table entry"
    );
    assert_eq_expected!(2, expanded.data.provenance.memberships.len());
}

#[test]
fn unique_written_argument_and_direct_token_have_current_physical_ranges() {
    let (db, _, form) = setup(
        r#"-define(ID(X), X).
f() -> ?ID(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let projection = expanded.projection();
    for expected_spelling in ["f", "ok"] {
        let token = expanded
            .tokens()
            .find(|token| token.text() == expected_spelling)
            .unwrap();
        let range = projection
            .token_range(token, SourceRangePurpose::Substitutable)
            .unwrap()
            .unwrap();
        assert_eq_expected!(
            expected_spelling,
            &db.file(range.file_id).text(&db)[range.range]
        );
    }
}

#[test]
fn provenance_is_occurrence_local_and_foreign_handles_are_rejected() {
    let (db, _, form) = setup(
        r#"-define(A, ok).
f() -> ?A."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let (other_db, _, other_form) = setup(
        r#"-define(A, ok).
f() -> ?A."#,
    );
    let other = other_form.expanded_form(&other_db).unwrap();
    let projection = expanded.projection();
    assert!(matches!(
        projection.physical_token_source(other.tokens().next().unwrap()),
        Err(ExpansionError::ForeignExpansion)
    ));
    assert!(matches!(
        projection.expansion_range(other.expansions().next().unwrap()),
        Err(ExpansionError::ForeignExpansion)
    ));
}

#[test]
fn repeated_queries_reuse_expansion_storage_and_changed_source_invalidates_projection() {
    let (mut db, file_id, form) = setup(
        r#"-define(A, one).
f() -> ?A."#,
    );
    let first = form.expanded_form(&db).unwrap();
    let second = form.expanded_form(&db).unwrap();
    assert!(std::ptr::eq(first.data, second.data));
    assert!(first.text().contains("one"));
    db.file(file_id).set_text(&mut db).to(Arc::from(
        r#"-define(A, two).
f() -> ?A."#,
    ));
    let current = InFile::new(
        file_id,
        db.file_form_list_with_source(file_id)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    assert!(current.expanded_form(&db).unwrap().text().contains("two"));
}

#[test]
fn lexical_boundaries_do_not_merge_emitted_tokens() {
    let (db, _, form) = setup(
        r#"-define(A, alpha).
f() -> [?A,?A]."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "[", "alpha", ",", "alpha", "]", "."],
        significant(&expanded)
    );
    let reparsed = elp_syntax::SourceFile::parse_text(&expanded.text());
    assert!(reparsed.errors().is_empty());
}

#[test]
fn source_order_redefinition_and_undef_select_the_same_context_contract() {
    let (db, _, form) = setup(
        r#"-define(A, one).
-undef(A).
-define(A, two).
f() -> ?A."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "two", "."],
        significant(&expanded)
    );
}

#[test]
fn configured_flags_expand_and_follow_context_changes() {
    let (mut db, file) = Database::with_single_file(
        r#"//- /app/src/main.erl macros:[FLAG]
f() -> ?FLAG."#,
    );
    let form = last_form(&db, file);
    let app = db.file_app(file).unwrap();
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "true", "."],
        significant(&expanded)
    );
    let flag = expanded
        .tokens()
        .find(|token| token.text() == "true")
        .unwrap();
    assert!(matches!(
        flag.origin(),
        ExpandedTokenOrigin::ConfiguredFlag { .. }
    ));
    assert_eq_expected!(
        None,
        expanded
            .projection()
            .token_range(flag, SourceRangePurpose::Substitutable)
            .unwrap()
    );
    app.set_macros(&mut db).to(Arc::from([Tuple::from(vec![
        Atom::from("FLAG").into(),
        Atom::from("configured_value").into(),
    ])
    .into()]));
    let current = form
        .expanded_form(&db)
        .expect("implemented configured value must expand");
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "configured_value", "."],
        significant(&current)
    );
}

#[test]
fn skipped_stringification_tokens_never_become_a_successful_unexpanded_stream() {
    let (db, _, form) = setup("f() -> ??X.");
    assert!(form.expanded_form(&db).is_err());
}

#[test]
fn missing_source_and_include_context_do_not_publish_empty_success() {
    let (mut db, file, form) = setup("f() -> ok.");
    db.file(file).set_contents(&mut db, None);
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::MissingSource(_))
    ));
    let (db, _, form) = setup(
        r#"-include("missing.hrl").
f() -> ok."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::Context(
            MacroContextError::IncludeResolution
        ))
    ));
}

#[test]
fn expands_macros_from_guarded_nested_includes() {
    let (mut db, fixture) = Database::with_fixture(
        r#"
        //- /app/src/main.erl app:app buck_target:cell//app:lib deps:logging
        -module(main).
        -include_lib("logging/include/log.hrl").
        f() -> ?LOG().
        //- /logging/include/log.hrl app:logging buck_target:cell//logging:lib
        -ifndef(LOG_HRL).
        -define(LOG_HRL, true).
        -include("location.hrl").
        -define(LOG(), ?LOCATION).
        -else.
        -include("unreachable.hrl").
        -endif.
        //- /logging/include/location.hrl app:logging buck_target:cell//logging:lib
        -define(LOCATION, 42).
        "#,
    );
    let [module, _, header] = fixture.files[..] else {
        panic!("expected the module and two headers");
    };
    let form = InFile::new(
        module,
        db.file_form_list_with_source(module)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(vec!["f", "(", ")", "->", "42", "."], significant(&expanded));

    let literal = expanded
        .tokens()
        .find(|token| token.text() == "42")
        .unwrap();
    let projection = expanded.projection();
    let origin = projection.physical_token_source(literal).unwrap().unwrap();
    assert_eq_expected!(header, origin.file_id);
    assert_eq_expected!("42", &db.file(header).text(&db)[origin.range]);
    let display = projection
        .token_range(literal, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!(module, display.file_id);
    assert_eq_expected!("?LOG()", &db.file(module).text(&db)[display.range]);

    assert!(
        form.parsed_expanded_form(&db)
            .unwrap()
            .syntax()
            .text()
            .to_string()
            .contains("42")
    );
    db.file(header).set_contents(
        &mut db,
        Some((
            Arc::from("% Move the definition as well.\n-define(LOCATION, 7).\n"),
            elp_base_db::LineEndings::Unix,
        )),
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(vec!["f", "(", ")", "->", "7", "."], significant(&expanded));
    let literal = expanded.tokens().find(|token| token.text() == "7").unwrap();
    let current_origin = expanded
        .projection()
        .physical_token_source(literal)
        .unwrap()
        .unwrap();
    assert_eq_expected!(header, current_origin.file_id);
    assert!(current_origin.range.start() > origin.range.start());
    assert_eq_expected!("7", &db.file(header).text(&db)[current_origin.range]);
    let parsed = form.parsed_expanded_form(&db).unwrap();
    assert!(parsed.syntax().text().to_string().contains('7'));
}

#[test]
fn header_conditions_use_incoming_bindings_and_publish_removals() {
    // Erlang EPP selects two and removes the caller's FLAG after this include.
    let (db, fixture) = Database::with_fixture(
        r#"
        //- /app/src/main.erl
        -module(main).
        -define(LEVEL, 2).
        -define(FLAG, true).
        -include("settings.hrl").
        -if(?PICK =:= wrong).
        f() -> wrong_if_branch.
        -elif(defined(FLAG)).
        f() -> flag_leaked.
        -else.
        f() -> ?PICK.
        -endif.
        //- /app/src/settings.hrl
        -undef(FLAG).
        -if(?LEVEL =:= 2 andalso ?MODULE =:= main).
        -define(PICK, two).
        -elif(?UNDEFINED).
        -define(PICK, wrong).
        -endif.
        "#,
    );
    let file = fixture.file_id();
    let (_, map) = db.file_form_list_with_source(file);
    let forms: Vec<_> = map.forms().collect();
    for index in [5, 7] {
        assert!(matches!(
            InFile::new(file, forms[index]).expanded_form(&db),
            Err(ExpansionError::Context(MacroContextError::InactiveForm))
        ));
    }
    let expanded = InFile::new(file, forms[9]).expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "two", "."],
        significant(&expanded)
    );

    let context = file_macro_contexts(&db, file).unwrap();
    let (include_id, _) = context.form_list.includes().next().unwrap();
    let environment = context.analysis.include_env(include_id).unwrap();
    assert_eq_expected!(Some(Name::resolve("main")), environment.module_name);
    let flag = MacroName::new(Name::resolve("FLAG"), None);
    assert!(environment.externally_defined.contains(&flag));
    let header = db.file_preprocessor_analysis(fixture.files[1], environment.clone());
    assert!(!header.final_state.as_ref().unwrap().defined.contains(&flag));
}

#[test]
fn direct_stream_preserves_trivia_after_its_final_dot() {
    let (db, _, form) = setup("f() -> ok.");
    let input = form_macro_input(&db, form.file_id, form.value).unwrap();
    let expected: String = input.tokens.iter().map(MacroToken::text).collect();
    assert_eq_expected!(expected, form.expanded_form(&db).unwrap().text());
}

#[test]
fn stringification_matches_reference_token_spellings() {
    for (argument, expected) in [
        (r#""""#, r#""\"\"""#),
        ("  foo  (  1 , 2  )  ", r#""foo ( 1 , 2 )""#),
        ("'undefined'", r#""undefined""#),
        ("'and'", r#""'and'""#),
        (r#""line\n\"\\tail""#, r#""\"line\\n\\\"\\\\tail\"""#),
        ("{alpha,[beta,gamma]}", r#""{ alpha , [ beta , gamma ] }""#),
        ("16#ff + 1_000 + 1.20", r#""255 + 1000 + 1.2""#),
        (r"$\n", r#""$\\n""#),
        (
            r#"{'東京',"東京"}"#,
            r#""{ '\\x{6771}\\x{4EAC}' , \"東京\" }""#,
        ),
    ] {
        let (db, _, form) = setup(&format!(
            r#"-define(S(X), ??X).
f() -> ?S({argument})."#
        ));
        let expanded = form
            .expanded_form(&db)
            .expect("valid stringification should expand");
        let string = expanded
            .tokens()
            .find(|token| token.kind() == SyntaxKind::STRING)
            .unwrap();
        assert_eq_expected!(expected, string.text());
        assert!(
            expanded.parse().is_ok(),
            "stringification must produce valid Erlang syntax"
        );
    }
}

#[test]
fn stringification_matches_otp29_epp_literals() {
    let (db, _, form) = setup(
        r#"-define(S(X), ??X).
f() -> {
    ?S({'maybe','else',maybe true else _ -> false end}),
    ?S({"\f\017", '\f\017', $\f, $\017, $\s, $東}),
    ?S(16#100000000000000000000000000000000),
    ?S({16#f.8#e1, 10#1.23#e1, 3#1.1, 2#0.0001#e-2}),
    ?S({1.0e3, 1.23e3, 1.234e-4, 1.0e-4, 9_007_199_254_740_992.0, 1_000_000_000_000_000.25}),
    ?S({\~s/foo/, \~S/foo/, \~b"hi", \~"hi"}),
    ?S("""
        a \n
        """)
}."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let strings: Vec<_> = expanded
        .tokens()
        .filter(|token| token.kind() == SyntaxKind::STRING)
        .map(ExpandedTokenId::text)
        .collect();
    // Captured from the service's `elp_epp:scan_file/4` on OTP 29.
    assert_eq_expected!(
        vec![
            r#""{ 'maybe' , 'else' , maybe true else _ -> false end }""#,
            r#""{ \"\\f\\017\" , '\\f\\017' , $\\f , $\\017 , $\\s , $東 }""#,
            r#""340282366920938463463374607431768211456""#,
            r#""{ 248.0 , 12.3 , 1.3333333333333333 , 0.015625 }""#,
            r#""{ 1.0e3 , 1230.0 , 1.234e-4 , 0.0001 , 9.007199254740992e15 , 1000000000000000.2 }""#,
            r#""{ s \"foo\" [] , 'S' \"foo\" [] , b \"hi\" [] , '' \"hi\" [] }""#,
            r#""\"a \\\\n\"""#,
        ],
        strings
    );
    assert!(expanded.parse().is_ok());
}

#[test]
fn stringification_preserves_raw_and_forwarded_arguments() {
    for (definitions, call, expected) in [
        ("-define(S(X), ??X).", "?S(?MISSING)", r#""? MISSING""#),
        (
            r#"-define(S(X), ??X).
-define(F(X), ?S(X))."#,
            "?F(SimpleVar)",
            r#""SimpleVar""#,
        ),
    ] {
        let (db, _, form) = setup(&format!(
            r#"{definitions}
f(SimpleVar) -> {call}."#
        ));
        let expanded = form
            .expanded_form(&db)
            .expect("raw arguments should stringify before expansion");
        let string = expanded
            .tokens()
            .find(|token| token.kind() == SyntaxKind::STRING)
            .unwrap();
        assert_eq_expected!(expected, string.text());
    }
    let (db, _, form) = setup(
        r#"-define(S(X), ??Y).
f() -> ?S(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(vec!["f", "(", ")", "->", "Y", "."], significant(&expanded));
}

#[test]
fn stringified_segments_are_generated_and_bound_to_current_source() {
    let source = r#"-define(S(X), ??X).
f() -> ?S({alpha,[beta,gamma]})."#;
    let (mut db, file, form) = setup(source);
    let expanded = form.expanded_form(&db).unwrap();
    let string = expanded
        .tokens()
        .find(|token| token.kind() == SyntaxKind::STRING)
        .unwrap();
    let projection = expanded.projection();
    let segments = projection.physical_token_sources(string).unwrap();
    let spellings: Vec<_> = segments
        .iter()
        .map(|segment| &source[segment.range])
        .collect();
    assert_eq_expected!(
        vec!["{", "alpha", ",", "[", "beta", ",", "gamma", "]", "}"],
        spellings
    );
    assert!(projection.physical_token_source(string).unwrap().is_none());
    assert!(
        projection
            .token_range(string, SourceRangePurpose::Exact)
            .unwrap()
            .is_none()
    );
    assert!(
        projection
            .token_range(string, SourceRangePurpose::Substitutable)
            .unwrap()
            .is_none()
    );
    let display = projection
        .token_range(string, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!("?S({alpha,[beta,gamma]})", &source[display.range]);
    let parsed = expanded.parse().unwrap();
    let virtual_string = parsed
        .syntax()
        .descendants_with_tokens()
        .filter_map(|element| element.into_token())
        .find(|token| token.kind() == SyntaxKind::STRING)
        .unwrap()
        .text_range();
    let parsed_projection = parsed.projection();
    assert!(
        parsed_projection
            .range(virtual_string, SourceRangePurpose::Exact)
            .unwrap()
            .is_none()
    );
    assert!(
        parsed_projection
            .range(virtual_string, SourceRangePurpose::Substitutable)
            .unwrap()
            .is_none()
    );
    let (other_db, _, other_form) = setup(source);
    let other = other_form.expanded_form(&other_db).unwrap();
    assert!(matches!(
        projection.physical_token_sources(other.tokens().next().unwrap()),
        Err(ExpansionError::ForeignExpansion)
    ));
    db.file(file).set_text(&mut db).to(Arc::from(
        r#"-define(S(X), ??X).
f() -> ?S(changed)."#,
    ));
    let expanded = form.expanded_form(&db).unwrap();
    let string = expanded
        .tokens()
        .find(|token| token.kind() == SyntaxKind::STRING)
        .unwrap();
    let origin = expanded
        .projection()
        .physical_token_sources(string)
        .unwrap();
    assert_eq_expected!(1, origin.len());
    assert_eq_expected!("changed", &db.file(file).text(&db)[origin[0].range]);
}

#[test]
fn unimplemented_contextual_capabilities_remain_explicit() {
    let (db, _, form) = setup("f() -> ?LINE.");
    let expanded = form.expanded_form(&db).unwrap();
    let line = expanded
        .tokens()
        .find(|token| token.kind() == SyntaxKind::INTEGER)
        .unwrap();
    assert_eq_expected!("0", line.text());
    assert!(matches!(
        line.origin(),
        ExpandedTokenOrigin::BuiltIn {
            kind: BuiltInMacroKind::Fixed(BuiltInMacro::LINE),
            ..
        }
    ));
    let source = "f() -> ?MODULE.";
    let (db, file, form) = setup(source);
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::UndefinedMacro { name, location })
            if name == *known::MODULE && location.file_id == file && &source[location.range] == "?MODULE"
    ));
    let (db, _, form) = setup(
        r#"-define(S(X), ??X).
f() -> ?S(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let string = expanded
        .tokens()
        .find(|token| token.kind() == SyntaxKind::STRING)
        .unwrap();
    assert_eq_expected!(r#""ok""#, string.text());
    assert!(matches!(
        string.origin(),
        ExpandedTokenOrigin::Stringified { argument: 0, .. }
    ));
    let projection = expanded.projection();
    assert_eq_expected!(1, projection.physical_token_sources(string).unwrap().len());
    assert!(
        projection
            .token_range(string, SourceRangePurpose::Exact)
            .unwrap()
            .is_none()
    );
    assert!(
        projection
            .token_range(string, SourceRangePurpose::Substitutable)
            .unwrap()
            .is_none()
    );
    let (db, _, form) = setup(
        r#"-if(unknown()).
f() -> ok.
-endif.
g() -> ok."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::Context(
            MacroContextError::ConditionalSelection
        ))
    ));
}

#[test]
fn expanded_line_matches_service_for_direct_nested_and_forwarded_calls() {
    for (source, expected) in [
        ("f() -> ?LINE.", vec!["0"]),
        (
            r#"f() -> ?
LINE."#,
            vec!["0"],
        ),
        (
            r#"-define(AT, ?LINE).
-define(ID(X), X).
-define(FWD(X), ?ID(X)).
f() ->
    {?AT,
     ?FWD(
         ?LINE),
     ?LINE}."#,
            vec!["0", "0", "0"],
        ),
        (
            r#"-define(AT, ?LINE).
-define(ID(X), {X,X}).
f() -> ?ID(
    ?AT)."#,
            vec!["0", "0"],
        ),
    ] {
        let (db, _, form) = setup(source);
        let expanded = form.expanded_form(&db).expect("valid LINE must expand");
        assert_eq_expected!(
            expected,
            expanded
                .tokens()
                .filter(|token| token.kind() == SyntaxKind::INTEGER)
                .map(ExpandedTokenId::text)
                .collect::<Vec<_>>()
        );
        assert!(expanded.parse().is_ok());
    }
}

#[test]
fn expanded_line_has_display_provenance_but_no_physical_edit_projection() {
    let (db, file, form) = setup(
        r#"-define(AT, ?LINE).
f() -> ?AT."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    let line = expanded
        .tokens()
        .find(|token| token.kind() == SyntaxKind::INTEGER)
        .unwrap();
    let projection = expanded.projection();
    assert_eq_expected!(None, projection.physical_token_source(line).unwrap());
    for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
        assert_eq_expected!(None, projection.token_range(line, purpose).unwrap());
    }
    let display = projection
        .token_range(line, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!(file, display.file_id);
    assert_eq_expected!("?AT", &db.file(file).text(&db)[display.range]);
    let parsed = expanded.parse().unwrap();
    let integer = parsed
        .syntax()
        .descendants()
        .find_map(ast::Integer::cast)
        .unwrap();
    let parsed_projection = parsed.projection();
    for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
        assert_eq_expected!(
            None,
            parsed_projection
                .range(integer.syntax().text_range(), purpose)
                .unwrap()
        );
    }
}

fn configured(value: &str) -> (Database, InFile<FormId<ast::Form>>) {
    let fixture = format!(
        r#"//- /app/src/main.erl macros:[{{VALUE,{value}}}]
-define(ID(X), X).
f() -> ?ID(?VALUE)."#,
    );
    let (db, file) = Database::with_single_file(&fixture);
    let form = last_form(&db, file);
    (db, form)
}

#[test]
fn configured_atoms_and_integers_preserve_generated_provenance() {
    let values = [
        ("'and'", "'and'"),
        ("-17", "-17"),
        ("18446744073709551615", "18446744073709551615"),
    ];
    for (value, expected_value) in values {
        let (db, form) = configured(value);
        let expanded = form
            .expanded_form(&db)
            .expect("configured literal must expand");
        assert_eq_expected!(
            vec!["f", "(", ")", "->", expected_value, "."],
            significant(&expanded)
        );
        assert!(expanded.parse().is_ok(), "generated literals must parse");
        let projection = expanded.projection();
        for token in expanded
            .tokens()
            .filter(|token| token.token.source.is_none() && !token.kind().is_trivia())
        {
            assert!(matches!(
                token.origin(),
                ExpandedTokenOrigin::ConfiguredValue { .. }
            ));
            assert!(projection.physical_token_source(token).unwrap().is_none());
            assert!(
                projection
                    .token_range(token, SourceRangePurpose::Exact)
                    .unwrap()
                    .is_none()
            );
            assert!(
                projection
                    .token_range(token, SourceRangePurpose::Substitutable)
                    .unwrap()
                    .is_none()
            );
            let display = projection
                .token_range(token, SourceRangePurpose::Display)
                .unwrap()
                .unwrap();
            assert_eq_expected!(
                "?ID(?VALUE)",
                &db.file(display.file_id).text(&db)[display.range]
            );
        }
    }
}

#[test]
fn unsupported_configured_values_stop_expansion() {
    for value in [
        "4.0",
        r#""text""#,
        "[]",
        "[65, 66]",
        "[1, ok | tail]",
        "{ok, 4}",
        "#{a => 1}",
        "170141183460469231731687303715884105728",
    ] {
        let (db, form) = configured(value);
        assert!(
            matches!(
                form.expanded_form(&db),
                Err(ExpansionError::UnsupportedConfiguredValue)
            ),
            "expected the configured value to be unsupported: {value}"
        );
    }
}

#[test]
fn source_name_tracks_physical_basename_and_before_form_file_transitions() {
    let source = r#"-module(main).
first() -> ?FILE.
-file("generated/alpha.hrl",17).
second() -> ?FILE.
-file("next/omega.hrl",29).
third() -> ?'FILE'."#;
    let (db, file, _) = setup(source);
    let forms = db.file_form_list_with_source(file).1;
    for (index, expected) in [(1, "main.erl"), (3, "alpha.hrl"), (5, "omega.hrl")] {
        let expanded = InFile::new(file, forms.forms().nth(index).unwrap())
            .expanded_form(&db)
            .expect("FILE must use the active source name");
        let token = expanded
            .tokens()
            .find(|token| token.kind() == SyntaxKind::STRING)
            .unwrap();
        let value = unescape::unescape_string(token.text()).unwrap();
        assert_eq_expected!(expected, value.as_ref());
    }
}

#[test]
fn source_name_uses_call_context_through_nested_and_forwarded_expansion() {
    let source = r#"-module(main).
-define(NAME,?FILE).
-define(ID(X),X).
-define(FWD(X),?ID(X)).
-file("generated/東京.hrl",9).
f() -> {?NAME,?FWD(?FILE)}."#;
    let (db, _, form) = setup(source);
    let expanded = form.expanded_form(&db).unwrap();
    let values = expanded
        .tokens()
        .filter(|token| token.kind() == SyntaxKind::STRING)
        .map(|token| {
            unescape::unescape_string(token.text())
                .unwrap()
                .into_owned()
        })
        .collect::<Vec<_>>();
    assert_eq_expected!(vec!["東京.hrl".to_owned(), "東京.hrl".to_owned()], values);
    let projection = expanded.projection();
    let parsed = expanded.parse().unwrap();
    let parsed_projection = parsed.projection();
    for token in expanded
        .tokens()
        .filter(|token| token.kind() == SyntaxKind::STRING)
    {
        assert!(projection.physical_token_source(token).unwrap().is_none());
        for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
            assert!(projection.token_range(token, purpose).unwrap().is_none());
        }
    }
    for string in parsed.syntax().descendants().filter_map(ast::String::cast) {
        for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
            assert!(
                parsed_projection
                    .range(string.syntax().text_range(), purpose)
                    .unwrap()
                    .is_none()
            );
        }
    }
}

#[test]
fn source_name_preserves_native_undef_redefinition_and_refreshes_source_names() {
    let (db, _, form) = setup(
        r#"-module(main).
-undef(FILE).
-define(FILE, changed).
f() -> ?'FILE'."#,
    );
    assert_eq_expected!(
        "f ( ) -> changed .",
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
    for source in [
        r#"-module(main).
-undef(FILE).
f() -> ?FILE."#,
        r#"-module(main).
-define(FILE, changed).
f() -> ?FILE."#,
    ] {
        let (db, _, form) = setup(source);
        assert!(form.expanded_form(&db).is_err());
    }
    let (mut db, file, form) = setup(
        r#"-module(main).
-file("alpha.hrl",9).
f() -> ?FILE."#,
    );
    assert!(
        form.expanded_form(&db)
            .unwrap()
            .text()
            .contains("alpha.hrl")
    );
    db.file(file).set_text(&mut db).to(Arc::from(
        r#"-module(main).
-file("beta.hrl",9).
f() -> ?FILE."#,
    ));
    let form = InFile::new(
        file,
        db.file_form_list_with_source(file)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    assert!(form.expanded_form(&db).unwrap().text().contains("beta.hrl"));
}

#[test]
fn file_directive_errors_preserve_later_forms_and_bindings() {
    let (db, file, _) = setup(
        r#"-module(main).
-define(OTHER, usable).
-undef(FILE).
-file("skipped.erl",1).
undefined() -> ?FILE.
-ifdef(FILE).
inactive() -> ?FILE.
-endif.
-if(defined(FILE)).
also_inactive() -> ?FILE.
-endif.
independent() -> ?OTHER.
-define(FILE, again).
redefined() -> ?FILE.
-file("generated/next.erl",1).
-define(FILE(X,Y), X).
still_predefined() -> ?FILE."#,
    );
    let (_, map) = db.file_form_list_with_source(file);
    let source = db.file(file).text(&db);
    let errors = macro_directive_errors(&db, file).unwrap();
    assert_eq_expected!(
        vec![
            (
                r#"-file("skipped.erl",1)."#,
                DirectiveError::MissingFileBinding
            ),
            (
                "-define(FILE(X,Y), X).",
                DirectiveError::RedefinedPredefined(*known::FILE)
            ),
        ],
        errors
            .into_iter()
            .map(|(range, error)| (&source[range], error))
            .collect::<Vec<_>>()
    );
    let expand = |index| InFile::new(file, map.forms().nth(index).unwrap()).expanded_form(&db);
    assert!(matches!(
        expand(4),
        Err(ExpansionError::UndefinedMacro { name, location })
            if name == *known::FILE && location.file_id == file && &source[location.range] == "?FILE"
    ));
    for index in [6, 9] {
        assert!(matches!(
            expand(index),
            Err(ExpansionError::Context(MacroContextError::InactiveForm))
        ));
    }
    for (index, expected) in [
        (11, "independent ( ) -> usable ."),
        (13, "redefined ( ) -> again ."),
        (16, r#"still_predefined ( ) -> "next.erl" ."#),
    ] {
        assert_eq_expected!(expected, significant(&expand(index).unwrap()).join(" "));
    }
}

#[test]
fn malformed_file_directive_keeps_the_previous_binding() {
    let (db, fixture) = Database::with_fixture(
        r#"//- expect_parse_errors
//- /app/src/main.erl
-module(main).
-file("active.erl",1).
-file("broken.erl",nope).
-export([f/0]).
f() -> ?FILE.
"#,
    );
    let file = fixture.files[0];
    assert!(!db.parse(file).errors().is_empty());
    let form = last_form(&db, file).expanded_form(&db).unwrap();
    assert_eq_expected!(r#"f ( ) -> "active.erl" ."#, significant(&form).join(" "));
}

#[test]
fn source_name_agrees_with_native_deterministic_file_context_on_same_connection() {
    fn strings(term: &Term, values: &mut Vec<String>) {
        match term {
            Term::Tuple(tuple) => match tuple.elements.as_slice() {
                [Term::Atom(tag), _, Term::List(list)] if tag.name == "string" => values.push(
                    list.elements
                        .iter()
                        .map(|element| match element {
                            Term::FixInteger(FixInteger { value }) => {
                                char::from_u32(*value as u32).unwrap()
                            }
                            _ => panic!("native string character"),
                        })
                        .collect(),
                ),
                [Term::Atom(tag), _, Term::ByteList(list)] if tag.name == "string" => {
                    values.push(list.bytes.iter().map(|byte| char::from(*byte)).collect())
                }
                elements => elements.iter().for_each(|element| strings(element, values)),
            },
            Term::List(list) => list
                .elements
                .iter()
                .for_each(|element| strings(element, values)),
            _ => {}
        }
    }
    for source in [
        r#"-module(main).
f() -> {?FILE,?'FILE'}."#,
        r#"-module(main).
-define(NAME,?FILE).
-file("generated/東京.hrl",9).
f() -> {?NAME,?FILE}."#,
    ] {
        let (db, file, form) = setup(source);
        let expanded = form.expanded_form(&db).unwrap();
        let connection = elp_erlang_service::Connection::start().expect("start EPP oracle");
        let native = connection.request_parse(
            ParseRequest {
                options: vec![],
                file_id: file,
                path: "main.erl".into(),
                format: Format::OffsetEtf,
                file_text: source.into(),
            },
            || (),
            &|_, _, _| None,
        );
        assert!(
            native.errors.is_empty(),
            "native FILE context must complete: {:?}",
            native.errors
        );
        let mut native_values = Vec::new();
        strings(
            &Term::decode(native.ast.as_slice()).unwrap(),
            &mut native_values,
        );
        let expanded_values = expanded
            .tokens()
            .filter(|token| token.kind() == SyntaxKind::STRING)
            .map(|token| {
                unescape::unescape_string(token.text())
                    .unwrap()
                    .into_owned()
            })
            .collect::<Vec<_>>();
        assert_eq!(
            native_values, expanded_values,
            "the same selected compiler agrees on active deterministic source names"
        );
    }
}

mod configured_dictionary;
mod epp_tokens;
mod function_context;
mod header_context;
mod module_context;
mod predefinitions;
