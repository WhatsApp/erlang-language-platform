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

use super::*;

fn setup(source: &str) -> (Database, FileId, InFile<FormId<ast::Form>>) {
    let (db, files) = Database::with_fixture(&format!(
        r#"//- /app/src/main.erl
{source}"#
    ));
    let file = files.files[0];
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

fn significant<'form>(form: &'form ExpandedForm<'_>) -> Vec<&'form str> {
    form.tokens()
        .filter(|token| !token.kind().is_trivia())
        .map(ExpandedTokenId::text)
        .collect()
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
fn total_expansion_limit_returns_no_partial_success() {
    let calls = std::iter::repeat_n("?A", 129).collect::<Vec<_>>().join(",");
    let (db, _, form) = setup(&format!(
        r#"-define(A, ok).
f() -> {calls}."#
    ));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::ExpansionLimit)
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
    let (mut db, file, form) = setup("f() -> ?FLAG.");
    let app = db.file_app(file).unwrap();
    app.set_macros(&mut db)
        .to(Arc::from([Term::Atom(elp_base_db::eetf::Atom {
            name: "FLAG".to_owned(),
        })]));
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
    app.set_macros(&mut db)
        .to(Arc::from([Term::Tuple(elp_base_db::eetf::Tuple {
            elements: vec![
                Term::Atom(elp_base_db::eetf::Atom {
                    name: "FLAG".to_owned(),
                }),
                Term::Atom(elp_base_db::eetf::Atom {
                    name: "configured_value".to_owned(),
                }),
            ],
        })]));
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::UnsupportedConfiguredValue)
    ));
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
fn unimplemented_contextual_capabilities_remain_explicit() {
    let (db, _, form) = setup("f() -> ?LINE.");
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::UnsupportedBuiltin { .. })
    ));
    let (db, _, form) = setup(
        r#"-define(S(X), ??X).
f() -> ?S(ok)."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::UnsupportedStringification)
    ));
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
