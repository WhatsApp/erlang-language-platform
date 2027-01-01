/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_syntax::unescape;

use super::*;

#[test]
fn function_context_uses_the_expanded_first_head_and_retains_generated_provenance() {
    let cases = [
        (
            r#"-define(ARGS,A,B).
f(?ARGS) -> {?FUNCTION_NAME,?FUNCTION_ARITY}."#,
            "f ( A , B ) -> { f , 2 } .",
        ),
        (
            r#"-define(NAME,'function name').
-define(ARGS,A,B).
?NAME(?FUNCTION_ARITY,?ARGS) -> ?FUNCTION_ARITY."#,
            "'function name' ( 3 , A , B ) -> 3 .",
        ),
        (
            r#"-define(CLAUSES, generated(A,B) -> {?FUNCTION_NAME,?FUNCTION_ARITY}; generated(A,B) -> {?FUNCTION_NAME,?FUNCTION_ARITY}).
?CLAUSES."#,
            "generated ( A , B ) -> { generated , 2 } ; generated ( A , B ) -> { generated , 2 } .",
        ),
        (
            r#"-define(ID(X),X).
-define(FN,?FUNCTION_NAME).
f() -> {?ID(?FN),?FUNCTION_ARITY}."#,
            "f ( ) -> { f , 0 } .",
        ),
    ];
    for (source, expected) in cases {
        let (db, file, form) = setup(source);
        let expanded = form
            .expanded_form(&db)
            .expect("function context must expand");
        assert_eq_expected!(expected, significant(&expanded).join(" "));
        let parsed = expanded.parse().expect("generated function must parse");
        let projection = expanded.projection();
        let parsed_projection = parsed.projection();
        let mut offset = TextSize::from(0);
        for token in expanded.tokens() {
            let range = TextRange::at(offset, TextSize::of(token.text()));
            offset = range.end();
            if !matches!(token.origin(), ExpandedTokenOrigin::BuiltIn { .. }) {
                continue;
            }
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
            assert!(
                parsed_projection
                    .range(range, SourceRangePurpose::Exact)
                    .unwrap()
                    .is_none()
            );
            assert!(
                parsed_projection
                    .range(range, SourceRangePurpose::Substitutable)
                    .unwrap()
                    .is_none()
            );
            let display = projection
                .token_range(token, SourceRangePurpose::Display)
                .unwrap()
                .unwrap();
            assert!(db.file(file).text(&db)[display.range].starts_with('?'));
        }
    }
}

#[test]
fn function_context_arity_follows_bundled_epp() {
    let (db, _, form) = setup("f([]) -> ?FUNCTION_ARITY.");
    let expected_arity = "1";
    let expanded = form
        .expanded_form(&db)
        .expect("bracket-first function must expand");
    assert_eq_expected!(
        vec!["f", "(", "[", "]", ")", "->", expected_arity, "."],
        significant(&expanded)
    );
    let (db, _, form) = setup("f({}) -> ?FUNCTION_ARITY.");
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(expected_arity, significant(&expanded)[6]);
}

#[test]
fn function_context_rejects_illegal_usage_and_does_not_treat_variables_as_macros() {
    for source in ["-author(?FUNCTION_NAME).", "?FUNCTION_NAME() -> ok."] {
        let (db, _, form) = setup(source);
        assert!(
            matches!(
                form.expanded_form(&db),
                Err(ExpansionError::UnavailableFunctionContext)
            ),
            "illegal function context: {source}"
        );
    }
    let (db, _, form) = setup("f(FUNCTION_NAME) -> FUNCTION_NAME.");
    let expanded = form.expanded_form(&db).unwrap();
    assert!(
        expanded
            .tokens()
            .all(|token| matches!(token.origin(), ExpandedTokenOrigin::Direct)),
        "ordinary variables remain written tokens"
    );
    let (db, _, form) = setup("f() -> ?'FUNCTION_NAME'.");
    assert!(
        matches!(
            form.expanded_form(&db),
            Err(ExpansionError::Context(
                MacroContextError::Unresolved { .. }
            ))
        ),
        "quoted names use the native undefined dictionary entry, not the variable special clause"
    );
}

#[test]
fn function_context_matches_native_epp() {
    use elp_base_db::eetf::Atom;
    use elp_base_db::eetf::FixInteger;
    use elp_erlang_service::Connection;
    use elp_erlang_service::Format;
    use elp_erlang_service::ParseRequest;

    fn literals(term: &Term, values: &mut Vec<Term>) {
        match term {
            Term::Tuple(tuple) => match tuple.elements.as_slice() {
                [Term::Atom(tag), _, value] if matches!(tag.name.as_str(), "integer" | "atom") => {
                    values.push(value.clone())
                }
                elements => elements
                    .iter()
                    .for_each(|element| literals(element, values)),
            },
            Term::List(list) => list
                .elements
                .iter()
                .for_each(|element| literals(element, values)),
            _ => {}
        }
    }
    let connection = Connection::start().unwrap();
    for source in [
        r#"-module(main).
-define(ARGS,A,B).
f(?ARGS) -> {?FUNCTION_NAME,?FUNCTION_ARITY}."#,
        r#"-module(main).
-define(NAME,'generated name').
?NAME([]) -> {?FUNCTION_NAME,?FUNCTION_ARITY}."#,
    ] {
        let (db, file, form) = setup(source);
        let expanded = form.expanded_form(&db).unwrap();
        let parsed = connection.request_parse(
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
            parsed.errors.is_empty(),
            "native first-head preprocessing must succeed: {:?}",
            parsed.errors
        );
        let mut native = Vec::new();
        literals(&Term::decode(parsed.ast.as_slice()).unwrap(), &mut native);
        let actual = expanded
            .tokens()
            .filter_map(|token| match token.origin() {
                ExpandedTokenOrigin::BuiltIn {
                    kind: BuiltInMacroKind::Fixed(BuiltInMacro::FUNCTION_NAME),
                    ..
                } => Some(Term::from(Atom::from(
                    unescape::unescape_string(token.text()).unwrap().as_ref(),
                ))),
                ExpandedTokenOrigin::BuiltIn {
                    kind: BuiltInMacroKind::Fixed(BuiltInMacro::FUNCTION_ARITY),
                    ..
                } => Some(Term::from(FixInteger::from(
                    token.text().parse::<i32>().unwrap(),
                ))),
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(
            native, actual,
            "Expanded and native EPP agree on the first expanded function head"
        );
    }
}

#[test]
fn function_context_counter_matches_bundled_epp_for_brackets_and_nested_arguments() {
    for (source, expected_arity) in [
        ("f([]) -> ok.", 1),
        ("f([],{}) -> ok.", 2),
        ("f(#{}) -> ok.", 1),
        ("f([A,B],C) -> ok.", 2),
        ("f() -> ok.", 0),
        ("f({[]}) -> ok.", 1),
        ("f(<<>>,B) -> ok.", 2),
    ] {
        let (db, _, form) = setup(source);
        let expanded = form.expanded_form(&db).unwrap();
        assert_eq_expected!(
            expected_arity,
            function::first_head(&expanded.data.tokens).unwrap().arity()
        );
    }
}
