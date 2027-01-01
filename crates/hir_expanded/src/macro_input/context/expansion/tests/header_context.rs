/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::eetf::ByteList;
use elp_base_db::eetf::Tuple;
use elp_erlang_service::Format;
use elp_erlang_service::ParseRequest;

use super::*;

fn header(source: &str) -> (Database, FileId, InFile<FormId<ast::Form>>) {
    let (db, fixture) = Database::with_fixture(&format!(
        r#"//- /app/include/context.hrl
{source}"#
    ));
    let file = fixture.files[0];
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
fn standalone_header_context_has_native_values_and_generated_projections() {
    let (db, _, form) = header(
        r#"-define(PAIR,{?MODULE,?MODULE_STRING}).
-define(ID(X),X).
f() -> {?PAIR,?ID(?'MODULE'),?'MODULE_STRING'}."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        r#"f ( ) -> { { 'ELP_HEADER' , "ELP_HEADER" } , 'ELP_HEADER' , "ELP_HEADER" } ."#,
        significant(&expanded).join(" ")
    );
    let projection = expanded.projection();
    let generated = expanded
        .tokens()
        .filter(|token| matches!(token.origin(), ExpandedTokenOrigin::BuiltIn { .. }))
        .collect::<Vec<_>>();
    assert_eq_expected!(4, generated.len());
    for token in generated {
        assert!(projection.physical_token_source(token).unwrap().is_none());
        for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
            assert!(projection.token_range(token, purpose).unwrap().is_none());
        }
    }
    let parsed = expanded.parse().unwrap();
    let parsed_projection = parsed.projection();
    let nodes = parsed
        .syntax()
        .descendants()
        .filter(|node| {
            matches!(node.kind(), SyntaxKind::ATOM | SyntaxKind::STRING)
                && node.text().to_string().contains("ELP_HEADER")
        })
        .collect::<Vec<_>>();
    assert_eq_expected!(4, nodes.len());
    for node in nodes {
        for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
            assert!(
                parsed_projection
                    .range(node.text_range(), purpose)
                    .unwrap()
                    .is_none()
            );
        }
    }
}

#[test]
fn standalone_header_context_uses_original_extension_not_file_directives() {
    let (db, _, form) = header(
        r#"-file("generated/main.erl",1).
f() -> ?MODULE."#,
    );
    assert_eq_expected!(
        "f ( ) -> 'ELP_HEADER' .",
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
    let (db, _, form) = setup(
        r#"-file("generated/context.hrl",1).
f() -> ?MODULE."#,
    );
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::UndefinedMacro { name, .. }) if name == *known::MODULE
    ));
    let (db, _, form) = header(
        r#"-module(chosen).
f() -> {?MODULE,?MODULE_STRING}."#,
    );
    assert_eq_expected!(
        r#"f ( ) -> { chosen , "chosen" } ."#,
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
}

#[test]
fn standalone_header_context_preserves_user_macro_order_across_configuration_changes() {
    let (mut db, file) = Database::with_single_file(
        r#"//- /app/include/context.hrl macros:[{MODULE,configured}]
f() -> ?MODULE."#,
    );
    let form = last_form(&db, file);
    let app = db.file_app(file).unwrap();
    assert!(
        form.expanded_form(&db).is_err(),
        "native header predefinitions precede ordinary user macros"
    );
    let redefined = Tuple::from(vec![
        Atom::from("MODULE").into(),
        Atom::from("configured").into(),
        Atom::from("redefine").into(),
    ]);
    app.set_macros(&mut db).to(Arc::from([redefined.into()]));
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!("f ( ) -> configured .", significant(&expanded).join(" "));
    app.set_macros(&mut db).to(Arc::from([]));
    assert_eq_expected!(
        "f ( ) -> 'ELP_HEADER' .",
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
    let (db, _, form) = header(
        r#"-undef(MODULE).
-define(MODULE,changed).
f() -> ?MODULE."#,
    );
    assert_eq_expected!(
        "f ( ) -> changed .",
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
}

#[test]
fn standalone_header_context_agrees_with_native_on_the_same_connection() {
    fn literals(term: &Term, result: &mut Vec<Term>) {
        match term {
            Term::Tuple(tuple) => match tuple.elements.as_slice() {
                [Term::Atom(tag), _, value] if matches!(tag.name.as_str(), "atom" | "string") => {
                    result.push(value.clone())
                }
                terms => terms.iter().for_each(|term| literals(term, result)),
            },
            Term::List(list) => list.elements.iter().for_each(|term| literals(term, result)),
            _ => {}
        }
    }
    let source = r#"-define(PAIR,{?MODULE,?MODULE_STRING}).
f() -> ?PAIR."#;
    let (db, file, form) = header(source);
    let expanded = form.expanded_form(&db).unwrap();
    let connection = elp_erlang_service::Connection::start().expect("start EPP oracle");
    let native = connection.request_parse(
        ParseRequest {
            options: vec![],
            file_id: file,
            path: "context.hrl".into(),
            format: Format::OffsetEtf,
            file_text: source.into(),
        },
        || (),
        &|_, _, _| None,
    );
    assert!(
        native.errors.is_empty(),
        "native standalone header context must complete: {:?}",
        native.errors
    );
    let mut values = Vec::new();
    literals(&Term::decode(native.ast.as_slice()).unwrap(), &mut values);
    assert_eq_expected!(
        vec![
            Term::from(Atom::from("ELP_HEADER")),
            Term::from(ByteList::from(b"ELP_HEADER".to_vec()))
        ],
        values
    );
    assert_eq_expected!(
        r#"f ( ) -> { 'ELP_HEADER' , "ELP_HEADER" } ."#,
        significant(&expanded).join(" ")
    );
}
