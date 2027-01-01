/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::eetf::FixInteger;
use elp_base_db::eetf::List;
use elp_base_db::eetf::Tuple;
use elp_erlang_service::CompileOption;
use elp_erlang_service::Format;
use elp_erlang_service::ParseRequest;

use super::*;

fn with_macros(source: &str, macros: &str) -> (Database, FileId, InFile<FormId<ast::Form>>) {
    let (db, file) =
        Database::with_single_file(&format!("//- /app/src/main.erl macros:{macros}\n{source}"));
    let form = last_form(&db, file);
    (db, file, form)
}

#[test]
fn configured_dictionary_accepts_explicit_redefine_and_preserves_special_function_clauses() {
    let source = "f() -> {?'FUNCTION_NAME',?FUNCTION_NAME,?'FUNCTION_ARITY',?FUNCTION_ARITY,?MACHINE,?VALUE}.";
    let macros = "[{FUNCTION_NAME,configured,redefine},{FUNCTION_ARITY,99,redefine},{MACHINE,chosen,redefine},{VALUE,17,redefine}]";
    let (db, _, form) = with_macros(source, macros);
    let expanded = form
        .expanded_form(&db)
        .expect("explicit redefinitions must expand");
    assert_eq_expected!(
        "f ( ) -> { configured , f , 99 , 0 , chosen , 17 } .",
        significant(&expanded).join(" ")
    );
    let projection = expanded.projection();
    for token in expanded
        .tokens()
        .filter(|token| matches!(token.origin(), ExpandedTokenOrigin::ConfiguredValue { .. }))
    {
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
    }
}

#[test]
fn configured_dictionary_distinguishes_undefined_predefined_and_removed_names() {
    for name in ["FUNCTION_NAME", "FUNCTION_ARITY"] {
        let (db, _, form) = setup(&format!(
            r#"-define({name}, changed).
f() -> ?'{name}'."#
        ));
        assert!(
            form.expanded_form(&db).is_err(),
            "undefined predefinitions still reserve their names"
        );
        let (db, _, form) = setup(&format!(
            r#"-undef({name}).
-define({name}, changed).
f() -> ?'{name}'."#
        ));
        let expanded = form
            .expanded_form(&db)
            .expect("undef permits a written dictionary definition");
        assert_eq_expected!("f ( ) -> changed .", significant(&expanded).join(" "));
    }
    let (db, _, form) = setup(
        r#"-undef(FUNCTION_NAME).
-define(FUNCTION_NAME(X), X).
f() -> ?'FUNCTION_NAME'(ok)."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!("f ( ) -> ok .", significant(&expanded).join(" "));
}

#[test]
fn configured_dictionary_rejects_duplicate_ordinary_definitions_and_predefined_conflicts() {
    for macros in [
        "[VALUE,VALUE]",
        "[{VALUE,one},{VALUE,two}]",
        "[{VALUE,one,redefine},{VALUE,two}]",
        "[{FUNCTION_NAME,fake}]",
    ] {
        let (db, _, form) = with_macros("f() -> ok.", macros);
        assert!(
            form.expanded_form(&db).is_err(),
            "the native configuration ingestion rejects this collision"
        );
    }
    let (db, _, form) = with_macros(
        r#"-define(VALUE, changed).
f() -> ?VALUE."#,
        "[{VALUE,one,redefine}]",
    );
    assert!(
        form.expanded_form(&db).is_err(),
        "redefine installs a protected predefined entry"
    );
    let (db, _, form) = with_macros(
        r#"-undef(VALUE).
-define(VALUE, changed).
f() -> ?VALUE."#,
        "[{VALUE,one,redefine}]",
    );
    assert_eq_expected!(
        "f ( ) -> changed .",
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
}

#[test]
fn configured_dictionary_native_and_expanded_parse_agree_on_the_same_connection() {
    for (source, macros) in [
        (
            r#"-module(main).
f() -> {?'FUNCTION_NAME',?FUNCTION_NAME,?'FUNCTION_ARITY',?FUNCTION_ARITY}."#,
            "[{FUNCTION_NAME,configured,redefine},{FUNCTION_ARITY,99,redefine}]",
        ),
        (
            r#"-module(main).
-undef(FUNCTION_NAME).
-define(FUNCTION_NAME, changed).
f() -> ?'FUNCTION_NAME'."#,
            "[]",
        ),
        (
            r#"-module(main).
f() -> ?VALUE."#,
            "[{VALUE,1},{VALUE,2,redefine}]",
        ),
    ] {
        let (db, file, form) = with_macros(source, macros);
        let expanded = form.expanded_form(&db).unwrap();
        let app = db.file_app(file).unwrap();
        let connection = elp_erlang_service::Connection::start().expect("start EPP oracle");
        let macros = app.macros(&db).to_vec();
        let request = |text: String| ParseRequest {
            options: vec![CompileOption::Macros(macros.clone())],
            file_id: file,
            path: "main.erl".into(),
            format: Format::OffsetEtf,
            file_text: text.into(),
        };
        let native = connection.request_parse(request(source.into()), || (), &|_, _, _| None);
        let plain = connection.request_parse(
            request(format!(
                r#"-module(main).
{}"#,
                expanded.text()
            )),
            || (),
            &|_, _, _| None,
        );
        assert!(
            native.errors.is_empty(),
            "native configured preprocessing errors: {:?}",
            native.errors
        );
        assert!(
            plain.errors.is_empty(),
            "expanded plain preprocessing errors: {:?}",
            plain.errors
        );
        fn without_offsets(term: Term) -> Term {
            match term {
                Term::Tuple(mut tuple) => {
                    if tuple.elements.len() >= 2
                        && matches!(tuple.elements.first(), Some(Term::Atom(_)))
                    {
                        tuple.elements[1] = Term::from(FixInteger::from(0));
                    }
                    Term::from(Tuple::from(
                        tuple
                            .elements
                            .into_iter()
                            .map(without_offsets)
                            .collect::<Vec<_>>(),
                    ))
                }
                Term::List(list) => Term::from(List::from(
                    list.elements
                        .into_iter()
                        .map(without_offsets)
                        .collect::<Vec<_>>(),
                )),
                other => other,
            }
        }
        assert_eq!(
            without_offsets(Term::decode(native.ast.as_slice()).unwrap()),
            without_offsets(Term::decode(plain.ast.as_slice()).unwrap()),
            "same selected native parse agrees on configured values, after removing physical annotations"
        );
    }
}
