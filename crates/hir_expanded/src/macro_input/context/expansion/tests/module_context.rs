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
use elp_erlang_service::DiagnosticLocation;
use elp_erlang_service::Format;
use elp_erlang_service::ParseRequest;
use elp_syntax::unescape;

use super::*;

#[test]
fn first_module_declaration_keeps_its_values_after_a_duplicate() {
    let (db, file, _) = setup(
        r#"before() -> ?MODULE.
-module('chosen module').
middle() -> {?MODULE,?'MODULE_STRING'}.
-module(second).
last() -> {?MODULE,?MODULE_STRING}."#,
    );
    let forms = db.file_form_list_with_source(file).1;
    let text = db.file(file).text(&db);
    assert!(matches!(
        macro_directive_errors(&db, file).unwrap().as_slice(),
        [(range, DirectiveError::DuplicateModule)] if &text[*range] == "-module(second)."
    ));
    assert!(
        InFile::new(file, forms.forms().next().unwrap())
            .expanded_form(&db)
            .is_err()
    );
    for (index, expected) in [
        (
            2,
            r#"middle ( ) -> { 'chosen module' , "chosen module" } ."#,
        ),
        (4, r#"last ( ) -> { 'chosen module' , "chosen module" } ."#),
    ] {
        let form = InFile::new(file, forms.forms().nth(index).unwrap());
        assert_eq_expected!(
            expected,
            significant(&form.expanded_form(&db).unwrap()).join(" ")
        );
    }
}

#[test]
fn a_module_declared_in_a_header_makes_the_later_main_declaration_a_duplicate() {
    let main_path = "/app/src/main.erl";
    let header_path = "/app/src/module.hrl";
    let (db, fixture) = Database::with_fixture(
        r#"//- /app/src/main.erl
-include("module.hrl").
-module(main).
-export([f/0]).
f() -> {?MODULE,?MODULE_STRING}.
//- /app/src/module.hrl
-module(from_header).
"#,
    );
    let [main, header] = fixture.files[..] else {
        panic!("expected the main file and its header");
    };
    let source = db.file(main).text(&db);
    let errors = macro_directive_errors(&db, main).unwrap();
    let [(expanded_range, DirectiveError::DuplicateModule)] = errors.as_slice() else {
        panic!("expected one duplicate module diagnostic: {errors:?}");
    };
    assert_eq_expected!("-module(main).", &source[*expanded_range]);

    let connection = elp_erlang_service::Connection::start().expect("start EPP oracle");
    let native = connection.request_parse(
        ParseRequest {
            options: vec![],
            file_id: main,
            path: main_path.into(),
            format: Format::OffsetEtf,
            file_text: source.clone(),
        },
        || (),
        &|file_id, _, name| {
            (file_id == main && name == "module.hrl").then(|| {
                (
                    header_path.into(),
                    header,
                    db.file(header).text(&db).clone(),
                )
            })
        },
    );
    let [error] = native.errors.as_slice() else {
        panic!("expected one Erlang service error: {:?}", native.errors);
    };
    assert_eq_expected!("L1202", error.code.as_str());
    assert_eq_expected!(main_path, error.path.to_str().unwrap());
    assert!(
        matches!(
            error.location,
            Some(DiagnosticLocation::Normal(range)) if expanded_range.contains_range(range)
        ),
        "{error:?}"
    );

    // Expanded HIR keeps the first binding when recovering from a duplicate.
    let expanded = last_form(&db, main).expanded_form(&db).unwrap();
    assert_eq_expected!(
        r#"f ( ) -> { from_header , "from_header" } ."#,
        significant(&expanded).join(" ")
    );
}

#[test]
fn module_context_uses_literal_names_and_forwarded_values_without_edit_authority() {
    let source = r#"-module('東京 module').
-define(PAIR,{?MODULE,?MODULE_STRING}).
-define(ID(X),X).
f() -> {?PAIR,?ID(?MODULE_STRING)}."#;
    let (db, _, form) = setup(source);
    let expanded = form
        .expanded_form(&db)
        .expect("literal declaration supplies module context");
    assert_eq_expected!(
        r#"f ( ) -> { { '\x{6771}\x{4EAC} module' , "東京 module" } , "東京 module" } ."#,
        significant(&expanded).join(" ")
    );
    let projection = expanded.projection();
    let parsed = expanded.parse().unwrap();
    let parsed_projection = parsed.projection();
    let generated = expanded
        .tokens()
        .filter(|token| matches!(token.origin(), ExpandedTokenOrigin::BuiltIn { .. }))
        .collect::<Vec<_>>();
    assert_eq_expected!(3, generated.len());
    for token in generated {
        assert!(projection.physical_token_source(token).unwrap().is_none());
        for purpose in [SourceRangePurpose::Exact, SourceRangePurpose::Substitutable] {
            assert!(projection.token_range(token, purpose).unwrap().is_none());
        }
    }
    for node in parsed
        .syntax()
        .descendants()
        .filter(|node| matches!(node.kind(), SyntaxKind::ATOM | SyntaxKind::STRING))
    {
        if unescape::unescape_string(&node.text().to_string())
            .is_some_and(|value| value.contains("東京"))
        {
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
}

#[test]
fn reserved_module_predefinitions_reject_defines_and_keep_later_forms() {
    for name in [BuiltInMacro::MODULE, BuiltInMacro::MODULE_STRING] {
        let key = name.name();
        let (db, file, form) = setup(&format!(
            r#"-define({key},changed).
-ifdef({key}).
not_chosen() -> ?OTHER.
-endif.
f() -> ok."#
        ));
        assert!(matches!(
            macro_directive_errors(&db, file).unwrap().as_slice(),
            [(_, DirectiveError::RedefinedPredefined(rejected))] if rejected == key.name()
        ));
        let (_, forms) = db.file_form_list_with_source(file);
        let inactive = InFile::new(file, forms.forms().nth(2).unwrap());
        assert!(matches!(
            inactive.expanded_form(&db),
            Err(ExpansionError::Context(MacroContextError::InactiveForm))
        ));
        assert_eq_expected!(
            "f ( ) -> ok .",
            significant(&form.expanded_form(&db).unwrap()).join(" ")
        );

        let (db, _, form) = setup(&format!(
            r#"-undef({key}).
-define({key},changed).
f() -> ?'{key}'."#
        ));
        assert_eq_expected!(
            "f ( ) -> changed .",
            significant(&form.expanded_form(&db).unwrap()).join(" ")
        );
    }
}

#[test]
fn a_module_declaration_with_a_missing_binding_can_be_recovered() {
    for (missing, preserved) in [("MODULE", "MODULE_STRING"), ("MODULE_STRING", "MODULE")] {
        let source = format!(
            r#"-undef({missing}).
-module(skipped).
kept() -> ?{preserved}.
independent() -> ok.
-define({missing},written).
user() -> ?{missing}.
-module(recovered).
later() -> {{?MODULE,?MODULE_STRING}}."#
        );
        let (db, file, _) = setup(&source);
        let errors = macro_directive_errors(&db, file).unwrap();
        assert!(matches!(
            errors.as_slice(),
            [(_, DirectiveError::MissingModuleBinding(name))] if name.as_str() == missing
        ));
        let (_, forms) = db.file_form_list_with_source(file);
        let form = |index| InFile::new(file, forms.forms().nth(index).unwrap());
        assert!(matches!(
            form(2).expanded_form(&db),
            Err(ExpansionError::UndefinedMacro { name, .. }) if name.as_str() == preserved
        ));
        for (index, expected) in [
            (3, "independent ( ) -> ok ."),
            (5, "user ( ) -> written ."),
            (7, r#"later ( ) -> { recovered , "recovered" } ."#),
        ] {
            assert_eq_expected!(
                expected,
                significant(&form(index).expanded_form(&db).unwrap()).join(" ")
            );
        }
    }
}

#[test]
fn a_nonliteral_module_name_reports_and_allows_a_later_literal_declaration() {
    let source = r#"-define(NAME, from_macro).
-module(?NAME).
-module(literal).
kept() -> {?MODULE,?MODULE_STRING}."#;
    let (db, file, form) = setup(source);
    let errors = macro_directive_errors(&db, file).unwrap();
    assert!(matches!(
        errors.as_slice(),
        [(range, DirectiveError::NonLiteralModule)] if &source[*range] == "-module(?NAME)."
    ));
    assert_eq_expected!(
        r#"kept ( ) -> { literal , "literal" } ."#,
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
}

#[test]
fn configured_module_name_does_not_make_a_macro_attribute_literal() {
    let (mut db, file) = Database::with_single_file(
        r#"//- /app/src/main.erl macros:[{NAME,configured_name}]
-module(?NAME).
f() -> ok."#,
    );
    let form = last_form(&db, file);
    let app = db.file_app(file).unwrap();
    for macros in [app.macros(&db).clone(), Arc::from([])] {
        app.set_macros(&mut db).to(macros);
        assert!(matches!(
            macro_directive_errors(&db, file).unwrap().as_slice(),
            [(_, DirectiveError::NonLiteralModule)]
        ));
        assert_eq_expected!(
            "f ( ) -> ok .",
            significant(&form.expanded_form(&db).unwrap()).join(" ")
        );
    }
}

#[test]
fn mutually_exclusive_module_attributes_count_only_the_active_declaration() {
    for (define, expected) in [
        ("", "f ( ) -> second ."),
        ("-define(FIRST,true).", "f ( ) -> first ."),
    ] {
        let (db, file, form) = setup(&format!(
            r#"{define}
-ifdef(FIRST).
-module(first).
-else.
-module(second).
-endif.
f() -> ?MODULE."#
        ));
        assert!(macro_directive_errors(&db, file).unwrap().is_empty());
        assert_eq_expected!(
            expected,
            significant(&form.expanded_form(&db).unwrap()).join(" ")
        );
    }
}

#[test]
fn undef_does_not_make_a_duplicate_module_attribute_eligible() {
    let (db, file, form) = setup(
        r#"-module(first).
-undef(MODULE).
-define(MODULE, written).
-module(second).
f() -> {?MODULE,?MODULE_STRING}."#,
    );
    assert!(matches!(
        macro_directive_errors(&db, file).unwrap().as_slice(),
        [(_, DirectiveError::DuplicateModule)]
    ));
    assert_eq_expected!(
        r#"f ( ) -> { written , "first" } ."#,
        significant(&form.expanded_form(&db).unwrap()).join(" ")
    );
}

#[test]
fn module_context_changes_refresh_the_expansion() {
    let (mut db, file, form) = setup(
        r#"-module(first).
f() -> ?MODULE."#,
    );
    assert!(form.expanded_form(&db).unwrap().text().contains("first"));
    db.file(file).set_text(&mut db).to(Arc::from(
        r#"-module(second).
f() -> ?MODULE."#,
    ));
    let current = InFile::new(
        file,
        db.file_form_list_with_source(file)
            .1
            .forms()
            .last()
            .unwrap(),
    );
    assert_eq_expected!(
        "f ( ) -> second .",
        significant(&current.expanded_form(&db).unwrap()).join(" ")
    );
}

#[test]
fn module_context_agrees_with_native_on_the_same_selected_connection() {
    fn literals(term: &Term, values: &mut Vec<String>) {
        match term {
            Term::Tuple(tuple) => match tuple.elements.as_slice() {
                [Term::Atom(tag), _, Term::Atom(atom)] if tag.name == "atom" => {
                    values.push(atom.name.clone())
                }
                [Term::Atom(tag), _, Term::ByteList(list)] if tag.name == "string" => {
                    values.push(list.bytes.iter().map(|byte| char::from(*byte)).collect())
                }
                [Term::Atom(tag), _, Term::List(list)] if tag.name == "string" => values.push(
                    list.elements
                        .iter()
                        .map(|term| match term {
                            Term::FixInteger(FixInteger { value }) => {
                                char::from_u32(*value as u32).unwrap()
                            }
                            _ => panic!("native string character"),
                        })
                        .collect(),
                ),
                terms => terms.iter().for_each(|term| literals(term, values)),
            },
            Term::List(list) => list.elements.iter().for_each(|term| literals(term, values)),
            _ => {}
        }
    }
    for source in [
        r#"-module(main).
f() -> {?MODULE,?'MODULE',?MODULE_STRING,?'MODULE_STRING'}."#,
        r#"-module('chosen module').
-define(PAIR,{?MODULE,?MODULE_STRING}).
f() -> ?PAIR."#,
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
            "native module context must complete: {:?}",
            native.errors
        );
        let mut native_values = Vec::new();
        literals(
            &Term::decode(native.ast.as_slice()).unwrap(),
            &mut native_values,
        );
        let expanded_values = expanded
            .tokens()
            .skip_while(|token| token.text() != "->")
            .filter(|token| matches!(token.kind(), SyntaxKind::ATOM | SyntaxKind::STRING))
            .map(|token| {
                unescape::unescape_string(token.text())
                    .unwrap()
                    .into_owned()
            })
            .collect::<Vec<_>>();
        assert_eq!(
            native_values, expanded_values,
            "same selected compiler agrees on the canonical module values"
        );
    }
}
