/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::IncludeCtx;
use elp_erlang_service::CompileOption;
use elp_erlang_service::Connection;
use elp_erlang_service::EppScanItem;
use elp_erlang_service::EppScanRequest;
use elp_erlang_service::EppToken;
use elp_erlang_service::EppTokenSymbol;
use elp_erlang_service::IncludeType;

use super::last_form;
use super::*;

const BEGIN: &str = "elp_token_oracle_begin";
const END: &str = "elp_token_oracle_end";

fn resolve_include(
    db: &Database,
    origin: FileId,
    current: FileId,
    kind: IncludeType,
    path: &str,
) -> Option<(String, FileId, Arc<str>)> {
    let includes = IncludeCtx::new(db, db.file_app(origin), current);
    let file_id = match kind {
        IncludeType::Normal => includes.resolve_include(path),
        IncludeType::Lib => includes.resolve_include_lib(path),
        IncludeType::Doc => includes.resolve_include_doc(path),
    }?;
    let file = db.file(file_id);
    Some((file.path(db).to_string(), file_id, file.text(db).clone()))
}

fn marked(source: &str, range: TextRange) -> String {
    let start = usize::from(range.start());
    let end = usize::from(range.end());
    format!(
        "{}\n-{BEGIN}(true).\n{}\n-{END}(true).\n{}",
        &source[..start],
        &source[start..end],
        &source[end..],
    )
}

fn marker(tokens: &[EppToken]) -> Option<&str> {
    let [dash, name, open, value, close, dot] = tokens else {
        return None;
    };
    if dash.category == "-"
        && name.category == "atom"
        && open.category == "("
        && value.category == "atom"
        && value.symbol == Some(EppTokenSymbol::Atom("true".into()))
        && close.category == ")"
        && dot.category == "dot"
        && let Some(EppTokenSymbol::Atom(name)) = &name.symbol
    {
        return Some(name.as_str());
    }
    None
}

fn selected_forms(mut scan: Vec<EppScanItem>) -> Vec<Vec<EppToken>> {
    assert_eq_expected!(Some(EppScanItem::Eof), scan.pop());
    let mut selection = None;
    let mut ended = false;
    for item in scan {
        match item {
            EppScanItem::Tokens(tokens) => match marker(&tokens) {
                Some(BEGIN) => {
                    assert!(selection.is_none(), "duplicate opening EPP marker");
                    selection = Some(Vec::new());
                }
                Some(END) => {
                    assert!(
                        selection.is_some() && !ended,
                        "out-of-order closing EPP marker"
                    );
                    ended = true;
                }
                _ if !ended => {
                    if let Some(forms) = &mut selection {
                        forms.push(tokens);
                    }
                }
                _ => {}
            },
            other => panic!("EPP did not complete a clean scan: {other:?}"),
        }
    }
    let forms = selection.expect("missing opening EPP marker");
    assert!(ended && !forms.is_empty(), "EPP did not emit a marked form");
    forms
}

// Use the same EPP connection and include resolver for both inputs.
fn compare_last_form(fixture: &str) -> Vec<Vec<EppToken>> {
    let (db, fixture) = Database::with_fixture(fixture);
    let file = fixture.files[0];
    let form = last_form(&db, file);
    let range = db
        .file_form_list_with_source(file)
        .1
        .range(form.value)
        .expect("selected form must have a physical range");
    let app = db.file_app(file).expect("fixture file has an application");
    let connection = Connection::start().expect("start EPP oracle");
    let path = db.file(file).path(&db).as_path().unwrap().to_path_buf();
    let scan = |text: String, options| {
        connection
            .request_epp_scan(
                EppScanRequest {
                    options,
                    file_id: file,
                    path: path.clone().into(),
                    file_text: text.into(),
                },
                || db.unwind_if_revision_cancelled(),
                &|current, kind, path| resolve_include(&db, file, current, kind, path),
            )
            .expect("selected Erlang service must answer the token scan")
    };
    let mut macros = app.macros(&db).to_vec();
    macros.push(Atom::from("ELP_ERLANG_SERVICE").into());
    // Native EPP is the oracle for Expanded HIR, so its scan defines the expected tokens.
    let expected_from_epp = selected_forms(scan(
        marked(db.file(file).text(&db), range),
        vec![CompileOption::Macros(macros)],
    ));

    let expanded = form.expanded_form(&db).expect("selected form must expand");
    if expanded
        .tokens()
        .any(|token| token.kind() == SyntaxKind::ANON_QMARK)
    {
        expanded
            .parse()
            .expect("remaining question marks must belong to parsed dynamic pattern markers");
    }
    let rendered = expanded.text();
    let scan_text = format!("-{BEGIN}(true).\n{rendered}\n-{END}(true).\n");
    // Do not supply the original macro definitions or configured names again:
    // the rescan must not expand a macro that Expanded accidentally left behind.
    let actual = selected_forms(scan(scan_text, vec![]));
    assert_eq_expected!(expected_from_epp, actual);
    expected_from_epp
}

#[test]
fn live_epp_accepts_hundreds_of_shallow_expansions() {
    let calls = std::iter::repeat_n("?VALUE", 512)
        .collect::<Vec<_>>()
        .join(",");
    let native = compare_last_form(&format!(
        "//- /app/src/main.erl\n-module(main).\n-define(VALUE, expanded_value).\nf() -> [{calls}]."
    ));
    assert_eq_expected!(
        512,
        native[0]
            .iter()
            .filter(|token| { token.symbol == Some(EppTokenSymbol::Atom("expanded_value".into())) })
            .count()
    );
}

#[test]
fn live_epp_matches_nested_overloads_stringification_and_token_boundaries() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl
        -module(main).
        -define(INNER(X), {X, ??X}).
        -define(OUTER(X), ?INNER(X)).
        -define(PICK(), zero).
        -define(PICK(X), X).
        -define(SUB(X), 1-X).
        -define(SET(X), Y=X).
        f(A, B) -> {?OUTER(A + B), ?PICK(), ?PICK(?PICK(17)), ?SUB( -1 ), ?SET(<<"x">>)}.
        "#,
    );
    assert_eq_expected!(1, native.len());
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::String("A + B".to_owned())) })
    );
    assert!(
        native[0]
            .windows(2)
            .any(|pair| { pair[0].category == "-" && pair[1].category == "-" })
    );
}

#[test]
fn live_epp_matches_dynamic_pattern_markers() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl
        -module(main).
        -define(DYN, : ?).
        -define(DYN_COMMENT, : % comment inside the macro
          ?).
        -define(F, target).
        f(_ = :?, _ = : ?, _ = : % comment in the clause
          ?, _ = ?DYN, _ = ?DYN_COMMENT) ->
            m : ?F().
        "#,
    );
    assert_eq_expected!(
        5,
        native[0]
            .iter()
            .filter(|token| token.category == ":?")
            .count()
    );
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::Atom("target".into())) })
    );
}

#[test]
fn live_epp_matches_dynamic_pattern_marker_across_macro_boundary() {
    let native = compare_last_form(
        r#"
        //- expect_parse_errors
        //- /app/src/main.erl
        -module(main).
        -define(COLON, :).
        f(_ = ?COLON ?) -> ok.
        "#,
    );
    assert!(native[0].iter().any(|token| token.category == ":?"));
}

#[test]
fn live_epp_matches_file_with_a_unicode_basename() {
    let native = compare_last_form(
        r#"
        //- /app/src/東京.erl
        -module(main).
        f() -> ?FILE.
        "#,
    );
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::String("東京.erl".into())) })
    );
}

#[test]
fn live_epp_matches_standalone_header_module_macros() {
    let native = compare_last_form(
        r#"
        //- /app/include/defs.hrl
        f() -> {?MODULE, ?MODULE_STRING}.
        "#,
    );
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::Atom("ELP_HEADER".into())) })
    );
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::String("ELP_HEADER".into())) })
    );
}

#[test]
fn live_epp_matches_standalone_header_module_conditions() {
    let native = compare_last_form(
        r#"
        //- /app/include/defs.hrl
        -if(?MODULE =:= 'ELP_HEADER' andalso ?MODULE_STRING =:= "ELP_HEADER").
        -define(CHOSEN, header_placeholder).
        -else.
        -define(CHOSEN, wrong_module).
        -endif.
        -undef(MODULE).
        -define(MODULE, redefined).
        -if(?MODULE =:= redefined).
        -define(AFTER_UNDEF, written_module).
        -endif.
        f() -> {?CHOSEN, ?AFTER_UNDEF}.
        "#,
    );
    for atom in ["header_placeholder", "written_module"] {
        assert!(
            native[0]
                .iter()
                .any(|token| { token.symbol == Some(EppTokenSymbol::Atom(atom.into())) })
        );
    }
}

#[test]
fn live_epp_matches_default_machine() {
    compare_last_form("//- /app/src/main.erl\n-module(main).\nf() -> ?MACHINE.\n");
}

#[test]
fn live_epp_matches_line_and_explicit_predefinition_overrides() {
    for source in [
        "f() -> {?'LINE',?LINE}.",
        "-undef(LINE).\n-define(LINE, 99).\nf() -> {?'LINE',?LINE}.",
        "-undef(MACHINE).\n-define(MACHINE, self).\nf() -> ?MACHINE().",
    ] {
        compare_last_form(&format!("//- /app/src/main.erl\n-module(main).\n{source}"));
    }
}

#[test]
fn live_epp_distinguishes_fun_types_from_fun_blocks_in_macro_arguments() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl
        -module(main).
        -define(CAST(Expr, Type), (Expr :> Type)).
        -define(PAIR(A, B), {A, B}).
        f() -> ?PAIR(
            ?CAST(fun(X) when is_atom(X) -> X, ok end, fun((atom()) -> atom())),
            ?CAST(fun F(X) -> X, ok end, fun())
        ).
        "#,
    );
    assert_eq_expected!(1, native.len());
}

#[test]
fn live_epp_uses_nested_includes_and_configured_macros() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl app:app include_path:/app/include macros:[{CONFIG,17}]
        -module(main).
        -include("defs.hrl").
        f() -> {?INCLUDED, ?CONFIG}.
        //- /app/include/defs.hrl app:app
        -include("value.hrl").
        //- /app/include/value.hrl app:app
        -define(INCLUDED, from_header).
        "#,
    );
    assert_eq_expected!(1, native.len());
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::Atom("from_header".into())) })
    );
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::Integer("17".into())) })
    );
}

#[test]
fn live_epp_matches_written_macro_precedence_in_if_and_elif() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl
        -module(main).
        -define(ADD, 1 + 2).
        -define(TWICE(X), X * 2).
        -if(?ADD * 3 =:= 9).
        -define(CHOSEN, wrong_grouping).
        -elif(?TWICE(?ADD) =:= 5).
        -define(CHOSEN, token_precedence).
        -else.
        -define(CHOSEN, wrong_else).
        -endif.
        f() -> ?CHOSEN.
        "#,
    );
    assert!(
        native[0]
            .iter()
            .any(|token| { token.symbol == Some(EppTokenSymbol::Atom("token_precedence".into())) })
    );
}

#[test]
fn live_epp_matches_written_conditions_at_the_include_site() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl
        -module(main).
        -define(LEVEL, 1 + 2).
        -include("selection.hrl").
        -undef(LEVEL).
        -define(LEVEL, 0).
        -if(?LEVEL =:= 0).
        -define(AFTER_INCLUDE, current_binding).
        -endif.
        f() -> {?FROM_HEADER, ?AFTER_INCLUDE}.
        //- /app/src/selection.hrl
        -if(?LEVEL * 3 =:= 7 andalso ?MODULE =:= main).
        -define(FROM_HEADER, token_precedence).
        -else.
        -define(FROM_HEADER, wrong_grouping).
        -endif.
        "#,
    );
    for atom in ["token_precedence", "current_binding"] {
        assert!(
            native[0]
                .iter()
                .any(|token| { token.symbol == Some(EppTokenSymbol::Atom(atom.into())) })
        );
    }
}

#[test]
fn live_epp_uses_configured_values_and_runtime_predefinitions_in_conditions() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl macros:[FLAG,{LEVEL,17},{MODE,fast}]
        -module(main).
        -if(?FLAG andalso ?LEVEL =:= 17 andalso ?MODE =:= fast andalso ?ELP_ERLANG_SERVICE).
        -define(CONFIGURED, configured_values).
        -endif.
        -if(false).
        -define(RUNTIME, wrong).
        -elif(?OTP_RELEASE >= 27 andalso ?MACHINE =:= 'BEAM' andalso ?BEAM).
        -define(RUNTIME, selected_vm).
        -endif.
        f() -> {?CONFIGURED, ?RUNTIME}.
        "#,
    );
    for atom in ["configured_values", "selected_vm"] {
        assert!(
            native[0]
                .iter()
                .any(|token| { token.symbol == Some(EppTokenSymbol::Atom(atom.into())) })
        );
    }
}

#[test]
fn live_epp_respects_redefine_and_undef_in_conditions() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl macros:[{OTP_RELEASE,99,redefine},{VALUE,17,redefine}]
        -module(main).
        -if(?OTP_RELEASE =:= 99 andalso ?VALUE =:= 17).
        -define(BEFORE, configured_override).
        -endif.
        -undef(OTP_RELEASE).
        -undef(VALUE).
        -if(defined(OTP_RELEASE) orelse defined(VALUE)).
        -define(AFTER, leaked).
        -else.
        -define(OTP_RELEASE, 42).
        -define(VALUE, 2).
        -if(?OTP_RELEASE =:= 42 andalso ?VALUE =:= 2).
        -define(AFTER, written_after_undef).
        -endif.
        -endif.
        f() -> {?BEFORE, ?AFTER}.
        "#,
    );
    for atom in ["configured_override", "written_after_undef"] {
        assert!(
            native[0]
                .iter()
                .any(|token| { token.symbol == Some(EppTokenSymbol::Atom(atom.into())) })
        );
    }
}

#[test]
fn live_epp_preserves_configured_bindings_across_includes() {
    let native = compare_last_form(
        r#"
        //- /app/src/main.erl macros:[{VALUE,17}]
        -module(main).
        -include("condition.hrl").
        -define(FIRST, 1).
        -if(defined(VALUE)).
        -define(REMOVED, leaked).
        -else.
        -define(REMOVED, removed_in_header).
        -endif.
        -define(VALUE, 5).
        -include("condition.hrl").
        f() -> {?FROM_CONFIG, ?FROM_WRITTEN, ?REMOVED}.
        //- /app/src/condition.hrl
        -if(?VALUE =:= 17).
        -define(FROM_CONFIG, configured_in_header).
        -elif(?VALUE =:= 5).
        -define(FROM_WRITTEN, written_in_header).
        -endif.
        -undef(VALUE).
        "#,
    );
    for atom in [
        "configured_in_header",
        "written_in_header",
        "removed_in_header",
    ] {
        assert!(
            native[0]
                .iter()
                .any(|token| { token.symbol == Some(EppTokenSymbol::Atom(atom.into())) })
        );
    }
}

#[test]
fn invalid_written_conditions_do_not_select_a_branch() {
    for (definitions, condition) in [
        ("-define(LOOP, ?LOOP).", "?LOOP"),
        ("-define(BAD, true, false).", "?BAD"),
        ("", "?MISSING"),
    ] {
        let fixture = format!(
            "//- /app/src/main.erl\n-module(main).\n{definitions}\n-if({condition}).\nf() -> yes.\n-else.\nf() -> no.\n-endif.\ng() -> ok."
        );
        let (db, fixture) = Database::with_fixture(&fixture);
        let file = fixture.files[0];
        let native = Connection::start()
            .expect("start EPP oracle")
            .request_epp_scan(
                EppScanRequest {
                    options: vec![],
                    file_id: file,
                    path: "/app/src/main.erl".into(),
                    file_text: db.file(file).text(&db).clone(),
                },
                || db.unwind_if_revision_cancelled(),
                &|current, kind, path| resolve_include(&db, file, current, kind, path),
            )
            .unwrap();
        assert!(
            native
                .iter()
                .any(|item| matches!(item, EppScanItem::Error(_))),
            "native EPP must report {condition}: {native:?}"
        );
        assert!(
            matches!(
                last_form(&db, file).expanded_form(&db),
                Err(ExpansionError::Context(
                    MacroContextError::ConditionalSelection
                ))
            ),
            "Expanded must not treat {condition} as false or continue with an incomplete environment"
        );
    }
}

#[test]
#[should_panic(expected = "EPP did not complete a clean scan")]
fn live_epp_does_not_treat_preprocessor_errors_as_empty_success() {
    compare_last_form(
        r#"
        //- /app/src/main.erl
        -module(main).
        f() -> ?MISSING.
        "#,
    );
}
