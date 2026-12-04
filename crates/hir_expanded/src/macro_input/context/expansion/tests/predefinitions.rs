/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use super::*;

#[test]
fn predefinitions_emit_legacy_values_in_generated_non_editable_tokens() {
    let (db, _, form) = setup("f() -> {?OTP_RELEASE,?MACHINE,?'LINE'}.\n");
    let expanded = form.expanded_form(&db).expect("predefinitions must expand");
    let values = expanded
        .tokens()
        .filter(|token| matches!(token.origin(), ExpandedTokenOrigin::BuiltIn { .. }))
        .collect::<Vec<_>>();
    assert_eq_expected!(3, values.len());
    let expected_otp_release = BuiltInMacro::legacy_otp_release().to_string();
    assert_eq_expected!(expected_otp_release, values[0].text());
    assert_eq_expected!("'BEAM'", values[1].text());
    assert_eq_expected!("1", values[2].text());
    let projection = expanded.projection();
    for token in values {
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
    let parsed = expanded.parse().unwrap();
    let parsed_projection = parsed.projection();
    let mut offset = TextSize::from(0);
    for token in expanded.tokens() {
        let range = TextRange::at(offset, TextSize::of(token.text()));
        offset = range.end();
        if matches!(token.origin(), ExpandedTokenOrigin::BuiltIn { .. }) {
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
        }
    }
    let (db, _, form) = setup("f() -> ?BEAM.");
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "true", "."],
        significant(&expanded)
    );
}

#[test]
fn predefinitions_keep_quoted_line_dictionary_and_variable_line_special() {
    for (source, expected) in [
        (
            r#"

f() -> {?'LINE',?LINE}."#,
            vec!["1", "0"],
        ),
        (
            r#"-define(L, ?'LINE').
f() -> {?L,?LINE}."#,
            vec!["1", "0"],
        ),
        (
            r#"-undef(LINE).
-define(LINE, 99).
f() -> {?'LINE',?LINE}."#,
            vec!["99", "0"],
        ),
    ] {
        let (db, _, form) = setup(source);
        let expanded = form
            .expanded_form(&db)
            .expect("quoted and special LINE must retain different semantics");
        let actual = expanded
            .tokens()
            .filter(|token| token.kind() == SyntaxKind::INTEGER)
            .map(ExpandedTokenId::text)
            .collect::<Vec<_>>();
        assert_eq_expected!(expected, actual);
    }
    let (db, _, form) = setup(
        r#"-undef(MACHINE).
-define(MACHINE, changed).
-undef(OTP_RELEASE).
-define(OTP_RELEASE, 42).
f() -> {?MACHINE, ?OTP_RELEASE}."#,
    );
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "{", "changed", ",", "42", "}", "."],
        significant(&expanded)
    );
}

#[test]
fn predefinitions_preserve_object_like_suffixes() {
    let (db, file, form) = setup("f() -> ?MACHINE().");
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "'BEAM'", "(", ")", "."],
        significant(&expanded)
    );
    let builtin = expanded
        .tokens()
        .find(|token| matches!(token.origin(), ExpandedTokenOrigin::BuiltIn { .. }))
        .unwrap();
    let physical = expanded
        .projection()
        .token_range(builtin, SourceRangePurpose::Display)
        .unwrap()
        .unwrap();
    assert_eq_expected!("?MACHINE()", &db.file(file).text(&db)[physical.range]);
}

#[test]
fn predefinitions_reject_redefinition_and_missing_dictionary_entries() {
    for source in [
        r#"-define(MACHINE, fake).
f() -> ?MACHINE."#,
        r#"-define(OTP_RELEASE(X), X).
f() -> ?OTP_RELEASE(0)."#,
        r#"-undef(MACHINE).
f() -> ?MACHINE."#,
        r#"-undef(OTP_RELEASE).
f() -> ?OTP_RELEASE."#,
        r#"-undef(BEAM).
f() -> ?BEAM."#,
        r#"-undef(LINE).
f() -> ?'LINE'."#,
    ] {
        let (db, _, form) = setup(source);
        assert!(
            form.expanded_form(&db).is_err(),
            "predefinition must be unavailable: {source}"
        );
    }
    let (db, file) = Database::with_single_file(
        r#"//- /app/src/main.erl macros:[{MACHINE,fake}]
f() -> ?MACHINE."#,
    );
    let form = last_form(&db, file);
    assert!(matches!(
        form.expanded_form(&db),
        Err(ExpansionError::Context(
            MacroContextError::RedefinedPredefined { .. }
        ))
    ));
}

#[test]
fn predicates_use_the_legacy_otp_release() {
    let release = BuiltInMacro::legacy_otp_release();
    let source = format!(
        "-if(?OTP_RELEASE =:= {release} andalso ?MACHINE =:= 'BEAM' andalso ?BEAM).\n-define(BRANCH, selected).\n-endif.\nf() -> ?BRANCH."
    );
    let (db, _, form) = setup(&source);
    let expanded = form.expanded_form(&db).unwrap();
    assert_eq_expected!(
        vec!["f", "(", ")", "->", "selected", "."],
        significant(&expanded)
    );
}
