/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_ide_db::elp_base_db::assert_eq_expected;
use elp_ide_db::elp_base_db::fixture::WithFixture;

use super::*;

struct FixedProducer;

impl Linter for FixedProducer {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::MacroPrecedenceEscape
    }

    fn description(&self) -> &'static str {
        "fixed finding"
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::WeakWarning
    }

    fn cli_severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::Error
    }
}

impl ExpandedLinter for FixedProducer {
    fn diagnostics(
        &self,
        ctx: &ExpandedLinterContext<'_>,
        severity: LintSeverity,
    ) -> Vec<Diagnostic> {
        let text = ctx.db.file(ctx.file_id).text(ctx.db);
        let offset = text.find("produce").expect("fixture marks the finding");
        vec![
            Diagnostic::new(
                self.id(),
                self.description(),
                TextRange::at(TextSize::from(offset as u32), TextSize::of("produce")),
            )
            .with_lint_severity(severity),
        ]
    }
}

const FIXED: &[&dyn ExpandedLinter] = &[&FixedProducer];

fn fixture(text: &str) -> (ExpandedDatabase, FileId) {
    let (db, fixture) = ExpandedDatabase::with_fixture(&format!(
        r#"//- expect_parse_errors
//- /app/src/main.erl
{text}"#
    ));
    (db, fixture.files[0])
}

fn config(filter: &[&str]) -> DiagnosticsConfig {
    DiagnosticsConfig::default()
        .configure_diagnostics(
            &LintConfig::default(),
            &filter
                .iter()
                .map(|code| (*code).to_owned())
                .collect::<Vec<_>>(),
            &[],
        )
        .expect("fixture configuration is valid")
}

#[test]
fn parsed_forms_checks_only_the_requested_kinds_as_they_are_iterated() {
    let (db, file) = fixture(
        r#"-module(main).
good() -> ok.
bad() -> ?MISSING.
"#,
    );
    let ctx = ExpandedLinterContext::new(&db, file);
    assert_eq_expected!(
        1,
        ctx.parsed_forms(|kind| kind == Some(SyntaxKind::MODULE_ATTRIBUTE))
            .count()
    );
    assert!(ctx.unavailable.get().is_none());

    let mut functions = ctx.parsed_forms(|kind| kind == Some(SyntaxKind::FUN_DECL));
    assert!(functions.next().is_some());
    assert!(ctx.unavailable.get().is_none());
    assert!(functions.next().is_none());
    assert!(matches!(
        ctx.unavailable.get(),
        Some(ExpansionError::Context(MacroContextError::Unresolved { name }))
            if name.as_str() == "MISSING"
    ));
}

#[test]
fn physical_line_index_and_metadata_queries_reuse_and_invalidate() {
    use std::sync::Arc;
    use std::sync::atomic::AtomicUsize;
    use std::sync::atomic::Ordering;

    use elp_ide_db::elp_base_db::LineEndings;

    let executions = Arc::new(AtomicUsize::new(0));
    let observed = executions.clone();
    let mut db = ExpandedDatabase::with_event_callback(move |event| {
        if matches!(event.kind, salsa::EventKind::WillExecute { .. }) {
            observed.fetch_add(1, Ordering::Relaxed);
        }
    });
    let file_id = FileId::from_raw(0);
    let source = r#"f() ->
% elp:ignore W0039
produce."#;
    let file = File::create(
        &db,
        file_id,
        elp_ide_db::elp_base_db::VfsPath::new_virtual_path("/main.erl".to_owned()),
        Some((Arc::from(source), LineEndings::Unix)),
    );
    let first_index = db.file_line_index(file_id);
    let first_metadata = elp_metadata(&db, file, file_id);
    assert_eq_expected!(1, first_metadata.annotations.len());
    let first = executions.load(Ordering::Relaxed);
    assert!(first > 0);
    assert!(Arc::ptr_eq(&first_index, &db.file_line_index(file_id)));
    assert_eq!(first_metadata, elp_metadata(&db, file, file_id));
    assert_eq!(first, executions.load(Ordering::Relaxed));
    file.set_contents(&mut db, Some((Arc::from(source), LineEndings::Unix)));
    assert!(Arc::ptr_eq(&first_index, &db.file_line_index(file_id)));
    assert_eq!(first_metadata, elp_metadata(&db, file, file_id));
    assert_eq!(first, executions.load(Ordering::Relaxed));
    file.set_contents(
        &mut db,
        Some((Arc::from("f() -> produce."), LineEndings::Unix)),
    );
    assert!(!Arc::ptr_eq(&first_index, &db.file_line_index(file_id)));
    assert!(elp_metadata(&db, file, file_id).annotations.is_empty());
    assert!(executions.load(Ordering::Relaxed) > first);
}

#[test]
fn unfiltered_lint_names_every_unimplemented_code() {
    let (db, file) = fixture(
        r#"-module(main).
f() -> produce.
"#,
    );
    let Err(ExpandedLintError::UnsupportedDiagnostics { codes }) =
        native_diagnostics_with(&db, &config(&[]), &DiagnosticsTrigger::Cli, file, FIXED)
    else {
        panic!("unimplemented eligible codes must fail");
    };
    assert!(codes.contains(&DiagnosticCode::UnusedMacro));
    assert!(
        !codes.contains(&DiagnosticCode::MacroPrecedenceEscape),
        "an implemented producer is not unsupported"
    );
}

#[test]
fn filtered_lint_runs_only_the_implemented_producer() {
    let (db, file) = fixture(
        r#"-module(main).
f() -> produce.
"#,
    );
    let result = native_diagnostics_with(
        &db,
        &config(&["W0039"]),
        &DiagnosticsTrigger::Cli,
        file,
        FIXED,
    )
    .expect("the selected code is implemented");
    assert_eq_expected!(
        vec![DiagnosticCode::MacroPrecedenceEscape],
        result
            .normal
            .iter()
            .map(|diagnostic| diagnostic.code.clone())
            .collect::<Vec<_>>()
    );
}

#[test]
fn expanded_lint_uses_the_regular_and_cli_severity_hooks() {
    let (db, file) = fixture(
        r#"-module(main).
f() -> produce.
"#,
    );
    let result = native_diagnostics_with(
        &db,
        &config(&["W0039"]),
        &DiagnosticsTrigger::Cli,
        file,
        FIXED,
    )
    .unwrap();
    let [diagnostic] = result.normal.as_slice() else {
        panic!("expected the fixed diagnostic");
    };
    assert_eq_expected!(
        (Severity::WeakWarning, Some(Severity::Error)),
        (diagnostic.severity, diagnostic.cli_severity)
    );
}

#[test]
fn filtered_unimplemented_code_is_not_empty_success() {
    let (db, file) = fixture(
        r#"-module(main).
f() -> produce.
"#,
    );
    assert_eq_expected!(
        Err(ExpandedLintError::UnsupportedDiagnostics {
            codes: vec![DiagnosticCode::MacroPrecedenceEscape],
        }),
        native_diagnostics_with(
            &db,
            &config(&["W0039"]),
            &DiagnosticsTrigger::Cli,
            file,
            &[]
        )
        .map(|_| ())
    );
}

#[test]
fn ignored_unimplemented_codes_do_not_block_selected_diagnostics() {
    let (db, file) = fixture(
        r#"-module(main).
f() -> produce.
g() -> (.
"#,
    );
    let ignored = ["W0077".to_owned(), "W0081".to_owned()];
    let selected = ["W0039".to_owned(), ignored[0].clone(), ignored[1].clone()];
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&LintConfig::default(), &selected, &ignored)
        .unwrap();
    let result = native_diagnostics_with(&db, &config, &DiagnosticsTrigger::Cli, file, FIXED)
        .expect("ignored codes do not require a producer");
    assert_eq_expected!(1, result.normal.len());
    assert_eq_expected!(DiagnosticCode::MacroPrecedenceEscape, result.normal[0].code);
    assert!(!result.labeled_syntax_errors.is_empty());
}

#[test]
fn comment_suppression_uses_the_shared_retention_rule() {
    let (db, file) = fixture(
        r#"-module(main).
f() ->
    % elp:ignore W0039
    produce.
"#,
    );
    let result = native_diagnostics_with(
        &db,
        &config(&["W0039"]),
        &DiagnosticsTrigger::Cli,
        file,
        FIXED,
    )
    .expect("the selected code is implemented");
    assert!(
        result.normal.is_empty(),
        "the suppressed finding is retained out"
    );
}

#[test]
fn syntax_errors_are_labeled_alongside_filtered_producers() {
    let (db, file) = fixture(
        r#"-module(main).
f() -> produce.
g() -> (.
"#,
    );
    let result = native_diagnostics_with(
        &db,
        &config(&["W0039"]),
        &DiagnosticsTrigger::Cli,
        file,
        FIXED,
    )
    .expect("syntax errors do not need a semantic producer");
    assert!(
        result
            .labeled_syntax_errors
            .values()
            .flatten()
            .any(|diagnostic| diagnostic.code == DiagnosticCode::SyntaxError)
    );
}

#[test]
fn cyclic_include_diagnostic_points_to_the_skipped_directive() {
    use std::sync::Arc;

    use elp_ide_db::elp_base_db::LineEndings;

    let (mut db, fixture) = ExpandedDatabase::with_fixture(
        r#"
        //- /app/src/main.erl
        -module(main).
        -include("a.hrl").
        f() -> 3 * ?EXPR.
        //- /app/src/a.hrl
        -include("b.hrl").
        -define(EXPR, 1 + 2).
        //- /app/src/b.hrl
        -include("a.hrl").
        "#,
    );
    let file = fixture.file_id();
    let config = config(&["W0039"]);
    let trigger = DiagnosticsTrigger::Change;
    let result = native_diagnostics(&db, &config, &trigger, file).unwrap();
    let code = DiagnosticCode::ExpandedErlangService("E1509".to_owned());
    let diagnostic = result.normal.iter().find(|d| d.code == code).unwrap();
    assert_eq_expected!(Severity::Error, diagnostic.severity);
    assert!(diagnostic.message.contains("A cycle in the include chain"));
    let text = db.file(file).text(&db);
    assert_eq_expected!("\"a.hrl\"", &text[diagnostic.range]);
    let related = diagnostic.related_info.as_ref().unwrap();
    assert_eq_expected!(8, related.len());
    let skipped = related.last().unwrap();
    assert_eq_expected!(fixture.files[2], skipped.file_id);
    assert_eq_expected!("Include skipped at the nesting limit", skipped.message);
    assert!(
        result
            .normal
            .iter()
            .any(|d| d.code == DiagnosticCode::MacroPrecedenceEscape),
        "Expanded lint still analyzes the clause after the include",
    );

    db.file(skipped.file_id)
        .set_contents(&mut db, Some((Arc::from(""), LineEndings::Unix)));
    let result = native_diagnostics(&db, &config, &trigger, file).unwrap();
    assert_eq_expected!(
        vec![DiagnosticCode::MacroPrecedenceEscape],
        result
            .normal
            .into_iter()
            .map(|d| d.code)
            .collect::<Vec<_>>()
    );
}

#[test]
fn ad_hoc_lints_are_an_explicit_unsupported_mode() {
    let (db, file) = fixture("-module(main).\n");
    let lint_config = LintConfig {
        ad_hoc_lints: LintsFromConfig {
            lints: vec![Lint::ReplaceCall(ReplaceCall {
                matcher: FunctionMatch::mfa("m", "f", 0),
                action: ReplaceCallAction::Replace(replace_call::Replacement::UseOk),
            })],
        },
        ..LintConfig::default()
    };
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&lint_config, &["W0039".to_owned()], &[])
        .expect("fixture configuration is valid");
    assert_eq_expected!(
        Err(ExpandedLintError::UnsupportedMode("ad hoc lints")),
        native_diagnostics_with(&db, &config, &DiagnosticsTrigger::Cli, file, FIXED).map(|_| ())
    );
}
