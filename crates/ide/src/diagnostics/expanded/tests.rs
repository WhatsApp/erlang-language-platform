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
use crate::tests::FileAnnotations;
use crate::tests::assert_fixture_annotations;
use crate::tests::convert_diagnostics_to_annotations;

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
    fn as_linter(&self) -> &dyn Linter {
        self
    }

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

#[track_caller]
fn check_expanded_diagnostics(config: &DiagnosticsConfig, source: &str) {
    let (db, fixture) = ExpandedDatabase::with_fixture(source);
    let file = fixture.file_id();
    let diagnostics = native_diagnostics(&db, config, &DiagnosticsTrigger::Cli, file)
        .expect("the expanded diagnostic fixture must complete");
    let actual = convert_diagnostics_to_annotations(diagnostics.iter().cloned().collect());
    let files = [FileAnnotations::new(&fixture, file, actual)];
    assert_fixture_annotations(&db, source, fixture.files.len(), &files);
}

#[test]
fn w0047_legacy_and_expanded_agree_on_static_targets() {
    let source = r#"
//- /app/src/main.erl
-module(main).
-export([check/1]).
-include("call_imports.hrl").
-define(COLLECT(), erlang:garbage_collect()).
check(Module) ->
    erlang:garbage_collect(),
%%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
    garbage_collect(),
%%  ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
    garbage_collect(self()),
    garbage_collect(self(), []),
%%  ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
    garbage_collect(a, b, c),
    other:garbage_collect(),
    Module:garbage_collect(),
    ?COLLECT(),
%%  ^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
    {fun erlang:garbage_collect/0,
%%       ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
     fun garbage_collect/0}.
%%       ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
garbage_collect(_) -> ok.
garbage_collect(_, _, _) -> ok.
//- /app/src/call_imports.hrl
-compile({no_auto_import, [garbage_collect/1]}).
-ifdef(NEVER_DEFINED).
-import(other, [garbage_collect/0]).
-else.
-import(erlang, [garbage_collect/0]).
-endif.
"#;
    let config = config(&["W0047"]).set_include_fixes(false);
    let (db, fixture) = RootDatabase::with_fixture(source);
    let file = fixture.file_id();
    let diagnostics =
        super::super::native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, &Vec::new(), file);
    let actual = convert_diagnostics_to_annotations(diagnostics.iter().cloned().collect());
    let files = [FileAnnotations::new(&fixture, file, actual)];
    assert_fixture_annotations(&db, source, fixture.files.len(), &files);
    check_expanded_diagnostics(&config, source);
}

#[test]
fn w0047_deduplicates_generated_calls_at_the_written_location() {
    check_expanded_diagnostics(
        &config(&["W0047"]).set_include_fixes(false),
        r#"
-module(main).
-export([f/1, direct/0]).
-define(CLAUSES, f(first) -> garbage_collect(); f(second) -> fun erlang:garbage_collect/0).
    ?CLAUSES.
%%  ^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
direct() -> garbage_collect().
%%          ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
"#,
    );
}

#[test]
fn w0047_scans_only_active_local_function_definitions() {
    check_expanded_diagnostics(
        &config(&["W0047"]).set_include_fixes(false),
        r#"
//- /app/src/main.erl
-module(main).
-include("functions.hrl").
-ifdef(NEVER_DEFINED).
inactive() -> garbage_collect().
-else.
active() -> garbage_collect().
%%          ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
-endif.
//- /app/src/functions.hrl
from_header() -> garbage_collect().
"#,
    );
}

#[test]
fn w0047_finds_a_call_inside_an_expanded_checked_cast() {
    check_expanded_diagnostics(
        &config(&["W0047"]).set_include_fixes(false),
        r#"
-module(main).
-export([f/0]).
-define(CHECKED_CAST(Expr, Type), (Expr :: Type)).
f() -> ?CHECKED_CAST(garbage_collect(), boolean()).
%%                   ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
"#,
    );
}

#[test]
fn w0047_finds_a_call_inside_an_expanded_unchecked_cast() {
    check_expanded_diagnostics(
        &config(&["W0047"]).set_include_fixes(false),
        r#"
-module(main).
-export([f/0]).
-define(UNCHECKED_CAST(Expr, Type), (Expr :> Type)).
-define(DYNAMIC_CAST(Expr), ?UNCHECKED_CAST(Expr, dynamic())).
f() -> ?DYNAMIC_CAST(garbage_collect()).
%%                   ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
"#,
    );
}

#[test]
fn w0047_returns_partial_findings_with_an_expansion_failure() {
    let source = r#"
-module(main).
-export([f/0, g/0]).
f() -> garbage_collect().
%%     ^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
g() -> ?MISSING.
"#;
    let (db, fixture) = ExpandedDatabase::with_fixture(source);
    let file = fixture.file_id();
    let config = config(&["W0047"]).set_include_fixes(false);
    let (diagnostics, failure) =
        native_diagnostics_with_unavailable(&db, &config, &DiagnosticsTrigger::Cli, file).unwrap();
    assert!(matches!(
        failure,
        Some(ExpandedLintError::UnavailableForm {
            file_id,
            error: ExpansionError::Context(MacroContextError::Unresolved { name }),
        }) if file_id == file && name.as_str() == "MISSING"
    ));
    let actual = convert_diagnostics_to_annotations(diagnostics.iter().cloned().collect());
    let files = [FileAnnotations::new(&fixture, file, actual)];
    assert_fixture_annotations(&db, source, fixture.files.len(), &files);
}

#[test]
fn w0047_uses_configured_call_patterns_on_expanded_hir() {
    let (db, file) = fixture(
        "-module(main).\nf(Module) -> {erlang:garbage_collect(), other:garbage_collect(), Module:garbage_collect()}.\n",
    );
    let mut lint = LintConfig::default();
    lint.linters.insert(
        DiagnosticCode::NoGarbageCollect,
        LinterConfig {
            severity: Some(Severity::Error),
            config: Some(LinterTraitConfig::FunctionCallLinterConfig(
                FunctionCallLinterConfig {
                    include: Some(vec![FunctionMatch::mfa("other", "garbage_collect", 0)]),
                    exclude: Some(vec![FunctionMatch::mfa("erlang", "garbage_collect", 0)]),
                },
            )),
            ..LinterConfig::default()
        },
    );
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&lint, &["W0047".to_owned()], &[])
        .unwrap();
    let result = native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, file).unwrap();
    let [diagnostic] = result.normal.as_slice() else {
        panic!("expected one configured match, got {:?}", result.normal);
    };
    assert_eq_expected!(Severity::Error, diagnostic.severity(false));
    assert_eq_expected!(
        "other:garbage_collect",
        &db.file(file).text(&db)[diagnostic.range]
    );
}

#[test]
fn w0047_typed_patterns_fail_explicitly_for_inclusion_and_exclusion() {
    let (db, file) = fixture("-module(main).\nf() -> erlang:garbage_collect().\n");
    let code = DiagnosticCode::NoGarbageCollect;
    let typed = FunctionMatch::typed_mfa("erlang", "garbage_collect", vec![]);
    for call_config in [
        FunctionCallLinterConfig {
            include: Some(vec![typed.clone()]),
            exclude: None,
        },
        FunctionCallLinterConfig {
            include: None,
            exclude: Some(vec![typed]),
        },
    ] {
        let mut lint = LintConfig::default();
        lint.linters.insert(
            code.clone(),
            LinterConfig {
                config: Some(LinterTraitConfig::FunctionCallLinterConfig(call_config)),
                ..LinterConfig::default()
            },
        );
        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint, &["W0047".to_owned()], &[])
            .unwrap();
        assert_eq_expected!(
            Err(ExpandedLintError::UnsupportedMode(
                "typed function-call lint patterns"
            )),
            native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, file).map(|_| ())
        );
    }
}

#[track_caller]
fn check_w0053_parity(config: &DiagnosticsConfig, source: &str) {
    let (db, fixture) = RootDatabase::with_fixture(source);
    let file = fixture.file_id();
    let diagnostics =
        super::super::native_diagnostics(&db, config, &DiagnosticsTrigger::Cli, &Vec::new(), file);
    let actual = convert_diagnostics_to_annotations(diagnostics.iter().cloned().collect());
    let files = [FileAnnotations::new(&fixture, file, actual)];
    assert_fixture_annotations(&db, source, fixture.files.len(), &files);
    check_expanded_diagnostics(config, source);
}

#[test]
fn w0014_legacy_and_expanded_agree_on_cross_node_calls() {
    let source = r#"
-module(main).
-export([f/1]).
-define(REMOTE(Node), rpc:call(Node, sample, ping, [])).
f(Node) ->
    spawn(fun() -> ok end),
    spawn(Node, fun() -> ok end),
%%  ^^^^^ error: W0014: Production code must not use cross node eval (e.g. `rpc:call()`)
    ?REMOTE(Node),
%%  ^^^^^^^^^^^^^ error: W0014: Production code must not use cross node eval (e.g. `rpc:call()`)
    erpc:call(Node, sample, ping, []),
%%  ^^^^^^^^^ error: W0014: Production code must not use cross node eval (e.g. `rpc:call()`)
    other:call(Node, sample, ping, []),
    % elp:ignore W0014
    rpc:call(Node, sample, ping, []).
"#;
    let mut lint = LintConfig::default();
    lint.linters.insert(
        DiagnosticCode::CrossNodeEval,
        LinterConfig {
            config: Some(LinterTraitConfig::FunctionCallLinterConfig(
                FunctionCallLinterConfig {
                    include: Some(vec![FunctionMatch::m("erpc")]),
                    ..FunctionCallLinterConfig::default()
                },
            )),
            ..LinterConfig::default()
        },
    );
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&lint, &["W0014".to_owned()], &[])
        .unwrap()
        .set_include_fixes(false);
    let (db, fixture) = RootDatabase::with_fixture(source);
    let file = fixture.file_id();
    let diagnostics =
        super::super::native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, &Vec::new(), file);
    let actual = convert_diagnostics_to_annotations(diagnostics.iter().cloned().collect());
    let files = [FileAnnotations::new(&fixture, file, actual)];
    assert_fixture_annotations(&db, source, fixture.files.len(), &files);
    check_expanded_diagnostics(&config, source);
}

#[test]
fn w0049_legacy_and_expanded_agree_on_set_constructors() {
    let source = r#"
//- /app/src/main.erl
-module(main).
-export([f/0]).
-define(NEW(), sets:new()).
f() ->
    sets:new(),
%%  ^^^^^^^^ warning: W0049: Prefer `[{version, 2}]` when constructing a set.
    sets:from_list([]),
%%  ^^^^^^^^^^^^^^ warning: W0049: Prefer `[{version, 2}]` when constructing a set.
    ?NEW(),
%%  ^^^^^^ warning: W0049: Prefer `[{version, 2}]` when constructing a set.
    sets:new([{version, 2}]),
    sets:from_list([], [{version, 2}]),
    % elp:ignore W0049
    sets:new().
"#;
    // Exercise positive matching even on OTP versions where v2 is the default.
    let mut lint = LintConfig::default();
    lint.linters.insert(
        DiagnosticCode::SetsVersion2,
        LinterConfig {
            is_enabled: Some(true),
            ..LinterConfig::default()
        },
    );
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&lint, &["W0049".to_owned()], &[])
        .unwrap()
        .set_include_fixes(false);
    let (db, fixture) = RootDatabase::with_fixture(source);
    let file = fixture.file_id();
    let diagnostics =
        super::super::native_diagnostics(&db, &config, &DiagnosticsTrigger::Cli, &Vec::new(), file);
    let actual = convert_diagnostics_to_annotations(diagnostics.iter().cloned().collect());
    let files = [FileAnnotations::new(&fixture, file, actual)];
    assert_fixture_annotations(&db, source, fixture.files.len(), &files);
    check_expanded_diagnostics(&config, source);
}

#[test]
fn w0050_legacy_and_expanded_agree_on_size_calls() {
    // The shared matcher also matches a local `size/1` today, even with
    // auto-import disabled. Keep that Legacy behavior in this port.
    let source = r#"
//- /app/src/main.erl
-module(main).
-export([f/0]).
-define(SIZE(X), erlang:size(X)).
f() ->
    erlang:size({}),
%%  ^^^^^^^^^^^ warning: W0050: Avoid using the `size/1` BIF.
    size(<<>>),
%%  ^^^^ warning: W0050: Avoid using the `size/1` BIF.
    ?SIZE({}),
%%  ^^^^^^^^^ warning: W0050: Avoid using the `size/1` BIF.
    other:size({}),
    % elp:ignore W0050
    erlang:size({}).
//- /app/src/local_size.erl
-module(local_size).
-compile({no_auto_import, [size/1]}).
-export([f/0]).
f() -> {size({}), size({}, {})}.
%%      ^^^^ warning: W0050: Avoid using the `size/1` BIF.
size(_) -> ok.
size(_, _) -> ok.
//- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
-module(erlang).
-export([size/1]).
size(_) -> 42.
"#;
    let config = config(&["W0050"]).set_include_fixes(false);
    let (legacy, fixture) = RootDatabase::with_fixture(source);
    let (expanded, _) = ExpandedDatabase::with_fixture(source);
    let files = fixture
        .files
        .iter()
        .take(2)
        .map(|&file| {
            let legacy = super::super::native_diagnostics(
                &legacy,
                &config,
                &DiagnosticsTrigger::Cli,
                &Vec::new(),
                file,
            );
            let expanded = native_diagnostics(&expanded, &config, &DiagnosticsTrigger::Cli, file)
                .expect("W0050 must run on Expanded");
            let legacy = convert_diagnostics_to_annotations(legacy.iter().cloned().collect());
            let expanded = convert_diagnostics_to_annotations(expanded.iter().cloned().collect());
            assert_eq!(
                legacy, expanded,
                "both backends must report the same findings"
            );
            FileAnnotations::new(&fixture, file, legacy)
        })
        .collect::<Vec<_>>();
    assert_fixture_annotations(&legacy, source, fixture.files.len(), &files);
}

#[test]
fn w0053_legacy_and_expanded_agree_on_static_targets_and_suppression() {
    check_w0053_parity(
        &config(&["W0053"]),
        r#"
//- /app/src/main.erl
-module(main).
-export([check/2]).
-include("logging.hrl").
check(Module, Function) ->
    error_logger:error_msg("oops"),
%%  ^^^^^^^^^^^^^^^^^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%                       | 💡 <suppression>
    error_logger:warning_msg("~p", [oops]),
%%  ^^^^^^^^^^^^^^^^^^^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%                         | 💡 <suppression>
    error_msg("imported"),
%%  ^^^^^^^^^^^^^^^^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%                      | 💡 <suppression>
    ?LOG(),
%%  ^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%       | 💡 <suppression>
    {fun error_logger:error_msg/1,
%%       ^^^^^^^^^^^^^^^^^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%                            | 💡 <suppression>
     fun error_msg/1},
%%   ^^^^^^^^^^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%                 | 💡 <suppression>
    Module:error_msg("dynamic module"),
    error_logger:Function("dynamic function"),
%%  ^^^^^^^^^^^^^^^^^^^^^ error: W0053: The `error_logger` module is deprecated.
%%                      | 💡 <suppression>
    other:error_msg("other module"),
    warning_msg("local"),
    % elp:ignore W0053
    error_logger:error_msg("suppressed").
warning_msg(_) -> ok.
//- /app/src/logging.hrl
-import(error_logger, [error_msg/1]).
-define(LOG(), error_logger:info_msg("macro")).
//- /app/src/error_logger.erl
-module(error_logger).
-export([error_msg/1, warning_msg/2, info_msg/1]).
error_msg(_) -> ok.
warning_msg(_, _) -> ok.
info_msg(_) -> ok.
"#,
    );
}

#[test]
fn w0053_legacy_and_expanded_agree_on_configured_patterns_and_severity() {
    let mut lint = LintConfig::default();
    lint.linters.insert(
        DiagnosticCode::NoErrorLogger,
        LinterConfig {
            severity: Some(Severity::Warning),
            config: Some(LinterTraitConfig::FunctionCallLinterConfig(
                FunctionCallLinterConfig {
                    include: Some(vec![FunctionMatch::mfa("other", "error_msg", 1)]),
                    exclude: Some(vec![FunctionMatch::mfa("error_logger", "error_msg", 1)]),
                },
            )),
            ..LinterConfig::default()
        },
    );
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&lint, &["W0053".to_owned()], &[])
        .unwrap()
        .set_include_fixes(false);
    check_w0053_parity(
        &config,
        r#"
-module(main).
-export([f/1]).
f(Module) ->
    error_logger:error_msg("excluded"),
    error_logger:warning_msg("still included"),
%%  ^^^^^^^^^^^^^^^^^^^^^^^^ warning: W0053: The `error_logger` module is deprecated.
    other:error_msg("added"),
%%  ^^^^^^^^^^^^^^^ warning: W0053: The `error_logger` module is deprecated.
    other:error_msg(),
    Module:error_msg("dynamic").
"#,
    );
}

#[test]
fn w0053_preserves_test_file_and_test_section_policy() {
    for (source, expected_default, expected_including_tests) in [
        (
            "//- /app/test/main_SUITE.erl extra:test\n-module(main_SUITE).\nf() -> error_logger:error_msg(\"test\").\n",
            0,
            1,
        ),
        (
            "//- /app/src/main.erl macros:[TEST]\n-module(main).\nf() -> error_logger:error_msg(\"production\").\n-ifdef(TEST).\ng() -> error_logger:error_msg(\"test\").\n-endif.\n",
            1,
            2,
        ),
    ] {
        for (include_tests, expected_count) in [
            (None, expected_default),
            (Some(true), expected_including_tests),
        ] {
            let mut lint = LintConfig::default();
            lint.linters.insert(
                DiagnosticCode::NoErrorLogger,
                LinterConfig {
                    include_tests,
                    ..LinterConfig::default()
                },
            );
            let config = DiagnosticsConfig::default()
                .configure_diagnostics(&lint, &["W0053".to_owned()], &[])
                .unwrap()
                .set_include_fixes(false);
            let (legacy, fixture) = RootDatabase::with_fixture(source);
            let legacy = super::super::native_diagnostics(
                &legacy,
                &config,
                &DiagnosticsTrigger::Cli,
                &Vec::new(),
                fixture.file_id(),
            );
            let (expanded, fixture) = ExpandedDatabase::with_fixture(source);
            let expanded = native_diagnostics(
                &expanded,
                &config,
                &DiagnosticsTrigger::Cli,
                fixture.file_id(),
            )
            .expect("W0053 test policy is supported");
            assert_eq_expected!(expected_count, legacy.normal.len());
            assert_eq_expected!(expected_count, expanded.normal.len());
            for (legacy, expanded) in legacy.normal.iter().zip(&expanded.normal) {
                assert_eq!(
                    (
                        &legacy.code,
                        &legacy.message,
                        legacy.range,
                        legacy.severity,
                        legacy.cli_severity
                    ),
                    (
                        &expanded.code,
                        &expanded.message,
                        expanded.range,
                        expanded.severity,
                        expanded.cli_severity
                    ),
                    "both backends apply the same test policy"
                );
            }
        }
    }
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
