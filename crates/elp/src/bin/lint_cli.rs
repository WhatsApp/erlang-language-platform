/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::collections::hash_map::Entry;
use std::fs;
use std::fs::File;
use std::io::Write;
use std::path::Path;
use std::path::PathBuf;
use std::str;
use std::sync::Arc;
use std::thread;

use anyhow::Context;
use anyhow::Result;
use anyhow::bail;
use clap::ArgAction;
use clap::ValueHint;
use clap_complete::engine::ArgValueCandidates;
use clap_complete::engine::ArgValueCompleter;
use crossbeam_channel::unbounded;
use elp::build::load;
use elp::build::load::LoadConfig;
use elp::build::types::LoadResult;
use elp::cli::Cli;
use elp::memory_usage::MemoryUsage;
use elp::otp_module_to_ignore;
use elp::read_lint_config_file;
use elp_eqwalizer::Mode;
use elp_ide::Analysis;
use elp_ide::AnalysisHost;
use elp_ide::Cancellable;
use elp_ide::ExpandedAnalysis;
use elp_ide::ExpandedAnalysisHost;
use elp_ide::SourceHost;
use elp_ide::diagnostics;
use elp_ide::diagnostics::DiagnosticsConfig;
use elp_ide::diagnostics::DiagnosticsTrigger;
use elp_ide::diagnostics::EnabledDiagnostics;
use elp_ide::diagnostics::LintConfig;
use elp_ide::diagnostics::RemoveElpReported;
use elp_ide::diagnostics_collection::DiagnosticCollection;
use elp_ide::diff::DiffRange;
use elp_ide::diff::diff_from_textedit;
use elp_ide::elp_ide_assists::Assist;
use elp_ide::elp_ide_assists::GroupLabel;
use elp_ide::elp_ide_db::LineCol;
use elp_ide::elp_ide_db::elp_base_db::AbsPath;
use elp_ide::elp_ide_db::elp_base_db::FileId;
use elp_ide::elp_ide_db::elp_base_db::FileKind;
use elp_ide::elp_ide_db::elp_base_db::FilePosition;
use elp_ide::elp_ide_db::elp_base_db::IncludeFileIndex;
use elp_ide::elp_ide_db::elp_base_db::ModuleIndex;
use elp_ide::elp_ide_db::elp_base_db::Project;
use elp_ide::elp_ide_db::elp_base_db::VfsPath;
use elp_ide::elp_ide_db::source_change::SourceChange;
use elp_ide_db::text_edit::TextSize;
use elp_log::telemetry;
use elp_project_model::AppName;
use elp_project_model::AppType;
use elp_project_model::DiscoverConfig;
use elp_project_model::ElpConfig;
use elp_project_model::ProjectManifest;
use elp_project_model::buck::BuckQueryConfig;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use hir::FormIdx;
use hir::InFile;
use itertools::Itertools;
use paths::Utf8PathBuf;
use rayon::prelude::ParallelBridge;
use rayon::prelude::ParallelIterator;
use serde::Deserialize;
use serde::Serialize;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(crate) enum LintOutcome {
    Clean,
    Findings { has_errors: bool },
}

impl LintOutcome {
    pub(crate) fn process_exit_code(self) -> i32 {
        match self {
            LintOutcome::Clean | LintOutcome::Findings { has_errors: false } => 0,
            LintOutcome::Findings { has_errors: true } => 101,
        }
    }

    pub(crate) fn as_str(self) -> &'static str {
        match self {
            LintOutcome::Clean => "clean",
            LintOutcome::Findings { .. } => "findings",
        }
    }
}

use crate::args::Format;
use crate::args::Severity;
use crate::args::diagnostic_code_candidates;
use crate::args::module_completer;
use crate::cli_timing::CommandTimer;
use crate::reporting;
use crate::reporting::IdeDiagnosticContext;
use crate::reporting::LintSource;
use crate::reporting::Report;

type DiagnosticsResult = (
    Vec<(String, FileId, DiagnosticCollection)>,
    DiagnosticOutcome,
);

struct CollectedDiagnostics {
    result: DiagnosticsResult,
    failure: Option<anyhow::Error>,
}

struct FileDiagnostics {
    result: Option<(String, FileId, DiagnosticCollection)>,
    failure: Option<anyhow::Error>,
}

#[derive(Clone, Copy, Default)]
struct DiagnosticOutcome {
    seen_diagnostics: bool,
    should_fail: bool,
}

impl DiagnosticOutcome {
    fn merge(&mut self, other: Self) {
        self.seen_diagnostics |= other.seen_diagnostics;
        self.should_fail |= other.should_fail;
    }

    fn into_lint_outcome(self) -> LintOutcome {
        if self.seen_diagnostics {
            LintOutcome::Findings {
                has_errors: self.should_fail,
            }
        } else {
            LintOutcome::Clean
        }
    }
}

#[derive(Debug, Clone, Default, clap::Args, Serialize, Deserialize)]
#[serde(default)]
pub struct Lint {
    /// Path to directory with project, or to a JSON file
    #[arg(long, value_name = "PROJECT", default_value = ".", value_hint = ValueHint::AnyPath)]
    pub project: PathBuf,
    /// Parse a single module from the project, not the entire project.
    #[arg(long = "module", value_name = "MODULE", add = ArgValueCompleter::new(module_completer))]
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub modules: Vec<String>,
    /// Parse a single application from the project, not the entire project.
    #[arg(long = "app", alias = "application", value_name = "APP")]
    pub app: Option<String>,
    /// Parse one or more files from the project, not the entire project. This can be an include file or escript, etc.
    #[arg(long, value_name = "FILE", value_hint = ValueHint::FilePath)]
    pub file: Vec<PathBuf>,
    /// Only process files under this path (can be a file or directory).
    #[arg(long, value_name = "PATH", value_hint = ValueHint::AnyPath)]
    pub path: Option<PathBuf>,
    /// Skip the given application. Can be repeated to skip several.
    #[arg(long = "ignore-app", value_name = "APP")]
    pub ignore_app: Vec<String>,

    /// Run with rebar
    #[arg(long)]
    pub rebar: bool,
    /// Rebar3 profile to pickup
    #[arg(long = "as", value_name = "PROFILE", default_value = "test")]
    pub profile: String,
    /// Use the persistent daemon for fast turnaround (auto-starts if needed).
    #[arg(long, conflicts_with = "no_connect")]
    pub connect: bool,
    /// Disable the persistent daemon and run standalone (no cross-run caching).
    #[arg(long = "no-connect")]
    #[serde(default)]
    pub no_connect: bool,
    /// Use the experimental Expanded HIR backend
    #[arg(long)]
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub hir_expanded: bool,

    /// Also generate diagnostics for generated files
    #[arg(long)]
    pub include_generated: bool,
    /// Deprecated (no-op): Diagnostics for test files are now always included
    #[arg(long)]
    pub include_tests: bool,

    /// Do not print the full diagnostics for a file, just the count
    #[arg(long = "no-diags", action = ArgAction::SetFalse, default_value_t = true)]
    #[serde(default)]
    pub print_diags: bool,
    /// Customize the output format (defaults to human-readable)
    #[arg(
        long,
        value_name = "FORMAT",
        default_value = "human",
        hide_default_value = true
    )]
    pub format: Format,

    /// Include diagnostics produced by erlc
    #[arg(long)]
    pub include_erlc_diagnostics: bool,
    /// Deprecated (no-op): Common Test diagnostics are now always included
    #[arg(long)]
    pub include_ct_diagnostics: bool,
    /// Include Eqwalizer diagnostics
    #[arg(long)]
    pub include_eqwalizer_diagnostics: bool,
    /// Include Suppressed diagnostics (e.g. elp:fixme)
    #[arg(long)]
    pub include_suppressed: bool,

    /// If specified, use the provided CLI severity mapping instead of the default one
    #[arg(long)]
    pub use_cli_severity: bool,
    /// Minimum severity level to report
    #[arg(long, value_name = "SEVERITY")]
    pub severity: Option<Severity>,
    /// Ignore the specified diagnostic, by code or label. Can be repeated to ignore several diagnostics
    #[arg(long, value_name = "CODE", add = ArgValueCandidates::new(diagnostic_code_candidates))]
    pub diagnostic_ignore: Vec<String>,
    /// Filter out all reported diagnostics except the specified one(s), by code or label. Can be repeated to keep several diagnostics
    #[arg(long, value_name = "CODE", add = ArgValueCandidates::new(diagnostic_code_candidates))]
    pub diagnostic_filter: Vec<String>,
    /// Report experimental diagnostics too, if diagnostics are enabled
    #[arg(long = "experimental")]
    pub experimental_diags: bool,

    /// Deprecated and now a no-op: the project's .elp_lint.toml is read by default. Use --config-file to override the config file.
    #[arg(long)]
    pub read_config: bool,
    /// Override the lint configuration file (.elp_lint.toml) used.
    #[arg(long, value_name = "CONFIG_FILE", value_hint = ValueHint::FilePath)]
    pub config_file: Option<PathBuf>,

    /// If the diagnostic has an associated fix, apply it. Modifies the original file. Use --to to write to a different directory.
    #[arg(long)]
    pub apply_fix: bool,
    /// Only apply elp:ignore fixes
    #[arg(long)]
    pub ignore_fix_only: bool,
    /// Only apply elp:fixme fixes
    #[arg(long)]
    pub fixme_fix_only: bool,
    /// When applying fixes, apply the fix with this id instead of the first
    /// one offered. Diagnostics without such a fix are skipped. When a
    /// diagnostic offers several fixes, --apply-fix lists their ids.
    #[arg(long, value_name = "FIX_ID", requires = "apply_fix")]
    pub fix_id: Option<String>,

    /// When applying a fix, put the results in this directory path
    #[arg(long, value_name = "TO", value_hint = ValueHint::DirPath)]
    pub to: Option<PathBuf>,

    /// If applying fixes, apply any new ones that arise from the
    /// prior fixes recursively. Limited in scope to the clause of the
    /// prior change.
    #[arg(long)]
    pub recursive: bool,
    /// After applying a fix step, check that the diagnostics are clear, else roll back
    #[arg(long)]
    pub with_check: bool,
    /// After applying a fix step, check that all eqwalizer project diagnostics are clear, else roll back
    #[arg(long)]
    pub check_eqwalize_all: bool,
    /// Apply to all matching diagnostic occurrences at once, rather
    /// than one at a time.
    #[arg(long)]
    pub one_shot: bool,

    /// When using --format=json, populate original/replacement fields
    /// with fix information for arc lint auto-fix support
    #[arg(long)]
    pub arc_patch: bool,

    /// Report system memory usage and other statistics
    #[arg(long = "report-system-stats")]
    pub report_system_stats: bool,

    /// Disable streaming of diagnostics when applying fixes (collect all before printing)
    #[arg(long)]
    pub no_stream: bool,
}

impl Lint {
    pub fn normalize(&mut self) {
        if self.arc_patch {
            self.format = Format::Json;
        }
        self.modules.sort_unstable();
        self.modules.dedup();
    }

    /// To prevent flaky test results we allow disabling streaming when applying fixes
    pub fn skip_stream_print(&self) -> bool {
        self.apply_fix || self.no_stream
    }

    fn uses_cli_severity(&self) -> bool {
        self.use_cli_severity
            && matches!(
                self.format,
                Format::Json | Format::ImplicitJson | Format::Github
            )
    }
}

fn arg_severity(severity: crate::args::Severity) -> diagnostics::Severity {
    match severity {
        crate::args::Severity::Error => diagnostics::Severity::Error,
        crate::args::Severity::Warning => diagnostics::Severity::Warning,
        crate::args::Severity::WeakWarning => diagnostics::Severity::WeakWarning,
        crate::args::Severity::Information => diagnostics::Severity::Information,
    }
}

fn severity_rank(severity: diagnostics::Severity) -> u8 {
    match severity {
        diagnostics::Severity::Error => 1,
        diagnostics::Severity::Warning => 2,
        diagnostics::Severity::WeakWarning => 3,
        diagnostics::Severity::Information => 4,
    }
}

fn meets_severity_threshold(
    diag_severity: diagnostics::Severity,
    min_severity: Option<diagnostics::Severity>,
) -> bool {
    match min_severity {
        None => true,
        Some(min) => severity_rank(diag_severity) <= severity_rank(min),
    }
}

pub fn run_lint_command(
    args: &Lint,
    cli: &mut dyn Cli,
    query_config: &BuckQueryConfig,
) -> Result<LintOutcome> {
    if args.hir_expanded {
        reject_unsupported_expanded_modes(args)?;
    }
    let setup = LintSetup::discover(args, query_config)?;

    if args.hir_expanded {
        let diagnostics_config = {
            let mut report = Report::for_command(cli, args.format);
            prepare_expanded_lint(args, &setup.lint_config, &mut report)?
        };
        let (result, _, _) = setup.run_loaded(
            cli,
            args.format,
            ExpandedAnalysisHost::default(),
            |loaded, report| {
                let (_, outcome) = lint_and_report(report, loaded, &diagnostics_config, args)?;
                Ok(outcome.into_lint_outcome())
            },
        )?;
        return result;
    }

    let (result, loaded, memory_used) = setup.run_loaded(
        cli,
        args.format,
        AnalysisHost::default(),
        |loaded, report| do_lint(args, &setup.lint_config, loaded, report),
    )?;

    if args.report_system_stats {
        let (analysis_host, file_map) = loaded.into_parts();
        Report::for_command(cli, args.format).write_system_stats(
            analysis_host,
            file_map,
            memory_used,
        )?;
    }

    result
}

/// Project discovery and lint configuration, shared by both backends.
struct LintSetup {
    timer: CommandTimer,
    memory_start: MemoryUsage,
    elp_config: ElpConfig,
    manifest: ProjectManifest,
    lint_config: LintConfig,
    query_config: BuckQueryConfig,
}

impl LintSetup {
    fn discover(args: &Lint, query_config: &BuckQueryConfig) -> Result<Self> {
        let timer = CommandTimer::new();
        let memory_start = MemoryUsage::now();

        // Discover the project manifest first so the lint config (`.elp_lint.toml`)
        // is resolved relative to the project root — the same root as the project
        // (`.elp.toml`) config, and consistent with the daemon and LSP server.
        let discover_config = DiscoverConfig::new(args.rebar, &args.profile);
        let (elp_config, manifest) = load::discover_manifest(&args.project, &discover_config)?;
        let root = load::project_root_dir(&manifest);

        let lint_config = read_lint_config_file(&root, args.config_file.as_deref())?;
        Ok(Self {
            timer,
            memory_start,
            elp_config,
            manifest,
            lint_config,
            query_config: *query_config,
        })
    }

    /// Loads the project into `host` and lints it with the shared timing,
    /// telemetry and memory accounting. The loaded state is returned for
    /// Legacy-only reporting.
    fn run_loaded<H: SourceHost>(
        &self,
        cli: &mut dyn Cli,
        format: Format,
        host: H,
        lint: impl FnOnce(&mut LoadResult<H>, &mut Report<'_>) -> Result<LintOutcome>,
    ) -> Result<(Result<LintOutcome>, LoadResult<H>, MemoryUsage)> {
        // We load the project after loading config, in case it bails with
        // errors. No point wasting time if the config is wrong.
        let mut loaded = load_project(
            &self.manifest,
            &self.elp_config,
            cli,
            &self.query_config,
            &self.lint_config,
            host,
        )?;

        telemetry::report_elapsed_time("lint operational", self.timer.start_time());
        #[cfg(buck_build)]
        let operation = self.timer.start_operation();

        let mut report = Report::for_command(cli, format);
        let result = lint(&mut loaded, &mut report);

        #[cfg(buck_build)]
        self.timer
            .report_done("lint done", Default::default(), Some(operation.finish()));

        let memory_end = MemoryUsage::now();
        let memory_used = memory_end - self.memory_start;

        Ok((result, loaded, memory_used))
    }
}

fn prepare_expanded_lint(
    args: &Lint,
    lint_config: &LintConfig,
    report: &mut Report<'_>,
) -> Result<DiagnosticsConfig> {
    let mut config = prepare_lint(args, lint_config, report)?;
    skip_expanded_erlang_service_diagnostics(&mut config, report)?;
    if config.diagnostic_filter.is_empty() {
        config.restrict_to_expanded_default_linters();
        report.info(EXPANDED_DEFAULT_LINTERS_WARNING)?;
    }
    Ok(config)
}

const EXPANDED_DEFAULT_LINTERS_WARNING: &str =
    "Warning: Expanded HIR runs only implemented native linters by default.";

/// Skip diagnostics from the Erlang service producer. `all` refers to that
/// producer's unprefixed codes. Expanded HIR can still report counterparts
/// such as `expanded:L1202`, which have separate diagnostic codes and filters.
fn skip_expanded_erlang_service_diagnostics(
    config: &mut DiagnosticsConfig,
    report: &mut Report<'_>,
) -> Result<()> {
    if !config.request_erlang_service_diagnostics {
        return Ok(());
    }
    let codes = if config.enabled.all_enabled() {
        "all".to_string()
    } else {
        config
            .enabled
            .codes()
            .filter(|code| matches!(code, diagnostics::DiagnosticCode::ErlangService(_)))
            .map(diagnostics::DiagnosticCode::as_code)
            .sorted()
            .join(", ")
    };
    report.info(&format!(
        "Warning: Erlang service diagnostics ({codes}) are not supported by the experimental Expanded HIR backend and are skipped."
    ))?;
    config.request_erlang_service_diagnostics = false;
    Ok(())
}

fn reject_unsupported_expanded_modes(args: &Lint) -> Result<()> {
    let unsupported = [
        (args.apply_fix, "--apply-fix"),
        (args.report_system_stats, "--report-system-stats"),
        (args.include_erlc_diagnostics, "--include-erlc-diagnostics"),
        (
            args.include_eqwalizer_diagnostics,
            "--include-eqwalizer-diagnostics",
        ),
    ];
    match unsupported.iter().find(|(set, _)| *set) {
        Some((_, flag)) => bail!("the Expanded HIR backend does not support {flag}"),
        None => Ok(()),
    }
}

pub fn do_lint(
    args: &Lint,
    lint_config: &LintConfig,
    loaded: &mut LoadResult,
    report: &mut Report<'_>,
) -> Result<LintOutcome> {
    let diagnostics_config = prepare_lint(args, lint_config, report)?;
    do_codemod(report, loaded, &diagnostics_config, args)
}

fn prepare_lint(
    args: &Lint,
    lint_config: &LintConfig,
    report: &mut Report<'_>,
) -> Result<DiagnosticsConfig> {
    if args.include_ct_diagnostics {
        report.human_info(
            "Warning: the --include-ct-diagnostics flag is deprecated and will be removed in an upcoming release. Common Test diagnostics are now always included.",
        )?;
    }
    if args.include_tests {
        report.human_info(
            "Warning: the --include-tests flag is deprecated and will be removed in an upcoming release. Diagnostics for test files are now always included.",
        )?;
    }
    if args.read_config {
        report.human_info(
            "Warning: the --read-config flag is deprecated and will be removed in an upcoming release. The project's .elp_lint.toml is now read by default.",
        )?;
    }

    if let Some(to) = &args.to {
        fs::create_dir_all(to)?
    };

    get_diagnostics_config(args, lint_config)
}

fn load_project<H: SourceHost>(
    manifest: &ProjectManifest,
    elp_config: &ElpConfig,
    cli: &mut dyn Cli,
    query_config: &BuckQueryConfig,
    lint_config: &LintConfig,
    host: H,
) -> Result<LoadResult<H>> {
    let mut loaded = load::load_project_from_manifest_into(
        cli,
        manifest,
        elp_config,
        LoadConfig::new(Mode::Server, *query_config),
        host,
    )?;

    elp::apply_lint_config(&mut *loaded.analysis_host, lint_config);

    Ok(loaded)
}

fn canonicalize_or_keep(path: &Path) -> PathBuf {
    dunce::canonicalize(path)
        .ok()
        .unwrap_or_else(|| path.to_path_buf())
}

/// The analysis reads `elp lint` needs, on either selected backend.
trait LintAnalysis: LintSource + Clone + Send + 'static {
    fn module_index(&self, project: Project) -> Cancellable<Arc<ModuleIndex>>;
    fn include_file_index(&self, project: Project) -> Cancellable<Arc<IncludeFileIndex>>;
    fn module_file_id(&self, project: Project, module: &str) -> Cancellable<Option<FileId>>;
    fn file_app_name(&self, file_id: FileId) -> Cancellable<Option<AppName>>;
    fn file_app_type(&self, file_id: FileId) -> Cancellable<Option<AppType>>;
    fn file_kind(&self, file_id: FileId) -> Cancellable<FileKind>;
    /// One file's diagnostics; `Err` is a failure that must not read as clean.
    fn lint_file(
        &self,
        config: &DiagnosticsConfig,
        file_id: FileId,
        name: &str,
        args: &Lint,
    ) -> Result<FileDiagnostics>;
}

impl LintAnalysis for Analysis {
    fn module_index(&self, project: Project) -> Cancellable<Arc<ModuleIndex>> {
        Analysis::module_index(self, project)
    }
    fn include_file_index(&self, project: Project) -> Cancellable<Arc<IncludeFileIndex>> {
        Analysis::include_file_index(self, project)
    }
    fn module_file_id(&self, project: Project, module: &str) -> Cancellable<Option<FileId>> {
        Analysis::module_file_id(self, project, module)
    }
    fn file_app_name(&self, file_id: FileId) -> Cancellable<Option<AppName>> {
        Analysis::file_app_name(self, file_id)
    }
    fn file_app_type(&self, file_id: FileId) -> Cancellable<Option<AppType>> {
        Analysis::file_app_type(self, file_id)
    }
    fn file_kind(&self, file_id: FileId) -> Cancellable<FileKind> {
        Analysis::file_kind(self, file_id)
    }

    fn lint_file(
        &self,
        config: &DiagnosticsConfig,
        file_id: FileId,
        name: &str,
        args: &Lint,
    ) -> Result<FileDiagnostics> {
        Ok(FileDiagnostics {
            result: do_diagnostics_one(self, config, file_id, name, args)
                .ok()
                .flatten(),
            failure: None,
        })
    }
}

impl LintAnalysis for ExpandedAnalysis {
    fn module_index(&self, project: Project) -> Cancellable<Arc<ModuleIndex>> {
        ExpandedAnalysis::module_index(self, project)
    }
    fn include_file_index(&self, project: Project) -> Cancellable<Arc<IncludeFileIndex>> {
        ExpandedAnalysis::include_file_index(self, project)
    }
    fn module_file_id(&self, project: Project, module: &str) -> Cancellable<Option<FileId>> {
        ExpandedAnalysis::module_file_id(self, project, module)
    }
    fn file_app_name(&self, file_id: FileId) -> Cancellable<Option<AppName>> {
        ExpandedAnalysis::file_app_name(self, file_id)
    }
    fn file_app_type(&self, file_id: FileId) -> Cancellable<Option<AppType>> {
        ExpandedAnalysis::file_app_type(self, file_id)
    }
    fn file_kind(&self, file_id: FileId) -> Cancellable<FileKind> {
        ExpandedAnalysis::file_kind(self, file_id)
    }

    fn lint_file(
        &self,
        config: &DiagnosticsConfig,
        file_id: FileId,
        name: &str,
        _args: &Lint,
    ) -> Result<FileDiagnostics> {
        if config.request_erlang_service_diagnostics {
            bail!("the Expanded HIR backend does not support erlang service diagnostics");
        }
        let (native, failure) = self
            .native_diagnostics(config, &DiagnosticsTrigger::Cli, file_id)
            .map_err(|_| anyhow::anyhow!("Expanded lint of {name} was cancelled"))?
            .with_context(|| format!("Expanded lint of {name}"))?;
        let mut diagnostics = DiagnosticCollection::default();
        diagnostics.set_native(file_id, native);
        Ok(FileDiagnostics {
            result: (!diagnostics.is_empty()).then(|| (name.to_string(), file_id, diagnostics)),
            failure: failure
                .map(|error| anyhow::Error::new(error).context(format!("Expanded lint of {name}"))),
        })
    }
}

fn run_diagnostics_parallel<L: LintAnalysis>(
    report: &mut Report<'_>,
    analysis: &L,
    config: &DiagnosticsConfig,
    args: &Lint,
    files: Vec<(String, FileId)>,
    modules: &[String],
) -> Result<CollectedDiagnostics> {
    // Sort biggest modules first to reduce long-tail in parallel processing
    let mut files = files;
    elp_ide::sort_by_size_descending(&mut files, |(_, file_id)| {
        analysis.file_text(*file_id).map(|t| t.len()).unwrap_or(0)
    });

    // Create a channel for streaming results
    let (tx, rx) = unbounded();

    let pb = report.progress(files.len() as u64, "Linting");
    let pb_clone = pb.clone();

    let analysis_clone = analysis.clone();
    let config_clone = config.clone();
    let args_clone = args.clone();

    let join_handle = thread::spawn(move || {
        files
            .into_iter()
            .par_bridge()
            .map_with(
                (analysis_clone, tx, pb_clone),
                |(db, tx, pb), (module_name, file_id)| {
                    match db.lint_file(&config_clone, file_id, &module_name, &args_clone) {
                        Ok(FileDiagnostics { result, failure }) => {
                            if let Some(result) = result {
                                let _ = tx.send(Ok(result));
                            }
                            if let Some(error) = failure {
                                let _ = tx.send(Err(error));
                            }
                        }
                        Err(err) => {
                            let _ = tx.send(Err(err));
                        }
                    }
                    pb.inc(1);
                },
            )
            .for_each(|_| {}); // Consume the iterator
    });

    let mut results = Vec::new();
    let mut outcome = DiagnosticOutcome::default();
    let mut failure = None;

    for result in rx {
        let result = match result {
            Ok(result) => result,
            Err(err) => {
                failure.get_or_insert(err);
                continue;
            }
        };
        if !args.skip_stream_print() {
            outcome.merge(report_diagnostic_result(
                report, analysis, config, args, modules, &result,
            )?);
        }
        results.push(result);
    }

    join_handle
        .join()
        .expect("Failed to join diagnostics thread");
    pb.finish();

    Ok(CollectedDiagnostics {
        result: (results, outcome),
        failure,
    })
}

fn do_diagnostics_all<L: LintAnalysis>(
    report: &mut Report<'_>,
    analysis: &L,
    project: &Project,
    config: &DiagnosticsConfig,
    args: &Lint,
    modules: &[String],
) -> Result<CollectedDiagnostics> {
    let module_index = analysis.module_index(*project).unwrap();

    let ignored_apps: FxHashSet<Option<Option<AppName>>> = args
        .ignore_app
        .iter()
        .map(|name| Some(Some(AppName(name.to_string()))))
        .collect();
    let app_name = args.app.as_ref().map(|name| AppName(name.to_string()));

    // Canonicalize the path filter if provided
    let path_filter: Option<std::path::PathBuf> =
        args.path.as_ref().map(|p| canonicalize_or_keep(p));

    let should_lint = |file_id: FileId| -> bool {
        if let Some(ref filter_path) = path_filter {
            match analysis.file_path(file_id).as_path() {
                Some(path) => {
                    if !canonicalize_or_keep(path.as_ref()).starts_with(filter_path) {
                        return false;
                    }
                }
                None => return false,
            }
        }
        if analysis
            .module_name(file_id)
            .unwrap()
            .is_some_and(|module_name| otp_module_to_ignore(module_name.as_str()))
        {
            return false;
        }
        // e.g. Common Test suite data, which the header enumeration below
        // would otherwise pick up.
        if matches!(
            analysis.file_kind(file_id).ok(),
            Some(FileKind::OutsideProjectModel | FileKind::Fixture)
        ) {
            return false;
        }
        if matches!(analysis.file_app_type(file_id), Ok(Some(app_type)) if app_type.is_dep()) {
            return false;
        }
        if ignored_apps.contains(&analysis.file_app_name(file_id).ok()) {
            return false;
        }
        if let Some(ref app) = app_name {
            match analysis.file_app_name(file_id).ok() {
                Some(Some(file_app)) if &file_app == app => {}
                _ => return false,
            }
        }
        true
    };

    // Collect modules into an owned vector, pre-filtering by path, app, etc.
    let project_modules: Vec<(String, FileId)> = module_index
        .iter_own()
        .filter(|&(_name, file_id)| should_lint(file_id))
        .map(|(name, file_id)| (name.as_str().to_string(), file_id))
        .collect();

    // Header files have no module index entry, so enumerate them from the
    // include file index. Unlike `iter_own()` above, that index spans OTP and
    // the dependencies too, hence the explicit `AppType::Project`. Collected by
    // `FileId` so a header reachable under two paths is still linted once.
    let headers: FxHashSet<FileId> = analysis
        .include_file_index(*project)
        .unwrap()
        .path_to_file_id
        .values()
        .copied()
        .filter(|file_id| {
            analysis.file_app_type(*file_id).ok() == Some(Some(AppType::Project))
                && should_lint(*file_id)
        })
        .collect();

    let mut files = project_modules;
    files.extend(
        headers
            .into_iter()
            .map(|file_id| (file_label(analysis, file_id), file_id)),
    );

    run_diagnostics_parallel(report, analysis, config, args, files, modules)
}

fn do_diagnostics_one(
    db: &Analysis,
    config: &DiagnosticsConfig,
    file_id: FileId,
    name: &str,
    args: &Lint,
) -> Result<Option<(String, FileId, DiagnosticCollection)>> {
    let mut diagnostics = DiagnosticCollection::default();
    let native = db.native_diagnostics(config, &DiagnosticsTrigger::Cli, &vec![], file_id)?;
    diagnostics.set_native(file_id, native);
    if args.include_erlc_diagnostics || config.request_erlang_service_diagnostics {
        let erlang_service =
            db.erlang_service_diagnostics(file_id, config, RemoveElpReported::Yes)?;
        for (file_id, diags) in erlang_service {
            diagnostics.set_erlang_service(file_id, diags);
        }
    }
    if args.include_eqwalizer_diagnostics {
        if args.check_eqwalize_all {
            let project = db.project(file_id).unwrap().unwrap();
            let max_tasks = elp_project_model::EqwalizerConfig::default().max_tasks;
            if let Some(diags) = db
                .eqwalizer_diagnostics_by_project(project, vec![file_id], max_tasks)
                .unwrap()
            {
                diagnostics.set_eqwalizer_project(diags);
            }
        }
        if let Some(diags) = db.eqwalizer_diagnostics_for_file(file_id).unwrap() {
            diagnostics.set_eqwalizer(file_id, diags);
        }
    }

    if !diagnostics.is_empty() {
        let res = (name.to_string(), file_id, diagnostics);
        Ok(Some(res))
    } else {
        Ok(None)
    }
}

// ---------------------------------------------------------------------

/// The label a file is reported under. Modules are identified by their module
/// name, anything else — a header file, in particular — by its path relative
/// to the project root, since header basenames are not unique across a project.
fn file_label(analysis: &impl LintSource, file_id: FileId) -> String {
    if let Ok(Some(name)) = analysis.module_name(file_id) {
        return name.as_str().to_string();
    }
    let vfs_path = &analysis.file_path(file_id);
    match analysis.project_root(file_id) {
        Ok(Some(project_root)) => reporting::get_relative_path(&project_root, vfs_path)
            .to_string_lossy()
            .to_string(),
        _ => vfs_path.to_string(),
    }
}

/// Resolve user-specified targets (`--module` or `--file`) to file IDs,
/// paired with the label to report them under.
///
/// Returns `None` when no specific targets were requested (i.e. lint all),
/// or `Some(files)` when the user expressed intent to select files — even
/// if the resulting vec is empty because every target was skipped.
fn resolve_target_files<L: LintAnalysis>(
    analysis: &L,
    project: Project,
    file_id_of: &dyn Fn(&VfsPath) -> Option<FileId>,
    args: &Lint,
    report: &mut Report<'_>,
) -> Result<Option<Vec<(FileId, String)>>> {
    let mut file_ids: Vec<FileId> = vec![];
    let user_selected_targets;
    if !args.modules.is_empty() {
        user_selected_targets = true;
        for module in &args.modules {
            if let Some(file_id) = analysis.module_file_id(project, module)? {
                file_ids.push(file_id);
                report.human_line(format_args!("module specified: {module}"))?;
            } else {
                log::warn!("Module not found, skipping: {module}");
            }
        }
    } else if !args.file.is_empty() {
        user_selected_targets = true;
        for file_name in &args.file {
            report.human_line(format_args!("file specified: {}", file_name.display()))?;
            let canonicalized = dunce::canonicalize(file_name).with_context(|| {
                format!(
                    "invalid --file path '{}': relative paths are resolved from the current working directory; pass an existing relative path or an absolute path",
                    file_name.display()
                )
            })?;
            let path_buf = Utf8PathBuf::from_path_buf(canonicalized).map_err(|path| {
                anyhow::anyhow!(
                    "invalid --file path '{}': resolved path '{}' is not valid UTF-8",
                    file_name.display(),
                    path.display()
                )
            })?;
            let path = AbsPath::assert(&path_buf);
            let path = path.as_os_str().to_str().with_context(|| {
                format!(
                    "invalid --file path '{}': resolved path is not valid UTF-8",
                    file_name.display()
                )
            })?;
            if let Some(file_id) = file_id_of(&VfsPath::new_real_path(path.to_string())) {
                file_ids.push(file_id);
            } else {
                // Do not let this pass silently: an unlinted file is otherwise
                // indistinguishable from a file with no diagnostics. It goes to
                // `info` rather than stdout so that `--format json` emits only
                // JSON on stdout, for the benefit of the callers parsing it.
                report.info(&format!(
                    "File not found in project, skipping: {}",
                    file_name.display()
                ))?;
            }
        }
    } else {
        user_selected_targets = false;
    }

    let resolved = file_ids
        .into_iter()
        .map(|file_id| (file_id, file_label(analysis, file_id)))
        .collect();

    if user_selected_targets {
        Ok(Some(resolved))
    } else {
        Ok(None)
    }
}

/// Runs the requested files' diagnostics, streaming reports unless deferred.
fn collect_diagnostics<L: LintAnalysis>(
    report: &mut Report<'_>,
    analysis: &L,
    project: Project,
    file_id_of: &dyn Fn(&VfsPath) -> Option<FileId>,
    diagnostics_config: &DiagnosticsConfig,
    args: &Lint,
) -> Result<CollectedDiagnostics> {
    let maybe_files = resolve_target_files(analysis, project, file_id_of, args, report)?;

    if let Some(files) = maybe_files {
        // User specified --module or --file: only process the resolved
        // targets. If every target was skipped the vec is empty and we
        // intentionally do *not* fall back to a full analysis.
        // Verify app membership to preserve existing behaviour.
        if let Some(app) = &args.app {
            let expected_app = AppName(app.to_string());
            for (file_id, name) in &files {
                if let Ok(Some(file_app)) = analysis.file_app_name(*file_id)
                    && file_app != expected_app
                {
                    panic!("Module {name} does not belong to app {app}")
                }
            }
        }
        let modules = files
            .into_iter()
            .map(|(file_id, name)| (name, file_id))
            .collect();
        run_diagnostics_parallel(
            report,
            analysis,
            diagnostics_config,
            args,
            modules,
            &args.modules,
        )
    } else {
        // No specific targets requested: lint all project files.
        do_diagnostics_all(
            report,
            analysis,
            &project,
            diagnostics_config,
            args,
            &args.modules,
        )
    }
}

/// Reports results deferred by `--no-stream`, sorted by label.
fn report_collected<L: LintAnalysis>(
    report: &mut Report<'_>,
    analysis: &L,
    diagnostics_config: &DiagnosticsConfig,
    args: &Lint,
    mut initial_diags: Vec<(String, FileId, DiagnosticCollection)>,
    mut primary_outcome: DiagnosticOutcome,
) -> Result<DiagnosticsResult> {
    if args.no_stream && !args.apply_fix && !initial_diags.is_empty() {
        initial_diags.sort_by(|(a, _, _), (b, _, _)| a.cmp(b));
        for result in &initial_diags {
            primary_outcome.merge(report_diagnostic_result(
                report,
                analysis,
                diagnostics_config,
                args,
                &args.modules,
                result,
            )?);
        }
    }
    Ok((initial_diags, primary_outcome))
}

/// Collects and reports diagnostics on either backend. Fixes are applied
/// afterwards by the Legacy-only `--apply-fix` step in `do_codemod`.
fn lint_and_report<H>(
    report: &mut Report<'_>,
    loaded: &LoadResult<H>,
    diagnostics_config: &DiagnosticsConfig,
    args: &Lint,
) -> Result<DiagnosticsResult>
where
    H: SourceHost,
    H::Analysis: LintAnalysis,
{
    let analysis = loaded.analysis();
    let file_id_of = |path: &VfsPath| loaded.file_id(path);
    let CollectedDiagnostics {
        result: (initial_diags, primary_outcome),
        failure,
    } = collect_diagnostics(
        report,
        &analysis,
        loaded.project_input,
        &file_id_of,
        diagnostics_config,
        args,
    )?;
    let (initial_diags, primary_outcome) = report_collected(
        report,
        &analysis,
        diagnostics_config,
        args,
        initial_diags,
        primary_outcome,
    )?;
    if let Some(err) = failure {
        return Err(err);
    }
    if !args.apply_fix && !primary_outcome.seen_diagnostics {
        report.human_line(format_args!("No diagnostics reported"))?;
    }
    Ok((initial_diags, primary_outcome))
}

pub fn do_codemod(
    report: &mut Report<'_>,
    loaded: &mut LoadResult,
    diagnostics_config: &DiagnosticsConfig,
    args: &Lint,
) -> Result<LintOutcome> {
    // `lint_and_report` frees its analysis before we apply lints. To apply
    // lints recursively, we need to update the underlying analysis_host,
    // which will deadlock if there is still an active analysis().
    let (initial_diags, mut primary_outcome) =
        lint_and_report(report, loaded, diagnostics_config, args)?;

    if args.apply_fix {
        if diagnostics_config.diagnostic_filter.is_empty() {
            bail!(
                "We cannot apply fixes if all diagnostics enabled. Perhaps provide --diagnostic-filter"
            );
        }

        let min_severity = args.severity.map(arg_severity);
        let mut filtered_diags = {
            let analysis = loaded.analysis();
            filter_diagnostics(
                Some(&analysis),
                &args.modules,
                Some(&diagnostics_config.enabled),
                &initial_diags,
                &FxHashSet::default(),
                min_severity,
            )?
        };

        if filtered_diags.is_empty() {
            report.human_line(format_args!("No diagnostics reported"))?;
        } else {
            filtered_diags.sort_by(|(a, _, _), (b, _, _)| a.cmp(b));
            // Drop the analysis guard before `Lints` mutably borrows the host.
            {
                let analysis = loaded.analysis();
                primary_outcome.merge(report_filtered_diagnostics(
                    report,
                    &analysis,
                    args,
                    &filtered_diags,
                )?);
            }

            let mut changed_files = FxHashSet::default();
            let mut lints = Lints::new(
                &mut loaded.analysis_host,
                diagnostics_config,
                args,
                &mut changed_files,
                filtered_diags,
            );
            if let Err(err) = lints.apply_relevant_fixes(report) {
                report.info(&format!("Apply fix failed: {err:#}")).ok();
            }
        }
    }

    Ok(primary_outcome.into_lint_outcome())
}

fn report_diagnostic_result(
    report: &mut Report<'_>,
    analysis: &impl LintSource,
    config: &DiagnosticsConfig,
    args: &Lint,
    modules: &[String],
    result: &(String, FileId, DiagnosticCollection),
) -> Result<DiagnosticOutcome> {
    let min_severity = args.severity.map(arg_severity);
    let Ok(filtered) = filter_diagnostics(
        None,
        modules,
        Some(&config.enabled),
        std::slice::from_ref(result),
        &FxHashSet::default(),
        min_severity,
    ) else {
        return Ok(DiagnosticOutcome::default());
    };
    report_filtered_diagnostics(report, analysis, args, &filtered)
}

fn report_filtered_diagnostics(
    report: &mut Report<'_>,
    analysis: &impl LintSource,
    args: &Lint,
    filtered: &[(String, FileId, Vec<diagnostics::Diagnostic>)],
) -> Result<DiagnosticOutcome> {
    let mut outcome = DiagnosticOutcome::default();
    for (name, file_id, diagnostics) in filtered {
        if diagnostics.is_empty() {
            continue;
        }
        outcome.seen_diagnostics = true;
        outcome.should_fail |= diagnostics.iter().any(|diagnostic| {
            args.format
                .diagnostic_counts_as_error(diagnostic.severity(args.uses_cli_severity()))
        });
        if !args.print_diags {
            report.write_lint_count(name, diagnostics.len())?;
            continue;
        }

        let vfs_path = &analysis.file_path(*file_id);
        let root_path = &analysis
            .project_root(*file_id)
            .unwrap_or_else(|_| panic!("could not find the project root"))
            .unwrap_or_else(|| panic!("could not find the project root"));
        let relative_path = reporting::get_relative_path(root_path, vfs_path);
        report.write_lint_diagnostics(
            IdeDiagnosticContext {
                analysis,
                file_id: *file_id,
                path: Some(&relative_path),
                use_cli_severity: args.uses_cli_severity(),
                arc_patch: args.arc_patch,
            },
            diagnostics,
        )?;
    }
    Ok(outcome)
}

fn get_diagnostics_config(args: &Lint, lint_config: &LintConfig) -> Result<DiagnosticsConfig> {
    let cfg = DiagnosticsConfig::default()
        .configure_diagnostics(
            lint_config,
            &args.diagnostic_filter,
            &args.diagnostic_ignore,
        )?
        .set_include_generated(args.include_generated)
        .set_experimental(args.experimental_diags)
        .set_include_suppressed(args.include_suppressed)
        .set_include_fixes(args.apply_fix || args.arc_patch)
        .set_use_cli_severity(args.uses_cli_severity())
        .set_recursive(args.recursive);
    Ok(cfg)
}

fn filter_diagnostics<'a>(
    db: Option<&Analysis>,
    modules: &[String],
    allowed_diagnostics: Option<&EnabledDiagnostics>,
    diags: &'a [(String, FileId, DiagnosticCollection)],
    changed_forms: &FxHashSet<InFile<FormIdx>>,
    min_severity: Option<diagnostics::Severity>,
) -> Result<Vec<(String, FileId, Vec<diagnostics::Diagnostic>)>> {
    // The initial set of diagnostics is filtered with a `Some` value
    // for allowed_diagnostics. Thereafter, during the simplification
    // stage, it is called with `None`.  This means
    // `Category::SimplificationRule` is always enabled for that
    // usage.
    Ok(diags
        .iter()
        .cloned()
        .filter_map(|(m, file_id, ds)| {
            if modules.is_empty() || modules.contains(&m) {
                let ds2 = ds
                    .diagnostics_for(file_id)
                    .iter()
                    .filter(|d| {
                        // Form lookup needs Legacy HIR, and only constrains
                        // recursive fixing once forms have changed.
                        let form_id = || {
                            db.and_then(|db| get_form_id_at_offset(db, file_id, d.range.start()))
                                .map(|form_id| InFile::new(file_id, form_id))
                        };
                        diagnostic_is_allowed(d, allowed_diagnostics)
                            && (changed_forms.is_empty() || check_changes(changed_forms, form_id()))
                            && meets_severity_threshold(d.severity, min_severity)
                    })
                    .cloned()
                    .collect::<Vec<diagnostics::Diagnostic>>();
                if !ds2.is_empty() {
                    Some((m, file_id, ds2))
                } else {
                    None
                }
            } else {
                None
            }
        })
        .collect::<Vec<_>>())
}

fn diagnostic_is_allowed(
    d: &diagnostics::Diagnostic,
    allowed_diagnostics: Option<&EnabledDiagnostics>,
) -> bool {
    // Syntax errors should always be reported, even when filtering for specific diagnostics
    if d.code.is_syntax_error() {
        return true;
    }
    if let Some(allowed_codes) = allowed_diagnostics {
        allowed_codes.contains(&d.code)
    } else {
        d.has_category(diagnostics::Category::SimplificationRule)
    }
}

// No changes mean no constraint, so the condition passes. If there
// are changes, the given line must be in at least one of the changed
// ranges.
fn check_changes(
    changed_forms: &FxHashSet<InFile<FormIdx>>,
    form_id: Option<InFile<FormIdx>>,
) -> bool {
    changed_forms.is_empty()
        || form_id
            .map(|form_id| changed_forms.contains(&form_id))
            .unwrap_or(false)
}

struct Lints<'a> {
    analysis_host: &'a mut AnalysisHost,
    cfg: &'a DiagnosticsConfig,
    args: &'a Lint,
    changed_files: &'a mut FxHashSet<FileId>,
    diags: FxHashMap<FileId, (String, Vec<diagnostics::Diagnostic>)>,
    changed_forms: FxHashSet<InFile<FormIdx>>,
}

#[derive(Debug)]
struct FixResult {
    file_id: FileId,
    name: String,
    source: String,
    changes: Vec<DiffRange>, // Valid in FixResult.source field
    diff: Option<String>,
}

const LINT_APPLICATION_RECURSION_LIMIT: i32 = 250;

impl<'a> Lints<'a> {
    pub fn new(
        analysis_host: &'a mut AnalysisHost,
        cfg: &'a DiagnosticsConfig,
        args: &'a Lint,
        changed_files: &'a mut FxHashSet<FileId>,
        diags: Vec<(String, FileId, Vec<diagnostics::Diagnostic>)>,
    ) -> Lints<'a> {
        let diags_by_file_id = diagnostics_by_file_id(&diags);
        let mut changed_forms = FxHashSet::default();
        for (_name, file_id, diags) in &diags {
            for diag in diags {
                if let Some(form_id) =
                    get_form_id_at_offset(&analysis_host.analysis(), *file_id, diag.range.start())
                {
                    changed_forms.insert(InFile::new(*file_id, form_id));
                }
            }
        }
        Lints {
            analysis_host,
            cfg,
            args,
            changed_files,
            diags: diags_by_file_id,
            changed_forms,
        }
    }

    // For now we assume that the surrounding codemod environment is
    // invoking this one file at a time.
    fn apply_relevant_fixes(&mut self, report: &mut Report<'_>) -> Result<()> {
        let mut recursion_limit = LINT_APPLICATION_RECURSION_LIMIT;
        loop {
            let changes = self.apply_diagnostics_fixes(report)?;
            if changes.is_empty() {
                break;
            }
            if recursion_limit <= 0 {
                bail!(
                    "Hit recursion limit ({}) while applying fixes",
                    LINT_APPLICATION_RECURSION_LIMIT
                );
            }
            recursion_limit -= 1;

            let mut new_diags = Vec::new();
            for FixResult {
                file_id,
                name,
                source,
                changes,
                diff: _,
            } in changes
            {
                self.analysis_host.set_file_text(file_id, Arc::from(source));
                if self.args.check_eqwalize_all {
                    report.info("Running eqwalize-all to check for knock-on problems.")?;
                }
                let diags = {
                    let analysis = self.analysis_host.analysis();
                    do_diagnostics_one(&analysis, self.cfg, file_id, &name, self.args)?
                };
                let err_in_diags = diags.iter().any(|(_, file_id, diagnostics)| {
                    diagnostics
                        .diagnostics_for(*file_id)
                        .into_iter()
                        .any(|diagnostic| diagnostics::Severity::Error == diagnostic.severity)
                });
                if (self.args.with_check || self.args.check_eqwalize_all) && err_in_diags {
                    bail!("Applying change introduces an error diagnostic");
                }

                self.changed_files.insert(file_id);
                let changed_forms = {
                    let analysis = self.analysis_host.analysis();
                    changes
                        .iter()
                        .filter_map(|diff| form_from_diff(&analysis, file_id, diff))
                        .collect::<Vec<_>>()
                };
                self.changed_forms.extend(
                    changed_forms
                        .into_iter()
                        .map(|form_id| InFile::new(file_id, form_id)),
                );
                new_diags.extend(diags);
            }

            let new_diagnostics = {
                let analysis = self.analysis_host.analysis();
                filter_diagnostics(
                    Some(&analysis),
                    &[],
                    None,
                    &new_diags,
                    &self.changed_forms,
                    None,
                )?
            };
            self.diags = diagnostics_by_file_id(&new_diagnostics);
            if !self.diags.is_empty() {
                report.info("---------------------------------------------\n")?;
                report.info("New filtered diagnostics")?;
                let analysis = self.analysis_host.analysis();
                for (file_id, (name, diagnostics)) in &self.diags {
                    report.info(&format!("  {name}: {}", diagnostics.len()))?;
                    report.write_lint_diagnostics(
                        IdeDiagnosticContext {
                            analysis: &analysis,
                            file_id: *file_id,
                            path: None,
                            use_cli_severity: self.args.uses_cli_severity(),
                            arc_patch: false,
                        },
                        diagnostics,
                    )?;
                }
            }
            if !self.args.recursive {
                break;
            }
        }

        let failures = self
            .changed_files
            .iter()
            .filter_map(|file_id| self.write_fix_result(*file_id).err())
            .map(|err| format!("{err:#}"))
            .sorted()
            .collect::<Vec<_>>();
        if !failures.is_empty() {
            bail!(
                "{} of {} fixed files could not be written:\n  {}",
                failures.len(),
                self.changed_files.len(),
                failures.join("\n  ")
            );
        }
        Ok(())
    }

    fn apply_diagnostics_fixes(&self, report: &mut Report<'_>) -> Result<Vec<FixResult>> {
        let mut changes = Vec::new();
        for (file_id, (name, diagnostics)) in &self.diags {
            let results = if self.args.one_shot {
                self.apply_all_fixes(name, diagnostics, *file_id, report)
            } else {
                self.apply_fixes(name, diagnostics, *file_id, report)
            };
            if let Ok(results) = results {
                changes.extend(results);
            }
        }
        Ok(changes)
    }

    /// Filter fixes based on --ignore-fix-only and --fixme-fix-only flags
    fn filter_fix_by_group(&self, fix: &Assist) -> bool {
        if self.args.ignore_fix_only {
            fix.group == Some(GroupLabel::ignore())
        } else if self.args.fixme_fix_only {
            fix.group == Some(GroupLabel::fixme())
        } else {
            fix.group != Some(GroupLabel::ignore()) && fix.group != Some(GroupLabel::fixme())
        }
    }

    /// The fixes of `diagnostic` that pass the group filter, together with
    /// the one to apply: the one named by --fix-id, else the first.
    fn select_fix(
        &self,
        diagnostic: &diagnostics::Diagnostic,
        file_id: FileId,
    ) -> Result<(Vec<Assist>, Assist)> {
        let fixes = diagnostic.get_diagnostic_fixes(self.analysis_host.raw_database(), file_id);
        if fixes.is_empty() {
            bail!("No fixes in {:?}", diagnostic);
        }
        let candidates = fixes
            .into_iter()
            .filter(|fix| self.filter_fix_by_group(fix))
            .collect_vec();
        let selected = match &self.args.fix_id {
            Some(fix_id) => candidates.iter().find(|fix| fix.id.0 == fix_id),
            None => candidates.first(),
        };
        let Some(selected) = selected.cloned() else {
            bail!("No selectable fix in {:?}", diagnostic);
        };
        Ok((candidates, selected))
    }

    /// When a diagnostic offers several fixes, say which one is applied and
    /// how to select another.
    fn write_fix_choice(
        report: &mut Report<'_>,
        candidates: &[Assist],
        selected: &Assist,
    ) -> Result<()> {
        if candidates.len() < 2 {
            return Ok(());
        }
        report.human_line(format_args!(
            "Applying fix '{}' ({}). Available fixes, selectable with --fix-id:",
            selected.id.0, selected.label
        ))?;
        for fix in candidates {
            report.human_line(format_args!("  {}: {}", fix.id.0, fix.label))?;
        }
        Ok(())
    }

    /// Apply the selected fix of the first diagnostic that has one
    fn apply_fixes(
        &self,
        name: &String,
        diagnostics: &[diagnostics::Diagnostic],
        file_id: FileId,
        report: &mut Report<'_>,
    ) -> Result<Vec<FixResult>> {
        let Some((diagnostic, (candidates, fix))) = diagnostics
            .iter()
            .find_map(|diagnostic| Some((diagnostic, self.select_fix(diagnostic, file_id).ok()?)))
        else {
            bail!("No fixes in {:?}", diagnostics);
        };

        report.human_line(format_args!(
            "---------------------------------------------\n"
        ))?;
        report.human_line(format_args!("Applying fix in module '{name}' for"))?;
        let analysis = self.analysis_host.analysis();
        report.write_fix_diagnostic(
            IdeDiagnosticContext {
                analysis: &analysis,
                file_id,
                path: None,
                use_cli_severity: self.args.uses_cli_severity(),
                arc_patch: false,
            },
            diagnostic,
        )?;
        Self::write_fix_choice(report, &candidates, &fix)?;
        let changed = self.apply_one_fix(&fix, name).into_iter().collect_vec();
        for result in &changed {
            if let Some(unified) = &result.diff {
                _ = report.human_line(format_args!("{unified}"));
            }
        }
        Ok(changed)
    }

    /// Apply the selected fix of every diagnostic at once
    fn apply_all_fixes(
        &self,
        name: &String,
        diagnostics: &[diagnostics::Diagnostic],
        file_id: FileId,
        report: &mut Report<'_>,
    ) -> Result<Vec<FixResult>> {
        let fixes = diagnostics
            .iter()
            .filter_map(|diagnostic| {
                let (candidates, fix) = self.select_fix(diagnostic, file_id).ok()?;
                Some((diagnostic, candidates, fix))
            })
            .collect_vec();
        if fixes.is_empty() {
            bail!("No fixes in {:?}", diagnostics);
        }

        report.human_line(format_args!(
            "---------------------------------------------\n"
        ))?;
        let plural = if fixes.len() > 1 { "es" } else { "" };
        report.human_line(format_args!("Applying fix{plural} in module '{name}' for"))?;
        for (diagnostic, candidates, fix) in &fixes {
            let analysis = self.analysis_host.analysis();
            report.write_fix_diagnostic(
                IdeDiagnosticContext {
                    analysis: &analysis,
                    file_id,
                    path: None,
                    use_cli_severity: self.args.uses_cli_severity(),
                    arc_patch: false,
                },
                diagnostic,
            )?;
            Self::write_fix_choice(report, candidates, fix)?;
        }
        let source_change =
            Self::assists_to_source_change(&fixes.into_iter().map(|(_, _, fix)| fix).collect_vec());
        let changed = self
            .apply_one_source_change(&source_change, name)
            .into_iter()
            .collect_vec();
        for result in &changed {
            if let Some(unified) = &result.diff {
                _ = report.human_line(format_args!("{unified}"));
            }
        }
        Ok(changed)
    }

    fn assists_to_source_change(assists: &[Assist]) -> SourceChange {
        assists
            .iter()
            .filter_map(|a| a.source_change.as_ref())
            .map(|c| (*c).clone())
            .reduce(|acc, elem| acc.merge(elem))
            .unwrap_or(SourceChange::default())
    }

    /// Apply a single assist
    fn apply_one_fix(&self, fix: &Assist, name: &str) -> Option<FixResult> {
        let source_change = fix.source_change.as_ref()?;
        self.apply_one_source_change(source_change, name)
    }

    fn apply_one_source_change(
        &self,
        source_change: &SourceChange,
        name: &str,
    ) -> Option<FixResult> {
        let file_id = *source_change.source_file_edits.keys().next().unwrap();
        let mut actual = self
            .analysis_host
            .analysis()
            .file_text(file_id)
            .ok()?
            .to_string();
        let original_source = actual.clone();

        for edit in source_change.source_file_edits.values() {
            // The invariant for a `TextEdit` requires that they
            // disjoint and sorted by `delete`
            edit.apply(&mut actual);
        }
        let (diff, unified) = diff_from_textedit(&original_source, &actual);

        Some(FixResult {
            file_id,
            name: name.to_owned(),
            source: actual,
            changes: diff,
            diff: unified,
        })
    }

    fn write_fix_result(&self, file_id: FileId) -> Result<()> {
        let file_text = self.analysis_host.analysis().file_text(file_id)?;
        let vfs_path = &self.analysis_host.analysis().file_path(file_id);
        let file_path = vfs_path
            .as_path()
            .with_context(|| format!("Not an on-disk file, cannot write fix: {vfs_path}"))?;
        let to_path = match &self.args.to {
            // --to takes priority: mirror the project layout under the given
            // directory. Writing every file under its bare name would let two
            // apps holding a header of the same name clobber each other, with
            // the winner decided by iteration order.
            Some(to) => {
                let project_root = self.analysis_host.analysis().project_root(file_id)?;
                let relative = project_root
                    .as_ref()
                    .map(|project_root| reporting::get_relative_path(project_root, vfs_path))
                    // Outside any project root `get_relative_path` hands back
                    // the absolute path, and joining that would escape `to`.
                    .filter(|relative| relative.is_relative());
                match relative {
                    Some(relative) => to.join(relative),
                    None => to.join(
                        file_path
                            .file_name()
                            .with_context(|| format!("Path has no file name: {file_path}"))?,
                    ),
                }
            }
            // Default: write in-place
            None => PathBuf::from(file_path.as_os_str()),
        };
        let write = || -> Result<()> {
            if let Some(parent) = to_path.parent() {
                fs::create_dir_all(parent)?;
            }
            let mut output = File::create(&to_path)?;
            write!(output, "{file_text}")?;
            Ok(())
        };
        // One context for the whole write, so a failure names the file it was
        // for: `apply_relevant_fixes` reports these together.
        write().with_context(|| format!("could not write {}", to_path.display()))
    }
}

fn diagnostics_by_file_id(
    diags: &Vec<(String, FileId, Vec<diagnostics::Diagnostic>)>,
) -> std::collections::HashMap<
    FileId,
    (String, Vec<diagnostics::Diagnostic>),
    std::hash::BuildHasherDefault<fxhash::FxHasher>,
> {
    let mut diags_by_file_id: FxHashMap<FileId, (String, Vec<diagnostics::Diagnostic>)> =
        FxHashMap::default();
    for (name, file_id, diags) in diags {
        match diags_by_file_id.entry(*file_id) {
            Entry::Occupied(mut occupied) => {
                let v = occupied.get_mut();
                v.1.extend(diags.iter().cloned())
            }
            Entry::Vacant(vacant) => {
                vacant.insert((name.clone(), diags.clone()));
            }
        };
    }
    diags_by_file_id
}

/// Take the diff location, find the FormIdx of the enclosing form of its start position
fn form_from_diff(analysis: &Analysis, file_id: FileId, diff: &DiffRange) -> Option<FormIdx> {
    let line_index = analysis.line_index(file_id).ok()?;
    let pos = line_index.offset(LineCol {
        line: diff.after_start,
        col_utf16: 0,
    });
    let form_id = get_form_id_at_offset(analysis, file_id, pos)?;
    Some(form_id)
}

fn get_form_id_at_offset(
    analysis: &Analysis,
    file_id: FileId,
    offset: TextSize,
) -> Option<FormIdx> {
    let form_list = analysis.form_list(file_id).ok()?;
    let form = analysis
        .enclosing_form(FilePosition { file_id, offset })
        .ok()??;
    let form_id = form_list.find_form(&form)?;
    Some(form_id)
}

#[cfg(test)]
mod tests {
    use std::ffi::OsString;

    use clap::Parser;
    use elp::build::fixture;
    use elp::cli::Fake;
    use elp_ide::FunctionMatch;
    use elp_ide::diagnostics;
    use elp_ide::diagnostics::ErlangServiceConfig;
    use elp_ide::diagnostics::Lint;
    use elp_ide::diagnostics::LintsFromConfig;
    use elp_ide::diagnostics::ReplaceCall;
    use elp_ide::diagnostics::ReplaceCallAction;
    use elp_ide::diagnostics::Replacement;
    use elp_ide::elp_ide_db::diagnostic_code::BASE_URL;
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_project_model::test_fixture::fixture_abs_path;
    use expect_test::Expect;
    use expect_test::expect;
    use fxhash::FxHashMap;

    use super::LintConfig;
    use super::LintOutcome;
    use super::do_codemod;
    use super::resolve_target_files;
    use crate::args;
    use crate::args::Command;
    use crate::args::Format;
    use crate::reporting::Report;
    #[cfg(unix)]
    use crate::test_utils::capture_daemon_output;

    macro_rules! args_vec {
        ($($e:expr$(,)?)+) => {
            vec![$(OsString::from($e),)+]
        }
    }

    #[test]
    fn serde_serialize_lint_config() {
        let result = toml::to_string::<LintConfig>(&LintConfig {
            ad_hoc_lints: LintsFromConfig {
                lints: vec![Lint::ReplaceCall(ReplaceCall {
                    matcher: FunctionMatch::mf("mod_a", "func"),
                    action: ReplaceCallAction::Replace(Replacement::UseOk),
                })],
            },
            linters: FxHashMap::default(),
            erlang_service: ErlangServiceConfig {
                warnings_as_errors: true,
            },
            dynamic_calls: Default::default(),
            attribute_order: Default::default(),
            discouraged_type: Default::default(),
        })
        .unwrap();

        expect![[r#"
            [erlang_service]
            warnings_as_errors = true

            [[ad_hoc_lints.lints]]
            type = "ReplaceCall"

            [ad_hoc_lints.lints.matcher]
            type = "MF"
            module = "mod_a"
            name = "func"

            [ad_hoc_lints.lints.action]
            action = "Replace"
            type = "UseOk"

            [linters]

            [dynamic_calls]
            patterns = []

            [attribute_order]
            order = []

            [discouraged_type]
            types = []
        "#]]
        .assert_eq(&result);
    }

    #[test]
    fn serde_deserialize_lint_config() {
        let lint_config: LintConfig = toml::from_str(
            r#"[linters.cross_node_eval]
               enabled = true
             "#,
        )
        .unwrap();

        expect![[r#"
            LintConfig {
                erlang_service: ErlangServiceConfig {
                    warnings_as_errors: false,
                },
                ad_hoc_lints: LintsFromConfig {
                    lints: [],
                },
                linters: {
                    CrossNodeEval: LinterConfig {
                        is_enabled: Some(
                            true,
                        ),
                        severity: None,
                        include_tests: None,
                        include_generated: None,
                        include_headers: None,
                        experimental: None,
                        exclude_apps: None,
                        exclude_modules: None,
                        runs_on_save_only: None,
                        config: Some(
                            FunctionCallLinterConfig(
                                FunctionCallLinterConfig {
                                    include: None,
                                    exclude: None,
                                },
                            ),
                        ),
                    },
                },
                dynamic_calls: DynamicCallsConfig {
                    patterns: [],
                },
                attribute_order: AttributeOrderConfig {
                    order: [],
                },
                discouraged_type: DiscouragedTypeConfig {
                    types: [],
                },
            }
        "#]]
        .assert_debug_eq(&lint_config);
    }

    #[test]
    fn deserialize_attribute_order_config() {
        let lint_config: LintConfig = toml::from_str(
            r#"[attribute_order]
               order = ["module", "oncall", ["include", "include_lib"], "define"]
             "#,
        )
        .unwrap();
        expect![[r#"
            [
                Single(
                    "module",
                ),
                Single(
                    "oncall",
                ),
                Group(
                    [
                        "include",
                        "include_lib",
                    ],
                ),
                Single(
                    "define",
                ),
            ]
        "#]]
        .assert_debug_eq(&lint_config.attribute_order.order);
    }

    // ---------------------------------

    #[track_caller]
    fn run_lint_command(
        args_vec: Vec<OsString>,
        fixture: &str,
        exp_stdout: Expect,
        exp_stderr: Expect,
    ) {
        let mut loaded = fixture::load_result(fixture);

        let mut full_args = vec![std::ffi::OsString::from("elp")];
        full_args.extend(args_vec);
        let args = args::Args::try_parse_from(full_args).unwrap();
        let mut cli = Fake::default();

        if let Some(Command::Lint(mut lint)) = args.command {
            let lint_config = LintConfig::default();
            lint.normalize();
            let diagnostics_config = super::get_diagnostics_config(&lint, &lint_config).unwrap();
            {
                let mut report = Report::for_command(&mut cli, lint.format);
                do_codemod(&mut report, &mut loaded, &diagnostics_config, &lint).ok();
            }
            let (stdout, stderr) = cli.to_strings();
            let (stdout, stderr) = (
                stdout.replace(BASE_URL, "<BASE_URL>"),
                stderr.replace(BASE_URL, "<BASE_URL>"),
            );
            exp_stdout.assert_eq(&stdout);
            exp_stderr.assert_eq(&stderr);
        } else {
            panic!("expecting lint command");
        }
    }

    fn lint_outcome_from_fixture(args_vec: Vec<OsString>, fixture: &str) -> LintOutcome {
        let mut loaded = fixture::load_result(fixture);
        let output_dir = tempfile::tempdir().expect("temporary output directory should be created");
        let mut full_args = vec![std::ffi::OsString::from("elp")];
        full_args.extend(args_vec);
        full_args.push("--to".into());
        full_args.push(output_dir.path().as_os_str().to_owned());
        let args = args::Args::try_parse_from(full_args).expect("lint arguments should parse");
        let Some(Command::Lint(mut lint)) = args.command else {
            panic!("expecting lint command");
        };
        let mut cli = Fake::default();
        let lint_config = LintConfig::default();
        lint.normalize();
        let diagnostics_config = super::get_diagnostics_config(&lint, &lint_config)
            .expect("diagnostics config should be valid");

        {
            let mut report = Report::for_command(&mut cli, lint.format);
            do_codemod(&mut report, &mut loaded, &diagnostics_config, &lint)
                .expect("lint should complete")
        }
    }

    #[test]
    fn apply_fix_preserves_filtered_exit_semantics() {
        let fixture = r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcX(0) -> 0.

              unused_fun() -> ok.
        "#;

        let warning = lint_outcome_from_fixture(
            args_vec![
                "lint",
                "--module",
                "lints",
                "--diagnostic-filter",
                "L1230",
                "--apply-fix",
            ],
            fixture,
        );
        assert_eq_expected!(LintOutcome::Findings { has_errors: false }, warning);
        assert_eq_expected!(0, warning.process_exit_code());

        let error = lint_outcome_from_fixture(
            args_vec![
                "lint",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
                "--apply-fix",
            ],
            fixture,
        );
        assert_eq_expected!(LintOutcome::Findings { has_errors: true }, error);
        assert_eq_expected!(101, error.process_exit_code());

        let filtered_out = lint_outcome_from_fixture(
            args_vec![
                "lint",
                "--module",
                "lints",
                "--diagnostic-filter",
                "L1230",
                "--severity",
                "error",
                "--apply-fix",
            ],
            fixture,
        );
        assert_eq_expected!(LintOutcome::Clean, filtered_out);
        assert_eq_expected!(0, filtered_out.process_exit_code());
    }

    #[test]
    fn missing_relative_file_path_returns_actionable_error() {
        const MISSING_FILE: &str = "__elp_missing_lint_target__/missing.erl";

        let loaded = fixture::load_result(
            r#"
            //- /app_a/src/exists.erl app:app_a
              -module(exists).
            "#,
        );
        let args = args::Args::try_parse_from(["elp", "lint", "--file", MISSING_FILE])
            .expect("lint arguments should parse");
        let Some(Command::Lint(mut lint)) = args.command else {
            panic!("expecting lint command");
        };
        lint.normalize();
        let analysis = loaded.analysis();
        let mut cli = Fake::default();
        let mut report = Report::for_command(&mut cli, lint.format);

        let error = resolve_target_files(
            &analysis,
            loaded.project_input,
            &|path| loaded.file_id(path),
            &lint,
            &mut report,
        )
        .expect_err("a missing --file path should return an error");
        let message = format!("{error:#}");

        assert!(
            message.contains(&format!("invalid --file path '{MISSING_FILE}'")),
            "error should name the rejected path: {message}"
        );
        assert!(
            message.contains("relative paths are resolved from the current working directory"),
            "error should explain how relative paths are resolved: {message}"
        );
        assert!(
            message.contains("pass an existing relative path or an absolute path"),
            "error should suggest valid path forms: {message}"
        );
        assert!(
            error
                .chain()
                .skip(1)
                .any(|cause| cause.downcast_ref::<std::io::Error>().is_some()),
            "error should preserve the operating-system cause: {message}"
        );
    }

    #[test]
    fn lint_from_fixture() {
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcX(0) -> 0.
          "#,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:5:3-5:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        4:3-4:16: Mismatched clause name
            "#]],
            expect![""],
        );
    }

    #[test]
    fn lint_multiple_modules_from_fixture() {
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "first",
                "--module",
                "second",
                "--diagnostic-filter",
                "L1230",
            ],
            r#"
            //- /app_a/src/first.erl app:app_a
              -module(first).

              foo() -> ok.
            //- /app_a/src/second.erl app:app_a
              -module(second).

              bar() -> ok.
          "#,
            expect![[r#"
                module specified: first
                module specified: second
                Diagnostics reported:
                app_a/src/first.erl:3:3-3:6::[Warning] [L1230] function foo/0 is unused
                app_a/src/second.erl:3:3-3:6::[Warning] [L1230] function bar/0 is unused
            "#]],
            expect![""],
        );
    }

    #[test]
    fn choose_source_from_diag() {
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "L1230",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).

              foo() -> unknown:f().
          "#,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:3:3-3:6::[Warning] [L1230] function foo/0 is unused
            "#]],
            expect![""],
        );
    }

    #[test]
    fn syntax_errors_always_reported_with_diagnostic_filter() {
        // Syntax errors should always be reported,
        // even when a different diagnostic filter is specified.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "W0020",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).

              foo( -> ok.
        "#,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:3:7-3:8::[Error] [W0004] Missing ')'
            "#]],
            expect![""],
        );
    }

    #[test]
    fn lint_w0081_filter_audits_without_recursive() {
        // `--diagnostic-filter W0081` must produce a useful audit even
        // without `--recursive`. Its analysis depends on observing what other
        // linters fire, so the filter check in `should_run` and the
        // eligibility predicate are bypassed for it (via
        // `DiagnosticCode::requires_all_linters_to_run`). The CLI's
        // separate output filter then drops everything that isn't W0081
        // (or a syntax error) from the report, so the user gets a clean
        // W0081-only audit.
        run_lint_command(
            args_vec![
                "lint",
                "--module",
                "lints",
                "--diagnostic-filter",
                "W0081",
                "--experimental",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).

              % elp:ignore W0007
              foo() -> ok.
        "#,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:3:16-3:21::[Warning] [W0081] Redundant suppression: no `W0007 (trivial_match)` diagnostic in suppressed range
            "#]],
            expect![""],
        );
    }

    // The following tests share one fixture and differ only in which
    // `--diagnostic-filter` / `--diagnostic-ignore` flags are passed, to show
    // the 0 / 1 / many cases for each (plus their intersection). The fixture
    // emits several distinct diagnostic codes so the filtered output can be
    // compared against the unfiltered baseline.
    const DIAGNOSTIC_CODES_FIXTURE: &str = r#"
        //- /app_a/src/lints.erl app:app_a
          -module(lints).
          -export([head_mismatch/1]).

          -define(UNUSED, 1).

          head_mismatch(X) -> X;
          head_mismatcX(0) -> 0.

          unused_fun() -> ok.
      "#;

    #[test]
    fn diagnostic_filter_absent_reports_all_codes() {
        // No `--diagnostic-filter`: every enabled diagnostic is reported.
        run_lint_command(
            args_vec!["lint", "--no-stream", "--module", "lints"],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:4:11-4:17::[Warning] [W0002] Unused macro (UNUSED)
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
                app_a/src/lints.erl:9:3-9:13::[Warning] [L1230] function unused_fun/0 is unused
                app_a/src/lints.erl:2:12-2:27::[Error] [L1227] function head_mismatch/1 undefined
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_filter_single_keeps_only_that_code() {
        // A single `--diagnostic-filter` keeps only that one code.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
            ],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_filter_multiple_keeps_each_listed_code() {
        // Repeating `--diagnostic-filter` keeps the union of the listed codes
        // (here P1700 and L1230) while still dropping everything else.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
                "--diagnostic-filter",
                "L1230",
            ],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
                app_a/src/lints.erl:9:3-9:13::[Warning] [L1230] function unused_fun/0 is unused
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_ignore_absent_reports_all_codes() {
        // No `--diagnostic-ignore`: every enabled diagnostic is reported.
        run_lint_command(
            args_vec!["lint", "--no-stream", "--module", "lints"],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:4:11-4:17::[Warning] [W0002] Unused macro (UNUSED)
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
                app_a/src/lints.erl:9:3-9:13::[Warning] [L1230] function unused_fun/0 is unused
                app_a/src/lints.erl:2:12-2:27::[Error] [L1227] function head_mismatch/1 undefined
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_ignore_single_drops_only_that_code() {
        // A single `--diagnostic-ignore` drops only that code; the rest remain.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-ignore",
                "L1230",
            ],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:4:11-4:17::[Warning] [W0002] Unused macro (UNUSED)
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
                app_a/src/lints.erl:2:12-2:27::[Error] [L1227] function head_mismatch/1 undefined
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_ignore_multiple_drops_each_listed_code() {
        // Repeating `--diagnostic-ignore` drops each listed code (here L1230 and
        // W0002) while leaving every other diagnostic in the report.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-ignore",
                "L1230",
                "--diagnostic-ignore",
                "W0002",
            ],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
                app_a/src/lints.erl:2:12-2:27::[Error] [L1227] function head_mismatch/1 undefined
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_filter_and_ignore_intersection_ignore_wins() {
        // When a code is in BOTH --diagnostic-filter and --diagnostic-ignore, the
        // ignore wins and the code is dropped even though it was filtered for. Here
        // L1230 is both filtered-for and ignored, so it is dropped while the other
        // filtered code P1700 is still reported.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
                "--diagnostic-filter",
                "L1230",
                "--diagnostic-ignore",
                "L1230",
            ],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                Diagnostics reported:
                app_a/src/lints.erl:7:3-7:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        6:3-6:16: Mismatched clause name
            "#]],
            expect![""],
        );
    }

    #[test]
    fn diagnostic_filter_then_ignore_same_code_reports_nothing() {
        // The ignore winning does not void the filter: filtering for only L1230 and
        // then ignoring L1230 leaves nothing to report (the filter still restricts
        // to L1230, and the ignore then drops it).
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "L1230",
                "--diagnostic-ignore",
                "L1230",
            ],
            DIAGNOSTIC_CODES_FIXTURE,
            expect![[r#"
                module specified: lints
                No diagnostics reported
            "#]],
            expect![""],
        );
    }

    #[test]
    fn lint_path_filter() {
        // When --path is specified, only files under that path should be processed.
        // Here we have two apps with similar diagnostics, but we only want to lint app_a.
        // Note: The fixture creates absolute paths (e.g., /app_a/src/...), so we use
        // a full path that matches the fixture structure.
        run_lint_command(
            args_vec![
                "lint",
                "--no-stream",
                "--path",
                fixture_abs_path("/app_a").as_str(),
                "--diagnostic-filter",
                "P1700",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcX(0) -> 0.
            //- /app_b/src/other.erl app:app_b
              -module(other).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcY(0) -> 0.
        "#,
            expect![[r#"
                Diagnostics reported:
                app_a/src/lints.erl:5:3-5:16::[Error] [P1700] head mismatch 'head_mismatcX' vs 'head_mismatch'
                        4:3-4:16: Mismatched clause name
            "#]],
            expect![""],
        );
    }

    fn run_lint(
        diagnostic_filter: &str,
        format: Format,
        daemon: bool,
        print_diags: bool,
    ) -> (anyhow::Result<LintOutcome>, String, String) {
        let mut loaded = fixture::load_result(
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcX(0) -> 0.

              warning() -> unknown:f().
            "#,
        );
        let lint = super::Lint {
            modules: vec!["lints".to_string()],
            print_diags,
            format,
            diagnostic_filter: vec![diagnostic_filter.to_string()],
            ..super::Lint::default()
        };
        let lint_config = LintConfig::default();
        let diagnostics_config =
            super::get_diagnostics_config(&lint, &lint_config).expect("config should be valid");
        #[cfg(unix)]
        if daemon {
            return capture_daemon_output(|cli| {
                let mut report = Report::for_daemon(cli).expect("client should be connected");
                do_codemod(&mut report, &mut loaded, &diagnostics_config, &lint)
            });
        }
        #[cfg(not(unix))]
        assert!(!daemon, "daemon mode requires Unix");
        let mut cli = Fake::default();
        let result = {
            let mut report = Report::for_command(&mut cli, format);
            do_codemod(&mut report, &mut loaded, &diagnostics_config, &lint)
        };
        let (stdout, stderr) = cli.to_strings();
        (result, stdout, stderr)
    }

    #[test]
    fn lint_warning_preserves_human_explicit_and_implicit_exit_semantics() {
        let (human_result, human_output, _) = run_lint("L1230", Format::Human, false, true);
        let human_outcome = human_result.expect("human warnings should complete");
        assert_eq_expected!(0, human_outcome.process_exit_code());
        assert!(
            human_output.contains("[Warning]"),
            "human output should render the warning: {human_output}"
        );

        let (explicit_result, explicit_output, _) = run_lint("L1230", Format::Json, false, true);
        let explicit_outcome = explicit_result.expect("explicit JSON lint should complete");
        assert_eq_expected!(101, explicit_outcome.process_exit_code());
        assert!(
            explicit_output.trim_start().starts_with('{'),
            "explicit JSON output should stay structured: {explicit_output}"
        );

        let (implicit_result, implicit_output, _) =
            run_lint("L1230", Format::ImplicitJson, false, true);
        let implicit_outcome = implicit_result.expect("implicit JSON lint should complete");
        assert_eq_expected!(0, implicit_outcome.process_exit_code());
        assert!(
            implicit_output.trim_start().starts_with('{'),
            "implicit JSON output should stay structured: {implicit_output}"
        );
    }

    #[test]
    fn cli_severity_follows_requested_format() {
        let diagnostic = diagnostics::Diagnostic {
            severity: diagnostics::Severity::Warning,
            cli_severity: Some(diagnostics::Severity::Error),
            ..Default::default()
        };
        let severity_for = |format| {
            let args = super::Lint {
                format,
                use_cli_severity: true,
                ..super::Lint::default()
            };
            diagnostic.severity(args.uses_cli_severity())
        };

        assert_eq_expected!(diagnostics::Severity::Warning, severity_for(Format::Human));
        assert_eq_expected!(diagnostics::Severity::Error, severity_for(Format::Json));
        assert_eq_expected!(
            diagnostics::Severity::Error,
            severity_for(Format::ImplicitJson)
        );
    }

    #[test]
    fn no_diags_applies_failure_semantics_and_routes_structured_counts_out_of_band() {
        let (human_warning_result, human_warning_output, human_warning_info) =
            run_lint("L1230", Format::Human, false, false);
        let human_warning_outcome =
            human_warning_result.expect("human warning --no-diags should complete");
        assert_eq_expected!(0, human_warning_outcome.process_exit_code());
        let expected_human = "module specified: lints\nDiagnostics reported:\n  lints: 1\n";
        assert_eq_expected!(expected_human, human_warning_output.as_str());
        assert_eq_expected!("", human_warning_info.as_str());

        let (human_error_result, human_error_output, human_error_info) =
            run_lint("P1700", Format::Human, false, false);
        let human_error_outcome =
            human_error_result.expect("human error --no-diags should complete");
        assert_eq_expected!(101, human_error_outcome.process_exit_code());
        assert_eq_expected!(expected_human, human_error_output.as_str());
        assert_eq_expected!("", human_error_info.as_str());

        let (json_result, json_output, json_info) = run_lint("L1230", Format::Json, false, false);
        let json_outcome = json_result.expect("JSON --no-diags should complete");
        assert_eq_expected!(101, json_outcome.process_exit_code());
        assert_eq_expected!("", json_output.as_str());
        assert_eq_expected!("  lints: 1\n", json_info.as_str());

        #[cfg(unix)]
        {
            let (daemon_result, daemon_output, daemon_info) =
                run_lint("L1230", Format::Json, true, false);
            let daemon_outcome = daemon_result.expect("daemon --no-diags should complete");
            assert_eq_expected!(101, daemon_outcome.process_exit_code());
            assert_eq_expected!("", daemon_output.as_str());
            assert_eq_expected!("  lints: 1\n", daemon_info.as_str());
        }
    }

    #[test]
    #[cfg(unix)]
    fn daemon_lint_preserves_explicit_and_implicit_exit_semantics() {
        let run = |format| {
            let mut loaded = fixture::load_result(
                r#"
                //- /app_a/src/lints.erl app:app_a
                  -module(lints).

                  foo() -> unknown:f().
                "#,
            );
            let lint = super::Lint {
                modules: vec!["lints".to_string()],
                print_diags: true,
                format,
                diagnostic_filter: vec!["L1230".to_string()],
                ..super::Lint::default()
            };
            let lint_config = LintConfig::default();
            let diagnostics_config =
                super::get_diagnostics_config(&lint, &lint_config).expect("config should be valid");
            let (result, stdout, _) = capture_daemon_output(|cli| {
                let mut report = Report::for_daemon(cli).expect("client should be connected");
                do_codemod(&mut report, &mut loaded, &diagnostics_config, &lint)
            });
            (result, stdout)
        };

        let (explicit_result, explicit_stdout) = run(Format::Json);
        let explicit_outcome = explicit_result.expect("explicit JSON lint should complete");
        assert_eq_expected!(101, explicit_outcome.process_exit_code());
        let (implicit_result, implicit_stdout) = run(Format::ImplicitJson);
        let implicit_outcome = implicit_result.expect("implicit JSON lint should complete");
        assert_eq_expected!(0, implicit_outcome.process_exit_code());
        for output in [explicit_stdout, implicit_stdout] {
            let response: crate::daemon_protocol::DaemonResponse =
                serde_json::from_str(output.trim()).expect("daemon output should stay structured");
            assert!(
                matches!(
                    response,
                    crate::daemon_protocol::DaemonResponse::Diagnostic { .. }
                ),
                "daemon lint should emit a tagged diagnostic"
            );
        }
    }

    #[test]
    fn lint_json_arc_patch() {
        // --arc-patch should populate original/replacement in JSON output
        // for diagnostics that have fixes (P1700 head mismatch has a rename fix)
        run_lint_command(
            args_vec![
                "lint",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
                "--format",
                "json",
                "--arc-patch",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcX(0) -> 0.
          "#,
            expect![[r#"
                {"path":"app_a/src/lints.erl","line":5,"char":3,"code":"ELP","severity":"error","name":"P1700 (head_mismatch)","original":"head_mismatcX","replacement":"head_mismatch","description":"head mismatch 'head_mismatcX' vs 'head_mismatch'\n\nFor more information see: <BASE_URL>/erlang-error-index/p/P1700","docPath":null}
            "#]],
            expect![""],
        );
    }

    #[test]
    fn lint_json_without_arc_patch() {
        // Without --arc-patch, original/replacement should remain null
        run_lint_command(
            args_vec![
                "lint",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1700",
                "--format",
                "json",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).
              -export([head_mismatch/1]).

              head_mismatch(X) -> X;
              head_mismatcX(0) -> 0.
          "#,
            expect![[r#"
                {"path":"app_a/src/lints.erl","line":5,"char":3,"endLine":5,"endChar":16,"code":"ELP","severity":"error","name":"P1700 (head_mismatch)","original":null,"replacement":null,"description":"head mismatch 'head_mismatcX' vs 'head_mismatch'\n\nFor more information see: <BASE_URL>/erlang-error-index/p/P1700","docPath":null}
            "#]],
            expect![""],
        );
    }

    fn expanded_lint_from_fixture(
        args_vec: Vec<OsString>,
        fixture: &str,
    ) -> (anyhow::Result<LintOutcome>, String, String) {
        expanded_lint_from_fixture_with_config(args_vec, fixture, &LintConfig::default())
    }

    fn expanded_lint_from_fixture_with_config(
        args_vec: Vec<OsString>,
        fixture: &str,
        lint_config: &LintConfig,
    ) -> (anyhow::Result<LintOutcome>, String, String) {
        use elp::build::types::LoadResult;
        use elp_ide::ExpandedAnalysisHost;
        use elp_ide::SourceHost;
        use elp_ide::elp_ide_db::elp_base_db::FileSetConfig;
        use elp_ide::elp_ide_db::elp_base_db::fixture::Fixture;

        let mut host = ExpandedAnalysisHost::default();
        let (_, file_map, project) = Fixture::load(host.source_database_mut(), fixture);
        let loaded = LoadResult::new(host, file_map, project, FileSetConfig::default());
        let mut full_args = vec![OsString::from("elp")];
        full_args.extend(args_vec);
        let args = args::Args::try_parse_from(full_args).expect("lint arguments should parse");
        let Some(Command::Lint(mut lint)) = args.command else {
            panic!("expecting lint command");
        };
        lint.normalize();
        let mut cli = Fake::default();
        let outcome = {
            let mut report = Report::for_command(&mut cli, lint.format);
            super::prepare_expanded_lint(&lint, lint_config, &mut report).and_then(|config| {
                super::lint_and_report(&mut report, &loaded, &config, &lint)
                    .map(|(_, outcome)| outcome.into_lint_outcome())
            })
        };
        let (stdout, stderr) = cli.to_strings();
        (outcome, stdout, stderr)
    }

    const EXPANDED_SYNTAX_FIXTURE: &str = r#"
            //- /app_a/src/lints.erl app:app_a
              -module(lints).

              foo( -> ok.
        "#;

    #[test]
    fn expanded_lint_reports_syntax_errors_with_shared_output() {
        let (outcome, stdout, stderr) = expanded_lint_from_fixture(
            args_vec![
                "lint",
                "--hir-expanded",
                "--no-stream",
                "--module",
                "lints",
                "--diagnostic-filter",
                "P1711",
            ],
            EXPANDED_SYNTAX_FIXTURE,
        );
        assert_eq_expected!(
            LintOutcome::Findings { has_errors: true },
            outcome.expect("syntax errors need no semantic producer")
        );
        expect![[r#"
            module specified: lints
            Diagnostics reported:
            app_a/src/lints.erl:3:7-3:8::[Error] [W0004] Missing ')'
        "#]]
        .assert_eq(&stdout);
        assert_eq_expected!("", stderr);
    }

    #[test]
    fn expanded_lint_reports_macro_precedence_through_the_cli() {
        let (outcome, stdout, stderr) = expanded_lint_from_fixture(
            args_vec!["lint", "--no-connect", "--hir-expanded", "--no-stream"],
            r#"
            //- /app_a/src/lints.erl app:app_a
            -module(lints).
            -define(ADD(A, B), A + B).
            foo(A, B, C) -> A * ?ADD(B, C).
            "#,
        );
        assert_eq_expected!(
            LintOutcome::Findings { has_errors: false },
            outcome.expect("the registered Expanded W0039 producer runs through the CLI")
        );
        expect![[r#"
            Diagnostics reported:
            app_a/src/lints.erl:3:21-3:31::[Warning] [W0039] The macro expansion can have unexpected precedence here
        "#]]
        .assert_eq(&stdout);
        assert!(
            stderr.contains(super::EXPANDED_DEFAULT_LINTERS_WARNING),
            "{stderr}"
        );
    }

    #[test]
    fn expanded_lint_reports_duplicate_module_and_keeps_linting() {
        let fixture = r#"
            //- /app_a/src/lints.erl app:app_a
            -module(lints).
            -ifdef(UNSET).
            -module(inactive).
            -endif.
            -module(duplicate).
            -define(ADD, 1 + 2).
            f() -> {?MODULE, 3 * ?ADD}.
            "#;
        for filter_duplicate in [false, true] {
            let mut args = args_vec!["lint", "--no-connect", "--hir-expanded", "--no-stream"];
            if filter_duplicate {
                args.extend(args_vec!["--diagnostic-filter", "expanded:L1202"]);
            }
            let (outcome, stdout, stderr) = expanded_lint_from_fixture(args, fixture);
            assert_eq_expected!(
                LintOutcome::Findings { has_errors: true },
                outcome.expect("a duplicate module attribute is a diagnostic")
            );
            assert!(
                stdout.contains("[expanded:L1202] duplicate module attribute"),
                "{stdout}"
            );
            assert_eq_expected!(1, stdout.matches("[expanded:L1202]").count());
            assert_eq_expected!(!filter_duplicate, stdout.contains("[W0039]"));
            assert!(
                !stderr.contains("Erlang service diagnostics (L1202)"),
                "{stderr}"
            );
        }
    }

    #[test]
    fn expanded_shadow_diagnostic_is_distinct_in_json_and_filters() {
        let fixture = r#"
            //- /app_a/src/lints.erl app:app_a
            -module(lints).
            -module(duplicate).
            "#;
        let run = |code| {
            expanded_lint_from_fixture(
                args_vec![
                    "lint",
                    "--no-connect",
                    "--hir-expanded",
                    "--no-stream",
                    "--format",
                    "json",
                    "--diagnostic-filter",
                    code,
                ],
                fixture,
            )
        };
        let (outcome, stdout, stderr) = run("expanded:L1202");
        assert_eq_expected!(
            LintOutcome::Findings { has_errors: true },
            outcome.expect("the shadow diagnostic should be selectable")
        );
        let diagnostic: serde_json::Value =
            serde_json::from_str(stdout.trim()).expect("one JSON diagnostic");
        assert_eq_expected!(Some("expanded:L1202 (L1202)"), diagnostic["name"].as_str());
        assert_eq_expected!("", stderr);

        let (outcome, stdout, stderr) = run("L1202");
        assert_eq_expected!(
            0,
            outcome
                .expect("skipping Erlang-service diagnostics should succeed")
                .process_exit_code()
        );
        assert_eq_expected!("", stdout);
        assert_eq_expected!(
            "Warning: Erlang service diagnostics (L1202) are not supported by the experimental Expanded HIR backend and are skipped.\n",
            stderr
        );
    }

    #[test]
    fn expanded_lint_skips_only_the_service_code_when_both_producers_are_selected() {
        let (outcome, stdout, stderr) = expanded_lint_from_fixture(
            args_vec![
                "lint",
                "--no-connect",
                "--hir-expanded",
                "--no-stream",
                "--diagnostic-filter",
                "L1202",
                "--diagnostic-filter",
                "expanded:L1202",
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
            -module(lints).
            -module(duplicate).
            "#,
        );
        assert_eq_expected!(
            LintOutcome::Findings { has_errors: true },
            outcome.expect("the Expanded HIR producer should report the duplicate")
        );
        assert!(
            stdout.contains("[expanded:L1202] duplicate module attribute"),
            "{stdout}"
        );
        assert!(!stdout.contains("[L1202]"), "{stdout}");
        assert_eq_expected!(
            "Warning: Erlang service diagnostics (L1202) are not supported by the experimental Expanded HIR backend and are skipped.\n",
            stderr
        );
    }

    #[test]
    fn expanded_lint_reports_form_failure_with_module_name() {
        let (outcome, _, _) = expanded_lint_from_fixture(
            args_vec![
                "lint",
                "--no-connect",
                "--hir-expanded",
                "--diagnostic-filter",
                "W0039"
            ],
            r#"
            //- /app_a/src/lints.erl app:app_a
            -module(lints).
            f() -> ?MISSING.
            "#,
        );
        let error = outcome.expect_err("the missing macro should cause a form expansion failure");
        let mut stderr = Vec::new();
        let result = crate::handle_res(Err(error), &mut stderr);
        assert_eq_expected!(101, result.process_exit_code());
        assert_eq_expected!(
            "Expanded lint of lints: the Expanded HIR backend could not analyze a form: macro MISSING is unavailable in this context\n",
            String::from_utf8(stderr).expect("error should be UTF-8")
        );
    }

    #[test]
    fn expanded_lint_fails_on_unimplemented_eligible_codes() {
        let (outcome, _, _) = expanded_lint_from_fixture(
            args_vec![
                "lint",
                "--hir-expanded",
                "--module",
                "lints",
                "--diagnostic-filter",
                "W0081"
            ],
            EXPANDED_SYNTAX_FIXTURE,
        );
        let error = format!(
            "{:#}",
            outcome.expect_err("an explicitly requested code must be implemented")
        );
        assert!(error.contains("does not yet implement W0081"), "{error}");
    }

    #[test]
    fn expanded_lint_skips_configured_erlang_service_with_one_warning() {
        let lint_config: LintConfig =
            toml::from_str("[linters.L1230]\nenabled = true").expect("lint config should parse");
        for format in ["human", "json"] {
            let (outcome, stdout, stderr) = expanded_lint_from_fixture_with_config(
                args_vec![
                    "lint",
                    "--hir-expanded",
                    "--no-stream",
                    "--format",
                    format,
                    "--diagnostic-filter",
                    "L1230",
                    "--diagnostic-filter",
                    "P1711",
                ],
                EXPANDED_SYNTAX_FIXTURE,
                &lint_config,
            );
            assert!(matches!(
                outcome.expect("native syntax diagnostics should complete"),
                LintOutcome::Findings { has_errors: true }
            ));
            assert!(stdout.contains("W0004"), "native diagnostics: {stdout}");
            assert_eq_expected!(
                "Warning: Erlang service diagnostics (L1230) are not supported by the experimental Expanded HIR backend and are skipped.\n",
                stderr
            );
        }
        let (outcome, _, stderr) = expanded_lint_from_fixture_with_config(
            args_vec!["lint", "--hir-expanded", "--diagnostic-filter", "L1230"],
            r#"//- /app_a/src/lints.erl app:app_a
-module(lints).
f() -> ok.
"#,
            &lint_config,
        );
        assert_eq_expected!(
            0,
            outcome
                .expect("skipped service diagnostics should complete")
                .process_exit_code()
        );
        assert_eq_expected!(1, stderr.lines().count());
    }

    #[test]
    fn expanded_lint_normalizes_all_before_loading_and_preserves_legacy_config() {
        let args = super::Lint {
            hir_expanded: true,
            ..Default::default()
        };
        let lint_config: LintConfig =
            toml::from_str("[linters.L1230]\nenabled = true").expect("lint config should parse");
        let legacy_config = super::get_diagnostics_config(&super::Lint::default(), &lint_config)
            .expect("legacy config should parse");
        assert!(legacy_config.request_erlang_service_diagnostics);
        let mut cli = Fake::default();
        let config = super::prepare_expanded_lint(
            &args,
            &lint_config,
            &mut Report::for_command(&mut cli, Format::Json),
        )
        .expect("Expanded config should parse");
        assert!(!config.request_erlang_service_diagnostics);
        assert!(
            config.enabled.all_enabled(),
            "all produced diagnostics, including syntax errors, remain reportable"
        );
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stdout);
        let expected_stderr = format!(
            "Warning: Erlang service diagnostics (all) are not supported by the experimental Expanded HIR backend and are skipped.\n{}\n",
            super::EXPANDED_DEFAULT_LINTERS_WARNING,
        );
        assert_eq_expected!(expected_stderr, stderr);
    }

    #[test]
    fn expanded_lint_warning_names_enabled_erlang_service_codes() {
        use super::DiagnosticsConfig;
        use super::EnabledDiagnostics;

        let mut config = DiagnosticsConfig {
            enabled: EnabledDiagnostics::from_set(
                ["L1230", "L1227", "W0039"]
                    .into_iter()
                    .map(diagnostics::DiagnosticCode::from)
                    .collect(),
            ),
            request_erlang_service_diagnostics: true,
            ..Default::default()
        };
        assert!(config.diagnostic_filter.is_empty(), "no filter is set");
        let mut cli = Fake::default();
        super::skip_expanded_erlang_service_diagnostics(
            &mut config,
            &mut Report::for_command(&mut cli, Format::Human),
        )
        .expect("skipping service diagnostics should succeed");
        assert!(!config.request_erlang_service_diagnostics);
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stdout);
        assert_eq_expected!(
            "Warning: Erlang service diagnostics (L1227, L1230) are not supported by the experimental Expanded HIR backend and are skipped.\n",
            stderr
        );
    }

    #[test]
    fn expanded_lint_rejects_explicit_erlc_before_project_discovery() {
        let args = super::Lint {
            hir_expanded: true,
            include_erlc_diagnostics: true,
            project: "/project-that-does-not-exist".into(),
            ..Default::default()
        };
        let mut cli = Fake::default();
        let result = super::run_lint_command(
            &args,
            &mut cli,
            &elp_project_model::buck::BuckQueryConfig::BuildGeneratedCode,
        );
        let mut error_output = Vec::new();
        let result = crate::handle_res(result.map(crate::CommandOutcome::Lint), &mut error_output);
        assert_eq_expected!(101, result.process_exit_code());
        assert_eq_expected!(
            "the Expanded HIR backend does not support --include-erlc-diagnostics\n",
            String::from_utf8(error_output).expect("error should be UTF-8")
        );
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stdout);
        assert_eq_expected!("", stderr);
    }

    #[test]
    fn expanded_parallel_file_error_has_a_normal_exit_and_message() {
        let (outcome, _, _) = expanded_lint_from_fixture(
            args_vec!["lint", "--hir-expanded", "--diagnostic-filter", "W0081"],
            EXPANDED_SYNTAX_FIXTURE,
        );
        let error = outcome.expect_err("unsupported native diagnostic should fail");
        let mut stderr = Vec::new();
        let result = crate::handle_res(Err(error), &mut stderr);
        assert_eq_expected!(101, result.process_exit_code());
        let message = String::from_utf8(stderr).expect("error should be UTF-8");
        assert!(message.contains("does not yet implement"), "{message}");
        assert!(message.contains("W0081"), "{message}");
        assert!(!message.contains("panicked"), "{message}");
    }

    #[test]
    fn expanded_lint_rejects_unsupported_modes_by_name() {
        for flag in [
            "--apply-fix",
            "--report-system-stats",
            "--include-erlc-diagnostics",
            "--include-eqwalizer-diagnostics",
        ] {
            let args =
                args::Args::try_parse_from(args_vec!["elp", "lint", "--hir-expanded", flag,])
                    .expect("lint arguments should parse");
            let Some(Command::Lint(lint)) = args.command else {
                panic!("expecting lint command");
            };
            let error = super::reject_unsupported_expanded_modes(&lint)
                .expect_err("unsupported mode must fail")
                .to_string();
            assert!(error.contains(flag), "{error}");
        }
    }

    #[test]
    fn default_lint_backend_is_legacy() {
        let args = args::Args::try_parse_from(args_vec!["elp", "lint"])
            .expect("lint arguments should parse");
        let Some(Command::Lint(lint)) = args.command else {
            panic!("expecting lint command");
        };
        assert!(!lint.hir_expanded, "Legacy should remain the default");
        assert!(
            serde_json::to_value(&lint)
                .expect("lint arguments should serialize")
                .get("hir_expanded")
                .is_none(),
            "the default backend should be omitted from the daemon payload"
        );
    }

    #[test]
    fn hir_expanded_flag_selects_expanded() {
        let args = args::Args::try_parse_from(args_vec!["elp", "lint", "--hir-expanded"])
            .expect("lint arguments should parse");
        let Some(Command::Lint(lint)) = args.command else {
            panic!("expecting lint command");
        };
        assert!(lint.hir_expanded, "the flag should select Expanded");
        let json = serde_json::to_value(&lint).expect("lint arguments should serialize");
        assert_eq_expected!(serde_json::Value::Bool(true), json["hir_expanded"]);
        let decoded: super::Lint =
            serde_json::from_value(json).expect("lint arguments should deserialize");
        assert!(
            decoded.hir_expanded,
            "the selected backend should round-trip"
        );
        #[cfg(unix)]
        assert!(
            crate::daemon::lint_daemon_incompatibility(&lint)
                .expect("Expanded should run standalone")
                .contains("--hir-expanded")
        );
    }
}
