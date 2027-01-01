/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::fs;
use std::fs::File;
use std::io::Write;
use std::path::Path;
use std::path::PathBuf;
use std::str;

use anyhow::Result;
use anyhow::bail;
use clap::ArgAction;
use clap::ValueHint;
use clap_complete::engine::ArgValueCompleter;
use elp::build::load;
use elp::build::load::LoadConfig;
use elp::build::types::LoadResult;
use elp::cli::Cli;
use elp::convert;
use elp::memory_usage::MemoryUsage;
use elp::otp_file_to_ignore;
use elp::sort_by_file_size_descending;
use elp_eqwalizer::Mode;
use elp_ide::Analysis;
use elp_ide::diagnostics;
use elp_ide::diagnostics::DiagnosticsConfig;
use elp_ide::diagnostics::DiagnosticsTrigger;
use elp_ide::diagnostics::LabeledDiagnostics;
use elp_ide::diagnostics::RemoveElpReported;
use elp_ide::diagnostics_collection::DiagnosticCollection;
use elp_ide::elp_ide_db::Includes;
use elp_ide::elp_ide_db::LineIndex;
use elp_ide::elp_ide_db::LineIndexDatabase;
use elp_ide::elp_ide_db::elp_base_db::FileId;
use elp_ide::elp_ide_db::elp_base_db::FileSource;
use elp_ide::elp_ide_db::elp_base_db::ModuleName;
use elp_ide::elp_ide_db::elp_base_db::VfsPath;
use elp_log::telemetry;
use elp_project_model::DiscoverConfig;
use elp_project_model::buck::BuckQueryConfig;
use indicatif::ParallelProgressIterator;
use indicatif::ProgressIterator;
use lsp_types::Code;
use lsp_types::DiagnosticSeverity;
use paths::Utf8PathBuf;
use rayon::iter::ParallelBridge;
use rayon::iter::ParallelIterator;
use vfs::AbsPath;

use crate::args::Format;
use crate::args::Severity;
use crate::args::module_completer;
use crate::cli_timing::CommandTimer;
use crate::reporting;
use crate::reporting::print_memory_usage;

#[derive(Clone, Debug, clap::Args)]
pub struct ParseAllElp {
    /// Path to directory with project, or to a JSON file
    #[arg(long, value_name = "PROJECT", default_value = ".", value_hint = ValueHint::DirPath)]
    pub project: PathBuf,
    /// Parse a single module from the project, not the entire project
    #[arg(long, value_name = "MODULE", add = ArgValueCompleter::new(module_completer))]
    pub module: Option<String>,
    /// Parse a single file from the project, not the entire project. \nThis can be an include file or escript, etc.
    #[arg(long, value_name = "FILE", value_hint = ValueHint::FilePath)]
    pub file: Option<PathBuf>,
    /// Path to a directory where to dump result files
    #[arg(long, value_name = "TO", value_hint = ValueHint::DirPath)]
    pub to: Option<PathBuf>,
    /// Do not print the full diagnostics for a file, just the count
    #[arg(long = "no-diags", action = ArgAction::SetFalse, default_value_t = true)]
    pub print_diags: bool,
    /// Report experimental diagnostics too, if diagnostics are enabled
    #[arg(long = "experimental")]
    pub experimental_diags: bool,
    /// Rebar3 profile to pickup
    #[arg(long = "as", value_name = "PROFILE", default_value = "test")]
    pub profile: String,
    /// Report the resolution of include directives for comparison with OTP ones
    #[arg(long = "dump-includes")]
    pub dump_include_resolutions: bool,
    /// Run with rebar
    #[arg(long)]
    pub rebar: bool,
    /// Also process generated modules
    #[arg(long)]
    pub include_generated: bool,
    /// Parse the files serially, not in parallel
    #[arg(long)]
    pub serial: bool,
    /// If specified, use the provided CLI severity mapping instead of the default one
    #[arg(long)]
    pub use_cli_severity: bool,
    /// Customize the output format (defaults to human-readable)
    #[arg(
        long,
        value_name = "FORMAT",
        default_value = "human",
        hide_default_value = true
    )]
    pub format: Format,
    /// Report system memory usage and other statistics
    #[arg(long = "report-system-stats")]
    pub report_system_stats: bool,
    /// Minimum severity level to report
    #[arg(long, value_name = "SEVERITY")]
    pub severity: Option<Severity>,
}

impl ParseAllElp {
    pub fn is_format_normal(&self) -> bool {
        self.format == Format::Human
    }

    pub fn is_format_machine_readable(&self) -> bool {
        matches!(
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

#[derive(Debug)]
struct ParseResult {
    name: String,
    file_id: FileId,
    diagnostics: DiagnosticCollection,
}

pub fn parse_all(
    args: &ParseAllElp,
    cli: &mut dyn Cli,
    query_config: &BuckQueryConfig,
) -> Result<()> {
    log::info!("Loading project at: {:?}", args.project);

    let timer = CommandTimer::new();
    let start_time = timer.start_time();
    // Track memory usage at the start
    let memory_start = MemoryUsage::now();

    let config = DiscoverConfig::new(args.rebar, &args.profile);
    let loaded = load::load_project_at(
        cli,
        &args.project,
        config,
        LoadConfig::new(Mode::Cli, *query_config),
    )?;

    if let Some(to) = &args.to {
        fs::create_dir_all(to)?
    };

    #[cfg(buck_build)]
    let operation = timer.start_operation();
    let analysis = loaded.analysis();

    let (file_id, name) = match &args.module {
        Some(module) => {
            if args.is_format_normal() {
                writeln!(cli, "module specified: {module}")?;
            }
            let file_id = analysis.module_file_id(loaded.project_input, module)?;
            (file_id, analysis.module_name(file_id.unwrap())?)
        }

        None => match &args.file {
            Some(file_name) => {
                if args.is_format_normal() {
                    writeln!(cli, "file specified: {}", file_name.display())?;
                }
                let path_buf = Utf8PathBuf::from_path_buf(dunce::canonicalize(file_name).unwrap())
                    .expect("UTF8 conversion failed");
                let path = AbsPath::assert(&path_buf);
                let path = path.as_os_str().to_str().unwrap();
                (
                    loaded.file_id(&VfsPath::new_real_path(path.to_string())),
                    path_buf.as_path().file_name().map(ModuleName::new),
                )
            }
            None => (None, None),
        },
    };

    let cfg = DiagnosticsConfig {
        experimental: args.experimental_diags,
        include_generated: args.include_generated,
        ..Default::default()
    };

    let mut res = match (file_id, name, args.serial) {
        (None, _, true) => do_parse_all_seq(cli, &loaded, &cfg, &args.to)?,
        (None, _, false) => do_parse_all_par(cli, &loaded, &cfg, &args.to)?,
        (Some(file_id), Some(name), _) => {
            do_parse_one(&analysis, &cfg, &args.to, file_id, &name)?.map_or(vec![], |x| vec![x])
        }
        (Some(file_id), _, _) => panic!("Could not get name from file_id for {file_id:?}"),
    };

    if args.dump_include_resolutions {
        dump_includes_resolutions(cli, &loaded, &args.to)?;
    }

    let db = loaded.analysis_host.raw_database();

    telemetry::report_elapsed_time("parse-elp operational", start_time);

    let memory_end = MemoryUsage::now();
    let memory_used = memory_end - memory_start;

    let min_severity = args.severity.map(arg_severity);

    res.retain(|parse_result| {
        parse_result
            .diagnostics
            .diagnostics_for(parse_result.file_id)
            .iter()
            .any(|diag| meets_severity_threshold(diag.severity, min_severity))
    });

    if res.is_empty() {
        if args.is_format_normal() {
            writeln!(cli, "No errors reported")?;
        }
        #[cfg(buck_build)]
        timer.report_done(
            "parse-elp done",
            Default::default(),
            Some(operation.finish()),
        );
        if args.is_format_normal() && args.report_system_stats {
            let (analysis_host, file_map) = loaded.into_parts();
            print_memory_usage(analysis_host, file_map, cli)?;
            writeln!(cli, "{}", memory_used)?;
        }
        Ok(())
    } else {
        if args.is_format_normal() {
            writeln!(cli, "Diagnostics reported in {} modules:", res.len())?;
        }
        res.sort_by(|a, b| a.name.cmp(&b.name));
        let mut err_in_diag = false;
        for diags in res {
            let mut combined: Vec<diagnostics::Diagnostic> =
                diags.diagnostics.diagnostics_for(diags.file_id);
            combined.retain(|diag| meets_severity_threshold(diag.severity, min_severity));
            if args.is_format_normal() {
                writeln!(cli, "  {}: {}", diags.name, combined.len())?;
            }
            if args.print_diags {
                let line_index = db.file_line_index(diags.file_id);
                combined.sort_by_key(|a| a.range.start());
                for diag in combined {
                    if args.is_format_machine_readable() {
                        if args.format.diagnostic_counts_as_error(diag.severity) {
                            err_in_diag = true;
                        }
                        let vfs_path = &loaded.file_path(diags.file_id);
                        let analysis = loaded.analysis();
                        let root_path = &analysis
                            .project_root(diags.file_id)
                            .unwrap_or_else(|_err| panic!("could not find the project root"))
                            .unwrap_or_else(|| panic!("could not find the project root"));
                        let relative_path = reporting::get_relative_path(root_path, vfs_path);
                        print_diagnostic_line(
                            &diag,
                            &analysis,
                            diags.file_id,
                            &relative_path,
                            args.use_cli_severity,
                            args.format,
                            cli,
                        )?;
                    } else {
                        print_diagnostic(&diag, &line_index, &mut err_in_diag, cli)?;
                    }
                }
            }
        }

        #[cfg(buck_build)]
        timer.report_done(
            "parse-elp done",
            Default::default(),
            Some(operation.finish()),
        );

        if args.is_format_normal() && args.report_system_stats {
            let (analysis_host, file_map) = loaded.into_parts();
            print_memory_usage(analysis_host, file_map, cli)?;
            writeln!(cli, "{}", memory_used)?;
        }

        if err_in_diag {
            bail!("Parse failures found")
        } else {
            Ok(())
        }
    }
}

fn print_diagnostic_line(
    diagnostic: &diagnostics::Diagnostic,
    analysis: &Analysis,
    file_id: FileId,
    path: &Path,
    use_cli_severity: bool,
    format: Format,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    let line_index = analysis.line_index(file_id)?;
    let converted_diagnostic =
        convert::ide_to_arc_diagnostic(&line_index, path, diagnostic, use_cli_severity);
    let line = match format {
        Format::Github => converted_diagnostic.to_github_workflow_command(),
        Format::Human | Format::Json | Format::ImplicitJson => {
            serde_json::to_string(&converted_diagnostic).unwrap_or_else(|err| {
                panic!("print_diagnostics_json failed for '{converted_diagnostic:?}': {err}")
            })
        }
    };
    writeln!(cli, "{line}")?;
    Ok(())
}

fn print_diagnostic(
    diag: &diagnostics::Diagnostic,
    line_index: &LineIndex,
    err_in_diag: &mut bool,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    let diag = convert::ide_to_lsp_diagnostic(line_index, diag, |_file_id| None);
    let severity = match diag.severity {
        None => DiagnosticSeverity::Error,
        Some(sev) => {
            *err_in_diag |= sev == DiagnosticSeverity::Error;
            sev
        }
    };
    let message = match diag.message {
        lsp_types::Message::String(message) => message,
        lsp_types::Message::MarkupContent(content) => content.value,
    };
    writeln!(
        cli,
        "      {}:{}-{}:{}::[{:?}] [{}] {}",
        diag.range.start.line,
        diag.range.start.character,
        diag.range.end.line,
        diag.range.end.character,
        severity,
        maybe_code_as_string(diag.code),
        message
    )?;
    Ok(())
}

fn maybe_code_as_string(mc: Option<Code>) -> String {
    match mc {
        Some(Code::Int(n)) => format!("{n}"),
        Some(Code::String(s)) => s,
        None => "".to_string(),
    }
}

fn do_parse_all_par(
    cli: &dyn Cli,
    loaded: &LoadResult,
    config: &DiagnosticsConfig,
    to: &Option<PathBuf>,
) -> Result<Vec<ParseResult>> {
    let analysis = loaded.analysis();
    let module_index = analysis.module_index(loaded.project_input).unwrap();

    // Sort biggest modules first to reduce long-tail in parallel processing
    let mut modules: Vec<_> = module_index.iter_own().collect();
    sort_by_file_size_descending(&analysis, &mut modules, |m| m.1);

    let pb = cli.progress(modules.len() as u64, "Parsing modules");

    Ok(modules
        .into_iter()
        .par_bridge()
        .progress_with(pb)
        .map_with(analysis, |db, (module_name, file_id)| {
            if !otp_file_to_ignore(db, file_id)
                && matches!(db.file_source(file_id), Ok(Some(FileSource::Src)))
                && !matches!(db.file_app_type(file_id), Ok(Some(app_type)) if app_type.is_dep())
            {
                do_parse_one(db, config, to, file_id, module_name.as_str()).unwrap()
            } else {
                None
            }
        })
        .flatten()
        .collect())
}

fn do_parse_all_seq(
    cli: &dyn Cli,
    loaded: &LoadResult,
    config: &DiagnosticsConfig,
    to: &Option<PathBuf>,
) -> Result<Vec<ParseResult>> {
    let module_index = loaded
        .analysis()
        .module_index(loaded.project_input)
        .unwrap();
    let module_iter = module_index.iter_own();

    let pb = cli.progress(module_iter.len() as u64, "Parsing modules (sequential)");

    let db = loaded.analysis();
    Ok(module_iter
        .progress_with(pb)
        .flat_map(|(module_name, file_id)| {
            if !otp_file_to_ignore(&db, file_id)
                && matches!(db.file_source(file_id), Ok(Some(FileSource::Src)))
                && !matches!(db.file_app_type(file_id), Ok(Some(app_type)) if app_type.is_dep())
            {
                do_parse_one(&db, config, to, file_id, module_name.as_str()).unwrap()
            } else {
                None
            }
        })
        .collect())
}

fn do_parse_one(
    db: &Analysis,
    config: &DiagnosticsConfig,
    to: &Option<PathBuf>,
    file_id: FileId,
    name: &str,
) -> Result<Option<ParseResult>> {
    let native = db.native_diagnostics(config, &DiagnosticsTrigger::Cli, &vec![], file_id)?;
    let erlang_service_diagnostics =
        db.erlang_service_diagnostics(file_id, config, RemoveElpReported::Yes)?;
    let line_index = db.line_index(file_id)?;

    // Should we return the included file diagnostics as well? Not doing so now.
    let erlang_service = erlang_service_diagnostics
        .into_iter()
        .find(|(f, _diags)| f == &file_id)
        .map(|(_, diags)| diags)
        .unwrap_or(LabeledDiagnostics::default());

    if let Some(to) = to {
        let to_path = to.join(format!("{name}.diag"));
        let mut output = File::create(to_path)?;

        for diagnostic in native.iter() {
            let diagnostic =
                convert::ide_to_lsp_diagnostic(&line_index, diagnostic, |_file_id| None);
            writeln!(output, "{diagnostic:?}")?;
        }
        for diagnostic in erlang_service.iter() {
            let diagnostic =
                convert::ide_to_lsp_diagnostic(&line_index, diagnostic, |_file_id| None);
            writeln!(output, "{diagnostic:?}")?;
        }
    }
    if !(native.is_empty() && erlang_service.is_empty()) {
        let mut diagnostics = DiagnosticCollection::default();
        diagnostics.set_native(file_id, native);
        diagnostics.set_erlang_service(file_id, erlang_service);
        let res = ParseResult {
            name: name.to_string(),
            file_id,
            diagnostics,
        };
        Ok(Some(res))
    } else {
        Ok(None)
    }
}

// ---------------------------------------------------------------------

fn dump_includes_resolutions(
    cli: &dyn Cli,
    loaded: &LoadResult,
    to: &Option<PathBuf>,
) -> Result<()> {
    let analysis = loaded.analysis();
    let module_index = analysis.module_index(loaded.project_input).unwrap();

    // Sort biggest modules first to reduce long-tail in parallel processing
    let mut modules: Vec<_> = module_index.iter_own().collect();
    sort_by_file_size_descending(&analysis, &mut modules, |m| m.1);

    let pb = cli.progress(modules.len() as u64, "Analyzing include resolutions");

    let mut all_includes: Vec<_> = modules
        .into_iter()
        .par_bridge()
        .progress_with(pb)
        .map_with(analysis, |db, (_module_name, file_id)| {
            if !otp_file_to_ignore(db, file_id)
                && matches!(db.file_source(file_id), Ok(Some(FileSource::Src)))
                && !matches!(db.file_app_type(file_id), Ok(Some(app_type)) if app_type.is_dep())
            {
                if is_project_file(db, file_id) {
                    db.resolved_includes(file_id).ok()
                } else {
                    None
                }
            } else {
                None
            }
        })
        .filter_map(|it| {
            it.unwrap_or_default()
                .map(|include| {
                    if !include.file.contains("SUITE") {
                        Some(include)
                    } else {
                        None
                    }
                })
                .unwrap_or_default()
        })
        .collect();

    all_includes.sort_by(|a, b| a.file.cmp(&b.file));
    if let Some(to) = to {
        let to_path = to.join("includes.json");
        let mut output = File::create(to_path)?;
        dump_include_resolution(&all_includes, &mut output);
    } else {
        let mut output = std::io::stdout();
        dump_include_resolution(&all_includes, &mut output);
    };
    Ok(())
}

fn is_project_file(db: &Analysis, id: FileId) -> bool {
    let root_abs = &db.project_root(id).unwrap().unwrap();
    let path = db.file_path(id);
    let path = path.as_path().unwrap();
    path.starts_with(root_abs)
}

fn dump_include_resolution(includes: &[Includes], to: &mut impl std::io::Write) {
    if let Ok(str) = serde_json::to_string(includes) {
        _ = to.write(str.as_bytes());
    }
}
