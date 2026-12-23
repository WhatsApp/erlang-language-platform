/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::any::Any;
use std::panic::AssertUnwindSafe;
use std::panic::catch_unwind;
use std::path::Path;
use std::path::PathBuf;
use std::str;
use std::sync::Arc;
use std::thread;

use anyhow::Context;
use anyhow::Result;
use anyhow::anyhow;
use anyhow::bail;
use clap::ValueHint;
use clap_complete::engine::ArgValueCompleter;
use crossbeam_channel::unbounded;
use elp::build::load;
use elp::build::load::LoadConfig;
use elp::build::types::LoadResult;
use elp::cli::Cli;
use elp::convert;
use elp::memory_usage::MemoryUsage;
use elp::otp_file_to_ignore;
use elp::sort_by_file_size_descending;
use elp_ast_grep::AstGrepPattern;
use elp_ast_grep::AstGrepRule;
use elp_eqwalizer::Mode;
use elp_ide::Analysis;
use elp_ide::AnalysisHost;
use elp_ide::TextRange;
use elp_ide::TextSize;
use elp_ide::diagnostics;
use elp_ide::diagnostics::AstGrepSearch;
use elp_ide::diagnostics::DiagnosticsConfig;
use elp_ide::diagnostics::LintConfig;
use elp_ide::diagnostics::LintsFromConfig;
use elp_ide::diagnostics::MatchSsr;
use elp_ide::diagnostics::SsrPattern;
use elp_ide::diff::diff_from_textedit;
use elp_ide::elp_ide_db::DiagnosticCode;
use elp_ide::elp_ide_db::LineCol;
use elp_ide::elp_ide_db::elp_base_db::FileId;
use elp_ide::elp_ide_db::elp_base_db::ModuleName;
use elp_ide::elp_ide_db::elp_base_db::Project;
use elp_ide::elp_ide_db::elp_base_db::VfsPath;
use elp_log::telemetry;
use elp_project_model::AppName;
use elp_project_model::DiscoverConfig;
use elp_project_model::buck::BuckQueryConfig;
use hir::Semantic;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;
use hir::fold::Strategy;
use paths::Utf8PathBuf;
use rayon::prelude::ParallelBridge;
use rayon::prelude::ParallelIterator;

use crate::args::Format;
use crate::args::MacroStrategyArg;
use crate::args::module_completer;
use crate::cli_timing::CommandTimer;
use crate::reporting;
use crate::reporting::print_memory_usage;

#[derive(Clone, Debug, clap::Args)]
pub struct Ssr {
    /// Path to directory with project, or to a JSON file
    #[arg(long, value_name = "PROJECT", default_value = ".", value_hint = ValueHint::AnyPath)]
    pub project: PathBuf,
    /// Parse a single module from the project, not the entire project.
    #[arg(long, value_name = "MODULE", add = ArgValueCompleter::new(module_completer))]
    pub module: Option<String>,
    /// Parse a single application from the project, not the entire project.
    #[arg(long = "app", alias = "application", value_name = "APP")]
    pub app: Option<String>,
    /// Parse a single file from the project, not the entire project. This can be an include file or escript, etc.
    #[arg(long, value_name = "FILE", value_hint = ValueHint::FilePath)]
    pub file: Option<PathBuf>,

    /// Run with rebar
    #[arg(long)]
    pub rebar: bool,
    /// Rebar3 profile to pickup
    #[arg(long = "as", value_name = "PROFILE", default_value = "test")]
    pub profile: String,

    /// Also generate diagnostics for generated files
    #[arg(long)]
    pub include_generated: bool,
    /// Deprecated: has no effect, will be removed in future
    #[arg(long)]
    pub include_tests: bool,

    /// Customize the output format (defaults to human-readable)
    #[arg(
        long,
        value_name = "FORMAT",
        default_value = "human",
        hide_default_value = true
    )]
    pub format: Format,

    #[arg(
        long,
        hide = true,
        conflicts_with_all = ["ast_grep", "ast_grep_rules", "dump_config"],
        help = "Include expanded expression captures and searched-file records in SSR JSON"
    )]
    pub expand_captures: bool,

    /// Search with ast-grep patterns (`$NAME`, `$$$NAME`) instead of SSR patterns.
    /// They match the source as written: macros are not expanded.
    #[arg(
        long = "ast-grep",
        conflicts_with_all = ["macro_strategy", "paren_strategy", "dump_config"]
    )]
    pub ast_grep: bool,

    /// Search with the ast-grep YAML rules in FILE
    /// (https://ast-grep.github.io/reference/yaml.html). Implies `--ast-grep`.
    #[arg(
        long = "ast-grep-rule",
        value_name = "FILE",
        value_hint = ValueHint::FilePath,
        conflicts_with_all = ["macro_strategy", "paren_strategy", "dump_config"]
    )]
    pub ast_grep_rules: Vec<PathBuf>,

    /// Rewrite each match of the ast-grep patterns with TEMPLATE, in which
    /// metavariables stand for what they matched. Rules rewrite with their
    /// `fix`. Rewrites are shown as a diff unless `--apply` is given.
    #[arg(long, value_name = "TEMPLATE")]
    pub rewrite: Option<String>,

    /// Write the rewrites to the files instead of showing them.
    #[arg(long)]
    pub apply: bool,

    /// Macro expansion strategy (default: expand)
    #[arg(long = "macros", value_name = "STRATEGY")]
    pub macro_strategy: Option<MacroStrategyArg>,

    /// Explicitly match parentheses. If omitted, they are ignored.
    #[arg(long = "parens")]
    pub paren_strategy: bool,

    /// Dump a configuration snippet that can be put in .elp_lint.toml to match the given SSR patterns
    #[arg(long)]
    pub dump_config: bool,

    /// Show source code context for matches
    #[arg(long = "show-source")]
    pub show_source: bool,

    /// Print NUM lines of leading context, enables --show-source
    #[arg(short = 'B', long = "before-context", value_name = "NUM")]
    pub before_context: Option<usize>,

    /// Print NUM lines of trailing context, enables --show-source
    #[arg(short = 'A', long = "after-context", value_name = "NUM")]
    pub after_context: Option<usize>,

    /// Print NUM lines of output context, enables --show-source
    #[arg(short = 'C', long = "context", value_name = "NUM")]
    pub context: Option<usize>,

    /// Print SEP on line between matches with context, enables --show-source
    #[arg(long = "group-separator", value_name = "SEP")]
    pub group_separator: Option<String>,

    /// Do not print separator for matches with context, enables --show-source
    #[arg(long = "no-group-separator")]
    pub no_group_separator: bool,

    /// Report system memory usage and other statistics
    #[arg(long = "report-system-stats")]
    pub report_system_stats: bool,

    /// SSR specs to use. Each accepts `PATTERN`, `ssr: PATTERN.`, or
    /// `LABEL:ssr: PATTERN.` forms; the LABEL surfaces as `patternLabel` in
    /// JSON output. With `--ast-grep`, each is an ast-grep pattern.
    #[arg(value_name = "SSR_SPECS", required_unless_present = "ast_grep_rules")]
    pub ssr_specs: Vec<String>,
}

fn parse_macro_strategy(macro_strategy: Option<MacroStrategyArg>) -> MacroStrategy {
    match macro_strategy {
        Some(MacroStrategyArg::NoExpand) => MacroStrategy::DoNotExpand,
        Some(MacroStrategyArg::Expand) | None => MacroStrategy::Expand,
        Some(MacroStrategyArg::VisibleExpand) => MacroStrategy::ExpandButIncludeMacroCall,
    }
}

/// How each file is searched.
#[derive(Clone)]
enum Searcher {
    /// The SSR patterns, as ad-hoc lints of this config.
    Ssr(DiagnosticsConfig),
    AstGrep(Arc<AstGrepSearch>),
}

impl Ssr {
    pub fn is_format_normal(&self) -> bool {
        self.format == Format::Human
    }

    pub fn is_format_machine_readable(&self) -> bool {
        matches!(
            self.format,
            Format::Json | Format::ImplicitJson | Format::Github
        )
    }

    pub fn parse_strategy(&self) -> Result<Strategy> {
        let macros = parse_macro_strategy(self.macro_strategy);
        let parens = if self.paren_strategy {
            ParenStrategy::VisibleParens
        } else {
            ParenStrategy::InvisibleParens
        };
        Ok(Strategy { macros, parens })
    }
}

/// Parse a positional SSR_SPECS argument into an optional label plus the
/// canonical `ssr: ... .` pattern text. Three accepted shapes:
///   `LABEL:ssr: PATTERN`  -> (Some(label), "ssr: PATTERN")
///   `ssr: PATTERN`        -> (None, "ssr: PATTERN")
///   `PATTERN`             -> (None, "ssr: PATTERN.")
/// The literal `:ssr: ` substring is the label/pattern delimiter — it can't
/// appear naturally in Erlang code, so detection is unambiguous.
fn normalize_ssr_pattern(input: &str) -> (Option<String>, String) {
    if let Some((label, rest)) = input.split_once(":ssr: ") {
        return (Some(label.to_owned()), format!("ssr: {rest}"));
    }
    if input.starts_with("ssr:") {
        return (None, input.to_owned());
    }
    (None, format!("ssr: {input}."))
}

pub fn run_ssr_command(
    args: &Ssr,
    cli: &mut dyn Cli,
    query_config: &BuckQueryConfig,
    use_color: bool,
) -> Result<()> {
    if args.include_tests {
        writeln!(
            cli.err(),
            "Warning: --include-tests is deprecated, has no effect, and will be removed in a future release."
        )?;
    }
    let timer = CommandTimer::new();
    let start_time = timer.start_time();
    let memory_start = MemoryUsage::now();

    let is_ast_grep = args.ast_grep || !args.ast_grep_rules.is_empty();
    if args.expand_captures
        && (!matches!(args.format, Format::Json | Format::ImplicitJson)
            || matches!(
                args.macro_strategy,
                Some(MacroStrategyArg::NoExpand | MacroStrategyArg::VisibleExpand)
            ))
    {
        bail!("--expand-captures requires JSON output and --macros expand");
    }
    if args.rewrite.is_some() && !is_ast_grep {
        bail!("--rewrite needs --ast-grep or --ast-grep-rule: SSR patterns have no rewrites");
    }
    if args.rewrite.is_some() && args.ssr_specs.is_empty() {
        bail!("--rewrite needs an ast-grep pattern to rewrite: rules rewrite with their `fix`");
    }
    if args.apply && !is_ast_grep {
        bail!("--apply needs --ast-grep or --ast-grep-rule: SSR patterns have no rewrites");
    }
    let searcher = if is_ast_grep {
        Searcher::AstGrep(Arc::new(ast_grep_search(args)?))
    } else {
        let diagnostics_config = ssr_diagnostics_config(args)?;
        if args.dump_config {
            let result = toml::to_string::<LintsFromConfig>(
                &diagnostics_config
                    .ad_hoc_lints()
                    .cloned()
                    .unwrap_or_default(),
            )?;
            // This is a subsection of .elp_lint.toml, add subsection prefix
            let result = result.replace("[[lints]]", "[[ad_hoc_lints.lints]]");
            writeln!(cli, "\n# Add this to your .elp_lint.toml")?;
            writeln!(cli, "{}", result)?;
            return Ok(());
        }
        Searcher::Ssr(diagnostics_config)
    };

    // Load the project
    let mut loaded = load_project(args, cli, query_config)?;
    telemetry::report_elapsed_time("ssr operational", start_time);
    #[cfg(buck_build)]
    let operation = timer.start_operation();

    let r = run_ssr(cli, &mut loaded, &searcher, args, use_color);

    #[cfg(buck_build)]
    timer.report_done("ssr done", Default::default(), Some(operation.finish()));

    let memory_end = MemoryUsage::now();
    let memory_used = memory_end - memory_start;

    // Print memory usage at the end if requested and format is normal
    if args.is_format_normal() && args.report_system_stats {
        let (analysis_host, file_map) = loaded.into_parts();
        print_memory_usage(analysis_host, file_map, cli)?;
        writeln!(cli, "{}", memory_used)?;
    }
    r
}

/// Compiles the ast-grep patterns and loads the ast-grep rule files.
fn ast_grep_search(args: &Ssr) -> Result<AstGrepSearch> {
    let patterns = args
        .ssr_specs
        .iter()
        .map(|pattern| {
            let pattern = AstGrepPattern::try_new(pattern)
                .map_err(|e| anyhow!("invalid ast-grep pattern '{pattern}': {e}"))?;
            match &args.rewrite {
                Some(template) => pattern
                    .try_with_rewrite(template)
                    .map_err(|e| anyhow!("invalid rewrite '{template}': {e}")),
                None => Ok(pattern),
            }
        })
        .collect::<Result<_>>()?;
    let rules = args
        .ast_grep_rules
        .iter()
        .map(|path| {
            let yaml = std::fs::read_to_string(path)
                .with_context(|| format!("could not read '{}'", path.display()))?;
            AstGrepRule::from_yaml(&yaml)
                .with_context(|| format!("invalid ast-grep rule file '{}'", path.display()))
        })
        .collect::<Result<Vec<_>>>()?
        .into_iter()
        .flatten()
        .collect::<Vec<_>>();
    if args.apply && args.rewrite.is_none() && !rules.iter().any(AstGrepRule::has_fix) {
        bail!(
            "--apply needs --rewrite TEMPLATE or a rule with a `fix`: there is nothing to rewrite"
        );
    }
    Ok(AstGrepSearch { patterns, rules })
}

/// Validates the SSR patterns and builds a config running them as ad-hoc lints.
fn ssr_diagnostics_config(args: &Ssr) -> Result<DiagnosticsConfig> {
    // Validate all SSR patterns early
    let analysis_host = AnalysisHost::default();
    let analysis = analysis_host.analysis();
    for pattern in &args.ssr_specs {
        let (_, normalized_pattern) = normalize_ssr_pattern(pattern);
        match analysis.validate_ssr_pattern(&normalized_pattern) {
            Ok(Ok(())) => {}
            Ok(Err(e)) => bail!("invalid SSR pattern '{}': {}", pattern, e),
            Err(_cancelled) => bail!("SSR pattern validation was cancelled"),
        }
    }

    // Parse the strategy from CLI arguments
    let strategy = args.parse_strategy()?;

    // Create the lint config with all SSR patterns
    let mut lint_config = LintConfig::default();
    for pattern in &args.ssr_specs {
        let (label, normalized_pattern) = normalize_ssr_pattern(pattern);
        let severity = if args.dump_config {
            // Set the severity so that squiggles are shown in the VS Code UI
            Some(diagnostics::Severity::Information)
        } else {
            None
        };
        let mut match_ssr =
            MatchSsr::from_patterns(vec![SsrPattern::new(normalized_pattern).with_label(label)]);
        match_ssr.strategy = Some(strategy);
        match_ssr.severity = severity;
        let ssr_lint = diagnostics::Lint::LintMatchSsr(match_ssr);
        lint_config.ad_hoc_lints.lints.push(ssr_lint);
    }

    // Build the diagnostics config. Derive the filter from the code itself so
    // it cannot drift from `DiagnosticCode::as_code`.
    let ssr_match_code = DiagnosticCode::AdHoc("ssr-match".to_string()).as_code();
    let mut diagnostics_config = DiagnosticsConfig::default()
        .configure_diagnostics(&lint_config, &[ssr_match_code], &[])?
        .set_include_generated(args.include_generated)
        .set_experimental(false)
        .set_use_cli_severity(false);
    diagnostics_config.ssr_expanded_captures = args.expand_captures;
    Ok(diagnostics_config)
}

fn run_ssr(
    cli: &mut dyn Cli,
    loaded: &mut LoadResult,
    searcher: &Searcher,
    args: &Ssr,
    use_color: bool,
) -> Result<()> {
    let analysis = loaded.analysis();
    let (file_id, name) = match &args.module {
        Some(module) => match analysis.module_file_id(loaded.project_input, module)? {
            Some(file_id) => {
                if args.is_format_normal() {
                    writeln!(cli, "module specified: {module}")?;
                }
                (Some(file_id), analysis.module_name(file_id)?)
            }
            None => panic!("Module not found: {module}"),
        },
        None => match &args.file {
            Some(file_name) => {
                if args.is_format_normal() {
                    writeln!(cli, "file specified: {}", file_name.display())?;
                }
                let canonical = dunce::canonicalize(file_name).with_context(|| {
                    format!("Could not resolve requested file '{}'", file_name.display())
                })?;
                let path_buf = Utf8PathBuf::from_path_buf(canonical)
                    .map_err(|path| anyhow!("Requested file '{}' is not UTF-8", path.display()))?;
                let file_id = loaded
                    .file_id(&VfsPath::new_real_path(path_buf.to_string()))
                    .with_context(|| {
                        format!(
                            "Requested file '{}' is not part of the loaded project",
                            file_name.display()
                        )
                    })?;
                (
                    Some(file_id),
                    path_buf.as_path().file_name().map(ModuleName::new),
                )
            }
            None => (None, None),
        },
    };

    let mut match_count = 0;
    let mut next_match_index = 0;

    match (file_id, name) {
        (None, _) => {
            // Streaming case: process all modules
            let project = loaded.project_input;
            do_parse_all_streaming(
                cli,
                &analysis,
                &project,
                searcher,
                args,
                use_color,
                loaded,
                &mut match_count,
                &mut next_match_index,
            )?;
        }
        (Some(file_id), Some(name)) => {
            if let Some(app) = &args.app
                && let Ok(Some(file_app)) = analysis.file_app_name(file_id)
                && file_app != AppName(app.to_string())
            {
                panic!("Module {} does not belong to app {}", name.as_str(), app)
            }
            if let Some(diag) = do_parse_one(&analysis, searcher, file_id, &name, args)? {
                match_count = usize::from(!diag.2.is_empty());
                print_single_result(cli, loaded, &diag, args, use_color, &mut next_match_index)?;
            }
        }
        (Some(file_id), _) => {
            panic!("Could not get name from file_id for {file_id:?}")
        }
    };

    if match_count == 0 {
        if args.is_format_normal() {
            writeln!(cli, "No matches found")?;
        }
    } else if args.is_format_normal() {
        writeln!(cli, "\nMatches found in {} modules", match_count)?;
    }

    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn do_parse_all_streaming(
    cli: &mut dyn Cli,
    analysis: &Analysis,
    project: &Project,
    searcher: &Searcher,
    args: &Ssr,
    use_color: bool,
    loaded: &mut LoadResult,
    match_count: &mut usize,
    next_match_index: &mut usize,
) -> Result<()> {
    let module_index = analysis
        .module_index(*project)
        .context("Could not enumerate modules for project search")?;
    let app_name = args.app.as_ref().map(|name| AppName(name.to_string()));

    let analysis_clone = analysis.clone();
    let searcher_clone = searcher.clone();
    let args_clone = args.clone();

    // Collect modules into an owned vector
    let mut modules: Vec<_> = module_index
        .iter_own()
        .flat_map(|(name, file_id)| {
            let duplicates = if !args.expand_captures {
                None
            } else {
                module_index.duplicated_modules(name)
            };
            std::iter::once(file_id)
                .chain(
                    duplicates
                        .into_iter()
                        .flatten()
                        .filter(move |id| *id != file_id),
                )
                .map(move |id| (name.as_str().to_string(), id))
        })
        .collect();

    // Sort biggest modules first to reduce long-tail in parallel processing
    sort_by_file_size_descending(analysis, &mut modules, |m| m.1);

    search_modules_streaming(
        modules,
        analysis_clone,
        move |db, module_name, file_id| {
            let should_search = !otp_file_to_ignore(db, file_id)
                && !matches!(db.file_app_type(file_id), Ok(Some(app_type)) if app_type.is_dep())
                && (app_name.is_none()
                    || db.file_app_name(file_id).ok().as_ref() == Some(&app_name));
            if !should_search {
                return Ok(None);
            }
            do_parse_one(db, &searcher_clone, file_id, module_name, &args_clone)
        },
        |result| {
            *match_count += usize::from(!result.2.is_empty());
            print_single_result(cli, loaded, &result, args, use_color, next_match_index)
        },
    )
}

fn search_modules_streaming<T, S>(
    modules: Vec<(String, FileId)>,
    state: S,
    search: impl Fn(&mut S, &str, FileId) -> Result<Option<T>> + Send + Sync + 'static,
    emit: impl FnMut(T) -> Result<()>,
) -> Result<()>
where
    T: Send + 'static,
    S: Clone + Send + 'static,
{
    let (tx, rx) = unbounded();
    let producer = thread::spawn(move || {
        modules.into_iter().par_bridge().try_for_each_with(
            (state, tx),
            |(state, tx), (module_name, file_id)| {
                let result =
                    catch_unwind(AssertUnwindSafe(|| search(state, &module_name, file_id)))
                        .map_err(search_worker_panic)
                        .and_then(|result| result)
                        .with_context(|| {
                            format!("Failed to search module '{module_name}' ({file_id:?})")
                        })?;
                if let Some(result) = result {
                    tx.send(result)
                        .map_err(|_| anyhow!("Project search output channel closed"))?;
                }
                Ok(())
            },
        )
    });

    let output_result = rx.into_iter().try_for_each(emit);
    let producer_result = producer
        .join()
        .map_err(search_worker_panic)
        .and_then(|result| result);
    output_result.and(producer_result)
}

fn search_worker_panic(payload: Box<dyn Any + Send>) -> anyhow::Error {
    let message = payload
        .downcast_ref::<String>()
        .map(String::as_str)
        .or_else(|| payload.downcast_ref::<&str>().copied())
        .unwrap_or("non-string panic payload");
    anyhow!("Project search worker panicked: {message}")
}

fn print_single_result(
    cli: &mut dyn Cli,
    loaded: &mut LoadResult,
    result: &(String, FileId, Vec<diagnostics::Diagnostic>),
    args: &Ssr,
    use_color: bool,
    next_match_index: &mut usize,
) -> Result<()> {
    let (name, file_id, diags) = result;

    if args.is_format_machine_readable() {
        let vfs_path = &loaded.file_path(*file_id);
        let analysis = loaded.analysis();
        let root_path = analysis
            .project_root(*file_id)?
            .with_context(|| format!("No project root for {vfs_path}"))?;
        let relative_path = reporting::get_relative_path(&root_path, vfs_path);
        if args.expand_captures {
            let coverage = serde_json::json!({"kind": "searched_file", "path": relative_path});
            writeln!(cli, "{coverage}")?;
        }
        for diag in diags {
            print_diagnostic_line(
                diag,
                &analysis,
                *file_id,
                &relative_path,
                false,
                args.format,
                cli,
                next_match_index,
            )?;
        }
    } else {
        writeln!(cli, "  {}: {}", name, diags.len())?;

        // Determine if we should show source context
        let show_source = args.show_source
            || args.before_context.is_some()
            || args.after_context.is_some()
            || args.context.is_some()
            || args.group_separator.is_some()
            || args.no_group_separator;
        let (before_lines, after_lines) = calculate_context_lines(args);
        let has_context = before_lines > 0 || after_lines > 0;
        let group_separator = should_show_group_separator(args, has_context && show_source);

        for (idx, diag) in diags.iter().enumerate() {
            // Print group separator before each match (except the first) if showing source with context
            if show_source
                && idx > 0
                && let Some(ref sep) = group_separator
            {
                writeln!(cli, "{}", sep)?;
            }
            // Get relative path for diagnostic output
            let vfs_path = &loaded.file_path(*file_id);
            let analysis = loaded.analysis();
            let root_path = &analysis
                .project_root(*file_id)
                .unwrap_or_else(|_err| panic!("could not find the project root"))
                .unwrap_or_else(|| panic!("could not find the project root"));
            let relative_path = reporting::get_relative_path(root_path, vfs_path);

            // Only show path when showing source context
            let path_to_show = if show_source {
                Some(relative_path.as_path())
            } else {
                None
            };
            print_diagnostic(diag, &loaded.analysis(), *file_id, path_to_show, false, cli)?;

            // Only show source context if --show-source or --show-source-markers is set
            if show_source {
                if use_color {
                    print_source_with_context(
                        diag,
                        &loaded.analysis(),
                        *file_id,
                        before_lines,
                        after_lines,
                        true,
                        cli,
                    )?;
                } else {
                    print_source_with_context_markers(
                        diag,
                        &loaded.analysis(),
                        *file_id,
                        before_lines,
                        after_lines,
                        cli,
                    )?;
                }
                writeln!(cli)?;
            }
        }
    }

    let text = loaded.analysis().file_text(*file_id)?;
    if let Some(Rewritten {
        text: rewritten,
        skipped,
    }) = rewrite_text(&text, *file_id, diags)
    {
        let skipped_note = match skipped {
            0 => None,
            1 => Some("1 overlapping rewrite skipped".to_string()),
            n => Some(format!("{n} overlapping rewrites skipped")),
        };
        if args.apply {
            let vfs_path = loaded.file_path(*file_id);
            let path = vfs_path
                .as_path()
                .with_context(|| format!("cannot rewrite '{vfs_path}': not a file on disk"))?;
            std::fs::write(path, rewritten)
                .with_context(|| format!("could not write '{vfs_path}'"))?;
            if args.is_format_normal() {
                match &skipped_note {
                    Some(note) => writeln!(cli, "    rewritten, {note}")?,
                    None => writeln!(cli, "    rewritten")?,
                }
            } else if let Some(note) = &skipped_note {
                writeln!(cli.err(), "{vfs_path}: {note}")?;
            }
        } else if args.is_format_normal() {
            if let (_, Some(unified)) = diff_from_textedit(&text, &rewritten) {
                write!(cli, "{unified}")?;
            }
            if let Some(note) = &skipped_note {
                writeln!(cli, "    {note}")?;
            }
        }
    }
    Ok(())
}

/// A file's text with the rewrites of its matches applied.
struct Rewritten {
    text: String,
    /// Rewrites left out because they overlap an earlier one.
    skipped: usize,
}

/// `text` with the rewrites of `diags` applied, or `None` without any. A
/// rewrite overlapping an earlier one (a match nested in another match) is
/// skipped and counted.
fn rewrite_text(
    text: &str,
    file_id: FileId,
    diags: &[diagnostics::Diagnostic],
) -> Option<Rewritten> {
    let mut indels: Vec<_> = diags
        .iter()
        .filter_map(|diag| {
            let fix = diag.fixes.as_ref()?.first()?;
            fix.source_change.as_ref()?.source_file_edits.get(&file_id)
        })
        .flat_map(|edit| edit.iter())
        .collect();
    if indels.is_empty() {
        return None;
    }
    indels.sort_by_key(|indel| indel.delete.start());
    let mut rewritten = String::with_capacity(text.len());
    let mut cursor = TextSize::from(0);
    let mut skipped = 0;
    for indel in indels {
        if indel.delete.start() < cursor {
            skipped += 1;
            continue;
        }
        rewritten.push_str(&text[TextRange::new(cursor, indel.delete.start())]);
        rewritten.push_str(&indel.insert);
        cursor = indel.delete.end();
    }
    rewritten.push_str(&text[TextRange::new(cursor, TextSize::of(text))]);
    Some(Rewritten {
        text: rewritten,
        skipped,
    })
}

fn load_project(
    args: &Ssr,
    cli: &mut dyn Cli,
    query_config: &BuckQueryConfig,
) -> Result<LoadResult> {
    log::info!("Loading project at: {:?}", args.project);
    let config = DiscoverConfig::new(args.rebar, &args.profile);
    load::load_project_at(
        cli,
        &args.project,
        config,
        LoadConfig::new(Mode::Server, *query_config),
    )
}
fn do_parse_one(
    db: &Analysis,
    searcher: &Searcher,
    file_id: FileId,
    name: &str,
    args: &Ssr,
) -> Result<Option<(String, FileId, Vec<diagnostics::Diagnostic>)>> {
    if !args.include_generated && db.is_generated(file_id)? {
        return Ok(None);
    }

    let diagnostics = match searcher {
        // Run only the SSR lint configured in the lint config's ad-hoc lints
        Searcher::Ssr(config) => db.with_db(|database| {
            let sema = Semantic::new(database);
            let mut diags = Vec::new();
            if let Some(lints) = config.ad_hoc_lints() {
                lints.get_diagnostics(&mut diags, &sema, file_id, config);
            }
            diags
        })?,
        Searcher::AstGrep(search) => {
            diagnostics::ast_grep_diagnostics(search, file_id, &db.file_text(file_id)?)
        }
    };

    if !diagnostics.is_empty() || args.expand_captures {
        let res = (name.to_string(), file_id, diagnostics);
        Ok(Some(res))
    } else {
        Ok(None)
    }
}

fn print_diagnostic(
    diag: &diagnostics::Diagnostic,
    analysis: &Analysis,
    file_id: FileId,
    path: Option<&Path>,
    use_cli_severity: bool,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    let line_index = analysis.line_index(file_id)?;
    let diag_str = diag.print(&line_index, use_cli_severity);
    if let Some(path) = path {
        writeln!(cli, "{}:{}", path.display(), diag_str)?;
    } else {
        writeln!(cli, "      {}", diag_str)?;
    }
    Ok(())
}

fn print_diagnostic_line(
    diagnostic: &diagnostics::Diagnostic,
    analysis: &Analysis,
    file_id: FileId,
    path: &Path,
    use_cli_severity: bool,
    format: Format,
    cli: &mut dyn Cli,
    next_match_index: &mut usize,
) -> Result<(), anyhow::Error> {
    let line_index = analysis.line_index(file_id)?;
    let mut converted_diagnostic =
        convert::ide_to_arc_diagnostic(&line_index, path, diagnostic, use_cli_severity);
    if let Some(fix) = convert::extract_arc_fix(
        diagnostic,
        &line_index,
        file_id,
        &analysis.file_text(file_id)?,
    ) {
        converted_diagnostic = converted_diagnostic.with_replacement(fix.original, fix.replacement);
    }
    let line = match format {
        Format::Github => converted_diagnostic.to_github_workflow_command(),
        Format::Human | Format::Json | Format::ImplicitJson => {
            if converted_diagnostic.set_ssr_match_index(*next_match_index) {
                *next_match_index += 1;
            }
            serde_json::to_string(&converted_diagnostic).unwrap_or_else(|err| {
                panic!("print_diagnostics_json failed for '{converted_diagnostic:?}': {err}")
            })
        }
    };
    writeln!(cli, "{line}")?;
    Ok(())
}

/// Print a line with color highlighting
fn print_line_with_color(
    line_num: usize,
    line_content: &str,
    is_match_line: bool,
    start: &LineCol,
    end: &LineCol,
    current_line: u32,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    // Line number in gray
    write!(cli, "\x1b[90m{:4} |\x1b[0m ", line_num)?;

    if !is_match_line {
        // Non-match line: print normally
        writeln!(cli, "{}", line_content)?;
    } else {
        // Match line: highlight the matched portion
        if current_line == start.line && current_line == end.line {
            // Single-line match
            let start_col = start.col_utf16 as usize;
            let end_col = end.col_utf16 as usize;

            let before = &line_content[..start_col.min(line_content.len())];
            let matched =
                &line_content[start_col.min(line_content.len())..end_col.min(line_content.len())];
            let after = &line_content[end_col.min(line_content.len())..];

            write!(cli, "{}", before)?;
            write!(cli, "\x1b[91;1m{}\x1b[0m", matched)?; // Red bold
            writeln!(cli, "{}", after)?;
        } else if current_line == start.line {
            // First line of multi-line match
            let start_col = start.col_utf16 as usize;
            let before = &line_content[..start_col.min(line_content.len())];
            let matched = &line_content[start_col.min(line_content.len())..];

            write!(cli, "{}", before)?;
            writeln!(cli, "\x1b[91;1m{}\x1b[0m", matched)?; // Red bold
        } else if current_line == end.line {
            // Last line of multi-line match
            let end_col = end.col_utf16 as usize;
            let matched = &line_content[..end_col.min(line_content.len())];
            let after = &line_content[end_col.min(line_content.len())..];

            write!(cli, "\x1b[91;1m{}\x1b[0m", matched)?; // Red bold
            writeln!(cli, "{}", after)?;
        } else {
            // Middle line of multi-line match
            writeln!(cli, "\x1b[91;1m{}\x1b[0m", line_content)?; // Red bold
        }
    }

    Ok(())
}

/// Calculate context lines from the new grep-style arguments
fn calculate_context_lines(args: &Ssr) -> (usize, usize) {
    // -C/--context takes precedence and sets both before and after
    if let Some(context) = args.context {
        return (context, context);
    }

    // Otherwise use individual before/after values, defaulting to 0
    let before = args.before_context.unwrap_or(0);
    let after = args.after_context.unwrap_or(0);
    (before, after)
}

/// Determine if a group separator should be shown
fn should_show_group_separator(args: &Ssr, has_context: bool) -> Option<String> {
    // If --no-group-separator is set, don't show separator
    if args.no_group_separator {
        return None;
    }

    // Only show separators if there's context to separate
    if !has_context {
        return None;
    }

    // Use custom separator if provided, otherwise default to "--"
    Some(
        args.group_separator
            .clone()
            .unwrap_or_else(|| "--".to_string()),
    )
}

/// Print source code context with the specified before/after context lines
fn print_source_with_context(
    diag: &diagnostics::Diagnostic,
    analysis: &Analysis,
    file_id: FileId,
    before_lines: usize,
    after_lines: usize,
    use_color: bool,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    let line_index = analysis.line_index(file_id)?;
    let source = &analysis.file_text(file_id)?;

    let range = diag.range;
    let start = line_index.line_col(range.start());
    let end = line_index.line_col(range.end());

    let lines: Vec<&str> = source.lines().collect();
    let total_lines = lines.len();

    // Calculate the range of lines to display
    let first_line = start.line.saturating_sub(before_lines as u32) as usize;
    let last_line = ((end.line + after_lines as u32 + 1) as usize).min(total_lines);

    // Display the source context
    for line_idx in first_line..last_line {
        let line_num = line_idx + 1;
        let line_content = lines.get(line_idx).unwrap_or(&"");

        // Check if this line contains part of the match
        let is_match_line = line_idx >= start.line as usize && line_idx <= end.line as usize;

        if use_color {
            print_line_with_color(
                line_num,
                line_content,
                is_match_line,
                &start,
                &end,
                line_idx as u32,
                cli,
            )?;
        } else {
            // Just print the line without any highlighting
            write!(cli, "{:4} | ", line_num)?;
            writeln!(cli, "{}", line_content)?;
        }
    }

    Ok(())
}

/// Print source code context with text markers
fn print_source_with_context_markers(
    diag: &diagnostics::Diagnostic,
    analysis: &Analysis,
    file_id: FileId,
    before_lines: usize,
    after_lines: usize,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    let line_index = analysis.line_index(file_id)?;
    let source = &analysis.file_text(file_id)?;

    let range = diag.range;
    let start = line_index.line_col(range.start());
    let end = line_index.line_col(range.end());

    let lines: Vec<&str> = source.lines().collect();
    let total_lines = lines.len();

    // Calculate the range of lines to display
    let first_line = start.line.saturating_sub(before_lines as u32) as usize;
    let last_line = ((end.line + after_lines as u32 + 1) as usize).min(total_lines);

    // Display the source context
    for line_idx in first_line..last_line {
        let line_num = line_idx + 1;
        let line_content = lines.get(line_idx).unwrap_or(&"");

        // Check if this line contains part of the match
        let is_match_line = line_idx >= start.line as usize && line_idx <= end.line as usize;

        print_line_with_markers(
            line_num,
            line_content,
            is_match_line,
            &start,
            &end,
            line_idx as u32,
            cli,
        )?;
    }

    Ok(())
}

/// Print a line with text markers (like diagnostic carets)
fn print_line_with_markers(
    line_num: usize,
    line_content: &str,
    is_match_line: bool,
    start: &LineCol,
    end: &LineCol,
    current_line: u32,
    cli: &mut dyn Cli,
) -> Result<(), anyhow::Error> {
    // Line number
    write!(cli, "{:4} | ", line_num)?;
    writeln!(cli, "{}", line_content)?;

    if is_match_line {
        // Print marker line with ^^^ under the match
        write!(cli, "     | ")?; // Indent to match line content

        if current_line == start.line && current_line == end.line {
            // Single-line match
            let start_col = start.col_utf16 as usize;
            let end_col = end.col_utf16 as usize;
            let marker_len = (end_col - start_col).max(1);

            // Spaces before the marker
            for _ in 0..start_col {
                write!(cli, " ")?;
            }
            // Marker carets
            for _ in 0..marker_len {
                write!(cli, "^")?;
            }
            writeln!(cli)?;
        } else if current_line == start.line {
            // First line of multi-line match
            let start_col = start.col_utf16 as usize;
            let marker_len = line_content.len().saturating_sub(start_col).max(1);

            for _ in 0..start_col {
                write!(cli, " ")?;
            }
            for _ in 0..marker_len {
                write!(cli, "^")?;
            }
            writeln!(cli)?;
        } else if current_line == end.line {
            // Last line of multi-line match
            let end_col = end.col_utf16 as usize;

            for _ in 0..end_col {
                write!(cli, "^")?;
            }
            writeln!(cli)?;
        } else {
            // Middle line of multi-line match
            for _ in 0..line_content.len() {
                write!(cli, "^")?;
            }
            writeln!(cli)?;
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use std::sync::atomic::AtomicBool;
    use std::sync::atomic::Ordering;
    use std::time::Duration;

    use clap::Parser;
    use elp::build::fixture;
    use elp::cli::Fake;
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

    use super::*;

    const STREAMING_FIXTURE: &str = r#"
        //- /app_a/src/good.erl app:app_a
        -module(good).
        run() -> audit:emit(first, second).
        //- /app_a/src/bad.erl app:app_a
        -module(bad).
        run() -> audit:emit(third, fourth).
    "#;

    fn streaming_args(pattern: &str) -> Ssr {
        let args =
            crate::args::Args::try_parse_from(["elp", "search", "--format", "json", pattern])
                .expect("search arguments should parse");
        let Some(crate::args::Command::Search(args)) = args.command else {
            panic!("expected search command");
        };
        args
    }

    fn ssr_json(fixture_text: &str, pattern: &str) -> Vec<serde_json::Value> {
        let mut loaded = fixture::load_result(fixture_text);
        let args = streaming_args(pattern);
        let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
        let mut cli = Fake::default();
        run_ssr(&mut cli, &mut loaded, &searcher, &args, false).unwrap();
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stderr);
        stdout
            .lines()
            .map(|line| serde_json::from_str(line).expect("search must emit JSONL"))
            .collect()
    }

    const CAPTURE_FIXTURE: &str = r#"
        //- /app_a/src/probe.erl app:app_a include_path:/app_a/include
        -module(probe).
        -include("probe.hrl").
        run() -> audit:emit(direct, literal), ?TWICE().
        //- /app_a/include/probe.hrl app:app_a
        -define(TWICE(), begin
            audit:emit(header_one, literal),
            audit:emit(header_two, literal)
        end).
    "#;

    #[test]
    fn ssr_json_resolves_selected_values_and_attests_no_match_files() {
        let mut loaded = fixture::load_result(
            r#"
            //- /app_a/src/probe.erl app:app_a include_path:/app_a/include
            -module(probe).
            -include("probe.hrl").
            run() -> ?LOG(?EVENT).
            //- /app_a/src/no_hits.erl app:app_a
            -module(no_hits).
            run() -> ok.
            //- /app_a/include/probe.hrl app:app_a
            -define(EVENT, expanded_event).
            -define(LOG(E), audit:emit(audit:table(pii, E), [{interop_safe, allowed}])).
        "#,
        );
        let args = crate::args::Args::try_parse_from([
            "elp",
            "search",
            "--format=json",
            "--expand-captures",
            "audit:emit(_@Table, _@Options)",
        ])
        .expect("resolved capture arguments should parse");
        let Some(crate::args::Command::Search(args)) = args.command else {
            panic!("expected search command");
        };
        let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
        let mut cli = Fake::default();
        run_ssr(&mut cli, &mut loaded, &searcher, &args, false).unwrap();
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stderr);
        let rows: Vec<serde_json::Value> = stdout
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect();
        assert!(rows.iter().any(|row| row["kind"] == "searched_file"
            && row["path"].as_str().unwrap().ends_with("no_hits.erl")));
        let row = rows.iter().find(|row| row.get("ssr").is_some()).unwrap();
        assert!(row["path"].as_str().unwrap().ends_with("probe.erl"));
        let captures = row["ssr"]["captures"].as_array().unwrap();
        let capture = |name| captures.iter().find(|c| c["name"] == name).unwrap();
        let expected_table = serde_json::json!({"kind": "remote_call", "module": "audit", "function": "table", "args": [{"kind":"atom", "value":"pii"}, {"kind":"atom", "value":"expanded_event"}]});
        assert_eq_expected!(expected_table, capture("_@Table")["expanded"]);
        let expected_options = serde_json::json!({"kind": "list", "tail": null, "items": [{"kind":"tuple", "items":[{"kind":"atom", "value":"interop_safe"}, {"kind":"atom", "value":"allowed"}]}]});
        assert_eq_expected!(expected_options, capture("_@Options")["expanded"]);
        assert!(
            capture("_@Table")["origin"]["path"]
                .as_str()
                .unwrap()
                .ends_with("probe.hrl")
        );
    }

    #[test]
    fn ssr_json_atom_and_header_capture_origins() {
        let rows = ssr_json(CAPTURE_FIXTURE, "audit:'@Fn'(_@A, _@B)");
        assert_eq_expected!(3, rows.len());
        for row in &rows {
            let captures = row["ssr"]["captures"].as_array().unwrap();
            let names: Vec<_> = captures
                .iter()
                .map(|c| c["name"].as_str().unwrap())
                .collect();
            assert_eq_expected!(vec!["@Fn", "_@A", "_@B"], names);
            assert_eq_expected!(Some("atom"), captures[0]["kind"].as_str());
            assert_eq_expected!(Some("emit"), captures[0]["elements"][0]["text"].as_str());
            assert_eq_expected!(Some("literal"), captures[2]["elements"][0]["text"].as_str());
            assert_eq_expected!(1, captures[0]["elements"].as_array().unwrap().len());
        }
        let expanded: Vec<_> = rows
            .iter()
            .filter(|r| {
                r["ssr"]["origin"]["path"]
                    .as_str()
                    .unwrap()
                    .ends_with("probe.hrl")
            })
            .collect();
        assert_eq_expected!(2, expanded.len());
        assert_eq!(
            expanded[0]["line"], expanded[1]["line"],
            "both navigate to the same macro call"
        );
        assert_eq!(
            expanded[0]["char"], expanded[1]["char"],
            "both navigate to the same macro call"
        );
        assert_ne!(expanded[0]["ssr"]["origin"], expanded[1]["ssr"]["origin"]);
        assert_ne!(
            expanded[0]["ssr"]["matchIndex"],
            expanded[1]["ssr"]["matchIndex"]
        );
        for row in expanded {
            assert_eq_expected!(0, row["placeholders"].as_array().unwrap().len());
            for capture in row["ssr"]["captures"].as_array().unwrap() {
                assert!(
                    capture["origin"]["path"]
                        .as_str()
                        .unwrap()
                        .ends_with("probe.hrl")
                );
                assert!(
                    capture["elements"][0]["origin"]["path"]
                        .as_str()
                        .unwrap()
                        .ends_with("probe.hrl")
                );
            }
        }
        let direct = rows
            .iter()
            .find(|r| {
                r["ssr"]["origin"]["path"]
                    .as_str()
                    .unwrap()
                    .ends_with("probe.erl")
            })
            .unwrap();
        assert_eq_expected!(2, direct["placeholders"].as_array().unwrap().len());
        assert_eq_expected!(Some("A"), direct["placeholders"][0]["name"].as_str());
        assert_eq_expected!(Some("direct"), direct["placeholders"][0]["text"].as_str());
    }

    #[test]
    fn ssr_json_glob_elements_and_explicit_empty_binding() {
        let rows = ssr_json(
            r#"
            //- /app_a/src/probe.erl app:app_a
            -module(probe).
            run() -> audit:emit(z, a), audit:emit().
        "#,
            "audit:emit(_@@Args)",
        );
        assert_eq_expected!(2, rows.len());
        let capture = &rows[0]["ssr"]["captures"][0];
        assert_eq_expected!(Some("_@@Args"), capture["name"].as_str());
        assert_eq_expected!(Some("glob"), capture["kind"].as_str());
        let texts: Vec<_> = capture["elements"]
            .as_array()
            .unwrap()
            .iter()
            .map(|e| e["text"].as_str().unwrap())
            .collect();
        assert_eq_expected!(vec!["z", "a"], texts);
        let empty = &rows[1]["ssr"]["captures"][0];
        assert_eq_expected!(Some("_@@Args"), empty["name"].as_str());
        assert_eq_expected!(0, empty["elements"].as_array().unwrap().len());
        let expected_offset = "-module(probe).\nrun() -> audit:emit(z, a), audit:emit".len() as u64;
        assert_eq_expected!(Some(expected_offset), empty["origin"]["start"].as_u64());
        assert_eq_expected!(Some(expected_offset), empty["origin"]["end"].as_u64());
    }

    #[test]
    fn ssr_json_empty_glob_origin_requires_a_source_anchor() {
        let fixture = "//- /app_a/src/probe.erl app:app_a\n-module(probe).\nrun() -> {}, [], #{}, audit:emit(fixed).\n";
        for pattern in ["{_@@Empty}", "[_@@Empty]", "#{_@@Empty => _}"] {
            let rows = ssr_json(fixture, pattern);
            assert_eq_expected!(1, rows.len(), "{pattern}");
            let capture = &rows[0]["ssr"]["captures"][0];
            assert_eq_expected!(Some("_@@Empty"), capture["name"].as_str());
            assert_eq_expected!(0, capture["elements"].as_array().unwrap().len());
            assert_eq_expected!(serde_json::Value::Null, capture["origin"], "{pattern}");
        }

        let rows = ssr_json(fixture, "audit:emit(fixed, _@@Empty)");
        assert_eq_expected!(1, rows.len());
        let expected_offset =
            "-module(probe).\nrun() -> {}, [], #{}, audit:emit(fixed".len() as u64;
        let origin = &rows[0]["ssr"]["captures"][0]["origin"];
        assert_eq_expected!(Some(expected_offset), origin["start"].as_u64());
        assert_eq_expected!(Some(expected_offset), origin["end"].as_u64());
    }

    #[test]
    fn ssr_json_reordered_glob_has_no_aggregate_origin() {
        let rows = ssr_json(
            r#"
            //- /app_a/src/probe.erl app:app_a include_path:/app_a/include
            -module(probe).
            -include("probe.hrl").
            run() -> ?SWAP(first, second).
            //- /app_a/include/probe.hrl app:app_a
            -define(SWAP(A, B), audit:emit(B, A)).
        "#,
            "audit:emit(_@@Args)",
        );
        assert_eq_expected!(1, rows.len());
        let capture = &rows[0]["ssr"]["captures"][0];
        assert!(capture["origin"].is_null());
        let elements = capture["elements"].as_array().unwrap();
        assert_eq_expected!(2, elements.len());
        assert_eq_expected!(Some("second"), elements[0]["text"].as_str());
        assert_eq_expected!(Some("first"), elements[1]["text"].as_str());
        assert!(
            elements[0]["origin"]["start"].as_u64().unwrap()
                > elements[1]["origin"]["start"].as_u64().unwrap()
        );
    }

    #[test]
    fn ssr_json_repeated_captures_and_separate_namespaces() {
        let rows = ssr_json(
            r#"
            //- /app_a/src/probe.erl app:app_a
            -module(probe).
            run(X) -> audit:emit(X, X).
        "#,
            "audit:'@A'(_@A, _@A)",
        );
        assert_eq_expected!(1, rows.len());
        let captures = rows[0]["ssr"]["captures"].as_array().unwrap();
        assert_eq_expected!(3, captures.len());
        assert_eq_expected!(Some("@A"), captures[0]["name"].as_str());
        assert_eq_expected!(Some("_@A"), captures[1]["name"].as_str());
        assert_eq_expected!(Some("_@A"), captures[2]["name"].as_str());
        assert_eq_expected!(Some(0), captures[1]["occurrence"].as_u64());
        assert_eq_expected!(Some(1), captures[2]["occurrence"].as_u64());
        assert_ne!(captures[1]["origin"], captures[2]["origin"]);
        let anonymous = ssr_json(STREAMING_FIXTURE, "audit:emit(_@_, _@_)");
        assert!(
            anonymous
                .iter()
                .all(|r| r["ssr"]["captures"].as_array().unwrap().is_empty())
        );
        let anonymous_glob = ssr_json(STREAMING_FIXTURE, "audit:emit(_@@_)");
        assert_eq_expected!(2, anonymous_glob.len());
        assert!(
            anonymous_glob
                .iter()
                .all(|r| r["ssr"]["captures"].as_array().unwrap().is_empty())
        );
    }

    #[test]
    fn ssr_json_distinguishes_nested_expansions_at_one_call_site() {
        let rows = ssr_json(
            r#"
            //- /app_a/src/probe.erl app:app_a include_path:/app_a/include
            -module(probe).
            -include("probe.hrl").
            run() -> ?TWICE().
            //- /app_a/include/probe.hrl app:app_a
            -define(ONCE(), audit:emit(value, literal)).
            -define(TWICE(), begin ?ONCE(), ?ONCE() end).
        "#,
            "audit:emit(_@A, _@B)",
        );
        assert_eq_expected!(2, rows.len());
        assert_eq!(
            rows[0]["line"], rows[1]["line"],
            "both navigate to the outer macro call"
        );
        assert_eq!(
            rows[0]["char"], rows[1]["char"],
            "both navigate to the outer macro call"
        );
        assert_ne!(rows[0]["ssr"]["origin"], rows[1]["ssr"]["origin"]);
        assert_ne!(rows[0]["ssr"]["matchIndex"], rows[1]["ssr"]["matchIndex"]);
    }

    fn streaming_injected_failure(panic: bool) {
        let mut loaded = fixture::load_result(STREAMING_FIXTURE);
        let analysis = loaded.analysis();
        let project = loaded.project_input;
        let modules = ["good", "bad"]
            .into_iter()
            .map(|name| {
                let file_id = analysis.module_file_id(project, name).unwrap().unwrap();
                (name.to_owned(), file_id)
            })
            .collect();
        let args = streaming_args("audit:emit(_@A, _@B)");
        let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
        let worker_args = args.clone();
        let (printed_tx, printed_rx) = unbounded();
        let mut cli = Fake::default();
        let mut next_match_index = 0;
        let result = search_modules_streaming(
            modules,
            analysis,
            move |db, name, file_id| {
                if name == "bad" {
                    printed_rx
                        .recv_timeout(Duration::from_secs(10))
                        .expect("the good module must be streamed before producer completion");
                    if panic {
                        panic!("injected worker panic");
                    }
                    bail!("injected module analysis failure");
                }
                do_parse_one(db, &searcher, file_id, name, &worker_args)
            },
            |result| {
                print_single_result(
                    &mut cli,
                    &mut loaded,
                    &result,
                    &args,
                    false,
                    &mut next_match_index,
                )?;
                printed_tx.send(()).unwrap();
                Ok(())
            },
        );
        let outcome = crate::handle_res(
            result.map(|()| crate::CommandOutcome::NotApplicable),
            cli.err(),
        );
        assert_eq_expected!(101, outcome.process_exit_code());
        let (stdout, stderr) = cli.to_strings();
        let rows: Vec<serde_json::Value> = stdout
            .lines()
            .map(|line| serde_json::from_str(line).expect("partial output must remain valid JSONL"))
            .collect();
        assert_eq_expected!(1, rows.len());
        assert_eq_expected!(Some("app_a/src/good.erl"), rows[0]["path"].as_str());
        assert!(stderr.contains("Failed to search module 'bad'"), "{stderr}");
        let expected_failure = if panic {
            "Project search worker panicked: injected worker panic"
        } else {
            "injected module analysis failure"
        };
        assert!(stderr.contains(expected_failure), "{stderr}");
    }

    #[test]
    fn streaming_module_error_fails_after_valid_output() {
        streaming_injected_failure(false);
    }

    #[test]
    fn streaming_worker_panic_fails_after_valid_output() {
        streaming_injected_failure(true);
    }

    #[test]
    fn streaming_producer_panic_after_channel_eof_fails() {
        struct PanicAfterSearch;
        impl Drop for PanicAfterSearch {
            fn drop(&mut self) {
                panic!("injected producer teardown panic");
            }
        }

        let panic_after_search = PanicAfterSearch;
        let result = search_modules_streaming::<(), _>(
            Vec::new(),
            (),
            move |_, _, _| {
                let _ = &panic_after_search;
                Ok(None)
            },
            |()| Ok(()),
        );
        let mut stderr = Vec::new();
        let outcome = crate::handle_res(
            result.map(|()| crate::CommandOutcome::NotApplicable),
            &mut stderr,
        );
        assert_eq_expected!(101, outcome.process_exit_code());
        assert_eq_expected!(
            "Project search worker panicked: injected producer teardown panic\n",
            String::from_utf8(stderr).unwrap()
        );
    }

    #[test]
    fn streaming_no_hits_is_success() {
        let mut loaded = fixture::load_result(STREAMING_FIXTURE);
        let args = streaming_args("missing:call(_@A)");
        let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
        let mut cli = Fake::default();
        let result = run_ssr(&mut cli, &mut loaded, &searcher, &args, false);
        let outcome = crate::handle_res(
            result.map(|()| crate::CommandOutcome::NotApplicable),
            cli.err(),
        );
        assert_eq_expected!(0, outcome.process_exit_code());
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stdout);
        assert_eq_expected!("", stderr);
    }

    #[test]
    fn ssr_json_match_indices_are_unique_in_output_order() {
        for module in [None, Some("good")] {
            let mut loaded = fixture::load_result(STREAMING_FIXTURE);
            let mut args = streaming_args("audit:emit(_@A, _@B)");
            args.module = module.map(str::to_owned);
            args.ssr_specs.extend([
                "same:ssr: audit:emit(_@A, _@_).".to_owned(),
                "same:ssr: audit:emit(_@_, _@B).".to_owned(),
            ]);
            let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
            let mut cli = Fake::default();
            run_ssr(&mut cli, &mut loaded, &searcher, &args, false).unwrap();
            let (stdout, stderr) = cli.to_strings();
            assert_eq_expected!("", stderr);
            let rows: Vec<serde_json::Value> = stdout
                .lines()
                .map(|line| serde_json::from_str(line).unwrap())
                .collect();
            let expected_count = if module.is_some() { 3 } else { 6 };
            assert_eq_expected!(expected_count, rows.len());
            for (i, row) in rows.iter().enumerate() {
                assert_eq_expected!(Some(i as u64), row["ssr"]["matchIndex"].as_u64());
            }
            let missing_labels = rows
                .iter()
                .filter(|row| row.get("patternLabel").is_none())
                .count();
            let repeated_labels = rows
                .iter()
                .filter(|row| row["patternLabel"] == "same")
                .count();
            assert_eq_expected!(expected_count / 3, missing_labels);
            assert_eq_expected!(expected_count * 2 / 3, repeated_labels);
        }
    }

    #[test]
    fn streaming_complete_search_emits_all_modules() {
        let mut loaded = fixture::load_result(STREAMING_FIXTURE);
        let args = streaming_args("audit:emit(_@A, _@B)");
        let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
        let mut cli = Fake::default();
        let result = run_ssr(&mut cli, &mut loaded, &searcher, &args, false);
        let outcome = crate::handle_res(
            result.map(|()| crate::CommandOutcome::NotApplicable),
            cli.err(),
        );
        assert_eq_expected!(0, outcome.process_exit_code());
        let (stdout, stderr) = cli.to_strings();
        let mut paths: Vec<String> = stdout
            .lines()
            .map(|line| {
                let row: serde_json::Value = serde_json::from_str(line).unwrap();
                row["path"].as_str().unwrap().to_owned()
            })
            .collect();
        paths.sort();
        assert_eq_expected!(vec!["app_a/src/bad.erl", "app_a/src/good.erl"], paths);
        assert_eq_expected!("", stderr);
    }

    #[test]
    fn streaming_output_failure_joins_producer() {
        let loaded = fixture::load_result(STREAMING_FIXTURE);
        let file_id = loaded
            .analysis()
            .module_file_id(loaded.project_input, "good")
            .unwrap()
            .unwrap();
        let finished = Arc::new(AtomicBool::new(false));
        let worker_finished = finished.clone();
        let (consumed_tx, consumed_rx) = unbounded();
        let result = search_modules_streaming(
            vec![("first".to_owned(), file_id), ("last".to_owned(), file_id)],
            (),
            move |_, name, _| {
                if name == "last" {
                    consumed_rx.recv_timeout(Duration::from_secs(10)).unwrap();
                    worker_finished.store(true, Ordering::SeqCst);
                    return Ok(None);
                }
                Ok(Some(()))
            },
            |()| {
                consumed_tx.send(()).unwrap();
                bail!("injected output failure");
            },
        );
        assert_eq_expected!("injected output failure", result.unwrap_err().to_string());
        assert!(
            finished.load(Ordering::SeqCst),
            "producer must finish before returning an output error"
        );
    }

    #[test]
    fn explicit_file_outside_loaded_project_or_missing_fails_without_rows() {
        let dir = tempfile::tempdir().unwrap();
        for exists in [false, true] {
            let path = dir.path().join("external.erl");
            if exists {
                std::fs::write(&path, "run() -> audit:emit(outside, scope).").unwrap();
            }
            let mut loaded = fixture::load_result(STREAMING_FIXTURE);
            let mut args = streaming_args("audit:emit(_@A, _@B)");
            args.file = Some(path.clone());
            let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
            let mut cli = Fake::default();
            let result = run_ssr(&mut cli, &mut loaded, &searcher, &args, false);
            let outcome = crate::handle_res(
                result.map(|()| crate::CommandOutcome::NotApplicable),
                cli.err(),
            );
            assert_eq_expected!(101, outcome.process_exit_code());
            let (stdout, stderr) = cli.to_strings();
            assert_eq_expected!("", stdout);
            assert!(stderr.contains(path.to_str().unwrap()), "{stderr}");
            let expected = if exists {
                "is not part of the loaded project"
            } else {
                "Could not resolve requested file"
            };
            assert!(stderr.contains(expected), "{stderr}");
        }
    }

    #[test]
    fn explicit_loaded_file_search_remains_scoped() {
        let dir = tempfile::tempdir().unwrap();
        let root = dunce::canonicalize(dir.path()).unwrap();
        let path = root.join("good.erl");
        std::fs::write(&path, "run() -> audit:emit(first, second).").unwrap();
        let mut loaded = fixture::load_result(&format!(
            "//- {}/good.erl app:app_a\n-module(good).\nrun() -> audit:emit(first, second).\n\
             //- {}/bad.erl app:app_a\n-module(bad).\nrun() -> audit:emit(third, fourth).\n",
            root.display(),
            root.display()
        ));
        let mut args = streaming_args("audit:emit(_@A, _@B)");
        args.file = Some(path);
        let searcher = Searcher::Ssr(ssr_diagnostics_config(&args).unwrap());
        let mut cli = Fake::default();
        let result = run_ssr(&mut cli, &mut loaded, &searcher, &args, false);
        assert!(result.is_ok(), "{result:?}");
        let (stdout, stderr) = cli.to_strings();
        let rows: Vec<serde_json::Value> = stdout
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect();
        assert_eq_expected!(1, rows.len());
        assert!(rows[0]["path"].as_str().unwrap().ends_with("good.erl"));
        assert_eq_expected!("", stderr);
    }

    #[test]
    fn normalize_ssr_pattern_bare_pattern() {
        let expected = (None, "ssr: foo(_@X).".to_owned());
        assert_eq_expected!(expected, normalize_ssr_pattern("foo(_@X)"));
    }

    #[test]
    fn normalize_ssr_pattern_already_prefixed() {
        let expected = (None, "ssr: foo(_@X).".to_owned());
        assert_eq_expected!(expected, normalize_ssr_pattern("ssr: foo(_@X)."));
    }

    #[test]
    fn normalize_ssr_pattern_labeled() {
        let expected = (Some("L".to_owned()), "ssr: foo(_@X).".to_owned());
        assert_eq_expected!(expected, normalize_ssr_pattern("L:ssr: foo(_@X)."));
    }

    /// Labels accept any chars except the literal `:ssr: ` delimiter.
    #[test]
    fn normalize_ssr_pattern_label_with_punctuation() {
        let expected = (Some("foo-bar.baz".to_owned()), "ssr: ok.".to_owned());
        assert_eq_expected!(expected, normalize_ssr_pattern("foo-bar.baz:ssr: ok."));
    }

    /// Module-qualified calls like `meck:expect` don't trip the labeling
    /// rule because the `:` isn't followed by `ssr: `.
    #[test]
    fn normalize_ssr_pattern_pattern_only_module_call() {
        let expected = (None, "ssr: meck:expect(_@A).".to_owned());
        assert_eq_expected!(expected, normalize_ssr_pattern("meck:expect(_@A)"));
    }
}
