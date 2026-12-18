/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::env;
use std::fs;
use std::io::IsTerminal;
use std::io::Write;
use std::path::PathBuf;
use std::process;
use std::sync::Arc;
use std::sync::Once;

use anyhow::Result;
use clap::CommandFactory;
use clap::Parser;
use elp::ServerSetup;
use elp::cli;
use elp::cli::Cli;
use elp::watchman::Watchman;
use elp_ide::erlang_service::ESCRIPT;
use elp_log::FileLogger;
use elp_log::Logger;
use elp_log::timeit;
use elp_project_model::buck::BuckQueryConfig;
use elp_project_model::otp::ERL;
use lsp_server::Connection;

mod args;
mod build_info_cli;
mod cli_timing;
mod config_stanza;
#[cfg(unix)]
mod daemon;
mod daemon_protocol;
mod dialyzer_cli;
mod elp_parse_cli;
mod eqwalizer_cli;
mod eqwalizer_onboard_cli;
mod erlang_service_cli;
mod explain_cli;
mod glean;
mod lint_cli;
mod lint_compare;
mod lint_compare_exact;
mod lint_list_cli;
// @fb-only: #[cfg(buck_build)]
// @fb-only: mod meta_only;
mod reporting;
mod shell;
mod ssr_cli;
#[cfg(test)]
mod test_utils;

// Cargo builds install jemalloc here. Buck builds get their allocator from
// `fbcode.default_allocator`, which interposes `malloc` for the whole binary,
// so setting one from Rust as well would link a second copy of jemalloc.
#[cfg(all(not(buck_build), not(any(target_env = "msvc", target_os = "openbsd"))))]
use tikv_jemallocator::Jemalloc;

use crate::args::Args;

#[cfg(all(not(buck_build), not(any(target_env = "msvc", target_os = "openbsd"))))]
#[global_allocator]
static GLOBAL: Jemalloc = Jemalloc;

static INIT: Once = Once::new();

/// Exit code when the `.elp_lint.toml` file cannot be read or parsed.
const LINT_CONFIG_ERROR_EXIT_CODE: i32 = 2;

#[cfg(not(unix))]
const DAEMON_UNSUPPORTED: &str = "ELP daemon mode is not supported on this platform";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CommandOutcome {
    NotApplicable,
    Lint(lint_cli::LintOutcome),
}

impl CommandOutcome {
    fn process_exit_code(self) -> i32 {
        match self {
            Self::NotApplicable => 0,
            Self::Lint(outcome) => outcome.process_exit_code(),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CliRunResult<T> {
    Completed { outcome: T, process_exit_code: i32 },
    Failed { process_exit_code: i32 },
}

impl<T> CliRunResult<T> {
    pub(crate) fn process_exit_code(&self) -> i32 {
        match self {
            Self::Completed {
                process_exit_code, ..
            }
            | Self::Failed { process_exit_code } => *process_exit_code,
        }
    }

    pub(crate) fn execution_succeeded(&self) -> bool {
        matches!(self, Self::Completed { .. })
    }

    pub(crate) fn completed_outcome(&self) -> Option<&T> {
        match self {
            Self::Completed { outcome, .. } => Some(outcome),
            Self::Failed { .. } => None,
        }
    }
}

/// Whether this build uses the daemon when neither `--connect` nor
/// `--no-connect` is given. Open-source builds leave it off for now.
// @fb-only: const DAEMON_BY_DEFAULT: bool = cfg!(unix);
const DAEMON_BY_DEFAULT: bool = false; // @oss-only

/// The daemon needs `watchman`, so it is only the default when that is
/// installed.
fn daemon_by_default() -> bool {
    DAEMON_BY_DEFAULT && Watchman::is_installed()
}

/// Whether to route a command through the persistent daemon. `--connect` and
/// `--no-connect` win over `daemon_by_default`. An explicit `--connect` always
/// routes here, so the caller receives the error that keeps the daemon from
/// starting (missing `watchman`, or an unsupported platform).
fn use_daemon(connect: bool, no_connect: bool, daemon_by_default: impl FnOnce() -> bool) -> bool {
    connect || (!no_connect && daemon_by_default())
}

#[rustfmt::skip]
fn main() {
    // Handle dynamic shell-completion requests (driven by the `COMPLETE` env
    // var) before writing anything to stdout. For normal invocations this
    // returns immediately; for completion requests it prints candidates and
    // exits. This is what powers the dynamic `--module`/`--code` completers.
    clap_complete::CompleteEnv::with_factory(Args::command).complete();

    let _timer = timeit!("main");
    match args::Args::try_parse() {
        Ok(args) => {
            // @fb-only: #[cfg(buck_build)] let subcommand = args.command.as_ref().map(|c| c.as_ref()).unwrap_or("help").to_owned();
            // @fb-only: #[cfg(buck_build)] let code = meta_only::run_with_usage_metadata(&subcommand, || run_cli(args));
            #[cfg(not(buck_build))]
            let code = run_cli(args).process_exit_code();
            process::exit(code);
        }
        Err(err) => {
            // @fb-only: #[cfg(buck_build)] meta_only::log_parser_invocation(&err);
            process::exit(parse_error_exit_code(err));
        }
    }
}

fn parse_error_exit_code(err: clap::Error) -> i32 {
    use clap::error::ErrorKind;
    let code = match err.kind() {
        ErrorKind::DisplayHelp | ErrorKind::DisplayVersion => 0,
        _ => 1,
    };
    let _ = err.print();
    code
}

fn run_cli(args: Args) -> CliRunResult<CommandOutcome> {
    if let Some(shell) = args.bpaf_compat_shell() {
        args::generate_completions(shell, &mut std::io::stdout());
        return CliRunResult::Completed {
            outcome: CommandOutcome::NotApplicable,
            process_exit_code: 0,
        };
    }
    let use_color = args.should_use_color();
    let mut cli: Box<dyn cli::Cli> = if use_color {
        Box::new(cli::Real::default())
    } else {
        Box::new(cli::NoColor::default())
    };
    let res = try_main(&mut *cli, args, std::io::stdout().is_terminal());
    handle_res(res, cli.err())
}

fn handle_res(
    result: Result<CommandOutcome>,
    stderr: &mut dyn Write,
) -> CliRunResult<CommandOutcome> {
    match result {
        Ok(outcome) => {
            if matches!(
                outcome,
                CommandOutcome::Lint(lint_cli::LintOutcome::Findings { has_errors: true })
            ) {
                writeln!(stderr, "Errors found").expect("stderr should accept lint outcome");
            }
            CliRunResult::Completed {
                outcome,
                process_exit_code: outcome.process_exit_code(),
            }
        }
        Err(err) => {
            // `elp lint-compare` returns LintCompareRegression when the
            // diagnostic landscape shifted vs the supplied base. The
            // user-facing detail lives in the report file we already
            // wrote; here we only translate the typed error into a
            // dedicated exit code so callers (CI workflows, scripts) can
            // distinguish "regression detected" from "elp itself failed".
            let process_exit_code = if err.is::<lint_compare::LintCompareRegression>()
                || err.is::<lint_compare_exact::LintCompareExactDifference>()
            {
                1
            } else if err.chain().any(|cause| cause.is::<elp::LintConfigError>()) {
                LINT_CONFIG_ERROR_EXIT_CODE
            } else {
                101
            };
            writeln!(stderr, "{err:#}").expect("stderr should accept execution error");
            CliRunResult::Failed { process_exit_code }
        }
    }
}

fn setup_static(args: &Args) {
    if let Some(erl) = &args.erl {
        let path = dunce::canonicalize(erl).expect("erl path should be valid");
        let mut erl = ERL.write().unwrap();
        *erl = path.to_string_lossy().to_string();
    }

    if let Some(escript) = &args.escript {
        let path = dunce::canonicalize(escript).expect("escript path should be valid");
        let mut escript = ESCRIPT.write().unwrap();
        *escript = path.to_string_lossy().to_string();
    }
}

fn setup_cli_telemetry(args: &Args) {
    match &args.command {
        Some(args::Command::RunServer(_)) => {
            // Do nothing, we have server telemetry
        }
        _ => {
            // Initialize CLI telemetry, if used
            // @fb-only: #[cfg(buck_build)]
            // @fb-only: meta_only::initialize_telemetry();
        }
    }
}

fn try_main(cli: &mut dyn Cli, args: Args, stdout_is_tty: bool) -> Result<CommandOutcome> {
    let logger = setup_logging(&args.log_file, args.no_log_buffering)?;
    setup_cli_telemetry(&args);

    #[cfg(unix)]
    let daemon_startup_options =
        daemon::DaemonStartupOptions::new(args.erl.as_deref(), args.escript.as_deref());
    INIT.call_once(|| setup_static(&args));
    let query_config = BuckQueryConfig::BuildGeneratedCode;
    let use_color = args.should_use_color();
    let Some(mut command) = args.command else {
        let help = args::Args::render_help();
        writeln!(cli, "{help}")?;
        log::logger().flush();
        return Ok(CommandOutcome::NotApplicable);
    };

    command.normalize();
    // Default the output format from whether stdout is a terminal (human → rich
    // text, pipe → JSON) unless the user set `--format` explicitly.
    command.apply_default_format(stdout_is_tty);
    let mut command_outcome = CommandOutcome::NotApplicable;
    match &command {
        args::Command::RunServer(_) => run_server(logger)?,
        args::Command::ParseAll(args) => erlang_service_cli::parse_all(args, cli, &query_config)?,
        args::Command::ParseAllElp(args) => elp_parse_cli::parse_all(args, cli, &query_config)?,
        args::Command::Eqwalize(eqwalize_args)
            if use_daemon(
                eqwalize_args.connect,
                eqwalize_args.no_connect,
                daemon_by_default,
            ) =>
        {
            #[cfg(unix)]
            run_with_daemon_fallback(
                eqwalize_args.connect,
                None,
                cli,
                |cli| eqwalizer_cli::eqwalize_module(eqwalize_args, cli, &query_config, "fallback"),
                |cli| daemon::connect_eqwalize(eqwalize_args, &daemon_startup_options, cli),
            )?;
            #[cfg(not(unix))]
            {
                let _ = eqwalize_args;
                anyhow::bail!(DAEMON_UNSUPPORTED);
            }
        }
        args::Command::Eqwalize(args) => {
            eqwalizer_cli::eqwalize_module(args, cli, &query_config, "standalone")?
        }
        args::Command::EqwalizeAll(eqwalize_all_args)
            if use_daemon(
                eqwalize_all_args.connect,
                eqwalize_all_args.no_connect,
                daemon_by_default,
            ) =>
        {
            #[cfg(unix)]
            {
                run_with_daemon_fallback(
                    eqwalize_all_args.connect,
                    daemon::eqwalize_daemon_incompatibility(
                        eqwalize_all_args.include_generated,
                        eqwalize_all_args.stats,
                    ),
                    cli,
                    |cli| eqwalizer_cli::eqwalize_all(eqwalize_all_args, cli, &query_config),
                    |cli| {
                        daemon::connect_eqwalize_all(
                            eqwalize_all_args,
                            &daemon_startup_options,
                            cli,
                        )
                    },
                )?;
            }
            #[cfg(not(unix))]
            {
                let _ = eqwalize_all_args;
                anyhow::bail!(DAEMON_UNSUPPORTED);
            }
        }
        args::Command::EqwalizeAll(args) => eqwalizer_cli::eqwalize_all(args, cli, &query_config)?,
        args::Command::DialyzeAll(args) => dialyzer_cli::dialyze_all(args, cli)?,
        args::Command::EqwalizeApp(eqwalize_app_args)
            if use_daemon(
                eqwalize_app_args.connect,
                eqwalize_app_args.no_connect,
                daemon_by_default,
            ) =>
        {
            #[cfg(unix)]
            {
                run_with_daemon_fallback(
                    eqwalize_app_args.connect,
                    daemon::eqwalize_daemon_incompatibility(
                        eqwalize_app_args.include_generated,
                        false,
                    ),
                    cli,
                    |cli| eqwalizer_cli::eqwalize_app(eqwalize_app_args, cli, &query_config),
                    |cli| {
                        daemon::connect_eqwalize_app(
                            eqwalize_app_args,
                            &daemon_startup_options,
                            cli,
                        )
                    },
                )?;
            }
            #[cfg(not(unix))]
            {
                let _ = eqwalize_app_args;
                anyhow::bail!(DAEMON_UNSUPPORTED);
            }
        }
        args::Command::EqwalizeApp(args) => eqwalizer_cli::eqwalize_app(args, cli, &query_config)?,
        args::Command::EqwalizerOnboard(args) => {
            eqwalizer_onboard_cli::onboard(args, cli, &query_config)?
        }
        args::Command::EqwalizeStats(args) => {
            eqwalizer_cli::eqwalize_stats(args, cli, &query_config)?
        }
        args::Command::EqwalizeTarget(eqwalize_target_args)
            if use_daemon(
                eqwalize_target_args.connect,
                eqwalize_target_args.no_connect,
                daemon_by_default,
            ) =>
        {
            #[cfg(unix)]
            {
                run_with_daemon_fallback(
                    eqwalize_target_args.connect,
                    daemon::eqwalize_daemon_incompatibility(
                        eqwalize_target_args.include_generated,
                        false,
                    ),
                    cli,
                    |cli| eqwalizer_cli::eqwalize_target(eqwalize_target_args, cli, &query_config),
                    |cli| {
                        daemon::connect_eqwalize_target(
                            eqwalize_target_args,
                            &daemon_startup_options,
                            cli,
                        )
                    },
                )?;
            }
            #[cfg(not(unix))]
            {
                let _ = eqwalize_target_args;
                anyhow::bail!(DAEMON_UNSUPPORTED);
            }
        }
        args::Command::EqwalizeTarget(args) => {
            eqwalizer_cli::eqwalize_target(args, cli, &query_config)?
        }
        args::Command::BuildInfo(args) => {
            build_info_cli::save_build_info(args, cli, &query_config)?
        }
        args::Command::ProjectInfo(args) => {
            build_info_cli::save_project_info(args, cli, &query_config)?
        }
        args::Command::Lint(lint_args)
            if use_daemon(lint_args.connect, lint_args.no_connect, daemon_by_default) =>
        {
            #[cfg(unix)]
            {
                command_outcome = CommandOutcome::Lint(run_with_daemon_fallback(
                    lint_args.connect,
                    daemon::lint_daemon_incompatibility(lint_args),
                    cli,
                    |cli| lint_cli::run_lint_command(lint_args, cli, &query_config),
                    |cli| daemon::connect_lint(lint_args, &daemon_startup_options, cli),
                )?);
            }
            #[cfg(not(unix))]
            {
                let _ = lint_args;
                anyhow::bail!(DAEMON_UNSUPPORTED);
            }
        }
        args::Command::Lint(args) => {
            command_outcome =
                CommandOutcome::Lint(lint_cli::run_lint_command(args, cli, &query_config)?);
        }
        args::Command::LintCompare(args) => lint_compare::run_lint_compare_command(args, cli)?,
        args::Command::LintCompareExact(args) => lint_compare_exact::run(args, cli)?,
        args::Command::Search(ssr_args) | args::Command::Ssr(ssr_args) => {
            ssr_cli::run_ssr_command(ssr_args, cli, &query_config, use_color)?
        }
        args::Command::GenerateCompletions(completion_args) => {
            let mut buf = Vec::new();
            args::generate_completions(completion_args.shell, &mut buf);
            cli.write_all(&buf)?;
        }
        args::Command::Version(_) => writeln!(cli, "elp {}", elp::version())?,
        args::Command::Shell(args) => shell::run_shell(args, cli, &query_config)?,
        #[cfg(unix)]
        args::Command::Daemon(daemon_args) => {
            let cmd = daemon_args.clone().into_command();
            daemon::daemon_command(&cmd, cli, &query_config)?;
        }
        args::Command::Explain(args) => explain_cli::explain(args, cli)?,
        args::Command::LintList(args) => lint_list_cli::lint_list(args, cli)?,
        args::Command::Glean(args) => glean::index(args, cli, &query_config)?,
        args::Command::ConfigStanza(args) => config_stanza::config_stanza(args, cli)?,
    }

    log::logger().flush();

    Ok(command_outcome)
}

#[cfg(unix)]
fn run_with_daemon_fallback<T>(
    explicit_connect: bool,
    incompatibility: Option<&str>,
    cli: &mut dyn Cli,
    standalone: impl FnOnce(&mut dyn Cli) -> Result<T>,
    connected: impl FnOnce(&mut dyn Cli) -> Result<T>,
) -> Result<T> {
    if let Some(reason) = incompatibility {
        cli.info(&format!("{reason}; running without the daemon"))?;
        return standalone(cli);
    }

    match connected(cli) {
        Ok(outcome) => Ok(outcome),
        Err(error) if !explicit_connect && daemon::is_daemon_unavailable(&error) => {
            cli.info(&format!("{error:#}; running without the daemon"))?;
            standalone(cli)
        }
        Err(error) => Err(error),
    }
}

fn setup_logging(log_file: &Option<PathBuf>, no_buffering: bool) -> Result<Logger> {
    // TODO: Audit that the environment access only happens in single-threaded code.
    unsafe { env::set_var("RUST_BACKTRACE", "short") };

    let log_file = match log_file {
        Some(path) => {
            if let Some(parent) = path.parent() {
                let _ = fs::create_dir_all(parent);
            }
            Some(fs::File::create(path)?)
        }
        None => None,
    };
    let filter = env::var("ELP_LOG").ok();
    let file_logger = FileLogger::new(log_file, no_buffering, filter.as_deref());

    let logger = Logger::default();
    logger.register_logger("default", Arc::new(file_logger));
    logger.install();

    Ok(logger)
}

fn run_server(logger: Logger) -> Result<()> {
    elp::ensure_rayon_pool();
    log::info!("server will start, pid: {}", process::id());
    let (connection, io_threads) = Connection::stdio();

    ServerSetup::new(connection, logger)
        .to_server()?
        .main_loop()?;

    io_threads.join()?;
    log::info!("server did shut down");

    Ok(())
}

// To run the tests
// cargo test --package elp --bin elp

#[cfg(test)]
mod tests {
    use std::cell::Cell;
    use std::env::current_dir;
    use std::ffi::OsString;
    use std::path::Path;
    use std::str;
    use std::sync::Arc;
    use std::sync::LazyLock;

    use anyhow::Context;
    use clap::Parser;
    use elp::build;
    use elp::build::load;
    use elp::build::load::LoadConfig;
    use elp::cli::Fake;
    use elp::sort_by_file_size_descending;
    use elp_eqwalizer::EqwalizerConfig;
    use elp_eqwalizer::EqwalizerDiagnostics;
    use elp_eqwalizer::Mode;
    use elp_eqwalizer::db::EqwalizerConfigInput;
    use elp_ide::TextSize;
    use elp_ide::elp_ide_db::diagnostic_code::BASE_URL;
    use elp_ide::elp_ide_db::elp_base_db::AppType;
    use elp_ide::elp_ide_db::elp_base_db::FileId;
    use elp_ide::elp_ide_db::elp_base_db::FilePosition;
    use elp_ide::elp_ide_db::elp_base_db::ModuleName;
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_project_model::AppName;
    use elp_project_model::DiscoverConfig;
    use elp_project_model::ProjectManifest;
    use elp_project_model::buck::BuckConfig;
    use elp_project_model::buck::BuckQueryConfig;
    use elp_project_model::buck::get_prelude_cell;
    use elp_project_model::otp::Otp;
    use expect_test::ExpectFile;
    use expect_test::expect;
    use paths::Utf8PathBuf;
    use rayon::prelude::*;
    use regex::Regex;
    use tempfile::Builder;
    use tempfile::TempDir;
    use test_case::test_case;
    use vfs::AbsPathBuf;

    use super::*;
    use crate::args::Format;

    const BUCK_QUERY_CONFIG: BuckQueryConfig = BuckQueryConfig::BuildGeneratedCode;

    #[cfg(unix)]
    #[test]
    fn use_daemon_defaults_on_and_respects_no_connect() {
        // Connect is the default on Unix.
        assert!(
            use_daemon(false, false, || true),
            "default should use the daemon"
        );
        // --no-connect opts out.
        assert!(
            !use_daemon(false, true, || true),
            "--no-connect should run standalone"
        );
        assert!(use_daemon(true, false, || true));
    }

    #[test]
    fn use_daemon_requires_watchman_unless_explicit() {
        assert!(
            !use_daemon(false, false, || false),
            "without watchman the default should run standalone"
        );
        assert!(
            use_daemon(true, false, || false),
            "--connect should still try the daemon and report why it cannot start"
        );
        assert!(
            !use_daemon(false, true, || panic!(
                "--no-connect should not look for watchman"
            )),
            "--no-connect should run standalone"
        );
    }

    #[test]
    fn clean_lint_is_execution_success() {
        let mut stderr = Vec::new();
        let actual = handle_res(
            Ok(CommandOutcome::Lint(lint_cli::LintOutcome::Clean)),
            &mut stderr,
        );
        let expected = CliRunResult::Completed {
            outcome: CommandOutcome::Lint(lint_cli::LintOutcome::Clean),
            process_exit_code: 0,
        };

        assert_eq_expected!(expected, actual);
        assert_eq_expected!(0, actual.process_exit_code());
        assert!(actual.execution_succeeded());
        let expected_outcome = Some(&CommandOutcome::Lint(lint_cli::LintOutcome::Clean));
        assert_eq_expected!(expected_outcome, actual.completed_outcome());
        assert!(stderr.is_empty(), "clean lint should not write to stderr");
    }

    #[test]
    fn lint_findings_preserve_exit_101_as_execution_success() {
        let mut stderr = Vec::new();
        let findings = lint_cli::LintOutcome::Findings { has_errors: true };
        let actual = handle_res(Ok(CommandOutcome::Lint(findings)), &mut stderr);
        let expected = CliRunResult::Completed {
            outcome: CommandOutcome::Lint(findings),
            process_exit_code: 101,
        };

        assert_eq_expected!(expected, actual);
        assert_eq_expected!(101, actual.process_exit_code());
        assert!(actual.execution_succeeded());
        let expected_outcome = Some(&CommandOutcome::Lint(findings));
        assert_eq_expected!(expected_outcome, actual.completed_outcome());
        let expected_stderr = b"Errors found\n".to_vec();
        assert_eq_expected!(expected_stderr, stderr);
    }

    #[cfg(unix)]
    #[test]
    fn lint_config_error_behind_daemon_unavailable_exits_2() {
        let mut stderr = Vec::new();
        let config_error =
            elp::read_lint_config_file(Path::new("."), Some(Path::new("does_not_exist.toml")))
                .expect_err("a missing --config-file should not be readable");
        let error = daemon::DaemonUnavailable::new(config_error.into()).into();
        let actual = handle_res(Err(error), &mut stderr);
        let expected = CliRunResult::Failed {
            process_exit_code: LINT_CONFIG_ERROR_EXIT_CODE,
        };

        assert_eq_expected!(expected, actual);
    }

    #[test]
    fn lint_operational_error_is_execution_failure() {
        let mut stderr = Vec::new();
        let actual = handle_res(Err(anyhow::anyhow!("project load failed")), &mut stderr);
        let expected = CliRunResult::Failed {
            process_exit_code: 101,
        };

        assert_eq_expected!(expected, actual);
        assert_eq_expected!(101, actual.process_exit_code());
        assert!(!actual.execution_succeeded());
        assert_eq_expected!(None, actual.completed_outcome());
        let expected_stderr = b"project load failed\n".to_vec();
        assert_eq_expected!(expected_stderr, stderr);
    }

    #[test]
    fn connect_and_no_connect_conflict() {
        let result =
            args::Args::try_parse_from(["elp", "eqwalize", "--connect", "--no-connect", "app_a"]);
        assert!(result.is_err(), "opposing daemon flags must be rejected");
    }

    #[cfg(unix)]
    #[test]
    fn implicit_daemon_unavailability_falls_back_to_standalone() {
        let standalone_ran = Cell::new(false);
        let mut cli = Fake::default();

        run_with_daemon_fallback(
            false,
            None,
            &mut cli,
            |_| {
                standalone_ran.set(true);
                Ok(())
            },
            |_| Err(daemon::DaemonUnavailable::new(anyhow::anyhow!("socket unavailable")).into()),
        )
        .expect("implicit daemon use should fall back");

        assert!(standalone_ran.get());
    }

    #[cfg(unix)]
    #[test]
    fn explicit_connect_preserves_daemon_unavailability_error() {
        let standalone_ran = Cell::new(false);
        let mut cli = Fake::default();

        let result = run_with_daemon_fallback(
            true,
            None,
            &mut cli,
            |_| {
                standalone_ran.set(true);
                Ok(())
            },
            |_| Err(daemon::DaemonUnavailable::new(anyhow::anyhow!("socket unavailable")).into()),
        );

        assert!(result.is_err());
        assert!(!standalone_ran.get());
    }

    #[cfg(unix)]
    #[test]
    fn implicit_daemon_command_failure_does_not_rerun_standalone() {
        let standalone_ran = Cell::new(false);
        let mut cli = Fake::default();

        let result = run_with_daemon_fallback(
            false,
            None,
            &mut cli,
            |_| {
                standalone_ran.set(true);
                Ok(())
            },
            |_| anyhow::bail!("daemon command failed"),
        );

        assert!(result.is_err());
        assert!(!standalone_ran.get());
    }

    macro_rules! args_vec {
        ($($e:expr$(,)?)+) => {
            vec![$(OsString::from($e),)+]
        }
    }

    use crate::test_utils::project_path;
    use crate::test_utils::resource_file;

    fn elp(args: Vec<OsString>) -> (String, String, i32) {
        elp_with_stdout_tty(args, true)
    }

    fn elp_with_stdout_tty(args: Vec<OsString>, stdout_is_tty: bool) -> (String, String, i32) {
        let (cli, code) = run_elp(args, stdout_is_tty);
        let (stdout, stderr) = cli.to_strings();
        (stdout, stderr, code)
    }

    fn elp_with_tagged_output(args: Vec<OsString>) -> (String, String, String, i32) {
        let (cli, code) = run_elp(args, true);
        let (stdout, stderr, tagged) = cli.to_strings_with_tagged();
        (stdout, stderr, tagged, code)
    }

    fn run_elp(args: Vec<OsString>, stdout_is_tty: bool) -> (Fake, i32) {
        // Enable manifest caching for tests — the config files in test
        // fixtures never change, and this avoids re-spawning rebar3/erl
        // subprocesses for every test case (~25× faster for ::rebar tests).
        elp_project_model::enable_project_cache();

        let mut cli = Fake::default();
        let mut full_args = vec![OsString::from("elp")];
        full_args.extend(args);
        let mut args = args::Args::try_parse_from(full_args).unwrap();
        // The daemon is the default, but these tests exercise the standalone
        // code paths (spawning a background daemon in-test would hang). Opt out
        // unless a test passed --connect explicitly.
        if let Some(command) = args.command.as_mut() {
            command.disable_daemon();
        }
        let res = try_main(&mut cli, args, stdout_is_tty);
        let result = handle_res(res, cli.err());
        let code = result.process_exit_code();
        (cli, code)
    }

    #[test]
    fn piped_warning_only_diagnostics_exit_successfully() {
        let diagnostics_project = project_path("diagnostics");
        let (stdout, stderr, code) = elp_with_stdout_tty(
            args_vec![
                "parse-elp",
                "--project",
                &diagnostics_project,
                "--file",
                diagnostics_project.join("app_a/src/diagnostics_warnings.escript"),
            ],
            false,
        );
        assert_eq_expected!(0, code);
        assert!(stdout.contains("\"severity\":\"warning\""), "got: {stdout}");
        assert!(stderr.is_empty(), "got: {stderr}");

        let linter_project = project_path("linter");
        let (stdout, stderr, code) = elp_with_stdout_tty(
            args_vec![
                "lint",
                "--no-stream",
                "--experimental",
                "--diagnostic-ignore",
                "W0011",
                "--config-file",
                linter_project.join("elp_lint_test_ignore.toml"),
                "--project",
                &linter_project,
            ],
            false,
        );
        assert_eq_expected!(0, code);
        assert!(stdout.contains("\"severity\":\"warning\""), "got: {stdout}");
        assert!(stderr.is_empty(), "got: {stderr}");
    }

    fn make_tmp_dir() -> TempDir {
        TempDir::new().expect("Could not create temporary directory")
    }

    #[test_case("--buck-quick-start" ; "buck_quick_start")]
    #[test_case("--no-buck-generated" ; "no_buck_generated")]
    fn removed_buck_flag_is_rejected(flag: &str) {
        for args in [["elp", flag, "version"], ["elp", "version", flag]] {
            let error = args::Args::try_parse_from(args)
                .expect_err("removed Buck flags must be rejected in either position");
            assert_eq_expected!(clap::error::ErrorKind::UnknownArgument, error.kind());
        }
    }

    #[test]
    fn etf_files_from_dummy_project_are_generated() {
        // Create tmp dir for output, typically /tmp/elp_xxxxxx on unix.
        let tmp = Builder::new().prefix("elp_").tempdir().unwrap();
        let outdir = PathBuf::from(tmp.path());
        let (_stdout, stderr, code) = elp(args_vec![
            "parse-all",
            "--project",
            project_path("standard"),
            "--to",
            tmp.path(),
        ]);
        // Now check .etf files were generated.
        let exists = |p| outdir.join(p).exists();
        assert!(exists("app_a.etf"));
        assert!(exists("app_a_SUITE.etf"));
        assert!(exists("app_a_mod2.etf"));
        assert!(exists("app_b.etf"));
        // The source file has a syntax error, so we don't create an etf
        assert!(!exists("parse_error_a_example_bad.etf"));
        assert_eq!(code, 0);
        assert!(stderr.is_empty());
    }

    fn parse_all_complete(project: &str) -> Result<i32> {
        // Just check the command returns.
        let tmp = Builder::new().prefix("elp_parse_all_").tempdir().unwrap();
        let (_stdout, _stderr, code) = elp(args_vec![
            "parse-all",
            "--project",
            project_path(project),
            "--to",
            tmp.path(),
        ]);
        Ok(code)
    }

    fn eqwalize_snapshot(project: &str, module: &str, fast: bool, buck: bool) {
        eqwalize_snapshot_json(project, module, fast, buck, false);
    }

    fn eqwalize_snapshot_json(project: &str, module: &str, fast: bool, buck: bool, json: bool) {
        let mut args = args_vec!["eqwalize", module];
        if !buck {
            args.push("--rebar".into());
        }
        if json {
            args.push("--format".into());
            args.push("json".into());
        }
        let (args, path) = add_project(args, project, None, None);
        let fast_str = if fast { "_fast" } else { "" };
        let extension = if json { "jsonl" } else { "pretty" };
        let exp_path = resource_file(&format!(
            "{}/eqwalize_{}{}.{}",
            project, module, fast_str, extension
        ));

        let (stdout, stderr, tagged, code) = elp_with_tagged_output(args);
        match code {
            0 => assert!(stderr.is_empty()),
            _ => assert!(stdout.is_empty()),
        }
        assert_normalised_file(exp_path, &tagged, &path, false, false);
    }

    // We can't run eqwalize_snapshot on all individual snapshots as running a new eqWAlizer
    // instance for each one is too costly.
    // This function is a simplified/inlined version of eqwalizer_cli::eqwalize_app,
    // with panics in case of failures, and checks eqWAlization results per module.
    pub fn eqwalize_all_snapshots(project: &str, app: &str, buck: bool, config: EqwalizerConfig) {
        let cli = Fake::default();
        let project_config = DiscoverConfig::new(!buck, "test");
        let project_path = project_path(project);
        let mut loaded = load::load_project_at(
            &cli,
            &project_path,
            project_config,
            LoadConfig::new(Mode::Cli, BUCK_QUERY_CONFIG),
        )
        .with_context(|| format!("Failed to load project at {}", project_path.display()))
        .unwrap();
        EqwalizerConfigInput::set(loaded.analysis_host.raw_database_mut(), Arc::new(config));
        build::compile_deps(&mut loaded, &cli)
            .with_context(|| format!("Failed to compile deps for project {project}"))
            .unwrap();

        let analysis = loaded.analysis();
        let module_index = analysis
            .module_index(loaded.project_input)
            .with_context(|| format!("No module index for project {project}"))
            .unwrap();
        let file_ids: Vec<FileId> = module_index
            .iter_own()
            .filter_map(|(_name, file_id)| {
                if analysis.file_app_name(file_id).ok()? == Some(AppName(app.into())) {
                    Some(file_id)
                } else {
                    None
                }
            })
            .collect();

        let mut file_ids = file_ids;
        // Sort biggest modules first to reduce long-tail in parallel processing
        sort_by_file_size_descending(&analysis, &mut file_ids, |id| *id);

        let files_count = file_ids.len();
        let project_input = loaded.project_input;
        // Use 4 instances for tests, round-robin to balance chunk sizes
        let chunks = elp_ide::distribute_round_robin(file_ids.clone(), 4.min(files_count));
        let output = chunks
            .into_iter()
            .par_bridge()
            .map_with(analysis.clone(), move |analysis, chunk| {
                analysis
                    .eqwalizer_diagnostics(project_input, chunk)
                    .expect("cancelled")
            })
            .fold(EqwalizerDiagnostics::default, |acc, output| {
                acc.combine((*output).clone())
            })
            .reduce(EqwalizerDiagnostics::default, |acc, other| {
                acc.combine(other)
            });

        match output {
            EqwalizerDiagnostics::Diagnostics {
                errors: diagnostics_by_module,
                ..
            } => {
                for file_id in file_ids {
                    let mut cli = Fake::default();
                    let module = module_index.module_for_file(file_id).unwrap();
                    {
                        let mut report = reporting::Report::for_command(&mut cli, Format::Human);
                        if let Some(diagnostics) = diagnostics_by_module.get(module.as_str()) {
                            report
                                .write_eqwalizer_diagnostics(
                                    &analysis,
                                    &loaded,
                                    file_id,
                                    diagnostics,
                                )
                                .with_context(|| {
                                    format!("Failed to write diagnostics for {}", module.as_str())
                                })
                                .unwrap();
                        }
                        report
                            .write_error_summary()
                            .with_context(|| {
                                format!("Failed to write error summary for {}", module.as_str())
                            })
                            .unwrap();
                    }

                    let exp_path =
                        resource_file(&format!("{}/{}/{}.pretty", project, app, module.as_str()));
                    let (_, _, tagged) = cli.to_strings_with_tagged();

                    let otp_version = Otp::version().expect("MISSING OTP VERSION");
                    let otp_version_regex =
                        regex::bytes::Regex::new(&format!("{}OTP([0-9]+)Only", "@")).unwrap();
                    let contents = analysis.file_text(file_id).unwrap();
                    let otp_version_capture = otp_version_regex
                        .captures(&contents.as_bytes()[0..(2001.min(contents.len()))]);
                    if let Some((_, [otp_version_only])) =
                        otp_version_capture.map(|cap| cap.extract())
                    {
                        if otp_version_only == otp_version.as_bytes() {
                            assert_normalised_file(exp_path, &tagged, &project_path, false, false);
                        }
                    } else {
                        assert_normalised_file(exp_path, &tagged, &project_path, false, false);
                    }
                }
            }
            EqwalizerDiagnostics::NoAst { module } => {
                panic!("Could not run tests because module {module} was not found")
            }
            EqwalizerDiagnostics::Error(error) => {
                panic!("Could not run tests: {error}")
            }
        }
    }

    #[test]
    fn elp_parse_all_report_compile_error() {
        // We just check the process doesn't hang. See T114609762.
        let code = parse_all_complete("parse_error").unwrap();
        assert_eq!(code, 101);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_diagnostics_match_snapshot_app_a(buck: bool) {
        eqwalize_snapshot("standard", "app_a", false, buck);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_diagnostics_match_snapshot_app_a_json(buck: bool) {
        eqwalize_snapshot_json("standard", "app_a", false, buck, true);
    }

    #[test]
    fn eqwalize_stats_deprecation_keeps_stdout_structured() {
        let (args, _path) = add_project(
            args_vec!["eqwalize-stats", "--include-generated", "--rebar"],
            "standard",
            None,
            None,
        );
        let (stdout, stderr, code) = elp(args);

        assert_eq_expected!(0, code);
        assert!(
            stdout
                .lines()
                .all(|line| serde_json::from_str::<serde_json::Value>(line).is_ok()),
            "eqwalize-stats stdout should contain only JSON diagnostics: {stdout}"
        );
        assert!(
            stderr.contains("--include-generated"),
            "deprecation warning should be written to stderr: {stderr}"
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_diagnostics_match_snapshot_app_a_mod2(buck: bool) {
        eqwalize_snapshot("standard", "app_a_mod2", true, buck);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_diagnostics_match_snapshot_app_a_lists(buck: bool) {
        eqwalize_snapshot("standard", "app_a_lists", true, buck);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_fails_on_bad_module_name(buck: bool) {
        eqwalize_snapshot("standard", "meinong", false, buck);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_fails_on_bad_parse(buck: bool) {
        eqwalize_snapshot("parse_error", "parse_error_a_bad", false, buck);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_fails_on_bad_parse_of_related_module(buck: bool) {
        eqwalize_snapshot("parse_error", "parse_error_a_reference_bad", false, buck);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_succeeds_even_when_unrelated_module_has_parse_error(buck: bool) {
        eqwalize_snapshot("parse_error", "parse_error_a", false, buck);
    }

    #[test]
    fn eqwalize_reports_invalid_abstract_code() {
        eqwalize_snapshot("parse_transform", "invalid_code", false, false);
    }

    #[test]
    fn eqwalize_continues_after_invalid_abstract_code() {
        simple_snapshot(
            args_vec!["eqwalize", "invalid_code", "type_error"],
            "parse_transform",
            resource_file("parse_transform/eqwalize_invalid_code_type_error.pretty"),
            false,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_diagnostics_match_snapshot_jsonl(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize-all", "--format", "json"],
            "standard",
            resource_file("standard/eqwalize_all_diagnostics.jsonl"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_diagnostics_match_snapshot_github(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize-all", "--format", "github"],
            "standard",
            resource_file("standard/eqwalize_all_diagnostics.github"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_diagnostics_match_snapshot_jsonl_gen(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize-all", "--format", "json"],
            "standard",
            resource_file("standard/eqwalize_all_diagnostics_gen.jsonl"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_diagnostics_match_snapshot_pretty(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize-all"],
            "standard",
            resource_file("standard/eqwalize_all_diagnostics.pretty"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_app_diagnostics_match_snapshot_pretty(buck: bool) {
        let expected = if buck {
            resource_file("standard/eqwalize_app_diagnostics.pretty")
        } else {
            resource_file("standard/eqwalize_app_diagnostics_rebar.pretty")
        };
        simple_snapshot(
            args_vec!["eqwalize-app", "app_a",],
            "standard",
            expected,
            buck,
            None,
        );
    }

    #[test_case(true  ; "buck")]
    fn eqwalize_target_diagnostics_match_snapshot_pretty(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize-target", "//standard:app_a",],
            "standard",
            resource_file("standard/eqwalize_target_diagnostics.pretty"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_app_diagnostics_match_snapshot_pretty_gen(buck: bool) {
        let expected = if buck {
            resource_file("standard/eqwalize_app_diagnostics_gen.pretty")
        } else {
            resource_file("standard/eqwalize_app_diagnostics_gen_rebar.pretty")
        };

        simple_snapshot(
            args_vec!["eqwalize-app", "app_a",],
            "standard",
            expected,
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_reports_cascading_syntax_errors(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize", "parse_error_a_cascade",],
            "diagnostics",
            resource_file("standard/eqwalize_all_parse_error_cascade.pretty"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics1(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "diagnostics",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics1.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_severity(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "parse-elp",
                "--module",
                "diagnostics",
                "--severity",
                "error"
            ],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_error.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_elp_file_attribute(buck: bool) {
        simple_snapshot(
            args_vec!["parse-elp", "--module", "file_attribute",],
            "diagnostics",
            resource_file("diagnostics/parse_elp_file_attribute.stdout"),
            buck,
            None,
        );
    }

    #[test]
    // Can only be buck test, --rebar ignores other config
    fn eqwalize_all_reads_json_config() {
        simple_snapshot_with_json_config(
            args_vec!["parse-elp", "--module", "diagnostics",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics1.stdout"),
            true,
            None,
            Some("test_build_info.json"),
            101,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_json(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "diagnostics", "--format", "json"],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_json.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_exclude_generated(buck: bool) {
        simple_snapshot(
            args_vec!["parse-elp", "--module", "erlang_diagnostics_errors_gen"],
            "diagnostics",
            resource_file("standard/parse_all_diagnostics_exclude_generated.jsonl"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_include_generated(buck: bool) {
        simple_snapshot(
            args_vec![
                "parse-elp",
                "--module",
                "erlang_diagnostics_errors_gen",
                "--include-generated"
            ],
            "diagnostics",
            resource_file("standard/parse_all_diagnostics_include_generated.jsonl"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_related(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "cascading",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_cascading.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_syntax_errors(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "syntax",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_syntax.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_hrl(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_hrl.stdout"),
            buck,
            Some("app_a/include/broken_diagnostics.hrl"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_broken_parse_trans(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_broken_parse_trans.stdout"),
            buck,
            Some("app_a/src/broken_parse_trans.erl"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_escript1(buck: bool) {
        simple_snapshot(
            args_vec!["parse-elp",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_escript.stdout"),
            buck,
            Some("app_a/src/diagnostics.escript"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_escript2(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_errors_escript.stdout"),
            buck,
            Some("app_a/src/diagnostics_errors.escript"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_diagnostics_escript3(buck: bool) {
        simple_snapshot(
            args_vec!["parse-elp",],
            "diagnostics",
            resource_file("diagnostics/parse_all_diagnostics_warnings_escript.stdout"),
            buck,
            Some("app_a/src/diagnostics_warnings.escript"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_otp_fix(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "otp_7655",],
            "diagnostics",
            resource_file("diagnostics/parse_all_otp_7655.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_all_crlf_file(buck: bool) {
        simple_snapshot(
            args_vec!["parse-elp", "--include-generated", "--module", "crlf",],
            "diagnostics",
            resource_file("diagnostics/parse_all_crlf.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_elp_report_system_stats(buck: bool) {
        simple_snapshot_output_contains(
            args_vec!["parse-elp", "--report-system-stats", "--module", "app_a"],
            "standard",
            &["Memory usage:", "allocated:", "active:", "resident:", "VFS"],
            buck,
            None,
            0,
        );
    }

    #[test]
    fn build_info_json_not_buck() {
        let tmp_dir = make_tmp_dir();
        let tmp_file = tmp_dir.path().join("test_build_info.json");
        let project = "diagnostics";
        let path_str = project_path(project).join("test_build_info.json");
        let args = args_vec![
            "build-info",
            "--to",
            tmp_file.clone(),
            "--project",
            path_str
        ];
        let (stdout, stderr, code) = elp(args);
        assert_eq!(
            code, 0,
            "failed with unexpected exit code: got {} not {}\nstdout:\n{}\nstderr:\n{}",
            code, 0, stdout, stderr
        );
        assert!(
            stderr.is_empty(),
            "expected stderr to be empty, got:\n{stderr}"
        );
        assert!(tmp_file.clone().exists());
        let content = fs::read_to_string(tmp_file).unwrap();
        expect![[r#"
            {
              "apps": [
                {
                  "name": "app_a",
                  "dir": "app_a",
                  "src_dirs": [
                    "src"
                  ],
                  "extra_src_dirs": [
                    "test"
                  ],
                  "include_dirs": [
                    "include"
                  ],
                  "macros": {
                    "MEANING_OF_LIFE": "fortytwo",
                    "TEST": "true",
                    "COMMON_TEST": "true"
                  }
                }
              ],
              "deps": []
            }"#]]
        .assert_eq(content.as_str());
    }

    #[test]
    fn build_info_json_buck() {
        let tmp_dir = make_tmp_dir();
        let tmp_file = tmp_dir.path().join("test_build_info.json");
        let project = "diagnostics";
        let path_str = project_path(project);
        let args = args_vec![
            "build-info",
            "--to",
            tmp_file.clone(),
            "--project",
            path_str.clone()
        ];
        let (stdout, stderr, code) = elp(args);
        assert_eq!(
            code, 0,
            "failed with unexpected exit code: got {} not {}\nstdout:\n{}\nstderr:\n{}",
            code, 0, stdout, stderr
        );
        assert!(
            stderr.is_empty(),
            "expected stderr to be empty, got:\n{stderr}"
        );
        assert!(tmp_file.clone().exists());
        let content = fs::read_to_string(tmp_file).unwrap();
        let mut buck_config = BuckConfig::default();
        buck_config.buck_root = Some(AbsPathBuf::assert_utf8(
            current_dir().unwrap().join(&path_str),
        ));
        let prelude_cell = get_prelude_cell(&buck_config).expect("could not get prelude");

        let project_root = load::canonicalize_project_root(&path_str).unwrap();
        buck_config.buck_root = Some(project_root.clone());
        let canonical_prelude_cell =
            get_prelude_cell(&buck_config).expect("could not get canonical prelude");
        let prelude_cells = [prelude_cell, canonical_prelude_cell]
            .map(|path| AbsPathBuf::assert(Utf8PathBuf::from(path)));
        let content = normalise_prelude_apps(&content, &project_root, &prelude_cells);

        expect![[r#"
            {
              "apps": [
                {
                  "dir": "app_a/test",
                  "extra_src_dirs": [
                    ""
                  ],
                  "include_dirs": [],
                  "macros": {
                    "COMMON_TEST": "true",
                    "TEST": "true"
                  },
                  "name": "app_a_SUITE",
                  "src_dirs": []
                },
                {
                  "dir": "/[prelude]//erlang/common_test/test_exec/src",
                  "name": "test_exec"
                },
                {
                  "dir": "/[prelude]//erlang/common_test/common",
                  "name": "common"
                },
                {
                  "dir": "/[prelude]//erlang/common_test/cth_hooks/src",
                  "name": "cth_hooks"
                },
                {
                  "dir": "/[prelude]//erlang/shell/src",
                  "name": "buck2_shell_utils"
                },
                {
                  "dir": "/[prelude]//erlang/common_test/test_binary/src",
                  "name": "test_binary"
                },
                {
                  "dir": "/[prelude]//erlang/common_test/test_cli_lib/src",
                  "name": "test_cli_lib"
                },
                {
                  "dir": "app_a",
                  "extra_src_dirs": [],
                  "include_dirs": [
                    "include"
                  ],
                  "macros": {
                    "COMMON_TEST": "true",
                    "TEST": "true"
                  },
                  "name": "app_a",
                  "src_dirs": [
                    "src"
                  ]
                }
              ],
              "deps": []
            }"#]]
        .assert_eq(content.as_str());
    }

    /// Keep only the path and name of each prelude app: its source layout
    /// depends on the Buck2 release, not ELP.
    fn normalise_prelude_apps(
        content: &str,
        project_root: &AbsPathBuf,
        prelude_cells: &[AbsPathBuf],
    ) -> String {
        let mut json: serde_json::Value = serde_json::from_str(content).unwrap();
        for app in json["apps"]
            .as_array_mut()
            .expect("build info should have an `apps` array")
        {
            let dir = app["dir"].as_str().expect("app should have a directory");
            let dir = project_root.absolutize(dir);
            if let Some(relative) = prelude_cells.iter().find_map(|root| dir.strip_prefix(root)) {
                let relative = relative.as_str().replace(std::path::MAIN_SEPARATOR, "/");
                *app = serde_json::json!({
                    "dir": format!("/[prelude]//{relative}"),
                    "name": app["name"],
                });
            }
        }
        json.sort_all_objects();
        serde_json::to_string_pretty(&json).unwrap()
    }

    #[test]
    fn rebar_on_request_reads_elp_toml() {
        // `diagnostics` has a `rebar.config` and an `.elp.toml` with both
        // `[buck] enabled = true` and `[eqwalizer] enable_all = false`.
        let (elp_config, manifest) = load::discover_manifest(
            &project_path("diagnostics/app_a"),
            &DiscoverConfig::rebar(None),
        )
        .unwrap();
        assert!(
            matches!(manifest, ProjectManifest::Rebar(_)),
            "the project should be loaded with rebar3"
        );
        assert!(
            !elp_config.eqwalizer.enable_all,
            "[eqwalizer] should be read from the .elp.toml next to rebar.config"
        );
    }

    #[test]
    fn end_to_end_docs_fixture_has_external_documentation() {
        let loaded = load::load_project_at(
            &Fake::default(),
            &project_path("end_to_end"),
            DiscoverConfig::buck(),
            LoadConfig::new(Mode::Cli, BUCK_QUERY_CONFIG),
        )
        .expect("the VS Code end-to-end project should load");
        let analysis = loaded.analysis();
        let file_id = analysis
            .module_index(loaded.project_input)
            .expect("the end-to-end module index should be available")
            .file_for_module(&ModuleName::new("docs"))
            .expect("the docs fixture should be in the module index");
        let text = analysis
            .file_text(file_id)
            .expect("docs should be readable");
        let offset = text
            .rfind("my_function()")
            .expect("the fixture should call my_function")
            + "my_".len();
        let links = analysis
            .external_docs(FilePosition {
                file_id,
                offset: TextSize::new(offset as u32),
            })
            .expect("external documentation should be available")
            .unwrap_or_default();
        let actual_urls: Vec<_> = links.iter().map(|link| link.uri.as_str()).collect();
        assert_eq_expected!(
            vec![
                "https://www.internalfb.com/intern/staticdocs/whatsapp-server/docs.html#my_function/0"
            ],
            actual_urls,
            "the VS Code docs fixture should keep its external documentation link"
        );
    }

    #[test]
    fn bundled_eqwalizer_support_is_loaded() {
        let loaded = load::load_project_at(
            &Fake::default(),
            &project_path("custom_build_tool"),
            DiscoverConfig::buck(),
            LoadConfig::new(Mode::Cli, BUCK_QUERY_CONFIG),
        )
        .unwrap();
        let file_id = loaded
            .analysis()
            .module_index(loaded.project_input)
            .unwrap()
            .file_for_module(&ModuleName::new("eqwalizer_specs"))
            .expect("the bundled eqwalizer_specs should be in the module index");
        let path = loaded.file_path(file_id).to_string();
        assert!(
            Path::new(&path).ends_with("eqwalizer_support/src/eqwalizer_specs.erl"),
            "eqwalizer_specs should come from the bundled app, got {path}"
        );
        let analysis = loaded.analysis();
        let project = analysis
            .project(file_id)
            .unwrap()
            .expect("the bundled app should belong to a project");
        let otp = analysis.with_db(|db| project.otp(db)).unwrap();
        assert_eq!(
            otp,
            Some(project),
            "the bundled app should be shared by all projects, in the project with the OTP apps"
        );
        assert_eq_expected!(
            Some(AppType::Bundled),
            analysis.file_app_type(file_id).unwrap(),
            "the bundled app should not be an OTP app"
        );
        let text = analysis.file_text(file_id).unwrap();
        let offset = text
            .find("-module(eqwalizer_specs)")
            .expect("eqwalizer_specs should have a module attribute")
            + "-module(e".len();
        let links = analysis
            .external_docs(FilePosition {
                file_id,
                offset: TextSize::new(offset as u32),
            })
            .unwrap()
            .unwrap_or_default();
        assert!(
            links.iter().all(|link| !link.uri.contains("erlang.org")),
            "the bundled modules should not link to the OTP docs, got {links:?}"
        );
    }

    #[test]
    fn project_eqwalizer_specs_shadows_the_bundled_one() {
        let loaded = load::load_project_at(
            &Fake::default(),
            &project_path("standard"),
            DiscoverConfig::new(true, "test"),
            LoadConfig::new(Mode::Cli, BUCK_QUERY_CONFIG),
        )
        .unwrap();
        let file_id = loaded
            .analysis()
            .module_index(loaded.project_input)
            .unwrap()
            .file_for_module(&ModuleName::new("eqwalizer_specs"))
            .expect("eqwalizer_specs should be in the module index");
        let path = loaded.file_path(file_id).to_string();
        assert!(
            Path::new(&path).ends_with("standard/eqwalizer/src/eqwalizer_specs.erl"),
            "eqwalizer_specs should come from the project's own eqwalizer app, got {path}"
        );
    }

    #[test]
    fn parse_elp_custom_build_tool() {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "app_b"],
            "custom_build_tool",
            resource_file("custom_build_tool/parse_elp_custom_build_tool.jsonl"),
            true,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_2(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "app_a",
                "--diagnostic-filter",
                "P1700",
            ],
            "linter",
            resource_file("linter/parse_elp_lint2.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_app(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--app",
                "app_a",
                "--diagnostic-filter",
                "P1700",
            ],
            "linter",
            resource_file("linter/parse_elp_lint_app.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_application(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--application",
                "app_a",
                "--diagnostic-filter",
                "P1700",
            ],
            "linter",
            resource_file("linter/parse_elp_lint_app.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_report_suppressed(buck: bool) {
        simple_snapshot(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "suppressed",
                "--experimental",
                "--include-suppressed",
                "--diagnostic-filter",
                "W0007",
            ],
            "diagnostics",
            resource_file("diagnostics/lint_report_suppressed.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_recursive(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        let files = [(
            "app_a/src/lint_recursive.erl",
            "app_a/src/lint_recursive.erl",
        )];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "lint_recursive",
                    "--diagnostic-filter",
                    "W0007",
                    "--apply-fix",
                    "--recursive",
                    "--experimental",
                    "--to",
                    tmp_path,
                ],
                "diagnostics",
                resource_file("diagnostics/parse_elp_lint_recursive.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_ignore_apps_a(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--diagnostic-filter",
                    "L1268",
                    "--ignore-app",
                    "app_a",
                ],
                "linter",
                resource_file("linter/parse_elp_lint_ignore_apps.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_ignore_apps_b(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--diagnostic-filter",
                    "L1268",
                    "--ignore-app",
                    "app_b",
                    "--ignore-app",
                    "app_c",
                ],
                "linter",
                resource_file("linter/parse_elp_lint_ignore_apps_b.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_config_file_used(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .sorted()
            .check_lint_fix(
                args_vec!["lint", "--no-stream", "--experimental"],
                "linter",
                resource_file("linter/parse_elp_lint_config_output.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_custom_config_file_invalid(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let project_path = project_path("linter");
        let config_file_path = project_path.join("does_not_exist.toml");
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .expect_code(LINT_CONFIG_ERROR_EXIT_CODE)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--experimental",
                    "--config-file",
                    &config_file_path
                ],
                "linter",
                resource_file("linter/parse_elp_lint_custom_config_invalid_output.stdout"),
            )
            .expect("bad test");
    }

    #[test]
    fn expanded_lint_project_reports_registered_diagnostics() {
        let project = project_path("expanded_lint/project.json");
        let (stdout, stderr, code) = elp(args_vec![
            "lint",
            "--project",
            &project,
            "--no-connect",
            "--no-stream",
            "--format",
            "json",
            "--arc-patch",
            "--hir-expanded",
            "--module",
            "expanded_lint",
            "--diagnostic-filter",
            "W0039",
            "--diagnostic-filter",
            "W0047",
        ]);
        assert_eq_expected!(101, code);
        assert_eq_expected!("Errors found\n", stderr);
        resource_file("expanded_lint/lint.jsonl").assert_eq(&stdout.replace(BASE_URL, ""));
    }

    #[test]
    fn expanded_lint_project_reports_partial_output_as_failure() {
        let project = project_path("expanded_lint/project.json");
        let (stdout, stderr, code) = elp(args_vec![
            "lint",
            "--project",
            &project,
            "--no-connect",
            "--no-stream",
            "--format",
            "json",
            "--hir-expanded",
            "--diagnostic-filter",
            "W0039",
        ]);
        assert_eq_expected!(101, code);
        resource_file("expanded_lint/partial.jsonl").assert_eq(&stdout.replace(BASE_URL, ""));
        resource_file("expanded_lint/partial.stderr").assert_eq(&stderr);
    }

    #[test]
    fn lint_project_does_not_exist() {
        let tmp_dir = make_tmp_dir();
        let missing = tmp_dir.path().join("does_not_exist");
        let (stdout, stderr, code) = elp(args_vec![
            "lint",
            "--no-stream",
            "--project",
            missing.as_path(),
        ]);
        assert_eq!(code, 101, "stdout:\n{stdout}\nstderr:\n{stderr}");
        assert_eq!(
            stderr,
            format!("project does not exist at {}\n", missing.display())
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_custom_config_file_used(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .sorted()
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--experimental",
                    "--config-file",
                    project_path("linter/elp_lint_test1.toml")
                ],
                "linter",
                resource_file("linter/parse_elp_lint_custom_config_output.stdout"),
            )
            .expect("bad test");
    }

    #[test]
    fn lint_config_read_by_default() {
        let base = args_vec![
            "lint",
            "--no-stream",
            "--rebar",
            "--project",
            project_path("linter"),
            "--module",
            "app_b"
        ];
        let mut with_flag = base.clone();
        with_flag.push("--read-config".into());
        let (out_default, _err_default, _) = elp(base);
        let (out_flag, _err_flag, _) = elp(with_flag);
        assert_eq!(
            out_default, out_flag,
            "reading .elp_lint.toml should be the default; --read-config must be a no-op"
        );
    }

    /// In the `lint_subdir_config` fixture the project root
    /// disables `compile-warn-missing-spec` (W0012) while an intervening
    /// `.elp_lint.toml` in the `app_a/` subdirectory enables it; linting with
    /// `--project` pointing at the subdirectory must honor the project-root
    /// config, so W0012 must NOT be reported.
    #[test]
    fn lint_config_anchored_at_project_root() {
        let (stdout, _stderr, _code) = elp(args_vec![
            "lint",
            "--no-stream",
            "--rebar",
            "--project",
            project_path("lint_subdir_config/app_a"),
            "--module",
            "lint_subdir_app"
        ]);
        assert!(
            !stdout.contains("W0012"),
            "lint config must be anchored at the project root (where W0012 is \
             disabled), not at the --project subdirectory (where W0012 is \
             enabled).\nstdout:\n{stdout}"
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_custom_ad_hoc_lints(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let config_path = project_path("linter/elp_lint_adhoc.toml");
        let expected_dir = Path::new("lint/from_config");
        let files = [("app_b/src/app_b.erl", "app_b/src/app_b.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--experimental",
                    "--config-file",
                    &config_path,
                    "--module",
                    "app_b",
                    "--apply-fix",
                    "--diagnostic-filter",
                    "ad-hoc:application:get_env/2",
                    "--one-shot",
                    "--to",
                    tmp_path,
                ],
                "linter",
                resource_file("linter/parse_elp_lint_adhoc_output.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_diagnostic_ignore(buck: bool) {
        simple_snapshot_sorted(
            args_vec![
                "lint",
                "--no-stream",
                "--experimental",
                "--diagnostic-ignore",
                "W0011",
                "--config-file",
                project_path("linter/elp_lint_test_ignore.toml")
            ],
            "linter",
            resource_file("linter/parse_elp_lint_ignore.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_reports_erlang_service_diagnostics(buck: bool) {
        simple_snapshot(
            args_vec![
                "lint",
                "--no-stream",
                "--diagnostic-filter",
                "L1318",
                "--module",
                "expression_updates_literal"
            ],
            "linter",
            resource_file("linter/parse_elp_lint_erlang_service.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_config_file_parse_error(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        LintFixSettings::new(tmp_path, tmp_path, &[])
            .buck(buck)
            .expect_code(LINT_CONFIG_ERROR_EXIT_CODE)
            .check_lint_fix(
                args_vec!["lint", "--no-stream", "--experimental"],
                "linter_bad_config",
                resource_file("linter/parse_elp_lint_bad_config_output.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_no_diagnostics_filter_all_enabled(buck: bool) {
        simple_snapshot_expect_error_sorted(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("linter/elp_lint_empty.toml")
            ],
            "linter",
            resource_file("linter/parse_elp_no_lint_specified_output.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_no_stream_produces_output(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("linter/elp_lint_no_unused_callback.toml")
            ],
            "diagnostics",
            resource_file("diagnostics/lint_no_stream.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_no_diagnostics_filter_all_enabled_json(buck: bool) {
        simple_snapshot_expect_error_sorted(
            args_vec![
                "lint",
                "--no-stream",
                "--format",
                "json",
                "--config-file",
                project_path("linter/elp_lint_empty.toml")
            ],
            "linter",
            resource_file("linter/parse_elp_no_lint_specified_json_output.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_no_diagnostics_filter_all_enabled_github(buck: bool) {
        simple_snapshot_expect_error_sorted(
            args_vec![
                "lint",
                "--no-stream",
                "--format",
                "github",
                "--config-file",
                project_path("linter/elp_lint_empty.toml")
            ],
            "linter",
            resource_file("linter/parse_elp_no_lint_specified_github_output.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_apply_fix_no_diagnostics_enabled(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["lint", "--no-stream", "--apply-fix",],
            "linter",
            resource_file("linter/parse_elp_apply_fix_no_lint_output.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_explicit_enable_diagnostic(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .expect_code(101)
            .sorted()
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--config-file",
                    project_path("linter/elp_lint_test2.toml")
                ],
                "linter",
                resource_file("linter/parse_elp_lint_explicit_enable_output.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_json_output(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_recursive");
        LintFixSettings::new(tmp_path, expected_dir, &[])
            .buck(buck)
            .expect_code(101)
            .sorted()
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--diagnostic-filter",
                    "L1268",
                    "--format",
                    "json",
                ],
                "linter",
                resource_file("linter/parse_elp_lint_json_output.stdout"),
            )
            .expect("bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_fix_using_to_dir(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/head_mismatch");
        let files = [("app_a/src/lints.erl", "app_a/src/lints.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .expect_code(101)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "lints",
                    "--diagnostic-filter",
                    "P1700",
                    "--to",
                    tmp_path,
                    "--apply-fix",
                ],
                "diagnostics",
                resource_file("diagnostics/parse_elp_lint_fix.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_fix_using_to_dir_json_output(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/head_mismatch");
        let files = [("app_a/src/lints.erl", "app_a/src/lints.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .expect_code(101)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "lints",
                    "--diagnostic-filter",
                    "P1700",
                    "--format",
                    "json",
                    "--to",
                    tmp_path,
                    "--apply-fix"
                ],
                "diagnostics",
                resource_file("diagnostics/parse_elp_lint_fix_json.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_first_fix_by_default(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/fix_selection_first");
        let files = [("app_a/src/fix_selection.erl", "app_a/src/fix_selection.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "fix_selection",
                    "--diagnostic-filter",
                    "W0025",
                    "--to",
                    tmp_path,
                    "--apply-fix",
                ],
                "diagnostics",
                resource_file("diagnostics/lint_fix_selection_first.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_fix_selected_by_id(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/fix_selection_by_id");
        let files = [("app_a/src/fix_selection.erl", "app_a/src/fix_selection.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "fix_selection",
                    "--diagnostic-filter",
                    "W0025",
                    "--to",
                    tmp_path,
                    "--apply-fix",
                    "--fix-id",
                    "boolean_precedence_add_parens",
                ],
                "diagnostics",
                resource_file("diagnostics/lint_fix_selection_by_id.stdout"),
            )
            .expect("Bad test");
    }

    #[test]
    fn lint_applies_fix_in_place() {
        // Test that --apply-fix writes to original file (in-place behavior)

        // These tests make changes in the source tree.
        // We manually force them to run sequentially, and no other
        // test should access the same test project, to prevent race
        // conditions.

        do_lint_applies_fix_in_place(false);
        do_lint_applies_fix_in_place(true);
    }

    fn do_lint_applies_fix_in_place(buck: bool) {
        let project = "in_place_tests";
        let actual_dir = project_path(project);
        let expected_dir = Path::new("lint/head_mismatch");
        let files = [("app_a/src/lints.erl", "app_a/src/lints.erl")];
        LintFixSettings::new(&actual_dir, expected_dir, &files)
            .buck(buck)
            .expect_code(101)
            .backup_files()
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "lints",
                    "--diagnostic-filter",
                    "P1700",
                    "--apply-fix",
                ],
                project,
                resource_file("diagnostics/parse_elp_lint_fix.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_ignore_fix_if_requested(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/ignore_app_env");
        let files = [("app_b/src/app_b.erl", "app_b/src/app_b.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "app_b",
                    "--diagnostic-filter",
                    "W0011",
                    "--to",
                    tmp_path,
                    "--apply-fix",
                    "--ignore-fix-only",
                ],
                "linter",
                resource_file("linter/parse_elp_lint_fix_ignore.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_code_action_fixme_if_requested(buck: bool) {
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/ignore_app_env");
        let files = [("app_a/src/spelling.erl", "app_a/src/spelling.erl")];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .expect_code(101)
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--module",
                    "spelling",
                    "--diagnostic-filter",
                    "W0013",
                    "--to",
                    tmp_path,
                    "--apply-fix",
                    "--ignore-fix-only",
                ],
                "linter",
                resource_file("linter/parse_elp_lint_fixme_spelling.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_errors_on_deprecated_l1500(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--module",
                "app_a",
                "--diagnostic-filter",
                "L1500",
            ],
            "diagnostics",
            resource_file("diagnostics/parse_elp_l1500_deprecated.stdout"),
            buck,
            None,
        )
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_ct_default(buck: bool) {
        simple_snapshot_expect_error_sorted(
            args_vec![
                "lint",
                "--no-stream", "--diagnostic-filter"
                "W0008"
            ],
            "linter",
            resource_file("linter/elp_lint_ct.stdout"),
            buck,
            None,
        );
    }

    #[test]
    fn lint_resolves_generated_includes() {
        simple_snapshot_expect_error_sorted(
            args_vec!["lint", "--no-stream", "--module", "top_includer",],
            "buck_tests_2",
            resource_file("buck_tests_2/resolves_generated_includes.stdout"),
            true,
            None,
        );
    }

    #[test]
    #[rustfmt::skip]
    fn lint_reports_bxl_project_error() {
        SnapshotSettings::default()
            .buck(true)
            .expect_error()
            .normalise_urls()
            .first_line_only()
            .run(
                args_vec!["lint", "--no-stream",],
                "buck_bad_config",
                resource_file("buck_bad_config/bxl_error_message_oss.stdout"), // @oss-only
                // @fb-only: resource_file("buck_bad_config/bxl_error_message.stdout"),
            );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_select_files(buck: bool) {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("linter/elp_lint_empty.toml"),
                "--file",
                project_path("linter/app_a/src/app_a.erl"),
                "--file",
                project_path("linter/app_b/src/app_b.erl")
            ],
            "linter",
            resource_file("linter/select_files.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_select_files_skip_unsupported(buck: bool) {
        // Like lint_select_files, but one of the --file arguments is a
        // BUCK file that won't be in the VFS.  The linter should
        // gracefully skip it and still process the valid Erlang file.
        SnapshotSettings::default().buck(buck).expect_error().run(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("linter/elp_lint_empty.toml"),
                "--file",
                project_path("linter/app_a/src/app_a.erl"),
                "--file",
                project_path("linter/BUCK.ELP")
            ],
            "linter",
            resource_file("linter/select_files_skip_unsupported.stdout"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_select_files_only_unsupported(buck: bool) {
        // Only an unsupported file is selected. The linter should
        // gracefully skip it and NOT fall back to analysing all files.
        SnapshotSettings::default().buck(buck).run(
            args_vec![
                "lint",
                "--no-stream",
                "--file",
                project_path("linter/BUCK.ELP")
            ],
            "linter",
            resource_file("linter/select_files_only_unsupported.stdout"),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_select_files_skip_unsupported_json(buck: bool) {
        // Consumers of `--format json` parse stdout one JSON document per
        // line, so the notice about the skipped file must go to stderr. Assert
        // it by parsing, not by snapshot: a snapshot would happily record a
        // plain-text line as the new expectation.
        let (mut args, path) = add_project(
            args_vec![
                "lint",
                "--no-stream",
                "--format",
                "json",
                "--config-file",
                project_path("linter/elp_lint_empty.toml"),
                "--file",
                project_path("linter/app_a/src/app_a.erl"),
                "--file",
                project_path("linter/BUCK.ELP")
            ],
            "linter",
            None,
            None,
        );
        if !buck {
            args.push("--rebar".into());
        }

        let (stdout, stderr, code) = elp(args);

        assert_eq!(code, 101, "stdout:\n{stdout}\nstderr:\n{stderr}");
        for line in stdout.lines() {
            serde_json::from_str::<serde_json::Value>(line)
                .unwrap_or_else(|err| panic!("stdout line is not JSON: {line}\n{err}"));
        }
        let project_path = path.to_str().expect("project_path");
        expect![[r#"
            File not found in project, skipping: {project_path}/BUCK.ELP
            Errors found
        "#]]
        .assert_eq(&replace_dir(&stderr, project_path, "{project_path}"));
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_headers(buck: bool) {
        // Header files are not in the module index, so they are enumerated
        // from the include file index. `app_a/include/shared.hrl` and
        // `app_b/include/shared.hrl` share a basename and must be reported
        // separately. `app_a/include/orphan.hrl` is included by no module and
        // is still linted.
        simple_snapshot(
            args_vec!["lint", "--no-stream", "--diagnostic-filter", "W0083"],
            "lint_headers",
            resource_file("lint_headers/headers.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_select_files_header(buck: bool) {
        // A header named by `--file` is linted, as the help for the flag
        // promises. Previously it was dropped for having no module name.
        simple_snapshot(
            args_vec![
                "lint",
                "--no-stream",
                "--diagnostic-filter",
                "W0083",
                "--file",
                project_path("lint_headers/app_a/include/shared.hrl")
            ],
            "lint_headers",
            resource_file("lint_headers/select_files_header.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_select_files_orphan_header(buck: bool) {
        // `--file` is respected even when nothing includes the header.
        simple_snapshot(
            args_vec![
                "lint",
                "--no-stream",
                "--diagnostic-filter",
                "W0083",
                "--file",
                project_path("lint_headers/app_a/include/orphan.hrl")
            ],
            "lint_headers",
            resource_file("lint_headers/select_files_orphan_header.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_applies_fix_to_dir_for_headers(buck: bool) {
        // `--to` mirrors the project layout. Naming the outputs after the
        // report label would give `<to>/app_a/include/shared.hrl.erl`, whose
        // parent does not exist; naming them after the basename would have the
        // two `shared.hrl` clobber each other at `<to>/shared.hrl`, with the
        // winner decided by iteration order.
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        let expected_dir = Path::new("lint/lint_headers");
        let files = [
            ("app_a/include/shared.hrl", "app_a/include/shared.hrl"),
            ("app_b/include/shared.hrl", "app_b/include/shared.hrl"),
            ("app_a/include/orphan.hrl", "app_a/include/orphan.hrl"),
        ];
        LintFixSettings::new(tmp_path, expected_dir, &files)
            .buck(buck)
            .sorted()
            .check_lint_fix(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--diagnostic-filter",
                    "W0083",
                    "--to",
                    tmp_path,
                    "--apply-fix",
                    "--ignore-fix-only",
                ],
                "lint_headers",
                resource_file("lint_headers/apply_fix_to_dir_headers.stdout"),
            )
            .expect("Bad test");
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_apply_fix_reports_every_unwritable_file(buck: bool) {
        // Occupying `<to>/app_a` with a regular file makes both of app_a's
        // headers unwritable while app_b's stays fine. Every file must still be
        // attempted — aborting on the first error would drop app_b's fix, and
        // which fixes survived would depend on iteration order — and both
        // failures must be named, on stderr rather than in the JSON stream.
        let tmp_dir = make_tmp_dir();
        let tmp_path = tmp_dir.path();
        fs::write(tmp_path.join("app_a"), "").expect("could not occupy app_a");

        let (mut args, _project) = add_project(
            args_vec![
                "lint",
                "--no-stream",
                "--format",
                "json",
                "--diagnostic-filter",
                "W0083",
                "--to",
                tmp_path,
                "--apply-fix",
                "--ignore-fix-only",
            ],
            "lint_headers",
            None,
            None,
        );
        if !buck {
            args.push("--rebar".into());
        }

        let (stdout, stderr, code) = elp(args);

        assert_eq!(code, 101, "stdout:\n{stdout}\nstderr:\n{stderr}");
        for line in stdout.lines() {
            serde_json::from_str::<serde_json::Value>(line)
                .unwrap_or_else(|err| panic!("stdout line is not JSON: {line}\n{err}"));
        }
        assert!(
            tmp_path.join("app_b/include/shared.hrl").exists(),
            "app_b's fix was cancelled by app_a's failure\nstderr:\n{stderr}"
        );
        // The trailing cause of each failure is the OS error text, which is not
        // worth pinning down, so match on the paths rather than snapshot it.
        let stderr = replace_dir(&stderr, tmp_path.to_str().expect("tmp_path"), "{to}");
        assert!(
            stderr.starts_with("Apply fix failed: 2 of 3 fixed files could not be written:\n"),
            "stderr:\n{stderr}"
        );
        for path in [
            "could not write {to}/app_a/include/orphan.hrl",
            "could not write {to}/app_a/include/shared.hrl",
        ] {
            assert!(
                stderr.contains(path),
                "missing `{path}` in stderr:\n{stderr}"
            );
        }
    }

    #[test]
    fn lint_warnings_as_errors() {
        simple_snapshot_expect_error_sorted(
            args_vec![
                "lint",
                "--no-stream"
                "--config-file",
                project_path("linter/elp_lint_warnings_as_errors.toml")
            ],
            "linter",
            resource_file("linter/warnings_as_errors.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_custom_function_matches() {
        simple_snapshot_expect_error(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("linter/elp_lint_custom_function_matches.toml"),
                "--module",
                "custom_function_matches"
            ],
            "linter",
            resource_file("linter/custom_function_matches.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_unavailable_type() {
        simple_snapshot(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("xref/elp_lint_unavailable_type.toml"),
                "--module",
                "unavailable_type"
            ],
            "xref",
            resource_file("xref/unavailable_type.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_unavailable_function() {
        simple_snapshot(
            args_vec![
                "lint",
                "--no-stream",
                "--config-file",
                project_path("xref/elp_lint_unavailable_function.toml"),
                "--module",
                "unavailable_function"
            ],
            "xref",
            resource_file("xref/unavailable_function.stdout"),
            true,
            None,
        )
    }

    /// Deliberately passes the legacy spaced `ad-hoc: <name>` spelling to
    /// `--diagnostic-filter`. `as_code` emits `ad-hoc:<name>` without the space,
    /// but `is_adhoc` still accepts the spaced form so existing invocations do
    /// not break. Keep one test on the old spelling to cover that.
    #[test]
    fn lint_ssr_from_config() {
        simple_snapshot_sorted(
            args_vec![
                "lint",
                "--no-stream",
                "--diagnostic-filter",
                "ad-hoc: ssr-match",
                "--config-file",
                project_path("linter/elp_lint_ssr_adhoc.toml"),
            ],
            "linter",
            resource_file("linter/ssr_ad_hoc.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_dynamic_calls_project() {
        simple_snapshot(
            args_vec!["lint", "--no-stream", "--diagnostic-filter", "W0077"],
            "dynamic_calls",
            resource_file("dynamic_calls/lint.stdout"),
            true,
            None,
        );
    }

    #[test]
    fn lint_ssr_from_bad_config() {
        let config_file = project_path("linter/elp_lint_ssr_adhoc_parse_fail.toml");
        SnapshotSettings::default()
            .expect_code(LINT_CONFIG_ERROR_EXIT_CODE)
            .run(
                args_vec![
                    "lint",
                    "--no-stream",
                    "--config-file",
                    &config_file,
                    "--experimental",
                    "--diagnostic-filter",
                    "ad-hoc:ssr-match",
                ],
                "linter",
                resource_file("linter/ssr_ad_hoc_parse_fail.stdout"),
            );
    }

    #[test]
    fn lint_config_unknown_linter() {
        let config_file = project_path("linter/elp_lint_unknown_linter.toml");
        SnapshotSettings::default()
            .expect_code(LINT_CONFIG_ERROR_EXIT_CODE)
            .run(
                args_vec!["lint", "--no-stream", "--config-file", &config_file],
                "linter",
                resource_file("linter/lint_config_unknown_linter.stdout"),
            );
    }

    #[test]
    fn lint_ssr_as_cli_arg() {
        simple_snapshot(
            args_vec!["ssr", "ssr: {_@A, _@B}.",],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_arg_without_prefix() {
        simple_snapshot(
            args_vec!["ssr", "{_@A, _@B}",],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_with_context_and_separator() {
        simple_snapshot(
            args_vec![
                "--colour",
                "never",
                "ssr",
                "--context",
                "2",
                "--group-separator",
                "====",
                "{_@A, _@B}",
            ],
            "linter",
            resource_file("linter/ssr_context_separator.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_with_context_and_separator_color() {
        simple_snapshot(
            args_vec![
                "--colour",
                "always",
                "ssr",
                "--context",
                "2",
                "--group-separator",
                "====",
                "{_@A, _@B}",
            ],
            "linter",
            resource_file("linter/ssr_context_separator_color.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_arg_multiple_patterns() {
        simple_snapshot(
            args_vec!["ssr", "3" "{4}",],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_multiple.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep() {
        simple_snapshot(
            args_vec!["search", "--ast-grep", "--module", "app_a", "{$A, $B}"],
            "linter",
            resource_file("linter/ast_grep_cli.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_json() {
        simple_snapshot_sorted(
            args_vec!["search", "--ast-grep", "--format", "json", "{$A, $B}"],
            "linter",
            resource_file("linter/ast_grep_cli_json.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_with_context() {
        simple_snapshot(
            args_vec![
                "--colour",
                "never",
                "search",
                "--ast-grep",
                "--module",
                "app_a",
                "--context",
                "1",
                "{$A, $B}",
            ],
            "linter",
            resource_file("linter/ast_grep_context.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_invalid_pattern() {
        simple_snapshot_expect_error(
            args_vec!["search", "--ast-grep", "foo("],
            "linter",
            resource_file("linter/ast_grep_invalid_pattern.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_rule() {
        let rule_file = project_path("linter/ast_grep_rules.yml");
        simple_snapshot(
            args_vec!["search", "--ast-grep-rule", &rule_file],
            "linter",
            resource_file("linter/ast_grep_rule.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_rewrite() {
        simple_snapshot(
            args_vec![
                "search",
                "--ast-grep",
                "--module",
                "app_a",
                "--rewrite",
                "[$A, $B]",
                "{$A, $B}",
            ],
            "linter",
            resource_file("linter/ast_grep_rewrite.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_rewrite_json() {
        simple_snapshot(
            args_vec![
                "search",
                "--ast-grep",
                "--format",
                "json",
                "--module",
                "app_a",
                "--rewrite",
                "[$A, $B]",
                "{$A, $B}",
            ],
            "linter",
            resource_file("linter/ast_grep_rewrite_json.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_apply_needs_ast_grep() {
        simple_snapshot_expect_error(
            args_vec!["search", "--apply", "{_@A, _@B}"],
            "linter",
            resource_file("linter/search_apply_needs_ast_grep.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_rewrite_needs_ast_grep() {
        simple_snapshot_expect_error(
            args_vec!["search", "--rewrite", "[_@A, _@B]", "{_@A, _@B}"],
            "linter",
            resource_file("linter/search_rewrite_needs_ast_grep.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_rewrite_needs_pattern() {
        let rule_file = project_path("linter/ast_grep_rules.yml");
        simple_snapshot_expect_error(
            args_vec![
                "search",
                "--ast-grep-rule",
                &rule_file,
                "--rewrite",
                "app_a:baz($B, $A)",
            ],
            "linter",
            resource_file("linter/search_rewrite_needs_pattern.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_rule_rewrite() {
        let rule_file = project_path("linter/ast_grep_rules.yml");
        simple_snapshot(
            args_vec![
                "search",
                "--ast-grep-rule",
                &rule_file,
                "--module",
                "app_a",
                "--rewrite",
                "app_a:baz($B, $A)",
                "app_a:baz($A, $B)",
            ],
            "linter",
            resource_file("linter/ast_grep_rule_rewrite.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_ast_grep_rewrite_overlap() {
        simple_snapshot(
            args_vec![
                "search",
                "--ast-grep",
                "--module",
                "app_a_ssr",
                "--rewrite",
                "$A",
                "($A)",
            ],
            "linter",
            resource_file("linter/ast_grep_rewrite_overlap.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_apply_needs_rewrite() {
        simple_snapshot_expect_error(
            args_vec!["search", "--ast-grep", "--apply", "{$A, $B}"],
            "linter",
            resource_file("linter/search_apply_needs_rewrite.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn search_rewrite_undefined_variable() {
        simple_snapshot_expect_error(
            args_vec!["search", "--ast-grep", "--rewrite", "[$A, $C]", "{$A, $B}"],
            "linter",
            resource_file("linter/search_rewrite_undefined_variable.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_arg_malformed() {
        simple_snapshot_expect_error(
            args_vec!["ssr", "ssr: {_@A, = _@B}.",],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_parse_error.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_parens_visible() {
        simple_snapshot(
            args_vec!["ssr", "--parens", "(_@A)",],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_parens_visible.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_parens_invisible() {
        // Invisible parens are the default
        simple_snapshot(
            args_vec!["ssr", "(((3)))",],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_parens_invisible.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_macros_expand() {
        simple_snapshot(
            args_vec!["ssr", "--macros", "expand", "?BAR(_@AA)", "{4}"],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_macros_expand.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_macros_expand_is_default() {
        simple_snapshot(
            args_vec!["ssr", "?BAR(_@AA)", "{4}"],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_macros_expand.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_macros_visible_expand() {
        simple_snapshot(
            args_vec!["ssr", "--macros", "visible-expand", "?BAR(_@AA)", "{4}"],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_macros_visible_expand.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_macros_no_expand() {
        simple_snapshot(
            args_vec!["ssr", "--macros", "no-expand", "?BAR(_@AA)", "{4}"],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_macros_no_expand.stdout"),
            true,
            None,
        )
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn search_ssr_json_capture_provenance(buck: bool) {
        let (mut args, project) = add_project(
            args_vec![
                "search",
                "--format",
                "json",
                "--module",
                "app_a_ssr",
                "_@Tuple where is_tuple(_@Tuple)",
            ],
            "linter",
            None,
            None,
        );
        if !buck {
            args.push("--rebar".into());
        }
        let (stdout, stderr, code) = elp(args);
        assert_eq!(code, 0, "stdout:\n{stdout}\nstderr:\n{stderr}");
        assert!(stderr.is_empty(), "unexpected stderr:\n{stderr}");
        let rows: Vec<serde_json::Value> = stdout
            .lines()
            .map(|line| serde_json::from_str(line).expect("search must emit JSONL"))
            .collect();
        let pretty = serde_json::to_string_pretty(&rows).unwrap();
        assert_normalised_file(
            resource_file("linter/ssr_capture_provenance.json"),
            &format!("{pretty}\n"),
            &project,
            false,
            false,
        );
    }

    #[test]
    fn lint_ssr_as_cli_dump_config() {
        simple_snapshot(
            args_vec!["ssr", "--dump-config", "?BAR(_@AA)", "{4}"],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_dump_config.stdout"),
            true,
            None,
        )
    }

    #[test]
    fn lint_ssr_as_cli_dump_config_without_info() {
        simple_snapshot(
            args_vec!["ssr", "--dump-config", "?BAR(_@AA)", "{4}"],
            "linter",
            resource_file("linter/ssr_ad_hoc_cli_dump_config.stdout"),
            true,
            None,
        )
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn ssr_exclude_generated_by_default(buck: bool) {
        simple_snapshot(
            args_vec!["ssr", "--module", "erlang_diagnostics_errors_gen", "ok"],
            "diagnostics",
            resource_file("diagnostics/ssr_exclude_generated.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn ssr_include_generated_when_requested(buck: bool) {
        simple_snapshot(
            args_vec![
                "ssr",
                "--module",
                "erlang_diagnostics_errors_gen",
                "--include-generated",
                "ok"
            ],
            "diagnostics",
            resource_file("diagnostics/ssr_include_generated.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn lint_linter_config_basic(buck: bool) {
        simple_snapshot_sorted(
            args_vec!["lint", "--no-stream"],
            "linter_config",
            resource_file("linter_config/basic.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalizer_tests_check(buck: bool) {
        eqwalize_all_snapshots(
            "eqwalizer_tests",
            "check",
            buck,
            EqwalizerConfig::default_test(),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalizer_tests_debug(buck: bool) {
        eqwalize_all_snapshots(
            "eqwalizer_tests",
            "debug",
            buck,
            EqwalizerConfig::default_test(),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalizer_tests_elm_core(buck: bool) {
        eqwalize_all_snapshots(
            "eqwalizer_tests",
            "elm_core",
            buck,
            EqwalizerConfig::default_test(),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalizer_tests_eqwater(buck: bool) {
        eqwalize_all_snapshots(
            "eqwalizer_tests",
            "eqwater",
            buck,
            EqwalizerConfig::default_test(),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalizer_tests_options(buck: bool) {
        eqwalize_all_snapshots(
            "eqwalizer_tests",
            "options",
            buck,
            EqwalizerConfig {
                report_dynamic_lambdas: Some(true),
                ..EqwalizerConfig::default_test()
            },
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalizer_tests_fault_tolerance(buck: bool) {
        eqwalize_all_snapshots(
            "eqwalizer_tests",
            "fault_tolerance",
            buck,
            EqwalizerConfig::default_test(),
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_bail_on_error_failure(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["eqwalize-all", "--bail-on-error"],
            "standard",
            resource_file("standard/eqwalize_all_bail_on_error_failure.pretty"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_bail_on_error_success(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize", "--bail-on-error", "app_a_no_errors"],
            "standard",
            resource_file("standard/eqwalize_all_bail_on_error_success.pretty"),
            buck,
            None,
        );
    }

    #[test]
    fn eqwalize_specific_module_overrides_ignore_modules() {
        simple_snapshot_expect_error(
            args_vec!["eqwalize", "--bail-on-error", "app_b"],
            "eqwalizer_ignore_modules",
            resource_file("eqwalizer_ignore_modules/eqwalize_bail_on_error_failure.pretty"),
            true,
            None,
        );
    }

    #[test]
    fn eqwalize_all_ignore_modules_success() {
        simple_snapshot(
            args_vec!["eqwalize-all", "--bail-on-error"],
            "eqwalizer_ignore_modules",
            resource_file("eqwalizer_ignore_modules/eqwalize_all_bail_on_error_success.pretty"),
            true,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_all_exclude_tests(buck: bool) {
        simple_snapshot(
            args_vec!["eqwalize-all"],
            "eqwalizer_include_tests",
            resource_file("eqwalizer_include_tests/eqwalize_all_exclude_tests.pretty"),
            buck,
            None,
        );
    }

    #[test]
    fn eqwalizer_onboard() {
        // `--opt-in` changes files in the source tree, so the rebar and buck
        // runs share one test and no other test uses this project.
        do_eqwalizer_onboard(false);
        do_eqwalizer_onboard(true);
    }

    fn do_eqwalizer_onboard(buck: bool) {
        let project = "eqwalizer_onboard";
        let opted_in = [
            ("app_a/src/app_a.erl", "\n"),
            ("app_a/test/app_a_SUITE.erl", "\n"),
            ("app_b/src/app_b.erl", "\r\n"),
        ];
        let _backup = BackupFiles::save_files(project, &opted_in.map(|(file, _)| file)).unwrap();
        let originals = opted_in.map(|(file, eol)| {
            let path = project_path(project).join(file);
            // A Windows checkout can have CRLF already.
            let text = fs::read_to_string(&path)
                .unwrap()
                .replace("\r\n", "\n")
                .replace('\n', eol);
            fs::write(&path, &text).unwrap();
            text
        });
        simple_snapshot(
            args_vec!["eqwalizer-onboard"],
            project,
            resource_file("eqwalizer_onboard/onboard.stdout"),
            buck,
            None,
        );
        simple_snapshot(
            args_vec!["eqwalizer-onboard", "--app", "app_b"],
            project,
            resource_file("eqwalizer_onboard/onboard_app.stdout"),
            buck,
            None,
        );
        if buck {
            simple_snapshot(
                args_vec!["eqwalizer-onboard", "--target", "//eqwalizer_onboard:app_b"],
                project,
                resource_file("eqwalizer_onboard/onboard_app.stdout"),
                buck,
                None,
            );
        }
        simple_snapshot(
            args_vec!["eqwalizer-onboard", "--opt-in"],
            project,
            resource_file("eqwalizer_onboard/onboard_opt_in.stdout"),
            buck,
            None,
        );
        for ((file, eol), original) in opted_in.into_iter().zip(originals) {
            let text = fs::read_to_string(project_path(project).join(file)).unwrap();
            let expected = original.replacen(eol, &format!("{eol}-typing([eqwalizer]).{eol}"), 1);
            assert_eq_expected!(expected, text);
        }
        simple_snapshot(
            args_vec!["eqwalizer-onboard"],
            project,
            resource_file("eqwalizer_onboard/onboard_after_opt_in.stdout"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_with_color_vs_no_color(buck: bool) {
        // Test with color (default)
        let (mut args_color, _path) =
            add_project(args_vec!["eqwalize", "app_a"], "standard", None, None);
        if !buck {
            args_color.push("--rebar".into());
        }

        // Test without color
        let (mut args_no_color, _) = add_project(
            args_vec!["--color", "never", "eqwalize", "app_a"],
            "standard",
            None,
            None,
        );
        if !buck {
            args_no_color.push("--rebar".into());
        }

        let (stdout_color, stderr_color, code_color) = elp(args_color);
        let (stdout_no_color, stderr_no_color, code_no_color) = elp(args_no_color);

        // Both should have same exit code
        assert_eq!(code_color, code_no_color);

        // Both should have same stderr behavior
        if code_color == 0 {
            assert!(stderr_color.is_empty());
            assert!(stderr_no_color.is_empty());
        }

        // The content should be similar but no-color version should not contain ANSI escape codes
        // ANSI color codes typically start with \x1b[ or \u{1b}[
        let _has_ansi_color = stdout_color.contains('\x1b');
        let has_ansi_no_color = stdout_no_color.contains('\x1b');

        // With --color never, there should be no ANSI escape sequences
        assert!(
            !has_ansi_no_color,
            "Output with --color never should not contain ANSI escape codes"
        );

        // The outputs should be functionally equivalent when ANSI codes are stripped
        let stripped_color = strip_ansi_codes(&stdout_color);
        assert_eq!(
            stripped_color, stdout_no_color,
            "Content should be identical after stripping ANSI codes"
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn eqwalize_with_no_color_env_var(buck: bool) {
        // Test with NO_COLOR environment variable set
        unsafe {
            env::set_var("NO_COLOR", "1");
        }

        let (mut args_no_color_env, _) =
            add_project(args_vec!["eqwalize", "app_a"], "standard", None, None);
        if !buck {
            args_no_color_env.push("--rebar".into());
        }

        let (stdout_no_color_env, stderr_no_color_env, code_no_color_env) = elp(args_no_color_env);

        // Clean up environment variable
        unsafe {
            env::remove_var("NO_COLOR");
        }

        // Test with normal color (for comparison)
        let (mut args_color, _) =
            add_project(args_vec!["eqwalize", "app_a"], "standard", None, None);
        if !buck {
            args_color.push("--rebar".into());
        }

        let (stdout_color, stderr_color, code_color) = elp(args_color);

        // Both should have same exit code
        assert_eq!(code_color, code_no_color_env);

        // Both should have same stderr behavior
        if code_color == 0 {
            assert!(stderr_color.is_empty());
            assert!(stderr_no_color_env.is_empty());
        }

        // The NO_COLOR env var version should not contain ANSI escape codes
        let has_ansi_no_color_env = stdout_no_color_env.contains('\x1b');
        assert!(
            !has_ansi_no_color_env,
            "Output with NO_COLOR env var should not contain ANSI escape codes"
        );

        // The outputs should be functionally equivalent when ANSI codes are stripped
        let stripped_color = strip_ansi_codes(&stdout_color);
        assert_eq!(
            stripped_color, stdout_no_color_env,
            "Content should be identical after stripping ANSI codes"
        );
    }

    // -----------------------------------------------------------------

    fn get_help_text(args: &[&str]) -> String {
        let mut full_args = vec!["elp"];
        full_args.extend_from_slice(args);
        let err = args::Args::command()
            .term_width(100)
            .try_get_matches_from(full_args)
            .unwrap_err();
        let mut cli = Fake::default();
        write!(cli, "{err}").unwrap();
        cli.to_strings_with_tagged().2
    }

    // The `daemon` subcommand is Unix-only (see `#[cfg(unix)]` on the `Daemon`
    // variant in `args.rs`), so the top-level help lists it only on Unix. Pick
    // the matching snapshot per platform.
    #[test]
    fn help() {
        #[cfg(unix)]
        let expected = resource_file("help.stdout");
        #[cfg(not(unix))]
        let expected = resource_file("help_non_unix.stdout");
        expected.assert_eq(&get_help_text(&["--help"]));
    }

    /// `elp daemon --help`. The `daemon` subcommand exists only on Unix.
    #[cfg(unix)]
    #[test]
    fn daemon_help() {
        let expected = resource_file("daemon_help.stdout");
        expected.assert_eq(&get_help_text(&["daemon", "--help"]));
    }

    #[test]
    fn eqwalize_all_help() {
        let expected = resource_file("eqwalize_all_help.stdout");
        expected.assert_eq(&get_help_text(&["eqwalize-all", "--help"]));
    }

    #[test]
    fn eqwalize_help() {
        let expected = resource_file("eqwalize_help.stdout");
        expected.assert_eq(&get_help_text(&["eqwalize", "--help"]));
    }

    #[test]
    fn eqwalize_target_help() {
        let expected = resource_file("eqwalize_target_help.stdout");
        expected.assert_eq(&get_help_text(&["eqwalize-target", "--help"]));
    }

    #[test]
    fn eqwalize_app_help() {
        let expected = resource_file("eqwalize_app.stdout");
        expected.assert_eq(&get_help_text(&["eqwalize-app", "--help"]));
    }

    #[test]
    fn eqwalizer_onboard_help() {
        let expected = resource_file("eqwalizer_onboard_help.stdout");
        expected.assert_eq(&get_help_text(&["eqwalizer-onboard", "--help"]));
    }

    #[test]
    fn dialyze_all_help() {
        let expected = resource_file("dialyze_all_help.stdout");
        expected.assert_eq(&get_help_text(&["dialyze-all", "--help"]));
    }

    #[test]
    fn parse_all_help() {
        let expected = resource_file("parse_all_help.stdout");
        expected.assert_eq(&get_help_text(&["parse-all", "--help"]));
    }

    #[test]
    fn parse_elp_help() {
        let expected = resource_file("parse_elp_help.stdout");
        expected.assert_eq(&get_help_text(&["parse-elp", "--help"]));
    }

    #[test]
    fn lint_help() {
        let expected = resource_file("lint_help.stdout");
        expected.assert_eq(&get_help_text(&["lint", "--help"]));
    }

    #[test]
    fn lint_compare_help() {
        let expected = resource_file("lint_compare_help.stdout");
        expected.assert_eq(&get_help_text(&["lint-compare", "--help"]));
    }

    #[test]
    fn lint_compare_exact_help() {
        let expected = resource_file("lint_compare_exact_help.stdout");
        expected.assert_eq(&get_help_text(&["lint-compare-exact", "--help"]));
    }

    #[test]
    fn ssr_help() {
        let expected = resource_file("ssr_help.stdout");
        expected.assert_eq(&get_help_text(&["ssr", "--help"]));
    }

    #[test]
    fn search_help() {
        let expected = resource_file("search_help.stdout");
        expected.assert_eq(&get_help_text(&["search", "--help"]));
    }

    #[test]
    fn build_info_help() {
        let expected = resource_file("build_info_help.stdout");
        expected.assert_eq(&get_help_text(&["build-info", "--help"]));
    }

    #[test]
    fn project_info_help() {
        let expected = resource_file("project_info_help.stdout");
        expected.assert_eq(&get_help_text(&["project-info", "--help"]));
    }

    #[test]
    fn explain_help() {
        let expected = resource_file("explain_help.stdout");
        expected.assert_eq(&get_help_text(&["explain", "--help"]));
    }

    #[test]
    fn glean_help() {
        let expected = resource_file("glean_help.stdout");
        expected.assert_eq(&get_help_text(&["glean", "--help"]));
    }

    #[test]
    fn config_help() {
        let expected = resource_file("config_help.stdout");
        expected.assert_eq(&get_help_text(&["config", "--help"]));
    }

    // -----------------------------------------------------------------

    #[test]
    fn explain_code() {
        let args = args_vec!["explain", "--code", "W0005"];
        let (_, stderr, tagged, code) = elp_with_tagged_output(args);
        let expected = resource_file("explain_code.stdout");
        let output = tagged
            .strip_prefix(&format!("stdout | {BASE_URL}"))
            .expect("explain output should begin with BASE_URL");
        expected.assert_eq(&format!("stdout | {output}"));
        assert!(stderr.is_empty());
        assert_eq!(code, 0);
    }

    #[test]
    fn explain_unknown_code() {
        let args = args_vec!["explain", "--code", "does_not_exist"];
        let (_, stderr, tagged, code) = elp_with_tagged_output(args);
        let expected = resource_file("explain_unkwnown_code.stdout");
        expected.assert_eq(&tagged);
        assert!(stderr.is_empty());
        assert_eq!(code, 0);
    }

    #[test]
    fn lint_list() {
        let args = args_vec!["lint-list"];
        let (stdout, stderr, code) = elp(args);
        assert!(stdout.contains("L1201"), "Expected L1201 in lint list");
        assert!(stdout.contains("W0001"), "Expected W0001 in lint list");
        assert!(stderr.is_empty());
        assert_eq!(code, 0);
    }

    #[test]
    fn dump_config() {
        let args = args_vec!["config"];
        let (_, stderr, tagged, code) = elp_with_tagged_output(args);
        let expected = resource_file("config_stanza.stdout");
        expected.assert_eq(&tagged);
        assert!(stderr.is_empty());
        assert_eq!(code, 0);
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_otp27_docstrings(buck: bool) {
        simple_snapshot(
            args_vec!["parse-elp", "--module", "otp27_docstrings"],
            "diagnostics",
            resource_file("diagnostics/parse_otp27_docstrings.jsonl"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn parse_otp27_sigils(buck: bool) {
        simple_snapshot_expect_error(
            args_vec!["parse-elp", "--module", "otp27_sigils"],
            "diagnostics",
            resource_file("diagnostics/parse_otp27_sigils.jsonl"),
            buck,
            None,
        );
    }

    #[test_case(false ; "rebar")]
    #[test_case(true  ; "buck")]
    fn include_lib_non_dependency_fails(buck: bool) {
        if buck {
            simple_snapshot_expect_error(
                args_vec!["parse-elp", "--module", "main_app"],
                "include_lib_dependency_test",
                resource_file(
                    "include_lib_dependency_test/include_lib_non_dependency_fails.stdout",
                ),
                buck,
                None,
            );
        } else {
            simple_snapshot_expect_error(
                args_vec!["parse-elp", "--module", "main_app"],
                "include_lib_dependency_test",
                resource_file(
                    "include_lib_dependency_test/include_lib_non_dependency_rebar.stdout",
                ),
                buck,
                None,
            );
        };
    }

    #[track_caller]
    fn simple_snapshot(
        args: Vec<OsString>,
        project: &str,
        expected: ExpectFile,
        buck: bool,
        file: Option<&str>,
    ) {
        let mut settings = SnapshotSettings::default().buck(buck);
        if let Some(f) = file {
            settings = settings.file(f);
        }
        settings.run(args, project, expected);
    }

    #[track_caller]
    fn simple_snapshot_with_json_config(
        args: Vec<OsString>,
        project: &str,
        expected: ExpectFile,
        buck: bool,
        file: Option<&str>,
        json: Option<&str>,
        expected_code: i32,
    ) {
        let mut settings = SnapshotSettings::default()
            .buck(buck)
            .expect_code(expected_code);
        if let Some(f) = file {
            settings = settings.file(f);
        }
        if let Some(j) = json {
            settings = settings.json_config(j);
        }
        settings.run(args, project, expected);
    }

    fn simple_snapshot_expect_error(
        args: Vec<OsString>,
        project: &str,
        expected: ExpectFile,
        buck: bool,
        file: Option<&str>,
    ) {
        let mut settings = SnapshotSettings::default().buck(buck).expect_error();
        if let Some(f) = file {
            settings = settings.file(f);
        }
        settings.run(args, project, expected);
    }

    fn simple_snapshot_expect_error_sorted(
        args: Vec<OsString>,
        project: &str,
        expected: ExpectFile,
        buck: bool,
        file: Option<&str>,
    ) {
        let mut settings = SnapshotSettings::default()
            .buck(buck)
            .expect_error()
            .sorted();
        if let Some(f) = file {
            settings = settings.file(f);
        }
        settings.run(args, project, expected);
    }

    fn sort_lines(s: &str) -> String {
        let mut lines: Vec<&str> = s.lines().collect();
        lines.sort();
        lines.join("\n")
    }

    #[track_caller]
    fn simple_snapshot_sorted(
        args: Vec<OsString>,
        project: &str,
        expected: ExpectFile,
        buck: bool,
        file: Option<&str>,
    ) {
        let mut settings = SnapshotSettings::default().buck(buck).sorted();
        if let Some(f) = file {
            settings = settings.file(f);
        }
        settings.run(args, project, expected);
    }

    #[derive(Default)]
    struct SnapshotSettings<'a> {
        buck: bool,
        file: Option<&'a str>,
        json_config: Option<&'a str>,
        expected_code: i32,
        sorted: bool,
        normalise_urls: bool,
        first_line_only: bool,
    }

    struct LintFixSettings<'a> {
        snapshot: SnapshotSettings<'a>,
        actual_dir: &'a Path,
        expected_dir: &'a Path,
        files: &'a [(&'a str, &'a str)],
        backup_files: bool,
    }

    impl<'a> LintFixSettings<'a> {
        fn new(
            actual_dir: &'a Path,
            expected_dir: &'a Path,
            files: &'a [(&'a str, &'a str)],
        ) -> Self {
            Self {
                snapshot: SnapshotSettings::default(),
                actual_dir,
                expected_dir,
                files,
                backup_files: false,
            }
        }

        fn buck(mut self, buck: bool) -> Self {
            self.snapshot = self.snapshot.buck(buck);
            self
        }

        #[allow(dead_code)]
        fn file(mut self, file: &'a str) -> Self {
            self.snapshot = self.snapshot.file(file);
            self
        }

        fn expect_code(mut self, code: i32) -> Self {
            self.snapshot = self.snapshot.expect_code(code);
            self
        }

        fn sorted(mut self) -> Self {
            self.snapshot = self.snapshot.sorted();
            self
        }

        fn backup_files(mut self) -> Self {
            self.backup_files = true;
            self
        }

        #[track_caller]
        fn check_lint_fix(
            &self,
            args: Vec<OsString>,
            project: &str,
            expected: ExpectFile,
        ) -> Result<()> {
            let snapshot = &self.snapshot;
            let (mut args, path) = add_project(args, project, snapshot.file, snapshot.json_config);
            if !snapshot.buck {
                args.push("--rebar".into());
            }
            let orig_files = self.files.iter().map(|x| x.0).collect::<Vec<_>>();
            // Take a backup. The Drop instance will restore at the end
            let _backup = if self.backup_files {
                BackupFiles::save_files(project, &orig_files)
            } else {
                BackupFiles::save_files(project, &[])
            };
            let (stdout, stderr, tagged, code) = elp_with_tagged_output(args);
            assert_eq!(
                code, snapshot.expected_code,
                "Expected exit code {}, got: {code}\nstdout:\n{stdout}\nstderr:\n{stderr}",
                snapshot.expected_code
            );
            let output = if snapshot.sorted {
                sort_lines(&tagged)
            } else {
                tagged
            };
            assert_normalised_file(
                expected,
                &output,
                &path,
                snapshot.normalise_urls,
                snapshot.first_line_only,
            );
            for (expected_file, file) in self.files {
                let expected =
                    resource_file(self.expected_dir.join(expected_file).to_str().unwrap());
                let actual = self.actual_dir.join(file);
                assert!(actual.exists());
                let content = fs::read_to_string(actual).unwrap();
                expected.assert_eq(content.as_str());
            }
            Ok(())
        }
    }

    impl<'a> SnapshotSettings<'a> {
        fn buck(mut self, buck: bool) -> Self {
            self.buck = buck;
            self
        }

        fn file(mut self, file: &'a str) -> Self {
            self.file = Some(file);
            self
        }

        fn json_config(mut self, json: &'a str) -> Self {
            self.json_config = Some(json);
            self
        }

        fn expect_code(mut self, code: i32) -> Self {
            self.expected_code = code;
            self
        }

        fn expect_error(mut self) -> Self {
            self.expected_code = 101;
            self
        }

        fn sorted(mut self) -> Self {
            self.sorted = true;
            self
        }

        fn normalise_urls(mut self) -> Self {
            self.normalise_urls = true;
            self
        }

        fn first_line_only(mut self) -> Self {
            self.first_line_only = true;
            self
        }

        #[track_caller]
        fn run(&self, args: Vec<OsString>, project: &str, expected: ExpectFile) {
            let (mut args, path) = add_project(args, project, self.file, self.json_config);
            if !self.buck {
                args.push("--rebar".into());
            }
            let (stdout, stderr, tagged, code) = elp_with_tagged_output(args);
            assert_eq!(
                code, self.expected_code,
                "Expected exit code {}, got: {code}\nstdout:\n{stdout}\nstderr:\n{stderr}",
                self.expected_code
            );

            let output = if self.sorted {
                sort_lines(&tagged)
            } else {
                tagged
            };

            assert_normalised_file(
                expected,
                &output,
                &path,
                self.normalise_urls,
                self.first_line_only,
            );
        }

        #[track_caller]
        fn run_expect_patterns(
            &self,
            args: Vec<OsString>,
            project: &str,
            expected_patterns: &[&str],
        ) {
            let (mut args, _path) = add_project(args, project, self.file, self.json_config);
            if !self.buck {
                args.push("--rebar".into());
            }
            let (stdout, stderr, code) = elp(args);
            assert_eq!(
                code, self.expected_code,
                "Expected exit code {}, got: {code}\nstdout:\n{stdout}\nstderr:\n{stderr}",
                self.expected_code
            );

            if self.expected_code == 0 {
                assert!(stderr.is_empty(), "Expected empty stderr, got:\n{stderr}");
            }

            for pattern in expected_patterns {
                assert!(
                    stdout.contains(pattern),
                    "Expected stdout to contain '{}', but got:\n{}",
                    pattern,
                    stdout
                );
            }
        }
    }

    #[track_caller]
    fn simple_snapshot_output_contains(
        args: Vec<OsString>,
        project: &str,
        expected_patterns: &[&str],
        buck: bool,
        file: Option<&str>,
        expected_code: i32,
    ) {
        let mut settings = SnapshotSettings::default()
            .buck(buck)
            .expect_code(expected_code);
        if let Some(f) = file {
            settings = settings.file(f);
        }
        settings.run_expect_patterns(args, project, expected_patterns);
    }

    fn assert_normalised_file(
        expected: ExpectFile,
        actual: &str,
        project_path: &Path,
        normalise_urls: bool,
        first_line_only: bool,
    ) {
        let project_path: &str = &project_path.to_string_lossy();
        let mut normalised = replace_dir(actual, project_path, "{project_path}")
            .replace(&not_found_message(), "NOT_FOUND")
            .replace(BASE_URL, "");
        if normalise_urls {
            normalised = replace_url(&normalised);
        }
        if cfg!(windows) {
            // Error messages quote lines of files checked out with CRLF.
            normalised = normalised.replace("\r\n", "\n");
        }
        if first_line_only {
            let first_line = normalised.lines().next().unwrap_or("");
            expected.assert_eq(&format!("{first_line}\n"));
        } else {
            expected.assert_eq(&normalised);
        }
    }

    /// `output` with `dir` replaced by `placeholder`, and on Windows with the
    /// separators of the paths below `dir` written as `/`, as on Unix.
    fn replace_dir(output: &str, dir: &str, placeholder: &str) -> String {
        let output = output.replace(dir, placeholder);
        if !cfg!(windows) {
            return output;
        }
        // `{:?}` and JSON escape the backslashes of a Windows path.
        let output = output.replace(&dir.replace('\\', r"\\"), placeholder);
        let below_dir = Regex::new(&format!(r#"{}[^\s"':]*"#, regex::escape(placeholder))).unwrap();
        below_dir
            .replace_all(&output, |path: &regex::Captures| {
                path[0].replace(r"\\", "/").replace('\\', "/")
            })
            .into_owned()
    }

    /// The operating system's message for a missing file, which differs
    /// between platforms.
    fn not_found_message() -> String {
        std::io::Error::from_raw_os_error(2).to_string()
    }

    fn replace_url(s: &str) -> String {
        static RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"https[^ ]+").unwrap());

        if let Some(res) = RE.find(s) {
            s.replace(res.as_str(), "https://[URL]")
        } else {
            s.to_string()
        }
    }

    fn add_project(
        mut args: Vec<OsString>,
        project: &str,
        file: Option<&str>,
        json: Option<&str>,
    ) -> (Vec<OsString>, PathBuf) {
        let project_path = project_path(project);
        args.push("--project".into());
        if let Some(json_file) = json {
            args.push(project_path.join(json_file).into());
        } else {
            args.push(project_path.clone().into());
        }
        if let Some(file) = file {
            args.push("--file".into());
            args.push(project_path.join(file).into());
        }
        (args, project_path)
    }

    fn strip_ansi_codes(s: &str) -> String {
        static ANSI_RE: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\x1b\[[0-9;]*m").unwrap());

        ANSI_RE.replace_all(s, "").to_string()
    }

    struct BackupFiles {
        // Restore the first Path to the second
        restore: Vec<(PathBuf, PathBuf)>,
        #[allow(dead_code)] // Reference to stop Drop handler
        temp_dir: TempDir,
    }
    impl BackupFiles {
        fn save_files(project: &str, files: &[&str]) -> Result<BackupFiles> {
            let project_path = project_path(project);
            let mut restore = Vec::default();
            let temp_dir = tempfile::tempdir().unwrap();
            files.iter().for_each(|file| {
                let file_path = project_path.join(file);
                assert!(file_path.exists());
                let bak_file_path = temp_dir.path().join(file);
                let parent = bak_file_path.parent().unwrap();
                fs::create_dir_all(parent).unwrap();
                assert!(!bak_file_path.exists());
                fs::copy(file_path.clone(), bak_file_path.clone()).expect("Failed to copy file");
                restore.push((bak_file_path, file_path));
            });
            Ok(BackupFiles { restore, temp_dir })
        }
    }

    impl Drop for BackupFiles {
        fn drop(&mut self) {
            self.restore.iter().for_each(|(from, to)| {
                assert!(from.clone().exists());
                fs::copy(from, to).expect("Failed to restore file");
                fs::remove_file(from).expect("Failed to delete file");
            });
        }
    }
}
