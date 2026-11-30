/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Native daemon mode for ELP.
//!
//! A persistent background process that keeps a project loaded in memory
//! for fast turnaround. Communicates via Unix domain sockets.

use std::collections::hash_map::DefaultHasher;
use std::env;
use std::fmt;
use std::fs;
use std::hash::Hash;
use std::hash::Hasher;
use std::io;
use std::io::BufRead;
use std::io::BufReader;
use std::io::BufWriter;
use std::io::Read;
use std::io::Write;
use std::os::unix::fs::MetadataExt;
use std::os::unix::net::UnixListener;
use std::os::unix::net::UnixStream;
use std::path::Path;
use std::path::PathBuf;
use std::process;
use std::process::Child;
use std::process::ExitStatus;
use std::process::Stdio;
use std::sync::Arc;
use std::sync::Mutex;
use std::sync::atomic::AtomicU64;
use std::sync::atomic::Ordering;
use std::thread;
use std::time::Duration;
use std::time::Instant;
use std::time::SystemTime;

// ---------------------------------------------------------------------------
// Unix daemonization
// ---------------------------------------------------------------------------

/// Daemonize the current process using the daemonize crate.
///
/// This function performs the classic Unix double-fork to detach the process
/// from the parent process tree, allowing it to persist even if the parent exits.
#[cfg(unix)]
fn daemonize(log: fs::File) -> Result<()> {
    use daemonize::Daemonize;

    let daemonize = Daemonize::new()
        .umask(0o027)
        // Keep the current working directory since the daemon needs access to project files
        // Traditional daemons chdir to "/", but we need to access the project
        .working_directory(std::env::current_dir()?)
        // Without this, daemonize replaces stdout with /dev/null.
        .stdout(daemonize::Stdio::keep())
        .stderr(log);

    daemonize.start().context("Failed to daemonize process")?;
    Ok(())
}

#[cfg(not(unix))]
fn daemonize(_log: fs::File) -> Result<()> {
    // No-op on non-Unix platforms
    Ok(())
}

use anyhow::Context;
use anyhow::Result;
use anyhow::anyhow;
use anyhow::bail;
use clap::ValueHint;
use codespan_reporting::term::termcolor::ColorSpec;
use codespan_reporting::term::termcolor::WriteColor;
use elp::build::load;
use elp::build::load::LoadConfig;
use elp::build::types::LoadResult;
use elp::cli::Cli;
use elp::read_lint_config_file;
use elp::watchman::UpdateResult;
use elp::watchman::Watchman;
use elp_eqwalizer::Mode;
use elp_ide::diagnostics::LintConfig;
use elp_log::telemetry;
use elp_project_model::DiscoverConfig;
use elp_project_model::ElpConfig;
use elp_project_model::ProjectManifest;
use elp_project_model::buck::BuckQueryConfig;
use fxhash::FxHashMap;
use indicatif::ProgressBar;
use indicatif::ProgressDrawTarget;
use indicatif::ProgressState;
use indicatif::ProgressStyle;
use indicatif::TermLike;
use serde::Deserialize;
use serde::Serialize;
use serde::de::DeserializeOwned;

use crate::args::Format;
use crate::cli_timing;
use crate::cli_timing::CommandDurations;
use crate::cli_timing::CommandTimer;
use crate::daemon_protocol::DaemonResponse;
use crate::daemon_protocol::DoneMessage;
use crate::daemon_protocol::ProgressKind;
use crate::daemon_protocol::ProgressMessage;
use crate::eqwalizer_cli;
use crate::eqwalizer_cli::Eqwalize;
use crate::eqwalizer_cli::EqwalizeAll;
use crate::eqwalizer_cli::EqwalizeApp;
use crate::eqwalizer_cli::EqwalizeRequest;
use crate::eqwalizer_cli::EqwalizeTarget;
use crate::lint_cli;
use crate::lint_cli::Lint;
use crate::lint_cli::LintOutcome;
use crate::reporting::Report;
use crate::shell::Shell;
use crate::shell::ShellCommand;

#[derive(Clone, Debug)]
pub enum DaemonCommand {
    Run(DaemonRun),
    Stop,
    Status(DaemonStatus),
}

#[derive(Clone, Debug, Default)]
pub(crate) struct DaemonStartupOptions {
    pub(crate) erl: Option<PathBuf>,
    pub(crate) escript: Option<PathBuf>,
}

impl DaemonStartupOptions {
    pub(crate) fn new(erl: Option<&Path>, escript: Option<&Path>) -> Self {
        Self {
            erl: erl.map(Path::to_path_buf),
            escript: escript.map(Path::to_path_buf),
        }
    }
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "command", content = "args", rename_all = "kebab-case")]
enum DaemonRequest {
    Eqwalize(Box<EqwalizeRequest>),
    Lint(Box<Lint>),
}

impl DaemonRequest {
    fn subcommand(&self) -> &'static str {
        match self {
            Self::Eqwalize(_) => "eqwalize",
            Self::Lint(_) => "lint",
        }
    }
}

fn encode_daemon_request(request: DaemonRequest) -> Result<String> {
    Ok(format!("request {}", serde_json::to_string(&request)?))
}

fn decode_daemon_request(json: &str) -> Result<DaemonRequest> {
    Ok(serde_json::from_str(json)?)
}

#[derive(Clone, Debug, clap::Args)]
pub struct DaemonRun {
    /// Path to directory with project, or to a JSON file
    #[arg(long, value_name = "PROJECT", default_value = ".", value_hint = ValueHint::AnyPath)]
    pub project: PathBuf,
    /// Rebar3 profile to pickup
    #[arg(long = "as", value_name = "PROFILE", default_value = "test")]
    pub profile: String,
    /// Run with rebar
    #[arg(long)]
    pub rebar: bool,
    /// Detach from parent process and run as daemon (internal use only)
    #[arg(long, hide = true)]
    pub daemonize: bool,
}

#[derive(Clone, Debug, clap::Args)]
pub struct DaemonStatus {
    /// Path to directory with project, or to a JSON file
    #[arg(long, value_name = "PROJECT", default_value = ".", value_hint = ValueHint::AnyPath)]
    pub project: PathBuf,
    /// Rebar3 profile to pickup
    #[arg(long = "as", value_name = "PROFILE", default_value = "test")]
    pub profile: String,
    /// Run with rebar
    #[arg(long)]
    pub rebar: bool,
}

#[derive(Clone, Debug, clap::Subcommand)]
pub enum DaemonSubcommand {
    /// Stop all running daemons
    Stop,
    /// Show daemon status for this project
    Status(DaemonStatus),
}

#[derive(Clone, Debug, clap::Args)]
#[command(about = "Manage a persistent ELP daemon for fast turnaround")]
pub struct Daemon {
    #[command(subcommand)]
    pub subcommand: Option<DaemonSubcommand>,

    #[command(flatten)]
    pub run_args: DaemonRun,
}

impl Daemon {
    pub fn into_command(self) -> DaemonCommand {
        match self.subcommand {
            Some(DaemonSubcommand::Stop) => DaemonCommand::Stop,
            Some(DaemonSubcommand::Status(s)) => DaemonCommand::Status(s),
            None => DaemonCommand::Run(self.run_args),
        }
    }
}

// ---------------------------------------------------------------------------
// Socket path utilities
// ---------------------------------------------------------------------------

const DAEMON_DIR_PREFIX: &str = "elp-daemon-";

/// Default for `[daemon].idle_timeout_secs` when the project's `.elp.toml`
/// doesn't set one. 30 minutes — long enough to bridge typical "go for coffee"
/// breaks, short enough that idle daemons don't accumulate on dev hosts.
const DEFAULT_IDLE_TIMEOUT_SECS: u64 = 1800;

/// Resolve the daemon's idle timeout from the project config.
/// Returns `None` when the user explicitly set `0` ("never time out").
fn effective_idle_timeout(config: Option<u64>) -> Option<Duration> {
    let seconds = config.unwrap_or(DEFAULT_IDLE_TIMEOUT_SECS);
    if seconds == 0 {
        None
    } else {
        Some(Duration::from_secs(seconds))
    }
}

/// Default for `[daemon].startup_timeout_secs` when the project's `.elp.toml`
/// doesn't set one. Loading a large project from a cold cache can exceed this,
/// which is why it is configurable.
const DEFAULT_STARTUP_TIMEOUT_SECS: u64 = 120;

/// Resolve how long a client waits for a freshly spawned daemon to accept
/// connections. Returns `None` when the user explicitly set `0` ("wait
/// forever").
fn effective_startup_timeout(config: Option<u64>) -> Option<Duration> {
    let seconds = config.unwrap_or(DEFAULT_STARTUP_TIMEOUT_SECS);
    if seconds == 0 {
        None
    } else {
        Some(Duration::from_secs(seconds))
    }
}

fn daemon_id(canonical_root: &Path, profile: &str) -> String {
    let mut hasher = DefaultHasher::new();
    canonical_root.hash(&mut hasher);
    profile.hash(&mut hasher);
    format!("{:016x}", hasher.finish())
}

fn daemon_dir(canonical_root: &Path, profile: &str) -> PathBuf {
    let id = daemon_id(canonical_root, profile);
    env::temp_dir().join(format!("{DAEMON_DIR_PREFIX}{id}"))
}

/// Exit status of a daemon that finds another daemon serving its project
/// (`EX_TEMPFAIL`). The client that spawned it then waits for the other one.
const DAEMON_ALREADY_RUNNING_EXIT_CODE: i32 = 75;

/// Take the lock a daemon holds for its whole life (see [`DaemonGuard`]), if no
/// daemon holds it. The lock file sits next to the daemon directory rather
/// than inside it: the owner removes the directory, and the lock file must
/// outlive it so that every daemon locks the same inode.
fn try_lock_daemon(dir: &Path) -> Result<Option<fs::File>> {
    let mut path = dir.as_os_str().to_owned();
    path.push(".lock");
    let lock = fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(path)?;
    match lock.try_lock() {
        Ok(()) => Ok(Some(lock)),
        Err(fs::TryLockError::WouldBlock) => Ok(None),
        Err(fs::TryLockError::Error(error)) => Err(error.into()),
    }
}

/// Format a duration as a short human-readable string for user-facing status
/// lines (e.g. "850ms" or "2.34s"). Not for telemetry — that uses raw millis.
fn format_duration(d: Duration) -> String {
    if d < Duration::from_secs(1) {
        format!("{}ms", d.as_millis())
    } else {
        format!("{:.2}s", d.as_secs_f64())
    }
}

// ---------------------------------------------------------------------------
// Request telemetry
// ---------------------------------------------------------------------------

struct DaemonRequestTelemetry {
    start_time: SystemTime,
    subcommand: String,
    execution_status: &'static str,
}

impl DaemonRequestTelemetry {
    fn new(command: &str) -> Self {
        let subcommand = match command.split_once(' ') {
            Some(("request", _)) => "unknown",
            Some(("lint", _)) => "lint",
            _ => command.split_whitespace().next().unwrap_or("unknown"),
        };
        Self {
            start_time: SystemTime::now(),
            subcommand: subcommand.to_owned(),
            execution_status: "error",
        }
    }

    fn complete(&mut self, status: &'static str) {
        self.execution_status = status;
    }

    fn set_subcommand(&mut self, subcommand: &'static str) {
        self.subcommand = subcommand.to_owned();
    }

    fn complete_from_response<T>(&mut self, response: &DaemonResponse<T>) {
        self.complete(
            if matches!(
                response,
                DaemonResponse::Done { .. } | DaemonResponse::Restart { .. }
            ) {
                "success"
            } else {
                "error"
            },
        );
    }
}

impl Drop for DaemonRequestTelemetry {
    fn drop(&mut self) {
        let dimensions = telemetry::TelemetryDimensions::from([
            ("event_phase".into(), "done".into()),
            ("execution_status".into(), self.execution_status.into()),
            ("execution_mode".into(), "daemon".into()),
            ("subcommand".into(), self.subcommand.clone().into()),
        ]);
        telemetry::report_elapsed_time_with_dimensions(
            "daemon request done",
            self.start_time,
            dimensions,
        );
    }
}

// ---------------------------------------------------------------------------
// DaemonCli — Cli implementation for the daemon
// ---------------------------------------------------------------------------

/// CLI for daemon requests and project loads.
#[derive(Debug)]
pub(crate) struct DaemonCli {
    sink: Option<Arc<DaemonSink>>,
    /// The daemon's own stderr, which `start_daemon` redirects to `daemon.log`.
    stderr: io::Stderr,
}

#[derive(Debug)]
enum DaemonSink {
    Client(Mutex<UnixStream>),
    Startup(Mutex<fs::File>),
}

impl Clone for DaemonCli {
    fn clone(&self) -> Self {
        Self {
            sink: self.sink.clone(),
            stderr: io::stderr(),
        }
    }
}

impl DaemonCli {
    /// For running a client's command: results stream back over the socket.
    pub(crate) fn client(stream: UnixStream) -> Self {
        Self {
            sink: Some(Arc::new(DaemonSink::Client(Mutex::new(stream)))),
            stderr: io::stderr(),
        }
    }

    fn is_client(&self) -> bool {
        matches!(self.sink.as_deref(), Some(DaemonSink::Client(_)))
    }

    pub(crate) fn require_client(&self) -> Result<()> {
        if self.is_client() {
            Ok(())
        } else {
            bail!("no daemon client connected")
        }
    }

    pub(crate) fn send<T: Serialize>(&self, response: &DaemonResponse<T>) -> Result<()> {
        let sink = self.sink.as_deref().context("no daemon client connected")?;
        if matches!(sink, DaemonSink::Startup(_))
            && !matches!(response, DaemonResponse::Progress { .. })
        {
            bail!("startup transport only accepts progress");
        }
        let mut record = serde_json::to_vec(response)?;
        record.push(b'\n');

        match sink {
            DaemonSink::Client(stream) => stream
                .lock()
                .map_err(|_| anyhow!("Daemon output poisoned"))?
                .write_all(&record),
            DaemonSink::Startup(file) => file
                .lock()
                .map_err(|_| anyhow!("Daemon output poisoned"))?
                .write_all(&record),
        }?;
        Ok(())
    }

    fn startup(progress_file: fs::File) -> Self {
        Self {
            sink: Some(Arc::new(DaemonSink::Startup(Mutex::new(progress_file)))),
            stderr: io::stderr(),
        }
    }

    fn progress_bar(&self, len: u64, prefix: &'static str, kind: ProgressKind) -> ProgressBar {
        if self.sink.is_none() {
            return match kind {
                ProgressKind::Spinner => log_spinner(prefix),
                ProgressKind::Bar | ProgressKind::Simple => log_progress_bar(len, prefix),
            };
        }
        let pb = match kind {
            ProgressKind::Spinner => ProgressBar::new_spinner(),
            ProgressKind::Bar | ProgressKind::Simple => ProgressBar::new(len),
        };
        pb.set_prefix(prefix);
        let target = LogProgress::new(self.clone(), len, prefix, kind);
        let tracker = target.clone();
        pb.set_style(
            ProgressStyle::with_template("{client_progress}{msg}")
                .expect("BUG: invalid template")
                .with_key(
                    "client_progress",
                    move |state: &ProgressState, _out: &mut dyn fmt::Write| {
                        tracker.update(state);
                    },
                ),
        );
        pb.set_draw_target(ProgressDrawTarget::term_like_with_hz(
            Box::new(target),
            LOG_PROGRESS_HZ,
        ));
        pb.force_draw();
        pb
    }

    /// For a clientless project load: everything goes to `daemon.log`.
    fn log() -> Self {
        Self {
            sink: None,
            stderr: io::stderr(),
        }
    }
}

impl Write for DaemonCli {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.stderr.write(buf)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.stderr.flush()
    }
}

impl WriteColor for DaemonCli {
    fn supports_color(&self) -> bool {
        false
    }

    fn set_color(&mut self, _spec: &ColorSpec) -> io::Result<()> {
        Ok(())
    }

    fn reset(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl Cli for DaemonCli {
    fn progress(&self, len: u64, prefix: &'static str) -> ProgressBar {
        self.progress_bar(len, prefix, ProgressKind::Bar)
    }

    fn simple_progress(&self, len: u64, prefix: &'static str) -> ProgressBar {
        self.progress_bar(len, prefix, ProgressKind::Simple)
    }

    fn spinner(&self, prefix: &'static str) -> ProgressBar {
        self.progress_bar(0, prefix, ProgressKind::Spinner)
    }

    fn err(&mut self) -> &mut dyn Write {
        &mut self.stderr
    }

    /// Surface a status line: always logged (`[elp-daemon] ...` → `daemon.log`),
    /// and, when a client is connected, also sent as a live `info` wire message.
    /// Best-effort to the client — a write failure (e.g. the client went away)
    /// must not abort the in-flight command, so socket errors are ignored.
    fn info(&mut self, message: &str) -> io::Result<()> {
        let _ = writeln!(self.stderr, "[elp-daemon] {message}");
        if self.is_client() {
            let _ = self.send(&DaemonResponse::<()>::info(message));
        }
        Ok(())
    }
}

// ---------------------------------------------------------------------------
// LogProgress — narrates progress-bar redraws into the daemon log
// ---------------------------------------------------------------------------

/// Redraw rate (Hz) for the log-narrating progress bars. A log only needs an
/// occasional heartbeat, not the 20 Hz a terminal uses; the rate limiter also
/// keeps a tight per-item loop (file loading, per-module eqwalizing) from
/// forcing a synchronous redraw on every update.
const LOG_PROGRESS_HZ: u8 = 2;
const STARTUP_PROGRESS_FILE: &str = "startup.progress.jsonl";
static NEXT_PROGRESS_ID: AtomicU64 = AtomicU64::new(0);

/// A count-style progress bar (`"{prefix} {pos}/{len}"`) that narrates to the
/// log. Used for positional phases (loading files, eqwalizing modules), where a
/// churning `{msg}` would flood the log.
fn log_progress_bar(len: u64, prefix: &'static str) -> ProgressBar {
    let pb = ProgressBar::new(len);
    pb.set_draw_target(ProgressDrawTarget::term_like_with_hz(
        Box::new(LogProgress::new(
            DaemonCli::log(),
            len,
            prefix,
            ProgressKind::Bar,
        )),
        LOG_PROGRESS_HZ,
    ));
    pb.set_style(
        ProgressStyle::with_template("{prefix} {pos}/{len}").expect("BUG: invalid template"),
    );
    pb.set_prefix(prefix);
    pb
}

/// A message-style spinner (`"{prefix} {msg}"`) that narrates to the log. Used
/// for phases reporting sub-steps via `set_message` (e.g. "Loading build info"
/// → "Querying buck targets"). No `enable_steady_tick`, so the log isn't spammed
/// with animation frames.
fn log_spinner(prefix: &'static str) -> ProgressBar {
    let pb = ProgressBar::new_spinner();
    pb.set_draw_target(ProgressDrawTarget::term_like_with_hz(
        Box::new(LogProgress::new(
            DaemonCli::log(),
            0,
            prefix,
            ProgressKind::Spinner,
        )),
        LOG_PROGRESS_HZ,
    ));
    pb.set_style(ProgressStyle::with_template("{prefix} {msg}").expect("BUG: invalid template"));
    pb.set_prefix(prefix);
    pb
}

/// An indicatif [`TermLike`] draw target that turns progress-bar redraws into
/// log lines instead of terminal escape codes. The real `Cli`'s progress bars
/// auto-hide when stderr is a redirected file (the daemon's `daemon.log`), so
/// the per-phase messages would otherwise be dropped. This routes them to the
/// log.
///
/// indicatif renders a redraw as a sequence of `write_str`/`write_line` calls
/// (content plus a width-padding filler) terminated by `flush`. We accumulate
/// those into a buffer and, on `flush`, emit each distinct, non-empty, trimmed
/// line — deduping consecutive repeats, since a position-only update redraws the
/// same text many times.
#[derive(Clone, Debug)]
struct LogProgress {
    cli: DaemonCli,
    state: Arc<Mutex<LogProgressState>>,
}

#[derive(Debug)]
struct LogProgressState {
    buffer: String,
    last: Option<String>,
    progress: ProgressMessage,
}

impl LogProgress {
    fn new(cli: DaemonCli, len: u64, prefix: &'static str, kind: ProgressKind) -> Self {
        let id = if cli.sink.is_some() {
            NEXT_PROGRESS_ID.fetch_add(1, Ordering::Relaxed)
        } else {
            0
        };
        Self {
            cli,
            state: Arc::new(Mutex::new(LogProgressState {
                buffer: String::new(),
                last: None,
                progress: ProgressMessage {
                    id,
                    kind,
                    prefix: prefix.to_owned(),
                    message: String::new(),
                    len,
                    pos: 0,
                    elapsed_millis: 0,
                    finished: false,
                },
            })),
        }
    }

    fn update(&self, state: &ProgressState) {
        let mut shared = self.state.lock().expect("LogProgress poisoned");
        shared.progress.len = state.len().unwrap_or(0);
        shared.progress.pos = state.pos();
        shared.progress.elapsed_millis = state.elapsed().as_millis() as u64;
        shared.progress.finished = state.is_finished();
    }

    fn drain(&self) -> (Option<ProgressMessage>, Vec<String>) {
        let mut state = self.state.lock().expect("LogProgress poisoned");
        let content = std::mem::take(&mut state.buffer);
        let progress = if self.cli.sink.is_some() {
            state.progress.message = content.trim_end().to_owned();
            Some(state.progress.clone())
        } else {
            None
        };
        let content = match &progress {
            Some(progress) => match progress.kind {
                ProgressKind::Spinner => format!("{} {}", progress.prefix, progress.message),
                ProgressKind::Bar | ProgressKind::Simple => {
                    format!("{} {}/{}", progress.prefix, progress.pos, progress.len)
                }
            },
            None => content,
        };
        let lines = Self::distinct_lines(&content, &mut state.last);
        (progress, lines)
    }

    /// Extract the lines worth logging from one redraw's buffered content:
    /// trimmed, non-empty, and not equal to the previously logged line.
    /// Updates `last` to the final emitted line. Pure, so it can be unit tested.
    fn distinct_lines(content: &str, last: &mut Option<String>) -> Vec<String> {
        let mut out = Vec::new();
        for line in content.split('\n') {
            let line = line.trim();
            if line.is_empty() {
                continue;
            }
            if last.as_deref() == Some(line) {
                continue;
            }
            out.push(line.to_string());
            *last = Some(line.to_string());
        }
        out
    }
}

impl TermLike for LogProgress {
    // A wide line so indicatif never wraps these short phase messages; the
    // trailing filler spaces are trimmed off when we log.
    fn width(&self) -> u16 {
        200
    }

    fn move_cursor_up(&self, _n: usize) -> io::Result<()> {
        Ok(())
    }

    fn move_cursor_down(&self, _n: usize) -> io::Result<()> {
        Ok(())
    }

    fn move_cursor_right(&self, _n: usize) -> io::Result<()> {
        Ok(())
    }

    fn move_cursor_left(&self, _n: usize) -> io::Result<()> {
        Ok(())
    }

    fn write_line(&self, s: &str) -> io::Result<()> {
        let mut state = self.state.lock().expect("LogProgress poisoned");
        state.buffer.push_str(s);
        state.buffer.push('\n');
        Ok(())
    }

    fn write_str(&self, s: &str) -> io::Result<()> {
        self.state
            .lock()
            .expect("LogProgress poisoned")
            .buffer
            .push_str(s);
        Ok(())
    }

    fn clear_line(&self) -> io::Result<()> {
        Ok(())
    }

    fn flush(&self) -> io::Result<()> {
        let (progress, lines) = self.drain();
        if let Some(progress) = progress {
            let _ = self.cli.send(&DaemonResponse::<()>::Progress { progress });
        }
        for line in lines {
            eprintln!("[elp-daemon] {line}");
        }
        Ok(())
    }
}

// ---------------------------------------------------------------------------
// Daemon server
// ---------------------------------------------------------------------------

/// A daemon's exclusive claim on its directory, held for the daemon's whole
/// life: of several daemons started for one project, only the holder touches
/// the directory. The claim is an `flock`, which `daemonize`'s forks hand
/// down to the daemon. On drop, removes the directory (and all files within),
/// on both normal exit and panic unwinding, then releases the lock.
struct DaemonGuard {
    dir: PathBuf,
    _lock: fs::File,
}

impl DaemonGuard {
    /// Claim `dir`, replacing whatever a daemon that did not exit cleanly left
    /// there, or return `None` if another daemon holds it.
    fn try_claim(dir: &Path) -> Result<Option<Self>> {
        let Some(lock) = try_lock_daemon(dir)? else {
            return Ok(None);
        };
        let _ = fs::remove_dir_all(dir);
        fs::create_dir_all(dir)?;
        Ok(Some(Self {
            dir: dir.to_path_buf(),
            _lock: lock,
        }))
    }
}

impl Drop for DaemonGuard {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.dir);
    }
}

/// Immutable per-daemon state borrowed by every request handler.
struct DaemonContext<'a> {
    /// Discovered manifest root
    project: &'a Path,
    manifest: &'a ProjectManifest,
    elp_config: &'a ElpConfig,
    query_config: &'a BuckQueryConfig,
}

/// Mutable per-daemon state that survives across requests.
struct DaemonState {
    loaded: LoadResult,
    watchman: Watchman,
    lint_config: LintConfig,
}

pub fn daemon_command(
    cmd: &DaemonCommand,
    cli: &mut dyn Cli,
    query_config: &BuckQueryConfig,
) -> Result<()> {
    match cmd {
        DaemonCommand::Run(args) => run_daemon_server(args, query_config),
        DaemonCommand::Stop => stop_all_daemons(cli),
        DaemonCommand::Status(args) => show_status(&args.project, &args.profile, args.rebar, cli),
    }
}

fn run_daemon_server(args: &DaemonRun, query_config: &BuckQueryConfig) -> Result<()> {
    let start_time = SystemTime::now();
    let start_instant = Instant::now();

    // Discover manifest once — shared for daemon dir + project loading
    // Do this BEFORE daemonization so errors are reported to the parent
    let config = DiscoverConfig::new(args.rebar, &args.profile);
    let (elp_config, manifest) = load::discover_manifest(&args.project, &config)?;
    let root = load::project_root_dir(&manifest);
    let dir = daemon_dir(&root, &args.profile);
    let Some(_guard) = DaemonGuard::try_claim(&dir)? else {
        eprintln!("Daemon already running for this project");
        process::exit(DAEMON_ALREADY_RUNNING_EXIT_CODE);
    };

    // Before daemonizing, a failure exits the process the client spawned, so
    // the client notices at once instead of waiting out the startup timeout.
    let mut watchman = Watchman::new(&root)?;

    // Daemonize if requested (must happen before creating socket/pid files)
    if args.daemonize {
        daemonize(fs::File::create(dir.join("daemon.log"))?)?;
    }

    let sock = dir.join("daemon.sock");
    let pid_file = dir.join("daemon.pid");
    let version_file = dir.join("daemon.version");

    // Write PID and version files AFTER daemonization so PID is correct
    fs::write(&pid_file, process::id().to_string())?;
    fs::write(&version_file, elp::version())?;

    // Load project from already-discovered manifest (no re-discovery). Narrate
    // progress into daemon.log via a log-backed Cli (the real Cli hides its
    // progress bars when stderr is a redirected file).
    let mut daemon_cli = DaemonCli::startup(fs::File::create(dir.join(STARTUP_PROGRESS_FILE))?);
    daemon_cli.info(&format!("Loading project from {}...", root.display()))?;
    let mut loaded = load::load_project_from_manifest(
        &daemon_cli,
        &manifest,
        &elp_config,
        LoadConfig::new(Mode::Shell, *query_config),
    )?;
    watchman.set_project_dirs(&loaded);

    // Read .elp_lint.toml (walks up from the project root); missing → default;
    // parse error at spawn → fail fast. Reloaded on watchman events.
    let lint_config = read_lint_config_file(&root, None)?;
    elp::apply_lint_config(&mut loaded.analysis_host, &lint_config);

    let mut state = DaemonState {
        loaded,
        watchman,
        lint_config,
    };
    let ctx = DaemonContext {
        project: &root,
        manifest: &manifest,
        elp_config: &elp_config,
        query_config,
    };

    telemetry::report_elapsed_time("daemon operational", start_time);

    daemon_cli.info(&format!(
        "Ready in {}, listening on {}",
        format_duration(start_instant.elapsed()),
        sock.display()
    ))?;

    // Listen on Unix socket — use a dedicated thread for blocking accept()
    // and a channel to pass connections to the main loop. This avoids the
    // busy-wait of set_nonblocking + sleep and eliminates connection latency.
    daemon_cli = DaemonCli::log();
    let listener = UnixListener::bind(&sock)?;
    let (conn_tx, conn_rx) = crossbeam_channel::unbounded();
    thread::spawn(move || {
        loop {
            match listener.accept() {
                Ok((stream, _)) => {
                    if conn_tx.send(stream).is_err() {
                        break;
                    }
                }
                Err(e) => {
                    eprintln!("[elp-daemon] Accept error: {e}");
                    break;
                }
            }
        }
    });

    let idle_timeout = effective_idle_timeout(elp_config.daemon.idle_timeout_secs);
    let mut last_activity = Instant::now();

    loop {
        if let Some(timeout) = idle_timeout
            && last_activity.elapsed() > timeout
        {
            let _ = writeln!(
                daemon_cli.err(),
                "[elp-daemon] Idle timeout reached, shutting down"
            );
            break;
        }
        match conn_rx.recv_timeout(Duration::from_secs(2)) {
            Ok(stream) => {
                last_activity = Instant::now();
                let should_stop = handle_connection(stream, &mut state, &ctx);
                if let Ok(true) = should_stop {
                    let _ = writeln!(
                        daemon_cli.err(),
                        "[elp-daemon] Stop requested, shutting down"
                    );
                    break;
                }
                if let Err(e) = should_stop {
                    let _ = writeln!(
                        daemon_cli.err(),
                        "[elp-daemon] Error handling connection: {e}"
                    );
                }
            }
            Err(crossbeam_channel::RecvTimeoutError::Timeout) => continue,
            Err(crossbeam_channel::RecvTimeoutError::Disconnected) => {
                let _ = writeln!(daemon_cli.err(), "[elp-daemon] Accept thread terminated");
                break;
            }
        }
    }

    // _guard's Drop cleans up the daemon directory
    telemetry::report_elapsed_time("daemon done", start_time);
    let _ = writeln!(daemon_cli.err(), "[elp-daemon] Shutdown complete");
    Ok(())
}

/// Handle a single client connection. Returns Ok(true) if the daemon should stop.
fn handle_connection(
    stream: UnixStream,
    state: &mut DaemonState,
    ctx: &DaemonContext<'_>,
) -> Result<bool> {
    let mut reader = BufReader::new(&stream);
    let mut line = String::new();
    reader.read_line(&mut line)?;
    let line = line.trim_end().to_string();

    if line.is_empty() {
        return Ok(false);
    }
    let mut request_telemetry = DaemonRequestTelemetry::new(&line);

    // One Cli for this connection: command results stream to the client, while
    // progress narrates to daemon.log and reload status goes to the client via
    // info().
    let mut cli = DaemonCli::client(stream.try_clone()?);

    // Strip JSON payloads from log output — they can be multi-KB and dominate
    // the log file.
    if let Some(prefix) = line.split_once(' ').map(|(p, _)| p)
        && matches!(prefix, "request" | "lint")
    {
        let _ = writeln!(cli.err(), "[elp-daemon] Command: {prefix} <json>");
    } else {
        let _ = writeln!(cli.err(), "[elp-daemon] Command: {line}");
    }

    // Handle stop command
    if line == "__stop__" {
        // Stop even if the client hung up before the reply.
        let _ = cli.send(&DaemonResponse::<()>::success(None));
        request_telemetry.complete("success");
        return Ok(true);
    }

    // Check for file changes and apply them
    let update = match state.watchman.poll_and_apply_changes(&mut state.loaded) {
        Ok(update) => update,
        Err(error) => return write_connection_unavailable(&mut cli, &error),
    };
    match update {
        UpdateResult::NeedsRestart { reason } => {
            let _ = writeln!(cli.err(), "[elp-daemon] {reason}");
            cli.send(&DaemonResponse::<()>::restart(reason))?;
            request_telemetry.complete("restart");
            return Ok(true);
        }
        UpdateResult::NeedsFullReload { reason } => {
            // Tell the client before the slow reload — it would otherwise hang
            // with no feedback for several seconds. Per-phase progress narrates
            // to daemon.log via the load.
            cli.info(reason)?;
            let reload_start = Instant::now();
            state.loaded = match load::load_project_from_manifest(
                &cli,
                ctx.manifest,
                ctx.elp_config,
                LoadConfig::new(Mode::Shell, *ctx.query_config),
            ) {
                Ok(loaded) => loaded,
                Err(error) => return write_connection_unavailable(&mut cli, &error),
            };
            state.watchman.set_project_dirs(&state.loaded);
            // Fresh analysis_host loses the lint config; re-apply.
            elp::apply_lint_config(&mut state.loaded.analysis_host, &state.lint_config);
            cli.info(&format!(
                "Project reloaded in {}",
                format_duration(reload_start.elapsed())
            ))?;
        }
        UpdateResult::NeedsLintConfigReload { reason } => {
            cli.info(reason)?;
            // Parse failure → restart rather than carry stale config forward.
            match read_lint_config_file(ctx.project, None) {
                Ok(new_config) => {
                    state.lint_config = new_config;
                    elp::apply_lint_config(&mut state.loaded.analysis_host, &state.lint_config);
                }
                Err(e) => {
                    let _ = writeln!(
                        cli.err(),
                        "[elp-daemon] Failed to reload .elp_lint.toml, restarting: {e}"
                    );
                    cli.send(&DaemonResponse::<()>::restart(format!(
                        "Lint config reload failed: {e}"
                    )))?;
                    request_telemetry.complete("restart");
                    return Ok(true);
                }
            }
        }
        UpdateResult::Updated => {}
    }

    if let Some(json) = line.strip_prefix("request ") {
        let response = match decode_daemon_request(json) {
            Ok(request) => {
                request_telemetry.set_subcommand(request.subcommand());
                match execute_daemon_request(request, state, &mut cli) {
                    Ok(Some(outcome)) => DaemonResponse::success(Some(outcome)),
                    Ok(None) => DaemonResponse::success(None),
                    Err(e) => DaemonResponse::error(e.to_string()),
                }
            }
            Err(e) => DaemonResponse::error(format!("invalid daemon request: {e}")),
        };
        request_telemetry.complete_from_response(&response);
        cli.send(&response)?;
        return Ok(false);
    }

    // Lint requests use a JSON-encoded `Lint` struct on the wire — too many
    // flags to express through the shell parser. Handle them before falling
    // through to ShellCommand::parse.
    if let Some(json) = line.strip_prefix("lint ") {
        let response = match serde_json::from_str::<Lint>(json) {
            Ok(lint_args) => match execute_daemon_request(
                DaemonRequest::Lint(Box::new(lint_args)),
                state,
                &mut cli,
            ) {
                Ok(outcome) => DaemonResponse::success(outcome),
                Err(e) => DaemonResponse::error(e.to_string()),
            },
            Err(e) => DaemonResponse::error(format!("invalid lint payload: {e}")),
        };
        request_telemetry.complete_from_response(&response);
        cli.send(&response)?;
        return Ok(false);
    }

    // Create a shell struct for command parsing
    let shell = Shell {
        project: ctx.project.to_path_buf(),
        command: vec![],
    };

    // Parse and execute command, writing output to the socket
    let (done, should_quit): (DaemonResponse<()>, bool) = match ShellCommand::parse(&shell, line) {
        Ok(None) => (DaemonResponse::success(None), false),
        Ok(Some(ShellCommand::Help)) => (DaemonResponse::success(None), false),
        Ok(Some(ShellCommand::Quit)) => (DaemonResponse::success(None), true),
        Ok(Some(ShellCommand::ShellEqwalize(eqwalize))) => {
            let request = DaemonRequest::Eqwalize(Box::new(EqwalizeRequest::from(&eqwalize)));
            let done = match execute_daemon_request(request, state, &mut cli) {
                Ok(_) => DaemonResponse::success(None),
                Err(e) => DaemonResponse::error(e.to_string()),
            };
            (done, false)
        }
        Ok(Some(ShellCommand::ShellEqwalizeApp(eqwalize_app))) => {
            let request = DaemonRequest::Eqwalize(Box::new(EqwalizeRequest::from(&eqwalize_app)));
            let done = match execute_daemon_request(request, state, &mut cli) {
                Ok(_) => DaemonResponse::success(None),
                Err(e) => DaemonResponse::error(e.to_string()),
            };
            (done, false)
        }
        Ok(Some(ShellCommand::ShellEqwalizeAll(eqwalize_all))) => {
            let request = DaemonRequest::Eqwalize(Box::new(EqwalizeRequest::from(&eqwalize_all)));
            let done = match execute_daemon_request(request, state, &mut cli) {
                Ok(_) => DaemonResponse::success(None),
                Err(e) => DaemonResponse::error(e.to_string()),
            };
            (done, false)
        }
        Ok(Some(ShellCommand::ShellEqwalizeTarget(eqwalize_target))) => {
            let request =
                DaemonRequest::Eqwalize(Box::new(EqwalizeRequest::from(&eqwalize_target)));
            let done = match execute_daemon_request(request, state, &mut cli) {
                Ok(_) => DaemonResponse::success(None),
                Err(e) => DaemonResponse::error(e.to_string()),
            };
            (done, false)
        }
        Err(err) => (DaemonResponse::error(err.to_string()), false),
    };

    request_telemetry.complete_from_response(&done);
    cli.send(&done)?;
    Ok(should_quit)
}

fn write_connection_unavailable(cli: &mut DaemonCli, error: &anyhow::Error) -> Result<bool> {
    cli.send(&DaemonResponse::<()>::unavailable(format!("{error:#}")))?;
    Ok(true)
}

fn execute_daemon_request(
    request: DaemonRequest,
    state: &mut DaemonState,
    cli: &mut DaemonCli,
) -> Result<Option<LintOutcome>> {
    run_timed_daemon_operation(cli, |cli| {
        let mut report = Report::for_daemon(cli)?;
        match request {
            DaemonRequest::Eqwalize(args) => {
                eqwalizer_cli::do_eqwalize(&args, &mut state.loaded, &mut report)?;
                Ok(None)
            }
            DaemonRequest::Lint(args) => {
                lint_cli::do_lint(&args, &state.lint_config, &mut state.loaded, &mut report)
                    .map(Some)
            }
        }
    })
}

fn run_timed_daemon_operation<T>(
    cli: &mut DaemonCli,
    run: impl FnOnce(&mut DaemonCli) -> Result<T>,
) -> Result<T> {
    cli.send(&DaemonResponse::<()>::OperationStarted)?;
    let start = Instant::now();
    let result = run(cli);
    cli.send(&DaemonResponse::<()>::OperationFinished {
        duration_ms: cli_timing::operation_duration(start),
    })?;
    result
}

// ---------------------------------------------------------------------------
// Daemon client (connect mode)
// ---------------------------------------------------------------------------

#[derive(Debug, thiserror::Error)]
#[error("Could not use elp daemon")]
pub(crate) struct DaemonUnavailable {
    #[source]
    source: anyhow::Error,
}

impl DaemonUnavailable {
    pub(crate) fn new(source: anyhow::Error) -> Self {
        Self { source }
    }
}

pub(crate) fn is_daemon_unavailable(error: &anyhow::Error) -> bool {
    error.downcast_ref::<DaemonUnavailable>().is_some()
}

#[derive(Debug, thiserror::Error)]
#[error("Errors found")]
struct DaemonCommandError {
    execution_mode: DaemonExecutionMode,
    durations: Option<CommandDurations>,
}

#[derive(Debug, thiserror::Error)]
#[error("Could not finish daemon response")]
struct DaemonOutputError {
    #[source]
    source: anyhow::Error,
    execution_mode: DaemonExecutionMode,
    durations: CommandDurations,
}

fn completed_output_error(
    source: anyhow::Error,
    execution_mode: DaemonExecutionMode,
    timing: &DaemonOperationTiming,
) -> anyhow::Error {
    match timing.durations() {
        Some(durations) => DaemonOutputError {
            source,
            execution_mode,
            durations,
        }
        .into(),
        None => source,
    }
}

fn durations_from_error(error: &anyhow::Error) -> Option<CommandDurations> {
    error
        .downcast_ref::<DaemonCommandError>()
        .and_then(|error| error.durations)
        .or_else(|| {
            error
                .downcast_ref::<DaemonOutputError>()
                .map(|error| error.durations)
        })
}

pub(crate) fn execution_mode_from_error(error: &anyhow::Error) -> Option<DaemonExecutionMode> {
    error
        .downcast_ref::<DaemonCommandError>()
        .map(|error| error.execution_mode)
        .or_else(|| {
            error
                .downcast_ref::<DaemonOutputError>()
                .map(|error| error.execution_mode)
        })
}

fn daemon_connection_error(error: anyhow::Error, emitted_diagnostic: bool) -> anyhow::Error {
    if emitted_diagnostic {
        error
    } else {
        DaemonUnavailable::new(error).into()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum DaemonExecutionMode {
    Warm,
    Cold,
}

struct DaemonConnection<'a> {
    project: &'a Path,
    profile: &'a str,
    rebar: bool,
    startup_options: &'a DaemonStartupOptions,
}

impl<'a> DaemonConnection<'a> {
    fn new(
        project: &'a Path,
        profile: &'a str,
        rebar: bool,
        startup_options: &'a DaemonStartupOptions,
    ) -> Self {
        Self {
            project,
            profile,
            rebar,
            startup_options,
        }
    }
}

struct DaemonEndpoint {
    dir: PathBuf,
    sock: PathBuf,
    startup_timeout: Option<Duration>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct DaemonCommandResult<T = ()> {
    execution_mode: DaemonExecutionMode,
    outcome: Option<T>,
    durations: Option<CommandDurations>,
}

#[derive(Default)]
enum DaemonOperationTiming {
    #[default]
    Loading,
    Operating {
        load_duration_ms: u32,
    },
    Complete(CommandDurations),
}

impl DaemonOperationTiming {
    fn started(&mut self, timer: &CommandTimer) {
        *self = Self::Operating {
            load_duration_ms: timer.load_duration(),
        };
    }

    fn finished(&mut self, operation_duration_ms: u32) -> Result<()> {
        let Self::Operating { load_duration_ms } = *self else {
            bail!("daemon operation timing finished without a start");
        };
        *self = Self::Complete(CommandDurations {
            load_duration_ms,
            operation_duration_ms,
        });
        Ok(())
    }

    fn durations(&self) -> Option<CommandDurations> {
        match self {
            Self::Complete(durations) => Some(*durations),
            Self::Loading | Self::Operating { .. } => None,
        }
    }
}

#[derive(Default)]
struct DaemonProgress(FxHashMap<u64, ProgressBar>);

impl DaemonProgress {
    fn update(&mut self, report: &Report<'_>, progress: ProgressMessage) {
        let pb = self
            .0
            .entry(progress.id)
            .or_insert_with(|| match progress.kind {
                ProgressKind::Bar => report.progress(progress.len, ""),
                ProgressKind::Simple => report.simple_progress(progress.len, ""),
                ProgressKind::Spinner => report.spinner(""),
            });
        pb.set_prefix(progress.prefix);
        pb.set_length(progress.len);
        pb.set_position(progress.pos);
        pb.set_elapsed(Duration::from_millis(progress.elapsed_millis));
        pb.set_message(progress.message);
        if progress.finished {
            pb.finish();
            self.0.remove(&progress.id);
        }
    }
}

impl Drop for DaemonProgress {
    fn drop(&mut self) {
        for pb in self.0.values() {
            pb.finish_and_clear();
        }
    }
}

fn file_id(metadata: &fs::Metadata) -> (u64, u64) {
    (metadata.dev(), metadata.ino())
}

#[derive(Default)]
struct StartupProgress {
    // Keep the old inode alive so it cannot be reused by the replacement.
    before_spawn: Option<fs::File>,
    reader: Option<fs::File>,
    pending: Vec<u8>,
    progress: DaemonProgress,
}

impl StartupProgress {
    fn before_spawn(dir: &Path) -> Result<Self> {
        let before_spawn = match fs::File::open(dir.join(STARTUP_PROGRESS_FILE)) {
            Ok(file) => Some(file),
            Err(error) if error.kind() == io::ErrorKind::NotFound => None,
            Err(error) => return Err(error.into()),
        };
        Ok(Self {
            before_spawn,
            ..Self::default()
        })
    }

    fn read(&mut self, dir: &Path, report: &Report<'_>) -> Result<()> {
        let path = dir.join(STARTUP_PROGRESS_FILE);
        // A replacement daemon may publish a new progress file while we wait.
        if let Some(reader) = &self.reader
            && Some(file_id(&reader.metadata()?)) != fs::metadata(&path).ok().as_ref().map(file_id)
        {
            self.reader = None;
            self.pending.clear();
            self.progress = DaemonProgress::default();
        }
        if self.reader.is_none() {
            let reader = match fs::File::open(&path) {
                Ok(file) => file,
                Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
                Err(error) => return Err(error.into()),
            };
            // Before the winner cleans up, this could still be a dead daemon's file.
            if let Some(before_spawn) = &self.before_spawn
                && file_id(&reader.metadata()?) == file_id(&before_spawn.metadata()?)
            {
                return Ok(());
            }
            self.reader = Some(reader);
        }
        self.reader
            .as_mut()
            .expect("reader opened")
            .read_to_end(&mut self.pending)?;
        while let Some(end) = self.pending.iter().position(|byte| *byte == b'\n') {
            let line: Vec<_> = self.pending.drain(..=end).collect();
            let response = match serde_json::from_slice::<DaemonResponse<()>>(&line) {
                Ok(response) => response,
                Err(error) => {
                    log::warn!("Skipping malformed daemon startup progress record: {error}");
                    continue;
                }
            };
            if let DaemonResponse::Progress { progress } = response {
                self.progress.update(report, progress);
            }
        }
        Ok(())
    }
}

fn connect_and_run<T>(
    command_line: &str,
    format: Format,
    connection: &DaemonConnection<'_>,
    cli: &mut dyn Cli,
) -> Result<DaemonCommandResult<T>>
where
    T: DeserializeOwned,
{
    let conf = DiscoverConfig::new(connection.rebar, connection.profile);
    let timer = CommandTimer::new();
    let mut operation_timing = DaemonOperationTiming::default();
    let (elp_config, manifest) = load::discover_manifest(connection.project, &conf)?;
    let root = load::project_root_dir(&manifest);
    // A daemon cannot start with a lint config it cannot read, so report the
    // config error rather than the failed start.
    read_lint_config_file(&root, None).map_err(|error| DaemonUnavailable::new(error.into()))?;
    let dir = daemon_dir(&root, connection.profile);
    let endpoint = DaemonEndpoint {
        sock: dir.join("daemon.sock"),
        dir,
        startup_timeout: effective_startup_timeout(elp_config.daemon.startup_timeout_secs),
    };

    // Connect, auto-starting the daemon if needed, and restart a daemon of
    // another version. A busy daemon that was asked to stop still accepts
    // connections, so the version is checked again after every restart.
    let version_file = endpoint.dir.join("daemon.version");
    let expected_version = elp::version();
    let restart_start = Instant::now();
    let mut execution_mode = DaemonExecutionMode::Warm;
    let stream = loop {
        let stream = match UnixStream::connect(&endpoint.sock) {
            Ok(stream) => stream,
            Err(_) => {
                execution_mode = DaemonExecutionMode::Cold;
                start_daemon(&endpoint, connection, cli).map_err(DaemonUnavailable::new)?
            }
        };
        let running_version = fs::read_to_string(&version_file).ok();
        let running_version = running_version.as_deref().map(str::trim);
        if running_version == Some(expected_version.as_str()) {
            break stream;
        }
        if let Some(timeout) = endpoint.startup_timeout
            && restart_start.elapsed() > timeout
        {
            return Err(DaemonUnavailable::new(anyhow!(
                "Daemon of another version did not stop within {}s",
                timeout.as_secs()
            ))
            .into());
        }
        cli.info(&format!(
            "Daemon version mismatch (daemon: {}, client: {}), restarting...",
            running_version.unwrap_or("unknown"),
            expected_version
        ))?;
        let _ = stream.set_read_timeout(endpoint.startup_timeout);
        request_stop(&stream);
        drop(stream);

        let start = Instant::now();
        while endpoint.sock.exists() && start.elapsed() < Duration::from_secs(10) {
            thread::sleep(Duration::from_millis(100));
        }
        execution_mode = DaemonExecutionMode::Cold;
    };

    // Send command
    let mut writer = BufWriter::new(&stream);
    writeln!(writer, "{command_line}").map_err(|error| DaemonUnavailable::new(error.into()))?;
    writer
        .flush()
        .map_err(|error| DaemonUnavailable::new(error.into()))?;
    // Signal end of request by shutting down write side
    stream
        .shutdown(std::net::Shutdown::Write)
        .map_err(|error| DaemonUnavailable::new(error.into()))?;

    // Read response lines
    let reader = BufReader::new(&stream);
    let mut outcome = None;
    let (command_failed, restart_requested) = {
        let mut report = Report::for_command(cli, format);
        let mut progress = DaemonProgress::default();
        let mut command_failed = false;
        let mut emitted_diagnostic = false;
        let mut received_done = false;
        let mut restart_requested = false;
        for line in reader.lines() {
            let line = line.map_err(|error| {
                completed_output_error(
                    daemon_connection_error(error.into(), emitted_diagnostic),
                    execution_mode,
                    &operation_timing,
                )
            })?;
            let response: DaemonResponse<T> = serde_json::from_str(&line).map_err(|error| {
                completed_output_error(error.into(), execution_mode, &operation_timing)
            })?;
            match response {
                DaemonResponse::Info { message } => report.info(&message)?,
                DaemonResponse::Progress { progress: update } => progress.update(&report, update),
                DaemonResponse::OperationStarted => operation_timing.started(&timer),
                DaemonResponse::OperationFinished { duration_ms } => {
                    operation_timing.finished(duration_ms)?;
                }
                DaemonResponse::Done {
                    message:
                        DoneMessage {
                            outcome: response_outcome,
                        },
                } => {
                    outcome = response_outcome;
                    received_done = true;
                    break;
                }
                DaemonResponse::Error { message } => {
                    received_done = true;
                    command_failed = true;
                    report
                        .terminal_error(&format!("Error: {message}"))
                        .map_err(|error| {
                            completed_output_error(error, execution_mode, &operation_timing)
                        })?;
                    break;
                }
                DaemonResponse::Unavailable { message } => {
                    return Err(daemon_connection_error(
                        anyhow::Error::msg(message),
                        emitted_diagnostic,
                    ));
                }
                DaemonResponse::Restart { reason } => {
                    report.info(&format!("Restarting daemon: {reason}"))?;
                    let start = Instant::now();
                    while endpoint.sock.exists() && start.elapsed() < Duration::from_secs(10) {
                        thread::sleep(Duration::from_millis(100));
                    }
                    restart_requested = true;
                    break;
                }
                DaemonResponse::Diagnostic {
                    diagnostic,
                    rendered,
                } => {
                    report.write_forwarded_diagnostic(diagnostic, rendered)?;
                    emitted_diagnostic = true;
                }
            }
        }

        if !restart_requested {
            if !received_done {
                return Err(completed_output_error(
                    daemon_connection_error(
                        anyhow::anyhow!(
                            "Daemon closed the connection before completing the request"
                        ),
                        emitted_diagnostic,
                    ),
                    execution_mode,
                    &operation_timing,
                ));
            }
            report.write_error_summary().map_err(|error| {
                completed_output_error(error, execution_mode, &operation_timing)
            })?;
        }
        (command_failed, restart_requested)
    };

    if restart_requested {
        return connect_and_run(command_line, format, connection, cli);
    }
    if command_failed {
        return Err(DaemonCommandError {
            execution_mode,
            durations: operation_timing.durations(),
        }
        .into());
    }
    Ok(DaemonCommandResult {
        execution_mode,
        outcome,
        durations: operation_timing.durations(),
    })
}

/// Spawn a daemon and wait for the project's daemon to accept connections.
///
/// Clients that start at the same time each spawn a daemon. The one that
/// claims the daemon directory serves; the others exit with
/// [`DAEMON_ALREADY_RUNNING_EXIT_CODE`] and their clients wait for it. See
/// `docs/DAEMON.md`.
fn start_daemon(
    endpoint: &DaemonEndpoint,
    connection: &DaemonConnection<'_>,
    cli: &mut dyn Cli,
) -> Result<UnixStream> {
    cli.info("Starting elp daemon...")?;
    // Surface the log path up front so the user can tail it during a long first
    // load (project loading can take many seconds).
    let log = endpoint.dir.join("daemon.log");
    cli.info(&format!("elp daemon log: {}", log.display()))?;

    let mut cmd = process::Command::new(env::current_exe()?);
    cmd.arg("daemon")
        .arg("--project")
        .arg(connection.project)
        .arg("--as")
        .arg(connection.profile)
        .arg("--daemonize");
    if connection.rebar {
        cmd.arg("--rebar");
    }
    if let Some(erl) = &connection.startup_options.erl {
        cmd.arg("--erl").arg(erl);
    }
    if let Some(escript) = &connection.startup_options.escript {
        cmd.arg("--escript").arg(escript);
    }
    // Until it daemonizes, the daemon reports errors on stderr; then it
    // switches to its log.
    cmd.stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped());

    wait_for_daemon(endpoint, || cmd.spawn(), cli)
}

/// The daemon process a client spawned.
enum Contender {
    /// Not yet daemonized, nor found another daemon.
    Starting(Child),
    /// Claimed the daemon directory and daemonized.
    Daemonized,
    /// Found another daemon serving the project and exited.
    Lost,
}

/// Wait for the project's daemon to accept connections, failing as soon as the
/// daemon this client spawned exits instead of waiting out the startup
/// timeout. If that daemon lost to another one, wait for the other one, and
/// spawn again if it exits too (it was shutting down).
fn wait_for_daemon(
    endpoint: &DaemonEndpoint,
    mut spawn: impl FnMut() -> io::Result<Child>,
    cli: &mut dyn Cli,
) -> Result<UnixStream> {
    // Poll at 100ms so the reported startup time is accurate (a coarser
    // interval would round fast starts up to a full tick).
    let mut start = Instant::now();
    let mut report = Report::for_command(cli, Format::Human);
    let mut progress = StartupProgress::before_spawn(&endpoint.dir)?;
    let mut contender = Contender::Starting(spawn()?);
    loop {
        progress.read(&endpoint.dir, &report)?;
        if let Ok(s) = UnixStream::connect(&endpoint.sock) {
            progress.read(&endpoint.dir, &report)?;
            report.info(&format!(
                "elp daemon started in {}",
                format_duration(start.elapsed())
            ))?;
            return Ok(s);
        }
        if let Contender::Starting(child) = &mut contender
            && let Some(status) = child.try_wait()?
        {
            contender = match status.code() {
                Some(0) => Contender::Daemonized,
                Some(DAEMON_ALREADY_RUNNING_EXIT_CODE) => {
                    report.info("Waiting for the elp daemon started by another client...")?;
                    Contender::Lost
                }
                _ => bail!("{}", startup_failure(child, status)),
            };
        }
        // The daemon lock is free once its holder exits, however it exits.
        // Probing takes the lock for an instant: a daemon starting at that
        // moment loses, and its client spawns again.
        match contender {
            Contender::Starting(_) => {}
            Contender::Daemonized if try_lock_daemon(&endpoint.dir)?.is_some() => {
                bail!("Daemon exited during startup")
            }
            Contender::Lost if try_lock_daemon(&endpoint.dir)?.is_some() => {
                start = Instant::now();
                progress = StartupProgress::before_spawn(&endpoint.dir)?;
                contender = Contender::Starting(spawn()?);
            }
            Contender::Daemonized | Contender::Lost => {}
        }
        if let Some(timeout) = endpoint.startup_timeout
            && start.elapsed() > timeout
        {
            bail!(
                "Daemon failed to start within {}s. Raise `[daemon].startup_timeout_secs` \
                 in .elp.toml if the project needs longer, and check {}",
                timeout.as_secs(),
                endpoint.dir.join("daemon.log").display()
            );
        }
        thread::sleep(Duration::from_millis(100));
    }
}

/// Describe a daemon that exited before daemonizing, using the error it wrote
/// last to stderr.
fn startup_failure(child: &mut Child, status: ExitStatus) -> String {
    let mut stderr = String::new();
    if let Some(pipe) = child.stderr.as_mut() {
        let _ = pipe.read_to_string(&mut stderr);
    }
    match stderr.lines().map(str::trim).rfind(|line| !line.is_empty()) {
        Some(line) => format!("Daemon exited during startup: {line}"),
        None => format!("Daemon exited during startup ({status})"),
    }
}

#[cfg(buck_build)]
fn report_connected_result<T>(
    timer: &CommandTimer,
    event: &str,
    subcommand: &'static str,
    result: &Result<DaemonCommandResult<T>>,
) {
    let (status, mode, durations) = match result {
        Ok(result) => ("success", Some(result.execution_mode), result.durations),
        Err(error) if is_daemon_unavailable(error) => return,
        Err(error) => (
            "error",
            execution_mode_from_error(error),
            durations_from_error(error),
        ),
    };
    let mode = match mode {
        Some(DaemonExecutionMode::Warm) => "daemon_warm",
        Some(DaemonExecutionMode::Cold) => "daemon_cold",
        None => "unknown",
    };
    timer.report_done(
        event,
        telemetry::TelemetryDimensions::from([
            ("event_phase".into(), "done".into()),
            ("execution_status".into(), status.into()),
            ("execution_mode".into(), mode.into()),
            ("subcommand".into(), subcommand.into()),
        ]),
        durations,
    );
}

// ---------------------------------------------------------------------------
// Public connect entry points
// ---------------------------------------------------------------------------

pub fn connect_eqwalize(
    args: &Eqwalize,
    startup_options: &DaemonStartupOptions,
    cli: &mut dyn Cli,
) -> Result<()> {
    #[cfg(buck_build)]
    let timer = CommandTimer::new();
    let request = EqwalizeRequest::from(args);
    let cmd = encode_daemon_request(DaemonRequest::Eqwalize(Box::new(request)))?;
    let connection =
        DaemonConnection::new(&args.project, &args.profile, args.rebar, startup_options);
    let result = connect_and_run::<()>(&cmd, args.format, &connection, cli);
    #[cfg(buck_build)]
    report_connected_result(&timer, "eqwalize done", "eqwalize", &result);
    result?;
    Ok(())
}

pub fn connect_eqwalize_all(
    args: &EqwalizeAll,
    startup_options: &DaemonStartupOptions,
    cli: &mut dyn Cli,
) -> Result<()> {
    #[cfg(buck_build)]
    let timer = CommandTimer::new();
    if let Some(reason) = eqwalize_daemon_incompatibility(args.include_generated, args.stats) {
        bail!("{reason}");
    }
    let request = EqwalizeRequest::from(args);
    let cmd = encode_daemon_request(DaemonRequest::Eqwalize(Box::new(request)))?;
    let connection =
        DaemonConnection::new(&args.project, &args.profile, args.rebar, startup_options);
    let result = connect_and_run::<()>(&cmd, args.format, &connection, cli);
    #[cfg(buck_build)]
    report_connected_result(&timer, "eqwalize-all done", "eqwalize-all", &result);
    result?;
    Ok(())
}

pub fn connect_eqwalize_app(
    args: &EqwalizeApp,
    startup_options: &DaemonStartupOptions,
    cli: &mut dyn Cli,
) -> Result<()> {
    #[cfg(buck_build)]
    let timer = CommandTimer::new();
    if let Some(reason) = eqwalize_daemon_incompatibility(args.include_generated, false) {
        bail!("{reason}");
    }
    let request = EqwalizeRequest::from(args);
    let cmd = encode_daemon_request(DaemonRequest::Eqwalize(Box::new(request)))?;
    let connection =
        DaemonConnection::new(&args.project, &args.profile, args.rebar, startup_options);
    let result = connect_and_run::<()>(&cmd, args.format, &connection, cli);
    #[cfg(buck_build)]
    report_connected_result(&timer, "eqwalize-app done", "eqwalize-app", &result);
    result?;
    Ok(())
}

pub fn connect_eqwalize_target(
    args: &EqwalizeTarget,
    startup_options: &DaemonStartupOptions,
    cli: &mut dyn Cli,
) -> Result<()> {
    #[cfg(buck_build)]
    let timer = CommandTimer::new();
    if let Some(reason) = eqwalize_daemon_incompatibility(args.include_generated, false) {
        bail!("{reason}");
    }
    let request = EqwalizeRequest::from(args);
    let cmd = encode_daemon_request(DaemonRequest::Eqwalize(Box::new(request)))?;
    // eqwalize-target is buck-only, so profile is always "test" and rebar is always false
    let connection = DaemonConnection::new(&args.project, "test", false, startup_options);
    let result = connect_and_run::<()>(&cmd, args.format, &connection, cli);
    #[cfg(buck_build)]
    report_connected_result(&timer, "eqwalize-target done", "eqwalize-target", &result);
    result?;
    Ok(())
}

/// The command dispatcher uses this to select standalone fallback. The public
/// connect entry points repeat the check so direct callers cannot send options
/// that the daemon cannot honor.
pub(crate) fn eqwalize_daemon_incompatibility(
    include_generated: bool,
    stats: bool,
) -> Option<&'static str> {
    if include_generated {
        return Some("--include-generated requires standalone output handling");
    }
    if stats {
        return Some("--stats requires standalone output handling");
    }
    None
}

/// The reason a `Lint` invocation can't be served by the daemon, or `None` if it
/// can. Some flags (config sources) must be fixed at daemon spawn time; others
/// (filesystem outputs, fix application, process-level stats) would resolve
/// against the daemon process instead of the client.
///
/// The command dispatcher falls back to standalone lint for incompatible
/// options. [`connect_lint`] also validates them so direct callers cannot send
/// a request the daemon cannot serve correctly.
pub(crate) fn lint_daemon_incompatibility(args: &Lint) -> Option<&'static str> {
    if args.read_config {
        return Some(
            "--read-config is not supported with --connect; the daemon reads .elp_lint.toml at startup",
        );
    }
    if args.config_file.is_some() {
        return Some(
            "--config-file is not supported with --connect; the daemon's lint config is fixed at startup",
        );
    }
    if args.to.is_some() {
        return Some(
            "--to is not supported with --connect (paths resolve relative to the daemon process, not the client)",
        );
    }
    if args.report_system_stats {
        return Some(
            "--report-system-stats is not supported with --connect (would measure daemon process state, not lint cost)",
        );
    }
    if args.apply_fix {
        return Some("--apply-fix is not yet supported with --connect");
    }
    // Human `--no-diags` writes counts to result stdout, while daemon transport
    // can only carry them as out-of-band info. Reject the flag uniformly.
    if !args.print_diags {
        return Some(
            "--no-diags is not supported with --connect because its human stdout output cannot be preserved",
        );
    }
    None
}

/// Reject `Lint` flag combinations that don't make sense in daemon mode.
fn validate_lint_for_daemon(args: &Lint) -> Result<()> {
    match lint_daemon_incompatibility(args) {
        Some(reason) => bail!("{reason}"),
        None => Ok(()),
    }
}

pub fn connect_lint(
    args: &Lint,
    startup_options: &DaemonStartupOptions,
    cli: &mut dyn Cli,
) -> Result<LintOutcome> {
    #[cfg(buck_build)]
    let timer = CommandTimer::new();
    validate_lint_for_daemon(args)?;
    let current_dir =
        env::current_dir().context("failed to resolve the client working directory")?;
    let request_args = lint_request_with_absolute_paths(args, &current_dir);
    let cmd = encode_daemon_request(DaemonRequest::Lint(Box::new(request_args)))?;
    let connection =
        DaemonConnection::new(&args.project, &args.profile, args.rebar, startup_options);
    let result = connect_and_run::<LintOutcome>(&cmd, args.format, &connection, cli);
    #[cfg(buck_build)]
    report_connected_result(&timer, "lint done", "lint", &result);
    result?
        .outcome
        .context("daemon protocol invariant violated: lint response is missing typed `outcome`")
}

fn lint_request_with_absolute_paths(args: &Lint, current_dir: &Path) -> Lint {
    let mut request = args.clone();
    request.file = request
        .file
        .into_iter()
        .map(|path| absolute_client_path(current_dir, path))
        .collect();
    request.path = request
        .path
        .map(|path| absolute_client_path(current_dir, path));
    request
}

fn absolute_client_path(current_dir: &Path, path: PathBuf) -> PathBuf {
    let absolute = if path.is_absolute() {
        path
    } else {
        current_dir.join(path)
    };
    dunce::canonicalize(&absolute).unwrap_or(absolute)
}

// ---------------------------------------------------------------------------
// Stop / Status
// ---------------------------------------------------------------------------

fn stop_all_daemons(cli: &mut dyn Cli) -> Result<()> {
    let tmp = env::temp_dir();
    let mut stopped = 0u32;
    let mut found = 0u32;

    if let Ok(entries) = fs::read_dir(&tmp) {
        for entry in entries.flatten() {
            let name = entry.file_name();
            let name = name.to_string_lossy();
            if !name.starts_with(DAEMON_DIR_PREFIX) {
                continue;
            }
            if !entry.path().is_dir() {
                continue;
            }
            found += 1;
            if stop_daemon_in_dir(&entry.path()) {
                writeln!(cli, "Stopped daemon in {}", entry.path().display())?;
                stopped += 1;
            }
        }
    }

    if found == 0 {
        writeln!(cli, "No daemons found.")?;
    } else if stopped == 0 {
        writeln!(cli, "No running daemons found.")?;
    } else {
        writeln!(cli, "Stopped {stopped} daemon(s).")?;
    }
    Ok(())
}

/// Ask a daemon to stop and wait for its reply. Hanging up before the reply
/// fails the daemon's write, and a daemon that cannot reply keeps running.
fn request_stop(stream: &UnixStream) -> bool {
    let mut writer = BufWriter::new(stream);
    if writeln!(writer, "__stop__").is_err() || writer.flush().is_err() {
        return false;
    }
    drop(writer);
    let mut buf = [0u8; 256];
    let _ = io::Read::read(&mut &*stream, &mut buf);
    true
}

fn stop_daemon_in_dir(dir: &Path) -> bool {
    let sock_file = dir.join("daemon.sock");
    let pid_file = dir.join("daemon.pid");

    // Try graceful stop via socket
    if let Ok(stream) = UnixStream::connect(&sock_file)
        && request_stop(&stream)
    {
        return true;
    }

    // Fallback: kill via PID file
    if let Ok(pid_str) = fs::read_to_string(&pid_file) {
        let pid = pid_str.trim();
        if process::Command::new("kill")
            .arg(pid)
            .output()
            .map(|o| o.status.success())
            .unwrap_or(false)
        {
            return true;
        }
    }

    false
}

fn show_status(project: &Path, profile: &str, rebar: bool, cli: &mut dyn Cli) -> Result<()> {
    let conf = DiscoverConfig::new(rebar, profile);
    let (_elp_config, manifest) = load::discover_manifest(project, &conf)?;
    let root = load::project_root_dir(&manifest);
    let dir = daemon_dir(&root, profile);
    let sock = dir.join("daemon.sock");
    let pid_file = dir.join("daemon.pid");
    let log = dir.join("daemon.log");

    if UnixStream::connect(&sock).is_ok() {
        let pid = fs::read_to_string(&pid_file).unwrap_or_else(|_| "unknown".to_string());
        writeln!(cli, "Daemon running (PID: {})", pid.trim())?;
        writeln!(cli, "Socket: {}", sock.display())?;
        writeln!(cli, "Log: {}", log.display())?;
    } else {
        writeln!(cli, "No daemon running for this project.")?;
        if log.exists() {
            writeln!(cli, "Last log: {}", log.display())?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

    use super::*;
    use crate::args::Severity;
    use crate::daemon_protocol::RenderedDiagnostic;
    use crate::test_utils::capture_daemon_output;

    #[test]
    fn daemon_byte_output_does_not_enter_response_stream() {
        let (server, client) = UnixStream::pair().unwrap();
        client
            .set_read_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        let mut cli = DaemonCli::client(server);
        cli.write_all(b"unstructured daemon output\n").unwrap();
        cli.flush().unwrap();
        cli.info("status").unwrap();
        cli.send(&DaemonResponse::<()>::success(None)).unwrap();
        drop(cli);

        let responses: Vec<DaemonResponse<()>> = BufReader::new(client)
            .lines()
            .map(|line| serde_json::from_str(&line.unwrap()).unwrap())
            .collect();
        let expected = vec![
            DaemonResponse::info("status"),
            DaemonResponse::success(None),
        ];
        assert_eq_expected!(expected, responses);
    }

    #[test]
    fn daemon_report_requires_a_connected_client() {
        let mut cli = DaemonCli::log();
        assert!(Report::for_daemon(&mut cli).is_err());
        let mut cli = DaemonCli::startup(tempfile::tempfile().unwrap());
        assert!(Report::for_daemon(&mut cli).is_err());
    }

    #[test]
    fn daemon_progress_streams_updates_and_completion() {
        let (server, client) = UnixStream::pair().unwrap();
        client
            .set_read_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        let mut cli = DaemonCli::client(server);
        let pb = cli.progress(3, "EqWAlizing");
        let message = "module_name, ".repeat(50);
        pb.set_message(message.trim_end().to_owned());
        pb.set_position(1);
        pb.force_draw();
        cli.info("status").unwrap();
        pb.finish();
        cli.send(&DaemonResponse::<()>::success(None)).unwrap();
        drop(pb);
        drop(cli);

        let responses: Vec<DaemonResponse<()>> = BufReader::new(client)
            .lines()
            .map(|line| serde_json::from_str(&line.unwrap()).unwrap())
            .collect();
        let updates: Vec<_> = responses
            .iter()
            .filter_map(|response| {
                if let DaemonResponse::Progress { progress } = response {
                    Some(progress)
                } else {
                    None
                }
            })
            .collect();
        assert_eq_expected!(0, updates.first().unwrap().pos);
        assert!(
            updates
                .iter()
                .any(|update| update.pos == 1 && !update.finished)
        );
        let final_update = updates.last().unwrap();
        assert_eq_expected!(ProgressKind::Bar, final_update.kind);
        assert_eq_expected!("EqWAlizing", final_update.prefix.as_str());
        assert_eq_expected!(message.trim_end(), final_update.message.as_str());
        assert_eq_expected!(3, final_update.len);
        assert_eq_expected!(3, final_update.pos);
        assert!(final_update.finished);
        assert!(updates.iter().all(|update| update.id == final_update.id));
        assert!(responses.iter().any(
            |response| matches!(response, DaemonResponse::Info { message } if message == "status")
        ));
        assert!(matches!(
            responses.last(),
            Some(DaemonResponse::Done { .. })
        ));
    }

    #[test]
    fn daemon_progress_ignores_disconnected_clients() {
        let (server, client) = UnixStream::pair().unwrap();
        drop(client);
        let cli = DaemonCli::client(server);
        let pb = cli.progress(2, "EqWAlizing");
        pb.inc(1);
        pb.force_draw();
        pb.finish();
    }

    fn progress_message(id: u64, kind: ProgressKind, prefix: &str) -> ProgressMessage {
        ProgressMessage {
            id,
            kind,
            prefix: prefix.to_owned(),
            message: String::new(),
            len: 0,
            pos: 0,
            elapsed_millis: 0,
            finished: false,
        }
    }

    #[test]
    fn daemon_progress_updates_client_bar_without_stdout() {
        let mut cli = elp::cli::Fake::default();
        {
            let report = Report::for_command(&mut cli, Format::Json);
            let mut progress = DaemonProgress::default();
            let mut update = progress_message(0, ProgressKind::Bar, "EqWAlizing");
            update.len = 4;
            update.pos = 2;
            update.message = "foo, bar".to_owned();
            progress.update(&report, update.clone());
            let pb = progress.0[&0].clone();
            assert_eq_expected!("EqWAlizing", pb.prefix());
            assert_eq_expected!(Some(4), pb.length());
            assert_eq_expected!(2, pb.position());
            assert_eq_expected!("foo, bar", pb.message());

            update.pos = 4;
            update.finished = true;
            progress.update(&report, update);
            assert!(pb.is_finished());
            assert!(progress.0.is_empty());

            progress.update(
                &report,
                progress_message(1, ProgressKind::Simple, "Loading applications"),
            );
            progress.update(
                &report,
                progress_message(2, ProgressKind::Spinner, "Seeding database"),
            );
            let unfinished: Vec<_> = progress.0.values().cloned().collect();
            assert_eq_expected!(2, unfinished.len());
            drop(progress);
            assert!(unfinished.iter().all(ProgressBar::is_finished));
        }
        let (stdout, stderr) = cli.to_strings();
        assert_eq_expected!("", stdout.as_str());
        assert_eq_expected!("", stderr.as_str());
    }

    #[test]
    fn startup_info_stays_out_of_progress_file() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join(STARTUP_PROGRESS_FILE);
        let mut cli = DaemonCli::startup(fs::File::create(&path).unwrap());
        cli.info("status").unwrap();
        drop(cli);

        let actual = fs::read_to_string(path).unwrap();
        assert_eq_expected!("", actual.as_str());
    }

    #[test]
    fn startup_progress_streams_all_loading_styles() {
        let dir = tempfile::tempdir().unwrap();
        let file = fs::File::create(dir.path().join(STARTUP_PROGRESS_FILE)).unwrap();
        let cli = DaemonCli::startup(file);
        let loading = cli.spinner("Loading build info");
        loading.set_elapsed(Duration::from_secs(49));
        loading.set_message("Project info loaded");
        loading.force_draw();
        loading.finish();
        let applications = cli.simple_progress(0, "Loading applications");
        applications.set_length(12);
        applications.set_position(6);
        applications.force_draw();
        applications.finish();
        cli.spinner("Seeding database").finish();
        drop(cli);

        let responses: Vec<DaemonResponse<()>> =
            fs::read_to_string(dir.path().join(STARTUP_PROGRESS_FILE))
                .unwrap()
                .lines()
                .map(|line| serde_json::from_str(line).unwrap())
                .collect();
        let updates: Vec<_> = responses
            .iter()
            .filter_map(|response| {
                if let DaemonResponse::Progress { progress } = response {
                    Some(progress)
                } else {
                    None
                }
            })
            .collect();
        assert!(
            updates
                .iter()
                .any(|update| update.kind == ProgressKind::Spinner
                    && update.prefix == "Loading build info"
                    && update.message == "Project info loaded"
                    && update.elapsed_millis >= 49_000
                    && update.finished)
        );
        assert!(
            updates
                .iter()
                .any(|update| update.kind == ProgressKind::Simple
                    && update.prefix == "Loading applications"
                    && update.len == 12
                    && update.pos == 6)
        );
        assert!(
            updates
                .iter()
                .any(|update| update.kind == ProgressKind::Spinner
                    && update.prefix == "Seeding database"
                    && update.finished)
        );

        let mut cli = elp::cli::Fake::default();
        let report = Report::for_command(&mut cli, Format::Human);
        let mut startup = StartupProgress::default();
        startup.read(dir.path(), &report).unwrap();
        assert!(startup.progress.0.is_empty());
        assert!(startup.pending.is_empty());
    }

    #[test]
    fn startup_progress_buffers_partial_records_and_does_not_replay() {
        let dir = tempfile::tempdir().unwrap();
        let mut writer = fs::File::create(dir.path().join(STARTUP_PROGRESS_FILE)).unwrap();
        let mut update = progress_message(3, ProgressKind::Spinner, "Loading build info");
        update.message = "föo".to_owned();
        update.elapsed_millis = 49_000;
        let response = DaemonResponse::<()>::Progress {
            progress: update.clone(),
        };
        let line = format!("{}\n", serde_json::to_string(&response).unwrap());
        let split = line.find('ö').unwrap() + 1;
        writer.write_all(&line.as_bytes()[..split]).unwrap();
        writer.flush().unwrap();
        let mut cli = elp::cli::Fake::default();
        let report = Report::for_command(&mut cli, Format::Json);
        let mut startup = StartupProgress::default();
        startup.read(dir.path(), &report).unwrap();
        assert!(startup.progress.0.is_empty());
        writer.write_all(&line.as_bytes()[split..]).unwrap();
        writer.flush().unwrap();
        startup.read(dir.path(), &report).unwrap();
        let pb = startup.progress.0[&3].clone();
        assert_eq_expected!("Loading build info", pb.prefix());
        assert_eq_expected!("föo", pb.message());
        assert!(pb.elapsed() >= Duration::from_secs(49));
        assert!(startup.pending.is_empty());

        update.finished = true;
        writeln!(
            writer,
            "{}",
            serde_json::to_string(&DaemonResponse::<()>::Progress { progress: update }).unwrap()
        )
        .unwrap();
        writer.flush().unwrap();
        startup.read(dir.path(), &report).unwrap();
        assert!(pb.is_finished());
        assert!(startup.progress.0.is_empty());
        startup.read(dir.path(), &report).unwrap();
        assert!(startup.progress.0.is_empty());
    }

    #[test]
    fn startup_progress_follows_a_recreated_daemon_directory() {
        let dir = tempfile::tempdir().unwrap();
        let daemon_dir = dir.path().join("daemon");
        let write_progress = |prefix: &str| {
            fs::create_dir_all(&daemon_dir).unwrap();
            let response = DaemonResponse::<()>::Progress {
                progress: progress_message(1, ProgressKind::Spinner, prefix),
            };
            fs::write(
                daemon_dir.join(STARTUP_PROGRESS_FILE),
                format!("{}\n", serde_json::to_string(&response).unwrap()),
            )
            .unwrap();
        };
        write_progress("Stale daemon");
        let mut cli = elp::cli::Fake::default();
        let report = Report::for_command(&mut cli, Format::Json);
        let mut startup = StartupProgress::default();
        startup.read(&daemon_dir, &report).unwrap();
        assert_eq_expected!("Stale daemon", startup.progress.0[&1].prefix());

        fs::remove_dir_all(&daemon_dir).unwrap();
        write_progress("New daemon");
        startup.read(&daemon_dir, &report).unwrap();
        assert_eq_expected!(
            "New daemon",
            startup.progress.0[&1].prefix(),
            "the reader should reopen the file the new daemon created"
        );
    }

    #[test]
    fn startup_progress_ignores_file_left_before_spawn() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join(STARTUP_PROGRESS_FILE);
        let write_progress = |prefix| {
            let response = DaemonResponse::<()>::Progress {
                progress: progress_message(1, ProgressKind::Spinner, prefix),
            };
            fs::write(
                &path,
                format!("{}\n", serde_json::to_string(&response).unwrap()),
            )
            .unwrap();
        };
        write_progress("Dead daemon");
        let mut cli = elp::cli::Fake::default();
        let report = Report::for_command(&mut cli, Format::Json);
        let mut startup = StartupProgress::before_spawn(dir.path()).unwrap();

        startup.read(dir.path(), &report).unwrap();
        assert!(startup.progress.0.is_empty());

        fs::remove_file(&path).unwrap();
        write_progress("Replacement daemon");
        startup.read(dir.path(), &report).unwrap();
        assert_eq_expected!("Replacement daemon", startup.progress.0[&1].prefix());
    }

    #[test]
    fn startup_progress_skips_malformed_records_and_continues() {
        for malformed in ["{not JSON}\n", "{\"type\":\"progress\"}\n"] {
            let dir = tempfile::tempdir().unwrap();
            let mut writer = fs::File::create(dir.path().join(STARTUP_PROGRESS_FILE)).unwrap();
            let mut before = progress_message(1, ProgressKind::Spinner, "Loading build info");
            before.message = "before".to_owned();
            let mut after = progress_message(2, ProgressKind::Simple, "Loading applications");
            after.message = "after".to_owned();
            after.len = 10;
            after.pos = 3;
            writeln!(
                writer,
                "{}",
                serde_json::to_string(&DaemonResponse::<()>::Progress { progress: before })
                    .unwrap()
            )
            .unwrap();
            writer.write_all(malformed.as_bytes()).unwrap();
            writeln!(
                writer,
                "{}",
                serde_json::to_string(&DaemonResponse::<()>::Progress { progress: after }).unwrap()
            )
            .unwrap();
            writer.flush().unwrap();

            let mut cli = elp::cli::Fake::default();
            {
                let report = Report::for_command(&mut cli, Format::Json);
                let mut startup = StartupProgress::default();
                startup
                    .read(dir.path(), &report)
                    .expect("malformed progress must not abort startup replay");
                assert_eq_expected!(2, startup.progress.0.len());
                assert_eq_expected!("before", startup.progress.0[&1].message());
                assert_eq_expected!("after", startup.progress.0[&2].message());
                assert_eq_expected!(Some(10), startup.progress.0[&2].length());
                assert_eq_expected!(3, startup.progress.0[&2].position());
                assert!(startup.pending.is_empty());
                startup.read(dir.path(), &report).unwrap();
                assert_eq_expected!(2, startup.progress.0.len());
            }
            let (stdout, stderr) = cli.to_strings();
            assert_eq_expected!("", stdout.as_str());
            assert_eq_expected!("", stderr.as_str());
        }
    }

    #[test]
    fn completed_transport_failure_does_not_retry_as_unavailable() {
        let expected = CommandDurations {
            load_duration_ms: 100,
            operation_duration_ms: 20,
        };
        let error = completed_output_error(
            daemon_connection_error(anyhow::anyhow!("connection closed"), false),
            DaemonExecutionMode::Cold,
            &DaemonOperationTiming::Complete(expected),
        );
        assert!(
            !is_daemon_unavailable(&error),
            "a completed operation must not be re-executed by fallback"
        );
        assert_eq_expected!(Some(expected), durations_from_error(&error));
    }

    #[test]
    fn completed_operation_timings_survive_output_failure() {
        let expected = CommandDurations {
            load_duration_ms: 150,
            operation_duration_ms: 10,
        };
        let timing = DaemonOperationTiming::Complete(expected);
        let error = completed_output_error(
            anyhow::anyhow!("output pipe closed"),
            DaemonExecutionMode::Warm,
            &timing,
        );
        assert_eq_expected!(
            "Could not finish daemon response: output pipe closed",
            format!("{error:#}")
        );
        assert_eq_expected!(Some(expected), durations_from_error(&error));
        assert_eq_expected!(
            Some(DaemonExecutionMode::Warm),
            execution_mode_from_error(&error)
        );
        assert!(!is_daemon_unavailable(&error));
    }

    #[test]
    fn daemon_timing_uses_server_operation_duration() {
        let timer = CommandTimer::new();
        let mut timing = DaemonOperationTiming::default();
        assert!(timing.durations().is_none());
        timing.started(&timer);
        assert!(timing.durations().is_none());
        timing.finished(17).expect("operation should finish");
        assert_eq_expected!(17, timing.durations().unwrap().operation_duration_ms);
    }

    #[test]
    fn daemon_timing_rejects_an_unstarted_operation() {
        let mut timing = DaemonOperationTiming::default();
        assert!(timing.finished(0).is_err());
        assert!(timing.durations().is_none());
    }

    #[test]
    fn timed_daemon_operation_reports_phases_even_on_error() {
        let (result, stdout, _) = capture_daemon_output(|cli| {
            let result: Result<()> = run_timed_daemon_operation(cli, |_| {
                bail!("operation failed");
            });
            result
        });
        assert!(result.is_err());
        let responses: Vec<DaemonResponse<()>> = stdout
            .lines()
            .map(|line| serde_json::from_str(line).expect("structured timing response"))
            .collect();
        assert_eq_expected!(2, responses.len());
        assert!(matches!(responses[0], DaemonResponse::OperationStarted));
        assert!(matches!(
            responses[1],
            DaemonResponse::OperationFinished { .. }
        ));
    }

    #[test]
    fn timed_daemon_operation_preserves_progress_on_success_and_error() {
        for fail in [false, true] {
            let (server, client) = UnixStream::pair().unwrap();
            client
                .set_read_timeout(Some(Duration::from_secs(5)))
                .unwrap();
            let mut cli = DaemonCli::client(server);
            let result = run_timed_daemon_operation(&mut cli, |cli| {
                let pb = cli.progress(2, "EqWAlizing");
                pb.set_message("foo, bar");
                pb.set_position(1);
                pb.force_draw();
                pb.finish();
                if fail {
                    bail!("operation failed");
                }
                Ok(())
            });
            assert_eq_expected!(fail, result.is_err());
            drop(cli);

            let responses: Vec<DaemonResponse<()>> = BufReader::new(client)
                .lines()
                .map(|line| serde_json::from_str(&line.unwrap()).unwrap())
                .collect();
            assert!(matches!(
                responses.first(),
                Some(DaemonResponse::OperationStarted)
            ));
            assert!(matches!(
                responses.last(),
                Some(DaemonResponse::OperationFinished { .. })
            ));
            assert!(responses.iter().any(|response| {
                matches!(response, DaemonResponse::Progress { progress }
                    if progress.prefix == "EqWAlizing"
                        && progress.message == "foo, bar"
                        && progress.len == 2
                        && progress.pos == 2
                        && progress.finished)
            }));
        }
    }

    #[test]
    fn connection_errors_are_unavailable_only_before_diagnostic_output() {
        let before_output = daemon_connection_error(anyhow::anyhow!("closed"), false);
        let after_output = daemon_connection_error(anyhow::anyhow!("closed"), true);

        assert!(is_daemon_unavailable(&before_output));
        assert!(!is_daemon_unavailable(&after_output));
    }

    #[test]
    fn typed_lint_request_has_lint_subcommand() {
        let request = DaemonRequest::Lint(Box::default());

        assert_eq_expected!("lint", request.subcommand());
    }

    // -- Daemon request serialization --

    #[test]
    fn daemon_request_roundtrip_preserves_eqwalize_all_fields() {
        let args = EqwalizeAll {
            project: PathBuf::from("/tmp/project"),
            profile: "prod".to_string(),
            format: Format::Json,
            rebar: true,
            connect: true,
            no_connect: false,
            include_generated: false,
            bail_on_error: true,
            stats: false,
            list_modules: true,
        };
        let line = encode_daemon_request(DaemonRequest::Eqwalize(Box::new(EqwalizeRequest::from(
            &args,
        ))))
        .expect("request should serialize");
        let json = line
            .strip_prefix("request ")
            .expect("request should have the wire prefix");
        let expected = serde_json::json!({
            "command": "eqwalize",
            "args": {
                "bail_on_error": true,
                "selection": {
                    "kind": "all",
                    "include_generated": false,
                    "stats": false,
                    "list_modules": true
                }
            }
        });
        let actual_json: serde_json::Value =
            serde_json::from_str(json).expect("request should be JSON");
        assert_eq_expected!(expected, actual_json);

        let request = decode_daemon_request(json).expect("request should deserialize");
        let DaemonRequest::Eqwalize(_) = request else {
            panic!("expected an eqwalize request");
        };
    }

    #[test]
    fn eqwalize_daemon_incompatibility_requires_standalone_output() {
        assert!(eqwalize_daemon_incompatibility(false, false).is_none());

        let include_generated = eqwalize_daemon_incompatibility(true, false)
            .expect("--include-generated should require standalone output");
        assert!(include_generated.contains("--include-generated"));

        let stats = eqwalize_daemon_incompatibility(false, true)
            .expect("--stats should require standalone output");
        assert!(stats.contains("--stats"));
    }

    #[test]
    fn lint_request_resolves_client_relative_paths() {
        let current_dir = Path::new("/workspace/client");
        let args = Lint {
            file: vec![PathBuf::from("src/foo.erl"), PathBuf::from("/tmp/bar.erl")],
            path: Some(PathBuf::from("src")),
            ..Lint::default()
        };

        let request = lint_request_with_absolute_paths(&args, current_dir);
        let expected_files = vec![
            PathBuf::from("/workspace/client/src/foo.erl"),
            PathBuf::from("/tmp/bar.erl"),
        ];
        assert_eq_expected!(expected_files, request.file);
        let expected_path = Some(PathBuf::from("/workspace/client/src"));
        assert_eq_expected!(expected_path, request.path);
    }

    // -- Daemon response decoding and client output --

    #[test]
    fn daemon_human_output_uses_rendered_and_falls_back_to_typed_diagnostic() {
        let diagnostic = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            1,
            Some(1),
            elp::arc_types::Severity::Error,
            "incompatible_types".to_string(),
            "expected integer".to_string(),
            None,
            None,
        );
        let mut cli = elp::cli::Fake::default();
        {
            let mut report = Report::for_command(&mut cli, Format::Human);
            report
                .write_forwarded_diagnostic(
                    diagnostic,
                    Some(RenderedDiagnostic::new(
                        "human output\n".to_string(),
                        "ansi output\n".to_string(),
                    )),
                )
                .expect("pre-rendered human output should be used");
            report
                .write_error_summary()
                .expect("error summary should be written");
        }
        let (stdout, _) = cli.to_strings();
        assert_eq_expected!("human output\n1 ERROR\n", stdout.as_str());

        let diagnostic = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            1,
            Some(1),
            elp::arc_types::Severity::Warning,
            "incompatible_types".to_string(),
            "expected integer".to_string(),
            None,
            None,
        );
        let expected_output = format!("{diagnostic}NO ERRORS\n");
        let mut cli = elp::cli::Fake::default();
        {
            let mut report = Report::for_command(&mut cli, Format::Human);
            report
                .write_forwarded_diagnostic(diagnostic, None)
                .expect("unrendered human output should use the typed fallback");
            report
                .write_error_summary()
                .expect("warning summary should be written");
        }
        let (stdout, _) = cli.to_strings();
        assert_eq_expected!(expected_output, stdout);
    }

    #[test]
    fn daemon_json_output_writes_the_typed_diagnostic() {
        let expected = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            1,
            Some(1),
            elp::arc_types::Severity::Error,
            "incompatible_types".to_string(),
            "expected integer".to_string(),
            None,
            None,
        );
        let mut cli = elp::cli::Fake::default();
        {
            let mut report = Report::for_command(&mut cli, Format::Json);
            report
                .write_forwarded_diagnostic(
                    expected.clone(),
                    Some(RenderedDiagnostic::new(
                        "human output\n".to_string(),
                        "ansi output\n".to_string(),
                    )),
                )
                .expect("JSON output should be written");
        }
        let (stdout, _) = cli.to_strings();
        let actual: elp::arc_types::Diagnostic =
            serde_json::from_str(stdout.trim()).expect("client output should be a diagnostic");

        assert_eq_expected!(expected, actual);
    }

    #[test]
    fn daemon_github_output_writes_a_workflow_command() {
        let diagnostic = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            1,
            Some(1),
            elp::arc_types::Severity::Error,
            "incompatible_types".to_string(),
            "expected integer".to_string(),
            None,
            None,
        );
        let expected = format!("{}\n", diagnostic.to_github_workflow_command());
        let mut cli = elp::cli::Fake::default();
        {
            let mut report = Report::for_command(&mut cli, Format::Github);
            report
                .write_forwarded_diagnostic(
                    diagnostic,
                    Some(RenderedDiagnostic::new(
                        "human output\n".to_string(),
                        "ansi output\n".to_string(),
                    )),
                )
                .expect("GitHub output should be written");
            report
                .write_error_summary()
                .expect("error summary should be skipped");
        }
        let (stdout, _) = cli.to_strings();

        assert_eq_expected!(expected, stdout);
    }

    #[test]
    fn connection_unavailability_is_sent_and_stops_daemon() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let (should_stop, stdout, _) = capture_daemon_output(|cli| {
            write_connection_unavailable(cli, &anyhow::anyhow!("reload failed"))
                .expect("error response should be written")
        });
        let response: DaemonResponse =
            serde_json::from_str(stdout.trim()).expect("response should be JSON");

        assert!(should_stop);
        let expected = DaemonResponse::<()>::unavailable("reload failed");
        assert_eq_expected!(expected, response);
    }

    // -- DaemonCli info wire message --

    #[test]
    fn daemon_cli_info_writes_info_message() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let (writer_end, reader_end) = UnixStream::pair().unwrap();
        let mut cli = DaemonCli::client(writer_end);
        cli.info("reloading project").unwrap();
        // Drop the cli (and its writer) so the reader sees the line then EOF.
        drop(cli);

        let mut reader = BufReader::new(&reader_end);
        let mut line = String::new();
        reader.read_line(&mut line).unwrap();
        let v: serde_json::Value = serde_json::from_str(line.trim_end()).unwrap();

        let expected_type = Some("info");
        assert_eq_expected!(expected_type, v["type"].as_str());
        let expected_message = Some("reloading project");
        assert_eq_expected!(expected_message, v["message"].as_str());
    }

    // -- format_duration --

    #[test]
    fn format_duration_sub_second() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected = "850ms".to_string();
        assert_eq_expected!(expected, format_duration(Duration::from_millis(850)));
    }

    #[test]
    fn format_duration_seconds() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        // 2340ms = 2.34s
        let expected = "2.34s".to_string();
        assert_eq_expected!(expected, format_duration(Duration::from_millis(2340)));
    }

    #[test]
    fn format_duration_one_second_boundary() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        // Exactly 1s is rendered in seconds, not milliseconds.
        let expected = "1.00s".to_string();
        assert_eq_expected!(expected, format_duration(Duration::from_secs(1)));
    }

    #[test]
    fn format_duration_zero() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected = "0ms".to_string();
        assert_eq_expected!(expected, format_duration(Duration::ZERO));
    }

    #[test]
    fn log_progress_snapshot_preserves_fragments_and_duplicate_updates() {
        let target = LogProgress::new(
            DaemonCli::startup(tempfile::tempfile().unwrap()),
            0,
            "Loading",
            ProgressKind::Spinner,
        );
        target.write_str("λ").unwrap();
        target.write_line(" project   ").unwrap();
        let (progress, lines) = target.drain();
        let progress = progress.expect("startup progress should be forwarded");
        assert_eq_expected!("λ project", progress.message.as_str());
        assert_eq_expected!(vec!["Loading λ project".to_string()], lines);

        target.write_str("λ project   ").unwrap();
        let (repeat, lines) = target.drain();
        assert_eq_expected!(Some(progress), repeat);
        assert_eq_expected!(Vec::<String>::new(), lines);

        target.write_line("next").unwrap();
        target.write_str("step   ").unwrap();
        let (multiline, lines) = target.drain();
        let multiline = multiline.unwrap();
        assert_eq_expected!("next\nstep", multiline.message.as_str());
        assert_eq_expected!(vec!["Loading next".to_string(), "step".to_string()], lines);

        let (empty, _) = target.drain();
        let empty = empty.unwrap();
        assert_eq_expected!("", empty.message.as_str());
    }

    #[test]
    fn log_progress_snapshot_preserves_count_style() {
        for kind in [ProgressKind::Bar, ProgressKind::Simple] {
            let target = LogProgress::new(
                DaemonCli::startup(tempfile::tempfile().unwrap()),
                3,
                "Checking",
                kind,
            );
            target.write_str("module name   ").unwrap();
            let (progress, lines) = target.drain();
            let progress = progress.unwrap();
            assert_eq_expected!("module name", progress.message.as_str());
            assert_eq_expected!(kind, progress.kind);
            assert_eq_expected!(vec!["Checking 0/3".to_string()], lines);
        }
    }

    #[test]
    fn log_only_progress_snapshot_keeps_rendered_lines() {
        let target = LogProgress::new(DaemonCli::log(), 0, "Loading", ProgressKind::Spinner);
        target.write_line("Loading project   ").unwrap();
        target.write_str(" next phase ").unwrap();
        let (progress, lines) = target.drain();
        assert_eq_expected!(None, progress);
        assert_eq_expected!(
            vec!["Loading project".to_string(), "next phase".to_string()],
            lines
        );
        let (progress, lines) = target.drain();
        assert_eq_expected!(None, progress);
        assert_eq_expected!(Vec::<String>::new(), lines);
    }

    // -- LogProgress line extraction --

    #[test]
    fn log_progress_distinct_lines_filters_and_dedupes() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let mut last = None;

        // Trailing filler spaces (indicatif pads to terminal width) are trimmed.
        let expected_first = vec!["Loading applications".to_string()];
        assert_eq_expected!(
            expected_first,
            LogProgress::distinct_lines("Loading applications      ", &mut last)
        );

        // The same content again (e.g. a position-only redraw) emits nothing.
        let expected_repeat: Vec<String> = vec![];
        assert_eq_expected!(
            expected_repeat,
            LogProgress::distinct_lines("Loading applications      ", &mut last)
        );

        // Empty / whitespace-only draws are skipped.
        let expected_blank: Vec<String> = vec![];
        assert_eq_expected!(
            expected_blank,
            LogProgress::distinct_lines("   \n   ", &mut last)
        );

        // A new, distinct message is emitted.
        let expected_next = vec!["Seeding database".to_string()];
        assert_eq_expected!(
            expected_next,
            LogProgress::distinct_lines("Seeding database   ", &mut last)
        );
    }

    // -- effective_idle_timeout --

    #[test]
    fn effective_idle_timeout_uses_default_when_unset() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected = Some(Duration::from_secs(DEFAULT_IDLE_TIMEOUT_SECS));
        assert_eq_expected!(expected, effective_idle_timeout(None));
    }

    #[test]
    fn effective_idle_timeout_honours_config() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected = Some(Duration::from_secs(60));
        assert_eq_expected!(expected, effective_idle_timeout(Some(60)));
    }

    #[test]
    fn effective_idle_timeout_zero_means_never() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected: Option<Duration> = None;
        assert_eq_expected!(expected, effective_idle_timeout(Some(0)));
    }

    // -- effective_startup_timeout --

    #[test]
    fn effective_startup_timeout_uses_default_when_unset() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected = Some(Duration::from_secs(DEFAULT_STARTUP_TIMEOUT_SECS));
        assert_eq_expected!(expected, effective_startup_timeout(None));
    }

    #[test]
    fn effective_startup_timeout_honours_config() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected = Some(Duration::from_secs(240));
        assert_eq_expected!(expected, effective_startup_timeout(Some(240)));
    }

    #[test]
    fn effective_startup_timeout_zero_means_wait_forever() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let expected: Option<Duration> = None;
        assert_eq_expected!(expected, effective_startup_timeout(Some(0)));
    }

    // -- Lint payload + validation --

    /// Locks down the wire JSON shape AND verifies both encode and decode
    /// directions. If a new field is added to `Lint`, this snapshot will
    /// fail and force an intentional update (run with `UPDATE_EXPECT=1`),
    /// which surfaces the wire-format change at review time.
    #[test]
    fn lint_payload_round_trips_json() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;
        use expect_test::expect;

        let original = Lint {
            project: PathBuf::from("/some/project"),
            modules: vec!["my_mod".to_string()],
            app: Some("my_app".to_string()),
            file: vec!["a.erl".into(), "b.erl".into()],
            path: Some(PathBuf::from("/some/path")),
            rebar: true,
            profile: "prod".to_string(),
            connect: true,
            include_generated: true,
            print_diags: false,
            format: Format::Json,
            include_erlc_diagnostics: true,
            include_eqwalizer_diagnostics: true,
            include_suppressed: true,
            use_cli_severity: true,
            severity: Some(Severity::Warning),
            diagnostic_ignore: vec!["W0001".to_string()],
            diagnostic_filter: vec!["W0010".to_string()],
            experimental_diags: true,
            arc_patch: true,
            ignore_app: vec!["dep_a".to_string(), "dep_b".to_string()],
            ..Lint::default()
        };

        // struct -> JSON (pretty-printed for readable snapshot)
        let expected_json = serde_json::to_string_pretty(&original).unwrap();
        expect![[r#"
            {
              "project": "/some/project",
              "modules": [
                "my_mod"
              ],
              "app": "my_app",
              "file": [
                "a.erl",
                "b.erl"
              ],
              "path": "/some/path",
              "ignore_app": [
                "dep_a",
                "dep_b"
              ],
              "rebar": true,
              "profile": "prod",
              "connect": true,
              "no_connect": false,
              "include_generated": true,
              "include_tests": false,
              "print_diags": false,
              "format": "json",
              "include_erlc_diagnostics": true,
              "include_ct_diagnostics": false,
              "include_eqwalizer_diagnostics": true,
              "include_suppressed": true,
              "use_cli_severity": true,
              "severity": "warning",
              "diagnostic_ignore": [
                "W0001"
              ],
              "diagnostic_filter": [
                "W0010"
              ],
              "experimental_diags": true,
              "read_config": false,
              "config_file": null,
              "apply_fix": false,
              "ignore_fix_only": false,
              "fixme_fix_only": false,
              "fix_id": null,
              "to": null,
              "recursive": false,
              "with_check": false,
              "check_eqwalize_all": false,
              "one_shot": false,
              "arc_patch": true,
              "report_system_stats": false,
              "no_stream": false
            }"#]]
        .assert_eq(&expected_json);

        // JSON -> struct -> JSON (other direction; same JSON must come back)
        let parsed: Lint = serde_json::from_str(&expected_json).unwrap();
        let reserialized = serde_json::to_string_pretty(&parsed).unwrap();
        assert_eq_expected!(expected_json, reserialized);
    }

    #[test]
    fn lint_payload_round_trips_multiple_modules() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let original = Lint {
            modules: vec!["first".to_string(), "second".to_string()],
            ..Lint::default()
        };

        let json = serde_json::to_string(&original).expect("lint payload should serialize");
        let parsed: Lint = serde_json::from_str(&json).expect("lint payload should deserialize");

        let expected = vec!["first".to_string(), "second".to_string()];
        assert_eq_expected!(expected, parsed.modules);
    }

    #[test]
    fn lint_payload_tolerates_unknown_fields() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        // Forward compatibility: an older daemon receiving a newer client's
        // payload should ignore fields it doesn't recognise rather than error.
        let json = r#"{"project":"/p","profile":"test","__future_field__":42}"#;
        let parsed: Lint = serde_json::from_str(json).unwrap();
        let expected_project = PathBuf::from("/p");
        assert_eq_expected!(expected_project, parsed.project);
        let expected_profile = "test";
        assert_eq_expected!(expected_profile, parsed.profile);
    }

    #[test]
    fn validate_lint_for_daemon_accepts_safe_args() {
        let args = Lint {
            project: PathBuf::from("."),
            modules: vec!["foo".to_string()],
            connect: true,
            // print_diags=true matches the clap default for `--no-diags`
            // (absent ⇒ true). Lint::default() leaves it at bool::default()=false.
            print_diags: true,
            ..Lint::default()
        };
        assert!(validate_lint_for_daemon(&args).is_ok());
    }

    fn assert_rejects_with_flag(flag: &str, args: Lint) {
        let err = match validate_lint_for_daemon(&args) {
            Ok(()) => panic!("expected {flag} to be rejected with --connect"),
            Err(e) => e,
        };
        let msg = err.to_string();
        assert!(
            msg.contains(flag),
            "error message for {flag} should mention the flag name; got: {msg}"
        );
    }

    #[test]
    fn validate_lint_for_daemon_rejects_read_config() {
        assert_rejects_with_flag(
            "--read-config",
            Lint {
                connect: true,
                read_config: true,
                ..Lint::default()
            },
        );
    }

    #[test]
    fn validate_lint_for_daemon_rejects_config_file() {
        assert_rejects_with_flag(
            "--config-file",
            Lint {
                connect: true,
                config_file: Some("x.toml".into()),
                ..Lint::default()
            },
        );
    }

    #[test]
    fn validate_lint_for_daemon_rejects_to() {
        assert_rejects_with_flag(
            "--to",
            Lint {
                connect: true,
                to: Some(PathBuf::from("/tmp/out")),
                ..Lint::default()
            },
        );
    }

    #[test]
    fn validate_lint_for_daemon_rejects_report_system_stats() {
        assert_rejects_with_flag(
            "--report-system-stats",
            Lint {
                connect: true,
                report_system_stats: true,
                ..Lint::default()
            },
        );
    }

    #[test]
    fn validate_lint_for_daemon_rejects_apply_fix() {
        assert_rejects_with_flag(
            "--apply-fix",
            Lint {
                connect: true,
                apply_fix: true,
                ..Lint::default()
            },
        );
    }

    #[test]
    fn validate_lint_for_daemon_rejects_no_diags() {
        // `print_diags = false` corresponds to passing `--no-diags`.
        assert_rejects_with_flag(
            "--no-diags",
            Lint {
                connect: true,
                print_diags: false,
                ..Lint::default()
            },
        );
    }

    #[test]
    fn lint_daemon_incompatibility_none_for_safe_args() {
        let args = Lint {
            project: PathBuf::from("."),
            modules: vec!["foo".to_string()],
            connect: true,
            print_diags: true,
            ..Lint::default()
        };
        // Safe args are daemon-compatible, so there is nothing to fall back for.
        assert!(lint_daemon_incompatibility(&args).is_none());
    }

    #[test]
    fn lint_daemon_incompatibility_flags_apply_fix() {
        let args = Lint {
            connect: true,
            apply_fix: true,
            print_diags: true,
            ..Lint::default()
        };
        let reason =
            lint_daemon_incompatibility(&args).expect("--apply-fix should be daemon-incompatible");
        assert!(reason.contains("--apply-fix"), "got: {reason}");
    }

    // -- Diagnostic Display --

    #[test]
    fn diagnostic_display_full() {
        let diag = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            42,
            Some(10),
            elp::arc_types::Severity::Warning,
            "incompatible_types".to_string(),
            "Expected integer(), got atom()".to_string(),
            None,
            None,
        );
        let output = format!("{diag}");
        assert_eq!(
            output,
            "warning: src/foo.erl:42:10 [incompatible_types]\n  Expected integer(), got atom()\n"
        );
    }

    #[test]
    fn diagnostic_display_no_char_column() {
        let diag = elp::arc_types::Diagnostic::new(
            Path::new("src/bar.erl"),
            7,
            None,
            elp::arc_types::Severity::Error,
            "syntax_error".to_string(),
            "Unexpected token".to_string(),
            None,
            None,
        );
        let output = format!("{diag}");
        assert_eq!(
            output,
            "error: src/bar.erl:7 [syntax_error]\n  Unexpected token\n"
        );
    }

    #[test]
    fn diagnostic_roundtrip_display() {
        let diag = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            42,
            Some(10),
            elp::arc_types::Severity::Warning,
            "incompatible_types".to_string(),
            "Expected integer(), got atom()".to_string(),
            None,
            None,
        );
        let json = serde_json::to_string(&diag).unwrap();
        let parsed: elp::arc_types::Diagnostic = serde_json::from_str(&json).unwrap();
        assert_eq!(format!("{diag}"), format!("{parsed}"));
    }

    #[test]
    fn diagnostic_display_with_end_position() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

        let diag = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            42,
            Some(10),
            elp::arc_types::Severity::Warning,
            "incompatible_types".to_string(),
            "Expected integer(), got atom()".to_string(),
            None,
            None,
        )
        .with_end_position(43, 6);
        assert_eq_expected!(
            "warning: src/foo.erl:42:10-43:6 [incompatible_types]\n  Expected integer(), got atom()\n",
            format!("{diag}")
        );
    }

    #[test]
    fn diagnostic_roundtrip_display_with_end_position() {
        let diag = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            42,
            Some(10),
            elp::arc_types::Severity::Warning,
            "incompatible_types".to_string(),
            "Expected integer(), got atom()".to_string(),
            None,
            None,
        )
        .with_end_position(43, 6);
        let json = serde_json::to_string(&diag).unwrap();
        let parsed: elp::arc_types::Diagnostic = serde_json::from_str(&json).unwrap();
        assert_eq!(format!("{diag}"), format!("{parsed}"));
    }

    #[test]
    fn diagnostic_display_eqwalizer_format() {
        let desc = "```lang=error,counterexample\n`'error'`.\nExpression has type: 'error'\nContext expected type: 'ok'\n```\n\n> [docs on `incompatible_types`](https://fb.me/eqwalizer_errors#incompatible_types)";
        let diag = elp::arc_types::Diagnostic::new(
            Path::new("src/foo.erl"),
            42,
            Some(10),
            elp::arc_types::Severity::Error,
            "eqWAlizer: incompatible_types".to_string(),
            desc.to_string(),
            None,
            None,
        );
        let output = format!("{diag}");
        assert_eq!(
            output,
            "error: src/foo.erl:42:10 [eqWAlizer: incompatible_types]\n  `'error'`.\n  Expression has type: 'error'\n  Context expected type: 'ok'\n"
        );
    }

    #[test]
    fn only_error_diagnostics_increment_the_human_summary() {
        let diagnostic = |severity, name: &str| {
            elp::arc_types::Diagnostic::new(
                Path::new("src/foo.erl"),
                1,
                Some(1),
                severity,
                name.to_string(),
                name.to_string(),
                None,
                None,
            )
        };
        let warning = diagnostic(elp::arc_types::Severity::Warning, "W0001");
        let error = diagnostic(elp::arc_types::Severity::Error, "E0001");
        let mut cli = elp::cli::Fake::default();
        {
            let mut report = Report::for_command(&mut cli, Format::Human);
            report
                .write_forwarded_diagnostic(warning, None)
                .expect("warning should be written");
            report
                .write_forwarded_diagnostic(error, None)
                .expect("error should be written");
            report
                .write_error_summary()
                .expect("summary should be written");
        }

        let (stdout, _) = cli.to_strings();
        assert!(
            stdout.ends_with("1 ERROR\n"),
            "only the error should be counted: {stdout}"
        );
    }

    // -- wait_for_daemon --

    fn test_endpoint(dir: &Path) -> DaemonEndpoint {
        DaemonEndpoint {
            dir: dir.to_path_buf(),
            sock: dir.join("daemon.sock"),
            startup_timeout: Some(Duration::from_secs(60)),
        }
    }

    /// Spawn `sh -c <script>` like `start_daemon` spawns a daemon, one script
    /// per spawn.
    fn spawn_scripts<'a>(scripts: &'a [&str]) -> impl FnMut() -> io::Result<Child> + 'a {
        let mut scripts = scripts.iter();
        move || {
            let script = scripts.next().expect("no more daemons should be spawned");
            process::Command::new("sh")
                .args(["-c", script])
                .stdin(Stdio::null())
                .stdout(Stdio::null())
                .stderr(Stdio::piped())
                .spawn()
        }
    }

    fn wait_for_test_daemon(dir: &Path, scripts: &[&str]) -> anyhow::Error {
        let start = Instant::now();
        let error = wait_for_daemon(
            &test_endpoint(dir),
            spawn_scripts(scripts),
            &mut elp::cli::Fake::default(),
        )
        .expect_err("no daemon ever listens on the socket");
        assert!(
            start.elapsed() < Duration::from_secs(30),
            "the exit should be noticed long before the 60s startup timeout"
        );
        error
    }

    #[test]
    fn wait_for_daemon_reports_exit_before_daemonizing() {
        let dir = tempfile::tempdir().expect("tempdir should be creatable");

        let error = wait_for_test_daemon(dir.path(), &["echo 'watchman not found' >&2; exit 101"]);
        assert_eq_expected!(
            "Daemon exited during startup: watchman not found",
            error.to_string()
        );
    }

    #[test]
    fn wait_for_daemon_reports_exit_after_daemonizing() {
        let dir = tempfile::tempdir().expect("tempdir should be creatable");
        // Like `--daemonize`, the spawned process succeeds; the "daemon" then
        // fails, releasing the daemon lock.
        let error = wait_for_test_daemon(dir.path(), &["exit 0"]);
        assert_eq_expected!("Daemon exited during startup", error.to_string());
    }

    #[test]
    fn wait_for_daemon_connects_to_the_daemon_that_won() {
        let dir = tempfile::tempdir().expect("tempdir should be creatable");
        let endpoint = test_endpoint(dir.path());
        let _winner_lock = try_lock_daemon(&endpoint.dir)
            .expect("lock should be openable")
            .expect("lock should be free");
        let sock = endpoint.sock.clone();
        // The other daemon only listens after this client's daemon lost.
        let winner = thread::spawn(move || {
            thread::sleep(Duration::from_millis(500));
            UnixListener::bind(sock).expect("socket should be bindable")
        });

        let lost = format!("exit {DAEMON_ALREADY_RUNNING_EXIT_CODE}");
        wait_for_daemon(
            &endpoint,
            spawn_scripts(&[&lost]),
            &mut elp::cli::Fake::default(),
        )
        .expect("the client should connect to the daemon that won");
        drop(winner.join().expect("winner thread should not panic"));
    }

    #[test]
    fn wait_for_daemon_spawns_again_when_the_daemon_that_won_exits() {
        let dir = tempfile::tempdir().expect("tempdir should be creatable");
        let daemon_dir = dir.path().join("daemon");
        // The daemon that won was shutting down: nobody holds the lock.
        let lost = format!("exit {DAEMON_ALREADY_RUNNING_EXIT_CODE}");

        let error = wait_for_test_daemon(
            &daemon_dir,
            &[&lost, "echo 'watchman not found' >&2; exit 101"],
        );
        assert_eq_expected!(
            "Daemon exited during startup: watchman not found",
            error.to_string()
        );
    }

    #[test]
    fn losing_daemon_leaves_the_owners_directory_alone() {
        let tmp = tempfile::tempdir().expect("tempdir should be creatable");
        let dir = tmp.path().join("daemon");
        let owner = DaemonGuard::try_claim(&dir)
            .expect("claim should succeed")
            .expect("the first claim should win");
        let sock = dir.join("daemon.sock");
        fs::write(&sock, "").expect("socket placeholder should be writable");

        assert!(
            DaemonGuard::try_claim(&dir)
                .expect("claim should succeed")
                .is_none(),
            "a second claim should lose while the first is held"
        );
        assert!(
            sock.exists(),
            "the losing claim must not touch the owner's files"
        );

        drop(owner);
        assert!(!dir.exists(), "the owner removes its directory on exit");
        assert!(
            DaemonGuard::try_claim(&dir)
                .expect("claim should succeed")
                .is_some(),
            "a claim should win once the owner is gone"
        );
    }

    #[test]
    fn request_stop_waits_for_the_daemons_reply() {
        let (client, daemon) = UnixStream::pair().expect("socket pair should open");
        let daemon = thread::spawn(move || {
            let mut line = String::new();
            BufReader::new(&daemon)
                .read_line(&mut line)
                .expect("stop request should arrive");
            // Reply only after a client that does not wait would have hung up.
            thread::sleep(Duration::from_millis(100));
            let reply = DaemonCli::client(daemon).send(&DaemonResponse::<()>::success(None));
            (line, reply)
        });

        assert!(request_stop(&client), "the stop request should be sent");
        drop(client);
        let (line, reply) = daemon.join().expect("daemon thread should not panic");
        assert_eq_expected!("__stop__\n", line);
        assert!(
            reply.is_ok(),
            "the reply should reach the client: {reply:?}"
        );
    }

    // -- Daemon lifecycle integration tests --

    fn watchman_available() -> bool {
        process::Command::new("watchman")
            .arg("version")
            .output()
            .map(|o| o.status.success())
            .unwrap_or(false)
    }

    #[test]
    fn daemon_serves_typed_request_and_stops() {
        if !watchman_available() {
            eprintln!("Skipping: watchman not available");
            return;
        }

        let project = crate::test_utils::project_path("standard");
        let profile = format!("test-daemon-stop-{}", process::id());

        let query_config = BuckQueryConfig::BuildGeneratedCode;
        let startup_options = DaemonStartupOptions::default();

        let profile_bg = profile.clone();
        let project_bg = project.clone();
        let handle = thread::spawn(move || {
            run_daemon_server(
                &DaemonRun {
                    project: project_bg,
                    profile: profile_bg,
                    rebar: false,
                    daemonize: false,
                },
                &query_config,
            )
        });

        // Wait for daemon to become ready using the status command
        let start = Instant::now();
        loop {
            // Fail fast if daemon thread exited (e.g., watchman failure in CI)
            if handle.is_finished() {
                let result = handle.join().expect("Daemon thread panicked");
                match result {
                    Err(e) => {
                        eprintln!("Skipping: daemon failed to start: {e}");
                        return;
                    }
                    Ok(()) => panic!("Daemon exited before becoming ready"),
                }
            }

            let mut cli = elp::cli::Fake::default();
            if show_status(&project, &profile, false, &mut cli).is_ok() {
                let (stdout, _) = cli.to_strings();
                if stdout.contains("Daemon running") {
                    break;
                }
            }
            assert!(
                start.elapsed() < Duration::from_secs(120),
                "Daemon did not become ready"
            );
            thread::sleep(Duration::from_millis(200));
        }

        let mut cli = elp::cli::Fake::default();
        let result = connect_eqwalize(
            &Eqwalize {
                project: project.clone(),
                profile: profile.clone(),
                format: Format::Json,
                rebar: false,
                connect: true,
                no_connect: false,
                bail_on_error: true,
                modules: vec!["app_a".to_string()],
            },
            &startup_options,
            &mut cli,
        );
        assert!(result.is_err(), "app_a should report eqWAlizer errors");
        let (stdout, stderr) = cli.to_strings();
        assert!(
            stdout.contains("incompatible_types"),
            "typed request should stream diagnostics: {stdout}"
        );
        assert!(
            stderr.contains("Eqwalizer errors found"),
            "--bail-on-error should reach the daemon: {stderr}"
        );

        let mut cli = elp::cli::Fake::default();
        let result = connect_lint(
            &Lint {
                project: project.clone(),
                modules: vec!["app_a".to_string()],
                profile: profile.clone(),
                connect: true,
                print_diags: true,
                diagnostic_filter: vec!["W0010".to_string()],
                ..Lint::default()
            },
            &startup_options,
            &mut cli,
        );
        assert!(
            result.is_ok(),
            "warning-only lint should succeed: {result:?}"
        );
        let (stdout, stderr) = cli.to_strings();
        assert!(stdout.contains("NO ERRORS"), "got: {stdout}");
        assert!(stderr.is_empty(), "got: {stderr}");

        // Stop the daemon using the stop command
        let mut cli = elp::cli::Fake::default();
        stop_all_daemons(&mut cli).unwrap();
        let (stdout, _) = cli.to_strings();
        assert!(
            stdout.contains("Stopped"),
            "Expected stop confirmation: {stdout}"
        );

        // Daemon thread should exit cleanly
        let result = handle.join().expect("Daemon thread panicked");
        assert!(result.is_ok(), "Daemon returned error: {result:?}");
    }
}

#[cfg(test)]
mod transport_tests {
    use std::io::ErrorKind;
    use std::io::Seek;
    use std::sync::Barrier;
    use std::sync::mpsc;

    use elp::arc_types;
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;
    use serde::Serializer;
    use serde::ser::SerializeStruct;

    use super::*;
    use crate::daemon_protocol::RenderedDiagnostic;

    const TIMEOUT: Duration = Duration::from_secs(5);

    fn socket_pair() -> (DaemonCli, BufReader<UnixStream>) {
        let (stream, peer) = UnixStream::pair().expect("socket pair should open");
        stream
            .set_write_timeout(Some(TIMEOUT))
            .expect("write timeout should be set");
        peer.set_read_timeout(Some(TIMEOUT))
            .expect("read timeout should be set");
        (DaemonCli::client(stream), BufReader::new(peer))
    }

    fn read_response<T: DeserializeOwned>(reader: &mut impl BufRead) -> Option<DaemonResponse<T>> {
        let mut line = String::new();
        if reader.read_line(&mut line).expect("response should arrive") == 0 {
            return None;
        }
        assert!(
            line.ends_with('\n'),
            "each response must end with a newline"
        );
        assert!(line != "\n", "responses must not include blank records");
        Some(serde_json::from_str(&line).expect("each record should decode as a response"))
    }

    fn read_responses<T: DeserializeOwned>(mut reader: impl BufRead) -> Vec<DaemonResponse<T>> {
        std::iter::from_fn(|| read_response(&mut reader)).collect()
    }

    fn diagnostic(message: String) -> DaemonResponse {
        DaemonResponse::diagnostic(
            arc_types::Diagnostic::new(
                Path::new("src/example.erl"),
                3,
                Some(7),
                arc_types::Severity::Error,
                "incompatible_types".to_owned(),
                message.clone(),
                None,
                None,
            ),
            Some(RenderedDiagnostic::new(
                format!("{message}\n"),
                format!("\u{1b}[31m{message}\u{1b}[0m\n"),
            )),
        )
    }

    fn progress(pos: u64, len: u64, message: String) -> DaemonResponse {
        DaemonResponse::Progress {
            progress: ProgressMessage {
                id: 7,
                kind: ProgressKind::Bar,
                prefix: "Checking".to_owned(),
                message,
                len,
                pos,
                elapsed_millis: pos * 10,
                finished: pos == len,
            },
        }
    }

    #[test]
    fn consecutive_responses_round_trip_small_and_large_payloads() {
        let (sender, reader) = socket_pair();
        let expected = vec![
            DaemonResponse::<()>::info("雪🙂\nnext line\\n\"quoted\""),
            diagnostic("λ雪🙂\nnext line\\n\"quoted\"".repeat(2048)),
            DaemonResponse::success(None),
        ];
        let reader = thread::spawn(move || read_responses::<()>(reader));

        for response in &expected {
            sender.send(response).expect("response should send");
        }
        drop(sender);

        let actual = reader.join().expect("reader should finish");
        assert_eq_expected!(expected, actual);
    }

    #[test]
    fn cloned_producers_preserve_complete_records_and_their_own_order() {
        const COUNT: u64 = 32;
        let (command_sender, reader) = socket_pair();
        let progress_sender = command_sender.clone();
        let payload = "λ雪🙂\nlarge payload\\n".repeat(2048);
        let expected_command: Vec<_> = (1..=COUNT)
            .flat_map(|index| {
                [
                    diagnostic(format!("diagnostic {index}: {payload}")),
                    DaemonResponse::info(format!("info {index}: {payload}")),
                ]
            })
            .collect();
        let expected_progress: Vec<_> = (1..=COUNT)
            .map(|pos| progress(pos, COUNT, format!("progress {pos}: {payload}")))
            .collect();
        let start = Barrier::new(2);

        let actual = thread::scope(|scope| {
            let reader = scope.spawn(move || read_responses::<()>(reader));
            let command = scope.spawn(|| {
                start.wait();
                for response in &expected_command {
                    command_sender
                        .send(response)
                        .expect("command response should send");
                }
                drop(command_sender);
            });
            let progress = scope.spawn(|| {
                start.wait();
                for response in &expected_progress {
                    progress_sender
                        .send(response)
                        .expect("progress response should send");
                }
                drop(progress_sender);
            });

            command.join().expect("command producer should finish");
            progress.join().expect("progress producer should finish");
            reader.join().expect("reader should finish")
        });

        let (actual_progress, actual_command): (Vec<_>, Vec<_>) = actual
            .into_iter()
            .partition(|response| matches!(response, DaemonResponse::Progress { .. }));
        assert_eq_expected!(expected_command, actual_command);
        assert_eq_expected!(expected_progress, actual_progress);
    }

    #[test]
    fn command_completion_arrives_while_progress_producer_is_alive() {
        let (command_sender, mut reader) = socket_pair();
        let progress_sender = command_sender.clone();
        let expected_done = DaemonResponse::<()>::success(None);
        let expected_progress = progress(1, 1, "finished".to_owned());

        let (actual_done, actual_progress) = thread::scope(|scope| {
            let (release, wait_for_completion) = mpsc::channel();
            let progress_response = &expected_progress;
            let progress = scope.spawn(move || {
                wait_for_completion
                    .recv_timeout(TIMEOUT)
                    .expect("command completion should release progress");
                progress_sender
                    .send(progress_response)
                    .expect("progress should send");
                drop(progress_sender);
            });
            let command = scope.spawn(|| {
                command_sender
                    .send(&expected_done)
                    .expect("completion should send");
                drop(command_sender);
            });

            command.join().expect("command producer should finish");
            let actual_done = read_response::<()>(&mut reader).expect("completion should arrive");
            release
                .send(())
                .expect("progress producer should still be alive");
            progress.join().expect("progress producer should finish");
            (actual_done, read_responses::<()>(reader))
        });

        assert_eq_expected!(expected_done, actual_done);
        assert_eq_expected!(vec![expected_progress], actual_progress);
    }

    #[test]
    fn disconnected_socket_returns_an_error() {
        let (sender, peer) = socket_pair();
        drop(peer);

        assert!(
            sender.send(&DaemonResponse::<()>::success(None)).is_err(),
            "sending to a disconnected client should fail"
        );
    }

    #[test]
    fn serialization_failure_emits_nothing_and_does_not_prevent_later_send() {
        struct FailingPayload;

        impl Serialize for FailingPayload {
            fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                let mut fields = serializer.serialize_struct("FailingPayload", 2)?;
                fields.serialize_field("partial", &"must not reach the socket".repeat(1024))?;
                Err(serde::ser::Error::custom(
                    "deliberate serialization failure",
                ))
            }
        }

        let (sender, mut reader) = socket_pair();
        let failed_response = DaemonResponse::success(Some(FailingPayload));
        assert!(
            sender.send(&failed_response).is_err(),
            "serialization should fail"
        );

        reader
            .get_mut()
            .set_nonblocking(true)
            .expect("peer should become nonblocking");
        let error = reader
            .read(&mut [0])
            .expect_err("failed serialization must emit no bytes");
        assert_eq_expected!(ErrorKind::WouldBlock, error.kind());
        reader
            .get_mut()
            .set_nonblocking(false)
            .expect("peer should become blocking");

        let expected = DaemonResponse::success(Some("ready 雪\n".to_owned()));
        sender.send(&expected).expect("later response should send");
        drop(sender);
        let actual = read_responses::<String>(reader);
        assert_eq_expected!(vec![expected], actual);
    }

    #[test]
    fn startup_file_receives_complete_records_without_flush_or_drop() {
        let file = tempfile::tempfile().expect("startup file should open");
        let mut reader = file.try_clone().expect("startup file should be readable");
        let sender = DaemonCli::startup(file);
        let expected = vec![
            progress(0, 1, "loading 雪\n".to_owned()),
            progress(1, 1, "ready".to_owned()),
        ];

        for response in &expected {
            sender.send(response).expect("startup progress should send");
        }
        reader.rewind().expect("startup file should rewind");
        let actual = read_responses::<()>(BufReader::new(reader));
        assert_eq_expected!(expected, actual);
        drop(sender);
    }

    #[test]
    fn log_and_startup_contexts_reject_command_responses() {
        let done = DaemonResponse::<()>::success(None);
        assert!(DaemonCli::log().send(&done).is_err());
        let cli = DaemonCli::startup(tempfile::tempfile().unwrap());
        assert!(cli.send(&done).is_err());
    }
}
