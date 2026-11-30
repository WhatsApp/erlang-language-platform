/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::fmt;
use std::fs;
use std::io;
use std::path::Path;
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::LazyLock;

use anyhow::Result;
use anyhow::anyhow;
use elp_ide::Analysis;
use elp_ide::SourceHost;
use elp_ide::diagnostics::LintConfig;
use elp_ide::elp_ide_db::elp_base_db::FileId;
use elp_syntax::SmolStr;
use fxhash::FxHashSet;
use serde::de::DeserializeOwned;
pub use server::setup::ServerSetup;

pub mod arc_types;
pub mod build;
pub mod cli;
pub mod config;
pub mod convert;
pub mod document;
mod from_proto;
mod handlers;
#[cfg(test)]
mod lifecycle_tests;
pub mod lsp_ext;
mod mem_docs;
pub mod memory_usage;
// @fb-only: mod meta_only;
mod op_queue;
mod project_loader;
pub mod reload;
mod semantic_tokens;
pub mod server;
mod snapshot;
mod task_pool;
mod to_proto;
pub mod watchman;

pub fn from_json<T: DeserializeOwned>(what: &'static str, json: serde_json::Value) -> Result<T> {
    let res = serde_path_to_error::deserialize(&json)
        .map_err(|e| anyhow!("Failed to deserialize {}: {}; {}", what, e, json))?;
    Ok(res)
}

#[derive(Debug)]
struct LspError {
    code: i32,
    message: String,
}

impl LspError {
    fn new(code: i32, message: String) -> LspError {
        LspError { code, message }
    }
}

impl fmt::Display for LspError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "Language Server request failed with {}. ({})",
            self.code, self.message
        )
    }
}

impl std::error::Error for LspError {}

/// Gets ELP version.
///
/// This uses the version as set in the Cargo.toml file
/// as well as either `+local` for locally-build versions
/// or `+build-YEAR-MONTH-DAY` for versions built on CI.
///
/// To check for CI a `CI` env var is inspected.
/// It's possible to override the date with
/// [`SOURCE_DATE_EPOCH`](https://reproducible-builds.org/docs/source-date-epoch/).
/// See the `build.rs` file for more details.
pub fn version() -> String {
    format!("{}+{}", env!("CARGO_PKG_VERSION"), env!("BUILD_ID"))
}

/// Initialize rayon's global thread pool with a stack size large enough for
/// eqwalizer to parse generated modules without stack-overflowing.
///
/// Idempotent — call from any code path that is about to use rayon.
/// We don't init eagerly at process start because (a) several commands
/// (`daemon stop`, `daemon status`, the `--connect` client, `version`)
/// never use rayon, and (b) the daemon's double-fork would orphan the
/// pool's worker threads in the grandchild and deadlock its first
/// `par_iter`. Initializing here, after `daemonize()` and right before the
/// first parallel work, avoids both problems.
pub fn ensure_rayon_pool() {
    /// Default rayon stack is 2 MiB — too small for eqwalizer to parse
    /// generated modules with deeply-nested list literals.
    const THREAD_STACK_SIZE: usize = 10_000_000;
    static INIT: std::sync::Once = std::sync::Once::new();
    INIT.call_once(|| {
        if let Err(err) = rayon::ThreadPoolBuilder::new()
            .stack_size(THREAD_STACK_SIZE)
            .build_global()
        {
            log::warn!("Failed to setup thread pool: {err}");
        }
    });
}

/// Sort items by file text length in descending order (biggest first).
/// Convenience wrapper around `elp_ide::sort_by_size_descending` for
/// callers that have an `&Analysis` and a `FileId` accessor.
pub fn sort_by_file_size_descending<T>(
    analysis: &Analysis,
    items: &mut [T],
    get_file_id: impl Fn(&T) -> FileId,
) {
    elp_ide::sort_by_size_descending(items, |item| {
        analysis
            .file_text(get_file_id(item))
            .map(|t| t.len())
            .unwrap_or(0)
    });
}

/// Some modules use a macro such as `-define(CATCH, catch).`.
/// Our grammar cannot handle it at the moment, so we keep a list of
/// these modules to skip when doing elp parsing for CI.
pub fn otp_file_to_ignore(db: &Analysis, file_id: FileId) -> bool {
    db.module_name(file_id)
        .unwrap()
        .is_some_and(|module_name| otp_module_to_ignore(module_name.as_str()))
}

/// The module-name test behind `otp_file_to_ignore`, for any selected backend.
pub fn otp_module_to_ignore(module_name: &str) -> bool {
    static SET: LazyLock<FxHashSet<SmolStr>> = LazyLock::new(|| {
        [
            "ttb",
            // Not all files in the dependencies compile with ELP,
            // also using unusual macros. Rather than skip
            // checking deps, we list the known bad ones.
            "jsone",
            "jsone_decode",
            "jsone_encode",
            "piqirun_props",
            "yaws_server",
            "yaws_appmod_dav",
            "yaws_runmod_lock",
            "jsonrpc",
            "redbug_dtop",
        ]
        .iter()
        // @fb-only: .chain(meta_only::FILES_TO_IGNORE.iter())
        .map(SmolStr::new)
        .collect()
    });

    SET.contains(module_name)
}

// ---------------------------------------------------------------------

pub const LINT_CONFIG_FILE: &str = ".elp_lint.toml";

/// A `.elp_lint.toml` file that exists but cannot be read or parsed.
#[derive(Debug, thiserror::Error)]
pub enum LintConfigError {
    #[error("unable to read {path:?}: {error}")]
    Read { path: PathBuf, error: io::Error },
    #[error("errors parsing {path:?}: {error}")]
    Parse {
        path: PathBuf,
        error: toml::de::Error,
    },
}

pub fn read_lint_config_file(
    project: &Path,
    config_file: Option<&Path>,
) -> Result<LintConfig, LintConfigError> {
    let path = match config_file {
        Some(path) => path.to_path_buf(),
        None => match project
            .ancestors()
            .map(|dir| dir.join(LINT_CONFIG_FILE))
            .find(|path| path.is_file())
        {
            Some(path) => path,
            None => return Ok(LintConfig::default()),
        },
    };
    let content = fs::read_to_string(&path).map_err(|error| LintConfigError::Read {
        path: path.clone(),
        error,
    })?;
    toml::from_str(&content).map_err(|error| LintConfigError::Parse { path, error })
}

/// Apply dynamic call patterns from a lint config to the database.
/// Call this whenever a lint config is loaded or updated.
pub fn apply_lint_config(analysis_host: &mut impl SourceHost, lint_config: &LintConfig) {
    analysis_host.request_cancellation();

    let patterns = lint_config.dynamic_calls.parse();
    let db = analysis_host.source_database_mut();
    elp_ide::elp_ide_db::elp_base_db::ExtraDynamicCallPatternsInput::set(
        db,
        Arc::new(elp_ide::elp_ide_db::elp_base_db::build_index(patterns)),
    );
}

#[cfg(test)]
mod tests {
    use elp_ide::FunctionMatch;
    use elp_ide::diagnostics::DiagnosticCode;
    use elp_ide::diagnostics::ErlangServiceConfig;
    use elp_ide::diagnostics::Lint;
    use elp_ide::diagnostics::LintsFromConfig;
    use elp_ide::diagnostics::MatchSsr;
    use elp_ide::diagnostics::ReplaceCall;
    use elp_ide::diagnostics::ReplaceCallAction;
    use elp_ide::diagnostics::Replacement;
    use elp_ide::diagnostics::Severity;
    use expect_test::expect;
    use fxhash::FxHashMap;

    use crate::LintConfig;

    #[test]
    fn serde_serialize_lint_config() {
        let lint_config = LintConfig {
            ad_hoc_lints: LintsFromConfig {
                lints: vec![
                    Lint::ReplaceCall(ReplaceCall {
                        matcher: FunctionMatch::mf("mod_a", "func"),
                        action: ReplaceCallAction::Replace(Replacement::UseOk),
                    }),
                    Lint::ReplaceCall(ReplaceCall {
                        matcher: FunctionMatch::m("foo"),
                        action: ReplaceCallAction::Replace(Replacement::ArgsPermutation {
                            perm: vec![1, 2],
                        }),
                    }),
                    Lint::LintMatchSsr(MatchSsr::from_pattern("ssr: _@A = 10.")),
                ],
            },
            linters: FxHashMap::default(),
            erlang_service: ErlangServiceConfig::default(),
            dynamic_calls: Default::default(),
            attribute_order: Default::default(),
            discouraged_type: Default::default(),
        };
        expect![[r#"
            [erlang_service]
            warnings_as_errors = false

            [[ad_hoc_lints.lints]]
            type = "ReplaceCall"

            [ad_hoc_lints.lints.matcher]
            type = "MF"
            module = "mod_a"
            name = "func"

            [ad_hoc_lints.lints.action]
            action = "Replace"
            type = "UseOk"

            [[ad_hoc_lints.lints]]
            type = "ReplaceCall"

            [ad_hoc_lints.lints.matcher]
            type = "M"
            module = "foo"

            [ad_hoc_lints.lints.action]
            action = "Replace"
            type = "ArgsPermutation"
            perm = [1, 2]

            [[ad_hoc_lints.lints]]
            type = "LintMatchSsr"
            ssr_pattern = "ssr: _@A = 10."

            [linters]

            [dynamic_calls]
            patterns = []

            [attribute_order]
            order = []

            [discouraged_type]
            types = []
        "#]]
        .assert_eq(&toml::to_string::<LintConfig>(&lint_config).unwrap());
    }

    #[test]
    fn serde_read_lint_config_linters_overrides() {
        let content = r#"
            [linters.no_garbage_collect]
            severity = "error"
            "#;
        let config = toml::from_str::<LintConfig>(content).unwrap();
        assert_eq!(
            config
                .linters
                .get(&DiagnosticCode::NoGarbageCollect)
                .unwrap()
                .severity,
            Some(Severity::Error)
        );
    }

    #[test]
    fn serde_read_lint_config_include_headers_override() {
        use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;
        let content = r#"
            [linters.unused_macro]
            include_headers = true
            "#;
        let config = toml::from_str::<LintConfig>(content).unwrap();
        assert_eq_expected!(
            Some(true),
            config
                .linters
                .get(&DiagnosticCode::UnusedMacro)
                .unwrap()
                .include_headers
        );
    }
}
