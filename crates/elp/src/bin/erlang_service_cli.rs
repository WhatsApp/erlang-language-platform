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
use std::path::Path;
use std::path::PathBuf;
use std::str;

use anyhow::Context;
use anyhow::Error;
use anyhow::Result;
use clap::ValueHint;
use clap_complete::engine::ArgValueCompleter;
use elp::build;
use elp::build::load;
use elp::build::load::LoadConfig;
use elp::build::types::LoadResult;
use elp::cli::Cli;
use elp::convert;
use elp::otp_file_to_ignore;
use elp::sort_by_file_size_descending;
use elp_eqwalizer::Mode;
use elp_ide::Analysis;
use elp_ide::elp_ide_db::elp_base_db::AbsPath;
use elp_ide::elp_ide_db::elp_base_db::FileId;
use elp_ide::erlang_service::DiagnosticLocation;
use elp_log::telemetry;
use elp_log::timeit;
use elp_project_model::DiscoverConfig;
use elp_project_model::buck::BuckQueryConfig;
use indicatif::ParallelProgressIterator;
use paths::Utf8Path;
use rayon::prelude::*;

use crate::args::module_completer;
use crate::cli_timing::CommandTimer;
use crate::reporting;
use crate::reporting::ParseDiagnostic;
use crate::reporting::add_stat;
use crate::reporting::dump_stats;

#[derive(Clone, Debug, clap::Args)]
pub struct ParseAll {
    /// Path to directory with project, or to a JSON file
    #[arg(long, value_name = "PROJECT", default_value = ".", value_hint = ValueHint::AnyPath)]
    pub project: PathBuf,
    /// Path to a directory where to dump .etf files
    #[arg(long)]
    pub to: PathBuf,
    /// Rebar3 profile to pickup
    #[arg(long = "as", value_name = "PROFILE", default_value = "test")]
    pub profile: String,
    /// Parse a single module from the project, not the entire project
    #[arg(long, value_name = "MODULE", add = ArgValueCompleter::new(module_completer))]
    pub module: Option<String>,
    /// Run with buck
    #[arg(long)]
    pub buck: bool,
    /// Print statistics when done
    #[arg(long)]
    pub stats: bool,
    /// When printing statistics, include the list of modules parsed
    #[arg(long)]
    pub list_modules: bool,
}

pub fn parse_all(args: &ParseAll, cli: &mut dyn Cli, query_config: &BuckQueryConfig) -> Result<()> {
    let timer = CommandTimer::new();
    let start_time = timer.start_time();
    let config = DiscoverConfig::new(!args.buck, &args.profile);
    let mut loaded = load::load_project_at(
        cli,
        &args.project,
        config,
        LoadConfig::new(Mode::Cli, *query_config),
    )?;
    build::compile_deps(&mut loaded, cli)?;
    fs::create_dir_all(&args.to)?;

    telemetry::report_elapsed_time("parse-all operational", start_time);
    #[cfg(buck_build)]
    let operation = timer.start_operation();

    let parse_diagnostics = do_parse_all(cli, &loaded, &args.to, &args.module, args.buck)?;
    if args.stats {
        dump_stats(cli, args.list_modules);
    }

    #[cfg(buck_build)]
    timer.report_done(
        "parse-all done",
        Default::default(),
        Some(operation.finish()),
    );

    if !parse_diagnostics.is_empty() {
        writeln!(
            cli,
            "{}",
            reporting::format_raw_parse_error(&parse_diagnostics)
        )
        .unwrap();
        return Err(Error::msg("Parsing failed with diagnostics."));
    }
    Ok(())
}

pub fn do_parse_all(
    cli: &dyn Cli,
    loaded: &LoadResult,
    to: &Path,
    module: &Option<String>,
    buck: bool,
) -> Result<Vec<ParseDiagnostic>> {
    let analysis = loaded.analysis();
    let module_index = analysis.module_index(loaded.project_input)?;
    let file_cnt = module_index.len_own();
    let _timer = timeit!("parse {} files", file_cnt);

    // Sort biggest modules first to reduce long-tail in parallel processing
    let mut modules: Vec<_> = module_index.iter_own().collect();
    sort_by_file_size_descending(&analysis, &mut modules, |m| m.1);

    let pb = cli.progress(file_cnt as u64, "Parsing modules");
    let mut result = modules
        .into_iter()
        .par_bridge()
        .progress_with(pb)
        .map_with(
            loaded.analysis(),
            move |db, (name, file_id)| -> Result<Vec<ParseDiagnostic>> {
                let empty = Ok(vec![]);
                match module {
                    Some(module) if module != name.as_str() => {
                        return empty;
                    }
                    _ => {}
                }
                if !buck
                    && matches!(db.file_app_type(file_id), Ok(Some(app_type)) if app_type.is_dep())
                {
                    return empty;
                }
                if db.is_otp(file_id).ok() == Some(Some(true)) {
                    return empty;
                }

                do_parse_one(db, Some((name, to)), file_id)
                    .with_context(|| format!("Failed to parse module {}", name.as_str()))
            },
        )
        .try_reduce(Vec::new, |mut acc, diagnostics| {
            acc.extend(diagnostics);
            Ok(acc)
        })?;
    result.sort_by(|f, l| f.relative_path.cmp(&l.relative_path));
    Ok(result)
}

pub fn do_parse_one(
    db: &Analysis,
    to: Option<(&str, &Path)>,
    file_id: FileId,
) -> Result<Vec<ParseDiagnostic>> {
    if let Some((name, _to)) = to {
        add_stat(name.to_string());
    }

    if otp_file_to_ignore(db, file_id) {
        return Ok(vec![]);
    }

    let result = db.module_ast(file_id)?;
    if result.is_ok() {
        if let Some((name, to)) = to {
            let to_path = to.join(format!("{name}.etf"));
            fs::write(to_path, &*result.ast)?;
        }
        Ok(vec![])
    } else {
        let line_index = db.line_index(file_id)?;
        let root_dir = &db.project_root(file_id)?.unwrap();
        let diagnostic = result
            .errors
            .iter()
            .chain(result.warnings.iter())
            .map(|err| {
                let relative_path = Utf8Path::from_path(&err.path)
                    .and_then(|path| <&AbsPath>::try_from(path).ok())
                    .map_or_else(
                        || err.path.clone(),
                        |path| reporting::get_relative_abs_path(root_dir, path),
                    );
                let (range, line_num) = match &err.location {
                    None => (None, convert::position(&line_index, 0.into()).line + 1),
                    Some(DiagnosticLocation::Normal(range)) => (
                        Some(range),
                        convert::position(&line_index, range.start()).line + 1,
                    ),
                    Some(DiagnosticLocation::Included {
                        file_attribute_location: directive_location,
                        error_path: _,
                        error_location: _,
                    }) => (
                        Some(directive_location),
                        convert::position(&line_index, directive_location.start()).line + 1,
                    ),
                };
                ParseDiagnostic {
                    relative_path,
                    line_num,
                    msg: err.msg.to_owned(),
                    range: range.copied(),
                }
            })
            .collect();
        Ok(diagnostic)
    }
}

// ---------------------------------------------------------------------
