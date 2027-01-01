/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Compare completed lint captures by diagnostic identity and multiplicity,
//! independently of line order. Capture completeness is the caller's job.

use std::collections::BTreeMap;
use std::collections::BTreeSet;
use std::fmt::Write as _;
use std::fs;
use std::io::BufRead;
use std::io::BufReader;
use std::io::BufWriter;
use std::io::Write;
use std::num::NonZeroUsize;
use std::path::Path;
use std::path::PathBuf;

use anyhow::Context;
use anyhow::Result;
use anyhow::ensure;
use clap::ValueHint;
use elp::arc_types::Diagnostic;
use elp::cli::Cli;
use serde::Deserialize;
use serde::Serialize;

use crate::lint_compare::CompareResult;
use crate::lint_compare::LintCompare;
use crate::lint_compare::load_jsonl_diagnostics;

/// Compare complete JSONL diagnostic identities rather than counts per code.
#[derive(Debug, Clone, clap::Args)]
pub struct LintCompareExact {
    #[command(flatten)]
    compare: LintCompare,

    /// Reviewed JSONL differences: identity, side, count and disposition.
    #[arg(long, value_name = "EXPECTED_JSONL", value_hint = ValueHint::FilePath)]
    expected_differences: Option<PathBuf>,

    /// Create a new candidate inventory. Changed and new entries require review.
    #[arg(long, value_name = "ACTUAL_JSONL", value_hint = ValueHint::FilePath)]
    write_differences: Option<PathBuf>,
}

#[derive(Debug, thiserror::Error)]
#[error(
    "elp lint-compare-exact: {changed_identities} unexpected or stale diagnostic identity group(s) (see report for details)"
)]
pub(crate) struct LintCompareExactDifference {
    changed_identities: usize,
}

#[derive(
    Clone,
    Copy,
    Debug,
    Eq,
    Ord,
    PartialEq,
    PartialOrd,
    Serialize,
    Deserialize
)]
#[serde(rename_all = "snake_case")]
enum Side {
    BaseOnly,
    DiffOnly,
}

impl Side {
    fn label(self) -> &'static str {
        match self {
            Self::BaseOnly => "base only",
            Self::DiffOnly => "diff only",
        }
    }
}

#[derive(Debug, Deserialize, Serialize)]
struct InventoryEntry {
    side: Side,
    copies: NonZeroUsize,
    disposition: String,
    diagnostic: Diagnostic,
}

// Serializing the existing wire type gives canonical field order and retains
// every field emitted by lint, including range endpoints and replacement text.
#[derive(Debug, Eq, Ord, PartialEq, PartialOrd)]
struct Identity {
    side: Side,
    diagnostic_json: String,
}

fn diagnostic_counts(input: &[Diagnostic]) -> Result<BTreeMap<String, usize>> {
    let mut counts = BTreeMap::new();
    for diagnostic in input {
        *counts
            .entry(serde_json::to_string(diagnostic)?)
            .or_default() += 1;
    }
    Ok(counts)
}

fn exact_differences(
    base: &[Diagnostic],
    diff: &[Diagnostic],
) -> Result<BTreeMap<Identity, NonZeroUsize>> {
    let mut base = diagnostic_counts(base)?;
    let mut result = BTreeMap::new();
    for (diagnostic_json, diff_copies) in diagnostic_counts(diff)? {
        let base_copies = base.remove(&diagnostic_json).unwrap_or_default();
        let side = if base_copies > diff_copies {
            Side::BaseOnly
        } else {
            Side::DiffOnly
        };
        if let Some(copies) = NonZeroUsize::new(base_copies.abs_diff(diff_copies)) {
            result.insert(
                Identity {
                    side,
                    diagnostic_json,
                },
                copies,
            );
        }
    }
    for (diagnostic_json, copies) in base {
        let copies = NonZeroUsize::new(copies).expect("a counted identity occurs at least once");
        result.insert(
            Identity {
                side: Side::BaseOnly,
                diagnostic_json,
            },
            copies,
        );
    }
    Ok(result)
}

fn load_inventory(path: &Path) -> Result<BTreeMap<Identity, (NonZeroUsize, String)>> {
    let file =
        fs::File::open(path).with_context(|| format!("opening inventory {}", path.display()))?;
    let mut entries = BTreeMap::new();
    for (index, line) in BufReader::new(file).lines().enumerate() {
        let location = || format!("line {} of inventory {}", index + 1, path.display());
        let line = line.with_context(location)?;
        if line.trim().is_empty() {
            continue;
        }
        let entry: InventoryEntry = serde_json::from_str(&line).with_context(location)?;
        ensure!(
            !entry.disposition.trim().is_empty(),
            "{} has an empty disposition",
            location()
        );
        let identity = Identity {
            side: entry.side,
            diagnostic_json: serde_json::to_string(&entry.diagnostic)?,
        };
        ensure!(
            entries
                .insert(identity, (entry.copies, entry.disposition))
                .is_none(),
            "{} repeats a diagnostic identity on the same side",
            location()
        );
    }
    Ok(entries)
}

pub(crate) fn run(args: &LintCompareExact, cli: &mut dyn Cli) -> Result<()> {
    let base = load_jsonl_diagnostics(&args.compare.base)?;
    let diff = load_jsonl_diagnostics(&args.compare.diff)?;
    let actual = exact_differences(&base, &diff)?;
    let expected = args
        .expected_differences
        .as_deref()
        .map(load_inventory)
        .transpose()?
        .unwrap_or_default();

    // An explicit review applies only to the same identity, side and count.
    let identities: BTreeSet<_> = actual.keys().chain(expected.keys()).collect();
    let changed_identities = identities
        .iter()
        .filter(|id| actual.get(**id) != expected.get(**id).map(|(copies, _)| copies))
        .count();
    let mut report = CompareResult::compute(&base, &diff).markdown_report();
    report.push_str("\n## Exact diagnostic differences\n\n");
    if actual.is_empty() {
        report.push_str("_no change_\n");
    }
    for (identity, copies) in &actual {
        writeln!(
            report,
            "### {} ({copies} occurrence(s))\n\n```json\n{}\n```\n",
            identity.side.label(),
            identity.diagnostic_json
        )?;
    }
    if args.expected_differences.is_some() {
        report.push_str("\n## Reviewed difference inventory\n\n");
        if changed_identities == 0 {
            report.push_str("The inventory matches the observed differences.\n");
        } else {
            for identity in identities {
                let observed = actual.get(identity).map_or(0, |copies| copies.get());
                let reviewed = expected.get(identity).map_or(0, |(copies, _)| copies.get());
                if observed != reviewed {
                    writeln!(
                        report,
                        "- {}: reviewed {reviewed}, observed {observed}: `{}`",
                        identity.side.label(),
                        identity.diagnostic_json
                    )?;
                }
            }
        }
    }

    if let Some(path) = &args.write_differences {
        // The candidate is separate from all inputs and outputs. In particular
        // a comparison must never overwrite or approve its own inventory.
        let file = fs::File::create_new(path).with_context(|| {
            format!(
                "creating candidate inventory {} (must not already exist)",
                path.display()
            )
        })?;
        let mut output = BufWriter::new(file);
        for (identity, &copies) in &actual {
            let disposition = expected
                .get(identity)
                .filter(|(reviewed, _)| *reviewed == copies)
                .map(|(_, disposition)| disposition.clone())
                .unwrap_or_default();
            let entry = InventoryEntry {
                side: identity.side,
                copies,
                disposition,
                diagnostic: serde_json::from_str(&identity.diagnostic_json)?,
            };
            serde_json::to_writer(&mut output, &entry)?;
            writeln!(output)?;
        }
        output.flush()?;
    }
    if let Some(path) = &args.compare.report_path {
        // Exact comparison writes fresh artifacts, never replaces its inputs.
        let mut output = fs::File::create_new(path).with_context(|| {
            format!(
                "creating lint-compare-exact report {} (must not already exist)",
                path.display()
            )
        })?;
        output.write_all(report.as_bytes())?;
    } else {
        write!(cli, "{report}").context("writing lint-compare-exact report to stdout")?;
    }
    if changed_identities != 0 {
        return Err(LintCompareExactDifference { changed_identities }.into());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use clap::Parser;

    use super::*;

    fn diagnostic(line: u32) -> Diagnostic {
        serde_json::from_value(serde_json::json!({
            "path": "main.erl",
            "line": line,
            "char": 2,
            "endLine": line,
            "endChar": 5,
            "code": "ELP",
            "severity": "warning",
            "name": "W0039 (macro_precedence_surprise)",
            "description": "macro precedence",
            "original": "a",
            "replacement": "(a)"
        }))
        .unwrap()
    }

    fn jsonl<T: Serialize>(path: &Path, entries: &[T]) {
        let mut file = fs::File::create(path).unwrap();
        for entry in entries {
            serde_json::to_writer(&mut file, entry).unwrap();
            writeln!(file).unwrap();
        }
    }

    fn compare(base: &[Diagnostic], diff: &[Diagnostic], dir: &Path) -> LintCompareExact {
        let base_path = dir.join("base.jsonl");
        let diff_path = dir.join("diff.jsonl");
        jsonl(&base_path, base);
        jsonl(&diff_path, diff);
        LintCompareExact {
            compare: LintCompare {
                base: base_path,
                diff: diff_path,
                report_path: None,
            },
            expected_differences: None,
            write_differences: None,
        }
    }

    fn reviewed(side: Side, copies: usize, diagnostic: Diagnostic) -> InventoryEntry {
        InventoryEntry {
            side,
            copies: NonZeroUsize::new(copies).unwrap(),
            disposition: "reviewed fixture difference".into(),
            diagnostic,
        }
    }

    #[test]
    fn command_reports_moved_findings_even_when_counts_match() {
        let dir = tempfile::tempdir().unwrap();
        let args = compare(&[diagnostic(1)], &[diagnostic(2)], dir.path());
        let base = args.compare.base.to_str().unwrap();
        let diff = args.compare.diff.to_str().unwrap();
        let mut cli = elp::cli::Fake::default();
        let argv = ["elp", "lint-compare-exact", "--base", base, "--diff", diff];
        let args = crate::args::Args::try_parse_from(argv).unwrap();
        let result = crate::try_main(&mut cli, args, false);
        assert_eq!(crate::handle_res(result, cli.err()).process_exit_code(), 1);
        let (stdout, stderr) = cli.to_strings();
        assert!(stdout.contains("| _no change_ |"));
        assert!(stdout.contains("### base only (1 occurrence(s))"));
        assert!(stdout.contains("### diff only (1 occurrence(s))"));
        assert!(stderr.contains("2 unexpected or stale diagnostic identity group(s)"));

        let mut cli = elp::cli::Fake::default();
        let argv = ["elp", "lint-compare", "--base", base, "--diff", diff];
        let args = crate::args::Args::try_parse_from(argv).unwrap();
        let result = crate::try_main(&mut cli, args, false);
        assert_eq!(crate::handle_res(result, cli.err()).process_exit_code(), 0);
        assert!(!cli.to_strings().0.contains("Exact diagnostic differences"));
    }

    #[test]
    fn exact_comparison_preserves_multiplicity_and_full_wire_identity() {
        let first = diagnostic(1);
        let second = diagnostic(2);
        assert!(
            exact_differences(&[first.clone(), second.clone()], &[second, first.clone()])
                .unwrap()
                .is_empty()
        );
        let mut changed = serde_json::to_value(&first).unwrap();
        changed["replacement"] = "[a]".into();
        let changed = serde_json::from_value(changed).unwrap();
        let differences =
            exact_differences(&[first.clone(), first.clone()], &[first, changed]).unwrap();
        let counts: Vec<_> = differences
            .iter()
            .map(|(id, n)| (id.side, n.get()))
            .collect();
        assert_eq!(counts, [(Side::BaseOnly, 1), (Side::DiffOnly, 1)]);
    }

    #[test]
    fn inventory_rejects_invalid_entries_and_duplicate_identities() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("expected.jsonl");
        let entry = || reviewed(Side::DiffOnly, 1, diagnostic(1));
        jsonl(&path, &[entry(), entry()]);
        assert!(
            load_inventory(&path)
                .unwrap_err()
                .to_string()
                .contains("repeats a diagnostic identity")
        );
        let mut empty = entry();
        empty.disposition = "  ".into();
        jsonl(&path, &[empty]);
        assert!(
            load_inventory(&path)
                .unwrap_err()
                .to_string()
                .contains("empty disposition")
        );
        let mut zero = serde_json::to_value(entry()).unwrap();
        zero["copies"] = 0.into();
        jsonl(&path, &[zero]);
        assert!(load_inventory(&path).is_err());
    }

    #[test]
    fn candidate_inventory_does_not_approve_drift() {
        let dir = tempfile::tempdir().unwrap();
        let expected = dir.path().join("expected.jsonl");
        let candidate = dir.path().join("candidate.jsonl");
        jsonl(
            &expected,
            &[
                reviewed(Side::DiffOnly, 1, diagnostic(1)),
                reviewed(Side::DiffOnly, 1, diagnostic(3)),
            ],
        );
        let mut args = compare(
            &[],
            &[diagnostic(1), diagnostic(1), diagnostic(2), diagnostic(3)],
            dir.path(),
        );
        args.expected_differences = Some(expected.clone());
        args.write_differences = Some(candidate.clone());
        let mut cli = elp::cli::Fake::default();
        let err = run(&args, &mut cli).unwrap_err();
        assert_eq!(
            err.downcast_ref::<LintCompareExactDifference>()
                .unwrap()
                .changed_identities,
            2
        );
        let entries: Vec<InventoryEntry> = fs::read_to_string(&candidate)
            .unwrap()
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect();
        assert_eq!(entries.len(), 3);
        assert_eq!(entries[0].copies.get(), 2);
        assert!(entries[0].disposition.is_empty());
        assert!(entries[1].disposition.is_empty());
        assert!(!entries[2].disposition.is_empty());
        assert!(load_inventory(&candidate).is_err());

        let reviewed_bytes = fs::read(&expected).unwrap();
        args.write_differences = Some(expected.clone());
        assert!(
            run(&args, &mut cli)
                .unwrap_err()
                .to_string()
                .contains("must not already exist")
        );
        assert_eq!(fs::read(&expected).unwrap(), reviewed_bytes);

        args.write_differences = None;
        args.compare.report_path = Some(expected.clone());
        assert!(run(&args, &mut cli).is_err());
        assert_eq!(fs::read(&expected).unwrap(), reviewed_bytes);

        args.compare.report_path = None;
        jsonl(
            &expected,
            &[
                reviewed(Side::DiffOnly, 2, diagnostic(1)),
                reviewed(Side::DiffOnly, 1, diagnostic(2)),
                reviewed(Side::DiffOnly, 1, diagnostic(3)),
            ],
        );
        assert!(run(&args, &mut cli).is_ok());
        jsonl(
            &args.compare.diff,
            &[diagnostic(1), diagnostic(1), diagnostic(2)],
        );
        let err = run(&args, &mut cli).unwrap_err();
        assert_eq!(
            err.downcast_ref::<LintCompareExactDifference>()
                .unwrap()
                .changed_identities,
            1
        );
        assert!(cli.to_strings().0.contains("reviewed 1, observed 0"));
    }
}
