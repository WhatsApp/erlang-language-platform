/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Native lint diagnostics answered by the selected Expanded backend.
//! Eligibility uses shared config and source checks. Syntax errors and
//! comment suppression share the Legacy rules. Every eligible code without
//! an Expanded producer is an explicit failure.

use elp_hir_expanded::Database as ExpandedDatabase;
use elp_hir_expanded::macro_input::ExpansionError;
#[cfg(test)]
use elp_ide_db::LineIndexDatabase;
#[cfg(test)]
use elp_ide_db::elp_base_db::File;
use elp_ide_db::metadata::elp_metadata;
use thiserror::Error;

use super::*;

/// Lint work the Expanded backend cannot answer yet; never an empty success.
#[derive(Clone, Debug, PartialEq, Error)]
pub enum ExpandedLintError {
    #[error("the Expanded HIR backend does not yet implement {}", codes.iter().map(DiagnosticCode::as_code).join(", "))]
    UnsupportedDiagnostics { codes: Vec<DiagnosticCode> },
    #[error("the Expanded HIR backend does not support {0}")]
    UnsupportedMode(&'static str),
    #[error("the Expanded HIR backend cannot answer {code} in {file_id:?}: {error}")]
    UnavailableDiagnostic {
        code: DiagnosticCode,
        file_id: FileId,
        error: ExpansionError,
    },
}

/// One diagnostic implemented on Expanded semantics, sharing its Legacy
/// identity and eligibility metadata.
pub(crate) trait ExpandedLinter: Linter {
    fn diagnostics(
        &self,
        db: &ExpandedDatabase,
        file_id: FileId,
        severity: LintSeverity,
    ) -> Result<Vec<Diagnostic>, ExpandedLintError>;
}

struct ExpandedLinterContext<'a> {
    db: &'a ExpandedDatabase,
    file_id: FileId,
}

trait ExpandedGenericLinter: Linter {
    type Context;

    fn matches(
        &self,
        ctx: &ExpandedLinterContext<'_>,
    ) -> Result<Vec<GenericLinterMatchContext<Self::Context>>, ExpansionError>;

    fn fixes(
        &self,
        _context: &Self::Context,
        _range: TextRange,
        _ctx: &ExpandedLinterContext<'_>,
    ) -> Option<Vec<Assist>> {
        None
    }
}

impl<T: ExpandedGenericLinter> ExpandedLinter for T {
    fn diagnostics(
        &self,
        db: &ExpandedDatabase,
        file_id: FileId,
        severity: LintSeverity,
    ) -> Result<Vec<Diagnostic>, ExpandedLintError> {
        let ctx = ExpandedLinterContext { db, file_id };
        let code = self.id();
        let matches =
            self.matches(&ctx)
                .map_err(|error| ExpandedLintError::UnavailableDiagnostic {
                    code: code.clone(),
                    file_id,
                    error,
                })?;
        Ok(matches
            .into_iter()
            .filter(|matched| matched.range.file_id == file_id)
            .map(|matched| {
                let range = matched.range.range;
                Diagnostic::new(code.clone(), self.description(), range)
                    .with_fixes(self.fixes(&matched.context, range, &ctx))
                    .with_lint_severity(severity)
            })
            .collect())
    }
}

mod macro_precedence_surprise;

const EXPANDED_LINTERS: &[&dyn ExpandedLinter] = &[&super::macro_precedence_surprise::LINTER];

fn expanded_linter(
    linters: &[&'static dyn ExpandedLinter],
    code: &DiagnosticCode,
) -> Option<&'static dyn ExpandedLinter> {
    linters.iter().copied().find(|linter| linter.id() == *code)
}

pub(crate) fn native_diagnostics(
    db: &ExpandedDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    file_id: FileId,
) -> Result<LabeledDiagnostics, ExpandedLintError> {
    native_diagnostics_with(db, config, trigger, file_id, EXPANDED_LINTERS)
}

fn native_diagnostics_with(
    db: &ExpandedDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    file_id: FileId,
    producers: &[&'static dyn ExpandedLinter],
) -> Result<LabeledDiagnostics, ExpandedLintError> {
    if config
        .ad_hoc_lints()
        .is_some_and(|lints| !lints.lints.is_empty())
    {
        return Err(ExpandedLintError::UnsupportedMode("ad hoc lints"));
    }
    let source = NativeDiagnosticSource::new(db, file_id);
    let manual_ranges = source.manual_ranges(db, file_id);
    let sema = Semantic { db };
    let eligible = |linter: &dyn Linter| {
        !config.disabled.contains(&linter.id()) && source.should_run(linter, config, trigger)
    };

    let mut unsupported = Vec::new();
    if eligible(&redundant_suppression::LINTER) {
        unsupported.push(redundant_suppression::LINTER.id());
    }
    let mut selected_producers = Vec::new();
    if source.reports_diagnostics() {
        for linter in linters().iter().map(DiagnosticLinter::as_linter) {
            if !eligible(linter) {
                continue;
            }
            let code = linter.id();
            let Some(producer) = expanded_linter(producers, &code) else {
                unsupported.push(code);
                continue;
            };
            if producer.should_process_file_id(&sema, file_id) {
                selected_producers.push(producer);
            }
        }
    }
    if !unsupported.is_empty() {
        unsupported.sort_by_key(|code| (!config.diagnostic_filter.contains(code), code.as_code()));
        unsupported.dedup();
        return Err(ExpandedLintError::UnsupportedDiagnostics { codes: unsupported });
    }
    let mut res = Vec::new();
    if source.reports_diagnostics() {
        let _guard = in_flight::begin("native:linters");
        for producer in selected_producers {
            let severity = LintSeverity::resolve(
                configured_severity_override(config, &producer.id()),
                producer,
                &sema,
                file_id,
            );
            res.extend(producer.diagnostics(db, file_id, severity)?);
        }
    }
    let labeled_syntax_errors = source.syntax_diagnostics();
    for diagnostic in &mut res {
        if !config.include_fixes {
            diagnostic.fixes = None;
        } else if expanded_linter(producers, &diagnostic.code)
            .is_some_and(Linter::can_be_suppressed)
        {
            let location = SuppressionFixLocation::at_offset(
                source.parse.tree().syntax(),
                diagnostic.range.start(),
            );
            *diagnostic = diagnostic
                .clone()
                .with_default_suppression_fixes_at(file_id, location);
        }
    }
    let res = filter_generated_diagnostics(
        res,
        manual_ranges.as_deref().map(Vec::as_slice),
        config.include_generated,
    );
    let metadata = elp_metadata(db, db.file(file_id), file_id);
    Ok(source.finish_diagnostics(res, labeled_syntax_errors, config, &metadata))
}

#[cfg(test)]
mod tests;

#[test]
fn only_a_registered_producer_can_skip_a_file() {
    use elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_ide_db::elp_base_db::fixture::WithFixture;

    struct SkipsFile;

    impl Linter for SkipsFile {
        fn id(&self) -> DiagnosticCode {
            unused_macro::LINTER.id()
        }

        fn description(&self) -> &'static str {
            unused_macro::LINTER.description()
        }

        fn should_process_file_id(&self, _sema: &Semantic, _file_id: FileId) -> bool {
            false
        }
    }

    impl ExpandedLinter for SkipsFile {
        fn diagnostics(
            &self,
            _db: &ExpandedDatabase,
            _file_id: FileId,
            _severity: LintSeverity,
        ) -> Result<Vec<Diagnostic>, ExpandedLintError> {
            panic!("a producer must not run on a file it skips");
        }
    }

    let (db, fixture) = ExpandedDatabase::with_fixture("//- /app/src/main.erl\n-module(main).\n");
    let file = fixture.files[0];
    let code = SkipsFile.id();
    let config = DiagnosticsConfig::default()
        .configure_diagnostics(&LintConfig::default(), &[code.as_code()], &[])
        .unwrap();
    let trigger = DiagnosticsTrigger::Cli;

    let result = native_diagnostics_with(&db, &config, &trigger, file, &[&SkipsFile])
        .expect("the registered producer can skip this file");
    assert!(result.normal.is_empty());
    assert_eq_expected!(
        Err(ExpandedLintError::UnsupportedDiagnostics { codes: vec![code] }),
        native_diagnostics_with(&db, &config, &trigger, file, &[]).map(|_| ())
    );
}
