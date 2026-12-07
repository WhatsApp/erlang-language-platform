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

use std::cell::RefCell;

use elp_hir_expanded::Database as ExpandedDatabase;
use elp_hir_expanded::macro_input::ExpandedFunctionClause;
use elp_hir_expanded::macro_input::ExpansionError;
use elp_hir_expanded::macro_input::FormExpansion;
use elp_hir_expanded::macro_input::MacroContextError;
use elp_hir_expanded::macro_input::ParsedExpandedForm;
use elp_hir_expanded::macro_input::include_depth_errors;
use elp_hir_expanded::macro_input::macro_directive_errors;
use elp_hir_expanded::macro_input::test_only_form_ranges;
use elp_hir_expanded::source::SourceRangePurpose;
#[cfg(test)]
use elp_ide_db::LineIndexDatabase;
#[cfg(test)]
use elp_ide_db::elp_base_db::File;
use elp_ide_db::metadata::elp_metadata;
use hir::AnyExprId;
use hir::CallTarget;
use hir::ExprId;
use hir::form_list::FormIdMap;
use hir::known;
use hir::preprocessor::DirectiveError;
use thiserror::Error;

use super::*;
use crate::codemod_helpers::find_calls_in_clause;

/// Lint work the Expanded backend cannot answer yet; never an empty success.
#[derive(Clone, Debug, PartialEq, Error)]
pub enum ExpandedLintError {
    #[error("the Expanded HIR backend does not yet implement {}", codes.iter().map(DiagnosticCode::as_code).join(", "))]
    UnsupportedDiagnostics { codes: Vec<DiagnosticCode> },
    #[error("the Expanded HIR backend does not support {0}")]
    UnsupportedMode(&'static str),
    #[error("the Expanded HIR backend could not analyze a form: {error}")]
    UnavailableForm {
        file_id: FileId,
        error: ExpansionError,
    },
}

/// One diagnostic implemented on Expanded semantics, sharing its Legacy
/// identity and eligibility metadata.
trait ExpandedLinter: Sync {
    fn as_linter(&self) -> &dyn Linter;
    fn diagnostics(
        &self,
        ctx: &ExpandedLinterContext<'_>,
        severity: LintSeverity,
    ) -> Vec<Diagnostic>;
}

struct ExpandedLinterContext<'db> {
    db: &'db ExpandedDatabase,
    file_id: FileId,
    form_ids: OnceCell<Arc<FormIdMap>>,
    unavailable: OnceCell<ExpansionError>,
    undefined_macro_uses: RefCell<FxHashSet<(hir::Name, TextRange)>>,
    unsupported_mode: OnceCell<&'static str>,
    lint_config: Option<(&'db DiagnosticsConfig, bool)>,
}

impl<'db> ExpandedLinterContext<'db> {
    fn new(db: &'db ExpandedDatabase, file_id: FileId) -> Self {
        Self {
            db,
            file_id,
            form_ids: OnceCell::new(),
            unavailable: OnceCell::new(),
            undefined_macro_uses: RefCell::default(),
            unsupported_mode: OnceCell::new(),
            lint_config: None,
        }
    }

    fn parsed_forms(
        &self,
        mut include: impl FnMut(Option<SyntaxKind>) -> bool,
    ) -> impl Iterator<Item = ParsedExpandedForm<'db>> {
        let form_ids = self
            .form_ids
            .get_or_init(|| self.db.file_form_list_with_source(self.file_id).1);
        form_ids
            .forms()
            .filter(move |&form| {
                let kind = form_ids.kind(form);
                kind != Some(SyntaxKind::FILE_ATTRIBUTE) && include(kind)
            })
            .filter_map(|form| {
                self.form_result(InFile::new(self.file_id, form).parsed_expanded_form(self.db))
            })
    }

    fn form_result<T>(&self, result: Result<T, ExpansionError>) -> Option<T> {
        match result {
            Ok(value) => Some(value),
            Err(ExpansionError::Context(MacroContextError::InactiveForm)) => None,
            Err(ExpansionError::Directive(_)) => None,
            Err(ExpansionError::UndefinedMacro { name, location })
                if location.file_id == self.file_id =>
            {
                self.undefined_macro_uses
                    .borrow_mut()
                    .insert((name, location.range));
                None
            }
            Err(error) => {
                let _ = self.unavailable.set(error);
                None
            }
        }
    }

    fn macro_diagnostics(&self) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        if let Ok(errors) = macro_directive_errors(self.db, self.file_id) {
            diagnostics.extend(errors.into_iter().map(|(range, error)| {
                let (code, message) = match error {
                    DirectiveError::MalformedFile => ("E1501", "badly formed 'file'".to_owned()),
                    DirectiveError::MissingFileBinding => (
                        "E1501",
                        "cannot apply -file while macro FILE is undefined".to_owned(),
                    ),
                    DirectiveError::MalformedModule => {
                        ("P1798", "bad module declaration".to_owned())
                    }
                    DirectiveError::MissingModuleBinding(name) => (
                        "P1798",
                        format!("cannot apply -module while macro {name} has no binding"),
                    ),
                    DirectiveError::RedefinedPredefined(name) => {
                        ("E1513", format!("redefining predefined macro '{name}'"))
                    }
                    DirectiveError::DuplicateModule => {
                        ("L1202", "duplicate module attribute".to_owned())
                    }
                    DirectiveError::NonLiteralModule => (
                        "P1798",
                        "Expanded HIR requires a literal module name".to_owned(),
                    ),
                };
                Diagnostic::error(
                    DiagnosticCode::ExpandedErlangService(code.to_owned()),
                    range,
                    message,
                )
            }));
        }
        let mut uses: Vec<_> = self.undefined_macro_uses.borrow().iter().copied().collect();
        uses.sort_by_key(|(_, range)| range.start());
        diagnostics.extend(uses.into_iter().map(|(name, range)| {
            Diagnostic::error(
                DiagnosticCode::ExpandedErlangService("E1507".to_owned()),
                range,
                format!("undefined macro '{name}'"),
            )
        }));
        diagnostics
    }

    fn include_depth_diagnostics(&self) -> Vec<Diagnostic> {
        include_depth_errors(self.db, self.file_id)
            .unwrap_or_default()
            .into_iter()
            .filter_map(|chain| {
                let (first, rest) = chain.split_first()?;
                let mut files = FxHashSet::default();
                let cyclic = chain.iter().any(|step| !files.insert(step.file_id));
                let reason = if cyclic {
                    "A cycle in the include chain exceeded Erlang's include nesting limit."
                } else {
                    "The include chain exceeded Erlang's include nesting limit."
                };
                let skipped = if rest.is_empty() {
                    "ELP skipped this include and continued analysis."
                } else {
                    "ELP skipped the last include in this chain and continued analysis."
                };
                let related = rest
                    .iter()
                    .enumerate()
                    .map(|(index, step)| RelatedInformation {
                        file_id: step.file_id,
                        range: step.range,
                        message: if index + 1 == rest.len() {
                            "Include skipped at the nesting limit".to_owned()
                        } else {
                            "Next include in the chain".to_owned()
                        },
                    })
                    .collect::<Vec<_>>();
                Some(
                    Diagnostic::error(
                        DiagnosticCode::ExpandedErlangService("E1509".to_owned()),
                        first.range,
                        format!("{reason} {skipped}"),
                    )
                    .with_related((!related.is_empty()).then_some(related)),
                )
            })
            .collect()
    }
}

trait ExpandedGenericLinter: Linter {
    type Context;

    fn matches(
        &self,
        ctx: &ExpandedLinterContext<'_>,
    ) -> Vec<GenericLinterMatchContext<Self::Context>>;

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
    fn as_linter(&self) -> &dyn Linter {
        self
    }

    fn diagnostics(
        &self,
        ctx: &ExpandedLinterContext<'_>,
        severity: LintSeverity,
    ) -> Vec<Diagnostic> {
        let code = self.id();
        self.matches(ctx)
            .into_iter()
            .filter(|matched| matched.range.file_id == ctx.file_id)
            .map(|matched| {
                let range = matched.range.range;
                Diagnostic::new(code.clone(), self.description(), range)
                    .with_fixes(self.fixes(&matched.context, range, ctx))
                    .with_lint_severity(severity)
            })
            .collect()
    }
}

type BodyCallCheck<C> = fn(&hir::Body, &crate::codemod_helpers::Args) -> Option<C>;

struct ExpandedFunctionCalls<T: FunctionCallLinter + 'static> {
    linter: &'static T,
    check_match: BodyCallCheck<T::Context>,
}

impl<T: FunctionCallLinter<Context = ()> + 'static> ExpandedFunctionCalls<T> {
    /// Opt in only if the rule uses standard match, range, severity and fix hooks.
    const fn static_rule(linter: &'static T) -> Self {
        Self {
            linter,
            check_match: |_, _| Some(()),
        }
    }
}

impl<T: FunctionCallLinter<Context = ()> + 'static> ExpandedLinter for ExpandedFunctionCalls<T> {
    fn as_linter(&self) -> &dyn Linter {
        self.linter
    }

    fn diagnostics(
        &self,
        ctx: &ExpandedLinterContext<'_>,
        severity: LintSeverity,
    ) -> Vec<Diagnostic> {
        let linter = self.linter;
        let (config, is_test) = ctx
            .lint_config
            .expect("native lint supplies the configuration");
        let configured = config
            .lint_config
            .as_ref()
            .and_then(|config| config.get_function_call_linter_config(&linter.id()))
            .unwrap_or_default();
        FunctionCallPatterns::new(linter, &configured).with_matchers(|matcher, excluded| {
            if matcher.requires_types() || excluded.requires_types() {
                let _ = ctx
                    .unsupported_mode
                    .set("typed function-call lint patterns");
                return Vec::new();
            }
            let test_ranges = if !is_test && !include_tests(linter, config) {
                let Some(ranges) = ctx.form_result(test_only_form_ranges(ctx.db, ctx.file_id))
                else {
                    return Vec::new();
                };
                ranges
            } else {
                Vec::new()
            };
            let sema = Semantic { db: ctx.db };
            let defaults = LintSeverity::from_linter_context(linter, &sema, ctx.file_id);
            let severity = severity.for_function_call(defaults, || defaults.regular);
            let mut diagnostics = Vec::new();
            // This adapter emits the same rule metadata and severity for every
            // match. Distinct expanded calls can project to one written range.
            let mut reported_ranges = FxHashSet::default();
            let Some(definitions) = ctx.form_result(ctx.db.def_map_local(ctx.file_id)) else {
                return diagnostics;
            };
            for form in definitions.function_forms() {
                let Some(parsed) = ctx.form_result(form.parsed_expanded_form(ctx.db)) else {
                    continue;
                };
                let Some(clauses) = ctx.form_result(parsed.function_clauses()) else {
                    continue;
                };
                for clause in clauses {
                    find_calls_in_clause(
                        clause.body(),
                        matcher,
                        excluded,
                        |_| None,
                        |matched| {
                            let AnyExprId::Expr(expr) = matched.item_id else {
                                return;
                            };
                            let Some(Some(range)) =
                                ctx.form_result(call_display_range(&clause, expr, matched.target))
                            else {
                                return;
                            };
                            if range.file_id == ctx.file_id
                                && !test_ranges
                                    .iter()
                                    .any(|test| test.contains_range(range.range))
                                && let Some(context) =
                                    (self.check_match)(&clause.body().body, &matched.args)
                                && reported_ranges.insert(range.range)
                            {
                                diagnostics.push(call_diagnostic(
                                    linter,
                                    &context,
                                    range.range,
                                    severity,
                                ));
                            }
                        },
                    );
                }
            }
            diagnostics
        })
    }
}

fn call_display_range(
    clause: &ExpandedFunctionClause<'_, '_>,
    expr: ExprId,
    target: CallTarget<ExprId>,
) -> Result<Option<FileRange>, ExpansionError> {
    let name_range = match target {
        CallTarget::Remote {
            module,
            unqualified: true,
            ..
        } if !clause.body().body[module]
            .as_atom()
            .is_some_and(|atom| atom.as_name() == *known::erlang) =>
        {
            None
        }
        CallTarget::Local { name }
        | CallTarget::Remote {
            name,
            unqualified: true,
            ..
        } => clause.project_expr(name, None, SourceRangePurpose::Display)?,
        CallTarget::Remote { module, name, .. } => {
            clause.project_expr(module, Some(name), SourceRangePurpose::Display)?
        }
    };
    if name_range.is_some() {
        Ok(name_range)
    } else {
        clause.project_expr(expr, None, SourceRangePurpose::Display)
    }
}

mod macro_precedence_surprise;

const EXPANDED_LINTERS: &[&dyn ExpandedLinter] = &[
    &super::macro_precedence_surprise::LINTER,
    &ExpandedFunctionCalls::static_rule(&super::no_garbage_collect::LINTER),
    &ExpandedFunctionCalls::static_rule(&super::sets_version_2::LINTER),
    &ExpandedFunctionCalls::static_rule(&super::no_size::LINTER),
    &ExpandedFunctionCalls::static_rule(&super::no_error_logger::LINTER),
    &ExpandedFunctionCalls::static_rule(&super::cross_node_eval::LINTER),
];

pub(super) fn lint_codes() -> impl Iterator<Item = DiagnosticCode> {
    EXPANDED_LINTERS
        .iter()
        .map(|linter| linter.as_linter().id())
}

fn expanded_linter(
    linters: &[&'static dyn ExpandedLinter],
    code: &DiagnosticCode,
) -> Option<&'static dyn ExpandedLinter> {
    linters
        .iter()
        .copied()
        .find(|linter| linter.as_linter().id() == *code)
}

#[cfg(test)]
fn native_diagnostics(
    db: &ExpandedDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    file_id: FileId,
) -> Result<LabeledDiagnostics, ExpandedLintError> {
    native_diagnostics_with(db, config, trigger, file_id, EXPANDED_LINTERS)
}

#[cfg(test)]
fn native_diagnostics_with(
    db: &ExpandedDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    file_id: FileId,
    producers: &[&'static dyn ExpandedLinter],
) -> Result<LabeledDiagnostics, ExpandedLintError> {
    let (diagnostics, failure) =
        collect_native_diagnostics(db, config, trigger, file_id, producers)?;
    failure.map_or(Ok(diagnostics), Err)
}

pub(crate) fn native_diagnostics_with_unavailable(
    db: &ExpandedDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    file_id: FileId,
) -> Result<(LabeledDiagnostics, Option<ExpandedLintError>), ExpandedLintError> {
    collect_native_diagnostics(db, config, trigger, file_id, EXPANDED_LINTERS)
}

fn collect_native_diagnostics(
    db: &ExpandedDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    file_id: FileId,
    producers: &[&'static dyn ExpandedLinter],
) -> Result<(LabeledDiagnostics, Option<ExpandedLintError>), ExpandedLintError> {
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
            if producer.as_linter().should_process_file_id(&sema, file_id) {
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
    let mut ctx = ExpandedLinterContext::new(db, file_id);
    ctx.lint_config = Some((config, source.is_test));
    if source.reports_diagnostics() {
        let _guard = in_flight::begin("native:linters");
        for producer in selected_producers {
            let linter = producer.as_linter();
            let severity = LintSeverity::resolve(
                configured_severity_override(config, &linter.id()),
                linter,
                &sema,
                file_id,
            );
            res.extend(producer.diagnostics(&ctx, severity));
        }
        res.extend(ctx.macro_diagnostics());
        res.extend(ctx.include_depth_diagnostics());
    }
    if let Some(mode) = ctx.unsupported_mode.into_inner() {
        return Err(ExpandedLintError::UnsupportedMode(mode));
    }
    let labeled_syntax_errors = source.syntax_diagnostics();
    for diagnostic in &mut res {
        if !config.include_fixes {
            diagnostic.fixes = None;
        } else if expanded_linter(producers, &diagnostic.code)
            .is_some_and(|producer| producer.as_linter().can_be_suppressed())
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
    Ok((
        source.finish_diagnostics(res, labeled_syntax_errors, config, &metadata),
        ctx.unavailable
            .into_inner()
            .map(|error| ExpandedLintError::UnavailableForm { file_id, error }),
    ))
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
        fn as_linter(&self) -> &dyn Linter {
            self
        }

        fn diagnostics(
            &self,
            _ctx: &ExpandedLinterContext<'_>,
            _severity: LintSeverity,
        ) -> Vec<Diagnostic> {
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
