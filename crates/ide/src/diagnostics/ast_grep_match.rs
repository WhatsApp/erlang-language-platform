/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Reports the matches of ad-hoc ast-grep patterns under `ad-hoc:ast-grep-match`,
//! the way `ad-hoc:ssr-match` reports those of SSR patterns, and the matches of
//! ast-grep YAML rules under `ad-hoc:<rule id>`.

use elp_ast_grep::AstGrepMatch;
use elp_ast_grep::AstGrepPattern;
use elp_ast_grep::AstGrepRule;
use elp_ast_grep::AstGrepSeverity;
use elp_ide_db::DiagnosticCode;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::source_change::SourceChange;
use elp_ide_db::text_edit::TextEdit;

use crate::diagnostics::Diagnostic;
use crate::diagnostics::DiagnosticExtra;
use crate::diagnostics::PlaceholderBinding;
use crate::diagnostics::Severity;
use crate::fix;

const AST_GREP_MATCH_CODE: &str = "ast-grep-match";

/// The ast-grep patterns and rules to search with.
#[derive(Default)]
pub struct AstGrepSearch {
    pub patterns: Vec<AstGrepPattern>,
    pub rules: Vec<AstGrepRule>,
}

/// One diagnostic per match of each pattern and rule in `text`, with the
/// metavariable bindings attached as placeholders, and a match's rewrite as its
/// fix. Rules with severity `off` are skipped.
pub fn ast_grep_diagnostics(
    search: &AstGrepSearch,
    file_id: FileId,
    text: &str,
) -> Vec<Diagnostic> {
    let pattern_code = DiagnosticCode::AdHoc(AST_GREP_MATCH_CODE.to_string());
    let pattern_diagnostics = search.patterns.iter().flat_map(|pattern| {
        let message = format!("ast-grep pattern matched: {}", pattern.source());
        let code = pattern_code.clone();
        pattern.find_all(text).into_iter().map(move |matched| {
            diagnostic(
                file_id,
                code.clone(),
                message.clone(),
                Severity::WeakWarning,
                matched,
            )
        })
    });
    let rule_diagnostics =
        search
            .rules
            .iter()
            .filter_map(|rule| {
                let severity = match rule.severity() {
                    AstGrepSeverity::Off => return None,
                    AstGrepSeverity::Hint => Severity::WeakWarning,
                    AstGrepSeverity::Info => Severity::Information,
                    AstGrepSeverity::Warning => Severity::Warning,
                    AstGrepSeverity::Error => Severity::Error,
                };
                let code = DiagnosticCode::AdHoc(rule.id().to_string());
                let matches = rule.find_all(text).into_iter();
                Some(matches.map(move |m| {
                    diagnostic(file_id, code.clone(), m.message, severity, m.matched)
                }))
            })
            .flatten();
    pattern_diagnostics.chain(rule_diagnostics).collect()
}

fn diagnostic(
    file_id: FileId,
    code: DiagnosticCode,
    message: String,
    severity: Severity,
    matched: AstGrepMatch,
) -> Diagnostic {
    let placeholders = matched
        .bindings
        .into_iter()
        .map(|b| PlaceholderBinding {
            name: b.name,
            text: b.text,
            range: b.range,
        })
        .collect();
    let fixes = matched.rewrite.map(|rewrite| {
        let label = format!("Rewrite to `{}`", rewrite.replacement);
        let edit = TextEdit::replace(rewrite.range, rewrite.replacement);
        vec![fix(
            "ast_grep_rewrite",
            &label,
            SourceChange::from_text_edit(file_id, edit),
            matched.range,
        )]
    });
    Diagnostic::new(code, message, matched.range)
        .with_severity(severity)
        .with_fixes(fixes)
        .with_extra(DiagnosticExtra::Ssr {
            pattern_label: None,
            placeholders,
            ssr: None,
        })
}
