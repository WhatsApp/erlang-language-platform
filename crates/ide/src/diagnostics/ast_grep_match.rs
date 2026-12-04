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
//! the way `ad-hoc:ssr-match` reports those of SSR patterns.

use elp_ast_grep::AstGrepPattern;
use elp_ide_db::DiagnosticCode;

use crate::diagnostics::Diagnostic;
use crate::diagnostics::DiagnosticExtra;
use crate::diagnostics::PlaceholderBinding;
use crate::diagnostics::Severity;

const AST_GREP_MATCH_CODE: &str = "ast-grep-match";

/// One diagnostic per match of each pattern in `text`, with the metavariable
/// bindings attached as placeholders.
pub fn ast_grep_diagnostics(patterns: &[AstGrepPattern], text: &str) -> Vec<Diagnostic> {
    let code = DiagnosticCode::AdHoc(AST_GREP_MATCH_CODE.to_string());
    patterns
        .iter()
        .flat_map(|pattern| {
            let message = format!("ast-grep pattern matched: {}", pattern.source());
            let code = code.clone();
            pattern.find_all(text).into_iter().map(move |matched| {
                let placeholders = matched
                    .bindings
                    .into_iter()
                    .map(|b| PlaceholderBinding {
                        name: b.name,
                        text: b.text,
                        range: b.range,
                    })
                    .collect();
                Diagnostic::new(code.clone(), message.clone(), matched.range)
                    .with_severity(Severity::WeakWarning)
                    .with_extra(DiagnosticExtra::Ssr {
                        pattern_label: None,
                        placeholders,
                    })
            })
        })
        .collect()
}
