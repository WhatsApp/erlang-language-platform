/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_ide_db::elp_base_db::FileRange;
use elp_ide_ssr::Match;
use hir::Semantic;
use serde::Deserialize;
use serde::Serialize;

/// SSR match provenance, separate from the diagnostic's navigation range.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SsrMatchInfo {
    /// Run-local identity within this file and lint's results, not a stable ID.
    pub match_index: usize,
    pub origin: SsrSourceRange,
    pub captures: Vec<SsrCapture>,
}

impl SsrMatchInfo {
    pub(super) fn from_match(sema: &Semantic, matched: &Match, match_index: usize) -> Self {
        Self {
            match_index,
            origin: ssr_source_range(sema, matched.range),
            captures: collect_ssr_captures(sema, matched),
        }
    }
}

/// A source position in its own file: zero-based, half-open UTF-8 byte offsets.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub struct SsrSourceRange {
    pub path: String,
    pub start: u32,
    pub end: u32,
}

/// One named placeholder occurrence. `name` retains the full pattern spelling.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SsrCapture {
    pub name: String,
    pub kind: SsrCaptureKind,
    /// Zero-based occurrence within this placeholder's bindings.
    pub occurrence: usize,
    /// Contiguous aggregate origin, or explicitly unavailable (`null`).
    pub origin: Option<SsrSourceRange>,
    /// Expanded order; one element for a single capture, zero for an empty glob.
    pub elements: Vec<SsrCaptureElement>,
}

/// The placeholder's namespace and cardinality.
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    Serialize,
    Deserialize
)]
#[serde(rename_all = "camelCase")]
pub enum SsrCaptureKind {
    Variable,
    Atom,
    Glob,
}

/// Source text and origin are independently nullable; neither is a typed value.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub struct SsrCaptureElement {
    pub text: Option<String>,
    pub origin: Option<SsrSourceRange>,
}

fn ssr_source_range(sema: &Semantic, range: FileRange) -> SsrSourceRange {
    SsrSourceRange {
        path: sema.db.file(range.file_id).path(sema.db).to_string(),
        start: range.range.start().into(),
        end: range.range.end().into(),
    }
}

fn collect_ssr_captures(sema: &Semantic, matched: &Match) -> Vec<SsrCapture> {
    let body = matched.matched_node_body.get_body(sema);
    let mut captures: Vec<_> = matched
        .capture_bindings()
        .map(|(name, binding)| SsrCapture {
            kind: if binding.is_glob() {
                SsrCaptureKind::Glob
            } else if name.as_str().starts_with('@') {
                SsrCaptureKind::Atom
            } else {
                SsrCaptureKind::Variable
            },
            name: name.as_str().to_owned(),
            occurrence: 0,
            origin: binding
                .file_range()
                .map(|range| ssr_source_range(sema, range)),
            elements: binding
                .source_elements(sema, body.as_deref())
                .into_iter()
                .map(|(text, range)| SsrCaptureElement {
                    text,
                    origin: range.map(|range| ssr_source_range(sema, range)),
                })
                .collect(),
        })
        .collect();
    captures.sort();
    let mut previous_name = None;
    let mut occurrence = 0;
    for capture in &mut captures {
        if previous_name == Some(&capture.name) {
            occurrence += 1;
        } else {
            occurrence = 0;
        }
        capture.occurrence = occurrence;
        previous_name = Some(&capture.name);
    }
    captures
}
