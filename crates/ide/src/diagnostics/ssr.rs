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
use elp_ide_ssr::SubId;
use hir::AnyExprId;
use hir::CallTarget;
use hir::Expr;
use hir::ExprId;
use hir::FoldBody;
use hir::Literal;
use hir::Semantic;
use hir::Strategy;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;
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
    pub(super) fn from_match(
        sema: &Semantic,
        matched: &Match,
        match_index: usize,
        expanded_captures: bool,
    ) -> Self {
        Self {
            match_index,
            origin: ssr_source_range(sema, matched.range),
            captures: collect_ssr_captures(sema, matched, expanded_captures),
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
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expanded: Option<SsrExpandedValue>,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SsrExpandedValue {
    Atom {
        value: String,
    },
    Tuple {
        items: Vec<Self>,
    },
    List {
        items: Vec<Self>,
        tail: Option<Box<Self>>,
    },
    RemoteCall {
        module: String,
        function: String,
        args: Vec<Self>,
    },
    Unsupported,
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

fn collect_ssr_captures(
    sema: &Semantic,
    matched: &Match,
    expanded_captures: bool,
) -> Vec<SsrCapture> {
    let body = matched.matched_node_body.get_body(sema);
    let expanded_body = body.as_ref().filter(|_| expanded_captures).map(|body| {
        body.index_with_strategy(Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        })
    });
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
            expanded: expanded_body
                .as_ref()
                .and_then(|body| match binding.code_id() {
                    Some(SubId::AnyExprId(AnyExprId::Expr(id))) => {
                        Some(expanded_value(body, *id, 24))
                    }
                    _ => None,
                }),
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

fn expanded_value(body: &FoldBody<'_>, id: ExprId, depth: usize) -> SsrExpandedValue {
    if depth == 0 {
        return SsrExpandedValue::Unsupported;
    }
    let child = |id| expanded_value(body, id, depth - 1);
    let children = |ids: &[ExprId]| ids.iter().copied().map(child).collect();
    match &body[id] {
        Expr::Literal(Literal::Atom(atom)) => SsrExpandedValue::Atom {
            value: atom.as_name().to_string(),
        },
        Expr::Tuple { exprs } => SsrExpandedValue::Tuple {
            items: children(exprs),
        },
        Expr::List { exprs, tail } => SsrExpandedValue::List {
            items: children(exprs),
            tail: tail.map(|id| Box::new(child(id))),
        },
        Expr::Call { target, args } => expanded_call(body, target, args, depth - 1),
        _ => SsrExpandedValue::Unsupported,
    }
}

fn expanded_call(
    body: &FoldBody<'_>,
    target: &CallTarget<ExprId>,
    args: &[ExprId],
    depth: usize,
) -> SsrExpandedValue {
    let CallTarget::Remote { module, name, .. } = target else {
        return SsrExpandedValue::Unsupported;
    };
    let (Some(module), Some(function)) = (body[*module].as_atom(), body[*name].as_atom()) else {
        return SsrExpandedValue::Unsupported;
    };
    SsrExpandedValue::RemoteCall {
        module: module.as_name().to_string(),
        function: function.as_name().to_string(),
        args: args
            .iter()
            .map(|&id| expanded_value(body, id, depth))
            .collect(),
    }
}
