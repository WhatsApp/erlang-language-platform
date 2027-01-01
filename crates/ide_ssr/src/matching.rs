/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! This module is responsible for matching a search pattern against a
//! node in the HIR AST. In the process of matching, placeholder
//! values are recorded.

use std::borrow::Cow;
use std::cell::Cell;
use std::iter;

use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileRange;
use elp_syntax::AstNode;
use elp_syntax::TextRange;
use elp_syntax::ast;
use elp_syntax::ast::ArithOp;
use elp_syntax::ast::BinaryOp;
use elp_syntax::ast::CompOp;
use elp_syntax::ast::ListOp;
use elp_syntax::ast::LogicOp;
use elp_syntax::ast::Ordering;
use elp_syntax::ast::UnaryOp;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use hir::AnyExprId;
use hir::AnyExprRef;
use hir::Atom;
use hir::BinarySeg;
use hir::Body;
use hir::BodyOrigin;
use hir::BodySourceMap;
use hir::CRClause;
use hir::CallTarget;
use hir::ComprehensionBuilder;
use hir::ComprehensionExpr;
use hir::Expr;
use hir::ExprId;
use hir::FoldBody;
use hir::IfClause;
use hir::InFileAstPtr;
use hir::Literal;
use hir::MacroCallName;
use hir::MapOp;
use hir::MaybeExpr;
use hir::Name;
use hir::NativeRecordName;
use hir::Pat;
use hir::PatId;
use hir::Semantic;
use hir::Strategy;
use hir::StringVariant;
use hir::Term;
use hir::TypeExpr;
use hir::Var;
use hir::fold::FoldCtx;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;
use hir::fold::ParentId;
use hir::known;

use crate::Condition;
use crate::Conjunction;
use crate::NodeKind;
use crate::SsrMatches;
use crate::SsrPattern;
use crate::get_literal_subid;

/// The underlying identity of an SSR placeholder: either a variable
/// (`_@Name` / `_@@Name`) or an atom (`@Name`).
#[derive(Debug, Clone, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub enum PlaceholderSource {
    Var(Var),
    Atom(Atom),
}

/// Distinguishes single-element placeholders (`_@Name`, `@Name`) from glob
/// placeholders (`_@@Name`). Glob placeholders bind a contiguous slice
/// of sibling HIR nodes within a sequence (à la Erlang Merl).
#[derive(Debug, Clone, Copy, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub enum PlaceholderKind {
    Single,
    Glob,
}

/// An SSR placeholder detected from a Var with the `_@` prefix
/// or an Atom with the `@` prefix.
/// This type is local to the SSR crate since it's only meaningful in SSR context.
#[derive(Debug, Clone, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub struct SsrPlaceholder {
    pub source: PlaceholderSource,
    pub kind: PlaceholderKind,
}

impl SsrPlaceholder {
    /// Create from a Var, if it's an SSR placeholder.
    pub fn from_var(var: Var) -> Option<Self> {
        if var.is_ssr_glob_placeholder() {
            Some(SsrPlaceholder {
                source: PlaceholderSource::Var(var),
                kind: PlaceholderKind::Glob,
            })
        } else if var.is_ssr_placeholder() {
            Some(SsrPlaceholder {
                source: PlaceholderSource::Var(var),
                kind: PlaceholderKind::Single,
            })
        } else {
            None
        }
    }

    pub fn from_atom(atom: Atom) -> Option<Self> {
        if atom.is_ssr_placeholder() {
            Some(SsrPlaceholder {
                source: PlaceholderSource::Atom(atom),
                kind: PlaceholderKind::Single,
            })
        } else {
            None
        }
    }

    pub fn is_glob(&self) -> bool {
        matches!(self.kind, PlaceholderKind::Glob)
    }

    pub(crate) fn is_anonymous(&self) -> bool {
        self.kind == PlaceholderKind::Single && self.as_name() == *known::SSR_ANONYMOUS
    }

    pub(crate) fn from_expr(expr: &Expr) -> Option<Self> {
        match expr {
            Expr::Var(var) => Self::from_var(*var),
            Expr::Literal(Literal::Atom(atom)) => Self::from_atom(*atom),
            _ => None,
        }
    }

    pub fn as_name(&self) -> Name {
        match &self.source {
            PlaceholderSource::Var(var) => var.as_name(),
            PlaceholderSource::Atom(atom) => atom.as_name(),
        }
    }
}

/// Pre-computed placeholder information for a pattern body.
/// This avoids repeated placeholder checks during matching.
pub struct PlaceholderCache {
    /// Maps each pattern AnyExprId that is a placeholder to its SsrPlaceholder.
    placeholders: FxHashMap<AnyExprId, SsrPlaceholder>,
}

impl PlaceholderCache {
    fn empty() -> Self {
        PlaceholderCache {
            placeholders: FxHashMap::default(),
        }
    }

    /// Build a placeholder cache by scanning all nodes in the pattern body.
    pub fn build(pattern_body: &FoldBody) -> Self {
        let mut placeholders = FxHashMap::default();
        // Use FoldBody indexing (pattern_body[id]) instead of raw body iteration
        // so that InvisibleParens strategy is respected: paren ExprIds transparently
        // resolve to their inner expression, allowing paren-wrapped placeholders
        // to be found in the cache during matching.
        for (expr_id, _expr) in pattern_body.body.exprs.iter() {
            if let Expr::Var(var) = &pattern_body[expr_id]
                && let Some(placeholder) = SsrPlaceholder::from_var(*var)
            {
                placeholders.insert(AnyExprId::Expr(expr_id), placeholder);
            }
            if let Expr::Literal(Literal::Atom(atom)) = &pattern_body[expr_id]
                && let Some(placeholder) = SsrPlaceholder::from_atom(*atom)
            {
                placeholders.insert(AnyExprId::Expr(expr_id), placeholder);
            }
        }
        for (pat_id, _pat) in pattern_body.body.pats.iter() {
            if let Pat::Var(var) = &pattern_body[pat_id]
                && let Some(placeholder) = SsrPlaceholder::from_var(*var)
            {
                placeholders.insert(AnyExprId::Pat(pat_id), placeholder);
            }
        }
        for (type_id, _type_expr) in pattern_body.body.type_exprs.iter() {
            if let TypeExpr::Var(var) = &pattern_body[type_id]
                && let Some(placeholder) = SsrPlaceholder::from_var(*var)
            {
                placeholders.insert(AnyExprId::TypeExpr(type_id), placeholder);
            }
        }
        PlaceholderCache { placeholders }
    }

    /// Placeholders reachable through the same semantic children used by matching.
    fn placeholders_in_subtree(
        &self,
        body: &FoldBody,
        root: AnyExprId,
    ) -> FxHashSet<SsrPlaceholder> {
        let mut placeholders = FxHashSet::default();
        let mut pending = vec![SubId::AnyExprId(root)];
        while let Some(node) = pending.pop() {
            match node {
                SubId::AnyExprId(id) => {
                    if let Some(placeholder) = self.get_placeholder(&id) {
                        placeholders.insert(placeholder.clone());
                        continue;
                    }
                    match PatternIterator::new_any_expr(&body.get_any(id)) {
                        PatternIterator::List(list) => pending.extend(list),
                        PatternIterator::Map(map) => {
                            pending.extend(map.prefix);
                            for (key, values) in map.children {
                                pending.push(key);
                                pending.extend(values);
                            }
                        }
                        PatternIterator::Leaf => {}
                    }
                }
                SubId::Var(var) => placeholders.extend(SsrPlaceholder::from_var(var)),
                SubId::Atom(atom) => placeholders.extend(SsrPlaceholder::from_atom(atom)),
                _ => {}
            }
        }
        placeholders
    }

    pub(crate) fn validate_where_bindings(
        &self,
        ssr_body: &hir::SsrBody,
        body: &FoldBody,
    ) -> Result<(), crate::SsrError> {
        let Some(where_clause) = &ssr_body.where_clause else {
            return Ok(());
        };
        let mut bound = self.placeholders_in_subtree(body, AnyExprId::Expr(ssr_body.pattern.expr));
        bound.extend(self.placeholders_in_subtree(body, AnyExprId::Pat(ssr_body.pattern.pat)));
        for guard in where_clause.iter().flatten() {
            for placeholder in self.placeholders_in_subtree(body, AnyExprId::Expr(*guard)) {
                if placeholder.is_anonymous() || !bound.contains(&placeholder) {
                    return Err(crate::SsrError::new(format!(
                        "Invalid `where` condition: placeholder `{}` is not bound by the search pattern",
                        placeholder.as_name()
                    )));
                }
            }
        }
        Ok(())
    }

    /// Check if a pattern AnyExprId is a placeholder.
    fn is_placeholder(&self, id: &AnyExprId) -> bool {
        self.placeholders.contains_key(id)
    }

    /// Get the placeholder for a pattern AnyExprId, if it is one.
    fn get_placeholder(&self, id: &AnyExprId) -> Option<&SsrPlaceholder> {
        self.placeholders.get(id)
    }

    /// Returns true if the given pattern AnyExprId is a glob placeholder
    /// (i.e. a placeholder with the `_@@` prefix).
    pub(crate) fn is_glob(&self, id: &AnyExprId) -> bool {
        self.placeholders
            .get(id)
            .is_some_and(SsrPlaceholder::is_glob)
    }
}

// Creates a match error.
macro_rules! match_error {
    ($e:expr) => {{
            MatchFailed {
                reason: if recording_match_fail_reasons() {
                    Some(format!("{}", $e))
                } else {
                    None
                }
            }
    }};
    ($fmt:expr, $($arg:tt)+) => {{
        MatchFailed {
            reason: if recording_match_fail_reasons() {
                Some(format!($fmt, $($arg)+))
            } else {
                None
            }
        }
    }};
}

// Fails the current match attempt, recording the supplied reason if
// we're recording match fail reasons.
macro_rules! fail_match {
    ($($args:tt)*) => {return Err(match_error!($($args)*))};
}

/// Steps allowed per (pattern field, code field) pair while searching
/// for an assignment of a map or record pattern's fields. The search is
/// worst-case combinatorial, so it needs a cap; deriving the cap from
/// the problem size keeps it above what a legitimate search costs. Two
/// placeholder-keyed fields over a 100-field map, for instance, is
/// inherently ~n^2 = 10,000 steps and must not be cut off.
const MAP_ASSIGNMENT_BUDGET_PER_PAIR: usize = 64;

/// Absolute ceiling on the above, so a huge map cannot buy an
/// unbounded search.
const MAP_ASSIGNMENT_BUDGET_CEILING: usize = 1_000_000;

fn map_assignment_budget(entries: usize, code_keys: usize) -> usize {
    entries
        .saturating_mul(code_keys)
        .saturating_mul(MAP_ASSIGNMENT_BUDGET_PER_PAIR)
        .max(code_keys)
        .min(MAP_ASSIGNMENT_BUDGET_CEILING)
}

/// The fixed inputs of one map or record field-assignment search.
struct MapSearch<'a> {
    /// Pattern fields needing a code field, glob entry excluded.
    entries: &'a [(&'a SubId, &'a Vec<SubId>)],
    /// Code fields available to bind, in source order.
    code_keys: &'a [(&'a SubId, &'a Vec<SubId>)],
    /// Per entry, the code fields that could bind it and their viable guards.
    candidates: Vec<Vec<MapCandidate>>,
    /// Entry indices, most-constrained first.
    order: Vec<usize>,
    /// Relations that can be checked once their two operands are captured.
    relations: Vec<GuardRelation<'a>>,
}

struct GuardRelation<'a> {
    alternative: usize,
    lhs: &'a SsrPlaceholder,
    rhs: &'a SsrPlaceholder,
    condition: &'a Condition,
}

struct MapCandidate {
    code_index: usize,
    alternatives: GuardAlternatives,
}

/// Alternatives of the rule's `where` clause not ruled out by this choice.
/// Unguarded fields use `All`; typical guards fit in one word.
#[derive(Clone)]
enum GuardAlternatives {
    All,
    Inline(u64),
    Wide(Vec<u64>),
}

impl GuardAlternatives {
    fn empty(count: usize) -> Self {
        if count <= 64 {
            Self::Inline(0)
        } else {
            Self::Wide(vec![0; count.div_ceil(64)])
        }
    }

    fn insert(&mut self, index: usize) {
        match self {
            Self::All => {}
            Self::Inline(bits) => *bits |= 1 << index,
            Self::Wide(words) => words[index / 64] |= 1 << (index % 64),
        }
    }

    fn is_empty(&self) -> bool {
        match self {
            Self::All => false,
            Self::Inline(bits) => *bits == 0,
            Self::Wide(words) => words.iter().all(|&word| word == 0),
        }
    }

    fn contains(&self, index: usize) -> bool {
        match self {
            Self::All => true,
            Self::Inline(bits) => *bits & (1 << index) != 0,
            Self::Wide(words) => words[index / 64] & (1 << (index % 64)) != 0,
        }
    }

    fn remove(&mut self, index: usize, count: usize) {
        if matches!(self, Self::All) {
            *self = Self::empty(count);
            for i in 0..count {
                self.insert(i);
            }
        }
        match self {
            Self::All => unreachable!("all alternatives were materialised"),
            Self::Inline(bits) => *bits &= !(1 << index),
            Self::Wide(words) => words[index / 64] &= !(1 << (index % 64)),
        }
    }

    fn intersect(&self, other: &Self) -> Self {
        match (self, other) {
            (Self::All, masks) | (masks, Self::All) => masks.clone(),
            (Self::Inline(a), Self::Inline(b)) => Self::Inline(a & b),
            (Self::Wide(a), Self::Wide(b)) => {
                Self::Wide(a.iter().zip(b).map(|(a, b)| a & b).collect())
            }
            _ => unreachable!("guard masks belong to the same rule"),
        }
    }
}

/// What the `where` clause managed to say about a candidate field.
/// Rejection is an `Err`, so this only distinguishes the two ways a
/// candidate can be admitted.
#[derive(Clone, Copy, PartialEq, Eq)]
enum GuardVerdict {
    /// Every condition bearing on the candidate was evaluated, and the
    /// candidate passed them all.
    Admitted,
    /// Some condition could not be evaluated here, so the candidate is
    /// admitted only for want of a reason to reject it.
    Undecided,
}

/// The mutable state carried down the search.
struct MapSearchState {
    /// Code fields already claimed by a shallower entry.
    used: Vec<bool>,
    /// Per entry, its chosen index into `code_keys`; `usize::MAX` until
    /// the entry is reached.
    assignment: Vec<usize>,
    /// Remaining share of `MAP_ASSIGNMENT_BUDGET`.
    budget: usize,
}

/// Information about a match that was found.
#[derive(Debug, Clone)]
pub struct Match {
    pub range: FileRange,
    /// When the matched node comes from the body of a macro, rather than from
    /// one of its arguments, the range of the macro call it was expanded from,
    /// as written in the searched code. `range` then points into the macro
    /// definition.
    pub macro_call_range: Option<FileRange>,
    pub matched_node_body: BodyOrigin,
    pub matched_node: SubId,
    // A placeholder originates as a `SubId`, and carries a `hir::Var`.
    // The `SubId` is unique, but we need to ensure that each
    // `hir::Var` in a match corresponds to the `same` code fragment.
    pub placeholder_values: FxHashMap<SubId, PlaceholderMatch>,
    pub(crate) placeholders_by_var: FxHashMap<Var, FxHashSet<SubId>>,
    pub(crate) placeholders_by_atom: FxHashMap<Atom, FxHashSet<SubId>>,
    /// Which rule matched
    pub rule_index: usize,
    /// The depth of matched_node.
    pub depth: usize,
}

impl Match {
    pub fn range(&self) -> TextRange {
        self.range.range
    }

    /// Where the match appears in the code being searched: the macro call for
    /// a match inside a macro expansion, the matched node otherwise.
    pub fn call_site_range(&self) -> FileRange {
        self.macro_call_range.unwrap_or(self.range)
    }

    /// The range a whole-match quick-fix may replace with spliced capture text.
    /// Matching and reading captures do not require this provenance check.
    pub fn written_replacement_range(
        &self,
        sema: &Semantic,
        file_id: FileId,
        macros: MacroStrategy,
    ) -> Option<FileRange> {
        let target = self.range;
        if target.file_id != file_id || self.macro_call_range.is_some() {
            return None;
        }
        let body = self.matched_node_body.get_body(sema)?;
        // An expanded root can still carry the raw MacroCall ID and invocation range.
        if macros == MacroStrategy::Expand && body.is_macro(self.matched_node.any_expr_id()?) {
            return None;
        }
        let is_inside_target = |origin: FileRange| {
            origin.file_id == target.file_id && target.range.contains_range(origin.range)
        };
        self.placeholder_values
            .values()
            .all(|binding| match binding {
                PlaceholderMatch::Single { range, .. } => is_inside_target(*range),
                PlaceholderMatch::Glob { code_ids, .. } => code_ids.iter().all(|code_id| {
                    code_id
                        .any_expr_id()
                        .and_then(|id| body.range_for_any(sema, id))
                        .is_some_and(is_inside_target)
                }),
            })
            .then_some(target)
    }

    /// Return any comments on the match
    pub fn comments(&self, sema: &Semantic) -> Option<Vec<ast::Comment>> {
        let (_body, body_map) = self.matched_node_body.get_body_and_map(sema)?;
        match self.matched_node {
            SubId::AnyExprId(any_expr_id) => sema.any_expr_comments(&body_map, any_expr_id),
            _ => None,
        }
    }

    /// Like [`Self::comments`], but only comments that fall OUTSIDE every
    /// placeholder's matched range. A fix substitutes each placeholder with its
    /// verbatim source text, so a comment inside a placeholder is carried over;
    /// only a comment attached to the fixed template syntax the fix rewrites or
    /// discards would be lost. A linter can gate on this instead of `comments`
    /// to keep firing, and preserve the comment, when it sits inside a
    /// placeholder rather than declining on any comment at all.
    ///
    /// Only sound for a fix that splices EVERY placeholder that could carry a
    /// comment. A fix that DISCARDS a matched placeholder, or re-renders its
    /// content instead of splicing it verbatim, must keep using [`Self::comments`]
    /// because a comment inside such a placeholder would still be dropped.
    pub fn comments_outside_placeholders(&self, sema: &Semantic) -> Option<Vec<ast::Comment>> {
        let comments = self.comments(sema)?;
        let placeholder_ranges: Vec<TextRange> = self
            .placeholder_values
            .values()
            .filter_map(|pm| pm.range())
            .collect();
        Some(
            comments
                .into_iter()
                .filter(|comment| {
                    let range = comment.syntax().text_range();
                    !placeholder_ranges
                        .iter()
                        .any(|placeholder| placeholder.contains_range(range))
                })
                .collect(),
        )
    }

    /// Every named binding, including atoms, globs and repeated occurrences.
    /// Names retain their placeholder prefix, keeping atom and variable
    /// namespaces distinct. Unlike `placeholder_bindings`, this does not
    /// discard bindings without source text or an aggregate range.
    pub fn capture_bindings(&self) -> impl Iterator<Item = (Name, &PlaceholderMatch)> {
        self.placeholders_by_var
            .iter()
            .map(|(var, ids)| (var.as_name(), ids))
            .chain(
                self.placeholders_by_atom
                    .iter()
                    .map(|(atom, ids)| (atom.as_name(), ids)),
            )
            .flat_map(move |(name, ids)| {
                ids.iter().filter_map(move |id| {
                    self.placeholder_values.get(id).map(|pm| (name.clone(), pm))
                })
            })
    }

    /// Every binding for every placeholder, as `(name, source text, source
    /// range)` tuples. One entry per occurrence — repeated placeholders
    /// (e.g. `{_@A, _@A}`) yield multiple entries. Bindings whose source
    /// text cannot be resolved are skipped (text and range stay paired by
    /// originating from the same `PlaceholderMatch`, never zipped).
    pub fn placeholder_bindings<'a>(
        &'a self,
        sema: &'a Semantic,
    ) -> impl Iterator<Item = (Name, String, FileRange)> + 'a {
        let body = self.matched_node_body.get_body(sema);
        self.placeholders_by_var
            .iter()
            .flat_map(move |(var, sub_ids)| {
                let name = var.as_name();
                let body = body.clone();
                sub_ids.iter().filter_map(move |sub_id| {
                    let pm = self.placeholder_values.get(sub_id)?;
                    let body = body.as_ref()?;
                    let text = pm.text(sema, body)?;
                    Some((name.clone(), text, pm.file_range()?))
                })
            })
    }
}

/// Information about a placeholder bound in a match.
///
/// `Single` corresponds to a `_@Name` placeholder bound to one HIR node.
/// `Glob` corresponds to a `_@@Name` glob placeholder bound to a (possibly
/// empty) slice of sibling HIR nodes within a sequence. Their expanded order
/// need not correspond to a contiguous source range.
#[derive(Debug, Clone)]
pub enum PlaceholderMatch {
    Single {
        range: FileRange,
        /// The code node that matched the placeholder.
        code_id: SubId,
        /// More matches, found within `code_id`.
        inner_matches: SsrMatches,
    },
    Glob {
        /// Contiguous source range, when the elements have ordered,
        /// non-overlapping origins in one file. Empty range positioned at
        /// the insertion point when the glob matched zero elements.
        range: Option<FileRange>,
        /// The code nodes that matched the glob, in expanded element order.
        code_ids: Vec<SubId>,
        /// More matches, found within the glob's bound elements.
        inner_matches: SsrMatches,
    },
}

impl PlaceholderMatch {
    pub(crate) fn single(range: FileRange, code_id: SubId) -> Self {
        Self::Single {
            range,
            code_id,
            inner_matches: SsrMatches::default(),
        }
    }

    /// The contiguous file range covered by this placeholder, if representable.
    pub fn file_range(&self) -> Option<FileRange> {
        match self {
            Self::Single { range, .. } => Some(*range),
            Self::Glob { range, .. } => *range,
        }
    }

    pub fn range(&self) -> Option<TextRange> {
        Some(self.file_range()?.range)
    }

    /// The single code node bound to this placeholder, if it is a
    /// `Single` placeholder. Returns `None` for `Glob` — use
    /// [`Self::code_ids`] there.
    pub fn code_id(&self) -> Option<&SubId> {
        match self {
            Self::Single { code_id, .. } => Some(code_id),
            Self::Glob { .. } => None,
        }
    }

    /// The slice of code nodes bound to this placeholder, if it is a
    /// `Glob` placeholder. Returns `None` for `Single`.
    pub fn code_ids(&self) -> Option<&[SubId]> {
        match self {
            Self::Single { .. } => None,
            Self::Glob { code_ids, .. } => Some(code_ids),
        }
    }

    /// Returns true if this placeholder is a glob (zero-or-more) match.
    pub fn is_glob(&self) -> bool {
        matches!(self, Self::Glob { .. })
    }

    pub fn inner_matches(&self) -> &SsrMatches {
        match self {
            Self::Single { inner_matches, .. } | Self::Glob { inner_matches, .. } => inner_matches,
        }
    }

    pub(crate) fn take_inner_matches(&mut self) -> SsrMatches {
        match self {
            Self::Single { inner_matches, .. } | Self::Glob { inner_matches, .. } => {
                std::mem::take(inner_matches)
            }
        }
    }

    pub fn text(&self, sema: &Semantic, body: &Body) -> Option<String> {
        text_of_code_subid(self.code_id()?, sema, body)
    }

    /// Per-element source texts. For a `Single` placeholder this returns
    /// a one-element vector (or empty if the binding has no source range,
    /// e.g. a synthetic node). For a `Glob` placeholder it returns one
    /// entry per bound element, in expanded element order — empty for an empty
    /// glob match.
    pub fn texts(&self, sema: &Semantic, body: &Body) -> Vec<String> {
        match self {
            Self::Single { code_id, .. } => text_of_code_subid(code_id, sema, body)
                .into_iter()
                .collect(),
            Self::Glob { code_ids, .. } => code_ids
                .iter()
                .filter_map(|id| text_of_code_subid(id, sema, body))
                .collect(),
        }
    }

    /// One entry per bound element, in expanded order, retaining entries with
    /// unavailable source text or positions. An empty glob returns no elements;
    /// its insertion point remains available through `file_range`.
    pub fn source_elements(
        &self,
        sema: &Semantic,
        body: Option<&Body>,
    ) -> Vec<(Option<String>, Option<FileRange>)> {
        match self {
            Self::Single { range, code_id, .. } => {
                vec![(
                    body.and_then(|body| text_of_code_subid(code_id, sema, body)),
                    Some(*range),
                )]
            }
            Self::Glob { code_ids, .. } => code_ids
                .iter()
                .map(|id| {
                    let text = body.and_then(|body| text_of_code_subid(id, sema, body));
                    let range = body.and_then(|body| body.range_for_any(sema, id.any_expr_id()?));
                    (text, range)
                })
                .collect(),
        }
    }

    pub fn is_string(&self, body: &Body) -> Option<StringVariant> {
        match self.code_id()? {
            SubId::AnyExprId(AnyExprId::Expr(expr_id)) => match &body[*expr_id] {
                Expr::Literal(Literal::String(s)) => Some(s.clone()),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::Pat(pat_id)) => match &body[*pat_id] {
                Pat::Literal(Literal::String(s)) => Some(s.clone()),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::TypeExpr(type_expr_id)) => match &body[*type_expr_id] {
                TypeExpr::Literal(Literal::String(s)) => Some(s.clone()),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::Term(term_id)) => match &body[*term_id] {
                Term::Literal(Literal::String(s)) => Some(s.clone()),
                _ => None,
            },
            _ => None,
        }
    }

    pub fn is_atom(&self, body: &Body) -> Option<Atom> {
        match self.code_id()? {
            SubId::AnyExprId(AnyExprId::Expr(expr_id)) => match &body[*expr_id] {
                Expr::Literal(Literal::Atom(a)) => Some(*a),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::Pat(pat_id)) => match &body[*pat_id] {
                Pat::Literal(Literal::Atom(a)) => Some(*a),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::TypeExpr(type_expr_id)) => match &body[*type_expr_id] {
                TypeExpr::Literal(Literal::Atom(a)) => Some(*a),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::Term(term_id)) => match &body[*term_id] {
                Term::Literal(Literal::Atom(a)) => Some(*a),
                _ => None,
            },
            _ => None,
        }
    }

    pub fn is_var(&self, body: &Body) -> Option<Var> {
        match self.code_id()? {
            SubId::AnyExprId(AnyExprId::Expr(expr_id)) => match &body[*expr_id] {
                Expr::Var(v) => Some(*v),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::Pat(pat_id)) => match &body[*pat_id] {
                Pat::Var(v) => Some(*v),
                _ => None,
            },
            SubId::AnyExprId(AnyExprId::TypeExpr(type_expr_id)) => match &body[*type_expr_id] {
                TypeExpr::Var(v) => Some(*v),
                _ => None,
            },
            _ => None,
        }
    }

    // N.B. that if the body was not indexed with macros included, you definitely will not find any!
    // As such, if you want to find macros you will need to make sure you used `MacroStrategy::DoNotExpand`
    // or `MacroStrategy::ExpandButIncludeMacroCall` when constructing the `Body` given as an argument here.
    pub fn is_macro(&self, body: &FoldBody) -> Option<bool> {
        // Glob matches bind a list of nodes, not a single macro; report `Some(false)`.
        let Some(code_id) = self.code_id() else {
            return Some(false);
        };
        match code_id {
            SubId::AnyExprId(AnyExprId::Expr(expr_id)) => match &body[*expr_id] {
                Expr::MacroCall { .. } => Some(true),
                _ => Some(false),
            },
            SubId::AnyExprId(AnyExprId::Pat(pat_id)) => match &body[*pat_id] {
                Pat::MacroCall { .. } => Some(true),
                _ => Some(false),
            },
            SubId::AnyExprId(AnyExprId::TypeExpr(type_expr_id)) => match &body[*type_expr_id] {
                TypeExpr::MacroCall { .. } => Some(true),
                _ => Some(false),
            },
            SubId::AnyExprId(AnyExprId::Term(term_id)) => match &body[*term_id] {
                Term::MacroCall { .. } => Some(true),
                _ => Some(false),
            },
            _ => Some(false),
        }
    }

    /// Return any comments on the matched item.
    pub fn comments(&self, sema: &Semantic, body_map: &BodySourceMap) -> Option<Vec<ast::Comment>> {
        match self.code_id()? {
            SubId::AnyExprId(any_expr_id) => sema.any_expr_comments(body_map, *any_expr_id),
            _ => None,
        }
    }

    // Check if our binding and the `other` SubId represent equivalent
    // code fragments. Only meaningful for `Single` bindings; glob
    // equivalence (list-vs-list) goes through `glob_codes_equivalent`.
    fn equivalent(
        &self,
        sema: &Semantic,
        rule: &SsrPattern,
        body: &FoldBody,
        other: &SubId,
    ) -> bool {
        match self.code_id() {
            Some(SubId::Atom(a1)) => {
                if let SubId::Atom(a2) = other {
                    a1 == a2
                } else {
                    false
                }
            }
            Some(SubId::AnyExprId(code_id)) => {
                subids_structurally_equivalent(sema, rule, body, other, code_id)
            }
            _ => false,
        }
    }
}

/// Whether two code-side SubIds reference structurally-equivalent HIR
/// fragments. Implemented by re-running the SSR matcher with one side
/// as the pattern and the other as the code, against a placeholder-free
/// cache (code bodies have no SSR placeholders). Used for cross-occurrence
/// checks: same `_@Name` must bind to equivalent fragments; same glob
/// must bind to element-wise-equivalent slices.
fn subids_structurally_equivalent(
    sema: &Semantic,
    rule: &SsrPattern,
    body: &FoldBody,
    pattern: &SubId,
    code: &AnyExprId,
) -> bool {
    let placeholder_cache = PlaceholderCache::empty();
    subids_structurally_equivalent_with_cache(sema, rule, body, pattern, code, &placeholder_cache)
}

fn subids_structurally_equivalent_with_cache(
    sema: &Semantic,
    rule: &SsrPattern,
    body: &FoldBody,
    pattern: &SubId,
    code: &AnyExprId,
    placeholder_cache: &PlaceholderCache,
) -> bool {
    // Compare the fragments themselves. The enclosing rule's `where`
    // clause needs the full match's bindings, which are not present here.
    Matcher::new(
        sema,
        rule,
        None,
        &[],
        pattern,
        &body.body.origin,
        body,
        body,
        placeholder_cache,
    )
    .attempt_match_node(&mut Phase::First, pattern, &SubId::AnyExprId(*code))
    .is_ok()
}

/// Render the source text of a code-side `SubId` by following its
/// `AnyExprId` back through the body source map, or by looking up the
/// atom name directly for `SubId::Atom` entries. Returns `None` for
/// synthetic/constant subids that do not correspond to an AST node.
fn text_of_code_subid(code_id: &SubId, sema: &Semantic, body: &Body) -> Option<String> {
    match code_id {
        SubId::Atom(atom) => Some(atom.as_string()),
        _ => {
            let any_expr_id = code_id.any_expr_id()?;
            let src: InFileAstPtr<ast::Expr> = body.get_body_map(sema)?.any(any_expr_id)?;
            Some(src.to_node(&sema.parse(src.file_id()))?.to_string())
        }
    }
}

#[derive(Debug)]
pub struct MatchFailureReason {
    pub reason: String,
}

/// An "error" indicating that matching failed. Use the fail_match!
/// macro to create and return this.
#[derive(Clone, Debug)]
pub(crate) struct MatchFailed {
    /// The reason why we failed to match. Only present when
    /// debug_active true in call to `get_match`.
    pub(crate) reason: Option<String>,
}

pub(crate) fn record_match_fails_reasons_scope<F, T>(debug_active: bool, f: F) -> T
where
    F: Fn() -> T,
{
    RECORDING_MATCH_FAIL_REASONS.with(|c| c.set(debug_active));
    let res = f();
    RECORDING_MATCH_FAIL_REASONS.with(|c| c.set(false));
    res
}

// For performance reasons, we don't want to record the reason why
// every match fails, only the bit of code that the user indicated
// they thought would match. We use a thread local to indicate when we
// are trying to match that bit of code. This saves us having to pass
// a boolean into all the bits of code that can make the decision to
// not match.
thread_local! {
    pub static RECORDING_MATCH_FAIL_REASONS: Cell<bool> = const { Cell::new(false) };
}

fn recording_match_fail_reasons() -> bool {
    RECORDING_MATCH_FAIL_REASONS.with(|c| c.get())
}

fn contains(outer: &FileRange, inner: &FileRange) -> bool {
    outer.file_id == inner.file_id && outer.range.contains_range(inner.range)
}

/// Checks if `code` matches the search pattern found in
/// `search_scope`, returning information about the match, if it
/// does. Since we only do matching in this module and searching is
/// done by the parent module, we don't populate nested matches.
#[allow(clippy::too_many_arguments)]
pub(crate) fn get_match(
    debug_active: bool,
    rule: &SsrPattern,
    pattern: &SubId,
    code_body_origin: &BodyOrigin,
    code: &AnyExprId,
    restrict_range: &Option<FileRange>,
    parents: &[ParentId],
    sema: &Semantic,
    code_body: &FoldBody,
    pattern_body: &FoldBody,
    placeholder_cache: &PlaceholderCache,
) -> Result<Match, MatchFailed> {
    record_match_fails_reasons_scope(debug_active, || {
        Matcher::new(
            sema,
            rule,
            *restrict_range,
            parents,
            pattern,
            code_body_origin,
            pattern_body,
            code_body,
            placeholder_cache,
        )
        .try_match(debug_active, &SubId::AnyExprId(*code))
    })
}

/// Which phase of matching we're currently performing. We do two
/// phases because most attempted matches will fail and it means we
/// can defer more expensive checks to the second phase.
#[derive(Debug)]
enum Phase<'a> {
    /// On the first phase, we perform cheap checks. No state is
    /// mutated and nothing is recorded.
    First,
    /// On the second phase, we construct the `Match`. Things like
    /// what placeholders bind to is recorded.
    Second(&'a mut Match),
}

/// Checks if our search pattern matches a particular node of the AST.
struct Matcher<'a> {
    sema: &'a Semantic<'a>,
    rule: &'a SsrPattern,
    pattern: &'a SubId,
    /// If any placeholders come from anywhere outside of this range,
    /// then the match will be rejected.
    restrict_range: Option<FileRange>,
    /// The fold's parent chain of the code node, outermost first.
    parents: &'a [ParentId],
    pattern_body: &'a FoldBody<'a>,
    code_body: &'a FoldBody<'a>,
    code_body_origin: &'a BodyOrigin,
    placeholder_cache: &'a PlaceholderCache,
}

impl<'a> Matcher<'a> {
    #[allow(clippy::too_many_arguments)]
    fn new(
        sema: &'a Semantic<'a>,
        rule: &'a SsrPattern,
        restrict_range: Option<FileRange>,
        parents: &'a [ParentId],
        pattern: &'a SubId,
        code_body_origin: &'a BodyOrigin,
        pattern_body: &'a FoldBody<'a>,
        code_body: &'a FoldBody<'a>,
        placeholder_cache: &'a PlaceholderCache,
    ) -> Matcher<'a> {
        Matcher {
            sema,
            rule,
            restrict_range,
            parents,
            pattern,
            pattern_body,
            code_body,
            code_body_origin,
            placeholder_cache,
        }
    }

    fn try_match(&self, debug_active: bool, code: &SubId) -> Result<Match, MatchFailed> {
        if debug_active && let SubId::AnyExprId(any_expr_id) = code {
            println!(
                "Matcher::try_match:code:---------------\n{}----------------\n",
                self.code_body.body.tree_print_any_expr(*any_expr_id)
            );
        }

        // First pass at matching, where we check that node types and idents match.
        self.attempt_match_node(&mut Phase::First, self.pattern, code)?;

        let code_range = self.get_code_range(code).expect("cannot get code range");
        self.validate_range(&code_range)?;
        let mut the_match = Match {
            range: code_range,
            macro_call_range: self.macro_call_range(&code_range),
            matched_node_body: *self.code_body_origin,
            matched_node: code.clone(),
            placeholder_values: FxHashMap::default(),
            placeholders_by_var: FxHashMap::default(),
            placeholders_by_atom: FxHashMap::default(),
            rule_index: self.rule.index,
            depth: 0,
        };

        // Second matching pass, where we record placeholder matches,
        // ignored comments and maybe do any other more expensive
        // checks that we didn't want to do on the first pass.
        self.attempt_match_node(&mut Phase::Second(&mut the_match), self.pattern, code)?;

        // Evaluate the `where` clause now that every placeholder has a
        // binding. Must run after Phase::Second because OR (`;`)
        // semantics can only be decided once all conjuncts in *some*
        // alternative are knowable.
        self.check_where_disjunction(&the_match)?;

        Ok(the_match)
    }

    /// Evaluate the rule's `where` clause against the recorded bindings.
    /// The clause is in DNF: `Vec<Conjunction>` outer is `;` (OR),
    /// inner-map AND-groups per placeholder. Match succeeds if the rule
    /// has no `where` clause, or if at least one alternative passes all
    /// its conjuncts. Last failure reason is returned for debugging.
    fn check_where_disjunction(&self, the_match: &Match) -> Result<(), MatchFailed> {
        if self.rule.conditions.is_empty() {
            return Ok(());
        }
        let mut last_err: Option<MatchFailed> = None;
        for conjunction in &self.rule.conditions {
            match self.check_conjunction(the_match, conjunction) {
                Ok(()) => return Ok(()),
                Err(e) => last_err = Some(e),
            }
        }
        Err(last_err.unwrap_or_else(|| match_error!("where clause: no alternative matched")))
    }

    fn check_conjunction(
        &self,
        the_match: &Match,
        conjunction: &Conjunction,
    ) -> Result<(), MatchFailed> {
        for (placeholder, conditions) in conjunction {
            // Resolve all SubIds the pattern bound under this
            // placeholder's name. A placeholder used N times in the
            // pattern has N occurrences; equivalence among them was
            // already enforced during binding, so checking each is
            // redundant but cheap and keeps error messages precise.
            let Some(subids) = (match &placeholder.source {
                PlaceholderSource::Var(var) => the_match.placeholders_by_var.get(var),
                PlaceholderSource::Atom(atom) => the_match.placeholders_by_atom.get(atom),
            }) else {
                fail_match!(
                    "where clause: placeholder `{}` has no binding",
                    placeholder.as_name()
                );
            };
            for subid in subids {
                let Some(pm) = the_match.placeholder_values.get(subid) else {
                    continue;
                };
                // `where`-clause conditions target single-element
                // placeholders today; globs are rejected during pattern
                // compilation by a later commit, so this branch is
                // unreachable for well-formed rules.
                let Some(code_id) = pm.code_id() else {
                    continue;
                };
                for condition in conditions {
                    if let Some(rhs) = condition.relation_rhs() {
                        let Some(rhs) = Self::bound_node(the_match, rhs) else {
                            fail_match!("relational condition failed: placeholder not bound");
                        };
                        if !self.relation_holds(condition, code_id, rhs) {
                            fail_match!(
                                "relational condition failed: bindings did not satisfy the comparison"
                            );
                        }
                    } else {
                        self.check_condition(code_id, condition)?;
                    }
                }
            }
        }
        Ok(())
    }

    /// Checks that `range` is within the permitted range if any. This
    /// is applicable when we're processing a macro expansion and we
    /// want to fail the match if we're working with a node that
    /// didn't originate from the location of the macro call.
    fn validate_range(&self, range: &FileRange) -> Result<(), MatchFailed> {
        if let Some(restrict_range) = &self.restrict_range
            && (restrict_range.file_id != range.file_id
                || !restrict_range.range.contains_range(range.range))
        {
            fail_match!("Node originated from a macro");
        }
        Ok(())
    }

    fn attempt_match_node(
        &self,
        phase: &mut Phase<'_>,
        pattern: &SubId,
        code: &SubId,
    ) -> Result<(), MatchFailed> {
        let code_node_type = self.get_code_str(code);
        let pattern_node_type = self.get_pattern_str(pattern);

        if self.attempt_match_placeholder(pattern, code, phase)? {
            // This means the pattern is for a placeholder, and the match succeeded.
            // If it is a placeholder and the match fails, the `?` above will
            // abort the matching with an appropriate `MatchFailed` result.
            return Ok(());
        }

        // Not matching a placeholder, compare trees
        if pattern_node_type != code_node_type {
            fail_match!(
                "Pattern had `{}`, code had `{}`",
                pattern_node_type,
                code_node_type,
            );
        }
        if self.is_code_leaf(code) {
            self.attempt_match_leaf(phase, pattern, code)
        } else {
            // The current node types are the same, descend into the children of each.
            self.attempt_match_node_children(phase, pattern, code)
        }
    }

    /// If the given `code` is a placeholder, attempt a match.
    /// The return values are a bit subtle
    /// - If the pattern is not a placeholder,
    ///   return Ok(false)
    /// - If the pattern is a placeholder, and the code is a placeholder,
    ///   return Ok(true) or Err(MatchFailed) depending on the condition
    fn attempt_match_placeholder(
        &self,
        pattern: &SubId,
        code: &SubId,
        phase: &mut Phase<'_>,
    ) -> Result<bool, MatchFailed> {
        if let Some(placeholder) = self.get_placeholder_for_node(pattern) {
            // Glob placeholders bind a contiguous slice of sibling nodes
            // and are only meaningful in list-walking
            // (`attempt_match_pattern_lists`). Reaching this point with a
            // glob means the surrounding context is not a sequence — fall
            // through so the normal variant comparison rejects the match.
            if placeholder.is_glob() {
                return Ok(false);
            }
            if let Phase::Second(matches_out) = phase {
                // `where`-clause conditions are evaluated after the whole
                // pattern binds, in `check_where_disjunction`, because OR
                // (`;`) semantics need every binding in hand before any
                // alternative can be ruled in.
                if let Some(original_range) = self.get_code_range(code) {
                    // We validated the range for the node
                    // when we started the match, so the
                    // placeholder probably can't fail range
                    // validation, but just to be safe...
                    self.validate_range(&original_range)?;
                    if placeholder.is_anonymous() {
                        return Ok(true);
                    }

                    // If there is already a match for the same
                    // placeholder, fail if they are not compatible.
                    let existing_ids = match &placeholder.source {
                        PlaceholderSource::Var(var) => matches_out.placeholders_by_var.get(var),
                        PlaceholderSource::Atom(atom) => matches_out.placeholders_by_atom.get(atom),
                    };
                    if let Some(match_ids) = existing_ids {
                        for match_id in match_ids.iter() {
                            if let Some(m) = matches_out.placeholder_values.get(match_id)
                                && !m.equivalent(self.sema, self.rule, self.code_body, code)
                            {
                                fail_match!(
                                    "placeholder match failed: different occurrences do not match:\n---------------\n{:?}\n-----------",
                                    &m
                                );
                            }
                        }
                    }

                    matches_out.placeholder_values.insert(
                        pattern.clone(),
                        PlaceholderMatch::single(original_range, code.clone()),
                    );
                    match &placeholder.source {
                        PlaceholderSource::Var(var) => {
                            matches_out
                                .placeholders_by_var
                                .entry(*var)
                                .and_modify(|s| {
                                    s.insert(pattern.clone());
                                })
                                .or_insert(FxHashSet::from_iter(vec![pattern.clone()]));
                        }
                        PlaceholderSource::Atom(atom) => {
                            matches_out
                                .placeholders_by_atom
                                .entry(*atom)
                                .and_modify(|s| {
                                    s.insert(pattern.clone());
                                })
                                .or_insert(FxHashSet::from_iter(vec![pattern.clone()]));
                        }
                    }
                }
            }
            return Ok(true);
        }
        Ok(false)
    }

    fn bound_node<'m>(matched: &'m Match, placeholder: &SsrPlaceholder) -> Option<&'m SubId> {
        let ids = match &placeholder.source {
            PlaceholderSource::Var(var) => matched.placeholders_by_var.get(var),
            PlaceholderSource::Atom(atom) => matched.placeholders_by_atom.get(atom),
        }?;
        ids.iter()
            .find_map(|id| matched.placeholder_values.get(id)?.code_id())
    }

    fn relation_holds(&self, condition: &Condition, left: &SubId, right: &SubId) -> bool {
        match condition {
            Condition::Relation(_) => {
                let literal = |node: &SubId| match node {
                    SubId::Atom(atom) => Some(crate::GuardLiteral::Literal(Literal::Atom(*atom))),
                    SubId::Var(var) => Some(crate::GuardLiteral::Var(*var)),
                    _ => get_literal_subid(self.code_body, node),
                };
                match (literal(left), literal(right)) {
                    (Some(left), Some(right)) => left == right,
                    (None, None) => right.any_expr_id().is_some_and(|right| {
                        subids_structurally_equivalent_with_cache(
                            self.sema,
                            self.rule,
                            self.code_body,
                            left,
                            &right,
                            &PlaceholderCache::empty(),
                        )
                    }),
                    _ => false,
                }
            }
            Condition::Not(inner) => !self.relation_holds(inner, left, right),
            _ => unreachable!("condition must be relational"),
        }
    }

    fn check_condition(&self, code: &SubId, condition: &Condition) -> Result<(), MatchFailed> {
        match condition {
            Condition::Relation(_) => fail_match!("relational condition requires both bindings"),
            Condition::Literal(literal) => {
                if let Some(code_literal) = get_literal_subid(self.code_body, code) {
                    if &code_literal != literal {
                        fail_match!("literal match condition failed: literals different");
                    }
                } else {
                    fail_match!("literal match condition failed: placeholder not a literal");
                }
            }
            Condition::Not(condition) => {
                if self.check_condition(code, condition).is_ok() {
                    fail_match!("condition matched when it was expected not to");
                }
            }
            Condition::Kind(expected) => {
                let actual = node_kind(self.code_body, code);
                if actual != Some(*expected) {
                    fail_match!(
                        "kind constraint failed: expected {:?}, got {:?}",
                        expected,
                        actual
                    );
                }
            }
        }
        Ok(())
    }

    fn attempt_match_node_children(
        &self,
        phase: &mut Phase<'_>,
        pattern: &SubId,
        code: &SubId,
    ) -> Result<(), MatchFailed> {
        let pi = self.pattern_iterator(pattern);
        let ci = self.code_iterator(code);
        match (pi, ci) {
            (PatternIterator::List(pl), PatternIterator::List(cl)) => {
                self.attempt_match_pattern_lists(phase, pl, cl)
            }
            (PatternIterator::Map(pm), PatternIterator::Map(cm)) => {
                self.attempt_match_pattern_maps(phase, pm, cm)
            }
            _ => fail_match!("Expecting two PatternMaps or two PatternLists"),
        }
    }

    /// Walk the elements of each list, matching each one. Patterns may
    /// contain up to two glob (`_@@Name`) placeholders. With one glob,
    /// the prefix and suffix around the glob are matched lock-step and
    /// the glob binds to the middle. With two globs, the fixed elements
    /// between them are located via a lazy-first scan (first glob takes
    /// the minimum prefix). Without a glob, the two lists must have
    /// equal length and match lock-step.
    fn attempt_match_pattern_lists(
        &self,
        phase: &mut Phase<'_>,
        pattern_it: PatternList,
        code_it: PatternList,
    ) -> Result<(), MatchFailed> {
        let patterns = pattern_it.children;
        let codes = code_it.children;

        let glob_indices: Vec<usize> = patterns
            .iter()
            .enumerate()
            .filter_map(|(i, p)| if self.is_glob_subid(p) { Some(i) } else { None })
            .collect();

        match glob_indices.len() {
            0 => self.attempt_match_lockstep(phase, &patterns, &codes),
            1 => self.attempt_match_with_glob(phase, &patterns, &codes, glob_indices[0]),
            2 => self.attempt_match_with_two_globs(
                phase,
                &patterns,
                &codes,
                glob_indices[0],
                glob_indices[1],
            ),
            n => fail_match!("too many glob placeholders in sequence ({})", n),
        }
    }

    fn attempt_match_lockstep(
        &self,
        phase: &mut Phase<'_>,
        patterns: &[SubId],
        codes: &[SubId],
    ) -> Result<(), MatchFailed> {
        if patterns.len() != codes.len() {
            fail_match!(
                "Pattern list has {} elements, code list has {}",
                patterns.len(),
                codes.len()
            );
        }
        for (p, c) in patterns.iter().zip(codes.iter()) {
            if self.is_code_leaf(c) {
                self.attempt_match_leaf(phase, p, c)?;
            } else {
                self.attempt_match_node(phase, p, c)?;
            }
        }
        Ok(())
    }

    fn attempt_match_with_glob(
        &self,
        phase: &mut Phase<'_>,
        patterns: &[SubId],
        codes: &[SubId],
        glob_idx: usize,
    ) -> Result<(), MatchFailed> {
        let prefix = &patterns[..glob_idx];
        let glob_pattern = &patterns[glob_idx];
        let suffix = &patterns[glob_idx + 1..];

        let required = prefix.len() + suffix.len();
        if required > codes.len() {
            fail_match!(
                "glob pattern needs at least {} sibling code elements, found {}",
                required,
                codes.len()
            );
        }

        let glob_end = codes.len() - suffix.len();
        let prefix_codes = &codes[..prefix.len()];
        let glob_codes = &codes[prefix.len()..glob_end];
        let suffix_codes = &codes[glob_end..];

        // Sentinel barrier: `SubId::Constant` values are structural
        // markers (clause separators, comprehension boundaries, etc.)
        // that never represent real Erlang expressions.  If any appear
        // in the glob slice, the code has more structure than the
        // pattern expects (e.g. a single-clause pattern matched
        // against a multi-clause expression) and the match must fail.
        if glob_codes.iter().any(|c| matches!(c, SubId::Constant(_))) {
            fail_match!("glob match crossed a structural boundary");
        }

        self.attempt_match_lockstep(phase, prefix, prefix_codes)?;
        self.attempt_match_lockstep(phase, suffix, suffix_codes)?;
        self.bind_glob(phase, glob_pattern, glob_codes, prefix_codes, suffix_codes)?;
        Ok(())
    }

    /// Two-glob matching with lazy-first semantics. The pattern has the
    /// shape `[prefix..., glob_a, between..., glob_b, suffix...]`.
    /// Fixed prefix and suffix are matched lockstep. Then the fixed
    /// `between` segment is located in the remaining code elements by
    /// scanning left-to-right; the first valid position wins (glob_a
    /// takes the minimum prefix). glob_b gets everything after.
    fn attempt_match_with_two_globs(
        &self,
        phase: &mut Phase<'_>,
        patterns: &[SubId],
        codes: &[SubId],
        first_glob_idx: usize,
        second_glob_idx: usize,
    ) -> Result<(), MatchFailed> {
        let prefix = &patterns[..first_glob_idx];
        let first_glob = &patterns[first_glob_idx];
        let between = &patterns[first_glob_idx + 1..second_glob_idx];
        let second_glob = &patterns[second_glob_idx];
        let suffix = &patterns[second_glob_idx + 1..];

        let required = prefix.len() + between.len() + suffix.len();
        if required > codes.len() {
            fail_match!(
                "two-glob pattern needs at least {} fixed elements, code has {}",
                required,
                codes.len()
            );
        }

        let prefix_codes = &codes[..prefix.len()];
        let suffix_start = codes.len() - suffix.len();
        let suffix_codes = &codes[suffix_start..];
        let remaining = &codes[prefix.len()..suffix_start];

        // Probe for the first valid offset using Phase::First so no
        // partial bindings are recorded during the scan.
        let between_len = between.len();
        let max_offset = remaining.len().saturating_sub(between_len);

        let offset = (0..=max_offset)
            .find(|&offset| {
                let candidate = &remaining[offset..offset + between_len];
                if self
                    .attempt_match_lockstep(&mut Phase::First, between, candidate)
                    .is_err()
                {
                    return false;
                }
                let first_codes = &remaining[..offset];
                let second_codes = &remaining[offset + between_len..];
                !first_codes.iter().any(|c| matches!(c, SubId::Constant(_)))
                    && !second_codes.iter().any(|c| matches!(c, SubId::Constant(_)))
            })
            .ok_or_else(|| {
                match_error!(
                    "two-glob pattern: no valid position found for fixed elements between globs"
                )
            })?;

        let first_glob_codes = &remaining[..offset];
        let between_codes = &remaining[offset..offset + between_len];
        let second_glob_codes = &remaining[offset + between_len..];

        self.attempt_match_lockstep(phase, prefix, prefix_codes)?;
        self.attempt_match_lockstep(phase, suffix, suffix_codes)?;
        self.attempt_match_lockstep(phase, between, between_codes)?;
        self.bind_glob(
            phase,
            first_glob,
            first_glob_codes,
            prefix_codes,
            between_codes,
        )?;
        self.bind_glob(
            phase,
            second_glob,
            second_glob_codes,
            between_codes,
            suffix_codes,
        )?;

        Ok(())
    }

    fn bind_glob(
        &self,
        phase: &mut Phase<'_>,
        glob_pattern: &SubId,
        glob_codes: &[SubId],
        prefix_codes: &[SubId],
        suffix_codes: &[SubId],
    ) -> Result<(), MatchFailed> {
        // `glob_pattern` was identified as a glob via `is_glob_subid`,
        // so the cache lookup must succeed — but be defensive.
        let Some(placeholder) = self.get_placeholder_for_node(glob_pattern) else {
            fail_match!("internal: glob pattern is not in the placeholder cache");
        };
        if let Phase::Second(matches_out) = phase {
            let range = self.glob_range(glob_codes, prefix_codes, suffix_codes);
            self.validate_glob_ranges(glob_codes, range.as_ref())?;
            if placeholder.as_name() == Name::from_erlang_service("_@@_") {
                return Ok(());
            }

            // Cross-occurrence equivalence: if this glob was already
            // bound in another sequence (e.g. `[_@@X, sep, _@@X]`), the
            // new binding must be element-wise equivalent to the prior
            // one. Mismatches fail the overall match.
            let existing_ids = match &placeholder.source {
                PlaceholderSource::Var(var) => matches_out.placeholders_by_var.get(var),
                PlaceholderSource::Atom(atom) => matches_out.placeholders_by_atom.get(atom),
            };
            if let Some(match_ids) = existing_ids {
                for match_id in match_ids.iter() {
                    if let Some(existing) = matches_out.placeholder_values.get(match_id)
                        && !self.glob_codes_equivalent(existing, glob_codes)
                    {
                        fail_match!(
                            "glob placeholder match failed: occurrences of `{}` bound to non-equivalent slices",
                            placeholder.as_name()
                        );
                    }
                }
            }

            matches_out.placeholder_values.insert(
                glob_pattern.clone(),
                PlaceholderMatch::Glob {
                    range,
                    code_ids: glob_codes.to_vec(),
                    inner_matches: SsrMatches::default(),
                },
            );
            match &placeholder.source {
                PlaceholderSource::Var(var) => {
                    matches_out
                        .placeholders_by_var
                        .entry(*var)
                        .and_modify(|s| {
                            s.insert(glob_pattern.clone());
                        })
                        .or_insert(FxHashSet::from_iter(vec![glob_pattern.clone()]));
                }
                PlaceholderSource::Atom(atom) => {
                    matches_out
                        .placeholders_by_atom
                        .entry(*atom)
                        .and_modify(|s| {
                            s.insert(glob_pattern.clone());
                        })
                        .or_insert(FxHashSet::from_iter(vec![glob_pattern.clone()]));
                }
            }
        }
        Ok(())
    }

    fn validate_glob_ranges(
        &self,
        codes: &[SubId],
        aggregate: Option<&FileRange>,
    ) -> Result<(), MatchFailed> {
        for code in codes {
            if let Some(origin) = self.get_code_range(code) {
                self.validate_range(&origin)?;
            }
        }
        if let Some(range) = aggregate {
            self.validate_range(range)?;
        }
        Ok(())
    }

    /// Map entries are unordered; only combine ranges from a single origin.
    fn map_glob_range(&self, glob_codes: &[SubId]) -> Option<FileRange> {
        let (first, rest) = glob_codes.split_first()?;
        let mut aggregate = self.get_code_range(first)?;
        let macro_origin = self.macro_call_range(&aggregate);
        for code in rest {
            let next = self.get_code_range(code)?;
            if next.file_id != aggregate.file_id || self.macro_call_range(&next) != macro_origin {
                return None;
            }
            aggregate.range = aggregate.range.cover(next.range);
        }
        Some(aggregate)
    }

    /// Bind a glob placeholder to the remaining unmatched map keys or values.
    fn bind_map_glob(
        &self,
        phase: &mut Phase<'_>,
        glob_pattern: &SubId,
        glob_codes: Vec<SubId>,
    ) -> Result<(), MatchFailed> {
        let Some(placeholder) = self.get_placeholder_for_node(glob_pattern) else {
            fail_match!("internal: glob pattern is not in the placeholder cache");
        };
        if let Phase::Second(matches_out) = phase {
            let range = self.map_glob_range(&glob_codes);
            self.validate_glob_ranges(&glob_codes, range.as_ref())?;
            if placeholder.as_name() == Name::from_erlang_service("_@@_") {
                return Ok(());
            }

            let existing_ids = match &placeholder.source {
                PlaceholderSource::Var(var) => matches_out.placeholders_by_var.get(var),
                PlaceholderSource::Atom(atom) => matches_out.placeholders_by_atom.get(atom),
            };
            if let Some(match_ids) = existing_ids {
                for match_id in match_ids.iter() {
                    if let Some(existing) = matches_out.placeholder_values.get(match_id)
                        && !self.glob_codes_equivalent(existing, &glob_codes)
                    {
                        fail_match!(
                            "glob placeholder match failed: occurrences of `{}` bound to non-equivalent slices",
                            placeholder.as_name()
                        );
                    }
                }
            }

            matches_out.placeholder_values.insert(
                glob_pattern.clone(),
                PlaceholderMatch::Glob {
                    range,
                    code_ids: glob_codes,
                    inner_matches: SsrMatches::default(),
                },
            );
            match &placeholder.source {
                PlaceholderSource::Var(var) => {
                    matches_out
                        .placeholders_by_var
                        .entry(*var)
                        .and_modify(|s| {
                            s.insert(glob_pattern.clone());
                        })
                        .or_insert(FxHashSet::from_iter(vec![glob_pattern.clone()]));
                }
                PlaceholderSource::Atom(atom) => {
                    matches_out
                        .placeholders_by_atom
                        .entry(*atom)
                        .and_modify(|s| {
                            s.insert(glob_pattern.clone());
                        })
                        .or_insert(FxHashSet::from_iter(vec![glob_pattern.clone()]));
                }
            }
        }
        Ok(())
    }

    /// Element-wise compare an existing glob binding against a newly
    /// proposed slice of code SubIds. Returns false if the existing
    /// match isn't a glob, the lengths differ, or any pair fails
    /// structural equivalence.
    fn glob_codes_equivalent(&self, existing: &PlaceholderMatch, new_code_ids: &[SubId]) -> bool {
        let Some(existing_ids) = existing.code_ids() else {
            return false;
        };
        if existing_ids.len() != new_code_ids.len() {
            return false;
        }
        let placeholder_cache = PlaceholderCache::empty();
        for (existing_id, new_id) in existing_ids.iter().zip(new_code_ids.iter()) {
            let SubId::AnyExprId(new_any) = new_id else {
                if existing_id != new_id {
                    return false;
                }
                continue;
            };
            if !subids_structurally_equivalent_with_cache(
                self.sema,
                self.rule,
                self.code_body,
                existing_id,
                new_any,
                &placeholder_cache,
            ) {
                return false;
            }
        }
        true
    }

    /// Compute the contiguous file range covered by a glob match, if its
    /// origins are in one file and remain ordered and non-overlapping.
    /// Empty globs retain the prefix/suffix insertion point.
    fn glob_range(
        &self,
        glob_codes: &[SubId],
        prefix_codes: &[SubId],
        suffix_codes: &[SubId],
    ) -> Option<FileRange> {
        if let Some(first_code) = glob_codes.first() {
            let first = self.get_code_range(first_code)?;
            let origin = self.macro_call_range(&first);
            let mut range = first;
            for code in &glob_codes[1..] {
                let next = self.get_code_range(code)?;
                if next.file_id != range.file_id
                    || next.range.start() < range.range.end()
                    || self.macro_call_range(&next) != origin
                {
                    return None;
                }
                range.range = TextRange::new(range.range.start(), next.range.end());
            }
            return Some(range);
        }
        if let Some(first_suffix) = suffix_codes.first().and_then(|c| self.get_code_range(c)) {
            return Some(FileRange {
                file_id: first_suffix.file_id,
                range: TextRange::empty(first_suffix.range.start()),
            });
        }
        if let Some(last_prefix) = prefix_codes.last().and_then(|c| self.get_code_range(c)) {
            return Some(FileRange {
                file_id: last_prefix.file_id,
                range: TextRange::empty(last_prefix.range.end()),
            });
        }
        None
    }

    fn is_glob_subid(&self, p: &SubId) -> bool {
        match p {
            SubId::AnyExprId(id) => self.placeholder_cache.is_glob(id),
            _ => false,
        }
    }

    fn attempt_match_pattern_maps(
        &self,
        phase: &mut Phase<'_>,
        pattern_it: PatternMap,
        code_it: PatternMap,
    ) -> Result<(), MatchFailed> {
        self.attempt_match_pattern_lists(phase, pattern_it.prefix, code_it.prefix)?;

        // Partition pattern fields into glob entries, placeholder keys,
        // and literal (non-placeholder) keys.  A glob entry is one where
        // the key is a glob, OR the value is a glob (with bare `_` key).
        let mut globs: Vec<(&SubId, &Vec<SubId>)> = Vec::new();
        let mut placeholders: Vec<(&SubId, &Vec<SubId>)> = Vec::new();
        let mut non_placeholders: Vec<(&SubId, &Vec<SubId>)> = Vec::new();
        for (k, v) in &pattern_it.children {
            let val_is_glob = v.last().is_some_and(|val| self.is_glob_subid(val));
            if self.is_glob_subid(k) || val_is_glob {
                globs.push((k, v));
            } else if self.is_placeholder_expr(k) {
                placeholders.push((k, v));
            } else {
                non_placeholders.push((k, v));
            }
        }

        let code_keys: Vec<(&SubId, &Vec<SubId>)> =
            code_it.children.iter().map(|(k, v)| (k, v)).collect();

        // Literal keys before placeholder keys, so that a tie in the
        // candidate counts below resolves towards the more specific
        // pattern entry.
        let entries: Vec<(&SubId, &Vec<SubId>)> =
            non_placeholders.into_iter().chain(placeholders).collect();
        let assignment = self.solve_map_assignment(phase, &entries, &code_keys)?;

        let unassigned: Vec<(&SubId, &Vec<SubId>)> = code_keys
            .iter()
            .enumerate()
            .filter(|(index, _)| !assignment.contains(index))
            .map(|(_, entry)| *entry)
            .collect();

        if let Some(glob_entry) = globs.first() {
            // Bind the key if it is a glob placeholder.
            if self.is_glob_subid(glob_entry.0) {
                let glob_keys: Vec<SubId> = unassigned.iter().map(|(k, _v)| (*k).clone()).collect();
                self.bind_map_glob(phase, glob_entry.0, glob_keys)?;
            }

            // Bind the value if it is a glob placeholder.
            if let Some(val_subid) = glob_entry.1.last()
                && self.is_glob_subid(val_subid)
            {
                let glob_vals: Vec<SubId> = unassigned
                    .iter()
                    .filter_map(|(_k, v)| v.last().cloned())
                    .collect();
                self.bind_map_glob(phase, val_subid, glob_vals)?;
            }
        } else if !unassigned.is_empty() {
            fail_match!("unmatched fields");
        }
        Ok(())
    }

    /// Assign every pattern entry to a distinct code entry, recording the
    /// bindings into `phase`. Returns the chosen index into `code_keys`
    /// for each entry of `entries`, positionally.
    ///
    /// Greedy first-fit is not enough here: a placeholder key matches
    /// any key at all, so the first candidate always "works" locally
    /// even when it dooms the rest of the map — a `where` guard on the
    /// key, a value that fails to match, or another pattern entry left
    /// with nothing to bind.
    ///
    /// Rather than probing during the walk, each entry's viable
    /// candidates are computed once up front. That turns the common
    /// failure — some entry matches nothing at all — into a linear scan
    /// instead of an exhaustive walk, and lets the search take the
    /// most-constrained entry first.
    fn solve_map_assignment(
        &self,
        phase: &mut Phase<'_>,
        entries: &[(&SubId, &Vec<SubId>)],
        code_keys: &[(&SubId, &Vec<SubId>)],
    ) -> Result<Vec<usize>, MatchFailed> {
        let mut budget = map_assignment_budget(entries.len(), code_keys.len());
        let candidates = self.map_entry_candidates(entries, code_keys, &mut budget)?;

        // Fewest candidates first: an entry with one possible code field
        // fixes that field before anything else gets to claim it.
        let mut order: Vec<usize> = (0..entries.len()).collect();
        order.sort_by_key(|&index| candidates[index].len());

        let relations = if matches!(phase, Phase::Second(_)) {
            self.rule
                .conditions
                .iter()
                .enumerate()
                .flat_map(|(alternative, conjunction)| {
                    conjunction.iter().flat_map(move |(lhs, conditions)| {
                        conditions.iter().filter_map(move |condition| {
                            Some(GuardRelation {
                                alternative,
                                lhs,
                                rhs: condition.relation_rhs()?,
                                condition,
                            })
                        })
                    })
                })
                .collect()
        } else {
            Vec::new()
        };
        let search = MapSearch {
            entries,
            code_keys,
            candidates,
            order,
            relations,
        };
        let mut state = MapSearchState {
            used: vec![false; code_keys.len()],
            assignment: vec![usize::MAX; entries.len()],
            budget,
        };
        if self.extend_map_assignment(phase, &search, &mut state, &GuardAlternatives::All, 0) {
            Ok(state.assignment)
        } else if state.budget == 0 {
            fail_match!("gave up assigning map fields");
        } else {
            fail_match!("no assignment of pattern fields to code fields");
        }
    }

    /// For each pattern entry, the code entries it could bind if it were
    /// the only entry in the pattern. Costs one probe per (entry, code)
    /// pair. An entry with no candidate can never match, so the whole
    /// map fails without any search at all.
    fn map_entry_candidates(
        &self,
        entries: &[(&SubId, &Vec<SubId>)],
        code_keys: &[(&SubId, &Vec<SubId>)],
        budget: &mut usize,
    ) -> Result<Vec<Vec<MapCandidate>>, MatchFailed> {
        let mut candidates = Vec::with_capacity(entries.len());
        for entry in entries {
            let mut viable = Vec::new();
            let mut undecided = Vec::new();
            for (code_index, code) in code_keys.iter().enumerate() {
                if *budget == 0 {
                    fail_match!("gave up collecting map field candidates");
                }
                *budget -= 1;
                if let Ok((verdict, alternatives)) = self.probe_map_entry(entry, code) {
                    let candidate = MapCandidate {
                        code_index,
                        alternatives,
                    };
                    match verdict {
                        GuardVerdict::Admitted => viable.push(candidate),
                        GuardVerdict::Undecided => undecided.push(candidate),
                    }
                }
            }
            // A candidate the `where` clause could not rule on is tried
            // after the ones it positively admitted, so an alternative
            // that could not be settled does not displace one that
            // could.
            viable.extend(undecided);
            if viable.is_empty() {
                fail_match!("no code field can match a pattern field");
            }
            candidates.push(viable);
        }
        Ok(candidates)
    }

    /// Depth-first walk over the pre-computed candidate lists, one
    /// pattern entry per level, taking entries in `order`.
    ///
    /// Each level binds its entry for real before descending. That
    /// matters for constraints spanning entries: a placeholder used by
    /// two entries must bind equivalent code in both, which is only
    /// checked where bindings are recorded, so `map_entry_candidates`
    /// (which probes each entry alone) cannot see it. Binding as we go
    /// rejects such a candidate at its own level instead of after a
    /// whole assignment has been built.
    ///
    /// A failed or abandoned candidate must leave no bindings behind, so
    /// the level snapshots the match once and restores it between
    /// candidates.
    ///
    /// Worst case is still combinatorial in the number of pattern
    /// entries, which is why `budget` caps the walk.
    fn extend_map_assignment(
        &self,
        phase: &mut Phase<'_>,
        search: &MapSearch<'_>,
        state: &mut MapSearchState,
        alternatives: &GuardAlternatives,
        depth: usize,
    ) -> bool {
        let Some(&entry_index) = search.order.get(depth) else {
            return true;
        };
        let entry = &search.entries[entry_index];
        let saved = match phase {
            Phase::Second(matches_out) => Some((**matches_out).clone()),
            // Nothing is recorded in the first phase, so there is
            // nothing to restore.
            Phase::First => None,
        };
        for candidate in &search.candidates[entry_index] {
            let code_index = candidate.code_index;
            if state.used[code_index] {
                continue;
            }
            if state.budget == 0 {
                return false;
            }
            state.budget -= 1;

            let mut viable = alternatives.intersect(&candidate.alternatives);
            if viable.is_empty() {
                continue;
            }
            let bound = self
                .attempt_match_map_entry(phase, entry, &search.code_keys[code_index])
                .is_ok();
            let relations_hold = bound
                && match (&*phase, &saved) {
                    (Phase::Second(matched), Some(before)) if !search.relations.is_empty() => self
                        .check_ready_map_relations(
                            &search.relations,
                            before,
                            matched,
                            &mut viable,
                            &mut state.budget,
                        ),
                    _ => true,
                };
            if relations_hold {
                state.used[code_index] = true;
                state.assignment[entry_index] = code_index;
                if self.extend_map_assignment(phase, search, state, &viable, depth + 1) {
                    return true;
                }
                state.assignment[entry_index] = usize::MAX;
                state.used[code_index] = false;
            }
            if let (Phase::Second(matches_out), Some(saved)) = (&mut *phase, &saved) {
                **matches_out = saved.clone();
            }
        }
        false
    }

    /// Check only relations made ready by this field. Earlier bindings stay
    /// equal when repeated, so already checked relations need not be rerun.
    fn check_ready_map_relations(
        &self,
        relations: &[GuardRelation<'_>],
        before: &Match,
        matched: &Match,
        viable: &mut GuardAlternatives,
        budget: &mut usize,
    ) -> bool {
        for r in relations {
            if !viable.contains(r.alternative) {
                continue;
            }
            let (Some(left), Some(right)) = (
                Self::bound_node(matched, r.lhs),
                Self::bound_node(matched, r.rhs),
            ) else {
                continue;
            };
            if Self::bound_node(before, r.lhs).is_some()
                && Self::bound_node(before, r.rhs).is_some()
            {
                continue;
            }
            if *budget == 0 {
                return false;
            }
            *budget -= 1;
            if !self.relation_holds(r.condition, left, right) {
                viable.remove(r.alternative, self.rule.conditions.len());
                if viable.is_empty() {
                    return false;
                }
            }
        }
        true
    }

    /// Non-recording test of whether `entry` could bind `code`: the key,
    /// then any `where`-clause conditions on the key, then the value.
    fn probe_map_entry(
        &self,
        entry: &(&SubId, &Vec<SubId>),
        code: &(&SubId, &Vec<SubId>),
    ) -> Result<(GuardVerdict, GuardAlternatives), MatchFailed> {
        let mut phase = Phase::First;
        self.attempt_match_map_key(&mut phase, entry.0, code.0)?;
        let guards = self.check_map_key_conditions(entry.0, code.0)?;
        self.attempt_match_pattern_lists(
            &mut phase,
            entry.1.clone().into(),
            code.1.clone().into(),
        )?;
        Ok(guards)
    }

    fn attempt_match_map_entry(
        &self,
        phase: &mut Phase<'_>,
        entry: &(&SubId, &Vec<SubId>),
        code: &(&SubId, &Vec<SubId>),
    ) -> Result<(), MatchFailed> {
        self.attempt_match_map_key(phase, entry.0, code.0)?;
        self.attempt_match_pattern_lists(phase, entry.1.clone().into(), code.1.clone().into())
    }

    fn attempt_match_map_key(
        &self,
        phase: &mut Phase<'_>,
        pattern: &SubId,
        code: &SubId,
    ) -> Result<(), MatchFailed> {
        if self.is_code_leaf(code) {
            self.attempt_match_leaf(phase, pattern, code)
        } else {
            self.attempt_match_node(phase, pattern, code)
        }
    }

    /// Keep every alternative that could still accept this key. Intersecting
    /// these sets across fields prevents mixing choices that only work under
    /// different alternatives. The complete match still checks the guard.
    fn check_map_key_conditions(
        &self,
        pattern: &SubId,
        code: &SubId,
    ) -> Result<(GuardVerdict, GuardAlternatives), MatchFailed> {
        if self.rule.conditions.is_empty() {
            return Ok((GuardVerdict::Admitted, GuardAlternatives::All));
        }
        let Some(placeholder) = self.get_placeholder_for_node(pattern) else {
            return Ok((GuardVerdict::Admitted, GuardAlternatives::All));
        };
        let mut alternatives = GuardAlternatives::empty(self.rule.conditions.len());
        let mut verdict = GuardVerdict::Undecided;
        for (index, conjunction) in self.rule.conditions.iter().enumerate() {
            let Some(conditions) = conjunction.get(placeholder.as_ref()) else {
                alternatives.insert(index);
                verdict = GuardVerdict::Admitted;
                continue;
            };
            let mut relational = false;
            let mut rejected = false;
            for condition in conditions {
                if condition.is_relational() {
                    relational = true;
                } else if self.check_condition(code, condition).is_err() {
                    rejected = true;
                    break;
                }
            }
            if !rejected {
                alternatives.insert(index);
                if !relational {
                    verdict = GuardVerdict::Admitted;
                }
            }
        }
        if alternatives.is_empty() {
            fail_match!("map key rejected by the `where` clause");
        }
        Ok((verdict, alternatives))
    }

    fn attempt_match_leaf(
        &self,
        phase: &mut Phase<'_>,
        pattern: &SubId,
        code: &SubId,
    ) -> Result<(), MatchFailed> {
        let code_expr = &code.sub_id_ref(self.code_body);
        let code_node_type = code.variant_str(self.code_body);
        let pattern_expr = pattern.sub_id_ref(self.pattern_body);
        let pattern_node_type = pattern.variant_str(self.pattern_body);

        if self.attempt_match_placeholder(pattern, code, phase)? {
            return Ok(());
        }
        // Check literals
        match (pattern_expr, code_expr) {
            (
                SubIdRef::AnyExprRef(AnyExprRef::Expr(Expr::Literal(pat_lit))),
                SubIdRef::AnyExprRef(AnyExprRef::Expr(Expr::Literal(code_lit))),
            ) => {
                // Compare Literal enums directly — they derive PartialEq,
                // and for Literal::Atom this compares interned IDs without
                // Salsa lookups. Only render to strings for error messages.
                if pat_lit == code_lit {
                    return Ok(());
                } else {
                    fail_match!(
                        "Pattern had `{}`, code had `{}`",
                        render_str(pat_lit),
                        render_str(code_lit)
                    );
                }
            }
            (
                SubIdRef::AnyExprRef(AnyExprRef::Pat(Pat::Literal(pat_lit))),
                SubIdRef::AnyExprRef(AnyExprRef::Pat(Pat::Literal(code_lit))),
            ) => {
                if pat_lit == code_lit {
                    return Ok(());
                } else {
                    fail_match!(
                        "Pattern had `{}`, code had `{}`",
                        render_str(pat_lit),
                        render_str(code_lit)
                    );
                }
            }
            (
                SubIdRef::AnyExprRef(AnyExprRef::Expr(Expr::Var(code_var))),
                SubIdRef::AnyExprRef(AnyExprRef::Expr(Expr::Var(pat_var))),
            ) => {
                self.attempt_match_var(code_var, pat_var)?;
            }
            (
                SubIdRef::AnyExprRef(AnyExprRef::Pat(Pat::Var(code_var))),
                SubIdRef::AnyExprRef(AnyExprRef::Pat(Pat::Var(pat_var))),
            ) => {
                self.attempt_match_var(code_var, pat_var)?;
            }
            (SubIdRef::Atom(pat_atom), SubIdRef::Atom(code_atom)) => {
                // Compare interned IDs directly — both are from the same
                // Salsa database, so equal IDs mean equal names. This avoids
                // two Salsa intern lookups per atom comparison.
                if pat_atom == *code_atom {
                    return Ok(());
                } else {
                    fail_match!(
                        "Pattern had atom `{}`, code had atom `{}`",
                        pat_atom.as_name(),
                        code_atom.as_name(),
                    );
                }
            }
            (SubIdRef::Var(pat_var), SubIdRef::Var(code_var)) => {
                self.attempt_match_var(code_var, &pat_var)?;
            }
            // UnaryOp and BinaryOp can be fully distinguished by variant_str.
            _ => {}
        }
        if pattern_node_type != code_node_type {
            fail_match!(
                "Pattern had `{}`, code had `{}`",
                pattern_node_type,
                code_node_type,
            );
        } else {
            Ok(())
        }
    }

    fn attempt_match_var(&self, code_var: &Var, pat_var: &Var) -> Result<(), MatchFailed> {
        // Compare interned IDs directly — avoids Salsa intern lookups.
        if pat_var == code_var {
            Ok(())
        } else {
            fail_match!(
                "Pattern had var `{}`, code had var `{}`",
                pat_var.as_name(),
                code_var.as_name(),
            );
        }
    }

    fn get_placeholder_for_node(&self, id: &SubId) -> Option<Cow<'_, SsrPlaceholder>> {
        match id {
            SubId::AnyExprId(any_expr) => self
                .placeholder_cache
                .get_placeholder(any_expr)
                .map(Cow::Borrowed),
            SubId::Atom(atom) => SsrPlaceholder::from_atom(*atom).map(Cow::Owned),
            _ => None,
        }
    }

    /// A leaf node has no children.
    fn is_code_leaf(&self, c: &SubId) -> bool {
        match c {
            SubId::AnyExprId(c) => PatternIterator::is_leaf(&self.code_body.get_any(*c)),
            _ => true,
        }
    }

    /// The range of the macro call `code_range` was expanded from, unless
    /// `code_range` lies within the call itself (a macro argument).
    ///
    /// Of the macro calls enclosing the code node, this is the innermost one
    /// written in the searched code: going inwards from the outermost call,
    /// each call that sits within the previous one is written in one of its
    /// arguments, while one that does not comes from a macro definition.
    fn macro_call_range(&self, code_range: &FileRange) -> Option<FileRange> {
        let body = self.code_body.body;
        let mut call_ranges = self.parents.iter().filter_map(|parent| match parent {
            ParentId::HirIdx(idx) if idx.body_origin == body.origin && body.is_macro(idx.idx) => {
                body.range_for_any(self.sema, idx.idx)
            }
            _ => None,
        });
        let mut call_range = call_ranges.next()?;
        for inner in call_ranges {
            if !contains(&call_range, &inner) {
                break;
            }
            call_range = inner;
        }
        (!contains(&call_range, code_range)).then_some(call_range)
    }

    fn get_code_range(&self, code: &SubId) -> Option<FileRange> {
        match code {
            SubId::AnyExprId(code) => self.code_body.body.range_for_any(self.sema, *code),
            SubId::Atom(_) => None,
            _ => None,
        }
    }

    fn pattern_iterator(&self, pattern: &SubId) -> PatternIterator {
        match pattern {
            SubId::AnyExprId(pattern) => {
                PatternIterator::new_any_expr(&self.pattern_body.get_any(*pattern))
            }
            _ => PatternIterator::default(),
        }
    }

    fn code_iterator(&self, code: &SubId) -> PatternIterator {
        match code {
            SubId::AnyExprId(code) => PatternIterator::new_any_expr(&self.code_body.get_any(*code)),
            _ => PatternIterator::default(),
        }
    }

    fn get_code_str(&self, id: &SubId) -> Cow<'static, str> {
        id.variant_str(self.code_body)
    }

    fn get_pattern_str(&self, id: &SubId) -> Cow<'static, str> {
        id.variant_str(self.pattern_body)
    }

    fn is_placeholder_expr(&self, id: &SubId) -> bool {
        match id {
            SubId::AnyExprId(any_expr_id) => match any_expr_id {
                AnyExprId::Expr(_) | AnyExprId::Pat(_) => {
                    self.placeholder_cache.is_placeholder(any_expr_id)
                }
                _ => false,
            },
            SubId::Atom(atom) => atom.is_ssr_placeholder(),
            _ => false,
        }
    }
}

/// Resolve a bound HIR node to its `NodeKind`. Position-agnostic: a tuple
/// is `Tuple` whether it appears in expression or pattern position.
/// Returns `None` for HIR variants outside the constraint vocabulary.
pub(crate) fn node_kind(body: &FoldBody, code: &SubId) -> Option<NodeKind> {
    let SubId::AnyExprId(any_expr_id) = code else {
        return None;
    };
    match body.get_any(*any_expr_id) {
        AnyExprRef::Expr(expr) => match expr {
            Expr::Literal(lit) => literal_kind(lit),
            Expr::Var(_) => Some(NodeKind::Var),
            Expr::Tuple { .. } => Some(NodeKind::Tuple),
            Expr::List { .. } => Some(NodeKind::List),
            Expr::Map { .. } => Some(NodeKind::Map),
            Expr::Binary { .. } => Some(NodeKind::Binary),
            Expr::Call { .. } => Some(NodeKind::Call),
            Expr::Closure { .. } | Expr::CaptureFun { .. } => Some(NodeKind::Fun),
            _ => None,
        },
        AnyExprRef::Pat(pat) => match pat {
            Pat::Literal(lit) => literal_kind(lit),
            Pat::Var(_) => Some(NodeKind::Var),
            Pat::Tuple { .. } => Some(NodeKind::Tuple),
            Pat::List { .. } => Some(NodeKind::List),
            Pat::Map { .. } => Some(NodeKind::Map),
            Pat::Binary { .. } => Some(NodeKind::Binary),
            _ => None,
        },
        AnyExprRef::TypeExpr(_) | AnyExprRef::Term(_) => None,
    }
}

fn literal_kind(lit: &Literal) -> Option<NodeKind> {
    match lit {
        Literal::Atom(_) => Some(NodeKind::Atom),
        Literal::Integer(_) => Some(NodeKind::Integer),
        _ => None,
    }
}

fn native_record_name_to_subids(name: &NativeRecordName) -> Vec<SubId> {
    match name {
        NativeRecordName::Anon => vec![SubId::Constant("#_".to_string())],
        NativeRecordName::Qualified { module, name } => {
            vec![module.expr_id.into(), name.expr_id.into()]
        }
    }
}

fn render_str(lit: &Literal) -> String {
    match lit {
        Literal::String(s) => s.as_string(),
        Literal::Char(c) => format!("{c}"),
        Literal::Atom(a) => a.as_string(),
        Literal::Integer(i) => format!("{}", i.value),
        Literal::Float(f) => format!("{f}"),
    }
}

/// We need to be able to walk the HIR AST, and match what is in it,
/// comparing a template and the current code.  The HIR AST is not
/// uniform, however, and some nodes in it may not bottom out in
/// something with an AnyExprId, but we still need to check that the
/// nodes match.
/// So we introduce the `SubId` enum to enumerate the possible things
/// in the HIR AST that we can match.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum SubId {
    AnyExprId(AnyExprId),
    Atom(Atom),
    Var(Var),
    UnaryOp(UnaryOp),
    BinaryOp(BinaryOp),
    MapOp(MapOp),
    // Used to mark specific syntax such as a `|` in a list, to
    // clearly separate the optional tail
    Constant(String),
}

impl SubId {
    pub fn any_expr_id(&self) -> Option<AnyExprId> {
        match self {
            SubId::AnyExprId(any_expr_id) => Some(*any_expr_id),
            _ => None,
        }
    }

    pub fn variant_str(&self, body: &FoldBody) -> Cow<'static, str> {
        match self {
            SubId::AnyExprId(e) => Cow::Borrowed(body.get_any(*e).variant_str()),
            SubId::Atom(atom) => {
                if atom.is_ssr_placeholder() {
                    Cow::Borrowed("Atom::SsrPlaceholder")
                } else {
                    Cow::Borrowed("Atom")
                }
            }
            SubId::Var(_) => Cow::Borrowed("Var"),
            SubId::UnaryOp(op) => Cow::Borrowed(match op {
                UnaryOp::Plus => "UnaryOp::Plus",
                UnaryOp::Minus => "UnaryOp::Minus",
                UnaryOp::Bnot => "UnaryOp::Bnot",
                UnaryOp::Not => "UnaryOp::Not",
            }),
            SubId::BinaryOp(op) => Cow::Borrowed(match op {
                BinaryOp::LogicOp(op) => match op {
                    LogicOp::And { lazy } => {
                        if *lazy {
                            "LogicOp::And{true}"
                        } else {
                            "LogicOp::And{false}"
                        }
                    }
                    LogicOp::Or { lazy } => {
                        if *lazy {
                            "LogicOp::Or{true}"
                        } else {
                            "LogicOp::Or{false}"
                        }
                    }
                    LogicOp::Xor => "LogicOp::Xor",
                },
                BinaryOp::ArithOp(op) => match op {
                    ArithOp::Add => "ArithOp::Add",
                    ArithOp::Mul => "ArithOp::Mul",
                    ArithOp::Sub => "ArithOp::Sub",
                    ArithOp::FloatDiv => "ArithOp::FloatDiv",
                    ArithOp::Div => "ArithOp::Div",
                    ArithOp::Rem => "ArithOp::Rem",
                    ArithOp::Band => "ArithOp::Band",
                    ArithOp::Bor => "ArithOp::Bor",
                    ArithOp::Bxor => "ArithOp::Bxor",
                    ArithOp::Bsr => "ArithOp::Bsr",
                    ArithOp::Bsl => "ArithOp::Bsl",
                },
                BinaryOp::ListOp(op) => match op {
                    ListOp::Append => "ListOp::Append",
                    ListOp::Subtract => "ListOp::Subtract",
                },
                BinaryOp::CompOp(op) => match op {
                    CompOp::Eq {
                        strict: true,
                        negated: true,
                    } => "CompOp::Eq{true,true}",
                    CompOp::Eq {
                        strict: true,
                        negated: false,
                    } => "CompOp::Eq{true,false}",
                    CompOp::Eq {
                        strict: false,
                        negated: true,
                    } => "CompOp::Eq{false,true}",
                    CompOp::Eq {
                        strict: false,
                        negated: false,
                    } => "CompOp::Eq{false,false}",
                    CompOp::Ord {
                        ordering: Ordering::Greater,
                        strict: true,
                    } => "CompOp::Ord{>,true}",
                    CompOp::Ord {
                        ordering: Ordering::Greater,
                        strict: false,
                    } => "CompOp::Ord{>,false}",
                    CompOp::Ord {
                        ordering: Ordering::Less,
                        strict: true,
                    } => "CompOp::Ord{<,true}",
                    CompOp::Ord {
                        ordering: Ordering::Less,
                        strict: false,
                    } => "CompOp::Ord{<,false}",
                },
                BinaryOp::Send => "BinaryOp::Send",
            }),
            SubId::MapOp(op) => Cow::Borrowed(match op {
                MapOp::Assoc => "MapOp::Assoc",
                MapOp::Exact => "MapOp::Exact",
            }),
            SubId::Constant(v) => Cow::Owned(v.clone()),
        }
    }

    pub fn sub_id_ref<'a>(&'a self, body: &'a FoldBody) -> SubIdRef<'a> {
        match self {
            SubId::AnyExprId(code) => SubIdRef::AnyExprRef(body.get_any(*code)),
            SubId::Atom(a) => SubIdRef::Atom(*a),
            SubId::Var(a) => SubIdRef::Var(*a),
            SubId::UnaryOp(op) => SubIdRef::UnaryOp(*op),
            SubId::BinaryOp(op) => SubIdRef::BinaryOp(*op),
            SubId::MapOp(op) => SubIdRef::MapOp(*op),
            SubId::Constant(v) => SubIdRef::Constant(v.clone()),
        }
    }
}

impl From<PatId> for SubId {
    fn from(value: PatId) -> Self {
        SubId::AnyExprId(value.into())
    }
}

impl From<ExprId> for SubId {
    fn from(value: ExprId) -> Self {
        SubId::AnyExprId(value.into())
    }
}

impl From<Atom> for SubId {
    fn from(value: Atom) -> Self {
        SubId::Atom(value)
    }
}

impl From<Var> for SubId {
    fn from(value: Var) -> Self {
        SubId::Var(value)
    }
}

impl From<&str> for SubId {
    fn from(value: &str) -> Self {
        SubId::Constant(value.to_string())
    }
}

impl From<UnaryOp> for SubId {
    fn from(value: UnaryOp) -> Self {
        SubId::UnaryOp(value)
    }
}

impl From<BinaryOp> for SubId {
    fn from(value: BinaryOp) -> Self {
        SubId::BinaryOp(value)
    }
}

impl From<MapOp> for SubId {
    fn from(value: MapOp) -> Self {
        SubId::MapOp(value)
    }
}

impl From<&MacroCallName> for SubId {
    fn from(value: &MacroCallName) -> Self {
        match value {
            MacroCallName::Var(var) => SubId::Var(*var),
            MacroCallName::Atom(atom) => SubId::Atom(*atom),
            MacroCallName::Missing => "missing".into(),
        }
    }
}

impl From<&bool> for SubId {
    fn from(value: &bool) -> Self {
        if *value {
            SubId::Constant("true".to_string())
        } else {
            SubId::Constant("false".to_string())
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SubIdRef<'a> {
    AnyExprRef(AnyExprRef<'a>),
    Atom(Atom),
    Var(Var),
    UnaryOp(UnaryOp),
    BinaryOp(BinaryOp),
    MapOp(MapOp),
    Constant(String),
}

#[derive(Debug, Clone)]
#[derive(Default)]
pub enum PatternIterator {
    List(PatternList),
    // For records and fields, we record the name and value separately
    Map(PatternMap),
    #[default]
    Leaf,
}

#[derive(Debug, Clone, Default)]
pub struct PatternList {
    children: Vec<SubId>,
    idx: usize,
}

#[derive(Debug, Clone, Default)]
pub struct PatternMap {
    prefix: PatternList,
    /// Key/value entries in source order. Deliberately a `Vec`, not a
    /// map: matching assigns pattern entries to code entries in order
    /// and keeps the first assignment that works, so the iteration
    /// order is part of the observable behaviour. Duplicate keys
    /// (`#{a => 1, a => 2}`) are distinct entries, each occurrence
    /// having its own `ExprId`.
    children: Vec<(SubId, Vec<SubId>)>,
}

impl From<Vec<SubId>> for PatternList {
    fn from(children: Vec<SubId>) -> Self {
        PatternList { children, idx: 0 }
    }
}

impl Iterator for PatternList {
    type Item = SubId;

    fn next(&mut self) -> Option<Self::Item> {
        let r = self.children.get(self.idx);
        self.idx += 1;
        r.cloned()
    }
}

impl PatternIterator {
    pub(crate) fn is_leaf(parent: &AnyExprRef) -> bool {
        matches!(
            parent,
            AnyExprRef::Expr(Expr::Missing | Expr::Literal(_))
                | AnyExprRef::Pat(Pat::Missing | Pat::Literal(_))
        )
    }

    pub fn new_any_expr(parent: &AnyExprRef) -> PatternIterator {
        match parent {
            AnyExprRef::Expr(it) => match it {
                Expr::Missing => PatternIterator::Leaf,
                Expr::Literal(_) => PatternIterator::Leaf,
                Expr::Var(var) => PatternIterator::as_pattern_list(vec![(*var).into()]),
                Expr::Match { lhs, rhs } => {
                    PatternIterator::as_pattern_list(vec![(*lhs).into(), (*rhs).into()])
                }
                Expr::Tuple { exprs } => {
                    PatternIterator::as_pattern_list(exprs.iter().map(|id| (*id).into()).collect())
                }
                Expr::List { exprs, tail } => PatternIterator::as_pattern_list(
                    exprs
                        .iter()
                        .map(|id| (*id).into())
                        .chain(iter::once("|".into()))
                        .chain(tail.iter().map(|id| (*id).into()))
                        .collect(),
                ),
                Expr::Binary { segs } => PatternIterator::as_pattern_list(
                    segs.iter().flat_map(iterate_binary_seg).collect(),
                ),
                Expr::UnaryOp { expr, op } => {
                    PatternIterator::as_pattern_list(vec![(*op).into(), (*expr).into()])
                }
                Expr::BinaryOp { lhs, rhs, op } => PatternIterator::as_pattern_list(vec![
                    (*op).into(),
                    (*lhs).into(),
                    (*rhs).into(),
                ]),
                Expr::Record {
                    name,
                    fields,
                    default_field,
                } => {
                    let mut children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, val)| (name.expr_id.into(), vec![(*val).into()]))
                        .collect();
                    if let Some(df) = default_field {
                        children.push((SubId::Constant("_".to_string()), vec![(*df).into()]));
                    }
                    PatternIterator::as_pattern_map(vec![name.expr_id.into()], children)
                }
                Expr::RecordUpdate { expr, name, fields } => PatternIterator::as_pattern_list(
                    vec![name.expr_id.into(), (*expr).into()]
                        .into_iter()
                        .chain(
                            fields
                                .iter()
                                .flat_map(|(name, val)| vec![name.expr_id.into(), (*val).into()]),
                        )
                        .collect(),
                ),
                Expr::RecordIndex { name, field } => PatternIterator::as_pattern_list(vec![
                    name.expr_id.into(),
                    field.expr_id.into(),
                ]),
                Expr::RecordField { expr, name, field } => PatternIterator::as_pattern_list(vec![
                    name.expr_id.into(),
                    field.expr_id.into(),
                    (*expr).into(),
                ]),
                Expr::NativeRecord { name, fields } => {
                    let children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, val)| (name.expr_id.into(), vec![(*val).into()]))
                        .collect();
                    PatternIterator::as_pattern_map(native_record_name_to_subids(name), children)
                }
                Expr::NativeRecordUpdate { expr, name, fields } => {
                    let mut prefix = native_record_name_to_subids(name);
                    prefix.push((*expr).into());
                    PatternIterator::as_pattern_list(
                        prefix
                            .into_iter()
                            .chain(
                                fields.iter().flat_map(|(name, val)| {
                                    vec![name.expr_id.into(), (*val).into()]
                                }),
                            )
                            .collect(),
                    )
                }
                Expr::NativeRecordField { expr, name, field } => {
                    let mut prefix = native_record_name_to_subids(name);
                    prefix.push(field.expr_id.into());
                    prefix.push((*expr).into());
                    PatternIterator::as_pattern_list(prefix)
                }
                Expr::Map { fields } => {
                    let children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, val)| ((*name).into(), vec![(*val).into()]))
                        .collect();
                    PatternIterator::as_pattern_map(vec![], children)
                }
                Expr::MapUpdate { expr, fields } => {
                    let children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, op, val)| ((*name).into(), vec![(*op).into(), (*val).into()]))
                        .collect();
                    PatternIterator::as_pattern_map(vec![(*expr).into()], children)
                }
                Expr::Catch { expr } => PatternIterator::as_pattern_list(vec![(*expr).into()]),
                Expr::MacroCall {
                    expansion: _,
                    args,
                    macro_def: _,
                    macro_name,
                } => PatternIterator::as_pattern_list(
                    iter::once(macro_name.into())
                        .chain(args.iter().map(|id| (*id).into()))
                        .collect(),
                ),
                Expr::Call { target, args } => PatternIterator::as_pattern_list({
                    let mut res = Vec::default();
                    match target {
                        CallTarget::Local { name } => res.push((*name).into()),
                        CallTarget::Remote { module, name, .. } => {
                            res.push((*module).into());
                            res.push((*name).into());
                        }
                    }
                    args.iter().for_each(|arg| res.push((*arg).into()));
                    res
                }),
                Expr::Comprehension { builder, exprs } => {
                    // The separator names the builder, so a pattern written
                    // with one kind of bracket cannot match another. Without
                    // it `[B || ..]` and `<< B || .. >>` flatten to the same
                    // list of sub-ids.
                    let (separator, bs): (SubId, Vec<SubId>) = match builder {
                        ComprehensionBuilder::List(body) => {
                            ("[||]".into(), body.iter().map(|e| (*e).into()).collect())
                        }
                        ComprehensionBuilder::Binary(e) => ("<<||>>".into(), vec![(*e).into()]),
                        ComprehensionBuilder::Map(fields) => (
                            "#{||}".into(),
                            fields
                                .iter()
                                .flat_map(|(k, v)| [(*k).into(), (*v).into()])
                                .collect(),
                        ),
                    };
                    PatternIterator::as_pattern_list(
                        bs.into_iter()
                            .chain(iter::once(separator))
                            .chain(
                                exprs
                                    .iter()
                                    .flat_map(PatternIterator::for_comprehension_expr),
                            )
                            .collect(),
                    )
                }
                Expr::Block { exprs } => {
                    PatternIterator::as_pattern_list(exprs.iter().map(|id| (*id).into()).collect())
                }
                Expr::If { clauses } => PatternIterator::as_pattern_list(
                    clauses.iter().flat_map(if_clause_iter).collect(),
                ),
                Expr::Case { expr, clauses } => PatternIterator::as_pattern_list(
                    iter::once((*expr).into())
                        .chain(clauses.iter().flat_map(cr_clause_iter))
                        .collect(),
                ),
                Expr::Receive { clauses, after } => PatternIterator::as_pattern_list(
                    clauses
                        .iter()
                        .flat_map(cr_clause_iter)
                        .chain(iter::once("after".into()))
                        .chain(after.iter().flat_map(|a| {
                            iter::once(a.timeout.into()).chain(a.exprs.iter().map(|e| (*e).into()))
                        }))
                        .collect(),
                ),
                Expr::Try {
                    exprs,
                    of_clauses,
                    catch_clauses,
                    after,
                } => PatternIterator::as_pattern_list({
                    let mut res = Vec::default();
                    exprs.iter().for_each(|e| res.push((*e).into()));
                    res.push("of".into());
                    of_clauses
                        .iter()
                        .flat_map(cr_clause_iter)
                        .for_each(|e| res.push(e));
                    res.push("catch".into());
                    catch_clauses.iter().for_each(|cc| {
                        if let Some(p) = cc.class {
                            res.push(p.into())
                        }
                        res.push(cc.reason.into());
                        if let Some(p) = cc.stack {
                            res.push(p.into())
                        }
                        cc.guards
                            .iter()
                            .for_each(|g| g.iter().for_each(|e| res.push((*e).into())));
                        cc.exprs.iter().for_each(|e| res.push((*e).into()));
                    });
                    res.push("after".into());
                    after.iter().for_each(|e| res.push((*e).into()));
                    res
                }),
                Expr::CaptureFun { target, arity } => PatternIterator::as_pattern_list({
                    let mut res = Vec::default();
                    match target {
                        CallTarget::Local { name } => res.push((*name).into()),
                        CallTarget::Remote { module, name, .. } => {
                            res.push((*module).into());
                            res.push((*name).into());
                        }
                    }
                    res.push((*arity).into());
                    res
                }),
                Expr::Closure { clauses, name } => PatternIterator::as_pattern_list(
                    name.iter()
                        .map(|n| (*n).into())
                        .chain(iter::once("clauses".into()))
                        .chain(clauses.iter().flat_map(|clause| {
                            iter::once("pats".into()).chain(
                                clause
                                    .pats
                                    .iter()
                                    .map(|p| (*p).into())
                                    .chain(iter::once("guards".into()))
                                    .chain(
                                        clause
                                            .guards
                                            .iter()
                                            .flat_map(|guard| guard.iter().map(|g| (*g).into())),
                                    )
                                    .chain(iter::once("exprs".into()))
                                    .chain(clause.exprs.iter().map(|e| (*e).into())),
                            )
                        }))
                        .collect(),
                ),
                Expr::Maybe {
                    exprs,
                    else_clauses,
                } => PatternIterator::as_pattern_list(
                    exprs
                        .iter()
                        .flat_map(|maybe_expr| match maybe_expr {
                            MaybeExpr::Cond { lhs, rhs } => vec![(*lhs).into(), (*rhs).into()],
                            MaybeExpr::Expr(expr) => vec![(*expr).into()],
                        })
                        .chain(else_clauses.iter().flat_map(cr_clause_iter))
                        .collect(),
                ),
                Expr::Paren { expr } => PatternIterator::as_pattern_list(vec![(*expr).into()]),
            },
            AnyExprRef::Pat(it) => match it {
                Pat::Missing => PatternIterator::Leaf,
                Pat::Literal(_) => PatternIterator::Leaf,
                Pat::Var(var) => PatternIterator::as_pattern_list(vec![(*var).into()]),
                Pat::Match { lhs, rhs } => {
                    PatternIterator::as_pattern_list(vec![(*lhs).into(), (*rhs).into()])
                }
                Pat::Tuple { pats } => {
                    PatternIterator::as_pattern_list(pats.iter().map(|p| (*p).into()).collect())
                }
                Pat::List { pats, tail } => PatternIterator::as_pattern_list(
                    pats.iter()
                        .chain(tail.iter())
                        .map(|id| (*id).into())
                        .collect(),
                ),
                Pat::Binary { segs } => PatternIterator::as_pattern_list(
                    segs.iter().flat_map(iterate_binary_seg).collect(),
                ),
                Pat::UnaryOp { pat, op } => {
                    PatternIterator::as_pattern_list(vec![(*op).into(), (*pat).into()])
                }
                Pat::BinaryOp { lhs, rhs, op } => PatternIterator::as_pattern_list(vec![
                    (*op).into(),
                    (*lhs).into(),
                    (*rhs).into(),
                ]), // match op first to fail fast
                Pat::Record {
                    name,
                    fields,
                    default_field,
                } => {
                    let mut children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, val)| (name.expr_id.into(), vec![(*val).into()]))
                        .collect();
                    if let Some(df) = default_field {
                        children.push((SubId::Constant("_".to_string()), vec![(*df).into()]));
                    }
                    PatternIterator::as_pattern_map(vec![name.expr_id.into()], children)
                }
                Pat::RecordIndex { name, field } => PatternIterator::as_pattern_list(vec![
                    name.expr_id.into(),
                    field.expr_id.into(),
                ]),
                Pat::NativeRecord { name, fields } => {
                    let children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, val)| (name.expr_id.into(), vec![(*val).into()]))
                        .collect();
                    PatternIterator::as_pattern_map(native_record_name_to_subids(name), children)
                }
                Pat::Map { fields } => {
                    let children: Vec<(SubId, Vec<SubId>)> = fields
                        .iter()
                        .map(|(name, val)| ((*name).into(), vec![(*val).into()]))
                        .collect();
                    PatternIterator::as_pattern_map(vec![], children)
                }
                Pat::MacroCall {
                    expansion: _,
                    args,
                    macro_def: _,
                    macro_name,
                } => PatternIterator::as_pattern_list(
                    iter::once(macro_name.into())
                        .chain(args.iter().map(|id| (*id).into()))
                        .collect(),
                ),
                Pat::Paren { pat } => PatternIterator::as_pattern_list(vec![(*pat).into()]),
            },
            AnyExprRef::TypeExpr(_) => {
                panic!("PatternIterator not implemented for TypeExpr")
            }
            AnyExprRef::Term(_) => {
                panic!("PatternIterator not implemented for Term")
            }
        }
    }

    fn as_pattern_list(children: Vec<SubId>) -> PatternIterator {
        PatternIterator::List(PatternList { children, idx: 0 })
    }

    fn as_pattern_map(prefix: Vec<SubId>, children: Vec<(SubId, Vec<SubId>)>) -> PatternIterator {
        PatternIterator::Map(PatternMap {
            prefix: PatternList {
                children: prefix,
                idx: 0,
            },
            children,
        })
    }

    fn for_comprehension_expr(cb: &ComprehensionExpr) -> Vec<SubId> {
        match cb {
            ComprehensionExpr::BinGenerator { pat, expr, strict } => {
                vec!["CBB".into(), strict.into(), (*pat).into(), (*expr).into()]
            }
            ComprehensionExpr::ListGenerator { pat, expr, strict } => {
                vec!["CBL".into(), strict.into(), (*pat).into(), (*expr).into()]
            }
            ComprehensionExpr::MapGenerator {
                key,
                value,
                expr,
                strict,
            } => {
                vec![
                    "CBM".into(),
                    strict.into(),
                    (*key).into(),
                    (*value).into(),
                    (*expr).into(),
                ]
            }
            ComprehensionExpr::Expr(expr) => vec![(*expr).into()],
            ComprehensionExpr::Zip(exprs) => exprs
                .iter()
                .flat_map(|id| {
                    iter::once("ZIP".into()).chain(PatternIterator::for_comprehension_expr(id))
                })
                .collect(),
        }
    }
}

fn if_clause_iter(ifc: &IfClause) -> Vec<SubId> {
    ifc.guards
        .iter()
        .flat_map(|g| g.iter().map(|e| (*e).into()))
        .chain(iter::once("exprs".into()))
        .chain(ifc.exprs.iter().map(|e| (*e).into()))
        .collect()
}

fn cr_clause_iter(cr: &CRClause) -> Vec<SubId> {
    iter::once(cr.pat.into())
        .chain(iter::once("guards".into()))
        .chain(cr.guards.iter().flat_map(|g| g.iter().map(|e| (*e).into())))
        .chain(iter::once("exprs".into()))
        .chain(cr.exprs.iter().map(|e| (*e).into()))
        .collect()
}

fn iterate_binary_seg<Id>(s: &BinarySeg<Id>) -> Vec<SubId>
where
    SubId: From<Id>,
    Id: Copy,
{
    iter::once(s.elem.into())
        .chain(s.size.into_iter().map(|id| id.into()))
        .collect()
}

/// Validate the usage of glob placeholders (`_@@Name`) in an SSR rule.
///
/// Globs are only allowed as direct elements of a "sequence position":
/// `Tuple.exprs`, `List.exprs`, `Block.exprs`, `Call.args`, and
/// clause body `exprs` inside `Closure`, `Case`, `Receive`, `If`,
/// `Try`, and `Maybe` (and the corresponding `Pat` variants). At most
/// two globs per sequence are permitted — two globs allow matching an
/// element at an arbitrary position within a list with possibly-empty
/// prefix and suffix (lazy-first semantics). Globs are forbidden
/// inside `where` clauses entirely. Any violation surfaces as an
/// `SsrError` so the rule fails to parse rather than silently
/// producing wrong matches.
pub(crate) fn validate_glob_usage(
    ssr_body: &hir::SsrBody,
    pattern_body: &FoldBody,
    cache: &PlaceholderCache,
) -> Result<(), crate::SsrError> {
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };
    let body = pattern_body.body;
    let pattern = &ssr_body.pattern;

    // Walk the pattern's expr and pat trees, collecting each glob with
    // its immediate parent. `ctx.parents` ends with the current item, so
    // the parent is the second-to-last entry (when present).
    let mut globs: Vec<(AnyExprId, Option<AnyExprId>)> = Vec::new();
    let mut collect = |ctx: &hir::fold::AnyCallBackCtx| {
        if cache.is_glob(&ctx.item_id) {
            let parent_id = if ctx.parents.len() >= 2 {
                match ctx.parents[ctx.parents.len() - 2] {
                    ParentId::HirIdx(idx) => Some(idx.idx),
                    _ => None,
                }
            } else {
                None
            };
            globs.push((ctx.item_id, parent_id));
        }
    };
    FoldCtx::fold_expr(strategy, body, pattern.expr, (), &mut |(), ctx| {
        collect(&ctx);
    });
    FoldCtx::fold_pat(strategy, body, pattern.pat, (), &mut |(), ctx| {
        collect(&ctx);
    });

    // Validate placements and tally glob counts.
    // A map glob *entry* is any map field where at least the key or
    // value is a glob.  A single entry like `_@@K => _@@V` has two
    // glob placeholders but counts as one entry.  We track which field
    // indices contain globs per map parent and reject when more than
    // one distinct field has a glob (the matching code only processes
    // the first glob entry).
    //
    // For sequence globs we tally positions per *sub-sequence*, not per
    // HIR parent: a single parent (e.g. `case`, `try`, `receive`,
    // comprehension) can own several independent sub-sequences (one per
    // clause body, the comprehension builder vs. its guards, ...). The
    // two-glob constraint applies within a single sub-sequence, so we
    // key on the sub-sequence (identified by the id of its first
    // element) rather than the parent. This avoids comparing positions
    // from non-comparable index spaces.
    let mut seq_glob_positions: FxHashMap<AnyExprId, Vec<usize>> = FxHashMap::default();
    let mut map_glob_fields: FxHashMap<AnyExprId, FxHashSet<usize>> = FxHashMap::default();
    for (glob_id, parent_id) in &globs {
        let Some(parent_id) = parent_id else {
            return Err(crate::SsrError::new(
                "glob placeholder must appear inside a sequence \
                 (tuple, list, block, or call args), not at the top level"
                    .to_string(),
            ));
        };
        match glob_role(body, *parent_id, *glob_id) {
            GlobRole::Sequence => {
                let (seq_id, pos) = glob_position_in_sequence(body, *parent_id, *glob_id)
                    .unwrap_or((*parent_id, 0));
                seq_glob_positions.entry(seq_id).or_default().push(pos);
            }
            GlobRole::MapKey | GlobRole::MapValue => {
                if let Some(idx) = map_field_index_for_glob(body, *parent_id, *glob_id) {
                    map_glob_fields.entry(*parent_id).or_default().insert(idx);
                }
            }
            GlobRole::Forbidden => {
                return Err(crate::SsrError::new(
                    "glob placeholder not allowed in this position; \
                     globs are only allowed in tuple/list/block elements, \
                     call arguments, map fields, and clause bodies"
                        .to_string(),
                ));
            }
        }
    }
    for positions in seq_glob_positions.values() {
        let count = positions.len();
        if count > 2 {
            return Err(crate::SsrError::new(format!(
                "at most two glob placeholders allowed per sequence (found {count})"
            )));
        }
        if count == 2 {
            let (first, last) = (
                positions[0].min(positions[1]),
                positions[0].max(positions[1]),
            );
            if last - first < 2 {
                return Err(crate::SsrError::new(
                    "two glob placeholders must have at least one \
                     fixed element between them"
                        .to_string(),
                ));
            }
        }
    }
    if let Some((_, fields)) = map_glob_fields.iter().find(|(_, s)| s.len() > 1) {
        let count = fields.len();
        return Err(crate::SsrError::new(format!(
            "at most one glob entry allowed per map (found {count})"
        )));
    }

    validate_map_glob_entries(pattern_body, cache)?;

    // Reject any glob anywhere in `where` clauses.
    if let Some(where_clause) = &ssr_body.where_clause {
        for conjunction in where_clause {
            for guard_expr_id in conjunction {
                let found =
                    FoldCtx::fold_expr(strategy, body, *guard_expr_id, false, &mut |acc, ctx| {
                        acc || cache.is_glob(&ctx.item_id)
                    });
                if found {
                    return Err(crate::SsrError::new(
                        "glob placeholder not allowed in `where` clause".to_string(),
                    ));
                }
            }
        }
    }

    Ok(())
}

/// Validate map glob entries.
///
/// A map glob entry is any map field where at least one of the key or
/// value is a glob placeholder.  The allowed forms are:
///
///   `#{_@@K => _@@V}` — bind remaining keys and values as parallel globs
///   `#{_@@K => _}`    — bind keys, don't-care values
///   `#{_ => _@@V}`    — don't-care keys, bind values
///   `#{_@@_ => _}`    — absorb extras
///
/// In every case the non-glob side must be bare underscore (`_`).
/// Rejected: `#{_@@K => _@V}`, `#{_@@K => literal}`, `#{a => _@@V}`.
fn validate_map_glob_entries(
    pattern_body: &FoldBody,
    cache: &PlaceholderCache,
) -> Result<(), crate::SsrError> {
    let body = pattern_body.body;

    let is_bare_underscore_expr =
        |id: &ExprId| -> bool { matches!(&body.exprs[*id], Expr::Var(var) if var.is_anonymous()) };

    let check_expr_pair = |key_id: &ExprId, val_id: &ExprId| -> Result<(), crate::SsrError> {
        let key_is_glob = cache.is_glob(&AnyExprId::Expr(*key_id));
        let val_is_glob = cache.is_glob(&AnyExprId::Expr(*val_id));

        if !key_is_glob && !val_is_glob {
            return Ok(());
        }

        if key_is_glob && !val_is_glob && !is_bare_underscore_expr(val_id) {
            return Err(crate::SsrError::new(
                "in a map glob entry, the non-glob side must be \
                     bare underscore (`_`) or a glob placeholder (`_@@Name`)"
                    .to_string(),
            ));
        }
        if val_is_glob && !key_is_glob && !is_bare_underscore_expr(key_id) {
            return Err(crate::SsrError::new(
                "in a map glob entry, the non-glob side must be \
                     bare underscore (`_`) or a glob placeholder (`_@@Name`)"
                    .to_string(),
            ));
        }
        Ok(())
    };

    // Check Expr::Map and Expr::MapUpdate fields.
    for (expr_id, _) in body.exprs.iter() {
        match &pattern_body[expr_id] {
            Expr::Map { fields } => {
                for (key_id, val_id) in fields {
                    check_expr_pair(key_id, val_id)?;
                }
            }
            Expr::MapUpdate { fields, .. } => {
                for (key_id, _op, val_id) in fields {
                    check_expr_pair(key_id, val_id)?;
                }
            }
            _ => {}
        }
    }

    // Check Pat::Map fields in the pattern pat tree.
    for (pat_id, _) in body.pats.iter() {
        if let Pat::Map { fields } = &pattern_body[pat_id] {
            for (key_id, val_id) in fields {
                let key_is_glob = cache.is_glob(&AnyExprId::Expr(*key_id));
                let val_is_glob = cache.is_glob(&AnyExprId::Pat(*val_id));

                if !key_is_glob && !val_is_glob {
                    continue;
                }

                if key_is_glob && !val_is_glob {
                    match &body.pats[*val_id] {
                        Pat::Var(var) if var.is_anonymous() => {}
                        _ => {
                            return Err(crate::SsrError::new(
                                "in a map glob entry, the non-glob side must be \
                                 bare underscore (`_`) or a glob placeholder (`_@@Name`)"
                                    .to_string(),
                            ));
                        }
                    }
                }
                if val_is_glob && !key_is_glob && !is_bare_underscore_expr(key_id) {
                    return Err(crate::SsrError::new(
                        "in a map glob entry, the non-glob side must be \
                         bare underscore (`_`) or a glob placeholder (`_@@Name`)"
                            .to_string(),
                    ));
                }
            }
        }
    }

    Ok(())
}

/// Role a child plays in its parent HIR node, from the perspective of
/// glob-placement validation.
enum GlobRole {
    /// Direct element of a sequence position (tuple/list/block/call
    /// args/clause body exprs).
    Sequence,
    /// Key of a map field — globs here absorb remaining unmatched entries.
    MapKey,
    /// Value of a map field — allowed when the key is a glob or bare
    /// `_` (validated in `validate_map_glob_entries`).
    MapValue,
    /// Any other slot — globs are forbidden here.
    Forbidden,
}

fn glob_role(body: &Body, parent_id: AnyExprId, glob_id: AnyExprId) -> GlobRole {
    match (parent_id, glob_id) {
        (AnyExprId::Expr(p), AnyExprId::Expr(g)) => match &body.exprs[p] {
            Expr::Tuple { exprs } if exprs.contains(&g) => GlobRole::Sequence,
            Expr::List { exprs, .. } if exprs.contains(&g) => GlobRole::Sequence,
            Expr::Block { exprs } if exprs.contains(&g) => GlobRole::Sequence,
            Expr::Call { args, .. } if args.contains(&g) => GlobRole::Sequence,
            Expr::Closure { clauses, .. } if clauses.iter().any(|c| c.exprs.contains(&g)) => {
                GlobRole::Sequence
            }
            Expr::Case { clauses, .. } if clauses.iter().any(|c| c.exprs.contains(&g)) => {
                GlobRole::Sequence
            }
            Expr::Receive { clauses, after } => {
                if clauses.iter().any(|c| c.exprs.contains(&g))
                    || after.as_ref().is_some_and(|a| a.exprs.contains(&g))
                {
                    GlobRole::Sequence
                } else {
                    GlobRole::Forbidden
                }
            }
            Expr::If { clauses } if clauses.iter().any(|c| c.exprs.contains(&g)) => {
                GlobRole::Sequence
            }
            Expr::Try {
                exprs,
                of_clauses,
                catch_clauses,
                after,
            } => {
                if exprs.contains(&g)
                    || of_clauses.iter().any(|c| c.exprs.contains(&g))
                    || catch_clauses.iter().any(|c| c.exprs.contains(&g))
                    || after.contains(&g)
                {
                    GlobRole::Sequence
                } else {
                    GlobRole::Forbidden
                }
            }
            Expr::Maybe { else_clauses, .. }
                if else_clauses.iter().any(|c| c.exprs.contains(&g)) =>
            {
                GlobRole::Sequence
            }
            Expr::Comprehension { builder, exprs } => {
                let in_builder =
                    matches!(builder, ComprehensionBuilder::List(es) if es.contains(&g));
                let in_guard = exprs
                    .iter()
                    .any(|ce| matches!(ce, ComprehensionExpr::Expr(e) if *e == g));
                if in_builder || in_guard {
                    GlobRole::Sequence
                } else {
                    GlobRole::Forbidden
                }
            }
            Expr::Map { fields } => {
                if fields.iter().any(|(k, _)| *k == g) {
                    GlobRole::MapKey
                } else if fields.iter().any(|(_, v)| *v == g) {
                    GlobRole::MapValue
                } else {
                    GlobRole::Forbidden
                }
            }
            Expr::MapUpdate { fields, .. } => {
                if fields.iter().any(|(k, _, _)| *k == g) {
                    GlobRole::MapKey
                } else if fields.iter().any(|(_, _, v)| *v == g) {
                    GlobRole::MapValue
                } else {
                    GlobRole::Forbidden
                }
            }
            _ => GlobRole::Forbidden,
        },
        (AnyExprId::Pat(p), AnyExprId::Pat(g)) => match &body.pats[p] {
            Pat::Tuple { pats } if pats.contains(&g) => GlobRole::Sequence,
            Pat::List { pats, .. } if pats.contains(&g) => GlobRole::Sequence,
            Pat::Map { fields } if fields.iter().any(|(_, v)| *v == g) => GlobRole::MapValue,
            _ => GlobRole::Forbidden,
        },
        // Pat::Map keys are ExprId, so a glob key has an Expr id
        // inside a Pat parent.
        (AnyExprId::Pat(p), AnyExprId::Expr(g)) => match &body.pats[p] {
            Pat::Map { fields } if fields.iter().any(|(k, _)| *k == g) => GlobRole::MapKey,
            _ => GlobRole::Forbidden,
        },
        _ => GlobRole::Forbidden,
    }
}

/// Return the field index of the map entry that contains `glob_id`,
/// either as a key or as a value, within the map at `parent_id`.
fn map_field_index_for_glob(
    body: &Body,
    parent_id: AnyExprId,
    glob_id: AnyExprId,
) -> Option<usize> {
    match (parent_id, glob_id) {
        (AnyExprId::Expr(p), AnyExprId::Expr(g)) => match &body.exprs[p] {
            Expr::Map { fields } => fields.iter().position(|(k, v)| *k == g || *v == g),
            Expr::MapUpdate { fields, .. } => {
                fields.iter().position(|(k, _, v)| *k == g || *v == g)
            }
            _ => None,
        },
        (AnyExprId::Pat(p), AnyExprId::Expr(g)) => {
            if let Pat::Map { fields } = &body.pats[p] {
                fields.iter().position(|(k, _)| *k == g)
            } else {
                None
            }
        }
        (AnyExprId::Pat(p), AnyExprId::Pat(g)) => {
            if let Pat::Map { fields } = &body.pats[p] {
                fields.iter().position(|(_, v)| *v == g)
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Return the `(sub_sequence_id, position)` of `glob_id` within its
/// parent's child sequence. Mirrors the sequence-position cases from
/// `glob_role` so it covers exactly the same HIR variants.
///
/// `sub_sequence_id` identifies the specific flat sub-sequence the glob
/// lives in — keyed by the id of that sub-sequence's first element. A
/// single parent can own several independent sub-sequences (e.g. one per
/// `case`/`receive`/`if`/`try`/`maybe` clause body, or a comprehension's
/// builder vs. its guards), and globs in distinct sub-sequences must not
/// be compared against each other.
fn glob_position_in_sequence(
    body: &Body,
    parent_id: AnyExprId,
    glob_id: AnyExprId,
) -> Option<(AnyExprId, usize)> {
    let find_expr = |seq: &[ExprId], g: ExprId| -> Option<(AnyExprId, usize)> {
        let pos = seq.iter().position(|e| *e == g)?;
        let first = *seq.first()?;
        Some((AnyExprId::Expr(first), pos))
    };
    let find_pat = |seq: &[PatId], g: PatId| -> Option<(AnyExprId, usize)> {
        let pos = seq.iter().position(|p| *p == g)?;
        let first = *seq.first()?;
        Some((AnyExprId::Pat(first), pos))
    };
    match (parent_id, glob_id) {
        (AnyExprId::Expr(p), AnyExprId::Expr(g)) => match &body.exprs[p] {
            Expr::Tuple { exprs } => find_expr(exprs, g),
            Expr::List { exprs, .. } => find_expr(exprs, g),
            Expr::Block { exprs } => find_expr(exprs, g),
            Expr::Call { args, .. } => find_expr(args, g),
            Expr::Closure { clauses, .. } => clauses.iter().find_map(|c| find_expr(&c.exprs, g)),
            Expr::Case { clauses, .. } => clauses.iter().find_map(|c| find_expr(&c.exprs, g)),
            Expr::Receive { clauses, after } => clauses
                .iter()
                .find_map(|c| find_expr(&c.exprs, g))
                .or_else(|| after.as_ref().and_then(|a| find_expr(&a.exprs, g))),
            Expr::If { clauses } => clauses.iter().find_map(|c| find_expr(&c.exprs, g)),
            Expr::Try {
                exprs,
                of_clauses,
                catch_clauses,
                after,
            } => find_expr(exprs, g)
                .or_else(|| of_clauses.iter().find_map(|c| find_expr(&c.exprs, g)))
                .or_else(|| catch_clauses.iter().find_map(|c| find_expr(&c.exprs, g)))
                .or_else(|| find_expr(after, g)),
            Expr::Maybe { else_clauses, .. } => {
                else_clauses.iter().find_map(|c| find_expr(&c.exprs, g))
            }
            Expr::Comprehension { builder, exprs } => {
                let in_builder = if let ComprehensionBuilder::List(es) = builder {
                    find_expr(es, g)
                } else {
                    None
                };
                in_builder.or_else(|| {
                    // Find `g`'s position among the guard exprs, keyed by the
                    // first guard expr, without collecting into a `Vec`.
                    let mut guards = exprs.iter().filter_map(|ce| match ce {
                        ComprehensionExpr::Expr(e) => Some(*e),
                        _ => None,
                    });
                    let first = guards.next()?;
                    let pos = if first == g {
                        0
                    } else {
                        guards.position(|e| e == g)? + 1
                    };
                    Some((AnyExprId::Expr(first), pos))
                })
            }
            _ => None,
        },
        (AnyExprId::Pat(p), AnyExprId::Pat(g)) => match &body.pats[p] {
            Pat::Tuple { pats } => find_pat(pats, g),
            Pat::List { pats, .. } => find_pat(pats, g),
            _ => None,
        },
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use elp_ide_db::elp_base_db::FileId;
    use elp_ide_db::elp_base_db::FileRange;
    use elp_syntax::TextRange;

    use super::*;

    #[test]
    fn map_assignment_budget_caps_oversized_maps() {
        use elp_ide_db::elp_base_db::assert_eq_expected;

        let expected_budget = MAP_ASSIGNMENT_BUDGET_CEILING;
        let code_keys = MAP_ASSIGNMENT_BUDGET_CEILING + 1;
        assert_eq_expected!(expected_budget, map_assignment_budget(1, code_keys));
        assert_eq_expected!(expected_budget, map_assignment_budget(0, code_keys));
    }

    fn dummy_range() -> FileRange {
        FileRange {
            file_id: FileId::from_raw(0u32),
            range: TextRange::new(0.into(), 1.into()),
        }
    }

    #[test]
    fn ssr_source_elements_retain_unavailable_positions() {
        use elp_ide_db::RootDatabase;
        use elp_ide_db::elp_base_db::assert_eq_expected;

        let db = RootDatabase::default();
        let sema = Semantic::new(&db);
        let binding = PlaceholderMatch::Glob {
            range: None,
            code_ids: vec![
                SubId::Constant("synthetic".to_string()),
                SubId::Constant("also_synthetic".to_string()),
            ],
            inner_matches: SsrMatches::default(),
        };
        assert_eq_expected!(
            vec![(None, None), (None, None)],
            binding.source_elements(&sema, None)
        );
        let empty = PlaceholderMatch::Glob {
            range: Some(dummy_range()),
            code_ids: Vec::new(),
            inner_matches: SsrMatches::default(),
        };
        assert!(empty.source_elements(&sema, None).is_empty());
        assert_eq_expected!(Some(dummy_range()), empty.file_range());
    }

    #[test]
    fn placeholder_match_single_accessors() {
        let code_id = SubId::Constant("a".to_string());
        let m = PlaceholderMatch::single(dummy_range(), code_id.clone());

        assert!(!m.is_glob());
        assert_eq!(m.code_id(), Some(&code_id));
        assert_eq!(m.code_ids(), None);
        assert_eq!(m.file_range(), Some(dummy_range()));
        assert_eq!(m.range(), Some(dummy_range().range));
        assert_eq!(m.inner_matches().matches.len(), 0);
    }

    #[test]
    fn placeholder_match_glob_accessors() {
        // Pre-construct a Glob to lock the enum surface, even though
        // the matching engine does not produce Glob bindings yet.
        let code_ids = vec![
            SubId::Constant("a".to_string()),
            SubId::Constant("b".to_string()),
        ];
        let m = PlaceholderMatch::Glob {
            range: Some(dummy_range()),
            code_ids: code_ids.clone(),
            inner_matches: SsrMatches::default(),
        };

        assert!(m.is_glob());
        assert_eq!(m.code_id(), None);
        assert_eq!(m.code_ids(), Some(code_ids.as_slice()));
        assert_eq!(m.file_range(), Some(dummy_range()));
    }

    #[test]
    fn placeholder_match_take_inner_matches() {
        let mut m = PlaceholderMatch::single(dummy_range(), SubId::Constant("a".to_string()));
        let inner = m.take_inner_matches();
        assert_eq!(inner.matches.len(), 0);
        // Re-takeable, returns a fresh empty SsrMatches.
        assert_eq!(m.take_inner_matches().matches.len(), 0);
    }
}
