/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Structural Search and Replace
//!
//! Allows searching the AST for code that matches one or more
//! patterns and then replacing that code based on a template.

// Note: not all parts of the feature are currently implemented, but
// this is what we are aiming for.

// Feature: Structural Search and Replace
//
// Search and replace with named wildcards that will match any
// expression, type, path, pattern or item.  The syntax for a
// structural search replace command is `ssr: <search_pattern> ==>>
// <replace_pattern>.`.  A `_@<name>` placeholder in the search pattern
// will match any AST node and `_@<name>` will reference it in the
// replacement.  Within a macro call, a placeholder will match up
// until whatever token follows the placeholder.
//
// Glob placeholders, written `_@@<name>`, match zero-or-more sibling
// elements within an ordered sequence — tuple elements, list elements,
// block expressions, call arguments, or clause body expressions
// (closures, case/receive/if/try) — à la Erlang Merl. At most one
// glob is permitted per sequence. In maps, a glob entry absorbs
// unmatched fields; the allowed forms are:
//   `#{_@@K => _@@V}` — bind remaining keys and values as parallel globs
//   `#{_@@K => _}`    — bind keys, don't-care values
//   `#{_ => _@@V}`    — don't-care keys, bind values
//   `#{_@@_ => _}`    — absorb extras
// Globs are not allowed in records or `where`-clause guards. When the
// same glob name appears in two sequences, both bindings must be
// element-wise equivalent. Globs are matching-only today (no
// template-side support).
//
// Map and record entries are unordered in Erlang, but SSR visits them
// in source order and keeps the first assignment of pattern entries to
// code entries that succeeds — a node yields at most one match, never
// one per possible assignment. A pattern whose key is a placeholder
// (`#{_@K => _@V, _@@Rest => _}`) therefore binds the first entry that
// lets the rest of the pattern match, including its `where` clause,
// rather than the first entry the key alone happens to fit. A repeated
// key (`#{a => 1, a => 2}`) is two entries, not one.
//
// ```erlang
// // ssr: {a, _@@Rest} matches {a, b, c, d}; Rest binds to [b, c, d]
// // ssr: foo(_@@Args) matches foo(1, 2, 3); Args binds to [1, 2, 3]
// // ssr: #{tag => error, _@@K => _@@V} matches #{tag => error, a => 1};
// //      K binds to [a], V binds to [1]
// ```
//
// The scope of the search / replace will be restricted to the current
// selection if any, otherwise it will apply to the whole workspace.
//
// Available via the command `elp.ssr`.
//
// ```erlang
// // Using structural search replace command [ssr: foo(_@A, _@B) ==>> foo(_@B, _@A)]
//
// // BEFORE
// foo(Y + 5, Z)
//
// // AFTER
// foo(Z, Y + 5)
// ```
//
// |===
// | Editor  | Action Name
//
// | VS Code | **elp: Structural Search Replace**
// |===
//
// Also available as an assist, by writing a comment containing the structural
// search and replace rule. You will only see the assist if the comment can
// be parsed as a valid structural search and replace rule.
//
// ```erlang
// %% Place the cursor on the line below to see the assist 💡.
// %% ssr: foo(_@A, _@B) ==>> foo(_@B, _@A).
// ```

use std::sync::Arc;

use elp_ide_db::RootDatabase;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::elp_base_db::SourceDatabase;
use elp_syntax::AstNode;
use elp_syntax::SyntaxNode;
use elp_syntax::TextRange;
use elp_syntax::ast;
use elp_syntax::ast::CompOp;
use elp_syntax::ast::UnaryOp;
use fxhash::FxHashMap;
use hir::AnyExprId;
use hir::AnyExprRef;
use hir::Atom;
use hir::Body;
use hir::BodySourceMap;
use hir::CallTarget;
use hir::Expr;
use hir::ExprId;
use hir::FoldBody;
use hir::FormIdx;
use hir::InFile;
use hir::InSsr;
use hir::Literal;
use hir::Name;
use hir::On;
use hir::Pat;
use hir::Semantic;
use hir::SsrBody;
use hir::SsrPatternIds;
use hir::SsrSource;
use hir::db::DefDatabase;
use hir::fold::AnyCallBack;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;
use hir::fold::fold_body;
use hir::fold::fold_file;
use hir::fold::fold_file_functions;
use hir::known;
use strum::AsRefStr;
use strum::EnumIter;
use strum::EnumString;

#[macro_use]
mod errors;

mod matching;
mod nester;
mod search;
#[cfg(test)]
mod tests;

pub use errors::SsrError;
use hir::Strategy;
use hir::StringVariant;
use hir::Var;
pub use matching::Match;
pub use matching::MatchFailureReason;
pub use matching::PlaceholderMatch;
use matching::SsrPlaceholder;
pub use matching::SubId;

// ---------------------------------------------------------------------

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SsrSearchScope {
    WholeFile(FileId),
    FunctionsOnly(FileId),
}

impl SsrSearchScope {
    pub fn fold<'a, T>(
        &self,
        sema: &Semantic,
        strategy: Strategy,
        initial: T,
        callback: AnyCallBack<'a, T>,
        form_callback: &'a mut dyn FnMut(T, On, FormIdx) -> T,
    ) -> T {
        match &self {
            SsrSearchScope::WholeFile(file_id) => {
                fold_file(sema, strategy, *file_id, initial, callback, form_callback)
            }
            SsrSearchScope::FunctionsOnly(file_id) => {
                fold_file_functions(sema, strategy, *file_id, initial, callback)
            }
        }
    }
}

pub fn match_pattern(
    sema: &Semantic,
    strategy: Strategy,
    pattern: &str,
    scope: SsrSearchScope,
) -> SsrMatches {
    let pattern = SsrRule::parse_str(sema.db, pattern).expect("could not parse SSR pattern");
    let mut match_finder = MatchFinder::in_context(sema, strategy, scope);
    match_finder.debug_print = false;
    match_finder.add_search_pattern(pattern);
    let matches: SsrMatches = match_finder.matches().flattened();
    matches
}

pub fn match_pattern_in_file(
    sema: &Semantic,
    strategy: Strategy,
    file_id: FileId,
    pattern: &str,
) -> SsrMatches {
    match_pattern(sema, strategy, pattern, SsrSearchScope::WholeFile(file_id))
}

pub fn match_pattern_in_file_functions(
    sema: &Semantic,
    strategy: Strategy,
    file_id: FileId,
    pattern: &str,
) -> SsrMatches {
    match_pattern(
        sema,
        strategy,
        pattern,
        SsrSearchScope::FunctionsOnly(file_id),
    )
}

pub fn is_placeholder_a_var_from_body(body: &Body, m: &PlaceholderMatch) -> bool {
    let Some(code_id) = m.code_id() else {
        return false;
    };
    match code_id {
        SubId::AnyExprId(AnyExprId::Expr(expr_id)) => {
            matches!(body.exprs[*expr_id], Expr::Var(_))
        }
        SubId::AnyExprId(AnyExprId::Pat(pat_id)) => {
            matches!(body.pats[*pat_id], Pat::Var(_))
        }
        SubId::Var(_) => true,
        _ => false,
    }
}

pub fn is_placeholder_a_var_from_sema_and_match(
    sema: &Semantic,
    overall_match: &Match,
    m: &PlaceholderMatch,
) -> bool {
    overall_match
        .matched_node_body
        .get_body(sema)
        .is_some_and(|body_arc| {
            let body = body_arc.as_ref();
            is_placeholder_a_var_from_body(body, m)
        })
}

// ---------------------------------------------------------------------

// A structured search replace rule. Create by calling `parse` on a str.

#[derive(Debug)]
pub struct SsrRule {
    parsed_rule: Arc<SsrBody>,
    /// `where`-clause conditions in Erlang-guard disjunctive normal form.
    /// Outer `Vec` is `;`-separated alternatives (OR); inner map gathers
    /// `,`-separated conjuncts (AND) keyed by placeholder. Empty outer
    /// `Vec` means the rule had no `where` clause — match unconditionally.
    conditions: Vec<Conjunction>,
}

/// One AND-group of conditions in a `where` clause — i.e. one
/// `;`-separated alternative. Multiple conditions on the same
/// placeholder within a `Conjunction` are AND-ed at match time.
pub(crate) type Conjunction = FxHashMap<SsrPlaceholder, Vec<Condition>>;

/// A possible condition extracted from the ssr rule `where` clause.
///
/// `Literal` comes from `_@X == lit` (and `=:=`, `/=`, `=/=`) forms.
/// `Kind` comes from `is_<kind>(_@X)` BIF calls and the SSR-only
/// `is_var(_@X)` / `is_call(_@X)` predicates.
/// `Not` wraps either above when the source had `not is_<kind>(_@X)`
/// (or `=/=` for literals).
#[derive(Debug)]
pub enum Condition {
    Literal(GuardLiteral),
    Not(Box<Condition>),
    Kind(NodeKind),
}

impl Condition {
    /// Whether the condition compares its subject against another
    /// placeholder rather than against a value the rule fixes. Such a
    /// condition says nothing about a candidate node on its own: it
    /// needs the other placeholder's binding, so only a caller holding
    /// the whole match can evaluate it.
    pub(crate) fn is_relational(&self) -> bool {
        match self {
            Condition::Literal(GuardLiteral::Var(var)) => SsrPlaceholder::from_var(*var).is_some(),
            Condition::Literal(GuardLiteral::Literal(Literal::Atom(atom))) => {
                SsrPlaceholder::from_atom(*atom).is_some()
            }
            Condition::Literal(GuardLiteral::Literal(_)) => false,
            Condition::Not(condition) => condition.is_relational(),
            Condition::Kind(_) => false,
        }
    }
}

/// HIR node kinds usable in `where is_<kind>(_@X)` guard clauses. The
/// snake_case spellings double as the Erlang BIF names — except for
/// `Var` and `Call`, which have no native BIF and are SSR-only
/// extension predicates spelled `is_var` / `is_call` (local calls,
/// no `erlang:` prefix).
#[derive(
    Clone, Copy, Debug, PartialEq, Eq, Hash, AsRefStr, EnumString, EnumIter
)]
#[strum(serialize_all = "snake_case")]
pub enum NodeKind {
    Atom,
    Integer,
    Fun,
    List,
    Tuple,
    Map,
    Binary,
    Call,
    Var,
}

impl SsrRule {
    #[allow(unused)] // Used in tests
    pub(crate) fn tree_print(&self) -> String {
        self.parsed_rule.tree_print()
    }

    fn parse_ssr_source(db: &dyn DefDatabase, ssr_source: SsrSource) -> Result<SsrRule, SsrError> {
        if let Some((ssr_body, source_map)) = db.ssr_body_with_source(ssr_source) {
            // Using a `FoldBody` with invisible parens is fine for
            // conditions, because either way we only check a
            // placeholder when we actually see one, and we do not
            // want to worry about parens in evaluating the
            // conditions.
            let body = fold_body(
                Strategy {
                    macros: MacroStrategy::Expand,
                    parens: ParenStrategy::InvisibleParens,
                },
                &ssr_body.body,
            );
            let conditions = SsrRule::make_conditions(&ssr_body, &body, &source_map)?;
            // Reject malformed glob-placeholder usage at parse time so
            // bad patterns surface as a clear error instead of silently
            // mis-matching.
            let placeholder_cache = matching::PlaceholderCache::build(&body);
            matching::validate_glob_usage(&ssr_body, &body, &placeholder_cache)?;
            placeholder_cache.validate_where_bindings(&ssr_body, &body)?;
            Ok(SsrRule {
                parsed_rule: ssr_body.clone(),
                conditions,
            })
        } else {
            Err(SsrError("Could not lower rule".to_string()))
        }
    }

    pub fn parse_str(db: &dyn DefDatabase, pattern_str: &str) -> Result<SsrRule, SsrError> {
        let ssr_source = db.ssr(Arc::from(pattern_str));
        Self::parse_ssr_source(db, ssr_source)
    }

    /// The `where` clause is lowered as HIR guards.
    /// Process these and turn them into something we can easily check
    /// when matching. Two condition shapes are supported, both
    /// keyed by the placeholder they restrict, AND-ed when more than
    /// one fires on the same placeholder:
    ///
    /// 1. Placeholder-equals-literal:
    ///    ```erlang
    ///    ssr: _@X where _@X == foo.
    ///    ```
    /// 2. Placeholder-is-of-kind, via Erlang's standard type-test BIFs
    ///    (`is_atom`, `is_integer`, `is_function`, `is_list`, `is_tuple`,
    ///    `is_map`, `is_binary`) plus SSR-only `is_var/1` and
    ///    `is_call/1`:
    ///    ```erlang
    ///    ssr: meck:expect(_@MOD, _@FUN, _@A) where is_function(_@A).
    ///    ```
    ///    Only the local-call form is supported; the qualified form
    ///    `erlang:is_atom(_@X)` is rejected with an error.
    ///
    /// Both forms may be negated with `not` (or `=/=` for literals).
    /// ```erlang
    /// ssr: _@X where _@X == foo.
    /// ```
    fn make_conditions(
        ssr_body: &SsrBody,
        body: &FoldBody,
        source_map: &BodySourceMap,
    ) -> Result<Vec<Conjunction>, SsrError> {
        // `where G1, G2 ; G3, G4` parses as `(G1 ∧ G2) ∨ (G3 ∧ G4)`; the
        // HIR mirrors that with `Vec<Vec<ExprId>>` — outer over `;`,
        // inner over `,`. We preserve the structure 1-1 as a DNF of
        // per-placeholder condition maps.
        let mut alternatives: Vec<Conjunction> = Vec::new();
        let mut error = None;
        if let Some(w) = ssr_body.where_clause.as_ref() {
            for conds in w {
                let mut conjunction: Conjunction = FxHashMap::default();
                for cond in conds {
                    extract_condition(body, source_map, cond, &mut conjunction, &mut error);
                }
                alternatives.push(conjunction);
            }
        }
        if let Some(error) = error {
            Err(error)
        } else {
            Ok(alternatives)
        }
    }
}

fn extract_condition(
    body: &FoldBody,
    source_map: &BodySourceMap,
    cond: &ExprId,
    conjunction: &mut Conjunction,
    error: &mut Option<SsrError>,
) {
    if let Some((placeholder, condition)) = condition_from_expr(body, source_map, cond, error) {
        conjunction.entry(placeholder).or_default().push(condition);
    }
}

/// Try to extract a `(placeholder, condition)` pair from a single `where`
/// clause expression. Returns `None` if the expression doesn't refer to a
/// placeholder; sets `*error` if the expression refers to a placeholder
/// but is shaped wrongly.
fn condition_from_expr(
    body: &FoldBody,
    source_map: &BodySourceMap,
    cond: &ExprId,
    error: &mut Option<SsrError>,
) -> Option<(SsrPlaceholder, Condition)> {
    match &body[*cond] {
        Expr::BinaryOp { lhs, rhs, op } => {
            let ssr_placeholder = SsrPlaceholder::from_expr(&body[*lhs])?;
            match op {
                ast::BinaryOp::CompOp(CompOp::Eq { strict: _, negated }) => {
                    let Some(lit_rhs) =
                        get_literal_subid(body, &SubId::AnyExprId(AnyExprId::Expr(*rhs)))
                    else {
                        *error = Some(SsrError::new("Invalid `where` RHS, expecting a literal"));
                        return None;
                    };
                    let inner = Condition::Literal(lit_rhs);
                    let condition = if *negated {
                        Condition::Not(Box::new(inner))
                    } else {
                        inner
                    };
                    Some((ssr_placeholder, condition))
                }
                _ => {
                    *error = Some(SsrError::new(
                        "Invalid `where` condition, must use `==`, `/=`, `=:=` or `=/=`",
                    ));
                    None
                }
            }
        }
        Expr::Call { target, args } => {
            // Recognise `is_<kind>(_@X)` shaped guards. Only the
            // local-call form is supported; SSR's match semantics for
            // qualified calls differ from Erlang's, so
            // `erlang:is_atom(_@X)` is rejected explicitly.
            if args.len() != 1 {
                return None;
            }
            let placeholder_arg = SsrPlaceholder::from_expr(&body[args[0]])?;
            let kind = call_target_to_node_kind(body, source_map, target, error)?;
            Some((placeholder_arg, Condition::Kind(kind)))
        }
        Expr::UnaryOp { expr, op } => {
            if *op != UnaryOp::Not {
                *error = Some(SsrError::new(
                    "Invalid `where` unary operator, only `not` is supported",
                ));
                return None;
            }
            let (placeholder, inner) = condition_from_expr(body, source_map, expr, error)?;
            Some((placeholder, Condition::Not(Box::new(inner))))
        }
        _ => {
            *error = Some(SsrError::new("Invalid `where` condition"));
            None
        }
    }
}

/// Resolve a guard call target to a `NodeKind`. Recognises only the
/// local-call form `is_<kind>(_@X)` — the standard Erlang type-test
/// BIFs (`is_atom/1` and friends) plus the SSR-only predicates
/// `is_var/1` and `is_call/1`. Sets `*error` if the user qualified
/// the call (`erlang:is_atom(_@X)`) or named an unsupported predicate.
///
/// HIR lowering auto-qualifies unqualified BIF calls to
/// `erlang:is_<kind>/1`, so by the time we get here both
/// `is_atom(_@X)` and `erlang:is_atom(_@X)` look like
/// `CallTarget::Remote { module: erlang, ... }`. We distinguish them
/// via the source map: a user-written `erlang` module atom has a
/// source span, while the synthesized one does not.
fn call_target_to_node_kind(
    body: &FoldBody,
    source_map: &BodySourceMap,
    target: &CallTarget<ExprId>,
    error: &mut Option<SsrError>,
) -> Option<NodeKind> {
    match target {
        CallTarget::Remote { module, name, .. } => {
            let fn_name = body[*name].as_atom()?.as_name();
            if source_map.expr(*module).is_some() {
                // User explicitly wrote `<module>:<name>(_@X)`; reject
                // it regardless of which module — qualified-call match
                // semantics differ from the unqualified form.
                let module_name = body[*module].as_atom()?.as_name();
                *error = Some(SsrError::new(format!(
                    "Invalid `where` guard `{module_name}:{fn_name}/1`: only local-call form is supported, e.g. `{fn_name}(_@X)`",
                )));
                return None;
            }
            // HIR-synthesized qualifier — user wrote the unqualified
            // BIF call. Recognise the standard type-test BIFs.
            match bif_name_to_node_kind(&fn_name) {
                Some(kind) => Some(kind),
                None => {
                    *error = Some(SsrError::new(format!(
                        "Invalid `where` guard `{fn_name}/1`: unsupported predicate",
                    )));
                    None
                }
            }
        }
        CallTarget::Local { name } => {
            let name = body[*name].as_atom()?.as_name();
            match ssr_predicate_to_node_kind(&name) {
                Some(kind) => Some(kind),
                None => {
                    *error = Some(SsrError::new(format!(
                        "Invalid `where` guard `{name}/1`: unsupported predicate",
                    )));
                    None
                }
            }
        }
    }
}

fn bif_name_to_node_kind(name: &Name) -> Option<NodeKind> {
    if *name == *known::is_atom {
        Some(NodeKind::Atom)
    } else if *name == *known::is_integer {
        Some(NodeKind::Integer)
    } else if *name == *known::is_function {
        Some(NodeKind::Fun)
    } else if *name == *known::is_list {
        Some(NodeKind::List)
    } else if *name == *known::is_tuple {
        Some(NodeKind::Tuple)
    } else if *name == *known::is_map {
        Some(NodeKind::Map)
    } else if *name == *known::is_binary {
        Some(NodeKind::Binary)
    } else {
        None
    }
}

fn ssr_predicate_to_node_kind(name: &Name) -> Option<NodeKind> {
    if *name == *known::is_var {
        Some(NodeKind::Var)
    } else if *name == *known::is_call {
        Some(NodeKind::Call)
    } else {
        bif_name_to_node_kind(name)
    }
}

#[derive(Debug)]
pub(crate) struct SsrPattern {
    pub(crate) ssr_source: SsrSource,
    pub(crate) conditions: Vec<Conjunction>,
    pub(crate) pattern_node: SsrPatternIds,
    pub(crate) index: usize,
}

impl SsrPattern {
    pub(crate) fn new(rule: SsrRule, index: usize) -> SsrPattern {
        SsrPattern {
            ssr_source: rule.parsed_rule.ssr_source,
            conditions: rule.conditions,
            pattern_node: rule.parsed_rule.pattern.clone(),
            index,
        }
    }

    pub(crate) fn get_body(&self, sema: &Semantic) -> Option<Arc<Body>> {
        let (body, _body_map) = sema.db.ssr_body_with_source(self.ssr_source)?;
        Some(body.body.clone())
    }

    /// The pattern is lowered both as a HIR Pat and an Expr.
    /// Choose which of these to use for matching the given `code` node.
    pub(crate) fn pattern_sub_id_for_code(
        &self,
        pattern_body: &FoldBody,
        code: &AnyExprId,
    ) -> SubId {
        match code {
            AnyExprId::Expr(_) => SubId::AnyExprId(AnyExprId::Expr(self.pattern_node.expr)),
            AnyExprId::Pat(_) => match pattern_body[self.pattern_node.pat] {
                Pat::Missing => SubId::Constant("Cannot match pattern Pat::Missing".to_string()),
                _ => SubId::AnyExprId(AnyExprId::Pat(self.pattern_node.pat)),
            },
            _ => SubId::Constant("not implemented yet".to_string()),
        }
    }
}

#[derive(Debug, Default, Clone)]
pub struct SsrMatches {
    pub matches: Vec<Match>,
}

impl SsrMatches {
    /// Filter matches to only include those from the given file.
    /// Useful for discarding cross-file matches caused by macro expansion
    pub fn in_file(self, file_id: FileId) -> SsrMatches {
        SsrMatches {
            matches: self
                .matches
                .into_iter()
                .filter(|m| m.range.file_id == file_id)
                .collect(),
        }
    }
}

/// Searches a file for pattern matches and possibly replaces them
/// with something else.
pub struct MatchFinder<'a> {
    /// Our source of information about the user's code.
    sema: &'a Semantic<'a>,
    rules: Vec<SsrPattern>,
    scope: SsrSearchScope,
    pub debug_print: bool,
    strategy: Strategy,
}

impl<'a> MatchFinder<'a> {
    /// Constructs a new instance where names will be looked up as if
    /// they appeared at `lookup_context`.
    pub fn in_context(
        sema: &'a Semantic<'a>,
        strategy: Strategy,
        scope: SsrSearchScope,
    ) -> MatchFinder<'a> {
        MatchFinder {
            sema,
            rules: Vec::new(),
            scope,
            debug_print: false,
            strategy,
        }
    }

    /// Adds a search pattern.
    pub fn add_search_pattern(&mut self, rule: SsrRule) {
        if self.debug_print {
            println!("MatchFinder: adding pattern:\n{}", rule.tree_print());
        }
        self.rules.push(SsrPattern::new(rule, self.rules.len()));
    }

    /// Returns matches for all added rules.
    pub fn matches(&self) -> SsrMatches {
        let mut matches: Vec<Match> = Vec::new();
        for rule in &self.rules {
            self.find_matches_for_rule(rule, &mut matches);
        }
        nester::nest_and_remove_collisions(matches, self.sema)
    }

    /// Finds all nodes in `file_id` whose text is exactly equal to
    /// `snippet` and attempts to match them, while recording reasons
    /// why they don't match. This API is useful for command
    /// line-based debugging where providing a range is difficult.
    pub fn debug_where_text_equal(&self, file_id: FileId, snippet: &str) -> Vec<MatchDebugInfo> {
        let file = self.sema.parse(file_id);
        let mut res = Vec::new();
        let file_text = self.sema.db.file(file_id).text(self.sema.db);
        let mut remaining_text: &str = file_text;
        let mut base = 0;
        let len = snippet.len() as u32;
        if len == 0 {
            return vec![];
        }
        while let Some(offset) = remaining_text.find(snippet) {
            let start = base + offset as u32;
            let end = start + len;
            self.output_debug_for_nodes_at_range(
                file.value.syntax(),
                FileRange {
                    file_id,
                    range: TextRange::new(start.into(), end.into()),
                },
                &None,
                &mut res,
            );
            remaining_text = &remaining_text[offset + snippet.len()..];
            base = end;
        }
        res
    }

    fn output_debug_for_nodes_at_range(
        &self,
        node: &SyntaxNode,
        range: FileRange,
        restrict_range: &Option<FileRange>,
        out: &mut Vec<MatchDebugInfo>,
    ) {
        for node in node.children() {
            let node_range = node.text_range();
            if !node_range.contains_range(range.range) {
                continue;
            }
            if node_range == range.range
                && let Some(expr) = ast::Expr::cast(node.clone())
                && let Some(in_clause_expr) = self.sema.to_expr(InFile::new(range.file_id, &expr))
            {
                for rule in &self.rules {
                    let any_expr_id = AnyExprId::Expr(in_clause_expr.value);
                    let body_origin = in_clause_expr.body().origin;
                    let pattern_body = rule.get_body(self.sema).expect("Cannot get pattern_body");
                    let pattern_body = fold_body(self.strategy, &pattern_body);
                    let placeholder_cache = matching::PlaceholderCache::build(&pattern_body);
                    let code_body = &body_origin
                        .get_body(self.sema)
                        .expect("Could not get code Body");
                    let code_body = fold_body(self.strategy, code_body);
                    out.push(MatchDebugInfo {
                        matched: matching::get_match(
                            true,
                            rule,
                            &rule.pattern_sub_id_for_code(&pattern_body, &any_expr_id),
                            &body_origin,
                            &any_expr_id,
                            restrict_range,
                            &[],
                            self.sema,
                            &code_body,
                            &pattern_body,
                            &placeholder_cache,
                        )
                        .map_err(|e| MatchFailureReason {
                            reason: e.reason.unwrap_or_else(|| {
                                "Match failed, but no reason was given".to_owned()
                            }),
                        }),
                        pattern: InSsr::new(rule.ssr_source, rule.pattern_node.clone()),
                        node: node.clone(),
                    });
                }
            }
            self.output_debug_for_nodes_at_range(&node, range, restrict_range, out);
        }
    }
}

impl SsrMatches {
    /// Returns `self` with any nested matches removed and made into
    /// top-level matches.
    pub fn flattened(self) -> SsrMatches {
        let mut out = SsrMatches::default();
        self.flatten_into(&mut out);
        out
    }

    fn flatten_into(self, out: &mut SsrMatches) {
        for mut m in self.matches {
            for p in m.placeholder_values.values_mut() {
                p.take_inner_matches().flatten_into(out);
            }
            out.matches.push(m);
        }
    }
}

impl Match {
    pub fn matched_text(&self, db: &RootDatabase) -> String {
        let file_text = SourceDatabase::file(db, self.range.file_id).text(db);
        file_text[self.range.range.start().into()..self.range.range.end().into()].to_string()
    }

    pub fn get_placeholder_matches(&self, placeholder_name: &str) -> Option<Vec<PlaceholderMatch>> {
        let name = Name::from_erlang_service(placeholder_name);
        // Try var placeholder first, then fall back to atom placeholder.
        let subids = self
            .placeholders_by_var
            .get(&Var::new(&name))
            .or_else(|| self.placeholders_by_atom.get(&Atom::new(&name)))?;
        Some(
            subids
                .iter()
                .filter_map(|sub_id| self.placeholder_values.get(sub_id).cloned())
                .collect(),
        )
    }
    pub fn get_placeholder_match(&self, placeholder_name: &str) -> Option<PlaceholderMatch> {
        let matches = self.get_placeholder_matches(placeholder_name)?;
        if matches.len() == 1 {
            let pm = matches.into_iter().next()?;
            if pm.is_glob() {
                panic!(
                    "'{placeholder_name}' is a glob placeholder; \
                     use `get_placeholder_glob_match` / `placeholder_glob_texts` / \
                     `placeholder_glob_range` instead"
                );
            }
            Some(pm)
        } else {
            panic!("expecting a single match for '{placeholder_name}', got multiple");
        }
    }

    /// Look up a glob placeholder binding by name. Returns `None` if the
    /// name isn't bound in this match, or if it refers to a non-glob
    /// placeholder (use `get_placeholder_match` for those).
    pub fn get_placeholder_glob_match(&self, placeholder_name: &str) -> Option<PlaceholderMatch> {
        let var = Var::new(&Name::from_erlang_service(placeholder_name));
        let subids = self.placeholders_by_var.get(&var)?;
        let pm = self
            .placeholder_values
            .get(&subids.iter().next().cloned()?)?
            .clone();
        if pm.is_glob() { Some(pm) } else { None }
    }

    /// The code-side `SubId`s bound by a glob placeholder, in expanded
    /// element order. Returns `None` for non-glob placeholders or unmatched
    /// names.
    pub fn placeholder_glob_subids(&self, placeholder_name: &str) -> Option<Vec<SubId>> {
        Some(
            self.get_placeholder_glob_match(placeholder_name)?
                .code_ids()?
                .to_vec(),
        )
    }

    /// Per-element source texts of a glob binding, in expanded element order.
    /// Empty vector for an empty glob.
    pub fn placeholder_glob_texts(
        &self,
        sema: &Semantic,
        placeholder_name: &str,
    ) -> Option<Vec<String>> {
        let pm = self.get_placeholder_glob_match(placeholder_name)?;
        let body = self.matched_node_body.get_body(sema)?;
        Some(pm.texts(sema, &body))
    }

    /// The overall byte range spanning the glob's matched elements, when
    /// their source origins form an ordered, non-overlapping range in one file.
    /// Returns `None` when no contiguous range represents the binding. For
    /// an empty glob this is an empty range anchored where the elements
    /// would have appeared (see `Matcher::glob_range`).
    pub fn placeholder_glob_range(&self, placeholder_name: &str) -> Option<TextRange> {
        self.get_placeholder_glob_match(placeholder_name)?.range()
    }

    /// Per-element byte ranges of a glob binding. Empty vector for an
    /// empty glob.
    pub fn placeholder_glob_ranges(
        &self,
        sema: &Semantic,
        placeholder_name: &str,
    ) -> Option<Vec<TextRange>> {
        let pm = self.get_placeholder_glob_match(placeholder_name)?;
        let code_ids = pm.code_ids()?;
        let body = self.matched_node_body.get_body(sema)?;
        Some(
            code_ids
                .iter()
                .filter_map(|id| {
                    let any_expr_id = id.any_expr_id()?;
                    Some(body.range_for_any(sema, any_expr_id)?.range)
                })
                .collect(),
        )
    }

    pub fn placeholder_texts(
        &self,
        sema: &Semantic,
        placeholder_name: &str,
    ) -> Option<Vec<String>> {
        let placeholder_matches = self.get_placeholder_matches(placeholder_name)?;
        let body = self.matched_node_body.get_body(sema)?;
        // Use `PlaceholderMatch::texts` (plural) so each Glob binding
        // expands to one text per element, while each Single still
        // contributes its one text. The behavior for Single placeholders
        // is unchanged.
        Some(
            placeholder_matches
                .iter()
                .flat_map(|pm| pm.texts(sema, &body))
                .collect(),
        )
    }

    pub fn placeholder_text(&self, sema: &Semantic, placeholder_name: &str) -> Option<String> {
        let placeholder_match = self.get_placeholder_match(placeholder_name)?;
        let body = self.matched_node_body.get_body(sema)?;
        placeholder_match.text(sema, &body)
    }

    pub fn placeholder_ranges(&self, placeholder_name: &str) -> Option<Vec<TextRange>> {
        let placeholder_matches = self.get_placeholder_matches(placeholder_name)?;
        placeholder_matches.iter().map(|pm| pm.range()).collect()
    }

    pub fn placeholder_range(&self, placeholder_name: &str) -> Option<TextRange> {
        let placeholder_match = self.get_placeholder_match(placeholder_name)?;
        placeholder_match.range()
    }

    pub fn placeholder_is_string(
        &self,
        sema: &Semantic,
        placeholder_name: &str,
    ) -> Option<StringVariant> {
        let placeholder_match = self.get_placeholder_match(placeholder_name)?;
        let body = self.matched_node_body.get_body(sema)?;
        placeholder_match.is_string(&body)
    }

    pub fn placeholder_is_atom(&self, sema: &Semantic, placeholder_name: &str) -> Option<Atom> {
        let placeholder_match = self.get_placeholder_match(placeholder_name)?;
        let body = self.matched_node_body.get_body(sema)?;
        placeholder_match.is_atom(&body)
    }

    pub fn placeholder_is_var(&self, sema: &Semantic, placeholder_name: &str) -> Option<Var> {
        let placeholder_match = self.get_placeholder_match(placeholder_name)?;
        let body = self.matched_node_body.get_body(sema)?;
        placeholder_match.is_var(&body)
    }

    pub fn placeholder_is_macro(&self, sema: &Semantic, placeholder_name: &str) -> Option<bool> {
        let body = self.matched_node_body.get_body(sema)?;
        let body_with_visible_macros = body.index_with_strategy(Strategy {
            macros: MacroStrategy::DoNotExpand,
            parens: ParenStrategy::InvisibleParens,
        });
        let placeholder_match = self.get_placeholder_match(placeholder_name)?;
        placeholder_match.is_macro(&body_with_visible_macros)
    }
}

pub struct MatchDebugInfo {
    node: SyntaxNode,
    /// Our search pattern
    pattern: InSsr<SsrPatternIds>,
    matched: Result<Match, MatchFailureReason>,
}

impl std::fmt::Debug for MatchDebugInfo {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.matched {
            Ok(_) => writeln!(f, "Node matched")?,
            Err(reason) => writeln!(f, "Node failed to match because: {}", reason.reason)?,
        }
        writeln!(
            f,
            "============ AST ===========\n\
            {:#?}",
            self.node
        )?;
        writeln!(f, "========= PATTERN ==========")?;
        writeln!(f, "{:#?}", self.pattern)?;
        writeln!(f, "============================")?;
        Ok(())
    }
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum GuardLiteral {
    Literal(Literal),
    Var(Var),
}

fn get_literal_subid<'a>(body: &'a FoldBody, code: &'a SubId) -> Option<GuardLiteral> {
    match code {
        SubId::AnyExprId(any_expr_id) => match body.get_any(*any_expr_id) {
            AnyExprRef::Expr(expr) => match expr {
                Expr::Literal(literal) => Some(GuardLiteral::Literal(literal.clone())),
                Expr::Var(var) => Some(GuardLiteral::Var(*var)),
                _ => None,
            },
            AnyExprRef::Pat(pat) => match pat {
                Pat::Literal(literal) => Some(GuardLiteral::Literal(literal.clone())),
                Pat::Var(var) => Some(GuardLiteral::Var(*var)),
                _ => None,
            },
            AnyExprRef::TypeExpr(_) => None,
            AnyExprRef::Term(_) => None,
        },
        _ => None,
    }
}

#[cfg(test)]
mod test {
    use elp_ide_db::RootDatabase;
    use elp_ide_db::elp_base_db::fixture::WithFixture;
    use expect_test::expect;
    use hir::Semantic;
    use hir::Strategy;
    use hir::fold::MacroStrategy;
    use hir::fold::ParenStrategy;

    use crate::match_pattern_in_file;
    use crate::match_pattern_in_file_functions;

    #[test]
    fn test_match_pattern_in_file() {
        let fixture = r#"fn() -> {foo, a}."#;

        let (db, file_id) = RootDatabase::with_single_file(fixture);
        let sema = Semantic::new(&db);

        let m = match_pattern_in_file(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            "ssr: {foo, _@A}.",
        );
        expect![[r#"
            SsrMatches {
                matches: [
                    Match {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 8..16,
                        },
                        macro_call_range: None,
                        matched_node_body: FormIdx {
                            file_id: FileId(
                                0,
                            ),
                            form_id: FunctionClause(
                                Idx::<FunctionClause>(0),
                            ),
                        },
                        matched_node: AnyExprId(
                            Expr(
                                Idx::<Expr>(3),
                            ),
                        ),
                        placeholder_values: {
                            AnyExprId(
                                Expr(
                                    Idx::<Expr>(1),
                                ),
                            ): Single {
                                range: FileRange {
                                    file_id: FileId(
                                        0,
                                    ),
                                    range: 14..15,
                                },
                                code_id: AnyExprId(
                                    Expr(
                                        Idx::<Expr>(2),
                                    ),
                                ),
                                inner_matches: SsrMatches {
                                    matches: [],
                                },
                            },
                        },
                        placeholders_by_var: {
                            Var(
                                u!("_@A"),
                            ): {
                                AnyExprId(
                                    Expr(
                                        Idx::<Expr>(1),
                                    ),
                                ),
                            },
                        },
                        placeholders_by_atom: {},
                        rule_index: 0,
                        depth: 0,
                    },
                ],
            }
        "#]]
        .assert_debug_eq(&m);
    }

    #[test]
    fn test_match_pattern_in_file_functions() {
        // Note: currently we do not match types, so the spec will not
        // match anyway. But show that we DO still match.
        let fixture = r#"
               -spec fn() -> {foo, a}.
               fn() -> {foo, a}.
                "#;

        let (db, file_id) = RootDatabase::with_single_file(fixture);
        let sema = Semantic::new(&db);

        let m = match_pattern_in_file_functions(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            "ssr: {foo, _@A}.",
        );
        expect![[r#"
            SsrMatches {
                matches: [
                    Match {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 32..40,
                        },
                        macro_call_range: None,
                        matched_node_body: FormIdx {
                            file_id: FileId(
                                0,
                            ),
                            form_id: FunctionClause(
                                Idx::<FunctionClause>(0),
                            ),
                        },
                        matched_node: AnyExprId(
                            Expr(
                                Idx::<Expr>(3),
                            ),
                        ),
                        placeholder_values: {
                            AnyExprId(
                                Expr(
                                    Idx::<Expr>(1),
                                ),
                            ): Single {
                                range: FileRange {
                                    file_id: FileId(
                                        0,
                                    ),
                                    range: 38..39,
                                },
                                code_id: AnyExprId(
                                    Expr(
                                        Idx::<Expr>(2),
                                    ),
                                ),
                                inner_matches: SsrMatches {
                                    matches: [],
                                },
                            },
                        },
                        placeholders_by_var: {
                            Var(
                                u!("_@A"),
                            ): {
                                AnyExprId(
                                    Expr(
                                        Idx::<Expr>(1),
                                    ),
                                ),
                            },
                        },
                        placeholders_by_atom: {},
                        rule_index: 0,
                        depth: 0,
                    },
                ],
            }
        "#]]
        .assert_debug_eq(&m);
    }

    #[test]
    fn test_match_source_text() {
        let fixture = r#"fn() -> {foo, a + 1}."#;

        let (db, file_id) = RootDatabase::with_single_file(fixture);
        let sema = Semantic::new(&db);

        let m = match_pattern_in_file(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            "ssr: {foo, _@A}.",
        );
        expect![[r#"
            Some(
                "a + 1",
            )
        "#]]
        .assert_debug_eq(&m.matches[0].placeholder_text(&sema, "_@A"));

        expect![[r#"
            Some(
                14..19,
            )
        "#]]
        .assert_debug_eq(&m.matches[0].placeholder_range("_@A"));
    }
}
