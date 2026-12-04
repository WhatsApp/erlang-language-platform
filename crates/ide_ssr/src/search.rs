/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Searching for matches.

use std::sync::Arc;

use elp_ide_db::elp_base_db::FileRange;
use hir::AnyExprId;
use hir::Body;
use hir::BodyOrigin;
use hir::FoldBody;
use hir::FormIdx;
use hir::fold::fold_body;

use crate::MatchFinder;
use crate::SsrPattern;
use crate::matching;
use crate::matching::Match;
use crate::matching::PlaceholderCache;

impl MatchFinder<'_> {
    /// Adds all matches for `rule` to `matches_out`. Matches may
    /// overlap in ways that make replacement impossible, so further
    /// processing is required in order to properly nest matches and
    /// remove overlapping matches. This is done in the `nesting`
    /// module.
    pub(crate) fn find_matches_for_rule(&self, rule: &SsrPattern, matches_out: &mut Vec<Match>) {
        let pattern_body = rule.get_body(self.sema).expect("Cannot get pattern_body");
        let pattern_body = fold_body(self.strategy, &pattern_body);
        let placeholder_cache = PlaceholderCache::build(&pattern_body);
        self.slow_scan_node(rule, &None, matches_out, &pattern_body, &placeholder_cache);
    }

    fn slow_scan_node(
        &self,
        rule: &SsrPattern,
        restrict_range: &Option<FileRange>,
        matches_out: &mut Vec<Match>,
        pattern_body: &FoldBody,
        placeholder_cache: &PlaceholderCache,
    ) {
        // - Fold over the code.
        // - For each HIR AST node, check if there is a match
        //   Most will fail fast because the initial node
        //   does not match.

        // Cache the code body per body_origin to avoid redundant Salsa
        // queries. Within a single function/form, all AST nodes share
        // the same body, so we only need to fetch it once. This
        // dramatically reduces RwLock contention on Salsa's internal
        // storage when many threads are matching simultaneously.
        let mut cached: Option<(BodyOrigin, Arc<Body>)> = None;

        self.scope.fold(
            self.sema,
            self.strategy,
            (),
            &mut |_acc, ctx| {
                // Reuse cached body if the body_origin hasn't changed
                let body = match &cached {
                    // Avoid panicking when expanded clauses do not resolve to a code body.
            Some((origin, body)) if *origin == ctx.body_origin => Arc::clone(body),
                    _ => {
                        let body = ctx
                            .body_origin
                            .get_body(self.sema)
                            .expect("Could not get code Body");
                        cached = Some((ctx.body_origin, Arc::clone(&body)));
                        body
                    }
                };
                let code_body = fold_body(self.strategy, &body);
                let code_body_origin: &BodyOrigin = &ctx.body_origin;
                let code: &AnyExprId = &ctx.item_id;
                if let Ok(m) = matching::get_match(
                    self.debug_print,
                    rule,
                    &rule.pattern_sub_id_for_code(pattern_body, code),
                    code_body_origin,
                    code,
                    restrict_range,
                    ctx.parents,
                    self.sema,
                    &code_body,
                    pattern_body,
                    placeholder_cache,
                ) {
                    matches_out.push(m);
                }
            },
            &mut |_acc, _on, _form_id: FormIdx| {},
        );
    }
}
