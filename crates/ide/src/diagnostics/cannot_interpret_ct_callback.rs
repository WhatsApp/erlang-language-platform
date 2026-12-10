/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

// Diagnostic: cannot-interpret-ct-callback (W0099)
//
// Error when the `all/0` or `groups/0` callback of a Common Test suite
// evaluates successfully but part of the value it returns is not something
// Common Test can read as a testcase or a group.

use std::borrow::Cow;

use elp_ide_db::common_test::CallbackResult;
use elp_ide_db::common_test::CommonTestInfo;
use elp_ide_db::common_test::DroppedEntry;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileKind;
use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::erlang_service::common_test::GroupError;
use elp_syntax::AstNode;
use hir::NameArity;
use hir::Semantic;
use hir::known;

use crate::diagnostics::DiagnosticCode;
use crate::diagnostics::GenericLinter;
use crate::diagnostics::GenericLinterMatchContext;
use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::Severity;

pub(crate) struct CannotInterpretCtCallbackLinter;

#[derive(Clone, Debug)]
pub(crate) enum Context {
    TestDefinition,
    Group(GroupError),
    UnlocatedEntry(NameArity),
    NotAList(NameArity),
}

impl Linter for CannotInterpretCtCallbackLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::CannotInterpretCtCallback
    }

    fn description(&self) -> &'static str {
        "Cannot interpret this Common Test callback."
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::Error
    }

    fn runs_on_save_only(&self) -> bool {
        true
    }

    fn should_process_headers(&self) -> bool {
        false
    }

    fn should_process_file_id(&self, sema: &Semantic, file_id: FileId) -> bool {
        sema.db.file_kind(file_id) == FileKind::TestModule
    }
}

impl GenericLinter for CannotInterpretCtCallbackLinter {
    type Context = Context;

    fn matches(&self, ctx: &LinterContext) -> Option<Vec<GenericLinterMatchContext<Context>>> {
        let ct_info = ctx.ct_info();
        let CommonTestInfo::PartialResult { all, groups } = &*ct_info else {
            return None;
        };

        let mut results = callback_matches(ctx, all, NameArity::new(known::all.clone(), 0), |_| {
            Context::TestDefinition
        });
        results.extend(callback_matches(
            ctx,
            groups,
            NameArity::new(known::groups.clone(), 0),
            |error| Context::Group(*error),
        ));

        if results.is_empty() {
            None
        } else {
            Some(results)
        }
    }

    fn match_description(&self, context: &Context) -> Cow<'_, str> {
        match context {
            Context::TestDefinition => Cow::Borrowed(
                "Cannot interpret this Common Test callback entry: it is neither a testcase nor a group reference, and it is ignored.",
            ),
            Context::Group(GroupError::Content) => Cow::Borrowed(
                "Cannot interpret this Common Test group: its content is not a list, and the whole group is ignored.",
            ),
            Context::Group(_) => Cow::Borrowed(
                "Cannot interpret this Common Test callback entry: it is not a testcase, a group reference or a group definition, and it is ignored.",
            ),
            Context::UnlocatedEntry(name) => Cow::Owned(format!(
                "Cannot interpret an entry {name} returns, which is ignored. Where that entry is written is unavailable, commonly because the callback computes its value rather than returning literal data."
            )),
            Context::NotAList(name) => Cow::Owned(format!(
                "Cannot interpret {name}: a Common Test callback has to return a list."
            )),
        }
    }
}

fn callback_matches<T, E>(
    ctx: &LinterContext,
    callback: &CallbackResult<T, E>,
    name: NameArity,
    context: impl Fn(&E) -> Context,
) -> Vec<GenericLinterMatchContext<Context>> {
    match callback {
        CallbackResult::NotAList { range } => range
            .or_else(|| callback_name_range(ctx, &name))
            .map(|range| GenericLinterMatchContext {
                range,
                context: Context::NotAList(name),
            })
            .into_iter()
            .collect(),
        CallbackResult::Entries { dropped, .. } => {
            let mut results: Vec<_> = dropped
                .iter()
                .filter_map(|entry| {
                    Some(GenericLinterMatchContext {
                        range: entry.range?,
                        context: context(&entry.error),
                    })
                })
                .collect();
            // They would all share the callback's range.
            if dropped
                .iter()
                .any(|entry: &DroppedEntry<E>| entry.range.is_none())
                && let Some(range) = callback_name_range(ctx, &name)
            {
                results.push(GenericLinterMatchContext {
                    range,
                    context: Context::UnlocatedEntry(name),
                });
            }
            results
        }
    }
}

fn callback_name_range(ctx: &LinterContext, name: &NameArity) -> Option<FileRange> {
    let def_map = ctx.sema.db.def_map(ctx.file_id);
    let def = def_map.get_function(name)?;
    let clause_name = def.first_clause_name(ctx.sema.db.upcast())?;
    // `def_map` resolves across includes, so this range may be in a header.
    Some(FileRange {
        file_id: def.file.file_id,
        range: clause_name.syntax().text_range(),
    })
}

pub(crate) static LINTER: CannotInterpretCtCallbackLinter = CannotInterpretCtCallbackLinter;

#[cfg(test)]
mod tests {
    use crate::tests::check_diagnostics;

    #[test]
    fn invalid_group_definition_is_reported_at_the_entry() {
        check_diagnostics(
            r#"
//- /my_app/test/bad_group_SUITE.erl extra:test
   -module(bad_group_SUITE).
   -export([all/0, groups/0]).
   -export([a/1]).
   all() -> [{group, g}].
   groups() -> [some_invalid_atom, {g, [], [a]}].
%%              ^^^^^^^^^^^^^^^^^ error: W0099: Cannot interpret this Common Test callback entry: it is not a testcase, a group reference or a group definition, and it is ignored.
%%                               | 💡 <suppression>
   a(_Config) ->
     ok.
            "#,
        );
    }

    #[test]
    fn invalid_test_definition_is_reported_at_the_entry() {
        check_diagnostics(
            r#"
//- /my_app/test/bad_all_SUITE.erl extra:test
   -module(bad_all_SUITE).
   -export([all/0]).
   -export([a/1]).
   all() -> [a, {b, c, d, e}].
%%              ^^^^^^^^^^^^ error: W0099: Cannot interpret this Common Test callback entry: it is neither a testcase nor a group reference, and it is ignored.
%%                         | 💡 <suppression>
   a(_Config) ->
     ok.
            "#,
        );
    }

    #[test]
    fn an_entry_nested_in_a_group_is_reported_at_the_entry() {
        check_diagnostics(
            r#"
//- /my_app/test/nested_SUITE.erl extra:test
   -module(nested_SUITE).
   -export([all/0, groups/0]).
   -export([a/1]).
   all() -> [{group, outer}].
   groups() -> [{outer, [], [{inner, [], [a, {b, c, d, e}]}]}].
%%                                           ^^^^^^^^^^^^ error: W0099: Cannot interpret this Common Test callback entry: it is not a testcase, a group reference or a group definition, and it is ignored.
%%                                                      | 💡 <suppression>
   a(_Config) ->
     ok.
            "#,
        );
    }

    #[test]
    fn a_group_whose_content_is_not_a_list_is_reported() {
        check_diagnostics(
            r#"
//- /my_app/test/bad_content_SUITE.erl extra:test
   -module(bad_content_SUITE).
   -export([all/0, groups/0]).
   -export([a/1]).
   all() -> [{group, g}].
   groups() -> [{g, [], not_a_list}].
%%              ^^^^^^^^^^^^^^^^^^^ error: W0099: Cannot interpret this Common Test group: its content is not a list, and the whole group is ignored.
%%                                | 💡 <suppression>
   a(_Config) ->
     ok.
            "#,
        );
    }

    #[test]
    fn a_callback_that_is_not_a_list_is_reported() {
        check_diagnostics(
            r#"
//- /my_app/test/not_a_list_SUITE.erl extra:test
   -module(not_a_list_SUITE).
   -export([all/0]).
   all() -> not_a_list.
%%          ^^^^^^^^^^ error: W0099: Cannot interpret all/0: a Common Test callback has to return a list.
%%                   | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn a_callback_written_in_a_header_is_not_reported_in_the_suite() {
        check_diagnostics(
            r#"
//- /my_app/test/header_SUITE.erl extra:test
   -module(header_SUITE).
   -include("callbacks.hrl").
//- /my_app/test/callbacks.hrl extra:test
   -export([all/0]).
   all() -> not_a_list.
            "#,
        );
    }

    #[test]
    fn a_suite_whose_callbacks_all_convert_is_not_reported() {
        check_diagnostics(
            r#"
//- /my_app/test/good_SUITE.erl extra:test
   -module(good_SUITE).
   -export([all/0, groups/0]).
   -export([a/1]).
   all() -> [{group, g}].
   groups() -> [{g, [], [a]}].
   a(_Config) ->
     ok.
            "#,
        );
    }

    #[test]
    fn an_uncomputable_callback_is_not_reported() {
        check_diagnostics(
            r#"
//- /my_app/test/eval_error_SUITE.erl extra:test
   -module(eval_error_SUITE).
   -export([all/0]).
   -export([a/1]).
   all() -> my_external_helper:all().
%% ^^^ warning: W0021: Could not evaluate function. No code lenses for tests will be available.
%%   | 💡 <suppression>
   a(_Config) ->
     ok.
            "#,
        );
    }
}
