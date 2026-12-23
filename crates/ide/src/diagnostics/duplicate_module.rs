/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

// Diagnostic: duplicate_module
//
// Return a warning if more than one module has the same name

use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::elp_base_db::ModuleName;
use elp_syntax::AstNode;

use crate::diagnostics::DiagnosticCode;
use crate::diagnostics::GenericLinter;
use crate::diagnostics::GenericLinterMatchContext;
use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::RelatedInformation;

#[derive(Debug, Clone)]
pub(crate) struct Context {
    related_info: Vec<RelatedInformation>,
}

pub(crate) struct DuplicateModuleLinter;

impl Linter for DuplicateModuleLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::DuplicateModule
    }

    fn description(&self) -> &'static str {
        "A module with this name exists elsewhere"
    }

    fn should_process_headers(&self) -> bool {
        false
    }
}

impl GenericLinter for DuplicateModuleLinter {
    type Context = Context;

    fn matches(
        &self,
        ctx: &LinterContext,
    ) -> Option<Vec<GenericLinterMatchContext<Self::Context>>> {
        let mut res = Vec::new();
        // We cannot ask for the module name from the module_index, as
        // this file_id may be discarded as a duplicate
        let module_name_ast = ctx.sema.module_attribute_name(ctx.file_id)?;
        let module_name = ModuleName::new(module_name_ast.text()?.as_str());

        let project = ctx.sema.db.file_app(ctx.file_id)?.project(ctx.sema.db);
        let module_index = ctx.sema.db.module_index(project);
        // A name that a fixture shares has all its files in `duplicated_fixtures`.
        let dups = module_index
            .duplicated_fixtures(&module_name)
            .or_else(|| module_index.duplicated_modules(&module_name));
        if let Some(dups) = dups {
            let mut related_info = dups
                .iter()
                .filter_map(|&dup_file_id| {
                    if dup_file_id == ctx.file_id {
                        return None;
                    }
                    let module_name_ast = ctx.sema.module_attribute_name(dup_file_id)?;
                    Some(RelatedInformation {
                        file_id: dup_file_id,
                        range: module_name_ast.syntax().text_range(),
                        message: "Duplicate module is defined here".to_owned(),
                    })
                })
                .collect::<Vec<_>>();
            related_info
                .sort_by_key(|info| (info.file_id.index(), info.range.start(), info.range.end()));
            let range = module_name_ast.syntax().text_range();
            res.push(GenericLinterMatchContext {
                range: FileRange {
                    file_id: ctx.file_id,
                    range,
                },
                context: Context { related_info },
            });
        }
        Some(res)
    }

    fn related(
        &self,
        context: &Self::Context,
        _ctx: &LinterContext,
    ) -> Option<Vec<RelatedInformation>> {
        Some(context.related_info.clone())
    }
}

pub static LINTER: DuplicateModuleLinter = DuplicateModuleLinter;

#[cfg(test)]
mod test {
    use crate::tests::check_diagnostics;

    #[test]
    fn duplicate_modules() {
        check_diagnostics(
            r#"
             //- /src/dup_mod.erl
             -module(dup_mod).
             %%      ^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%            | Related info: 1:8-15 Duplicate module is defined here
             %%            | 💡 <suppression>

             //- /src/sub/dup_mod.erl
             -module(dup_mod).
             %%      ^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%            | Related info: 0:8-15 Duplicate module is defined here
             %%            | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn duplicate_modules_reports_every_other_definition() {
        check_diagnostics(
            r#"
             //- /src/dup_mod.erl
             -module(dup_mod).
             %%      ^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%            | Related info: 1:8-15 Duplicate module is defined here
             %%            | Related info: 2:8-15 Duplicate module is defined here
             %%            | 💡 <suppression>

             //- /src/sub/dup_mod.erl
             -module(dup_mod).
             %%      ^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%            | Related info: 0:8-15 Duplicate module is defined here
             %%            | Related info: 2:8-15 Duplicate module is defined here
             %%            | 💡 <suppression>

             //- /src/other/dup_mod.erl
             -module(dup_mod).
             %%      ^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%            | Related info: 0:8-15 Duplicate module is defined here
             %%            | Related info: 1:8-15 Duplicate module is defined here
             %%            | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn duplicate_test_modules() {
        // Common Test suites collide in the module index like anything else, and the
        // file that loses the collision is the one whose analysis silently degrades.
        check_diagnostics(
            r#"
             //- /app_a/test/dup_SUITE.erl app:app_a extra:test
             -module(dup_SUITE).
             %%      ^^^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%              | Related info: 1:8-17 Duplicate module is defined here
             %%              | 💡 <suppression>
             //- /app_b/test/dup_SUITE.erl app:app_b extra:test
             -module(dup_SUITE).
             %%      ^^^^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%              | Related info: 0:8-17 Duplicate module is defined here
             %%              | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn fixture_sharing_a_name_with_a_project_module() {
        check_diagnostics(
            r#"
             //- /a/src/helper.erl app:a buck_target:cell//a:a
             -module(helper).
             %%      ^^^^^^ warning: W0045: A module with this name exists elsewhere
             %%           | Related info: 1:8-14 Duplicate module is defined here
             %%           | 💡 <suppression>
             //- /a/test/a_SUITE_data/helper.erl app:a_data buck_target:cell//a:a_data
             -module(helper).
            "#,
        )
    }
}
