/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! `assists` crate provides a bunch of code assists, also known as code
//! actions (in LSP) or intentions (in IntelliJ).
//!
//! An assist is a micro-refactoring, which is automatically activated in
//! certain context. For example, if the cursor is over `,`, a "swap `,`" assist
//! becomes available.

#[allow(unused)]
macro_rules! eprintln {
    ($($tt:tt)*) => { stdx::eprintln!($($tt)*) };
}

mod assist_config;
mod assist_context;
pub mod helpers;
#[cfg(test)]
mod tests;

// use hir::Semantics;
pub use assist_config::AssistConfig;
use elp_ide_db::RootDatabase;
pub use elp_ide_db::assists::Assist;
use elp_ide_db::assists::AssistContextDiagnostic;
pub use elp_ide_db::assists::AssistId;
pub use elp_ide_db::assists::AssistKind;
pub use elp_ide_db::assists::AssistResolveStrategy;
use elp_ide_db::assists::AssistUserInput;
pub use elp_ide_db::assists::GroupLabel;
pub use elp_ide_db::assists::SingleResolve;
use elp_ide_db::elp_base_db::FileRange;

// use elp_syntax::TextRange;
pub(crate) use crate::assist_context::AssistContext;
pub(crate) use crate::assist_context::Assists;

/// Return all the assists applicable at the given position.
pub fn assists(
    db: &RootDatabase,
    config: &AssistConfig,
    resolve: AssistResolveStrategy,
    range: FileRange,
    context_diagnostics: &[AssistContextDiagnostic],
    user_input: Option<AssistUserInput>,
) -> Vec<Assist> {
    let ctx = AssistContext::new(db, config, range, context_diagnostics, user_input);
    let mut acc = Assists::new(&ctx, resolve);
    handlers::all().iter().for_each(|handler| {
        handler.handler()(&mut acc, &ctx);
    });
    acc.finish()
}

pub fn assists_for_diagnostic(
    db: &RootDatabase,
    config: &AssistConfig,
    resolve: AssistResolveStrategy,
    range: FileRange,
    diagnostic: &AssistContextDiagnostic,
) -> Vec<Assist> {
    let mut handlers = handlers::for_diagnostic(&diagnostic.code).peekable();
    if handlers.peek().is_none() {
        return Vec::new();
    }
    let ctx = AssistContext::new(db, config, range, std::slice::from_ref(diagnostic), None);
    let mut acc = Assists::new(&ctx, resolve);
    for handler in handlers {
        handler(&mut acc, &ctx);
    }
    acc.finish()
}

mod handlers {
    use elp_ide_db::assists::AssistContextDiagnosticCode;

    use crate::AssistContext;
    use crate::Assists;

    pub(crate) type Handler = fn(&mut Assists, &AssistContext) -> Option<()>;

    pub(crate) enum HandlerEntry {
        General(Handler),
        Diagnostic(&'static [AssistContextDiagnosticCode], Handler),
    }

    impl HandlerEntry {
        pub(crate) fn handler(&self) -> Handler {
            match self {
                HandlerEntry::General(handler) | HandlerEntry::Diagnostic(_, handler) => *handler,
            }
        }
    }

    mod add_doc;
    mod add_format;
    mod add_impl;
    mod add_spec;
    mod bump_variables;
    mod case_to_function_clauses;
    mod create_function;
    mod delete_function;
    mod export_function;
    mod export_type;
    mod extract_function;
    mod extract_variable;
    mod flip_sep;
    mod ignore_variable;
    mod implement_behaviour;
    mod inline_function;
    mod inline_local_variable;

    pub(crate) fn all() -> &'static [HandlerEntry] {
        use HandlerEntry::Diagnostic;
        use HandlerEntry::General;

        &[
            // These affect the order of display in the UI
            General(add_doc::add_doc),
            General(add_format::add_format),
            General(add_impl::add_impl),
            General(add_spec::add_spec),
            General(bump_variables::bump_variables),
            General(case_to_function_clauses::case_to_function_clauses),
            Diagnostic(
                &[AssistContextDiagnosticCode::UndefinedFunction],
                create_function::create_function,
            ),
            Diagnostic(
                &[AssistContextDiagnosticCode::UnusedFunction],
                delete_function::delete_function,
            ),
            General(export_function::export_function),
            General(export_type::export_type),
            // Put extract variable before extract function, so it is
            // easier to access, as it is used more frequently
            General(extract_variable::extract_variable),
            General(extract_function::extract_function),
            General(flip_sep::flip_sep),
            Diagnostic(
                &[AssistContextDiagnosticCode::UnusedVariable],
                ignore_variable::ignore_variable,
            ),
            General(implement_behaviour::implement_behaviour),
            General(inline_function::inline_function),
            General(inline_local_variable::inline_local_variable),
        ]
    }

    pub(crate) fn for_diagnostic(
        code: &AssistContextDiagnosticCode,
    ) -> impl Iterator<Item = Handler> + '_ {
        all().iter().filter_map(move |entry| match entry {
            HandlerEntry::Diagnostic(codes, handler) if codes.contains(code) => Some(*handler),
            _ => None,
        })
    }
}
