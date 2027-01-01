/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_syntax::SyntaxNode;
use elp_syntax::ast::HasArity;
use hir::AsName;
use hir::ExpandedClauseOrdinal;
use hir::FunctionIndex;
use hir::NameArity;

use super::*;

type FunctionForm = InFile<FormId<ast::Form>>;
type ClauseRef = (FunctionForm, ExpandedClauseOrdinal);

/// Function definitions in one physical file under the Expanded preprocessor.
#[derive(Debug, Default, PartialEq)]
pub struct LocalFunctionDefinitions {
    function_forms: Vec<FunctionForm>,
    clauses_by_name: FunctionIndex<Vec<ClauseRef>>,
    pub(super) has_callbacks: bool,
    pub(super) head_error: Option<ExpansionError>,
}

impl LocalFunctionDefinitions {
    /// Physical function forms in source order for on-demand body traversal.
    /// Includes forms whose expansion must be attempted to report an error.
    pub fn function_forms(&self) -> impl Iterator<Item = FunctionForm> + '_ {
        self.function_forms.iter().copied()
    }

    /// Function names and clause identities, including heads produced by macros.
    pub fn functions(&self) -> impl Iterator<Item = (&NameArity, &[ClauseRef])> {
        self.clauses_by_name
            .iter()
            .map(|(name, clauses)| (name, clauses.as_slice()))
    }

    fn record_head(
        &mut self,
        form: FunctionForm,
        ordinal: usize,
        decl: &ast::FunDecl,
    ) -> Result<(), ExpansionError> {
        let Some(ast::FunctionOrMacroClause::FunctionClause(clause)) = decl.clause() else {
            return Err(ExpansionError::ExpandedSyntax);
        };
        let Some(ast::Name::Atom(name)) = clause.name() else {
            return Err(ExpansionError::ExpandedSyntax);
        };
        let arity = clause
            .arity_value()
            .and_then(|arity| u32::try_from(arity).ok())
            .ok_or(ExpansionError::ExpandedSyntax)?;
        self.clauses_by_name.record_clause(
            NameArity::new(name.as_name(), arity),
            (form, ExpandedClauseOrdinal::new(ordinal)),
        );
        Ok(())
    }
}

/// Index local function heads without lowering any clause bodies.
pub(crate) fn local_function_definitions(
    db: &crate::Database,
    file_id: FileId,
) -> Result<Arc<LocalFunctionDefinitions>, ExpansionError> {
    let fid = InternedFileId::new(db, file_id);
    let values = initial_macro_values(db, fid)?;
    Ok(selected_local_function_definitions(
        db,
        fid,
        expanded_environment(db, file_id, &values),
    ))
}

#[salsa::tracked(returns(clone))]
pub(super) fn selected_local_function_definitions(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    env: Arc<MacroEnvironment>,
) -> Arc<LocalFunctionDefinitions> {
    let file_id = fid.file_id(db);
    let analysis = expanded_preprocessor_analysis(db, fid, env);
    let (forms, ids) = crate::file_form_list_with_source(db, file_id);
    let tree = db.parse(file_id).tree();
    let mut definitions = LocalFunctionDefinitions::default();
    for (id, written) in ids.forms().zip(tree.forms()) {
        if !matches!(written, ast::Form::FunDecl(_) | ast::Form::Callback(_)) {
            continue;
        }
        let condition = ids
            .lowered_form(id)
            .and_then(|idx| forms.get(idx).pp_ctx(&forms))
            .and_then(|pp| pp.condition);
        let condition_status = condition.map(|condition| analysis.is_condition_active(condition));
        let failure = analysis.failure_before(id);
        let form = InFile::new(file_id, id);
        if matches!(written, ast::Form::FunDecl(_))
            && (failure.is_some() || condition_status != Some(PPConditionResult::Inactive))
        {
            definitions.function_forms.push(form);
        }
        if let Some(failure) = failure {
            definitions
                .head_error
                .get_or_insert_with(|| MacroContextError::from(failure).into());
            continue;
        }
        if condition_status.is_some_and(|status| status != PPConditionResult::Active) {
            continue;
        }
        let ast::Form::FunDecl(decl) = written else {
            definitions.has_callbacks = true;
            continue;
        };
        let has_written_head = matches!(
            decl.clause(),
            Some(ast::FunctionOrMacroClause::FunctionClause(clause))
                if matches!(clause.name(), Some(ast::Name::Atom(_)))
                    && clause.args().is_some_and(|args| !contains_macro_call(args.syntax()))
        );
        if has_written_head && !contains_macro_call(decl.syntax()) {
            if let Err(error) = definitions.record_head(form, 0, &decl) {
                definitions.head_error.get_or_insert(error);
            }
            continue;
        }
        match expansion::root_expanded_form_tree(db, file_id, id) {
            Ok(tree) => {
                for (ordinal, expanded) in tree.forms_only().enumerate() {
                    match expanded {
                        ast::Form::FunDecl(decl) => {
                            if let Err(error) = definitions.record_head(form, ordinal, &decl) {
                                definitions.head_error.get_or_insert(error);
                            }
                        }
                        ast::Form::Callback(_) => definitions.has_callbacks = true,
                        _ => {}
                    }
                }
            }
            Err(error) => {
                let written_head = definitions.record_head(form, 0, &decl);
                if !has_written_head || written_head.is_err() {
                    definitions.head_error.get_or_insert(error);
                }
            }
        }
    }
    Arc::new(definitions)
}

fn contains_macro_call(syntax: &SyntaxNode) -> bool {
    syntax
        .descendants()
        .any(|node| ast::MacroCallExpr::can_cast(node.kind()))
}
