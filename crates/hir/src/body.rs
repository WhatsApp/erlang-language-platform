/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::ops::Index;
use std::slice;
use std::sync::Arc;

use elp_base_db::FileId;
use elp_base_db::FileRange;
use elp_base_db::RootQueryDb;
use elp_syntax::AstNode;
use elp_syntax::AstPtr;
use elp_syntax::SourceFile;
use elp_syntax::TextRange;
use elp_syntax::ast;
use fxhash::FxHashMap;
use la_arena::Arena;
use la_arena::ArenaMap;
use la_arena::RawIdx;

use self::lower::MacroInformation;
use crate::AnyExprId;
use crate::AnyExprRef;
use crate::Attribute;
use crate::AttributeId;
use crate::Callback;
use crate::CallbackId;
use crate::Clause;
use crate::CompileOption;
use crate::CompileOptionId;
use crate::Define;
use crate::DefineId;
use crate::Expr;
use crate::ExprId;
use crate::FoldCtx;
use crate::FormId;
use crate::FormIdx;
use crate::FormList;
use crate::FunctionClause;
use crate::FunctionClauseId;
use crate::FunctionImports;
use crate::InFile;
use crate::IncludeAttributeId;
use crate::Literal;
use crate::Name;
use crate::NameArity;
use crate::PPCondition;
use crate::PPConditionId;
use crate::Pat;
use crate::PatId;
use crate::Record;
use crate::RecordFieldBody;
use crate::RecordId;
use crate::ResolvedMacro;
use crate::Semantic;
use crate::Spec;
use crate::SpecId;
use crate::SpecSig;
use crate::SsrSource;
use crate::Strategy;
use crate::Term;
use crate::TermId;
use crate::TypeAlias;
use crate::TypeAliasId;
use crate::TypeExpr;
use crate::TypeExprId;
use crate::Var;
pub(crate) use crate::body::lower::lower_condition_body;
use crate::db::DefDatabase;
use crate::db::InternDatabase;
use crate::def_map::FunctionDefId;
use crate::expr::AstClauseId;
use crate::expr::ClauseId;
use crate::fold::AnyCallBack;
use crate::fold::Constructor;
use crate::fold::MacroStrategy;
use crate::fold::ParenStrategy;
use crate::fold::ParentId;
use crate::fold::VisibleMacros;
use crate::fold::default_fold_body;
use crate::fold::fold_body;

mod lower;
mod pretty;
pub mod scope;

#[cfg(test)]
mod tests;
mod tree_print;

#[derive(Debug, PartialEq, Eq)]
pub struct Body {
    pub exprs: Arena<Expr>,
    pub pats: Arena<Pat>,
    pub type_exprs: Arena<TypeExpr>,
    pub terms: Arena<Term>,
    pub origin: BodyOrigin,
}

/// A wrapper around `Body` that indexes the macro expansion points
#[derive(Debug, PartialEq, Eq)]
pub struct FoldBody<'a> {
    pub body: &'a Body,
    pub macros: MacroStrategy,
    pub parens: ParenStrategy,
}

impl FoldBody<'_> {
    /// Whether the `Index` instances surface `*::MacroCall` nodes or look
    /// through them to the expansion.
    pub fn visible_macros(&self) -> VisibleMacros {
        match self.macros {
            MacroStrategy::DoNotExpand | MacroStrategy::ExpandButIncludeMacroCall => {
                VisibleMacros::Yes
            }
            MacroStrategy::Expand => VisibleMacros::No,
        }
    }

    /// Equivalent to `Body::get_any`, but uses the `FoldBody` `Index` instances
    pub fn get_any(&self, id: AnyExprId) -> AnyExprRef<'_> {
        match id {
            AnyExprId::Expr(expr_id) => AnyExprRef::Expr(&self[expr_id]),
            AnyExprId::Pat(pat_id) => AnyExprRef::Pat(&self[pat_id]),
            AnyExprId::TypeExpr(type_id) => AnyExprRef::TypeExpr(&self[type_id]),
            AnyExprId::Term(term_id) => AnyExprRef::Term(&self[term_id]),
        }
    }

    /// Like [`FoldBody::get_any`], but resolves through the arena without
    /// panicking when the id does not resolve in this body.
    ///
    /// Ids handed to the SSR matcher can originate from a different body than
    /// the one being looked up in (for example when a top-level macro expands to
    /// several function clauses that share a `FunctionClauseId` but own
    /// separate bodies). Callers walking nodes should treat an unresolvable id
    /// as "no node" instead of indexing out of bounds.
    pub fn try_get_any(&self, id: AnyExprId) -> Option<AnyExprRef<'_>> {
        match id {
            AnyExprId::Expr(expr_id) => {
                let idx = expr_id.into_raw().into_u32() as usize;
                if idx >= self.body.exprs.len() {
                    return None;
                }
                Some(AnyExprRef::Expr(&self[expr_id]))
            }
            AnyExprId::Pat(pat_id) => {
                let idx = pat_id.into_raw().into_u32() as usize;
                if idx >= self.body.pats.len() {
                    return None;
                }
                Some(AnyExprRef::Pat(&self[pat_id]))
            }
            AnyExprId::TypeExpr(type_id) => {
                let idx = type_id.into_raw().into_u32() as usize;
                if idx >= self.body.type_exprs.len() {
                    return None;
                }
                Some(AnyExprRef::TypeExpr(&self[type_id]))
            }
            AnyExprId::Term(term_id) => {
                let idx = term_id.into_raw().into_u32() as usize;
                if idx >= self.body.terms.len() {
                    return None;
                }
                Some(AnyExprRef::Term(&self[term_id]))
            }
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub struct FunctionBody {
    pub function_id: InFile<FunctionDefId>,
    pub clause_ids: Vec<FunctionClauseId>,
    pub clauses: Arena<Arc<FunctionClauseBody>>,
    pub spec: Option<Arc<SpecBody>>,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct FunctionClauseBody {
    pub name: Option<NameArity>,
    pub from_macro: Option<TopLevelMacro>,
    pub body: Arc<Body>,
    pub clause: Clause,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct TopLevelMacro {
    pub args: Vec<ExprId>,
    pub macro_def: InFile<DefineId>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct TypeBody {
    pub body: Arc<Body>,
    pub vars: Vec<Var>,
    pub ty: TypeExprId,
}

#[derive(Debug, PartialEq, Eq)]
pub struct SpecBody {
    pub body: Arc<Body>,
    pub sigs: Vec<SpecSig>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct RecordBody {
    pub body: Arc<Body>,
    pub fields: Vec<RecordFieldBody>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct AttributeBody {
    pub body: Arc<Body>,
    pub value: TermId,
}

#[derive(Debug, PartialEq, Eq)]
pub struct DefineBody {
    pub body: Arc<Body>,
    pub expr: ExprId,
}

#[derive(Debug, PartialEq, Eq)]
pub struct ConditionBody {
    pub body: Arc<Body>,
    pub expr: ExprId,
}

/// Zero-based position of a clause in the expansion of a physical form.
#[derive(Debug, PartialEq, Eq, Copy, Clone, Hash)]
pub struct ExpandedClauseOrdinal(usize);

impl ExpandedClauseOrdinal {
    pub fn new(ordinal: usize) -> Self {
        Self(ordinal)
    }
}

#[derive(Debug, PartialEq, Eq, Copy, Clone, Hash)]
pub enum BodyOrigin {
    Invalid(FileId),
    FormIdx {
        file_id: FileId,
        form_id: FormIdx,
    },
    Define {
        file_id: FileId,
        define_id: DefineId,
    },
    /// A clause ordinal in the expansion of a physical form, not a Legacy clause ID.
    ExpandedClause {
        form: InFile<FormId<ast::Form>>,
        ordinal: ExpandedClauseOrdinal,
    },
    /// Origin for `-if`/`-elif` condition expressions
    Condition {
        file_id: FileId,
        cond_id: PPConditionId,
    },
}

// We use this as a sentinel value to indicate that the body is not valid.
// It is only used when lowering a SSR pattern.
// 0x7fff_ffff is FileId::MAX but is private
pub const SSR_SOURCE_FILE_ID: FileId = FileId::from_raw(0x7fff_ffff - 1);

impl BodyOrigin {
    pub fn new(file_id: FileId, form_id: FormIdx) -> BodyOrigin {
        BodyOrigin::FormIdx { file_id, form_id }
    }

    pub fn for_ssr(_ssr_id: SsrSource) -> BodyOrigin {
        BodyOrigin::Invalid(SSR_SOURCE_FILE_ID)
    }

    pub fn file_id(&self) -> FileId {
        match self {
            BodyOrigin::Invalid(file_id) => *file_id,
            BodyOrigin::ExpandedClause { form, .. } => form.file_id,
            BodyOrigin::FormIdx {
                file_id,
                form_id: _,
            } => *file_id,
            BodyOrigin::Define {
                file_id,
                define_id: _,
            } => *file_id,
            BodyOrigin::Condition {
                file_id,
                cond_id: _,
            } => *file_id,
        }
    }

    pub fn is_valid(&self) -> bool {
        match self {
            BodyOrigin::FormIdx { .. } => true,
            BodyOrigin::ExpandedClause { .. } => true,
            BodyOrigin::Define { .. } => true,
            BodyOrigin::Condition { .. } => true,
            BodyOrigin::Invalid(file_id) => file_id == &SSR_SOURCE_FILE_ID,
        }
    }

    pub fn get_body(&self, sema: &Semantic) -> Option<Arc<Body>> {
        match self {
            BodyOrigin::Invalid(_) => None,
            BodyOrigin::ExpandedClause { .. } => None,
            BodyOrigin::Condition { file_id, cond_id } => {
                let (body, _body_map) = sema
                    .db
                    .condition_body_with_source(InFile::new(*file_id, *cond_id))?;
                Some(body.body.clone())
            }
            BodyOrigin::FormIdx { file_id, form_id } => {
                let (body, _body_map) = sema.get_body_and_map(*file_id, *form_id)?;
                Some(body)
            }
            BodyOrigin::Define { file_id, define_id } => {
                let (body, _body_map) = sema
                    .db
                    .define_body_with_source(InFile::new(*file_id, *define_id));
                Some(body.body.clone())
            }
        }
    }

    pub fn get_body_and_map(&self, sema: &Semantic) -> Option<(Arc<Body>, Arc<BodySourceMap>)> {
        match self {
            BodyOrigin::Invalid(_) => None,
            BodyOrigin::ExpandedClause { .. } => None,
            BodyOrigin::Condition { file_id, cond_id } => {
                let (body, body_map) = sema
                    .db
                    .condition_body_with_source(InFile::new(*file_id, *cond_id))?;
                Some((body.body.clone(), body_map))
            }
            BodyOrigin::FormIdx { file_id, form_id } => sema.get_body_and_map(*file_id, *form_id),
            BodyOrigin::Define { file_id, define_id } => {
                let (body, body_map) = sema
                    .db
                    .define_body_with_source(InFile::new(*file_id, *define_id));
                Some((body.body.clone(), body_map))
            }
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub struct SsrBody {
    pub ssr_source: SsrSource,
    pub body: Arc<Body>,
    pub pattern: SsrPatternIds,
    pub template: Option<SsrPatternIds>,
    /// The rule's `where` clause, lowered as Erlang guards: outer
    /// `Vec` over `;` alternatives, inner over `,` conjuncts. Named
    /// `where_clause` because `where` is a Rust keyword.
    pub where_clause: Option<Vec<Vec<ExprId>>>,
}

/// We lower a SSR pattern and template as both an Expr and a Pat, as
/// we do not know how it will be matched when used.
/// Note: extend to Types and Terms when needed.
#[derive(Debug, PartialEq, Eq, Clone)]
pub struct SsrPatternIds {
    pub expr: ExprId,
    pub pat: PatId,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum SsrPatternId {
    Expr,
    Pat,
}

impl Body {
    fn new(origin: BodyOrigin) -> Body {
        Body {
            exprs: Arena::default(),
            pats: Arena::default(),
            type_exprs: Arena::default(),
            terms: Arena::default(),
            origin,
        }
    }

    fn shrink_to_fit(&mut self) {
        // Exhaustive match to require handling new fields.
        let Body {
            exprs,
            pats,
            type_exprs,
            terms,
            origin: _,
        } = self;
        exprs.shrink_to_fit();
        pats.shrink_to_fit();
        type_exprs.shrink_to_fit();
        terms.shrink_to_fit();
    }

    pub fn get_body_map(&self, sema: &Semantic) -> Option<Arc<BodySourceMap>> {
        match self.origin {
            BodyOrigin::Invalid(_) => None,
            BodyOrigin::ExpandedClause { .. } => None,
            BodyOrigin::Condition { file_id, cond_id } => {
                let (_, body_map) = sema
                    .db
                    .condition_body_with_source(InFile::new(file_id, cond_id))?;
                Some(body_map)
            }
            BodyOrigin::FormIdx { file_id, form_id } => {
                let (_, body_map) = sema.get_body_and_map(file_id, form_id)?;
                Some(body_map)
            }
            BodyOrigin::Define { file_id, define_id } => {
                let (_, body_map) = sema
                    .db
                    .define_body_with_source(InFile::new(file_id, define_id));
                Some(body_map)
            }
        }
    }

    /// We have smart indexing available on a body, which controls the
    /// visibility of features like parens and macros. The default
    /// indexing on `Body` keeps both invisible. If they need to be
    /// seen, make a `FoldBody` with the appropriate strategy.
    pub fn index_with_strategy(&self, strategy: Strategy) -> FoldBody<'_> {
        fold_body(strategy, self)
    }

    pub fn range_for_any(&self, sema: &Semantic, id: AnyExprId) -> Option<FileRange> {
        let body_map = self.get_body_map(sema)?;
        let ast = body_map.any(id)?;
        Some(ast.range())
    }

    pub fn text_for_any(&self, sema: &Semantic, id: AnyExprId) -> Option<String> {
        let body_map = self.get_body_map(sema)?;
        let ast_ptr = body_map.any(id)?;
        let ast = ast_ptr.to_node(&sema.parse(self.origin.file_id()))?;
        Some(ast.syntax().text().to_string())
    }

    pub fn print_any_expr(&self, db: &dyn InternDatabase, expr: AnyExprId) -> String {
        match expr {
            AnyExprId::Expr(expr_id) => pretty::print_expr(db, self, expr_id),
            AnyExprId::Pat(pat_id) => pretty::print_pat(db, self, pat_id),
            AnyExprId::TypeExpr(type_id) => pretty::print_type(db, self, type_id),
            AnyExprId::Term(term_id) => pretty::print_term(db, self, term_id),
        }
    }

    pub fn tree_print_any_expr(&self, expr: AnyExprId) -> String {
        let fold_body = default_fold_body(self);
        match expr {
            AnyExprId::Expr(expr_id) => tree_print::print_expr(&fold_body, expr_id),
            AnyExprId::Pat(pat_id) => tree_print::print_pat(&fold_body, pat_id),
            AnyExprId::TypeExpr(type_id) => tree_print::print_type(&fold_body, type_id),
            AnyExprId::Term(term_id) => tree_print::print_term(&fold_body, term_id),
        }
    }

    pub fn get_atom_name(&self, name: &ExprId) -> Option<Name> {
        match self[*name] {
            Expr::Literal(Literal::Atom(atom)) => Some(atom.as_name()),
            _ => None,
        }
    }

    /// The expressions whose value can be the value of the expression
    /// sequence `exprs`, such as the body of a clause: its last expression,
    /// or, through parentheses, macro calls, `begin`, `case`, `if`, `receive`
    /// and `try`, the last expressions of their branches.
    pub fn returned_exprs(&self, exprs: &[ExprId]) -> Vec<ExprId> {
        let mut returned = Vec::new();
        self.collect_returned_exprs(exprs, &mut returned);
        returned
    }

    fn collect_returned_exprs(&self, exprs: &[ExprId], returned: &mut Vec<ExprId>) {
        let Some(&expr) = exprs.last() else {
            return;
        };
        match &self[expr] {
            Expr::Paren { expr: inner }
            | Expr::MacroCall {
                expansion: inner, ..
            } => self.collect_returned_exprs(slice::from_ref(inner), returned),
            Expr::Block { exprs } => self.collect_returned_exprs(exprs, returned),
            Expr::If { clauses } => clauses
                .iter()
                .for_each(|clause| self.collect_returned_exprs(&clause.exprs, returned)),
            Expr::Case { clauses, .. } => clauses
                .iter()
                .for_each(|clause| self.collect_returned_exprs(&clause.exprs, returned)),
            Expr::Receive { clauses, after } => clauses
                .iter()
                .map(|clause| &clause.exprs)
                .chain(after.iter().map(|after| &after.exprs))
                .for_each(|exprs| self.collect_returned_exprs(exprs, returned)),
            Expr::Try {
                exprs,
                of_clauses,
                catch_clauses,
                ..
            } => {
                if of_clauses.is_empty() {
                    self.collect_returned_exprs(exprs, returned);
                }
                of_clauses
                    .iter()
                    .map(|clause| &clause.exprs)
                    .chain(catch_clauses.iter().map(|clause| &clause.exprs))
                    .for_each(|exprs| self.collect_returned_exprs(exprs, returned));
            }
            _ => returned.push(expr),
        }
    }

    pub fn get_any(&self, id: AnyExprId) -> AnyExprRef<'_> {
        match id {
            AnyExprId::Expr(expr_id) => AnyExprRef::Expr(&self[expr_id]),
            AnyExprId::Pat(pat_id) => AnyExprRef::Pat(&self[pat_id]),
            AnyExprId::TypeExpr(type_id) => AnyExprRef::TypeExpr(&self[type_id]),
            AnyExprId::Term(term_id) => AnyExprRef::Term(&self[term_id]),
        }
    }

    pub fn expr_id(&self, expr: &Expr) -> Option<ExprId> {
        self.exprs
            .iter()
            .find_map(|(k, v)| if v == expr { Some(k) } else { None })
    }

    pub fn is_macro(&self, id: AnyExprId) -> bool {
        match id {
            AnyExprId::Expr(idx) => match &self.exprs[idx] {
                Expr::MacroCall { .. } => true,
                _ => false,
            },
            AnyExprId::Pat(idx) => match &self.pats[idx] {
                Pat::MacroCall { .. } => true,
                _ => false,
            },
            AnyExprId::TypeExpr(idx) => match &self.type_exprs[idx] {
                TypeExpr::MacroCall { .. } => true,
                _ => false,
            },
            AnyExprId::Term(idx) => match &self.terms[idx] {
                Term::MacroCall { .. } => true,
                _ => false,
            },
        }
    }

    pub fn fold_expr<T>(
        &self,
        strategy: Strategy,
        expr_id: ExprId,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        FoldCtx::fold_expr(strategy, self, expr_id, initial, callback)
    }

    pub fn fold_pat<T>(
        &self,
        strategy: Strategy,
        pat_id: PatId,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        FoldCtx::fold_pat(strategy, self, pat_id, initial, callback)
    }

    // -----------------------------------------------------------------
    // HIR API. Perhaps move to its own struct some time.

    /// Given an HIR `AnyExprId` for a `Map` literal possibly
    /// containing maps as key values, look up the series of keys in
    /// the `path`.
    pub fn lookup_map_path(&self, map_id: AnyExprId, path: &[String]) -> Option<AnyExprId> {
        let key = path.first()?;
        match map_id {
            AnyExprId::Expr(id) => {
                match &self[id] {
                    Expr::Map { fields } => fields.iter().find_map(|(key_id, val_id)| match &self
                        [*key_id]
                    {
                        Expr::Literal(Literal::Atom(atom)) => {
                            if &atom.as_string() == key {
                                if path.len() == 1 {
                                    Some(AnyExprId::Expr(*val_id))
                                } else {
                                    self.lookup_map_path(AnyExprId::Expr(*val_id), &path[1..])
                                }
                            } else {
                                None
                            }
                        }
                        _ => None,
                    }),
                    _ => None,
                }
            }
            AnyExprId::Pat(id) => match &self[id] {
                Pat::Map { fields } => {
                    fields
                        .iter()
                        .find_map(|(key_id, val_id)| match &self[*key_id] {
                            Expr::Literal(Literal::Atom(atom)) => {
                                if &atom.as_string() == key {
                                    if path.len() == 1 {
                                        Some(AnyExprId::Pat(*val_id))
                                    } else {
                                        self.lookup_map_path(AnyExprId::Pat(*val_id), &path[1..])
                                    }
                                } else {
                                    None
                                }
                            }
                            _ => None,
                        })
                }
                _ => None,
            },
            AnyExprId::TypeExpr(id) => match &self[id] {
                TypeExpr::Map { fields } => {
                    fields
                        .iter()
                        .find_map(|(key_id, _op, val_id)| match &self[*key_id] {
                            TypeExpr::Literal(Literal::Atom(atom)) => {
                                if &atom.as_string() == key {
                                    if path.len() == 1 {
                                        Some(AnyExprId::TypeExpr(*val_id))
                                    } else {
                                        self.lookup_map_path(
                                            AnyExprId::TypeExpr(*val_id),
                                            &path[1..],
                                        )
                                    }
                                } else {
                                    None
                                }
                            }
                            _ => None,
                        })
                }
                _ => None,
            },
            AnyExprId::Term(id) => {
                match &self[id] {
                    Term::Map { fields } => fields.iter().find_map(|(key_id, val_id)| match &self
                        [*key_id]
                    {
                        Term::Literal(Literal::Atom(atom)) => {
                            if &atom.as_string() == key {
                                if path.len() == 1 {
                                    Some(AnyExprId::Term(*val_id))
                                } else {
                                    self.lookup_map_path(AnyExprId::Term(*val_id), &path[1..])
                                }
                            } else {
                                None
                            }
                        }
                        _ => None,
                    }),
                    _ => None,
                }
            }
        }
    }
}

impl FunctionBody {
    pub(crate) fn function_body_with_source_dispatch(
        db: &dyn DefDatabase,
        function_id: InFile<FunctionDefId>,
    ) -> (Arc<FunctionBody>, Vec<Arc<BodySourceMap>>) {
        db.function_body_with_source_interned(crate::InternedInFileFunctionDef::new(
            db,
            function_id,
        ))
    }

    pub(crate) fn function_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileFunctionDef,
    ) -> (Arc<FunctionBody>, Vec<Arc<BodySourceMap>>) {
        let function_id = fid.value(db);
        let def_map = db.def_map(function_id.file_id);
        if let Some(fun_def) = def_map.get_by_function_id(&function_id) {
            let fun_asts = fun_def.source(db.upcast());
            let form_list = db.file_form_list(function_id.file_id);
            let mut source_maps = Vec::with_capacity(fun_def.function_clause_ids.len());
            let mut clause_ids: Vec<FunctionClauseId> =
                Vec::with_capacity(fun_def.function_clause_ids.len());
            // `clause_ids` is built parallel to the `clauses` Arena: one entry
            // per Arena clause. A macro call that expands to multiple function
            // clauses contributes the same `FunctionClauseId` repeatedly so
            // that callers indexing by Arena `ClauseId` always find a matching
            // source clause id.
            let clauses: Arena<Arc<FunctionClauseBody>> = fun_def
                .function_clause_ids
                .iter()
                .zip(fun_asts.iter())
                .flat_map(|(&clause_id, fun_ast)| {
                    let clause_id_in_file = InFile::new(function_id.file_id, clause_id);
                    match fun_ast.clause() {
                        Some(ast::FunctionOrMacroClause::FunctionClause(_)) => {
                            // Non-macro clause: delegate to per-clause salsa
                            // query, sharing Arc<FunctionClauseBody> instances
                            // with the per-clause cache.
                            let (clause_body, source_map) =
                                db.function_clause_body_with_source(clause_id_in_file);
                            vec![(clause_body, source_map, clause_id)]
                        }
                        Some(clause_ast) => {
                            // Macro clause: lower directly, since macro
                            // expansion can produce multiple clauses that
                            // share this clause_id.
                            let function = &form_list[clause_id];
                            let body_origin = BodyOrigin::new(
                                function_id.file_id,
                                FormIdx::FunctionClause(clause_id),
                            );
                            let mut ctx = lower::Ctx::new(db, body_origin);
                            ctx.set_macro_defs_from_preprocessor(
                                function_id.file_id,
                                function.pp_ctx.env,
                            );
                            ctx.set_function_info(&function.name);
                            ctx.lower_clause_or_macro_body(clause_ast, &clause_id_in_file, None)
                                .map(|(body, source_map)| {
                                    (Arc::new(body), Arc::new(source_map), clause_id)
                                })
                                .collect()
                        }
                        None => vec![],
                    }
                })
                .map(|(clause_body, source_map, clause_id)| {
                    source_maps.push(source_map);
                    clause_ids.push(clause_id);
                    clause_body
                })
                .collect();

            let mut body = FunctionBody {
                function_id,
                clause_ids,
                clauses,
                spec: None,
            };
            if let Some(spec) = &fun_def.spec {
                let spec = db.spec_body(InFile::new(spec.file.file_id, spec.spec_id));
                body.spec = Some(spec);
            }
            (Arc::new(body), source_maps)
        } else {
            (
                Arc::new(FunctionBody {
                    function_id,
                    clause_ids: vec![],
                    clauses: Arena::default(),
                    spec: None,
                }),
                vec![],
            )
        }
    }

    pub fn form_id(&self, clause_id: ClauseId) -> Option<FormIdx> {
        let n: u32 = clause_id.into_raw().into();
        let function_id = self.clause_ids.get(n as usize)?;
        Some(FormIdx::FunctionClause(*function_id))
    }

    pub fn spec_body(&self) -> Option<Arc<SpecBody>> {
        self.spec.as_ref().map(|spec| spec.clone())
    }

    pub fn print(&self, db: &dyn InternDatabase, form: &FunctionClause) -> String {
        pretty::print_function_clause(db, self, form)
    }

    pub fn tree_print(&self, strategy: Strategy) -> String {
        tree_print::print_function(self, strategy)
    }

    pub fn valid_clause_id(&self, ast_clause_id: AstClauseId) -> Option<ClauseId> {
        if ast_clause_id.clause_id.into_raw() < RawIdx::from(self.clauses.len() as u32) {
            Some(ast_clause_id.clause_id)
        } else {
            None
        }
    }
}

impl FunctionClauseBody {
    pub(crate) fn function_clause_body_with_source_dispatch(
        db: &dyn DefDatabase,
        function_clause_id: InFile<FunctionClauseId>,
    ) -> (Arc<FunctionClauseBody>, Arc<BodySourceMap>) {
        db.function_clause_body_with_source_interned(crate::InternedInFileFunctionClause::new(
            db,
            function_clause_id,
        ))
    }

    pub(crate) fn function_clause_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileFunctionClause,
    ) -> (Arc<FunctionClauseBody>, Arc<BodySourceMap>) {
        let function_clause_id = fid.value(db);
        fn empty(origin: BodyOrigin) -> (Arc<FunctionClauseBody>, Arc<BodySourceMap>) {
            (
                Arc::new(FunctionClauseBody {
                    name: None,
                    from_macro: None,
                    body: Arc::new(Body::new(origin)),
                    clause: Clause::default(),
                }),
                Arc::new(BodySourceMap::default()),
            )
        }

        let form_list = db.file_form_list(function_clause_id.file_id);
        let function = &form_list[function_clause_id.value];
        let function_ast = function
            .form_id
            .get(&function_clause_id.file_syntax(db.upcast()));
        let body_origin = BodyOrigin::new(
            function_clause_id.file_id,
            FormIdx::FunctionClause(function_clause_id.value),
        );
        if let Some(clause_ast) = function_ast.clause() {
            let mut ctx = lower::Ctx::new(db, body_origin);
            ctx.set_macro_defs_from_preprocessor(function_clause_id.file_id, function.pp_ctx.env);
            ctx.set_function_info(&function.name);
            if let Some((body, source_map)) = ctx
                .lower_clause_or_macro_body(clause_ast, &function_clause_id, None)
                .next()
            {
                (Arc::new(body), Arc::new(source_map))
            } else {
                empty(body_origin)
            }
        } else {
            empty(body_origin)
        }
    }

    /// Lower a clause after token expansion, without a database for written macros.
    pub fn from_expanded_clause(
        form: InFile<FormId<ast::Form>>,
        ordinal: ExpandedClauseOrdinal,
        clause: &ast::FunctionClause,
        imports: &FunctionImports,
    ) -> (Self, ExpandedBodySourceMap) {
        let origin = BodyOrigin::ExpandedClause { form, ordinal };
        let mut source_map = ExpandedBodySourceMap::default();
        let mut ctx = lower::Ctx::new_for_expanded(origin, imports, &mut source_map);
        ctx.set_function_info_from_ast(clause);
        let (body, _) = ctx.lower_function_clause(clause, None);
        (body, source_map)
    }

    pub(crate) fn lower_clause_body(
        db: &dyn DefDatabase,
        clause_ast: &ast::FunctionClause,
        clause_id: &InFile<FunctionClauseId>,
        macrostack: MacroInformation,
        macro_def: Option<(InFile<DefineId>, Vec<ast::MacroExpr>)>,
    ) -> (FunctionClauseBody, BodySourceMap) {
        let form_list = db.file_form_list(clause_id.file_id);
        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(clause_id.file_id, FormIdx::FunctionClause(clause_id.value)),
        );
        ctx.set_macro_defs_from_preprocessor(
            clause_id.file_id,
            form_list[clause_id.value].pp_ctx.env,
        );
        // Install the macro stack *before* resolving the function name. When the
        // clause head comes from a macro (e.g. `?TEST(read_test).` expanding to
        // `read_test(Config) -> ...`), the name token is a macro parameter that
        // can only be resolved by walking the macro stack. Resolving it first
        // would leave `function_info` unset and make `?FUNCTION_NAME` /
        // `?FUNCTION_ARITY` in the body expand to the macro name/arity instead of
        // the real function. This keeps name resolution consistent with how the
        // head itself is lowered in `lower_function_clause`.
        ctx.set_macro_information(macrostack);
        ctx.set_function_info_from_ast(clause_ast);
        let from_macro =
            macro_def.map(|(macro_def, args)| ctx.lower_top_level_macro(args, macro_def));
        let (body, source_map) = ctx.lower_function_clause(clause_ast, from_macro);
        (body, source_map)
    }

    pub fn tree_print(&self) -> String {
        self.tree_print_with_strategy(Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        })
    }

    pub fn tree_print_with_strategy(&self, strategy: Strategy) -> String {
        tree_print::print_function_clause_with_strategy(self, strategy)
    }

    pub fn tree_print_with_range(&self, strategy: Strategy, source_map: &BodySourceMap) -> String {
        tree_print::print_function_clause_with_strategy_and_range(self, strategy, source_map)
    }

    pub fn fold<T>(&self, strategy: Strategy, initial: T, callback: AnyCallBack<'_, T>) -> T {
        match &self.from_macro {
            Some(from_macro) if strategy.macros == MacroStrategy::DoNotExpand => {
                FoldCtx::fold_exprs(strategy, &self.body, &from_macro.args, initial, callback)
            }
            _ => {
                let acc1 = self.clause.pats.iter().enumerate().fold(
                    initial,
                    |acc_inner, (idx, pat_id)| {
                        FoldCtx::fold_pat_as_arg(
                            strategy, &self.body, *pat_id, acc_inner, idx, callback,
                        )
                    },
                );

                let acc2 = self
                    .clause
                    .guards
                    .iter()
                    .flatten()
                    .fold(acc1, |acc_inner, expr_id| {
                        FoldCtx::fold_expr_with_parents(
                            strategy,
                            &self.body,
                            *expr_id,
                            vec![ParentId::Constructor(Constructor::Guard)],
                            acc_inner,
                            callback,
                        )
                    });

                self.clause.exprs.iter().fold(acc2, |acc_inner, expr_id| {
                    FoldCtx::fold_expr(strategy, &self.body, *expr_id, acc_inner, callback)
                })
            }
        }
    }
}

impl TypeBody {
    pub(crate) fn type_body_with_source_dispatch(
        db: &dyn DefDatabase,
        type_alias_id: InFile<TypeAliasId>,
    ) -> (Arc<TypeBody>, Arc<BodySourceMap>) {
        db.type_body_with_source_interned(crate::InternedInFileTypeAlias::new(db, type_alias_id))
    }

    pub(crate) fn type_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileTypeAlias,
    ) -> (Arc<TypeBody>, Arc<BodySourceMap>) {
        let type_alias_id = fid.value(db);
        let form_list = db.file_form_list(type_alias_id.file_id);
        let pp_ctx_env = match &form_list[type_alias_id.value] {
            TypeAlias::Regular { pp_ctx, .. } => pp_ctx.env,
            TypeAlias::Nominal { pp_ctx, .. } => pp_ctx.env,
            TypeAlias::Opaque { pp_ctx, .. } => pp_ctx.env,
        };
        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(
                type_alias_id.file_id,
                FormIdx::TypeAlias(type_alias_id.value),
            ),
        );
        ctx.set_macro_defs_from_preprocessor(type_alias_id.file_id, pp_ctx_env);
        let source = type_alias_id.file_syntax(db.upcast());
        let (body, source_map) = match form_list[type_alias_id.value] {
            TypeAlias::Regular { form_id, .. } => ctx.lower_type_alias(&form_id.get(&source)),
            TypeAlias::Nominal { form_id, .. } => ctx.lower_nominal_type(&form_id.get(&source)),
            TypeAlias::Opaque { form_id, .. } => ctx.lower_opaque_type_alias(&form_id.get(&source)),
        };
        (Arc::new(body), Arc::new(source_map))
    }

    /// Lower a type written outside any file, such as a type read from a config
    /// file, into the same HIR form as types in source. Callers can then compare
    /// it with code structurally (e.g. by printing both), so built-in types
    /// match with or without their `erlang:` qualifier and spacing and
    /// parentheses do not matter. The regular lowering starts from a form in a
    /// file, so it cannot be used here: `text` is wrapped in a `-type`
    /// attribute and lowered with no file, as SSR patterns are.
    ///
    /// Returns `None` unless `text` is a single type that lowers completely;
    /// macros are rejected, since there is no file to resolve them against.
    pub fn lower_standalone(db: &dyn DefDatabase, text: &str) -> Option<TypeBody> {
        let parse = SourceFile::parse_text(&format!("-type standalone() :: {text}."));
        if !parse.errors().is_empty() {
            return None;
        }
        let source = parse.tree();
        if source
            .syntax()
            .descendants()
            .any(|node| ast::MacroCallExpr::can_cast(node.kind()))
        {
            return None;
        }
        let mut forms = source.forms();
        let type_alias = ast::TypeAlias::cast(forms.next()?.syntax().clone())?;
        if forms.next().is_some() {
            return None;
        }
        let (body, _source_map) = lower::Ctx::new(db, BodyOrigin::Invalid(SSR_SOURCE_FILE_ID))
            .lower_type_alias(&type_alias);
        if body
            .body
            .type_exprs
            .iter()
            .any(|(_, ty)| matches!(ty, TypeExpr::Missing))
        {
            return None;
        }
        Some(body)
    }

    pub fn print(&self, db: &dyn InternDatabase, form: &TypeAlias) -> String {
        pretty::print_type_alias(db, self, form)
    }

    pub fn tree_print(&self, form: &TypeAlias) -> String {
        tree_print::print_type_alias(self, form)
    }

    pub fn tree_print_with_strategy(&self, form: &TypeAlias, strategy: Strategy) -> String {
        tree_print::print_type_alias_with_strategy(self, form, strategy)
    }
}

impl DefineBody {
    pub(crate) fn define_body_with_source_dispatch(
        db: &dyn DefDatabase,
        define_id: InFile<DefineId>,
    ) -> (Arc<DefineBody>, Arc<BodySourceMap>) {
        db.define_body_with_source_interned(crate::InternedInFileDefine::new(db, define_id))
    }

    pub(crate) fn define_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileDefine,
    ) -> (Arc<DefineBody>, Arc<BodySourceMap>) {
        let define_id = fid.value(db);
        let form_list = db.file_form_list(define_id.file_id);
        let source = define_id.file_syntax(db.upcast());
        let define = &form_list[define_id.value];
        let define_ast = define.form_id.get(&source);
        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::Define {
                file_id: define_id.file_id,
                define_id: define_id.value,
            },
        );
        ctx.set_macro_defs_from_preprocessor(define_id.file_id, define.pp_ctx.env);
        let (body, source_map) = ctx.lower_define(&define_ast);
        (Arc::new(body), Arc::new(source_map))
    }

    pub fn tree_print(&self, form: &Define) -> String {
        tree_print::print_define(self, form)
    }
}

impl ConditionBody {
    pub(crate) fn condition_body_with_source_dispatch(
        db: &dyn DefDatabase,
        cond_id: InFile<PPConditionId>,
    ) -> Option<(Arc<ConditionBody>, Arc<BodySourceMap>)> {
        db.condition_body_with_source_interned(crate::InternedInFilePPCondition::new(db, cond_id))
    }

    pub(crate) fn condition_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFilePPCondition,
    ) -> Option<(Arc<ConditionBody>, Arc<BodySourceMap>)> {
        let cond_id = fid.value(db);
        let form_list = db.file_form_list(cond_id.file_id);
        let source = cond_id.file_syntax(db.upcast());
        let condition = &form_list[cond_id.value];

        // Only If and Elif have condition expressions
        let expr = match condition {
            PPCondition::If { form_id, .. } => form_id.get(&source).cond()?,
            PPCondition::Elif { form_id, .. } => form_id.get(&source).cond()?,
            _ => return None, // No expression for Ifdef/Ifndef/Else/Endif
        };

        // Fetch macro definition snapshots to get the point-in-time macro
        // definitions that were active when this condition was encountered.
        // This gives us the same macro state the preprocessor used, so we
        // resolve user-defined macros correctly instead of falling back to
        // db.resolve_macro() which has no branch awareness.
        let env = db.project_macro_environment(cond_id.file_id);
        let defs = db.file_macro_defs(cond_id.file_id, env);
        let macro_defs = defs.condition_macro_defs(cond_id.value).cloned();

        let (body, source_map, root_expr) = lower_condition_body(
            db,
            cond_id.file_id,
            cond_id.value,
            &expr,
            None,
            macro_defs.as_ref().map(|defs| defs.as_ref()),
        );

        Some((
            Arc::new(ConditionBody {
                body,
                expr: root_expr,
            }),
            Arc::new(source_map),
        ))
    }

    pub fn tree_print(&self, condition: &PPCondition) -> String {
        tree_print::print_condition(self, condition)
    }
}

impl SsrBody {
    pub fn ssr_body_with_source_query(
        db: &dyn DefDatabase,
        ssr_source: SsrSource,
    ) -> Option<(Arc<SsrBody>, Arc<BodySourceMap>)> {
        let text = db.lookup_ssr(ssr_source);
        let parse = SourceFile::parse_text(&text);
        if !parse.errors().is_empty() {
            // We should perhaps report the errors, but then do not
            // fit in with the general usage of other body and map
            // queries
            return None;
        }

        let form = parse.tree().forms().next()?;
        let ssr_ast = ast::SsrDefinition::cast(form.syntax().clone())?;

        let (body, source_map) =
            lower::Ctx::new(db, BodyOrigin::for_ssr(ssr_source)).lower_ssr(ssr_source, &ssr_ast)?;
        Some((Arc::new(body), Arc::new(source_map)))
    }

    pub fn print(&self, db: &dyn InternDatabase) -> String {
        pretty::print_ssr(db, self)
    }

    pub fn tree_print(&self) -> String {
        tree_print::print_ssr(self)
    }
}

pub enum SpecOrCallback {
    Spec(Spec),
    Callback(Callback),
}

impl SpecBody {
    pub(crate) fn spec_body_with_source_dispatch(
        db: &dyn DefDatabase,
        spec_id: InFile<SpecId>,
    ) -> (Arc<SpecBody>, Arc<BodySourceMap>) {
        db.spec_body_with_source_interned(crate::InternedInFileSpec::new(db, spec_id))
    }

    pub(crate) fn spec_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileSpec,
    ) -> (Arc<SpecBody>, Arc<BodySourceMap>) {
        let spec_id = fid.value(db);
        let form_list = db.file_form_list(spec_id.file_id);
        let spec_ast = form_list[spec_id.value]
            .form_id
            .get(&spec_id.file_syntax(db.upcast()));

        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(spec_id.file_id, FormIdx::Spec(spec_id.value)),
        );
        ctx.set_macro_defs_from_preprocessor(spec_id.file_id, form_list[spec_id.value].pp_ctx.env);
        let (body, source_map) = ctx.lower_spec(&spec_ast);
        (Arc::new(body), Arc::new(source_map))
    }

    pub(crate) fn callback_body_with_source_dispatch(
        db: &dyn DefDatabase,
        callback_id: InFile<CallbackId>,
    ) -> (Arc<SpecBody>, Arc<BodySourceMap>) {
        db.callback_body_with_source_interned(crate::InternedInFileCallback::new(db, callback_id))
    }

    pub(crate) fn callback_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileCallback,
    ) -> (Arc<SpecBody>, Arc<BodySourceMap>) {
        let callback_id = fid.value(db);
        let form_list = db.file_form_list(callback_id.file_id);
        let callback_ast = form_list[callback_id.value]
            .form_id
            .get(&callback_id.file_syntax(db.upcast()));

        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(callback_id.file_id, FormIdx::Callback(callback_id.value)),
        );
        ctx.set_macro_defs_from_preprocessor(
            callback_id.file_id,
            form_list[callback_id.value].pp_ctx.env,
        );
        let (body, source_map) = ctx.lower_callback(&callback_ast);
        (Arc::new(body), Arc::new(source_map))
    }

    pub fn spec_id(&self) -> Option<SpecId> {
        if let BodyOrigin::FormIdx {
            file_id: _,
            form_id: FormIdx::Spec(spec_id),
        } = self.body.origin
        {
            Some(spec_id)
        } else {
            None
        }
    }

    pub fn print(&self, db: &dyn InternDatabase, form: SpecOrCallback) -> String {
        pretty::print_spec(db, self, form)
    }

    pub fn tree_print(&self, form: SpecOrCallback) -> String {
        tree_print::print_spec(self, &form)
    }
}

impl RecordBody {
    pub(crate) fn record_body_with_source_dispatch(
        db: &dyn DefDatabase,
        record_id: InFile<RecordId>,
    ) -> (Arc<RecordBody>, Arc<BodySourceMap>) {
        db.record_body_with_source_interned(crate::InternedInFileRecord::new(db, record_id))
    }

    pub(crate) fn record_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileRecord,
    ) -> (Arc<RecordBody>, Arc<BodySourceMap>) {
        let record_id = fid.value(db);
        let form_list = db.file_form_list(record_id.file_id);
        let record = &form_list[record_id.value];
        let record_ast = record.form_id.get(&record_id.file_syntax(db.upcast()));

        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(record_id.file_id, FormIdx::Record(record_id.value)),
        );
        ctx.set_macro_defs_from_preprocessor(record_id.file_id, record.pp_ctx.env);
        let (body, source_map) = ctx.lower_record(record, &record_ast);
        (Arc::new(body), Arc::new(source_map))
    }

    pub fn print(
        &self,
        db: &dyn InternDatabase,
        form_list: &FormList,
        record_id: RecordId,
    ) -> String {
        let form = &form_list[record_id];
        pretty::print_record(db, self, form, form_list)
    }

    pub fn tree_print(&self, form: &Record) -> String {
        tree_print::print_record(self, form)
    }
}

pub enum AnyAttribute {
    CompileOption(CompileOption),
    Attribute(Attribute),
    ModuleDocAttribute,
    ModuleDocMetadataAttribute,
    DocAttribute,
    DocMetadataAttribute,
}

impl AttributeBody {
    pub(crate) fn attribute_body_with_source_dispatch(
        db: &dyn DefDatabase,
        attribute_id: InFile<AttributeId>,
    ) -> (Arc<AttributeBody>, Arc<BodySourceMap>) {
        db.attribute_body_with_source_interned(crate::InternedInFileAttribute::new(
            db,
            attribute_id,
        ))
    }

    pub(crate) fn attribute_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileAttribute,
    ) -> (Arc<AttributeBody>, Arc<BodySourceMap>) {
        let attribute_id = fid.value(db);
        let form_list = db.file_form_list(attribute_id.file_id);
        let attribute_ast = form_list[attribute_id.value]
            .form_id
            .get(&attribute_id.file_syntax(db.upcast()));

        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(attribute_id.file_id, FormIdx::Attribute(attribute_id.value)),
        );
        ctx.set_macro_defs_from_preprocessor(
            attribute_id.file_id,
            form_list[attribute_id.value].pp_ctx.env,
        );
        let (body, source_map) = ctx.lower_attribute(&attribute_ast);
        (Arc::new(body), Arc::new(source_map))
    }

    pub(crate) fn compile_body_with_source_dispatch(
        db: &dyn DefDatabase,
        attribute_id: InFile<CompileOptionId>,
    ) -> (Arc<AttributeBody>, Arc<BodySourceMap>) {
        db.compile_body_with_source_interned(crate::InternedInFileCompileOption::new(
            db,
            attribute_id,
        ))
    }

    pub(crate) fn compile_body_with_source_inner(
        db: &dyn DefDatabase,
        fid: crate::InternedInFileCompileOption,
    ) -> (Arc<AttributeBody>, Arc<BodySourceMap>) {
        let attribute_id = fid.value(db);
        let form_list = db.file_form_list(attribute_id.file_id);
        let attribute_ast = form_list[attribute_id.value]
            .form_id
            .get(&attribute_id.file_syntax(db.upcast()));

        let mut ctx = lower::Ctx::new(
            db,
            BodyOrigin::new(
                attribute_id.file_id,
                FormIdx::CompileOption(attribute_id.value),
            ),
        );
        ctx.set_macro_defs_from_preprocessor(
            attribute_id.file_id,
            form_list[attribute_id.value].pp_ctx.env,
        );
        let (body, source_map) = ctx.lower_compile(&attribute_ast);
        (Arc::new(body), Arc::new(source_map))
    }

    pub fn print(&self, db: &dyn InternDatabase, form: AnyAttribute) -> String {
        pretty::print_attribute(db, self, &form)
    }

    pub fn tree_print(&self, form: AnyAttribute) -> String {
        tree_print::print_attribute(self, &form)
    }
}

impl Index<ClauseId> for FunctionBody {
    type Output = Arc<FunctionClauseBody>;

    fn index(&self, index: ClauseId) -> &Self::Output {
        &self.clauses[index]
    }
}

impl Index<&ClauseId> for FunctionBody {
    type Output = Arc<FunctionClauseBody>;

    fn index(&self, index: &ClauseId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<ExprId> for FoldBody<'_> {
    type Output = Expr;

    fn index(&self, index: ExprId) -> &Self::Output {
        match &self.body.exprs[index] {
            Expr::Paren { expr } => match self.parens {
                ParenStrategy::VisibleParens => &self.body.exprs[index],
                ParenStrategy::InvisibleParens => self.index(*expr),
            },
            expr @ Expr::MacroCall { expansion, .. } => match self.visible_macros() {
                VisibleMacros::Yes => expr,
                VisibleMacros::No => self.index(*expansion),
            },
            expr => expr,
        }
    }
}

impl Index<&ExprId> for FoldBody<'_> {
    type Output = Expr;

    fn index(&self, index: &ExprId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<ExprId> for Body {
    type Output = Expr;

    fn index(&self, index: ExprId) -> &Self::Output {
        // "look through" macro expansion and parens
        match &self.exprs[index] {
            Expr::MacroCall { expansion, .. } => self.index(*expansion),
            Expr::Paren { expr } => self.index(*expr),
            expr => expr,
        }
    }
}

impl Index<&ExprId> for Body {
    type Output = Expr;

    fn index(&self, index: &ExprId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<PatId> for FoldBody<'_> {
    type Output = Pat;

    fn index(&self, index: PatId) -> &Self::Output {
        // Apply the visibility strategies to macros and parens
        match &self.body.pats[index] {
            Pat::Paren { pat } => match self.parens {
                ParenStrategy::VisibleParens => &self.body.pats[index],
                ParenStrategy::InvisibleParens => self.index(*pat),
            },
            pat @ Pat::MacroCall { expansion, .. } => match self.visible_macros() {
                VisibleMacros::Yes => pat,
                VisibleMacros::No => self.index(*expansion),
            },
            pat => pat,
        }
    }
}

impl Index<&PatId> for FoldBody<'_> {
    type Output = Pat;

    fn index(&self, index: &PatId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<PatId> for Body {
    type Output = Pat;

    fn index(&self, index: PatId) -> &Self::Output {
        // "look through" macro expansion and parens.
        match &self.pats[index] {
            Pat::MacroCall { expansion, .. } => self.index(*expansion),
            Pat::Paren { pat } => self.index(*pat),
            pat => pat,
        }
    }
}

impl Index<&PatId> for Body {
    type Output = Pat;

    fn index(&self, index: &PatId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<TypeExprId> for FoldBody<'_> {
    type Output = TypeExpr;

    fn index(&self, index: TypeExprId) -> &Self::Output {
        // Apply the visibility strategies to macros and parens
        match &self.body.type_exprs[index] {
            TypeExpr::Paren { ty } => match self.parens {
                ParenStrategy::VisibleParens => &self.body.type_exprs[index],
                ParenStrategy::InvisibleParens => self.index(*ty),
            },
            type_expr @ TypeExpr::MacroCall { expansion, .. } => match self.visible_macros() {
                VisibleMacros::Yes => type_expr,
                VisibleMacros::No => self.index(*expansion),
            },
            type_expr => type_expr,
        }
    }
}

impl Index<&TypeExprId> for FoldBody<'_> {
    type Output = TypeExpr;

    fn index(&self, index: &TypeExprId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<TypeExprId> for Body {
    type Output = TypeExpr;

    fn index(&self, index: TypeExprId) -> &Self::Output {
        // "look through" macro expansion.
        match &self.type_exprs[index] {
            TypeExpr::MacroCall { expansion, .. } => self.index(*expansion),
            type_expr => type_expr,
        }
    }
}

impl Index<&TypeExprId> for Body {
    type Output = TypeExpr;

    fn index(&self, index: &TypeExprId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<TermId> for FoldBody<'_> {
    type Output = Term;

    fn index(&self, index: TermId) -> &Self::Output {
        // Do not "look through" macro expansion
        match &self.body.terms[index] {
            term @ Term::MacroCall { expansion, .. } => match self.visible_macros() {
                VisibleMacros::Yes => term,
                VisibleMacros::No => self.index(*expansion),
            },
            term => term,
        }
    }
}

impl Index<&TermId> for FoldBody<'_> {
    type Output = Term;

    fn index(&self, index: &TermId) -> &Self::Output {
        self.index(*index)
    }
}

impl Index<TermId> for Body {
    type Output = Term;

    fn index(&self, index: TermId) -> &Self::Output {
        // "look through" macro expansion.
        match &self.terms[index] {
            Term::MacroCall { expansion, .. } => self.index(*expansion),
            term => term,
        }
    }
}

impl Index<&TermId> for Body {
    type Output = Term;

    fn index(&self, index: &TermId) -> &Self::Output {
        self.index(*index)
    }
}

pub type ExprSource = InFileAstPtr<ast::Expr>;

pub type MacroSource = InFileAstPtr<ast::MacroCallExpr>;

/// Lightweight diagnostic for body lowering
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BodyDiagnostic {
    /// Macro failed to expand/resolve
    UnresolvedMacro(MacroSource),
    /// Include failed to resolve
    UnresolvedInclude(InFile<IncludeAttributeId>),
    /// Invalid preprocessor condition (unsupported expression, undefined macro, etc.)
    InvalidPPCondition {
        cond_id: InFile<PPConditionId>,
        message: String,
    },
}

impl BodyDiagnostic {
    pub fn file_id(&self) -> FileId {
        match self {
            BodyDiagnostic::UnresolvedMacro(src) => src.file_id(),
            BodyDiagnostic::UnresolvedInclude(include) => include.file_id,
            BodyDiagnostic::InvalidPPCondition { cond_id, .. } => cond_id.file_id,
        }
    }
}

#[derive(Clone, PartialEq, Eq, Debug, Hash)]
pub struct InFileAstPtr<T>(InFile<AstPtr<T>>)
where
    T: AstNode,
    InFile<AstPtr<T>>: Copy;

impl<T> Copy for InFileAstPtr<T>
where
    T: AstNode + std::clone::Clone,
    InFile<AstPtr<T>>: Copy,
{
}

impl<T: AstNode> InFileAstPtr<T> {
    pub fn new(file_id: FileId, ptr: AstPtr<T>) -> InFileAstPtr<T> {
        Self(InFile::new(file_id, ptr))
    }

    fn from_infile(in_file: InFile<&T>) -> InFileAstPtr<T> {
        InFileAstPtr::new(in_file.file_id, AstPtr::new(in_file.value))
    }

    pub fn file_id(&self) -> FileId {
        self.0.file_id
    }

    // Restrict access to the bare AstPtr. This allows us to prevent
    // calls to AstPtr::to_node with the incorrect SourceFile ast.
    // Because HIR expands macros, when walking the HIR ast you can
    // easily have an original ast item originating from a different
    // file, and it will then panic.
    pub(crate) fn value(&self) -> AstPtr<T> {
        self.0.value
    }

    pub fn to_node(&self, parse: &InFile<ast::SourceFile>) -> Option<T> {
        if self.0.file_id == parse.file_id {
            Some(self.0.value.to_node(parse.value.syntax()))
        } else {
            None
        }
    }
    pub fn to_ast(&self, db: &dyn RootQueryDb) -> T {
        let parse = db.parse(self.file_id());
        self.0.value.to_node(parse.tree().syntax())
    }

    pub fn range(&self) -> FileRange {
        FileRange {
            file_id: self.0.file_id,
            range: self.0.value.syntax_node_ptr().range(),
        }
    }
}

/// A span in expanded syntax, not an offset in a physical file.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ExpandedTextRange(TextRange);

impl ExpandedTextRange {
    fn from_expanded_syntax(range: TextRange) -> Self {
        Self(range)
    }

    /// Cover two spans from the same expanded parse.
    pub fn cover(self, other: Self) -> Self {
        Self(self.0.cover(other.0))
    }

    /// Recover the offset in the owning expanded parse for source projection.
    pub fn into_text_range(self) -> TextRange {
        self.0
    }
}

/// Expression ranges in one expanded parse. These offsets are not file ranges.
#[derive(Default, Debug, Eq, PartialEq)]
pub struct ExpandedBodySourceMap {
    pub(super) expr_ranges: ArenaMap<ExprId, ExpandedTextRange>,
}

impl ExpandedBodySourceMap {
    /// Look up an expression in the same clause arena this map was lowered with.
    pub fn expr_range(&self, expr: ExprId) -> Option<ExpandedTextRange> {
        self.expr_ranges.get(expr).copied()
    }
}

/// A form body together with the mapping from syntax nodes to HIR expression
/// IDs. This is needed to go from e.g. a position in a file to the HIR
/// expression containing it; but for static analysis, got definition, etc.,
/// we want to operate on a structure that is agnostic to the actual positions
/// of expressions in the file, so that we don't recompute results whenever some
/// whitespace is typed, or unrelated details in the file change.
///
/// One complication here is that, due to macro expansion, a single `Body` might
/// be spread across several files. So, for each ExprId and PatId, we record
/// both the FileId and the position inside the file.
#[derive(Default, Debug, Eq, PartialEq)]
pub struct BodySourceMap {
    expr_map: FxHashMap<ExprSource, ExprId>,
    expr_map_back: ArenaMap<ExprId, ExprSource>,
    pat_map: FxHashMap<ExprSource, PatId>,
    pat_map_back: ArenaMap<PatId, ExprSource>,
    type_expr_map: FxHashMap<ExprSource, TypeExprId>,
    type_expr_map_back: ArenaMap<TypeExprId, ExprSource>,
    term_map: FxHashMap<ExprSource, TermId>,
    term_map_back: ArenaMap<TermId, ExprSource>,
    macro_map: FxHashMap<MacroSource, ResolvedMacro>,
    diagnostics: Vec<BodyDiagnostic>,
}

impl BodySourceMap {
    pub fn expr_id(&self, expr: InFile<&ast::Expr>) -> Option<ExprId> {
        self.expr_map.get(&InFileAstPtr::from_infile(expr)).copied()
    }

    pub fn expr(&self, expr_id: ExprId) -> Option<ExprSource> {
        self.expr_map_back.get(expr_id).copied()
    }

    pub fn pat_id(&self, expr: InFile<&ast::Expr>) -> Option<PatId> {
        self.pat_map.get(&InFileAstPtr::from_infile(expr)).copied()
    }

    pub fn pat(&self, pat_id: PatId) -> Option<ExprSource> {
        self.pat_map_back.get(pat_id).copied()
    }

    pub fn type_expr_id(&self, expr: InFile<&ast::Expr>) -> Option<TypeExprId> {
        self.type_expr_map
            .get(&InFileAstPtr::from_infile(expr))
            .copied()
    }

    pub fn type_expr(&self, type_expr_id: TypeExprId) -> Option<ExprSource> {
        self.type_expr_map_back.get(type_expr_id).copied()
    }

    pub fn term_id(&self, expr: InFile<&ast::Expr>) -> Option<TermId> {
        self.term_map.get(&InFileAstPtr::from_infile(expr)).copied()
    }

    pub fn any_id(&self, expr: InFile<&ast::Expr>) -> Option<AnyExprId> {
        let ptr = InFileAstPtr::from_infile(expr);
        let expr_id = self.expr_map.get(&ptr).copied().map(AnyExprId::Expr);
        expr_id
            .or_else(|| self.pat_map.get(&ptr).copied().map(AnyExprId::Pat))
            .or_else(|| {
                self.type_expr_map
                    .get(&ptr)
                    .copied()
                    .map(AnyExprId::TypeExpr)
            })
            .or_else(|| self.term_map.get(&ptr).copied().map(AnyExprId::Term))
    }

    pub fn any(&self, id: AnyExprId) -> Option<ExprSource> {
        match id {
            AnyExprId::Expr(expr_id) => self.expr_map_back.get(expr_id).copied(),
            AnyExprId::Pat(pat_id) => self.pat_map_back.get(pat_id).copied(),
            AnyExprId::TypeExpr(type_id) => self.type_expr_map_back.get(type_id).copied(),
            AnyExprId::Term(term_id) => self.term_map_back.get(term_id).copied(),
        }
    }

    pub fn resolved_macro(&self, call: InFile<&ast::MacroCallExpr>) -> Option<ResolvedMacro> {
        self.macro_map
            .get(&InFileAstPtr::from_infile(call))
            .copied()
    }

    pub fn diagnostics(&self) -> &[BodyDiagnostic] {
        &self.diagnostics
    }
}

#[cfg(test)]
mod local_tests {
    use elp_base_db::FileId;
    use elp_base_db::RootQueryDb;
    use elp_base_db::fixture::WithFixture;
    use elp_syntax::AstNode;
    use elp_syntax::algo::find_node_at_offset;
    use elp_syntax::ast;
    use expect_test::expect;

    use crate::AnyExprId;
    use crate::Body;
    use crate::BodyOrigin;
    use crate::Expr;
    use crate::InFile;
    use crate::Pat;
    use crate::Semantic;
    use crate::Term;
    use crate::TypeExpr;
    use crate::fold::default_fold_body;
    use crate::test_db::TestDB;

    fn check_is_macro_expr(fixture: &str) {
        let (db, fixture) = TestDB::with_fixture(fixture);
        let position = fixture.position();
        let sema = Semantic::new(&db);

        let file_syntax = db.parse(position.file_id).syntax_node();
        let expr: ast::Expr = find_node_at_offset(&file_syntax, position.offset).unwrap();
        let macro_call = sema.to_expr(InFile::new(position.file_id, &expr)).unwrap();
        assert!(
            macro_call
                .body()
                .is_macro(AnyExprId::Expr(macro_call.value))
        );
    }

    fn check_is_macro_pat(fixture: &str) {
        let (db, fixture) = TestDB::with_fixture(fixture);
        let position = fixture.position();
        let sema = Semantic::new(&db);

        let file_syntax = db.parse(position.file_id).syntax_node();
        let pat: ast::Expr = find_node_at_offset(&file_syntax, position.offset).unwrap();
        let macro_call = sema.to_pat(InFile::new(position.file_id, &pat)).unwrap();
        assert!(macro_call.body().is_macro(AnyExprId::Pat(macro_call.value)));
    }

    #[test]
    fn in_macro_expr() {
        check_is_macro_expr(
            r#"
            -module(main).
            -define(SOME_CONST, 1).

            foo() -> ~?SOME_CONST * 1024.
            "#,
        )
    }

    #[test]
    fn in_macro_pat() {
        check_is_macro_pat(
            r#"
            -module(main).
            -define(SOME_CONST, 1).

            foo(~?SOME_CONST) -> 1024.
            "#,
        )
    }

    #[track_caller]
    fn check_map_path_expr(path: &[&str], valid: bool, fixture: &str) {
        let (db, fixture) = TestDB::with_fixture(fixture);
        let position = fixture.position();
        let sema = Semantic::new(&db);

        let file_syntax = db.parse(position.file_id).syntax_node();
        let val: ast::Expr = find_node_at_offset(&file_syntax, position.offset).unwrap();
        let fun: ast::FunDecl = find_node_at_offset(&file_syntax, position.offset).unwrap();
        let map = fun
            .syntax()
            .descendants()
            .find_map(ast::MapExpr::cast)
            .unwrap();
        let in_clause = sema
            .to_expr(InFile::new(position.file_id, &ast::Expr::MapExpr(map)))
            .unwrap();
        let path = path.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        if let Some(found) = in_clause
            .body()
            .lookup_map_path(in_clause.value.into(), &path)
        {
            let astptr_found = in_clause.get_body_map().any(found).unwrap().value();
            let ast_found = astptr_found.to_node(&file_syntax);
            if valid {
                debug_assert_eq!(val, ast_found);
            } else {
                panic!("expected invalid path, found {ast_found:?}");
            }
        } else if valid {
            panic!("expected valid path, nothing found");
        } else {
            // pass
        }
    }

    #[test]
    fn map_path_expr() {
        check_map_path_expr(
            &["k1", "k2"],
            true,
            r#"
            -module(main).

            foo() -> #{ k1 => #{ k2 => v~al}}.
            "#,
        )
    }

    #[test]
    fn map_path_expr_not_found() {
        check_map_path_expr(
            &["k1", "k3"],
            false,
            r#"
            -module(main).

            foo() -> #{ k1 => #{ k2 => v~al}}.
            "#,
        )
    }

    #[test]
    fn verify_index_impl_for_references() {
        let mut body = Body::new(BodyOrigin::Invalid(FileId::from_raw(0)));

        let expr_id = body.exprs.alloc(Expr::Missing);
        let pat_id = body.pats.alloc(Pat::Missing);
        let type_expr_id = body.type_exprs.alloc(TypeExpr::Missing);
        let term_id = body.terms.alloc(Term::Missing);

        let fold_body = &default_fold_body(&body);

        // Test for Expr arena
        let expr = &body[expr_id];
        let expr_using_idref = &body[&expr_id];
        let fold_body_expr = &fold_body[expr_id];
        let fold_body_expr_using_idref = &fold_body[&expr_id];

        let expr_tests = vec![
            expr,
            expr_using_idref,
            fold_body_expr,
            fold_body_expr_using_idref,
        ];

        for test_val in expr_tests {
            expect![[r#"
                Missing
            "#]]
            .assert_debug_eq(test_val);
        }

        // Test for Pat arena
        let pat = &body[pat_id];
        let pat_using_idref = &body[&pat_id];
        let fold_body_pat = &fold_body[pat_id];
        let fold_body_pat_using_idref = &fold_body[&pat_id];

        let pat_tests = vec![
            pat,
            pat_using_idref,
            fold_body_pat,
            fold_body_pat_using_idref,
        ];

        for test_val in pat_tests {
            expect![[r#"
                Missing
            "#]]
            .assert_debug_eq(test_val);
        }

        // Test for TypeExpr arena
        let type_expr = &body[type_expr_id];
        let type_expr_using_idref = &body[&type_expr_id];
        let fold_body_type_expr = &fold_body[type_expr_id];
        let fold_body_type_expr_using_idref = &fold_body[&type_expr_id];

        let type_expr_tests = vec![
            type_expr,
            type_expr_using_idref,
            fold_body_type_expr,
            fold_body_type_expr_using_idref,
        ];

        for test_val in type_expr_tests {
            expect![[r#"
                Missing
            "#]]
            .assert_debug_eq(test_val);
        }

        // Test for Term arena
        let term = &body[term_id];
        let term_using_idref = &body[&term_id];
        let fold_body_term = &fold_body[term_id];
        let fold_body_term_using_idref = &fold_body[&term_id];

        let term_tests = vec![
            term,
            term_using_idref,
            fold_body_term,
            fold_body_term_using_idref,
        ];

        for test_val in term_tests {
            expect![[r#"
                Missing
            "#]]
            .assert_debug_eq(test_val);
        }
    }
}
