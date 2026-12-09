/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Ability to traverse over the hir ast computing a result

use std::sync::Arc;

use elp_base_db::FileId;
use elp_base_db::FileRange;

use crate::AnyExprId;
use crate::Attribute;
use crate::AttributeId;
use crate::Body;
use crate::BodySourceMap;
use crate::CRClause;
use crate::CallTarget;
use crate::Callback;
use crate::CallbackId;
use crate::Clause;
use crate::CompileOption;
use crate::CompileOptionId;
use crate::ComprehensionBuilder;
use crate::ComprehensionExpr;
use crate::Define;
use crate::DefineId;
use crate::Expr;
use crate::ExprId;
use crate::ExprSource;
use crate::FormIdx;
use crate::FunType;
use crate::FunctionDefId;
use crate::HirIdx;
use crate::InFile;
use crate::ListType;
use crate::PPDirective;
use crate::PatId;
use crate::Record;
use crate::RecordFieldBody;
use crate::RecordId;
use crate::Semantic;
use crate::Spec;
use crate::SpecId;
use crate::SpecSig;
use crate::TermId;
use crate::TypeAlias;
use crate::TypeAliasId;
use crate::TypeExpr;
use crate::TypeExprId;
use crate::body::BodyOrigin;
use crate::body::FoldBody;
use crate::expr::AnyExpr;
use crate::expr::MaybeExpr;

// ---------------------------------------------------------------------

/// Choose the appropriate `FoldBody` to ensure macros and parens are
/// visible or not according to the chosen strategy.
pub fn fold_body(strategy: Strategy, body: &Body) -> FoldBody<'_> {
    FoldBody {
        body,
        macros: strategy.macros,
        parens: strategy.parens,
    }
}

pub fn default_fold_body(body: &Body) -> FoldBody<'_> {
    fold_body(
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        body,
    )
}

pub trait Fold {
    type Id;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T;
}

impl Fold for Spec {
    type Id = InFile<SpecId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.spec_body(id);
        body.sigs.iter().fold(initial, |acc, spec_sig| {
            FoldCtx::fold_type_spec_sig(strategy, &body.body, spec_sig, acc, callback)
        })
    }
}

impl Fold for Callback {
    type Id = InFile<CallbackId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: InFile<CallbackId>,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.callback_body(id);
        body.sigs.iter().fold(initial, |acc, spec_sig| {
            FoldCtx::fold_type_spec_sig(strategy, &body.body, spec_sig, acc, callback)
        })
    }
}

impl Fold for TypeAlias {
    type Id = InFile<TypeAliasId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.type_body(id);
        FoldCtx::fold_type_expr(strategy, &body.body, body.ty, initial, callback)
    }
}

impl Fold for Record {
    type Id = InFile<RecordId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.record_body(id);
        body.fields.iter().fold(initial, |acc, item| {
            FoldCtx::fold_record_field_body(strategy, &body.body, item, acc, callback)
        })
    }
}

impl Fold for Attribute {
    type Id = InFile<AttributeId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.attribute_body(id);
        FoldCtx::fold_term(strategy, &body.body, body.value, initial, callback)
    }
}

impl Fold for CompileOption {
    type Id = InFile<CompileOptionId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.compile_body(id);
        FoldCtx::fold_term(strategy, &body.body, body.value, initial, callback)
    }
}

impl Fold for Define {
    type Id = InFile<DefineId>;

    fn fold<T>(
        sema: &Semantic,
        strategy: Strategy,
        id: Self::Id,
        initial: T,
        callback: AnyCallBack<'_, T>,
    ) -> T {
        let body = sema.db.define_body(id);
        FoldCtx::fold_expr(strategy, &body.body, body.expr, initial, callback)
    }
}

// ---------------------------------------------------------------------

/// Fold over the contents of a file.
pub fn fold_file<'a, T>(
    sema: &Semantic,
    strategy: Strategy,
    file_id: FileId,
    initial: T,
    callback: AnyCallBack<'a, T>,
    form_callback: &'a mut dyn FnMut(T, On, FormIdx) -> T,
) -> T {
    let form_list = sema.form_list(file_id);
    form_list.forms().iter().fold(initial, |r, &form_idx| {
        let r = form_callback(r, On::Entry, form_idx);
        let r = match form_idx {
            FormIdx::FunctionClause(function_id) => {
                // We now have only one clause per function, with the
                // FunctionDefId derived from the FunctionId of the
                // first one. So print the whole thing when we have a
                // valid FunctionDefid.
                let def_map = sema.db.def_map(file_id);
                let function_def_id = InFile::new(file_id, FunctionDefId::new(function_id));
                if let Some(_fun_def) = def_map.get_by_function_id(&function_def_id) {
                    sema.fold_function(strategy, function_def_id, r, &mut |a, _, b| callback(a, b))
                } else {
                    r
                }
            }
            FormIdx::TypeAlias(type_alias_id) => sema.fold::<TypeAlias, T>(
                strategy,
                InFile::new(file_id, type_alias_id),
                r,
                &mut |acc, ctx| callback(acc, ctx),
            ),
            FormIdx::Spec(spec_id) => sema.fold::<Spec, T>(
                strategy,
                InFile::new(file_id, spec_id),
                r,
                &mut |acc, ctx| callback(acc, ctx),
            ),
            FormIdx::Callback(callback_id) => sema.fold::<Callback, T>(
                strategy,
                InFile::new(file_id, callback_id),
                r,
                &mut |acc, ctx| callback(acc, ctx),
            ),
            FormIdx::Record(record_id) => sema.fold::<Record, T>(
                strategy,
                InFile::new(file_id, record_id),
                r,
                &mut |acc, ctx| callback(acc, ctx),
            ),
            FormIdx::Attribute(attribute_id) => sema.fold::<Attribute, T>(
                strategy,
                InFile::new(file_id, attribute_id),
                r,
                &mut |acc, ctx| callback(acc, ctx),
            ),
            FormIdx::CompileOption(attribute_id) => sema.fold::<CompileOption, T>(
                strategy,
                InFile::new(file_id, attribute_id),
                r,
                &mut |acc, ctx| callback(acc, ctx),
            ),
            FormIdx::PPDirective(idx) => {
                if let PPDirective::Define(define_id) = &form_list[idx] {
                    sema.fold::<Define, T>(
                        strategy,
                        InFile::new(file_id, *define_id),
                        r,
                        &mut |acc, ctx| callback(acc, ctx),
                    )
                } else {
                    r
                }
            }
            FormIdx::PPCondition(pp_condition_id) => {
                // Only -if and -elif have condition bodies
                if let Some((cond_body, _)) = sema
                    .db
                    .condition_body_with_source(InFile::new(file_id, pp_condition_id))
                {
                    FoldCtx::fold_expr(strategy, &cond_body.body, cond_body.expr, r, callback)
                } else {
                    r
                }
            }
            _ => {
                // Will have to do some time?
                r
            }
        };
        form_callback(r, On::Exit, form_idx)
    })
}

/// Fold over only the functions in a file.
pub fn fold_file_functions<T>(
    sema: &Semantic,
    strategy: Strategy,
    file_id: FileId,
    initial: T,
    callback: AnyCallBack<'_, T>,
) -> T {
    sema.def_map_local(file_id)
        .get_functions()
        .fold(initial, |r, (_na, def)| {
            sema.fold_function(
                strategy,
                InFile::new(file_id, def.function_id),
                r,
                &mut |a, _, b| callback(a, b),
            )
        })
}

// ---------------------------------------------------------------------

#[derive(Debug, Clone, Eq, PartialEq)]
pub enum On {
    Entry,
    Exit,
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum Constructor {
    Guard,
    Arg(usize),
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum ParentId {
    HirIdx(HirIdx),
    Constructor(Constructor),
    TopLevel,
}

#[derive(Debug)]
pub struct AnyCallBackCtx<'a> {
    pub in_macro: Option<(HirIdx, Option<InFile<DefineId>>)>,
    pub parents: &'a Vec<ParentId>,
    pub item_id: AnyExprId,
    pub item: AnyExpr,
    pub body_origin: BodyOrigin,
}

impl AnyCallBackCtx<'_> {
    pub fn body_with_expr_source(
        &self,
        sema: &Semantic,
    ) -> Option<(Arc<Body>, Arc<BodySourceMap>, ExprSource)> {
        let (body, source) = match self.body_origin {
            BodyOrigin::Invalid(_) | BodyOrigin::ExpandedClause { .. } => None,
            BodyOrigin::Condition { file_id, cond_id } => {
                let (cond_body, body_map) = sema
                    .db
                    .condition_body_with_source(InFile::new(file_id, cond_id))?;
                Some((cond_body.body.clone(), body_map))
            }
            BodyOrigin::FormIdx { file_id, form_id } => sema.get_body_and_map(file_id, form_id),
            BodyOrigin::Define { file_id, define_id } => {
                let (define_body, body_map) = sema
                    .db
                    .define_body_with_source(InFile::new(file_id, define_id));
                Some((define_body.body.clone(), body_map))
            }
        }?;
        let ast = source.any(self.item_id)?;
        Some((body, source, ast))
    }

    pub fn find_range(&self, sema: &Semantic) -> Option<(Arc<Body>, FileRange)> {
        let (body, _, ast) = self.body_with_expr_source(sema)?;
        Some((body, ast.range()))
    }

    pub fn form_id(&self) -> Option<FormIdx> {
        match self.body_origin {
            BodyOrigin::Invalid(_) | BodyOrigin::ExpandedClause { .. } => None,
            BodyOrigin::Condition { cond_id, .. } => Some(FormIdx::PPCondition(cond_id)),
            BodyOrigin::FormIdx {
                file_id: _,
                form_id,
            } => Some(form_id),
            BodyOrigin::Define {
                file_id: _,
                define_id: _,
            } => None,
        }
    }

    pub fn in_guard(&self) -> bool {
        self.parents.iter().any(|parent_idx| {
            if let ParentId::Constructor(Constructor::Guard) = parent_idx {
                true
            } else {
                false
            }
        })
    }

    /// If the current item is part of an argument, return the
    /// zero-based argument number in a `Some` value.
    pub fn in_arg(&self) -> Option<usize> {
        self.parents
            .iter()
            .find_map(|parent_idx| {
                if let ParentId::Constructor(Constructor::Arg(i)) = parent_idx {
                    Some(i)
                } else {
                    None
                }
            })
            .copied()
    }

    pub fn parent(&self) -> ParentId {
        // The last parent entry is for the current item. We want the next to last.
        let mut i = self.parents.iter().rev();
        if i.next().is_some() {
            i.next().copied().unwrap_or(ParentId::TopLevel)
        } else {
            ParentId::TopLevel
        }
    }
}

pub type AnyCallBack<'a, T> = &'a mut dyn FnMut(T, AnyCallBackCtx) -> T;

pub struct FoldCtx<'a, T> {
    body_origin: BodyOrigin,
    body: &'a FoldBody<'a>,
    strategy: Strategy,
    macro_stack: Vec<(HirIdx, Option<InFile<DefineId>>)>,
    parents: Vec<ParentId>,
    callback: AnyCallBack<'a, T>,
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct Strategy {
    pub macros: MacroStrategy,
    pub parens: ParenStrategy,
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum MacroStrategy {
    /// Fold over HIR, but do not call back for macro expansions, only
    /// the macro call and its arguments. This gives a view of the code as written.
    DoNotExpand,
    /// Call back for a macro expansion, but hide the macro call that is expanded.
    Expand,
    /// Call back for a macro expansion, and also for the macro call that is expanded.
    ExpandButIncludeMacroCall,
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum ParenStrategy {
    /// `Expr::Paren` will show up in the fold `AnyCallBackCtx` too
    VisibleParens,
    /// Seamlessly expand parens
    InvisibleParens,
}

/// The projection of a `MacroStrategy` that the `FoldBody` `Index` instances
/// need: whether a `*::MacroCall` is surfaced or looked through. Two strategies
/// map to `Yes`, so this is deliberately narrower than `MacroStrategy` — derive
/// it with `FoldBody::visible_macros` rather than storing it.
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum VisibleMacros {
    Yes,
    No,
}

impl FoldBody<'_> {
    fn normalise_expr(&self, expr: &Expr) -> Expr {
        match expr {
            Expr::Call {
                target:
                    CallTarget::Remote {
                        module,
                        name,
                        parens,
                        unqualified,
                    },
                args,
            } => match self.parens {
                ParenStrategy::VisibleParens => Expr::Call {
                    target: CallTarget::Remote {
                        module: *module,
                        name: *name,
                        parens: *parens,
                        unqualified: *unqualified,
                    },
                    args: args.clone(),
                },
                ParenStrategy::InvisibleParens => Expr::Call {
                    target: CallTarget::Remote {
                        module: *module,
                        name: *name,
                        parens: false,
                        unqualified: *unqualified,
                    },
                    args: args.clone(),
                },
            },
            _ => expr.clone(),
        }
    }
}

impl<'a, T> FoldCtx<'a, T> {
    fn new(
        strategy: Strategy,
        body: &'a FoldBody<'a>,
        body_origin: BodyOrigin,
        callback: AnyCallBack<'a, T>,
    ) -> FoldCtx<'a, T> {
        FoldCtx {
            body_origin,
            body,
            strategy,
            macro_stack: Vec::default(),
            parents: vec![ParentId::TopLevel],
            callback,
        }
    }

    fn new_with_parents(
        strategy: Strategy,
        body: &'a FoldBody<'a>,
        body_origin: BodyOrigin,
        parents: Vec<ParentId>,
        callback: AnyCallBack<'a, T>,
    ) -> FoldCtx<'a, T> {
        FoldCtx {
            body_origin,
            body,
            strategy,
            macro_stack: Vec::default(),
            parents,
            callback,
        }
    }

    pub fn fold_expr(
        strategy: Strategy,
        body: &'a Body,
        expr_id: ExprId,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .do_fold_expr(expr_id, initial)
    }

    pub fn fold_expr_with_parents(
        strategy: Strategy,
        body: &'a Body,
        expr_id: ExprId,
        parents: Vec<ParentId>,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new_with_parents(
            strategy,
            &fold_body(strategy, body),
            body.origin,
            parents,
            callback,
        )
        .do_fold_expr(expr_id, initial)
    }

    pub fn fold_exprs(
        strategy: Strategy,
        body: &'a Body,
        expr_ids: &[ExprId],
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .do_fold_exprs(expr_ids, initial)
    }

    pub fn fold_pat(
        strategy: Strategy,
        body: &'a Body,
        pat_id: PatId,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .do_fold_pat(pat_id, initial)
    }

    pub fn fold_pat_as_arg(
        strategy: Strategy,
        body: &'a Body,
        pat_id: PatId,
        initial: T,
        arg_id: usize,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .push_parents(ParentId::Constructor(Constructor::Arg(arg_id)))
            .do_fold_pat(pat_id, initial)
    }

    fn in_macro(&self) -> Option<(HirIdx, Option<InFile<DefineId>>)> {
        self.macro_stack.first().copied()
    }

    pub fn fold_term(
        strategy: Strategy,
        body: &'a Body,
        term_id: TermId,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .do_fold_term(term_id, initial)
    }

    pub fn fold_type_expr(
        strategy: Strategy,
        body: &'a Body,
        type_expr_id: TypeExprId,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .do_fold_type_expr(type_expr_id, initial)
    }

    pub fn fold_type_exprs(
        strategy: Strategy,
        body: &'a Body,
        type_expr_ids: &[TypeExprId],
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        FoldCtx::new(strategy, &fold_body(strategy, body), body.origin, callback)
            .do_fold_type_exprs(type_expr_ids, initial)
    }

    pub fn fold_type_spec_sig(
        strategy: Strategy,
        body: &'a Body,
        spec_sig: &SpecSig,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        let fold_body = &fold_body(strategy, body);
        let mut ctx = FoldCtx::new(strategy, fold_body, body.origin, callback);
        let r = ctx.do_fold_args_type_exprs(&spec_sig.args, initial);
        ctx.macro_stack = Vec::default();
        let r = ctx.do_fold_type_expr(spec_sig.result, r);

        spec_sig.guards.iter().fold(r, |acc, (_, type_expr_id)| {
            ctx.macro_stack = Vec::default();
            ctx.do_fold_type_expr(*type_expr_id, acc)
        })
    }

    pub fn fold_record_field_body(
        strategy: Strategy,
        body: &'a Body,
        record_field_body: &RecordFieldBody,
        initial: T,
        callback: AnyCallBack<'a, T>,
    ) -> T {
        let fold_body = fold_body(strategy, body);
        let mut ctx = FoldCtx::new(strategy, &fold_body, body.origin, callback);
        ctx.macro_stack = Vec::default();
        let r = if let Some(expr_id) = record_field_body.expr {
            ctx.do_fold_expr(expr_id, initial)
        } else {
            initial
        };

        if let Some(type_expr_id) = record_field_body.ty {
            ctx.do_fold_type_expr(type_expr_id, r)
        } else {
            r
        }
    }

    // -----------------------------------------------------------------

    fn do_fold_expr(&mut self, expr_id: ExprId, initial: T) -> T {
        self.parents.push(ParentId::HirIdx(HirIdx {
            body_origin: self.body_origin,
            idx: AnyExprId::Expr(expr_id),
        }));
        // Under `InvisibleParens`, descend straight into the inner
        // ExprId so it gets its own callback at its real source
        // position — not the wrapping Paren's. Matters most when the
        // Paren and inner live in different files (e.g. a macro body
        // wrapping a substituted arg).
        if self.body.parens == ParenStrategy::InvisibleParens
            && let crate::Expr::Paren { expr: inner } = &self.body.body.exprs[expr_id]
        {
            let r = self.do_fold_expr(*inner, initial);
            self.parents.pop();
            return r;
        }
        let expr = &self.body[expr_id];
        let ctx = AnyCallBackCtx {
            in_macro: self.in_macro(),
            parents: &self.parents,
            item_id: AnyExprId::Expr(expr_id),
            item: AnyExpr::Expr(self.body.normalise_expr(expr)),
            body_origin: self.body_origin,
        };
        let acc = (self.callback)(initial, ctx);
        let r = match expr {
            crate::Expr::Missing => acc,
            crate::Expr::Literal(_) => acc,
            crate::Expr::Var(_) => acc,
            crate::Expr::Match { lhs, rhs } => {
                let r = self.do_fold_pat(*lhs, acc);
                self.do_fold_expr(*rhs, r)
            }
            crate::Expr::Tuple { exprs } => self.do_fold_exprs(exprs, acc),
            crate::Expr::List { exprs, tail } => {
                let r = self.do_fold_exprs(exprs, acc);
                if let Some(expr_id) = tail {
                    self.do_fold_expr(*expr_id, r)
                } else {
                    r
                }
            }
            crate::Expr::Binary { segs } => segs.iter().fold(acc, |acc, binary_seg| {
                let mut r = self.do_fold_expr(binary_seg.elem, acc);
                if let Some(expr_id) = binary_seg.size {
                    r = self.do_fold_expr(expr_id, r);
                }
                r
            }),
            crate::Expr::UnaryOp { expr, op: _ } => self.do_fold_expr(*expr, acc),
            crate::Expr::BinaryOp { lhs, rhs, op: _ } => {
                let r = self.do_fold_expr(*lhs, acc);
                self.do_fold_expr(*rhs, r)
            }
            crate::Expr::Record {
                name: _,
                fields,
                default_field,
            } => {
                let r = fields
                    .iter()
                    .fold(acc, |acc, (_, field)| self.do_fold_expr(*field, acc));
                if let Some(df) = default_field {
                    self.do_fold_expr(*df, r)
                } else {
                    r
                }
            }
            crate::Expr::RecordUpdate {
                expr,
                name: _,
                fields,
            } => {
                let r = self.do_fold_expr(*expr, acc);
                fields
                    .iter()
                    .fold(r, |acc, (_, field)| self.do_fold_expr(*field, acc))
            }
            crate::Expr::RecordIndex { name: _, field: _ } => acc,
            crate::Expr::RecordField {
                expr,
                name: _,
                field: _,
            } => self.do_fold_expr(*expr, acc),
            crate::Expr::NativeRecord { name: _, fields } => fields
                .iter()
                .fold(acc, |acc, (_, field)| self.do_fold_expr(*field, acc)),
            crate::Expr::NativeRecordUpdate {
                expr,
                name: _,
                fields,
            } => {
                let r = self.do_fold_expr(*expr, acc);
                fields
                    .iter()
                    .fold(r, |acc, (_, field)| self.do_fold_expr(*field, acc))
            }
            crate::Expr::NativeRecordField {
                expr,
                name: _,
                field: _,
            } => self.do_fold_expr(*expr, acc),
            crate::Expr::Map { fields } => fields.iter().fold(acc, |acc, (k, v)| {
                let r = self.do_fold_expr(*k, acc);
                self.do_fold_expr(*v, r)
            }),
            crate::Expr::MapUpdate { expr, fields } => {
                let r = self.do_fold_expr(*expr, acc);
                fields.iter().fold(r, |acc, (lhs, _op, rhs)| {
                    let r = self.do_fold_expr(*lhs, acc);
                    self.do_fold_expr(*rhs, r)
                })
            }
            crate::Expr::Catch { expr } => self.do_fold_expr(*expr, acc),
            crate::Expr::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                if self.strategy.macros == MacroStrategy::DoNotExpand {
                    self.do_fold_exprs(args, acc)
                } else {
                    self.macro_stack.push((
                        HirIdx {
                            body_origin: self.body_origin,
                            idx: AnyExprId::Expr(expr_id),
                        },
                        *macro_def,
                    ));
                    let e = self.do_fold_expr(*expansion, acc);
                    self.macro_stack.pop();
                    e
                }
            }
            crate::Expr::Call { target, args } => {
                let r = match target {
                    CallTarget::Local { name } => self.do_fold_expr(*name, acc),
                    CallTarget::Remote { module, name, .. } => {
                        let r = self.do_fold_expr(*module, acc);
                        self.do_fold_expr(*name, r)
                    }
                };
                args.iter().fold(r, |acc, arg| self.do_fold_expr(*arg, acc))
            }
            crate::Expr::Comprehension { builder, exprs } => {
                let r = match builder {
                    ComprehensionBuilder::List(template_exprs) => template_exprs
                        .iter()
                        .fold(acc, |acc, expr| self.do_fold_expr(*expr, acc)),
                    ComprehensionBuilder::Binary(expr) => self.do_fold_expr(*expr, acc),
                    ComprehensionBuilder::Map(fields) => {
                        fields.iter().fold(acc, |acc, (key, value)| {
                            let r = self.do_fold_expr(*key, acc);
                            self.do_fold_expr(*value, r)
                        })
                    }
                };
                self.fold_comprehension_exprs(exprs, r)
            }
            crate::Expr::Block { exprs } => exprs
                .iter()
                .fold(acc, |acc, expr_id| self.do_fold_expr(*expr_id, acc)),
            crate::Expr::If { clauses } => clauses.iter().fold(acc, |acc, clause| {
                self.parents.push(ParentId::Constructor(Constructor::Guard));
                let r = clause.guards.iter().fold(acc, |acc, exprs| {
                    exprs
                        .iter()
                        .fold(acc, |acc, expr| self.do_fold_expr(*expr, acc))
                });
                self.parents.pop();
                clause
                    .exprs
                    .iter()
                    .fold(r, |acc, expr| self.do_fold_expr(*expr, acc))
            }),
            crate::Expr::Case { expr, clauses } => {
                let r = self.do_fold_expr(*expr, acc);
                self.fold_cr_clause(clauses, r)
            }
            crate::Expr::Receive { clauses, after } => {
                let mut r = self.fold_cr_clause(clauses, acc);
                if let Some(after) = after {
                    r = self.do_fold_expr(after.timeout, r);
                    r = self.do_fold_exprs(&after.exprs, r);
                };
                r
            }
            crate::Expr::Try {
                exprs,
                of_clauses,
                catch_clauses,
                after,
            } => {
                let r = exprs
                    .iter()
                    .fold(acc, |acc, expr| self.do_fold_expr(*expr, acc));
                let mut r = self.fold_cr_clause(of_clauses, r);
                r = catch_clauses.iter().fold(r, |acc, clause| {
                    let mut r = acc;
                    if let Some(pat_id) = clause.class {
                        r = self.do_fold_pat(pat_id, r);
                    }
                    r = self.do_fold_pat(clause.reason, r);
                    if let Some(pat_id) = clause.stack {
                        r = self.do_fold_pat(pat_id, r);
                    }

                    self.parents.push(ParentId::Constructor(Constructor::Guard));
                    r = clause
                        .guards
                        .iter()
                        .fold(r, |acc, exprs| self.do_fold_exprs(exprs, acc));
                    self.parents.pop();
                    clause
                        .exprs
                        .iter()
                        .fold(r, |acc, expr| self.do_fold_expr(*expr, acc))
                });
                after
                    .iter()
                    .fold(r, |acc, expr| self.do_fold_expr(*expr, acc))
            }
            crate::Expr::CaptureFun { target, arity } => {
                let r = match target {
                    CallTarget::Local { name } => self.do_fold_expr(*name, acc),
                    CallTarget::Remote { module, name, .. } => {
                        let r = self.do_fold_expr(*module, acc);
                        self.do_fold_expr(*name, r)
                    }
                };
                self.do_fold_expr(*arity, r)
            }
            crate::Expr::Closure { clauses, name } => {
                let mut r = if let Some(name_id) = name {
                    self.do_fold_pat(*name_id, acc)
                } else {
                    acc
                };
                r = clauses.iter().fold(
                    r,
                    |acc,
                     Clause {
                         pats,
                         guards,
                         exprs,
                     }| {
                        let mut r = pats
                            .iter()
                            .fold(acc, |acc, pat_id| self.do_fold_pat(*pat_id, acc));
                        self.parents.push(ParentId::Constructor(Constructor::Guard));
                        r = guards
                            .iter()
                            .fold(r, |acc, exprs| self.do_fold_exprs(exprs, acc));
                        self.parents.pop();
                        self.do_fold_exprs(exprs, r)
                    },
                );
                r
            }
            Expr::Maybe {
                exprs,
                else_clauses,
            } => {
                let r = exprs.iter().fold(acc, |acc, expr| match expr {
                    MaybeExpr::Cond { lhs, rhs } => {
                        let r = self.do_fold_pat(*lhs, acc);
                        self.do_fold_expr(*rhs, r)
                    }
                    MaybeExpr::Expr(expr) => self.do_fold_expr(*expr, acc),
                });
                self.fold_cr_clause(else_clauses, r)
            }
            crate::Expr::Paren { expr } => self.do_fold_expr(*expr, acc),
        };
        self.parents.pop();
        r
    }

    fn do_fold_pat(&mut self, pat_id: PatId, initial: T) -> T {
        self.parents.push(ParentId::HirIdx(HirIdx {
            body_origin: self.body_origin,
            idx: AnyExprId::Pat(pat_id),
        }));
        // See do_fold_expr — symmetric Paren descent on the Pat side.
        if self.body.parens == ParenStrategy::InvisibleParens
            && let crate::Pat::Paren { pat: inner } = &self.body.body.pats[pat_id]
        {
            let r = self.do_fold_pat(*inner, initial);
            self.parents.pop();
            return r;
        }
        let pat = &self.body[pat_id];
        let ctx = AnyCallBackCtx {
            in_macro: self.in_macro(),
            parents: &self.parents,
            item_id: AnyExprId::Pat(pat_id),
            item: AnyExpr::Pat(pat.clone()),
            body_origin: self.body_origin,
        };
        let acc = (self.callback)(initial, ctx);
        let r = match pat {
            crate::Pat::Missing => acc,
            crate::Pat::Literal(_) => acc,
            crate::Pat::Var(_) => acc,
            crate::Pat::Match { lhs, rhs } => {
                let r = self.do_fold_pat(*lhs, acc);
                self.do_fold_pat(*rhs, r)
            }
            crate::Pat::Tuple { pats } => self.fold_pats(pats, acc),
            crate::Pat::List { pats, tail } => {
                let mut r = self.fold_pats(pats, acc);
                if let Some(pat_id) = tail {
                    r = self.do_fold_pat(*pat_id, r);
                };
                r
            }
            crate::Pat::Binary { segs } => segs.iter().fold(acc, |acc, binary_seg| {
                let mut r = self.do_fold_pat(binary_seg.elem, acc);
                if let Some(expr_id) = binary_seg.size {
                    r = self.do_fold_expr(expr_id, r);
                }
                r
            }),
            crate::Pat::UnaryOp { pat, op: _ } => self.do_fold_pat(*pat, acc),
            crate::Pat::BinaryOp { lhs, rhs, op: _ } => {
                let r = self.do_fold_pat(*lhs, acc);
                self.do_fold_pat(*rhs, r)
            }
            crate::Pat::Record {
                name: _,
                fields,
                default_field,
            } => {
                let r = fields
                    .iter()
                    .fold(acc, |acc, (_, field)| self.do_fold_pat(*field, acc));
                if let Some(df) = default_field {
                    self.do_fold_pat(*df, r)
                } else {
                    r
                }
            }
            crate::Pat::RecordIndex { name: _, field: _ } => acc,
            crate::Pat::NativeRecord { name: _, fields } => fields
                .iter()
                .fold(acc, |acc, (_, field)| self.do_fold_pat(*field, acc)),
            crate::Pat::Map { fields } => fields.iter().fold(acc, |acc, (k, v)| {
                let r = self.do_fold_expr(*k, acc);
                self.do_fold_pat(*v, r)
            }),
            crate::Pat::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                if self.strategy.macros == MacroStrategy::DoNotExpand {
                    self.do_fold_exprs(args, acc)
                } else {
                    self.macro_stack.push((
                        HirIdx {
                            body_origin: self.body_origin,
                            idx: AnyExprId::Pat(pat_id),
                        },
                        *macro_def,
                    ));
                    let e = self.do_fold_pat(*expansion, acc);
                    self.macro_stack.pop();
                    e
                }
            }
            crate::Pat::Paren { pat } => self.do_fold_pat(*pat, acc),
        };
        self.parents.pop();
        r
    }

    fn do_fold_exprs(&mut self, exprs: &[ExprId], initial: T) -> T {
        exprs
            .iter()
            .fold(initial, |acc, expr_id| self.do_fold_expr(*expr_id, acc))
    }

    fn fold_pats(&mut self, pats: &[PatId], initial: T) -> T {
        pats.iter()
            .fold(initial, |acc, expr_id| self.do_fold_pat(*expr_id, acc))
    }

    fn fold_cr_clause(&mut self, clauses: &[CRClause], initial: T) -> T {
        clauses.iter().fold(initial, |acc, clause| {
            let mut r = self.do_fold_pat(clause.pat, acc);

            self.parents.push(ParentId::Constructor(Constructor::Guard));
            r = clause.guards.iter().fold(r, |acc, exprs| {
                exprs
                    .iter()
                    .fold(acc, |acc, expr| self.do_fold_expr(*expr, acc))
            });
            self.parents.pop();
            clause
                .exprs
                .iter()
                .fold(r, |acc, expr| self.do_fold_expr(*expr, acc))
        })
    }

    fn fold_comprehension_exprs(&mut self, exprs: &[ComprehensionExpr], initial: T) -> T {
        exprs.iter().fold(initial, |acc, comprehension_expr| {
            self.fold_comprehension_expr(acc, comprehension_expr)
        })
    }

    fn fold_comprehension_expr(&mut self, acc: T, comprehension_expr: &ComprehensionExpr) -> T {
        match comprehension_expr {
            ComprehensionExpr::BinGenerator {
                pat,
                expr,
                strict: _,
            } => {
                let r = self.do_fold_pat(*pat, acc);
                self.do_fold_expr(*expr, r)
            }
            ComprehensionExpr::ListGenerator {
                pat,
                expr,
                strict: _,
            } => {
                let r = self.do_fold_pat(*pat, acc);
                self.do_fold_expr(*expr, r)
            }
            ComprehensionExpr::Expr(expr) => self.do_fold_expr(*expr, acc),
            ComprehensionExpr::MapGenerator {
                key,
                value,
                expr,
                strict: _,
            } => {
                let r = self.do_fold_pat(*key, acc);
                let r = self.do_fold_pat(*value, r);
                self.do_fold_expr(*expr, r)
            }
            ComprehensionExpr::Zip(exprs) => exprs
                .iter()
                .fold(acc, |acc, expr| self.fold_comprehension_expr(acc, expr)),
        }
    }

    pub fn do_fold_term(&mut self, term_id: TermId, initial: T) -> T {
        self.parents.push(ParentId::HirIdx(HirIdx {
            body_origin: self.body_origin,
            idx: AnyExprId::Term(term_id),
        }));
        let term = &self.body[term_id];
        let ctx = AnyCallBackCtx {
            in_macro: self.in_macro(),
            parents: &self.parents,
            item_id: AnyExprId::Term(term_id),
            item: AnyExpr::Term(term.clone()),
            body_origin: self.body_origin,
        };
        let acc = (self.callback)(initial, ctx);
        let r = match &term {
            crate::Term::Missing => acc,
            crate::Term::Literal(_) => acc,
            crate::Term::Binary(_) => acc, // Limited translation of binaries in terms
            crate::Term::Tuple { exprs } => self.do_fold_terms(exprs, acc),
            crate::Term::List { exprs, tail } => {
                let r = self.do_fold_terms(exprs, acc);
                if let Some(term_id) = tail {
                    self.do_fold_term(*term_id, r)
                } else {
                    r
                }
            }
            crate::Term::Map { fields } => fields.iter().fold(acc, |acc, (k, v)| {
                let r = self.do_fold_term(*k, acc);
                self.do_fold_term(*v, r)
            }),
            crate::Term::CaptureFun {
                module: _,
                name: _,
                arity: _,
            } => acc,
            crate::Term::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                if self.strategy.macros == MacroStrategy::DoNotExpand {
                    self.do_fold_terms(args, acc)
                } else {
                    self.macro_stack.push((
                        HirIdx {
                            body_origin: self.body_origin,
                            idx: AnyExprId::Term(term_id),
                        },
                        *macro_def,
                    ));
                    let e = self.do_fold_term(*expansion, acc);
                    self.macro_stack.pop();
                    e
                }
            }
        };
        self.parents.pop();
        r
    }

    fn do_fold_terms(&mut self, terms: &[TermId], initial: T) -> T {
        terms
            .iter()
            .fold(initial, |acc, expr_id| self.do_fold_term(*expr_id, acc))
    }

    pub fn do_fold_type_expr(&mut self, type_expr_id: TypeExprId, initial: T) -> T {
        self.parents.push(ParentId::HirIdx(HirIdx {
            body_origin: self.body_origin,
            idx: AnyExprId::TypeExpr(type_expr_id),
        }));
        // See do_fold_expr — symmetric Paren descent on the TypeExpr side.
        if self.body.parens == ParenStrategy::InvisibleParens
            && let crate::TypeExpr::Paren { ty: inner } = &self.body.body.type_exprs[type_expr_id]
        {
            let r = self.do_fold_type_expr(*inner, initial);
            self.parents.pop();
            return r;
        }
        let type_expr = &self.body[type_expr_id];
        let ctx = AnyCallBackCtx {
            in_macro: self.in_macro(),
            parents: &self.parents,
            item_id: AnyExprId::TypeExpr(type_expr_id),
            item: AnyExpr::TypeExpr(type_expr.clone()),
            body_origin: self.body_origin,
        };
        let acc = (self.callback)(initial, ctx);
        let r = match &type_expr {
            TypeExpr::Missing => acc,
            TypeExpr::AnnType { var: _, ty } => self.do_fold_type_expr(*ty, acc),
            TypeExpr::BinaryOp { lhs, rhs, op: _ } => {
                let r = self.do_fold_type_expr(*lhs, acc);
                self.do_fold_type_expr(*rhs, r)
            }
            TypeExpr::Call { target, args } => {
                let r = match target {
                    CallTarget::Local { name } => self.do_fold_type_expr(*name, acc),
                    CallTarget::Remote { module, name, .. } => {
                        let r = self.do_fold_type_expr(*module, acc);
                        self.do_fold_type_expr(*name, r)
                    }
                };
                args.iter()
                    .fold(r, |acc, arg| self.do_fold_type_expr(*arg, acc))
            }
            TypeExpr::Fun(fun) => match fun {
                FunType::Any => acc,
                FunType::AnyArgs { result } => self.do_fold_type_expr(*result, acc),
                FunType::Full { params, result } => {
                    let r = self.do_fold_type_exprs(params, acc);
                    self.do_fold_type_expr(*result, r)
                }
            },
            TypeExpr::List(list_type) => match list_type {
                ListType::Empty => acc,
                ListType::Regular(ty) => self.do_fold_type_expr(*ty, acc),
                ListType::NonEmpty(ty) => self.do_fold_type_expr(*ty, acc),
            },
            TypeExpr::Literal(_) => acc,
            TypeExpr::Map { fields } => fields.iter().fold(acc, |acc, (k, _o, v)| {
                let r = self.do_fold_type_expr(*k, acc);
                self.do_fold_type_expr(*v, r)
            }),
            TypeExpr::Union { types } => self.do_fold_type_exprs(types, acc),
            TypeExpr::Range { lhs, rhs } => {
                let r = self.do_fold_type_expr(*lhs, acc);
                self.do_fold_type_expr(*rhs, r)
            }
            TypeExpr::Record { name: _, fields } => fields
                .iter()
                .fold(acc, |acc, (_, field)| self.do_fold_type_expr(*field, acc)),
            TypeExpr::NativeRecord { name: _, fields } => fields
                .iter()
                .fold(acc, |acc, (_, field)| self.do_fold_type_expr(*field, acc)),
            TypeExpr::Tuple { args } => args
                .iter()
                .fold(acc, |acc, ty| self.do_fold_type_expr(*ty, acc)),
            TypeExpr::UnaryOp { type_expr, op: _ } => self.do_fold_type_expr(*type_expr, acc),
            TypeExpr::Var(_) => acc,
            TypeExpr::Bitstring { .. } => acc,
            TypeExpr::MacroCall {
                expansion,
                args,
                macro_def,
                macro_name: _,
            } => {
                if self.strategy.macros == MacroStrategy::DoNotExpand {
                    self.do_fold_type_exprs(args, acc)
                } else {
                    self.macro_stack.push((
                        HirIdx {
                            body_origin: self.body_origin,
                            idx: AnyExprId::TypeExpr(type_expr_id),
                        },
                        *macro_def,
                    ));
                    let e = self.do_fold_type_expr(*expansion, acc);
                    self.macro_stack.pop();
                    e
                }
            }
            TypeExpr::Paren { ty } => self.do_fold_type_expr(*ty, acc),
        };
        self.parents.pop();
        r
    }

    fn do_fold_type_exprs(&mut self, types: &[TypeExprId], initial: T) -> T {
        types.iter().fold(initial, |acc, type_expr_id| {
            self.do_fold_type_expr(*type_expr_id, acc)
        })
    }

    fn do_fold_args_type_exprs(&mut self, types: &[TypeExprId], initial: T) -> T {
        types
            .iter()
            .enumerate()
            .fold(initial, |acc, (idx, type_expr_id)| {
                self.parents
                    .push(ParentId::Constructor(Constructor::Arg(idx)));
                let r = self.do_fold_type_expr(*type_expr_id, acc);
                self.parents.pop();
                r
            })
    }

    fn push_parents(mut self, parent: ParentId) -> Self {
        self.parents.push(parent);
        self
    }
}

// ---------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use elp_base_db::FileId;
    use elp_base_db::RangeOrOffset;
    use elp_base_db::assert_eq_expected;
    use elp_base_db::fixture::WithFixture;
    use elp_syntax::AstNode;
    use elp_syntax::algo;
    use elp_syntax::ast;
    use expect_test::Expect;
    use expect_test::expect;
    use la_arena::Idx;
    use la_arena::RawIdx;

    use super::MacroStrategy;
    use super::ParenStrategy;
    use super::fold_file;
    use crate::AnyExprId;
    use crate::AnyExprRef;
    use crate::Atom;
    use crate::CallTarget;
    use crate::Expr;
    use crate::FormIdx;
    use crate::FunctionClauseId;
    use crate::FunctionFormBody;
    use crate::InFile;
    use crate::Literal;
    use crate::On;
    use crate::Pat;
    use crate::Semantic;
    use crate::Term;
    use crate::TypeExpr;
    use crate::expr::AnyExpr;
    use crate::fold::FoldCtx;
    use crate::fold::ParentId;
    use crate::fold::Strategy;
    use crate::form_list::Form;
    use crate::test_db::TestDB;

    fn to_atom(sema: &Semantic<'_>, ast: InFile<&ast::Atom>) -> Option<Atom> {
        let (body, body_map) = sema.find_body_and_map(ast.file_id, ast.value.syntax())?;
        let expr = ast.map(|atom| ast::Expr::from(ast::ExprMax::from(atom.clone())));
        let any_expr_id = body_map.any_id(expr.as_ref())?;
        let atom = match body.get_any(any_expr_id) {
            AnyExprRef::Expr(Expr::Literal(Literal::Atom(atom))) => atom,
            AnyExprRef::Pat(Pat::Literal(Literal::Atom(atom))) => atom,
            AnyExprRef::TypeExpr(TypeExpr::Literal(Literal::Atom(atom))) => atom,
            AnyExprRef::Term(Term::Literal(Literal::Atom(atom))) => atom,
            _ => return None,
        };

        Some(*atom)
    }

    #[test]
    fn traverse_expr() {
        let fixture_str = r#"
bar() ->
  begin
    A = B + 3,
    [A|A],
    Y = ~A,
    [{A, B} || A <- [1,2,3] && B <- [4,5,6]],
    catch A,
    begin
      A,
      Y = 6
    end,
    A
  end.
"#;

        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;
        let ast_var = algo::find_node_at_offset::<ast::Var>(source_file.syntax(), offset).unwrap();

        let function_clause_id: InFile<FunctionClauseId> = InFile {
            file_id,
            value: Idx::from_raw(RawIdx::from(0)),
        };
        let (body, body_map) =
            FunctionFormBody::function_form_body_with_source_dispatch(&db, function_clause_id);

        let expr = ast::Expr::ExprMax(ast::ExprMax::Var(ast_var.clone()));
        let expr_id = body_map
            .expr_id(InFile {
                file_id,
                value: &expr,
            })
            .unwrap();
        let expr = &body.body[expr_id];
        let hir_var = match expr {
            crate::Expr::Var(v) => v,
            _ => panic!(),
        };
        let r: u32 = FoldCtx::fold_expr(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            &body.body,
            body.clauses[0].clause.exprs[0],
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::Var(v)) => {
                    if &v == hir_var {
                        acc + 1
                    } else {
                        acc
                    }
                }
                AnyExpr::Pat(Pat::Var(v)) => {
                    if &v == hir_var {
                        acc + 1
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
        );

        // There are 9 occurrences of the Var "A" in the code example
        expect![[r#"
            9
        "#]]
        .assert_debug_eq(&r);
        expect![[r#"
            Var {
                syntax: VAR@51..52
                  VAR@51..52 "A"
                ,
            }
        "#]]
        .assert_debug_eq(&ast_var);
    }

    #[test]
    fn traverse_term() {
        let fixture_str = r#"
-compile([{f~oo,bar},[baz, {foo}]]).
"#;

        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;
        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        let hir_atom = to_atom(&sema, InFile::new(file_id, &ast_atom)).unwrap();

        let form_list = sema.form_list(file_id);
        let (idx, _) = form_list.compile_attributes().next().unwrap();
        let compiler_options = sema.db.compile_body(InFile::new(file_id, idx));
        let r = FoldCtx::fold_term(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            &compiler_options.body,
            compiler_options.value,
            0,
            &mut |acc, ctx| match &ctx.item {
                AnyExpr::Term(Term::Literal(Literal::Atom(atom))) => {
                    if atom == &hir_atom {
                        acc + 1
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
        );

        // There are 2 occurrences of the atom 'foo' in the code example
        expect![[r#"
            2
        "#]]
        .assert_debug_eq(&r);
        expect![[r#"
            Atom {
                syntax: ATOM@11..14
                  ATOM@11..14 "foo"
                ,
            }
        "#]]
        .assert_debug_eq(&ast_atom);
    }

    #[track_caller]
    fn check_macros_expr(
        strategy: Strategy,
        fixture_str: &str,
        tree_expect: Expect,
        r_expect: Expect,
    ) {
        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;
        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        let hir_atom = to_atom(&sema, InFile::new(file_id, &ast_atom)).unwrap();

        let form_list = sema.form_list(file_id);
        let (function_clause_idx, _) = form_list.function_clauses().next().unwrap();
        let function_body = sema
            .db
            .function_form_body(InFile::new(file_id, function_clause_idx));

        let r = FoldCtx::fold_expr(
            strategy,
            &function_body.body,
            function_body.clauses[0].clause.exprs[0],
            (0, 0),
            &mut |(in_macro, not_in_macro), ctx| match ctx.item {
                AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) => {
                    if atom == hir_atom {
                        if ctx.in_macro.is_some() {
                            (in_macro + 1, not_in_macro)
                        } else {
                            (in_macro, not_in_macro + 1)
                        }
                    } else {
                        (in_macro, not_in_macro)
                    }
                }
                AnyExpr::Pat(Pat::Literal(Literal::Atom(atom))) => {
                    if atom == hir_atom {
                        if ctx.in_macro.is_some() {
                            (in_macro + 1, not_in_macro)
                        } else {
                            (in_macro, not_in_macro + 1)
                        }
                    } else {
                        (in_macro, not_in_macro)
                    }
                }
                _ => (in_macro, not_in_macro),
            },
        );
        tree_expect.assert_eq(&function_body.clauses[0].tree_print_with_strategy(strategy));

        r_expect.assert_debug_eq(&r);
    }

    #[test]
    fn macro_aware_full_traversal_expr() {
        check_macros_expr(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA(X), {X,foo}).
             bar() ->
               begin %% clause.exprs[0]
                 ?AA(f~oo),
                 {foo}
               end.
            "#,
            expect![[r#"

                Clause {
                    pats
                    guards
                    exprs
                        Expr<8>:Expr::Block {
                            Expr<5>:Expr::MacroCall {
                                args
                                    Expr<4>:Literal(Atom('foo')),
                                macro_def
                                    Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                                expansion
                                    Expr<3>:Expr::Tuple {
                                        Expr<1>:Literal(Atom('foo')),
                                        Expr<2>:Literal(Atom('foo')),
                                    }
                            },
                            Expr<7>:Expr::Tuple {
                                Expr<6>:Literal(Atom('foo')),
                            },
                        },
                }
            "#]],
            expect![[r#"
            (
                2,
                1,
            )
        "#]],
        )
    }

    #[test]
    fn macro_aware_surface_traversal_expr() {
        check_macros_expr(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA(X), {X,foo}).
             bar() ->
               begin %% clause.exprs[0]
                 ?AA(f~oo),
                 {foo}
               end.
            "#,
            expect![[r#"

                Clause {
                    pats
                    guards
                    exprs
                        Expr<8>:Expr::Block {
                            Expr<5>:Expr::MacroCall {
                                args
                                    Expr<4>:Literal(Atom('foo')),
                                macro_def
                                    Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                            },
                            Expr<7>:Expr::Tuple {
                                Expr<6>:Literal(Atom('foo')),
                            },
                        },
                }
            "#]],
            expect![[r#"
            (
                0,
                2,
            )
        "#]],
        )
    }

    #[test]
    fn ignore_macros_expr() {
        check_macros_expr(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA(X), {X,foo}).
             bar() ->
               begin %% clause.exprs[0]
                 ?AA(f~oo),
                 {foo}
               end.
            "#,
            expect![[r#"

                Clause {
                    pats
                    guards
                    exprs
                        Expr<8>:Expr::Block {
                            Expr<5>:Expr::Tuple {
                                Expr<1>:Literal(Atom('foo')),
                                Expr<2>:Literal(Atom('foo')),
                            },
                            Expr<7>:Expr::Tuple {
                                Expr<6>:Literal(Atom('foo')),
                            },
                        },
                }
            "#]],
            expect![[r#"
            (
                0,
                3,
            )
        "#]],
        )
    }

    #[test]
    fn macro_aware_full_traversal_pat_macrocall_full() {
        check_macros_expr(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA, {foo,foo,foo}).
             bar(XX) ->
               begin %% clause.exprs[0]
                 case XX of
                   ?AA -> ok
                 end,
                 {fo~o}
               end.
            "#,
            expect![[r#"

                Clause {
                    pats
                        Pat<0>:Pat::Var(XX),
                    guards
                    exprs
                        Expr<6>:Expr::Block {
                            Expr<3>:Expr::Case {
                                expr
                                    Expr<1>:Expr::Var(XX)
                                clauses
                                    CRClause {
                                        pat
                                            Pat<5>:Pat::MacroCall {
                                                args
                                                macro_def
                                                    Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                                                expansion
                                                    Pat<4>:Pat::Tuple {
                                                        Pat<1>:Literal(Atom('foo')),
                                                        Pat<2>:Literal(Atom('foo')),
                                                        Pat<3>:Literal(Atom('foo')),
                                                    }
                                            }
                                        guards
                                        exprs
                                            Expr<2>:Literal(Atom('ok')),
                                    }
                            },
                            Expr<5>:Expr::Tuple {
                                Expr<4>:Literal(Atom('foo')),
                            },
                        },
                }
            "#]],
            expect![[r#"
                (
                    3,
                    1,
                )
            "#]],
        )
    }

    #[test]
    fn macro_aware_full_traversal_pat_macrocall_noexpand() {
        check_macros_expr(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA, {foo,foo,foo}).
             bar(XX) ->
               begin %% clause.exprs[0]
                 case XX of
                   ?AA -> ok
                 end,
                 {fo~o}
               end.
            "#,
            expect![[r#"

                Clause {
                    pats
                        Pat<0>:Pat::Var(XX),
                    guards
                    exprs
                        Expr<6>:Expr::Block {
                            Expr<3>:Expr::Case {
                                expr
                                    Expr<1>:Expr::Var(XX)
                                clauses
                                    CRClause {
                                        pat
                                            Pat<5>:Pat::MacroCall {
                                                args
                                                macro_def
                                                    Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                                            }
                                        guards
                                        exprs
                                            Expr<2>:Literal(Atom('ok')),
                                    }
                            },
                            Expr<5>:Expr::Tuple {
                                Expr<4>:Literal(Atom('foo')),
                            },
                        },
                }
            "#]],
            expect![[r#"
                (
                    0,
                    1,
                )
            "#]],
        )
    }

    // -----------------------------------------------------------------
    // type expressions

    #[track_caller]
    fn check_traverse_type(fixture_str: &str, expected: u32) {
        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;
        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        let hir_atom = to_atom(&sema, InFile::new(file_id, &ast_atom)).unwrap();

        let form_list = sema.form_list(file_id);
        let (idx, _) = form_list.type_aliases().next().unwrap();
        let type_alias = sema.db.type_body(InFile::new(file_id, idx));
        let r =
            FoldCtx::fold_type_expr(
                Strategy {
                    macros: MacroStrategy::Expand,
                    parens: ParenStrategy::InvisibleParens,
                },
                &type_alias.body,
                type_alias.ty,
                0,
                &mut |acc, ctx| match &ctx.item {
                    AnyExpr::TypeExpr(TypeExpr::Literal(Literal::Atom(atom))) => {
                        if atom == &hir_atom { acc + 1 } else { acc }
                    }
                    _ => acc,
                },
            );

        // Number of occurrences of the atom 'foo' in the code example
        assert_eq_expected!(expected, r);
        expect![[r#"foo"#]].assert_eq(&ast_atom.raw_text());
    }

    #[test]
    fn traverse_type_call() {
        let fixture_str = r#"
                 -type bar() :: f~oo().
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_ann() {
        let fixture_str = r#"
                 -type bar() :: A :: f~oo().
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_binary_op() {
        let fixture_str = r#"
                 -type bar() :: f~oo + foo.
                 "#;
        check_traverse_type(fixture_str, 2)
    }

    #[test]
    fn traverse_type_fun_1() {
        let fixture_str = r#"
                 -type foo1() :: fun() + fo~o.
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_fun_2() {
        let fixture_str = r#"
                 -type foo3() :: fun((...) -> f~oo).
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_fun_3() {
        let fixture_str = r#"
                 -type foo3() :: fun((a, f~oo) -> foo).
                 "#;
        check_traverse_type(fixture_str, 2)
    }

    #[test]
    fn traverse_type_list_1() {
        let fixture_str = r#"
                 -type foo3() :: [f~oo()].
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_list_2() {
        let fixture_str = r#"
                 -type foo3() :: [f~oo(),...].
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_map_1() {
        let fixture_str = r#"
                 -type foo() :: #{a => foo, fo~o := d}.
                 "#;
        check_traverse_type(fixture_str, 2)
    }

    #[test]
    fn traverse_type_union_1() {
        let fixture_str = r#"
                 -type foo() :: a | f~oo.
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_range_1() {
        let fixture_str = r#"
                 -type foo() :: fo~o | 1..100.
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_record_1() {
        let fixture_str = r#"
                 -type foo2(B) :: #record{a :: foo(), fo~o :: B}.
                 "#;
        // Note: traversal does not look into the record field names
        check_traverse_type(fixture_str, 1)
    }

    #[test]
    fn traverse_type_tuple_1() {
        let fixture_str = r#"
                 -type bar() :: {fo~o, bar, foo()}.
                 "#;
        check_traverse_type(fixture_str, 2)
    }

    #[test]
    fn traverse_type_unary_op() {
        let fixture_str = r#"
                 -type bar() :: {-1, f~oo}.
                 "#;
        check_traverse_type(fixture_str, 1)
    }

    // -----------------------------------------------------------------
    // type expression macro traversals

    #[track_caller]
    fn check_macros_type_expr(
        strategy: Strategy,
        fixture_str: &str,
        tree_expect: Expect,
        r_expect: Expect,
    ) {
        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;
        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        let hir_atom = to_atom(&sema, InFile::new(file_id, &ast_atom)).unwrap();

        let form_list = sema.form_list(file_id);
        let (idx, type_alias) = form_list.type_aliases().next().unwrap();
        let type_alias_body = sema.db.type_body(InFile::new(file_id, idx));

        let r = FoldCtx::fold_type_expr(
            strategy,
            &type_alias_body.body,
            type_alias_body.ty,
            (0, 0),
            &mut |(in_macro, not_in_macro), ctx| match ctx.item {
                AnyExpr::TypeExpr(TypeExpr::Literal(Literal::Atom(atom))) => {
                    if atom == hir_atom {
                        if ctx.in_macro.is_some() {
                            (in_macro + 1, not_in_macro)
                        } else {
                            (in_macro, not_in_macro + 1)
                        }
                    } else {
                        (in_macro, not_in_macro)
                    }
                }
                AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) => {
                    // For macro args
                    if atom == hir_atom {
                        if ctx.in_macro.is_some() {
                            (in_macro + 1, not_in_macro)
                        } else {
                            (in_macro, not_in_macro + 1)
                        }
                    } else {
                        (in_macro, not_in_macro)
                    }
                }
                _ => (in_macro, not_in_macro),
            },
        );
        tree_expect.assert_eq(&type_alias_body.tree_print_with_strategy(type_alias, strategy));

        r_expect.assert_debug_eq(&r);
    }

    #[test]
    fn macro_aware_full_traversal_type_expr() {
        check_macros_type_expr(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA(X), {X,foo}).
             -type baz() :: {fo~o, ?AA(foo)}.
            "#,
            expect![[r#"

                -type baz() :: TypeExpr::Tuple {
                    Literal(Atom('foo')),
                    TypeExpr::MacroCall {
                        args
                            Literal(Atom('foo')),
                        macro_def
                            Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                        expansion
                            TypeExpr::Tuple {
                                Literal(Atom('foo')),
                                Literal(Atom('foo')),
                            }
                    },
                }.
            "#]],
            expect![[r#"
                (
                    2,
                    1,
                )
            "#]],
        )
    }

    #[test]
    fn macro_aware_surface_traversal_type_expr() {
        check_macros_type_expr(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA(X), {X,foo}).
             -type baz() :: {fo~o, ?AA(foo)}.
            "#,
            expect![[r#"

                -type baz() :: TypeExpr::Tuple {
                    Literal(Atom('foo')),
                    TypeExpr::MacroCall {
                        args
                            Literal(Atom('foo')),
                        macro_def
                            Some(InFile { file_id: FileId(0), value: Idx::<Define>(0) })
                    },
                }.
            "#]],
            expect![[r#"
            (
                0,
                2,
            )
        "#]],
        )
    }

    #[test]
    fn ignore_macros_type_expr() {
        check_macros_type_expr(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            r#"
             -define(AA(X), {X,foo}).
             -type baz() :: {fo~o, ?AA(foo)}.
            "#,
            expect![[r#"

                -type baz() :: TypeExpr::Tuple {
                    Literal(Atom('foo')),
                    TypeExpr::Tuple {
                        Literal(Atom('foo')),
                        Literal(Atom('foo')),
                    },
                }.
        "#]],
            expect![[r#"
            (
                0,
                3,
            )
        "#]],
        )
    }

    // end of testing type expression traversals
    // -----------------------------------------------------------------

    #[track_caller]
    fn count_atom_foo(fixture_str: &str, expected: u32) {
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture_str,
            expected,
        )
    }

    #[track_caller]
    fn count_atom_foo_with_strategy(strategy: Strategy, fixture_str: &str, expected: u32) {
        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;

        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        expect![[r#"foo"#]].assert_eq(&ast_atom.raw_text());
        let hir_atom_str = ast_atom.raw_text();

        let form_list = sema.db.file_form_list(file_id);

        let r: u32 = fold_file(
            &sema,
            strategy,
            file_id,
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                AnyExpr::Pat(Pat::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                AnyExpr::TypeExpr(TypeExpr::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                AnyExpr::Term(Term::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
            &mut |acc, on, form_id: FormIdx| {
                if on == On::Entry {
                    match form_list.get(form_id) {
                        Form::ModuleAttribute(ma) => {
                            if ma.name.as_str() == hir_atom_str.as_str() {
                                acc + 1
                            } else {
                                acc
                            }
                        }
                        Form::FunctionClause(_) => acc,
                        Form::PPDirective(_) => acc,
                        Form::PPCondition(_) => acc,
                        Form::Export(_) => acc,
                        Form::Import(_) => acc,
                        Form::TypeExport(_) => acc,
                        Form::Behaviour(_) => acc,
                        Form::TypeAlias(_) => acc,
                        Form::Spec(_) => acc,
                        Form::Callback(_) => acc,
                        Form::OptionalCallbacks(_) => acc,
                        Form::Record(_) => acc,
                        Form::Attribute(_) => acc,
                        Form::ModuleDocAttribute(_) => acc,
                        Form::ModuleDocMetadataAttribute(_) => acc,
                        Form::DocAttribute(_) => acc,
                        Form::DocMetadataAttribute(_) => acc,
                        Form::CompileOption(_) => acc,
                        Form::DeprecatedAttribute(_) => acc,
                        Form::FeatureAttribute(_) => acc,
                        Form::ImportRecord(_) => acc,
                        Form::ExportRecord(_) => acc,
                        Form::SsrDefinition(_) => acc,
                    }
                } else {
                    acc
                }
            },
        );

        // Count of the occurrences of the atom 'foo' in the code example
        assert_eq_expected!(expected, r);
    }

    #[test]
    fn traverse_file_function_1() {
        let fixture_str = r#"
               -module(foo).
               -export([bar/1]).
               bar(0) ->
                 foo;
               bar(X) ->
                 case X of
                   foo -> bar;
                   baz -> 'foo';
                   _ -> f~oo
                 end.
               "#;
        count_atom_foo(fixture_str, 5);
    }

    #[test]
    fn traverse_type_alias() {
        let fixture_str = r#"
               -module(foo).
               -type epp_handle() :: fo~o().
               "#;
        count_atom_foo(fixture_str, 2);
    }

    #[test]
    fn traverse_spec() {
        let fixture_str = r#"
               -module(foo).
               -spec fff() -> fo~o() | foo.
               "#;
        count_atom_foo(fixture_str, 3);
    }

    #[test]
    fn traverse_callback() {
        let fixture_str = r#"
               -module(foo).
               -callback fff() -> fo~o() | foo.
               "#;
        count_atom_foo(fixture_str, 3);
    }

    #[test]
    fn traverse_record() {
        let fixture_str = r#"
               -module(foo).
               -record(r1, {f1 :: f~oo(), foo}).
               "#;
        // Note: fold does not look into field names
        count_atom_foo(fixture_str, 2);
    }

    #[test]
    fn traverse_attribute() {
        // TODO: fix wild attribute parsing, T246546041, to remove expect_parse_errors
        let fixture_str = r#"
               //- expect_parse_errors
               -module(foo).
               -wild(r1, {f1, f~oo}).
               "#;
        count_atom_foo(fixture_str, 2);
    }

    #[test]
    fn traverse_compile_option() {
        let fixture_str = r#"
               -module(foo).
               -compile([fo~o, export_all, {foo, nowarn_export_all}]).
               "#;
        count_atom_foo(fixture_str, 3);
    }

    #[test]
    fn traverse_define() {
        let fixture_str = r#"
               -module(foo).
               -define(FOO(X), foo(X,fo~o)).
               "#;
        count_atom_foo(fixture_str, 3);
    }

    #[test]
    fn traverse_condition_body() {
        let fixture_str = r#"
-if(f~oo =:= bar).
-endif.
"#;
        count_atom_foo(fixture_str, 1);
    }

    #[test]
    fn traverse_condition() {
        let fixture_str = r#"
               -module(foo).
               -if(fo~o =:= bar).
               -endif.
               "#;
        // Count: module name 'foo' + atom 'foo' in condition = 2
        count_atom_foo(fixture_str, 2);
    }

    #[test]
    fn traverse_macro_clause_1() {
        let fixture_str = r#"
               -module(foo).
               fo~o() -> ok.
               -define(FOO(Res), bar(_) -> Res).
               ?FOO([foo()]).
               "#;
        // We do not see the function name (not looking)
        count_atom_foo(fixture_str, 2);
    }

    #[test]
    fn traverse_macro_clause_surface_only() {
        let fixture_str = r#"
               -define(FOO(Args), bar() -> {Args, Args}).

               fo~o() -> 1.
               ?FOO([foo()]).
               "#;
        // We do not see the function name (not looking)
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture_str,
            1,
        );
    }

    #[test]
    fn traverse_macro_clause_invisible_macros() {
        let fixture_str = r#"
               -define(FOO(Args), bar() -> {Args, Args}).

               fo~o() -> 1.
               ?FOO([foo()]).
               "#;
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture_str,
            2,
        );
    }

    #[test]
    fn traverse_macro_clause_visible_macros() {
        let fixture_str = r#"
               -define(FOO(Args), bar() -> {Args, Args}).

               fo~o() -> 1.
               ?FOO([foo()]).
               "#;
        // We do not see the arguments separately, it is up to us to
        // explicitly look at them if we care.
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture_str,
            2,
        );
    }

    // -----------------------------------------------------------------
    // Testing MacroCall having macro definition

    #[track_caller]
    fn macro_expansion_origin(fixture_str: &str, expected: Vec<String>) {
        let (db, file_id, _range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);

        let r: Vec<_> = fold_file(
            &sema,
            Strategy {
                macros: MacroStrategy::ExpandButIncludeMacroCall,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            Vec::new(),
            &mut |mut acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::MacroCall {
                    expansion: _,
                    args: _,
                    macro_def,
                    macro_name: _,
                }) => {
                    if let Some(def) = macro_def {
                        acc.push(format!("Expr:{def:?}"));
                        acc
                    } else {
                        acc
                    }
                }
                AnyExpr::Pat(Pat::MacroCall {
                    expansion: _,
                    args: _,
                    macro_def,
                    macro_name: _,
                }) => {
                    if let Some(def) = macro_def {
                        acc.push(format!("Pat:{def:?}"));
                        acc
                    } else {
                        acc
                    }
                }
                AnyExpr::TypeExpr(TypeExpr::MacroCall {
                    expansion: _,
                    args: _,
                    macro_def,
                    macro_name: _,
                }) => {
                    if let Some(def) = macro_def {
                        acc.push(format!("TypeExpr:{def:?}"));
                        acc
                    } else {
                        acc
                    }
                }
                AnyExpr::Term(Term::MacroCall {
                    expansion: _,
                    args: _,
                    macro_def,
                    macro_name: _,
                }) => {
                    if let Some(def) = macro_def {
                        acc.push(format!("Term:{def:?}"));
                        acc
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
            &mut |acc, _on, _form_id: FormIdx| acc,
        );

        assert_eq_expected!(expected, r);
    }

    #[test]
    fn traverse_multi_clause_macro_surface_only() {
        // The macro call's arguments are lowered into every clause the
        // macro expands to, but they are written once.
        let fixture_str = r#"
               -define(FOO(Args), bar(1) -> Args; bar(_) -> Args).

               fo~o() -> 1.
               ?FOO([foo()]).
               "#;
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture_str,
            1,
        );
    }

    #[test]
    fn traverse_nested_macro_clause_arguments_on_the_surface() {
        let fixture = r#"
            -define(INNER(A), p(b) -> A).
            -define(OUTER(A), p(a) -> A; ?INNER(A)).
            fo~o() -> ok.
            ?OUTER(foo()).
        "#;
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture,
            1,
        );
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture,
            2,
        );
    }

    #[test]
    fn find_range_in_later_clause_of_macro_function() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-define(P, p(a) -> first; p(b) -> second).
?P.
"#,
        );
        let sema = Semantic::new(&db);
        let text = sema.parse(file_id).value.syntax().text().to_string();
        let found: Vec<(String, String)> = fold_file(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            Vec::new(),
            &mut |mut acc, ctx| {
                if let AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) = ctx.item
                    && let Some((_, range)) = ctx.find_range(&sema)
                {
                    acc.push((
                        atom.as_name().as_str().to_string(),
                        text[range.range].to_string(),
                    ));
                }
                acc
            },
            &mut |acc, _on, _form_id| acc,
        );
        let expected = vec![
            ("first".to_string(), "first".to_string()),
            ("second".to_string(), "second".to_string()),
        ];
        assert_eq_expected!(expected, found);
    }

    #[test]
    fn macro_expansion() {
        let fixture_str = r#"
               -module(f~oo).
               -define(FOO(X), X).
               -type bar() :: ?FOO(none()).
               -wild(?FOO(atom)).
               blah() ->
                 ?FOO(X) = ?FOO(4).
               "#;
        macro_expansion_origin(
            fixture_str,
            vec![
                "TypeExpr:InFile { file_id: FileId(0), value: Idx::<Define>(0) }".to_string(),
                "Term:InFile { file_id: FileId(0), value: Idx::<Define>(0) }".to_string(),
                "Pat:InFile { file_id: FileId(0), value: Idx::<Define>(0) }".to_string(),
                "Expr:InFile { file_id: FileId(0), value: Idx::<Define>(0) }".to_string(),
            ],
        );
    }

    // -----------------------------------------------------------------

    #[track_caller]
    fn parent_is_anonymous_fun(fixture_str: &str, expected: bool) {
        let (db, fixture) = TestDB::with_fixture(fixture_str);
        let position = fixture.position();
        let sema = Semantic::new(&db);
        let offset = position.offset;
        let file_id = position.file_id;
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;

        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        expect![[r#"foo"#]].assert_eq(&ast_atom.raw_text());
        let hir_atom_str = ast_atom.raw_text();

        let r: bool = fold_file(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            false,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        let (body, _) = sema
                            .get_body_and_map(file_id, ctx.form_id().unwrap())
                            .unwrap();
                        ctx.parents.iter().any(|parent_id| match parent_id {
                            ParentId::HirIdx(hir_idx) => {
                                hir_idx.body_origin == ctx.body_origin
                                    && match hir_idx.idx {
                                        AnyExprId::Expr(idx) => match body[idx] {
                                            Expr::Closure { .. } => true,
                                            _ => false,
                                        },
                                        _ => false,
                                    }
                            }
                            _ => false,
                        })
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
            &mut |acc, _on, _form_id| acc,
        );

        assert_eq_expected!(expected, r);
    }

    #[test]
    fn in_anonymous_fun() {
        let fixture_str = r#"
               -module(a_module).
               -export([bar/0]).
               bar() ->
                 F = fun() -> fo~o end,
                 F().
               "#;
        parent_is_anonymous_fun(fixture_str, true);
    }

    #[test]
    fn not_in_anonymous_fun() {
        let fixture_str = r#"
               -module(a_mdoule).
               -export([bar/0]).
               bar() ->
                 begin
                   F = fo~o,
                   F
                 end.
               "#;
        parent_is_anonymous_fun(fixture_str, false);
    }

    // -----------------------------------------------------------------

    #[track_caller]
    fn in_function_args(fixture_str: &str, expected: (usize, usize)) {
        let (db, fixture) = TestDB::with_fixture(fixture_str);
        let position = fixture.position();
        let sema = Semantic::new(&db);
        let file_id = position.file_id;

        let (in_arg, not_in_arg) = fold_file(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            (0, 0),
            &mut |acc @ (in_arg, not_in_arg), ctx| match ctx.item {
                AnyExpr::Expr(Expr::Var(_)) => {
                    if ctx.in_arg().is_some() {
                        (in_arg + 1, not_in_arg)
                    } else {
                        (in_arg, not_in_arg + 1)
                    }
                }
                AnyExpr::Pat(Pat::Var(_)) => {
                    if ctx.in_arg().is_some() {
                        (in_arg + 1, not_in_arg)
                    } else {
                        (in_arg, not_in_arg + 1)
                    }
                }
                AnyExpr::TypeExpr(TypeExpr::Call { .. }) => {
                    if ctx.in_arg().is_some() {
                        (in_arg + 1, not_in_arg)
                    } else {
                        (in_arg, not_in_arg + 1)
                    }
                }
                _ => acc,
            },
            &mut |acc, _on, _form_id| acc,
        );

        assert_eq_expected!(expected, (in_arg, not_in_arg));
    }

    #[test]
    fn is_in_function_args() {
        let fixture_str = r#"
               -module(a_module).
               -export([bar/0]).
               bar(X~X) ->
                 {XX,XX}.
               "#;
        in_function_args(fixture_str, (1, 2));
    }

    #[test]
    fn is_in_spec_args() {
        let fixture_str = r#"
               -module(a_module).
               -export([bar/0]).
               -spec bar(i~nteger(), integer()) -> foo().
               "#;
        in_function_args(fixture_str, (2, 1));
    }

    // -----------------------------------------------------------------
    // Start of testing paren visibility

    #[track_caller]
    fn count_parens(fixture_str: &str, expected: u32) {
        let (db, fixture) = TestDB::with_fixture(fixture_str);
        let file_id = fixture.files[0];
        let sema = Semantic::new(&db);

        let r = do_count_parens(&sema, ParenStrategy::InvisibleParens, file_id);
        let expected_invisible = 0;
        assert_eq_expected!(expected_invisible, r);

        let r = do_count_parens(&sema, ParenStrategy::VisibleParens, file_id);
        assert_eq_expected!(expected, r);
    }

    fn do_count_parens(sema: &Semantic, parens: ParenStrategy, file_id: FileId) -> u32 {
        fold_file(
            sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens,
            },
            file_id,
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::Paren { .. }) => acc + 1,
                AnyExpr::Expr(Expr::Call { target, .. }) => match target {
                    CallTarget::Local { .. } => acc,
                    CallTarget::Remote { parens, .. } => {
                        if parens {
                            acc + 1
                        } else {
                            acc
                        }
                    }
                },
                AnyExpr::Pat(Pat::Paren { .. }) => acc + 1,
                _ => acc,
            },
            &mut |acc, _on, _form_id| acc,
        )
    }

    #[test]
    fn parens_basic() {
        let fixture_str = r#"
              foo(A) ->
                X = (A + (1 * 2)).
             "#;
        count_parens(fixture_str, 2);
    }

    #[test]
    fn parens_in_maybe() {
        let fixture_str = r#"
              foo(A, B) ->
                maybe
                    {ok, A} ?= a(),
                    true = (A >= 0),
                    {ok, B} ?= b(),
                    ((A) + B)
                end.
             "#;
        count_parens(fixture_str, 3);
    }

    #[test]
    fn parens_in_call_target_simple() {
        let fixture_str = r#"
              foo(A, B) ->
                X = ((bar))(A),
                Y = (modu):(fn)(B),
                X + Y.
             "#;
        count_parens(fixture_str, 4);
    }

    #[test]
    fn parens_in_call_target_remote() {
        let fixture_str = r#"
              foo(A) ->
                Y = (modu:fn)(A),
                Z = ((modu):((fn)))(A).
             "#;
        count_parens(fixture_str, 5);
    }

    #[test]
    fn parens_in_pat() {
        let fixture_str = r#"
              foo(((A))) ->
                (X) = 2.
             "#;
        count_parens(fixture_str, 3);
    }

    #[test]
    fn parens_in_type_expr() {
        let fixture_str = r#"
              -type foo() :: ((integer())).
             "#;
        count_parens_in_type_expr(fixture_str, 2);
    }

    #[test]
    fn parens_in_type_expr_complex() {
        let fixture_str = r#"
              -type bar() :: {((atom())), (integer() | (binary()))}.
             "#;
        count_parens_in_type_expr(fixture_str, 4);
    }

    #[track_caller]
    fn count_parens_in_type_expr(fixture_str: &str, expected: u32) {
        let (db, fixture) = TestDB::with_fixture(fixture_str);
        let file_id = fixture.files[0];
        let sema = Semantic::new(&db);

        let r = do_count_parens_in_type_expr(&sema, ParenStrategy::InvisibleParens, file_id);
        let expected_invisible = 0;
        assert_eq_expected!(expected_invisible, r);

        let r = do_count_parens_in_type_expr(&sema, ParenStrategy::VisibleParens, file_id);
        assert_eq_expected!(expected, r);
    }

    fn do_count_parens_in_type_expr(
        sema: &Semantic,
        parens: ParenStrategy,
        file_id: FileId,
    ) -> u32 {
        fold_file(
            sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens,
            },
            file_id,
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::TypeExpr(TypeExpr::Paren { .. }) => acc + 1,
                _ => acc,
            },
            &mut |acc, _on, _form_id| acc,
        )
    }

    // End of testing paren visibility
    // -----------------------------------------------------------------

    #[test]
    fn traverse_named_closure() {
        // Test that named closure names are visited during fold.
        let fixture_str = r#"
bar() ->
    fun Foo(X) -> baz(X) end.
"#;

        let (db, fixture) = TestDB::with_fixture(fixture_str);
        let file_id = fixture.files[0];
        let sema = Semantic::new(&db);

        let form_list = sema.form_list(file_id);
        let (function_clause_idx, _) = form_list.function_clauses().next().unwrap();
        let function_body = sema
            .db
            .function_form_body(InFile::new(file_id, function_clause_idx));

        // Count all Pat::Var with name "Foo" (the closure name)
        let r: u32 = FoldCtx::fold_expr(
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            &function_body.body,
            function_body.clauses[0].clause.exprs[0],
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Pat(Pat::Var(v)) => {
                    if v.as_string() == "Foo" {
                        acc + 1
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
        );

        // The closure name "Foo" should be visited exactly once.
        // Without the fix, this would be 0 because the closure name was ignored.
        expect![[r#"
            1
        "#]]
        .assert_debug_eq(&r);
    }

    #[test]
    fn traverse_term_macro_args() {
        // Test that Term::MacroCall.args are folded when using DoNotExpand strategy.
        // This was previously broken - args were ignored entirely.
        let fixture_str = r#"
               -module(f~oo).
               -define(FOO(X), X).
               -wild(?FOO(foo)).
               "#;

        let (db, file_id, range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let offset = match range_or_offset {
            RangeOrOffset::Range(_) => panic!(),
            RangeOrOffset::Offset(o) => o,
        };
        let in_file = sema.parse(file_id);
        let source_file = in_file.value;
        let ast_atom =
            algo::find_node_at_offset::<ast::Atom>(source_file.syntax(), offset).unwrap();
        let hir_atom_str = ast_atom.raw_text();

        // Count atom 'foo' occurrences with DoNotExpand strategy (should fold args)
        let r_do_not_expand: u32 = fold_file(
            &sema,
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                AnyExpr::Term(Term::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
            &mut |acc, on, form_id: FormIdx| {
                if on == On::Entry {
                    match sema.db.file_form_list(file_id).get(form_id) {
                        Form::ModuleAttribute(ma) => {
                            if ma.name.as_str() == hir_atom_str.as_str() {
                                acc + 1
                            } else {
                                acc
                            }
                        }
                        _ => acc,
                    }
                } else {
                    acc
                }
            },
        );

        // Count atom 'foo' occurrences with Expand strategy (should fold expansion)
        let r_expand: u32 = fold_file(
            &sema,
            Strategy {
                macros: MacroStrategy::Expand,
                parens: ParenStrategy::InvisibleParens,
            },
            file_id,
            0,
            &mut |acc, ctx| match ctx.item {
                AnyExpr::Expr(Expr::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                AnyExpr::Term(Term::Literal(Literal::Atom(atom))) => {
                    let atom_name = atom.as_name();
                    if atom_name.as_str() == hir_atom_str {
                        acc + 1
                    } else {
                        acc
                    }
                }
                _ => acc,
            },
            &mut |acc, on, form_id: FormIdx| {
                if on == On::Entry {
                    match sema.db.file_form_list(file_id).get(form_id) {
                        Form::ModuleAttribute(ma) => {
                            if ma.name.as_str() == hir_atom_str.as_str() {
                                acc + 1
                            } else {
                                acc
                            }
                        }
                        _ => acc,
                    }
                } else {
                    acc
                }
            },
        );

        // With DoNotExpand: module name (foo) + macro arg (foo) = 2
        // The macro arg 'foo' is an ExprId that should now be folded
        expect![[r#"
            2
        "#]]
        .assert_debug_eq(&r_do_not_expand);

        // With Expand: module name (foo) + expansion (foo as Term) = 2
        expect![[r#"
            2
        "#]]
        .assert_debug_eq(&r_expand);
    }

    #[test]
    fn traverse_native_record_pat_qualified() {
        // Fold should traverse into qualified native record pattern fields.
        // foo appears: module attr (1) + native record pat field value (1) + body (1) = 3
        let fixture_str = r#"
               -module(foo).
               bar(#mod:rec{a = fo~o}) -> foo.
               "#;
        count_atom_foo(fixture_str, 3);
    }

    #[test]
    fn traverse_native_record_pat_anon() {
        // Fold should traverse into anonymous native record pattern fields.
        // foo appears: module attr (1) + native record pat field value (1) + body (1) = 3
        let fixture_str = r#"
               -module(foo).
               bar(#_{a = fo~o}) -> foo.
               "#;
        count_atom_foo(fixture_str, 3);
    }

    // -----------------------------------------------------------------
    // Structural-superset invariant for macro args.
    //
    // With `MacroStrategy::DoNotExpand`, `Expr::MacroCall.args` is the only
    // path the fold takes through a macro call. Macro args are always
    // lowered as `Expr` regardless of the eventual context inside the
    // macro body, so `Expr` lowering must be a structural superset of
    // `Pat` lowering: every leaf reachable through `Pat` lowering of a
    // shape S must also be reachable through `Expr` lowering of S.
    //
    // These tests embed pat-position shapes (containing the marker atom
    // `foo`) inside a macro arg, fold the result with `DoNotExpand`, and
    // assert that all `foo` leaves remain reachable. They guard against
    // regressions like T259230183 where `Expr::Map` silently dropped `:=`
    // fields, hiding their inner expressions.
    //
    // Each fixture has an extra top-level marker (the module attribute or
    // a `~` anchor on the test's atom) that contributes one `foo` to the
    // count — the per-shape comments call out the rest.

    #[track_caller]
    fn count_macro_args_foo_surface(fixture_str: &str, expected: u32) {
        count_atom_foo_with_strategy(
            Strategy {
                macros: MacroStrategy::DoNotExpand,
                parens: ParenStrategy::InvisibleParens,
            },
            fixture_str,
            expected,
        )
    }

    #[test]
    fn macro_args_superset_bare_atom() {
        // baseline: bare atom in a macro arg is reachable.
        // foo: module(1) + macro arg(1) = 2
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M(foo).
               "#;
        count_macro_args_foo_surface(fixture_str, 2);
    }

    #[test]
    fn macro_args_superset_tuple() {
        // tuple shape is the same in pat/expr context.
        // foo: module(1) + tuple elements(2) = 3
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M({foo, foo}).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_list_cons() {
        // list cons shape is the same in pat/expr context.
        // foo: module(1) + head(1) + tail(1) = 3
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M([foo | foo]).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_map_assoc() {
        // map with `=>` (only valid op in pure expression context).
        // foo: module(1) + map key(1) + map value(1) = 3
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M(#{foo => foo}).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_map_exact() {
        // T259230183: map with `:=` is the canonical regression case.
        // `:=` is invalid in pure expression Erlang, but valid as a map
        // pattern; macro args must preserve it so the inner leaves remain
        // reachable.
        // foo: module(1) + map key(1) + map value(1) = 3
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M(#{foo := foo}).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_map_mixed_ops() {
        // Both `=>` and `:=` keys in the same map literal.
        // foo: module(1) + 2 keys(2) + 2 values(2) = 5
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M(#{foo => foo, foo := foo}).
               "#;
        count_macro_args_foo_surface(fixture_str, 5);
    }

    #[test]
    fn macro_args_superset_match() {
        // `=` shape: alias-pattern in pat context, assignment in expr
        // context. Either way both sides must be reachable.
        // foo: module(1) + lhs(1) + rhs(1) = 3
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M(foo = foo).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_record() {
        // Record literal: same shape in pat/expr context.
        // foo: module(1) + record field value(1) = 2
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               -record(r, {f}).
               bar() -> ?M(#r{f = foo}).
               "#;
        count_macro_args_foo_surface(fixture_str, 2);
    }

    #[test]
    fn macro_args_superset_binary() {
        // Binary segment: same shape in pat/expr context.
        // foo: module(1) + binary segment(1) = 2
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               bar() -> ?M(<<foo:8>>).
               "#;
        count_macro_args_foo_surface(fixture_str, 2);
    }

    #[test]
    fn macro_args_superset_record_with_default_field_expr() {
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               -record(r, {a, b, c}).
               bar() -> ?M(#r{a = foo, _ = foo}).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_record_with_default_field_pat() {
        let fixture_str = r#"
               -module(f~oo).
               -define(M(X), X).
               -record(r, {a, b, c}).
               bar(#r{a = foo, _ = foo}) -> ok.
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }

    #[test]
    fn macro_args_superset_nested_map_in_tuple() {
        // The original T259230183 shape: map with `:=` nested inside
        // another container, all inside a macro arg. Mirrors
        // `?assertMatch(#{key := <<...>>}, _)`.
        // foo: module(1) + map key(1) + map value(1) = 3
        let fixture_str = r#"
               -module(f~oo).
               -define(M(Guard, _Expr), Guard).
               bar(Bar) -> ?M(#{foo := foo}, Bar).
               "#;
        count_macro_args_foo_surface(fixture_str, 3);
    }
}
