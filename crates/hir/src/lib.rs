/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use elp_base_db::FileId;
use elp_base_db::RootQueryDb;
use elp_syntax::ast;

mod body;
mod code_complexity;
pub mod condition_expr;
pub mod db;
mod def_map;
mod diagnostics;
pub mod edoc;
mod expr;
pub mod fold;
pub mod form_list;
mod include;
mod intern;
mod macro_exp;
mod module_data;
mod name;
pub mod preprocessor;
pub mod quote;
pub mod resolver;
pub mod sema;
#[cfg(test)]
mod test_db;

pub use body::AnyAttribute;
pub use body::AttributeBody;
pub use body::Body;
pub use body::BodyDiagnostic;
pub use body::BodyOrigin;
pub use body::BodySourceMap;
pub use body::ClauseRef;
pub use body::DefineBody;
pub use body::ExpandedBodySourceMap;
pub use body::ExpandedClauseOrdinal;
pub use body::ExpandedTextRange;
pub use body::ExprSource;
pub use body::FoldBody;
pub use body::FunctionBody;
pub use body::FunctionClauseBody;
pub use body::FunctionFormBody;
pub use body::InFileAstPtr;
pub use body::MacroSource;
pub use body::RecordBody;
pub use body::SpecBody;
pub use body::SpecOrCallback;
pub use body::SsrBody;
pub use body::SsrPatternId;
pub use body::SsrPatternIds;
pub use body::TypeBody;
pub use def_map::DefMap;
pub use def_map::FunctionDefId;
pub use def_map::FunctionImports;
pub use def_map::FunctionIndex;
pub use def_map::def_map_includes;
pub use diagnostics::Diagnostic;
pub use diagnostics::DiagnosticMessage;
pub use expr::AnyExpr;
pub use expr::AnyExprId;
pub use expr::AnyExprRef;
pub use expr::BasedInteger;
pub use expr::BinarySeg;
pub use expr::CRClause;
pub use expr::CallTarget;
pub use expr::CatchClause;
pub use expr::Clause;
pub use expr::ClauseId;
pub use expr::ComprehensionBuilder;
pub use expr::ComprehensionExpr;
pub use expr::Expr;
pub use expr::ExprId;
pub use expr::FunType;
pub use expr::IfClause;
pub use expr::ListType;
pub use expr::Literal;
pub use expr::MacroCallName;
pub use expr::MapOp;
pub use expr::MaybeExpr;
pub use expr::NamedAtom;
pub use expr::NativeRecordName;
pub use expr::Pat;
pub use expr::PatId;
pub use expr::ReceiveAfter;
pub use expr::RecordFieldBody;
pub use expr::SpecSig;
pub use expr::StringVariant;
pub use expr::Term;
pub use expr::TermId;
pub use expr::TypeExpr;
pub use expr::TypeExprId;
pub use fold::FoldCtx;
pub use fold::On;
pub use fold::Strategy;
pub use form_list::Attribute;
pub use form_list::AttributeId;
pub use form_list::Behaviour;
pub use form_list::BehaviourId;
pub use form_list::Callback;
pub use form_list::CallbackId;
pub use form_list::CompileOption;
pub use form_list::CompileOptionId;
pub use form_list::Define;
pub use form_list::DefineId;
pub use form_list::Export;
pub use form_list::ExportId;
pub use form_list::ExportRecord;
pub use form_list::ExportRecordId;
pub use form_list::FaEntry;
pub use form_list::FaEntryId;
pub use form_list::FormId;
pub use form_list::FormIdx;
pub use form_list::FormList;
pub use form_list::FunctionClause;
pub use form_list::FunctionClauseId;
pub use form_list::Import;
pub use form_list::ImportId;
pub use form_list::ImportRecord;
pub use form_list::ImportRecordId;
pub use form_list::IncludeAttribute;
pub use form_list::IncludeAttributeId;
pub use form_list::ModuleAttribute;
pub use form_list::ModuleAttributeId;
pub use form_list::NameEntry;
pub use form_list::NameEntryId;
pub use form_list::OptionalCallbacks;
pub use form_list::OptionalCallbacksId;
pub use form_list::PPCondition;
pub use form_list::PPConditionId;
pub use form_list::PPConditionResult;
pub use form_list::PPDirective;
pub use form_list::PPDirectiveId;
pub use form_list::ParamName;
pub use form_list::Record;
pub use form_list::RecordField;
pub use form_list::RecordFieldId;
pub use form_list::RecordId;
pub use form_list::Spec;
pub use form_list::SpecId;
pub use form_list::TypeAlias;
pub use form_list::TypeAliasId;
pub use form_list::TypeExport;
pub use form_list::TypeExportId;
pub use intern::Atom;
pub use intern::SsrSource;
pub use intern::Var;
pub use macro_exp::BuiltInMacro;
pub use macro_exp::ResolvedMacro;
pub use macro_exp::macro_name;
pub use module_data::CallbackDef;
pub use module_data::DefineDef;
pub use module_data::File;
pub use module_data::FunctionClauseDef;
pub use module_data::FunctionDef;
pub use module_data::Module;
pub use module_data::RecordDef;
pub use module_data::RecordFieldDef;
pub use module_data::SpecArgName;
pub use module_data::SpecDef;
pub use module_data::TypeAliasDef;
pub use module_data::TypeAliasSource;
pub use module_data::VarDef;
pub use name::ANONYMOUS;
pub use name::AsName;
pub use name::MISSING;
pub use name::MacroName;
pub use name::Name;
pub use name::NameArity;
pub use name::known;
// @fb-only: pub use name::meta_only;
pub use preprocessor::MacroEnvironment;
pub use preprocessor::PreprocessorAnalysis;
pub use preprocessor::PreprocessorMacroDefs;
pub use sema::AtomDef;
pub use sema::CallDef;
pub use sema::DefinitionOrReference;
pub use sema::FaDef;
pub use sema::FunctionFormVarResolver;
pub use sema::InFunctionBody;
pub use sema::InFunctionClauseBody;
pub use sema::InFunctionForm;
pub use sema::MacroCallDef;
pub use sema::MacroDefineIndex;
pub use sema::RecordDefineIndex;
pub use sema::ScopeAnalysis;
pub use sema::Semantic;
pub use sema::implicit_calls::ImplicitCall;
pub use sema::implicit_calls::ImplicitCallReference;

/// `InFile<T>` stores a value of `T` inside a particular file.
///
/// Typical usages are:
///
/// * `InFile<SyntaxNode>` -- syntax node in a file
/// * `InFile<ast::FnDef>` -- ast node in a file
/// * `InFile<TextSize>` -- offset in a file
/// * `InFile<IncludeAttributeId>` -- `-include` in a file
#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub struct InFile<T> {
    pub file_id: FileId,
    pub value: T,
}

impl<T> InFile<T> {
    pub fn new(file_id: FileId, value: T) -> InFile<T> {
        InFile { file_id, value }
    }

    pub fn with_value<U>(&self, value: U) -> InFile<U> {
        InFile::new(self.file_id, value)
    }

    pub fn map<F: FnOnce(T) -> U, U>(self, f: F) -> InFile<U> {
        InFile::new(self.file_id, f(self.value))
    }

    pub fn as_ref(&self) -> InFile<&T> {
        self.with_value(&self.value)
    }

    pub fn file_syntax(&self, db: &dyn RootQueryDb) -> ast::SourceFile {
        db.parse(self.file_id).tree()
    }
}

// Salsa-interned wrappers around `InFile<X>` for the X variants used as the
// first non-`db` argument of tracked queries. See QUERY_GROUP_MIGRATION_PLAN.md
// PR 1.2 — these let the affected queries flip from `#[salsa::invoke_interned]`
// to `#[salsa::invoke]` so they no longer pay the contended `create_data_DefDatabase`
// wrapper cost on every call.
//
// Construct via `InternedInFileFunctionDef::new(db, in_file)`; unwrap via
// `interned.value(db)`.

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileFunctionDef {
    #[returns(clone)]
    pub value: InFile<FunctionDefId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileFunctionClause {
    #[returns(clone)]
    pub value: InFile<FunctionClauseId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedResolveInclude {
    #[returns(clone)]
    pub orig_app: Option<elp_base_db::App>,
    #[returns(clone)]
    pub include_id: InFile<IncludeAttributeId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileRecord {
    #[returns(clone)]
    pub value: InFile<RecordId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileSpec {
    #[returns(clone)]
    pub value: InFile<SpecId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileCallback {
    #[returns(clone)]
    pub value: InFile<CallbackId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileTypeAlias {
    #[returns(clone)]
    pub value: InFile<TypeAliasId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileAttribute {
    #[returns(clone)]
    pub value: InFile<AttributeId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileCompileOption {
    #[returns(clone)]
    pub value: InFile<CompileOptionId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFileDefine {
    #[returns(clone)]
    pub value: InFile<DefineId>,
}

#[elp_base_db::salsa::interned(unsafe(no_lifetime), revisions = usize::MAX)]
pub struct InternedInFilePPCondition {
    #[returns(clone)]
    pub value: InFile<PPConditionId>,
}

impl<T: Clone> InFile<&T> {
    pub fn cloned(&self) -> InFile<T> {
        self.with_value(self.value.clone())
    }
}

impl<T> InFile<Option<T>> {
    pub fn transpose(self) -> Option<InFile<T>> {
        self.value.map(|value| InFile::new(self.file_id, value))
    }
}

// ---------------------------------------------------------------------

/// HIR index.  Uniquely identifies any specific HIR item in a file
/// file. Use globally as `InFile<HirIdx>`.
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct HirIdx {
    pub body_origin: BodyOrigin,
    pub idx: AnyExprId,
}

impl HirIdx {
    pub fn as_expr_id(&self) -> Option<ExprId> {
        match self.idx {
            AnyExprId::Expr(id) => Some(id),
            _ => None,
        }
    }

    pub fn file_id(&self) -> FileId {
        self.body_origin.file_id()
    }

    /// This function is used to print a representation of the HIR AST
    /// corresponding to the given `HirIdx`.  It is used for debugging
    /// and testing.
    pub fn tree_print(&self, sema: &Semantic) -> String {
        match self.body_origin {
            BodyOrigin::Invalid(_) => "BodyOrigin::Invalid".to_string(),
            BodyOrigin::ExpandedClause { .. } => {
                format!("{:?} (not in written HIR)", self.body_origin)
            }
            BodyOrigin::Condition { file_id, cond_id } => {
                if let Some((body, _)) = sema
                    .db
                    .condition_body_with_source(InFile::new(file_id, cond_id))
                {
                    body.body.tree_print_any_expr(self.idx)
                } else {
                    "BodyOrigin::Condition (no body)".to_string()
                }
            }
            BodyOrigin::FormIdx { file_id, form_id } => match form_id {
                FormIdx::FunctionClause(fun_idx) => {
                    let body = sema.db.function_form_body(InFile::new(file_id, fun_idx));
                    body.body.tree_print_any_expr(self.idx)
                }
                _ => format!("HirIdx::tree_print not implemented for FormIdx '{form_id:?}'")
                    .to_string(),
            },
            BodyOrigin::Define {
                file_id: _,
                define_id: _,
            } => format!(
                "HirIdx::tree_print not implemented for BodyOrigin::Define '{:?}'",
                self.body_origin
            )
            .to_string(),
        }
    }
}

// ---------------------------------------------------------------------
/// `InSsr<T>` stores a value of `T` inside a particular Ssr definition.
/// Based on `InFile`
///
/// Typical usages are:
///
/// * `InSsr<SsrId>` -- node in a ssr file
/// * `InSsr<ast::FnDef>` -- ast node in a ssr file
/// * `InSsr<TextSize>` -- offset in a ssr file
#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub struct InSsr<T> {
    pub ssr_source: SsrSource,
    pub value: T,
}

impl<T> InSsr<T> {
    pub fn new(ssr_source: SsrSource, value: T) -> InSsr<T> {
        InSsr { ssr_source, value }
    }

    pub fn with_value<U>(&self, value: U) -> InSsr<U> {
        InSsr::new(self.ssr_source, value)
    }

    pub fn map<F: FnOnce(T) -> U, U>(self, f: F) -> InSsr<U> {
        InSsr::new(self.ssr_source, f(self.value))
    }

    pub fn as_ref(&self) -> InSsr<&T> {
        self.with_value(&self.value)
    }
}

impl<T: Clone> InSsr<&T> {
    pub fn cloned(&self) -> InSsr<T> {
        self.with_value(self.value.clone())
    }
}

impl<T> InSsr<Option<T>> {
    pub fn transpose(self) -> Option<InSsr<T>> {
        self.value.map(|value| InSsr::new(self.ssr_source, value))
    }
}

// ---------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use elp_base_db::fixture::WithFixture;
    use expect_test::expect;
    use la_arena::Idx;
    use la_arena::RawIdx;

    use crate::AnyExprId;
    use crate::BodyOrigin;
    use crate::FunctionDefId;
    use crate::HirIdx;
    use crate::InFile;
    use crate::PPConditionId;
    use crate::Semantic;
    use crate::db::DefDatabase;
    use crate::expr::ClauseId;
    use crate::test_db::TestDB;

    #[test]
    fn print_fun_expr() {
        let fixture_str = r#"
              bar() ->
                begin
                  A = B + 3,
                  [A|A],
                  Y = ~A,
                  catch A,
                  begin
                    A,
                    Y = 6
                  end,
                  A
                end.
              "#;

        let (db, file_id, _range_or_offset) = TestDB::with_range_or_offset(fixture_str);
        let sema = Semantic::new(&db);
        let function_def_id: FunctionDefId = FunctionDefId::new(Idx::from_raw(RawIdx::from(0)));

        let body = sema.db.function_body(InFile {
            file_id,
            value: function_def_id,
        });

        let idx = ClauseId::from_raw(RawIdx::from(0));
        let clause = &body[idx];
        let expr_id = AnyExprId::Expr(clause.clause.exprs[0]);
        let hir_idx = HirIdx {
            body_origin: clause.body.origin,
            idx: expr_id,
        };

        expect![[r#"

            Expr<17>:Expr::Block {
                Expr<4>:Expr::Match {
                    lhs
                        Pat<0>:Pat::Var(A)
                    rhs
                        Expr<3>:Expr::BinaryOp {
                            lhs
                                Expr<1>:Expr::Var(B)
                            rhs
                                Expr<2>:Literal(Integer(3))
                            op
                                ArithOp(Add),
                        }
                },
                Expr<7>:Expr::List {
                    exprs
                        Expr<5>:Expr::Var(A),
                    tail
                        Expr<6>:Expr::Var(A),
                },
                Expr<9>:Expr::Match {
                    lhs
                        Pat<1>:Pat::Var(Y)
                    rhs
                        Expr<8>:Expr::Var(A)
                },
                Expr<11>:Expr::Catch {
                    expr
                        Expr<10>:Expr::Var(A)
                },
                Expr<15>:Expr::Block {
                    Expr<12>:Expr::Var(A),
                    Expr<14>:Expr::Match {
                        lhs
                            Pat<2>:Pat::Var(Y)
                        rhs
                            Expr<13>:Literal(Integer(6))
                    },
                },
                Expr<16>:Expr::Var(A),
            }
        "#]]
        .assert_eq(&hir_idx.tree_print(&sema));
    }

    #[test]
    fn print_condition_expr() {
        let fixture_str = r#"
            -if(1 + 2).
            -endif.
        "#;

        let (db, file_id) = TestDB::with_single_file(fixture_str);
        let sema = Semantic::new(&db);

        // Get the condition body
        let cond_id: PPConditionId = Idx::from_raw(RawIdx::from(0));
        let (body, _body_map) = db
            .condition_body_with_source(InFile::new(file_id, cond_id))
            .expect("condition body should exist");

        let hir_idx = HirIdx {
            body_origin: BodyOrigin::Condition { file_id, cond_id },
            idx: AnyExprId::Expr(body.expr),
        };

        expect![[r#"

            Expr<2>:Expr::BinaryOp {
                lhs
                    Expr<0>:Literal(Integer(1))
                rhs
                    Expr<1>:Literal(Integer(2))
                op
                    ArithOp(Add),
            }
        "#]]
        .assert_eq(&hir_idx.tree_print(&sema));
    }
}
