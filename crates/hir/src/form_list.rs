/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! A simplified AST that only contains forms.
//!
//! This is the primary IR used throughout `hir`.
//!
//! `FormList`s are built per `FileId`, from the syntax tree of the parsed file. This means that
//! they are location-independent: they don't know which macros are active or which module or header
//! they belong to, since those concepts don't exist at this level (a single `FormList` might be part
//! of multiple modules, or might be included into the same module twice via `-include`).
//!
//! One important purpose of this layer is to provide an "invalidation barrier" for incremental
//! computations: when typing inside a form body, the `FormList` of the modified file is typically
//! unaffected, so we don't have to recompute name resolution results or form data (see `data.rs`).
//!
//! TODO: The `FormList` for the currently open file can be displayed by using the VS Code command
//! "ELP: Debug FormList".
//!
//! Compared to erlc's architecture, `FormList` has properties represented both
//! in EEP (like `-define`), Erlang Abstract Forms (like functions),
//! but also logically extracted from wildcard attributes (like `-on_load`).
//! Many syntax-level Erlang features are already desugared to simpler forms in the `FormList`,
//! but name resolution has not yet been performed. `FormList`s are per-file, while Abstract Forms are
//! per module, because we are interested in incrementally computing it.
//!
//! The representation of items in the `FormList` should generally mirror the surface syntax: it is
//! usually a bad idea to desugar a syntax-level construct to something that is structurally
//! different here. Name resolution needs to be able to process attributes and expand macros
//! and having a 1-to-1 mapping between syntax and the `FormList` avoids introducing subtle bugs.
//!
//! In general, any item in the `FormList` stores its `FormId`, which allows mapping it back to its
//! surface syntax.

// Note:
// We use `FormId` to form a stable reference to a form in a file from
// other files. e.g. for types, remote calls, etc.  But we also use
// the form list for navigation when working on the file itself.  The
// crucial difference in these two cases is that for the latter we can
// rely on the `SyntaxNode` of a form being the same, as it is the same
// file.  This allows us to speed up operations by caching a map from
// the form `SyntaxNode` to the `Form` itself.

use std::collections::BTreeSet;
use std::fmt;
use std::ops::Deref;
use std::ops::Index;
use std::sync::Arc;

use elp_base_db::FileId;
use elp_base_db::IncludeCtx;
use elp_base_db::RootQueryDb;
use elp_syntax::AstNode;
use elp_syntax::AstPtr;
use elp_syntax::SmolStr;
use elp_syntax::TextRange;
use elp_syntax::ast;
use fxhash::FxHashMap;
use la_arena::Arena;
use la_arena::Idx;
use la_arena::IdxRange;

use crate::Diagnostic;
use crate::MacroEnvironment;
use crate::MacroName;
use crate::Name;
use crate::NameArity;
use crate::db::DefDatabase;

mod form_id;
mod lower;
mod pretty;
#[cfg(test)]
mod source_tests;
#[cfg(test)]
mod tests;

pub use form_id::FormId;
pub use form_id::FormIdMap;

#[derive(Debug, Eq, PartialEq)]
pub struct FormList {
    data: Box<FormListData>,
    forms: Vec<FormIdx>,
    diagnostics: Vec<Diagnostic>,
    // Map from the range of a form to its index
    map_back: FxHashMap<AstPtr<ast::Form>, FormIdx>,
    define_id_map: FxHashMap<DefineId, FormIdx>,
    macro_usages: BTreeSet<Name>,
}

impl FormList {
    pub(crate) fn file_form_list_dispatch(db: &dyn DefDatabase, file_id: FileId) -> Arc<FormList> {
        db.file_form_list_interned(elp_base_db::InternedFileId::new(db, file_id))
    }

    pub(crate) fn file_form_list_inner(
        db: &dyn DefDatabase,
        fid: elp_base_db::InternedFileId,
    ) -> Arc<FormList> {
        let file_id = fid.file_id(db);
        let _p = tracing::info_span!("form_list_query").entered();
        let syntax = db.parse(file_id).tree();
        let external_defines = db.file_external_defines(file_id);
        let mut ctx = lower::Ctx::new(&syntax, (*external_defines).clone());
        let forms = ctx.lower_forms(db.upcast());
        ctx.resolve_includes(IncludeCtx::new(db.upcast(), db.file_app(file_id), file_id));
        Arc::new(ctx.finish(forms).0)
    }

    /// Extracts source forms and their physical map without project enrichment.
    /// The database supplies cancellation polls only; the pair belongs to `source`.
    pub fn from_source_with_map(
        db: &dyn RootQueryDb,
        source: &ast::SourceFile,
    ) -> (FormList, FormIdMap) {
        let mut ctx = lower::Ctx::new(source, Vec::new());
        let forms = ctx.lower_forms(db);
        ctx.finish(forms)
    }

    pub fn forms(&self) -> &[FormIdx] {
        &self.forms
    }

    pub(crate) fn data(&self) -> &FormListData {
        &self.data
    }

    /// Existing written-environment transitions in their allocation order.
    pub fn condition_envs(&self) -> impl Iterator<Item = (ConditionEnvId, &ConditionEnv)> {
        self.data.condition_envs.iter()
    }

    pub fn includes(&self) -> impl Iterator<Item = (IncludeAttributeId, &IncludeAttribute)> {
        self.data.includes.iter()
    }

    pub fn function_clauses(&self) -> impl Iterator<Item = (FunctionClauseId, &FunctionClause)> {
        self.data.function_clauses.iter()
    }

    pub fn exports(&self) -> impl Iterator<Item = (ExportId, &Export)> {
        self.data.exports.iter()
    }

    pub fn type_exports(&self) -> impl Iterator<Item = (TypeExportId, &TypeExport)> {
        self.data.type_exports.iter()
    }

    pub fn specs(&self) -> impl Iterator<Item = (SpecId, &Spec)> {
        self.data.specs.iter()
    }

    pub fn attributes(&self) -> impl Iterator<Item = (AttributeId, &Attribute)> {
        self.data.attributes.iter()
    }

    pub fn moduledoc_attributes(
        &self,
    ) -> impl Iterator<Item = (ModuleDocAttributeId, &ModuleDocAttribute)> {
        self.data.moduledoc_attributes.iter()
    }

    pub fn moduledoc_metadata_attributes(
        &self,
    ) -> impl Iterator<Item = (ModuleDocMetadataAttributeId, &ModuleDocMetadataAttribute)> {
        self.data.moduledoc_metadata_attributes.iter()
    }

    pub fn doc_attributes(&self) -> impl Iterator<Item = (DocAttributeId, &DocAttribute)> {
        self.data.doc_attributes.iter()
    }

    pub fn doc_metadata_attributes(
        &self,
    ) -> impl Iterator<Item = (DocMetadataAttributeId, &DocMetadataAttribute)> {
        self.data.doc_metadata_attributes.iter()
    }

    pub fn record_imports(&self) -> impl Iterator<Item = (ImportRecordId, &ImportRecord)> {
        self.data.record_imports.iter()
    }

    pub fn record_exports(&self) -> impl Iterator<Item = (ExportRecordId, &ExportRecord)> {
        self.data.record_exports.iter()
    }

    pub fn pp_stack(&self) -> &Arena<PPDirective> {
        &self.data.pp_directives
    }

    /// Returns the PP conditions in the file
    pub fn pp_conditions(&self) -> impl Iterator<Item = (PPConditionId, &PPCondition)> {
        self.data.pp_conditions.iter()
    }

    /// Returns the first -module attribute in the file
    pub fn module_attribute(&self) -> Option<&ModuleAttribute> {
        self.data
            .module_attribute
            .iter()
            .next()
            .map(|(_idx, attr)| attr)
    }

    /// Returns the -define attributes in the file
    pub fn define_attributes(&self) -> impl Iterator<Item = (DefineId, &Define)> {
        self.data.defines.iter()
    }

    /// Returns the -behaviour attributes in the file
    pub fn behaviour_attributes(&self) -> impl Iterator<Item = (BehaviourId, &Behaviour)> {
        self.data.behaviours.iter()
    }

    /// Returns the -callback attribute in the file
    pub fn callback_attributes(&self) -> impl Iterator<Item = (CallbackId, &Callback)> {
        self.data.callbacks.iter()
    }

    /// Returns an iterator over the -compile attributes in the file
    pub fn compile_attributes(&self) -> impl Iterator<Item = (CompileOptionId, &CompileOption)> {
        self.data.compile_options.iter()
    }

    /// Returns the set of macro names referenced via `?MACRO` or `??MACRO` syntax
    /// in this file. This is used to trim macro environment snapshots in
    /// preprocessor analysis.
    pub fn macro_usages(&self) -> &BTreeSet<Name> {
        &self.macro_usages
    }

    /// Returns an iterator over the -compile attributes in the file
    pub fn type_aliases(&self) -> impl Iterator<Item = (TypeAliasId, &TypeAlias)> {
        self.data.type_aliases.iter()
    }

    /// Returns the -record declarations in the file
    pub fn records(&self) -> impl Iterator<Item = (RecordId, &Record)> {
        self.data.records.iter()
    }

    pub fn find_form(&self, form: &ast::Form) -> Option<FormIdx> {
        self.map_back.get(&AstPtr::new(form)).copied()
    }

    pub fn find_define_form(&self, define: &DefineId) -> Option<FormIdx> {
        self.define_id_map.get(define).copied()
    }

    pub fn get(&self, idx: FormIdx) -> Form<'_> {
        match idx {
            FormIdx::ModuleAttribute(idx) => Form::ModuleAttribute(&self[idx]),
            FormIdx::FunctionClause(idx) => Form::FunctionClause(&self[idx]),
            FormIdx::PPDirective(idx) => Form::PPDirective(&self[idx]),
            FormIdx::PPCondition(idx) => Form::PPCondition(&self[idx]),
            FormIdx::Export(idx) => Form::Export(&self[idx]),
            FormIdx::Import(idx) => Form::Import(&self[idx]),
            FormIdx::TypeExport(idx) => Form::TypeExport(&self[idx]),
            FormIdx::Behaviour(idx) => Form::Behaviour(&self[idx]),
            FormIdx::TypeAlias(idx) => Form::TypeAlias(&self[idx]),
            FormIdx::Spec(idx) => Form::Spec(&self[idx]),
            FormIdx::Callback(idx) => Form::Callback(&self[idx]),
            FormIdx::OptionalCallbacks(idx) => Form::OptionalCallbacks(&self[idx]),
            FormIdx::Record(idx) => Form::Record(&self[idx]),
            FormIdx::Attribute(idx) => Form::Attribute(&self[idx]),
            FormIdx::ModuleDocAttribute(idx) => Form::ModuleDocAttribute(&self[idx]),
            FormIdx::ModuleDocMetadataAttribute(idx) => {
                Form::ModuleDocMetadataAttribute(&self[idx])
            }
            FormIdx::DocAttribute(idx) => Form::DocAttribute(&self[idx]),
            FormIdx::DocMetadataAttribute(idx) => Form::DocMetadataAttribute(&self[idx]),
            FormIdx::CompileOption(idx) => Form::CompileOption(&self[idx]),
            FormIdx::DeprecatedAttribute(idx) => Form::DeprecatedAttribute(&self[idx]),
            FormIdx::FeatureAttribute(idx) => Form::FeatureAttribute(&self[idx]),
            FormIdx::ImportRecord(idx) => Form::ImportRecord(&self[idx]),
            FormIdx::ExportRecord(idx) => Form::ExportRecord(&self[idx]),
            FormIdx::SsrDefinition(idx) => Form::SsrDefinition(&self[idx]),
        }
    }

    /// Get the text range for a form by its index.
    pub fn form_range(
        &self,
        form_idx: FormIdx,
        db: &dyn DefDatabase,
        file_id: FileId,
    ) -> TextRange {
        self.get(form_idx).form_id(self).range(db, file_id)
    }

    pub fn pretty_print(&self) -> String {
        pretty::print(self)
    }

    /// Evaluates whether a form is active with database access and optional module name override.
    ///
    /// The module name override is used to resolve ?FILE, ?MODULE, etc. in included header files
    /// to the including file's module name rather than failing to resolve.
    pub fn is_form_active(
        &self,
        db: &dyn DefDatabase,
        file_id: FileId,
        pp_ctx: &FormPPContext,
        module_name_override: Option<Name>,
    ) -> PPConditionResult {
        match pp_ctx.condition {
            None => PPConditionResult::Active,
            Some(cond_id) => {
                let mut env = (*db.project_macro_environment(file_id)).clone();
                if let Some(name) = module_name_override {
                    env.set_module_name(name);
                }
                let analysis = db.file_preprocessor_analysis(file_id, Arc::new(env));
                analysis.is_condition_active(cond_id)
            }
        }
    }

    /// Evaluates whether a form is active using a caller-provided macro environment.
    ///
    /// Unlike `is_form_active`, this does not use `project_macro_environment` to build
    /// the environment. This is needed for included files where the caller has accumulated
    /// macro state (e.g., include guards defined by a previous inclusion).
    pub fn is_form_active_with_env(
        &self,
        db: &dyn DefDatabase,
        file_id: FileId,
        pp_ctx: &FormPPContext,
        env: Arc<MacroEnvironment>,
    ) -> PPConditionResult {
        match pp_ctx.condition {
            None => PPConditionResult::Active,
            Some(cond_id) => {
                let analysis = db.file_preprocessor_analysis(file_id, env);
                analysis.is_condition_active(cond_id)
            }
        }
    }
}

#[derive(Debug, Default, Eq, PartialEq)]
pub(crate) struct FormListData {
    // Even though only one is allowed, in the syntax we might
    // have many due to errors or conditional compilation
    pub module_attribute: Arena<ModuleAttribute>,
    includes: Arena<IncludeAttribute>,
    function_clauses: Arena<FunctionClause>,
    pub defines: Arena<Define>,
    pub pp_directives: Arena<PPDirective>,
    pp_conditions: Arena<PPCondition>,
    exports: Arena<Export>,
    imports: Arena<Import>,
    type_exports: Arena<TypeExport>,
    behaviours: Arena<Behaviour>,
    type_aliases: Arena<TypeAlias>,
    specs: Arena<Spec>,
    callbacks: Arena<Callback>,
    optional_callbacks: Arena<OptionalCallbacks>,
    records: Arena<Record>,
    attributes: Arena<Attribute>,
    feature_attributes: Arena<FeatureAttribute>,
    moduledoc_attributes: Arena<ModuleDocAttribute>,
    moduledoc_metadata_attributes: Arena<ModuleDocMetadataAttribute>,
    doc_attributes: Arena<DocAttribute>,
    doc_metadata_attributes: Arena<DocMetadataAttribute>,
    compile_options: Arena<CompileOption>,
    record_fields: Arena<RecordField>,
    fa_entries: Arena<FaEntry>,
    name_entries: Arena<NameEntry>,
    deprecates: Arena<DeprecatedAttribute>,
    record_imports: Arena<ImportRecord>,
    record_exports: Arena<ExportRecord>,
    ssr_definitions: Arena<SsrDefinition>,
    pub condition_envs: Arena<ConditionEnv>,
}

impl FormListData {
    fn shrink_to_fit(&mut self) {
        // Exhaustive match to require handling new fields.
        let FormListData {
            module_attribute,
            includes,
            function_clauses,
            defines,
            pp_directives,
            pp_conditions,
            exports,
            imports,
            type_exports,
            behaviours,
            type_aliases,
            specs,
            callbacks,
            optional_callbacks,
            records,
            attributes,
            moduledoc_attributes,
            moduledoc_metadata_attributes,
            doc_attributes,
            doc_metadata_attributes,
            feature_attributes,
            compile_options,
            record_fields,
            fa_entries,
            name_entries,
            deprecates,
            record_imports,
            record_exports,
            ssr_definitions,
            condition_envs,
        } = self;
        module_attribute.shrink_to_fit();
        includes.shrink_to_fit();
        function_clauses.shrink_to_fit();
        defines.shrink_to_fit();
        pp_directives.shrink_to_fit();
        pp_conditions.shrink_to_fit();
        exports.shrink_to_fit();
        imports.shrink_to_fit();
        type_exports.shrink_to_fit();
        type_aliases.shrink_to_fit();
        behaviours.shrink_to_fit();
        specs.shrink_to_fit();
        callbacks.shrink_to_fit();
        optional_callbacks.shrink_to_fit();
        records.shrink_to_fit();
        compile_options.shrink_to_fit();
        attributes.shrink_to_fit();
        moduledoc_attributes.shrink_to_fit();
        moduledoc_metadata_attributes.shrink_to_fit();
        doc_attributes.shrink_to_fit();
        doc_metadata_attributes.shrink_to_fit();
        feature_attributes.shrink_to_fit();
        record_fields.shrink_to_fit();
        fa_entries.shrink_to_fit();
        name_entries.shrink_to_fit();
        deprecates.shrink_to_fit();
        record_imports.shrink_to_fit();
        record_exports.shrink_to_fit();
        ssr_definitions.shrink_to_fit();
        condition_envs.shrink_to_fit();
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum FormIdx {
    ModuleAttribute(ModuleAttributeId),
    FunctionClause(FunctionClauseId),
    PPDirective(PPDirectiveId),
    PPCondition(PPConditionId),
    Export(ExportId),
    Import(ImportId),
    TypeExport(TypeExportId),
    Behaviour(BehaviourId),
    TypeAlias(TypeAliasId),
    Spec(SpecId),
    Callback(CallbackId),
    OptionalCallbacks(OptionalCallbacksId),
    Record(RecordId),
    Attribute(AttributeId),
    ModuleDocAttribute(ModuleDocAttributeId),
    ModuleDocMetadataAttribute(ModuleDocMetadataAttributeId),
    DocAttribute(DocAttributeId),
    DocMetadataAttribute(DocMetadataAttributeId),
    CompileOption(CompileOptionId),
    DeprecatedAttribute(DeprecatedAttributeId),
    FeatureAttribute(FeatureAttributeId),
    ImportRecord(ImportRecordId),
    ExportRecord(ExportRecordId),
    SsrDefinition(SsrDefinitionId),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Form<'a> {
    ModuleAttribute(&'a ModuleAttribute),
    FunctionClause(&'a FunctionClause),
    PPDirective(&'a PPDirective),
    PPCondition(&'a PPCondition),
    Export(&'a Export),
    Import(&'a Import),
    TypeExport(&'a TypeExport),
    Behaviour(&'a Behaviour),
    TypeAlias(&'a TypeAlias),
    Spec(&'a Spec),
    Callback(&'a Callback),
    OptionalCallbacks(&'a OptionalCallbacks),
    Record(&'a Record),
    Attribute(&'a Attribute),
    ModuleDocAttribute(&'a ModuleDocAttribute),
    ModuleDocMetadataAttribute(&'a ModuleDocMetadataAttribute),
    DocAttribute(&'a DocAttribute),
    DocMetadataAttribute(&'a DocMetadataAttribute),
    CompileOption(&'a CompileOption),
    DeprecatedAttribute(&'a DeprecatedAttribute),
    FeatureAttribute(&'a FeatureAttribute),
    ImportRecord(&'a ImportRecord),
    ExportRecord(&'a ExportRecord),
    SsrDefinition(&'a SsrDefinition),
}

impl<'a> Form<'a> {
    /// Get the form ID for this form, upcasted to `FormId<ast::Form>`.
    pub fn form_id(&self, form_list: &FormList) -> FormId<ast::Form> {
        match self {
            Form::ModuleAttribute(f) => f.form_id.upcast(),
            Form::FunctionClause(f) => f.form_id.upcast(),
            Form::PPDirective(f) => f.form_id(form_list),
            Form::PPCondition(f) => f.form_id(),
            Form::Export(f) => f.form_id.upcast(),
            Form::Import(f) => f.form_id.upcast(),
            Form::TypeExport(f) => f.form_id.upcast(),
            Form::Behaviour(f) => f.form_id.upcast(),
            Form::TypeAlias(f) => f.form_id(),
            Form::Spec(f) => f.form_id.upcast(),
            Form::Callback(f) => f.form_id.upcast(),
            Form::OptionalCallbacks(f) => f.form_id.upcast(),
            Form::Record(f) => f.form_id.upcast(),
            Form::Attribute(f) => f.form_id.upcast(),
            Form::ModuleDocAttribute(f) => f.form_id.upcast(),
            Form::ModuleDocMetadataAttribute(f) => f.form_id.upcast(),
            Form::DocAttribute(f) => f.form_id.upcast(),
            Form::DocMetadataAttribute(f) => f.form_id.upcast(),
            Form::CompileOption(f) => f.form_id.upcast(),
            Form::DeprecatedAttribute(f) => f.form_id().upcast(),
            Form::FeatureAttribute(f) => f.form_id.upcast(),
            Form::ImportRecord(f) => f.form_id.upcast(),
            Form::ExportRecord(f) => f.form_id.upcast(),
            Form::SsrDefinition(f) => f.form_id.upcast(),
        }
    }

    /// Get the preprocessor context for this form.
    ///
    /// Returns `None` for PPCondition (which are delimiters that control
    /// other forms' activity, not forms that can be active/inactive themselves).
    pub fn pp_ctx(&self, form_list: &'a FormList) -> Option<&'a FormPPContext> {
        match self {
            Form::ModuleAttribute(f) => Some(&f.pp_ctx),
            Form::FunctionClause(f) => Some(&f.pp_ctx),
            Form::PPDirective(f) => match f {
                PPDirective::Define(define_id) => Some(&form_list[*define_id].pp_ctx),
                PPDirective::Undef { pp_ctx, .. } => Some(pp_ctx),
                PPDirective::Include(include_id) => match &form_list[*include_id] {
                    IncludeAttribute::Include { pp_ctx, .. } => Some(pp_ctx),
                    IncludeAttribute::IncludeLib { pp_ctx, .. } => Some(pp_ctx),
                },
            },
            Form::PPCondition(_) => None, // PP conditions are delimiters, always active
            Form::Export(f) => Some(&f.pp_ctx),
            Form::Import(f) => Some(&f.pp_ctx),
            Form::TypeExport(f) => Some(&f.pp_ctx),
            Form::Behaviour(f) => Some(&f.pp_ctx),
            Form::TypeAlias(f) => match f {
                TypeAlias::Regular { pp_ctx, .. } => Some(pp_ctx),
                TypeAlias::Nominal { pp_ctx, .. } => Some(pp_ctx),
                TypeAlias::Opaque { pp_ctx, .. } => Some(pp_ctx),
            },
            Form::Spec(f) => Some(&f.pp_ctx),
            Form::Callback(f) => Some(&f.pp_ctx),
            Form::OptionalCallbacks(f) => Some(&f.pp_ctx),
            Form::Record(f) => Some(&f.pp_ctx),
            Form::Attribute(f) => Some(&f.pp_ctx),
            Form::ModuleDocAttribute(f) => Some(&f.pp_ctx),
            Form::ModuleDocMetadataAttribute(f) => Some(&f.pp_ctx),
            Form::DocAttribute(f) => Some(&f.pp_ctx),
            Form::DocMetadataAttribute(f) => Some(&f.pp_ctx),
            Form::CompileOption(f) => Some(&f.pp_ctx),
            Form::DeprecatedAttribute(f) => match f {
                DeprecatedAttribute::Module { pp_ctx, .. } => Some(pp_ctx),
                DeprecatedAttribute::Fa { pp_ctx, .. } => Some(pp_ctx),
                DeprecatedAttribute::Fas { pp_ctx, .. } => Some(pp_ctx),
            },
            Form::FeatureAttribute(f) => Some(&f.pp_ctx),
            Form::ImportRecord(f) => Some(&f.pp_ctx),
            Form::ExportRecord(f) => Some(&f.pp_ctx),
            Form::SsrDefinition(f) => Some(&f.pp_ctx),
        }
    }
}

pub type ModuleAttributeId = Idx<ModuleAttribute>;
pub type IncludeAttributeId = Idx<IncludeAttribute>;
pub type FunctionClauseId = Idx<FunctionClause>;
pub type DefineId = Idx<Define>;
pub type PPDirectiveId = Idx<PPDirective>;
pub type PPConditionId = Idx<PPCondition>;
pub type ExportId = Idx<Export>;
pub type ImportId = Idx<Import>;
pub type TypeExportId = Idx<TypeExport>;
pub type BehaviourId = Idx<Behaviour>;
pub type TypeAliasId = Idx<TypeAlias>;
pub type SpecId = Idx<Spec>;
pub type CallbackId = Idx<Callback>;
pub type OptionalCallbacksId = Idx<OptionalCallbacks>;
pub type RecordId = Idx<Record>;
pub type AttributeId = Idx<Attribute>;
pub type ModuleDocAttributeId = Idx<ModuleDocAttribute>;
pub type ModuleDocMetadataAttributeId = Idx<ModuleDocMetadataAttribute>;
pub type DocAttributeId = Idx<DocAttribute>;
pub type DocMetadataAttributeId = Idx<DocMetadataAttribute>;
pub type CompileOptionId = Idx<CompileOption>;
pub type RecordFieldId = Idx<RecordField>;
pub type FaEntryId = Idx<FaEntry>;
pub type NameEntryId = Idx<NameEntry>;
pub type DeprecatedAttributeId = Idx<DeprecatedAttribute>;
pub type ImportRecordId = Idx<ImportRecord>;
pub type ExportRecordId = Idx<ExportRecord>;
pub type FeatureAttributeId = Idx<FeatureAttribute>;
pub type SsrDefinitionId = Idx<SsrDefinition>;
pub type ConditionEnvId = Idx<ConditionEnv>;

/// Macro environment at a point in the file (delta-based)
#[derive(Debug, Clone, Eq, PartialEq, Default)]
pub struct ConditionEnv {
    pub parent: Option<ConditionEnvId>,
    /// Macros defined since parent
    pub defines_delta: Vec<Name>,
    /// Macros undefined since parent
    pub undefs_delta: Vec<Name>,
    /// The preprocessor directive that caused this ConditionEnv to be created
    pub directive: Option<PPDirectiveId>,
    /// If the directive is `-include`, or `-include_lib` the resolved include.
    /// This is filled in after the form list is created.
    pub resolved_include: Option<FileId>,
}

/// Replaces Option<PPConditionId> in form structs
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct FormPPContext {
    pub condition: Option<PPConditionId>,
    pub env: ConditionEnvId,
}

impl FormPPContext {
    /// Backward compatibility helper
    pub fn cond(&self) -> Option<PPConditionId> {
        self.condition
    }
}

/// Result of evaluating a preprocessor condition
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum PPConditionResult {
    Active,
    Inactive,
    Unknown, // For unsupported -if(Expr)
}

impl Index<ModuleAttributeId> for FormList {
    type Output = ModuleAttribute;

    fn index(&self, index: ModuleAttributeId) -> &Self::Output {
        &self.data.module_attribute[index]
    }
}

impl Index<IncludeAttributeId> for FormList {
    type Output = IncludeAttribute;

    fn index(&self, index: IncludeAttributeId) -> &Self::Output {
        &self.data.includes[index]
    }
}

impl Index<FunctionClauseId> for FormList {
    type Output = FunctionClause;

    fn index(&self, index: FunctionClauseId) -> &Self::Output {
        &self.data.function_clauses[index]
    }
}

impl Index<DefineId> for FormList {
    type Output = Define;

    fn index(&self, index: DefineId) -> &Self::Output {
        &self.data.defines[index]
    }
}

impl Index<PPDirectiveId> for FormList {
    type Output = PPDirective;

    fn index(&self, index: PPDirectiveId) -> &Self::Output {
        &self.data.pp_directives[index]
    }
}

impl Index<PPConditionId> for FormList {
    type Output = PPCondition;

    fn index(&self, index: PPConditionId) -> &Self::Output {
        &self.data.pp_conditions[index]
    }
}

impl Index<ExportId> for FormList {
    type Output = Export;

    fn index(&self, index: ExportId) -> &Self::Output {
        &self.data.exports[index]
    }
}

impl Index<ImportId> for FormList {
    type Output = Import;

    fn index(&self, index: ImportId) -> &Self::Output {
        &self.data.imports[index]
    }
}

impl Index<TypeExportId> for FormList {
    type Output = TypeExport;

    fn index(&self, index: TypeExportId) -> &Self::Output {
        &self.data.type_exports[index]
    }
}

impl Index<BehaviourId> for FormList {
    type Output = Behaviour;

    fn index(&self, index: BehaviourId) -> &Self::Output {
        &self.data.behaviours[index]
    }
}

impl Index<TypeAliasId> for FormList {
    type Output = TypeAlias;

    fn index(&self, index: TypeAliasId) -> &Self::Output {
        &self.data.type_aliases[index]
    }
}

impl Index<SpecId> for FormList {
    type Output = Spec;

    fn index(&self, index: SpecId) -> &Self::Output {
        &self.data.specs[index]
    }
}

impl Index<CallbackId> for FormList {
    type Output = Callback;

    fn index(&self, index: CallbackId) -> &Self::Output {
        &self.data.callbacks[index]
    }
}

impl Index<OptionalCallbacksId> for FormList {
    type Output = OptionalCallbacks;

    fn index(&self, index: OptionalCallbacksId) -> &Self::Output {
        &self.data.optional_callbacks[index]
    }
}

impl Index<RecordId> for FormList {
    type Output = Record;

    fn index(&self, index: RecordId) -> &Self::Output {
        &self.data.records[index]
    }
}

impl Index<AttributeId> for FormList {
    type Output = Attribute;

    fn index(&self, index: AttributeId) -> &Self::Output {
        &self.data.attributes[index]
    }
}

impl Index<ModuleDocAttributeId> for FormList {
    type Output = ModuleDocAttribute;

    fn index(&self, index: ModuleDocAttributeId) -> &Self::Output {
        &self.data.moduledoc_attributes[index]
    }
}

impl Index<ModuleDocMetadataAttributeId> for FormList {
    type Output = ModuleDocMetadataAttribute;

    fn index(&self, index: ModuleDocMetadataAttributeId) -> &Self::Output {
        &self.data.moduledoc_metadata_attributes[index]
    }
}

impl Index<DocAttributeId> for FormList {
    type Output = DocAttribute;

    fn index(&self, index: DocAttributeId) -> &Self::Output {
        &self.data.doc_attributes[index]
    }
}

impl Index<DocMetadataAttributeId> for FormList {
    type Output = DocMetadataAttribute;

    fn index(&self, index: DocMetadataAttributeId) -> &Self::Output {
        &self.data.doc_metadata_attributes[index]
    }
}

impl Index<FeatureAttributeId> for FormList {
    type Output = FeatureAttribute;

    fn index(&self, index: FeatureAttributeId) -> &Self::Output {
        &self.data.feature_attributes[index]
    }
}

impl Index<CompileOptionId> for FormList {
    type Output = CompileOption;

    fn index(&self, index: CompileOptionId) -> &Self::Output {
        &self.data.compile_options[index]
    }
}

impl Index<RecordFieldId> for FormList {
    type Output = RecordField;

    fn index(&self, index: RecordFieldId) -> &Self::Output {
        &self.data.record_fields[index]
    }
}

impl Index<FaEntryId> for FormList {
    type Output = FaEntry;

    fn index(&self, index: FaEntryId) -> &Self::Output {
        &self.data.fa_entries[index]
    }
}

impl Index<DeprecatedAttributeId> for FormList {
    type Output = DeprecatedAttribute;

    fn index(&self, index: DeprecatedAttributeId) -> &Self::Output {
        &self.data.deprecates[index]
    }
}

impl Index<SsrDefinitionId> for FormList {
    type Output = SsrDefinition;

    fn index(&self, index: SsrDefinitionId) -> &Self::Output {
        &self.data.ssr_definitions[index]
    }
}

impl Index<NameEntryId> for FormList {
    type Output = NameEntry;

    fn index(&self, index: NameEntryId) -> &Self::Output {
        &self.data.name_entries[index]
    }
}

impl Index<ImportRecordId> for FormList {
    type Output = ImportRecord;

    fn index(&self, index: ImportRecordId) -> &Self::Output {
        &self.data.record_imports[index]
    }
}

impl Index<ExportRecordId> for FormList {
    type Output = ExportRecord;

    fn index(&self, index: ExportRecordId) -> &Self::Output {
        &self.data.record_exports[index]
    }
}

/// -module
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ModuleAttribute {
    pub name: Name,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::ModuleAttribute>,
}

/// -include and -include_lib
#[derive(Debug, Clone, Eq, PartialEq)]
pub enum IncludeAttribute {
    Include {
        path: SmolStr,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::PpInclude>,
    },
    IncludeLib {
        path: SmolStr,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::PpIncludeLib>,
    },
}

impl IncludeAttribute {
    pub fn form_id(&self) -> FormId<ast::Form> {
        match self {
            IncludeAttribute::Include { form_id, .. } => form_id.upcast(),
            IncludeAttribute::IncludeLib { form_id, .. } => form_id.upcast(),
        }
    }

    pub fn path(&self) -> &SmolStr {
        match self {
            IncludeAttribute::Include { path, .. } => path,
            IncludeAttribute::IncludeLib { path, .. } => path,
        }
    }

    pub fn resolve(&self, ctx: &IncludeCtx<'_>) -> Option<FileId> {
        match self {
            IncludeAttribute::Include { path, .. } => ctx.resolve_include(path),
            IncludeAttribute::IncludeLib { path, .. } => ctx.resolve_include_lib(path),
        }
    }

    pub fn pp_ctx(&self) -> &FormPPContext {
        match self {
            IncludeAttribute::Include { pp_ctx, .. } => pp_ctx,
            IncludeAttribute::IncludeLib { pp_ctx, .. } => pp_ctx,
        }
    }

    pub fn range(&self, db: &dyn DefDatabase, file_id: FileId) -> TextRange {
        self.form_id().get_ast(db, file_id).syntax().text_range()
    }

    pub fn file_range(&self, db: &dyn DefDatabase, file_id: FileId) -> TextRange {
        let form = self.form_id().get_ast(db, file_id);
        match form {
            ast::Form::PreprocessorDirective(ast::PreprocessorDirective::PpInclude(pp_include)) => {
                pp_include
                    .include_range()
                    .unwrap_or_else(|| pp_include.text_range())
            }
            ast::Form::PreprocessorDirective(ast::PreprocessorDirective::PpIncludeLib(
                pp_include_lib,
            )) => pp_include_lib
                .include_range()
                .unwrap_or_else(|| pp_include_lib.text_range()),
            _ => form.syntax().text_range(),
        }
    }
}

/// -deprecated
#[derive(Debug, Clone, Eq, PartialEq)]
pub enum DeprecatedAttribute {
    Module {
        pp_ctx: FormPPContext,
        form_id: FormId<ast::DeprecatedAttribute>,
    },
    Fa {
        fa: DeprecatedFa,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::DeprecatedAttribute>,
    },
    Fas {
        fas: Vec<DeprecatedFa>,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::DeprecatedAttribute>,
    },
}

impl DeprecatedAttribute {
    pub fn form_id(&self) -> &FormId<ast::DeprecatedAttribute> {
        match self {
            DeprecatedAttribute::Module { form_id, .. } => form_id,
            DeprecatedAttribute::Fa { form_id, .. } => form_id,
            DeprecatedAttribute::Fas { form_id, .. } => form_id,
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct DeprecatedFa {
    pub name: Name,
    pub arity: Option<u32>,
    pub desc: Option<DeprecatedDesc>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub enum DeprecatedDesc {
    Str(SmolStr),
    Atom(SmolStr),
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub enum ParamName {
    Name(Name),
    Default(Name),
}

impl fmt::Display for ParamName {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            ParamName::Name(name) => fmt::Display::fmt(name, f),
            ParamName::Default(name) => fmt::Display::fmt(name, f),
        }
    }
}

impl Deref for ParamName {
    type Target = str;

    fn deref(&self) -> &Self::Target {
        match self {
            ParamName::Name(name) => name,
            ParamName::Default(name) => name,
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct FunctionClause {
    pub name: NameArity,
    pub param_names: Vec<ParamName>,
    pub is_macro: bool,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::FunDecl>,
    pub separator: Option<(ast::ClauseSeparator, TextRange)>,
}

/// -define, -undef, -include, and -include_lib
///
/// These form a stack we can use for macro resolution
#[derive(Debug, Clone, Eq, PartialEq)]
pub enum PPDirective {
    Define(DefineId),
    Undef {
        name: Name,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::PpUndef>,
    },
    Include(IncludeAttributeId),
}

impl PPDirective {
    pub fn as_include(&self) -> Option<IncludeAttributeId> {
        match self {
            PPDirective::Define(_) => None,
            PPDirective::Undef { .. } => None,
            PPDirective::Include(idx) => Some(*idx),
        }
    }

    pub fn as_define(&self) -> Option<DefineId> {
        match self {
            PPDirective::Define(idx) => Some(*idx),
            PPDirective::Undef { .. } => None,
            PPDirective::Include(_) => None,
        }
    }

    pub fn form_id(&self, form_list: &FormList) -> FormId<ast::Form> {
        match self {
            PPDirective::Define(define) => form_list[*define].form_id.upcast(),
            PPDirective::Undef { form_id, .. } => form_id.upcast(),
            PPDirective::Include(include) => form_list[*include].form_id(),
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Define {
    pub name: MacroName,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::PpDefine>,
}

/// -ifdef, -ifndef, -elsif, -end, and -endif
///
/// Every form has an index into a pre-processor condition
/// it was defined in. This can be evaluated to understand if
/// the form is "active" or not.
/// -elif, -else, and -endif conditions refer to the previous
/// -elif, -if, -ifdef, or -ifndef. Evaluating the entire preceding chain
/// can answer, if this condition is "active" or not.
#[derive(Debug, Clone, Eq, PartialEq)]
pub enum PPCondition {
    Ifdef {
        pp_ctx: FormPPContext,
        name: Name,
        form_id: FormId<ast::PpIfdef>,
    },
    Ifndef {
        pp_ctx: FormPPContext,
        name: Name,
        form_id: FormId<ast::PpIfndef>,
    },
    If {
        pp_ctx: FormPPContext,
        form_id: FormId<ast::PpIf>,
    },
    Else {
        prev: PPConditionId,
        form_id: FormId<ast::PpElse>,
    },
    Elif {
        prev: PPConditionId,
        form_id: FormId<ast::PpElif>,
    },
    Endif {
        prev: PPConditionId,
        form_id: FormId<ast::PpEndif>,
    },
}

impl PPCondition {
    pub fn form_id(&self) -> FormId<ast::Form> {
        match self {
            PPCondition::Ifdef { form_id, .. } => form_id.upcast(),
            PPCondition::Ifndef { form_id, .. } => form_id.upcast(),
            PPCondition::If { form_id, .. } => form_id.upcast(),
            PPCondition::Else { form_id, .. } => form_id.upcast(),
            PPCondition::Elif { form_id, .. } => form_id.upcast(),
            PPCondition::Endif { form_id, .. } => form_id.upcast(),
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Export {
    pub entries: IdxRange<FaEntry>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::ExportAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Import {
    pub from: Name,
    pub entries: IdxRange<FaEntry>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::ImportAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct TypeExport {
    pub entries: IdxRange<FaEntry>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::ExportTypeAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Behaviour {
    pub name: Name,
    /// Whether the original source used the American spelling `-behavior`.
    pub is_american_spelling: bool,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::BehaviourAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub enum TypeAlias {
    Regular {
        name: NameArity,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::TypeAlias>,
    },
    Nominal {
        name: NameArity,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::Nominal>,
    },
    Opaque {
        name: NameArity,
        pp_ctx: FormPPContext,
        form_id: FormId<ast::Opaque>,
    },
}

impl TypeAlias {
    pub fn form_id(&self) -> FormId<ast::Form> {
        match self {
            TypeAlias::Regular { form_id, .. } => form_id.upcast(),
            TypeAlias::Nominal { form_id, .. } => form_id.upcast(),
            TypeAlias::Opaque { form_id, .. } => form_id.upcast(),
        }
    }

    pub fn name(&self) -> &NameArity {
        match self {
            TypeAlias::Regular { name, .. } => name,
            TypeAlias::Nominal { name, .. } => name,
            TypeAlias::Opaque { name, .. } => name,
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Spec {
    pub name: NameArity,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::Spec>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Callback {
    pub name: NameArity,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::Callback>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct OptionalCallbacks {
    pub entries: IdxRange<FaEntry>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::OptionalCallbacksAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Record {
    pub name: Name,
    pub fields: IdxRange<RecordField>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::RecordDecl>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct CompileOption {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::CompileOptionsAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct SsrDefinition {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::SsrDefinition>,
}

// ---------------------------------------------------------------------
// Wild attribute and HIR specializations of it

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Attribute {
    pub name: Name,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::WildAttribute>,
}

impl Attribute {
    pub fn name_range(&self, db: &dyn DefDatabase, file_id: FileId) -> Option<TextRange> {
        Some(
            self.form_id
                .get_ast(db, file_id)
                .name()?
                .syntax()
                .text_range(),
        )
    }
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ModuleDocAttribute {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::WildAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ModuleDocMetadataAttribute {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::WildAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct DocAttribute {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::WildAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct DocMetadataAttribute {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::WildAttribute>,
}

// ---------------------------------------------------------------------

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct FeatureAttribute {
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::FeatureAttribute>,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct RecordField {
    pub name: Name,
    pub idx: u32,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct FaEntry {
    pub name: NameArity,
    pub idx: u32,
}

/// Entry in an import_record/export_record list (plain name, no arity)
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct NameEntry {
    pub name: Name,
    pub idx: u32,
}

/// -import_record(Module, [Name1, Name2]).
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ImportRecord {
    pub from: Name,
    pub entries: IdxRange<NameEntry>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::ImportRecordAttribute>,
}

/// -export_record([Name1, Name2]).
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ExportRecord {
    pub entries: IdxRange<NameEntry>,
    pub pp_ctx: FormPPContext,
    pub form_id: FormId<ast::ExportRecordAttribute>,
}
