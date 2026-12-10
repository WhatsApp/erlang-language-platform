/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::error::Error;
use std::panic::RefUnwindSafe;
use std::sync::Arc;

use anyhow::Result;
use call_hierarchy::CallItem;
use diagnostics::AdhocSemanticDiagnostics;
use diagnostics::Diagnostic;
use diagnostics::DiagnosticsConfig;
use diagnostics::DiagnosticsTrigger;
use diagnostics::LabeledDiagnostics;
use diagnostics::RemoveElpReported;
use diagnostics_collection::DiagnosticCollection;
use elp_eqwalizer::ast::Pos;
use elp_ide_assists::Assist;
use elp_ide_assists::AssistConfig;
use elp_ide_assists::AssistId;
use elp_ide_assists::AssistKind;
use elp_ide_assists::AssistResolveStrategy;
use elp_ide_completion::Completion;
use elp_ide_db::Eqwalizer;
use elp_ide_db::EqwalizerDatabase;
use elp_ide_db::EqwalizerDiagnostics;
use elp_ide_db::ErlAstDatabase;
use elp_ide_db::Includes;
use elp_ide_db::LineIndex;
use elp_ide_db::LineIndexDatabase;
use elp_ide_db::RootDatabase;
use elp_ide_db::assists::AssistContextDiagnostic;
use elp_ide_db::assists::AssistUserInput;
use elp_ide_db::common_test::CommonTestInfo;
use elp_ide_db::docs::Doc;
use elp_ide_db::elp_base_db::AbsPathBuf;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileKind;
use elp_ide_db::elp_base_db::FilePosition;
use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::elp_base_db::FileSource;
use elp_ide_db::elp_base_db::IncludeFileIndex;
use elp_ide_db::elp_base_db::LineEndings;
use elp_ide_db::elp_base_db::ModuleIndex;
use elp_ide_db::elp_base_db::ModuleName;
use elp_ide_db::elp_base_db::Project;
use elp_ide_db::elp_base_db::RootQueryDb;
use elp_ide_db::elp_base_db::SourceDatabase;
use elp_ide_db::elp_base_db::VfsPath;
use elp_ide_db::elp_base_db::Workspace;
use elp_ide_db::elp_base_db::file_source;
use elp_ide_db::elp_base_db::module_name;
use elp_ide_db::elp_base_db::salsa;
use elp_ide_db::eqwalizer::type_references;
use elp_ide_db::erlang_service::ParseResult;
use elp_ide_db::find_best_token;
use elp_ide_db::memory_usage::Bytes;
use elp_ide_db::rename::RenameError;
use elp_ide_db::source_change::SourceChange;
use elp_project_model::AppName;
use elp_project_model::AppType;
use elp_syntax::AstNode;
use elp_syntax::SmolStr;
use elp_syntax::SyntaxKind;
use elp_syntax::algo::ancestors_at_offset;
use elp_syntax::ast;
use elp_syntax::label::Label;
use elp_types_db::eqwalizer;
use elp_types_db::eqwalizer::types::Type;
use expand_macro::ExpandedMacro;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use handlers::get_docs;
use handlers::goto_definition;
use handlers::goto_implementation;
use handlers::goto_type_definition;
use handlers::references;
use hir::DefMap;
use hir::File;
use hir::FormList;
use hir::Module;
use hir::Semantic;
use hir::db::DefDatabase;
use navigation_target::ToNav;
use rayon::prelude::*;

mod annotations;
mod call_hierarchy;
mod codemod_helpers;
mod common_test;
mod doc_links;
mod document_symbols;
mod expand_macro;
mod expanded_host;
mod extend_selection;
mod folding_ranges;
mod format_string;
mod handlers;
mod hover;
mod inlay_hints;
mod navigation_target;
mod rename;
mod runnables;
mod signature_help;
mod syntax_highlighting;

#[cfg(test)]
mod fixture;
#[cfg(test)]
mod tests;

pub mod diagnostics;
pub mod diagnostics_collection;
pub mod diff;
mod highlight_related;
// @fb-only: pub mod meta_only;

pub use annotations::Annotation;
pub use annotations::AnnotationKind;
pub use annotations::LinkKind;
pub use codemod_helpers::FunctionMatch;
pub use codemod_helpers::MFA;
pub use common_test::GroupName;
pub use doc_links::DocLink;
pub use doc_links::module_doc_link;
pub use document_symbols::DocumentSymbol;
pub use elp_ide_assists;
pub use elp_ide_completion;
pub use elp_ide_db;
pub use elp_ide_db::erlang_service;
pub use elp_syntax::TextRange;
pub use elp_syntax::TextSize;
pub use expanded_host::ExpandedAnalysis;
pub use expanded_host::ExpandedAnalysisHost;
pub use expanded_host::HostCleanupGuard;
pub use expanded_host::SourceHost;
pub use folding_ranges::FoldingRange;
pub use folding_ranges::FoldingRangeKind;
pub use handlers::references::ReferenceSearchResult;
pub use highlight_related::HighlightedRange;
pub use hover::HoverAction;
pub use hover::HoverActionsConfig;
pub use inlay_hints::InlayHint;
pub use inlay_hints::InlayHintLabel;
pub use inlay_hints::InlayHintLabelPart;
pub use inlay_hints::InlayHintsConfig;
pub use inlay_hints::InlayKind;
pub use inlay_hints::InlayTooltip;
pub use navigation_target::NavigationTarget;
pub use runnables::Runnable;
pub use runnables::RunnableKind;
pub use signature_help::SignatureHelp;
pub use syntax_highlighting::HighlightConfig;
pub use syntax_highlighting::HlRange;
pub use syntax_highlighting::tags::Highlight;
pub use syntax_highlighting::tags::HlMod;
pub use syntax_highlighting::tags::HlMods;
pub use syntax_highlighting::tags::HlTag;

pub type Cancellable<T> = Result<T, salsa::Cancelled>;

/// Sort items by size in descending order (biggest first).
/// This reduces the long-tail effect when processing items in parallel,
/// by ensuring the largest (and typically slowest) items start processing first
/// (LPT scheduling).
pub fn sort_by_size_descending<T>(items: &mut [T], get_size: impl Fn(&T) -> usize) {
    items.sort_by_key(|item| std::cmp::Reverse(get_size(item)));
}

/// Distribute items across chunks using round-robin for balanced parallel processing.
/// After sorting by size descending, this ensures large items are spread evenly
/// across chunks rather than concentrated in one.
pub fn distribute_round_robin<T>(items: Vec<T>, num_chunks: usize) -> Vec<Vec<T>> {
    let num_chunks = num_chunks.max(1);
    let mut chunks: Vec<Vec<T>> = (0..num_chunks).map(|_| Vec::new()).collect();
    for (i, item) in items.into_iter().enumerate() {
        chunks[i % num_chunks].push(item);
    }
    chunks
}

/// Info associated with a text range.
#[derive(Debug)]
pub struct RangeInfo<T> {
    pub range: TextRange,
    pub info: T,
}

impl<T> RangeInfo<T> {
    pub fn new(range: TextRange, info: T) -> RangeInfo<T> {
        RangeInfo { range, info }
    }
}

/// `AnalysisHost` stores the current state of the world.
#[derive(Debug, Default)]
pub struct AnalysisHost {
    db: RootDatabase,
}

#[derive(Debug)]
pub struct DocResult {
    pub doc: Option<Doc>,
    pub token_kind: SyntaxKind,
    pub token_text: String,
    pub token_range: FileRange,
}

impl AnalysisHost {
    /// Returns a snapshot of the current state, which you can query for
    /// semantic information.
    pub fn analysis(&self) -> Analysis {
        Analysis {
            db: self.db.snapshot(),
        }
    }

    /// Trigger cancellations on all Analysis forked from the current database
    pub fn request_cancellation(&mut self) {
        self.db.request_cancellation();
    }

    pub fn raw_database(&self) -> &RootDatabase {
        &self.db
    }
    pub fn raw_database_mut(&mut self) -> &mut RootDatabase {
        &mut self.db
    }

    /// Replaces the text of `file_id`, keeping its line endings.
    pub fn set_file_text(&mut self, file_id: FileId, text: Arc<str>) {
        let file = self.db.file(file_id);
        let line_endings = file.line_endings(&self.db);
        file.set_contents(&mut self.db, Some((text, line_endings)));
    }

    /// NB: this clears the database
    pub fn per_query_memory_usage(&mut self) -> Vec<(String, Bytes, usize)> {
        self.db.per_query_memory_usage()
    }

    pub fn new(db: RootDatabase) -> AnalysisHost {
        AnalysisHost { db }
    }
}

struct SourceAnalysis<'db> {
    db: &'db (dyn LineIndexDatabase + RefUnwindSafe),
}

impl SourceAnalysis<'_> {
    fn with_source<F, T>(&self, f: F) -> Cancellable<T>
    where
        F: FnOnce(&(dyn LineIndexDatabase + RefUnwindSafe)) -> T + std::panic::UnwindSafe,
    {
        salsa::Cancelled::catch(|| f(self.db))
    }

    fn project(&self, file_id: FileId) -> Cancellable<Option<Project>> {
        // Context for T171541590
        let _ = stdx::panic_context::enter(format!("\nproject: {file_id:?}"));
        self.with_source(|db| Some(db.file_app(file_id)?.project(db)))
    }

    fn project_root(&self, file_id: FileId) -> Cancellable<Option<AbsPathBuf>> {
        self.with_source(|db| {
            // Context for T171541590
            let _ = stdx::panic_context::enter(format!("\nproject_root: {file_id:?}"));
            let project = db.file_app(file_id)?.project(db);
            Some(project.root_dir(db).to_path_buf())
        })
    }

    fn module_name(&self, file_id: FileId) -> Cancellable<Option<ModuleName>> {
        self.with_source(|db| module_name(db, file_id))
    }

    fn module_index(&self, project: Project) -> Cancellable<Arc<ModuleIndex>> {
        self.with_source(|db| db.module_index(project))
    }

    fn include_file_index(&self, project: Project) -> Cancellable<Arc<IncludeFileIndex>> {
        self.with_source(|db| db.include_file_index(project))
    }

    fn module_file_id(&self, project: Project, module: &str) -> Cancellable<Option<FileId>> {
        self.with_source(|db| db.module_index(project).file_for_module(module))
    }

    fn file_text(&self, file_id: FileId) -> Cancellable<Arc<str>> {
        self.with_source(|db| db.file(file_id).text(db).clone())
    }

    fn file_path(&self, file_id: FileId) -> VfsPath {
        self.db.file(file_id).path(self.db).clone()
    }

    fn file_app_name(&self, file_id: FileId) -> Cancellable<Option<AppName>> {
        self.with_source(|db| db.file_app_name(file_id))
    }

    fn file_app_type(&self, file_id: FileId) -> Cancellable<Option<AppType>> {
        self.with_source(|db| db.file_app_type(file_id))
    }

    fn file_kind(&self, file_id: FileId) -> Cancellable<FileKind> {
        self.with_source(|db| db.file_kind(file_id))
    }

    fn line_index(&self, file_id: FileId) -> Cancellable<Arc<LineIndex>> {
        self.with_source(|db| db.file_line_index(file_id))
    }
}

/// Analysis is a snapshot of a world state at a moment in time. It is the main
/// entry point for asking semantic information about the world. When the world
/// state is advanced through `AnalysisHost`, all existing
/// `Analysis` are canceled (most method return `Err(Canceled)`).
#[derive(Debug)]
pub struct Analysis {
    db: RootDatabase,
}

// As a general design guideline, `Analysis` API are intended to be independent
// from the language server protocol. That is, when exposing some functionality
// we should think in terms of "what API makes most sense" and not in terms of
// "what types LSP uses". We have at least 2 consumers of the API - LSP and CLI
impl Analysis {
    fn source_analysis(&self) -> SourceAnalysis<'_> {
        SourceAnalysis { db: &self.db }
    }

    /// Gets the file's `LineIndex`: data structure to convert between absolute
    /// offsets and line/column representation.
    pub fn line_index(&self, file_id: FileId) -> Cancellable<Arc<LineIndex>> {
        self.source_analysis().line_index(file_id)
    }

    /// Computes the set of ELP-native diagnostics for the given file.
    pub fn native_diagnostics(
        &self,
        config: &DiagnosticsConfig,
        trigger: &DiagnosticsTrigger,
        adhoc_semantic_diagnostics: &Vec<&dyn AdhocSemanticDiagnostics>,
        file_id: FileId,
    ) -> Cancellable<LabeledDiagnostics> {
        self.with_db(|db| {
            diagnostics::native_diagnostics(
                db,
                config,
                trigger,
                adhoc_semantic_diagnostics,
                file_id,
            )
        })
    }

    pub fn should_eqwalize(&self, file_id: FileId) -> Cancellable<bool> {
        let is_in_app = self.file_app_type(file_id).ok() == Some(Some(AppType::Project));
        Ok(is_in_app && self.is_eqwalizer_enabled(file_id)?)
    }

    /// Computes the set of eqwalizer diagnostics for the given files,
    /// including checking for disabled. Returns standard diagnostics.
    pub fn eqwalizer_diagnostics_for_file(
        &self,
        file_id: FileId,
    ) -> Cancellable<Option<Vec<Diagnostic>>> {
        self.with_db(|db| diagnostics::eqwalizer_diagnostics(db, file_id))
    }

    /// Computes the set of eqwalizer diagnostics for the given project and files,
    /// including checking for disabled. Returns standard diagnostics.
    #[allow(clippy::type_complexity)]
    pub fn eqwalizer_diagnostics_by_project(
        &self,
        project: Project,
        file_ids: Vec<FileId>,
        max_tasks: usize,
    ) -> Cancellable<Option<Vec<(FileId, Vec<Diagnostic>)>>> {
        self.with_db(|db| {
            let files_count = file_ids.len();
            if files_count == 0 {
                return Some(Vec::new());
            }
            // Sort biggest modules first to reduce long-tail in parallel processing
            let mut file_ids = file_ids;
            sort_by_size_descending(&mut file_ids, |id| db.file(*id).text(db).len());
            // Round-robin distribute sorted files across chunks for balanced workload
            let chunks = distribute_round_robin(file_ids, max_tasks.min(files_count));
            let diagnostics = chunks
                .into_iter()
                .par_bridge()
                .map_with(self.clone(), move |analysis, chunk| {
                    analysis
                        .eqwalizer_diagnostics(project, chunk)
                        .unwrap_or(Arc::new(EqwalizerDiagnostics::default()))
                })
                .fold(EqwalizerDiagnostics::default, |acc, output| {
                    acc.combine((*output).clone())
                })
                .reduce(EqwalizerDiagnostics::default, |acc, other| {
                    acc.combine(other)
                });
            diagnostics::to_standard_diagnostics(db, project, diagnostics)
        })
    }

    /// Computes the set of eqwalizer diagnostics for the given files,
    /// without checking if disabled. Returns EqwalizerDiagnostics
    pub fn eqwalizer_diagnostics(
        &self,
        project: Project,
        file_ids: Vec<FileId>,
    ) -> Cancellable<Arc<EqwalizerDiagnostics>> {
        self.with_db(|db| {
            elp_ide_db::eqwalizer::eqwalizer_diagnostics_by_project(db, project, file_ids)
        })
    }

    pub fn eqwalizer_stats(
        &self,
        project: Project,
        file_id: FileId,
    ) -> Cancellable<Option<Vec<Diagnostic>>> {
        self.with_db(|db| diagnostics::eqwalizer_stats(db, project, file_id))
    }

    pub fn type_at_position(
        &self,
        range: FileRange,
    ) -> Cancellable<Option<Arc<(eqwalizer::types::Type, FileRange)>>> {
        self.with_db(|db| db.type_at_position(range))
    }

    #[allow(clippy::type_complexity)]
    pub fn types_for_file(&self, file_id: FileId) -> Cancellable<Option<Arc<Vec<(Pos, Type)>>>> {
        self.with_db(|db| db.types_for_file(file_id))
    }

    pub fn type_references(
        &self,
        file_id: FileId,
        ty: &eqwalizer::types::Type,
    ) -> Cancellable<Vec<(SmolStr, FileRange)>> {
        self.with_db(|db| type_references(db, file_id, ty))
    }

    /// Computes Common Test info for the given file.
    pub fn ct_info(&self, file_id: FileId) -> Cancellable<Arc<CommonTestInfo>> {
        self.with_db(|db| diagnostics::ct_info(db, file_id))
    }

    /// Computes the set of parse server diagnostics for the given file.
    pub fn erlang_service_diagnostics(
        &self,
        file_id: FileId,
        config: &DiagnosticsConfig,
        remove_elp_reported: RemoveElpReported,
    ) -> Cancellable<Vec<(FileId, LabeledDiagnostics)>> {
        self.with_db(|db| {
            diagnostics::erlang_service_diagnostics(db, file_id, config, remove_elp_reported)
        })
    }

    /// Low-level access to eqwalizer
    pub fn eqwalizer(&self) -> &Eqwalizer {
        self.db.eqwalizer()
    }

    /// eqwalizer is enabled if:
    /// - the app (the module belongs to) has `.eqwalizer` marker in the roof
    /// - or the module has `-typing([eqwalizer]).` pragma
    /// - or the whole project has `enable_all=true` in its `.elp.toml` file
    pub fn is_eqwalizer_enabled(&self, file_id: FileId) -> Cancellable<bool> {
        self.with_db(|db| db.is_eqwalizer_enabled(file_id))
    }

    /// ETF for the module's abstract forms
    pub fn module_ast(&self, file_id: FileId) -> Cancellable<Arc<ParseResult>> {
        self.with_db(|db| db.module_ast(file_id))
    }

    pub fn project(&self, file_id: FileId) -> Cancellable<Option<Project>> {
        self.source_analysis().project(file_id)
    }

    /// The loaded projects, without the OTP projects lowering adds after them:
    /// those that are their own OTP project.
    pub fn projects(&self) -> Cancellable<Vec<Project>> {
        self.with_db(|db| {
            Workspace::get(db)
                .projects(db)
                .iter()
                .copied()
                .filter(|&project| project.otp(db) != Some(project))
                .collect()
        })
    }

    /// The root of the project of the file's app, if it has one.
    pub fn project_root(&self, file_id: FileId) -> Cancellable<Option<AbsPathBuf>> {
        self.source_analysis().project_root(file_id)
    }

    /// Returns module name
    pub fn module_name(&self, file_id: FileId) -> Cancellable<Option<ModuleName>> {
        self.source_analysis().module_name(file_id)
    }

    pub fn module_index(&self, project: Project) -> Cancellable<Arc<ModuleIndex>> {
        self.source_analysis().module_index(project)
    }

    /// The header files of a project. They have no `ModuleIndex` entry, so this
    /// is the only way to enumerate them.
    pub fn include_file_index(&self, project: Project) -> Cancellable<Arc<IncludeFileIndex>> {
        self.source_analysis().include_file_index(project)
    }

    pub fn module_file_id(&self, project: Project, module: &str) -> Cancellable<Option<FileId>> {
        self.source_analysis().module_file_id(project, module)
    }

    pub fn expand_macro(&self, position: FilePosition) -> Cancellable<Option<ExpandedMacro>> {
        self.with_db(|db| expand_macro::expand_macro(db, position))
    }

    /// Selects the next syntactic nodes encompassing the range.
    pub fn extend_selection(&self, frange: FileRange) -> Cancellable<TextRange> {
        self.with_db(|db| extend_selection::extend_selection(db, frange))
    }

    /// Returns a list of symbols in the file. Useful to draw a
    /// file outline.
    pub fn document_symbols(&self, file_id: FileId) -> Cancellable<Vec<DocumentSymbol>> {
        self.with_db(|db| document_symbols::document_symbols(db, file_id))
    }

    /// Returns the contents of a file
    pub fn file_text(&self, file_id: FileId) -> Cancellable<Arc<str>> {
        self.source_analysis().file_text(file_id)
    }

    // Reading an input is never cancelled.

    pub fn file_path(&self, file_id: FileId) -> VfsPath {
        self.source_analysis().file_path(file_id)
    }

    pub fn file_exists(&self, file_id: FileId) -> bool {
        self.db.file(file_id).exists(&self.db)
    }

    pub fn line_endings(&self, file_id: FileId) -> LineEndings {
        self.db.file(file_id).line_endings(&self.db)
    }

    /// Returns the app_type for a file
    pub fn file_app_name(&self, file_id: FileId) -> Cancellable<Option<AppName>> {
        self.source_analysis().file_app_name(file_id)
    }

    /// Returns the app_type for a file
    pub fn file_app_type(&self, file_id: FileId) -> Cancellable<Option<AppType>> {
        self.source_analysis().file_app_type(file_id)
    }

    /// Whether the file is one of its app's sources or extra sources, or neither.
    pub fn file_source(&self, file_id: FileId) -> Cancellable<Option<FileSource>> {
        self.with_db(|db| file_source(db, file_id))
    }

    /// Returns the FileKind for a file
    pub fn file_kind(&self, file_id: FileId) -> Cancellable<FileKind> {
        self.source_analysis().file_kind(file_id)
    }

    /// When we get a range from the client, limit it to what is in the source file
    pub fn clamp_range(&self, file_id: FileId, range: TextRange) -> Cancellable<TextRange> {
        self.with_db(|db| db.clamp_range(file_id, range))
    }

    /// When we get an offset from the client, limit it to what is in the source file
    pub fn clamp_offset(&self, file_id: FileId, offset: TextSize) -> Cancellable<TextSize> {
        self.with_db(|db| db.clamp_offset(file_id, offset))
    }

    /// Convenience function to return assists + quick fixes for diagnostics
    #[allow(clippy::too_many_arguments)]
    pub fn assists_with_fixes(
        &self,
        assist_config: &AssistConfig,
        diagnostics_config: &DiagnosticsConfig,
        adhoc_semantic_diagnostics: &Vec<&dyn AdhocSemanticDiagnostics>,
        resolve: AssistResolveStrategy,
        frange: FileRange,
        context_diagnostics: &[AssistContextDiagnostic],
        // Note: These diagnostics are from a prior snapshot.
        // We use them as a way to access the ones updated on save.
        // Eventually we should be able to access them directly
        diagnostics_collection: &DiagnosticCollection,
        user_input: Option<AssistUserInput>,
    ) -> Cancellable<Vec<Assist>> {
        let include_fixes = match &assist_config.allowed {
            Some(it) => it
                .iter()
                .any(|&it| it == AssistKind::None || it == AssistKind::QuickFix),
            None => true,
        };

        self.with_db(|db| {
            let diagnostic_assists = if include_fixes {
                diagnostics::native_diagnostics(
                    db,
                    diagnostics_config,
                    &DiagnosticsTrigger::Cli,
                    adhoc_semantic_diagnostics,
                    frange.file_id,
                )
                .iter()
                .filter_map(|it| it.fixes.clone())
                .flatten()
                .filter(|it| it.target.intersect(frange.range).is_some())
                .collect()
            } else {
                Vec::new()
            };
            let eqwalizer_assists = if include_fixes {
                diagnostics_collection
                    .eqwalizer
                    .get(&frange.file_id)
                    .iter()
                    .flat_map(|x| x.iter().filter_map(|it| it.fixes.clone()).flatten())
                    .filter(|it| it.target.intersect(frange.range).is_some())
                    .collect()
            } else {
                Vec::new()
            };
            let erlang_service_assists = if include_fixes {
                diagnostics_collection
                    .erlang_service
                    .get(&frange.file_id)
                    .iter()
                    .flat_map(|x| x.iter().filter_map(|it| it.fixes.clone()).flatten())
                    .filter(|it| it.target.intersect(frange.range).is_some())
                    .collect()
            } else {
                Vec::new()
            };
            let assists = elp_ide_assists::assists(
                db,
                assist_config,
                resolve,
                frange,
                context_diagnostics,
                user_input,
            );

            let mut res = diagnostic_assists;
            res.extend(assists);
            res.extend(eqwalizer_assists);
            res.extend(erlang_service_assists);

            res
        })
    }

    pub fn is_generated(&self, file_id: FileId) -> Cancellable<bool> {
        self.with_db(|db| db.generated_status(file_id).is_generated())
    }

    pub fn is_test_suite_or_test_helper(&self, file_id: FileId) -> Cancellable<Option<bool>> {
        self.with_db(|db| db.is_test_suite_or_test_helper(file_id))
    }

    pub fn is_otp(&self, file_id: FileId) -> Cancellable<Option<bool>> {
        self.with_db(|db| db.is_otp(file_id))
    }

    /// Validates an SSR pattern string by attempting to parse it.
    /// Returns `Ok(())` if the pattern is valid, or an error message if parsing fails.
    pub fn validate_ssr_pattern(&self, pattern: &str) -> Cancellable<Result<(), String>> {
        self.with_db(|db| {
            elp_ide_ssr::SsrRule::parse_str(db, pattern)
                .map(|_| ())
                .map_err(|e| e.to_string())
        })
    }

    /// Search symbols. Only module names are currently supported.
    pub fn symbol_search(
        &self,
        project: Project,
        query: &str,
    ) -> Cancellable<Vec<NavigationTarget>> {
        const LIMIT: i32 = 128;
        self.with_db(|db| {
            let module_index = self
                .module_index(project)
                .expect("project should have a module index");
            let mut total = 0;
            module_index
                .all_modules()
                .iter()
                .filter_map(|name: &ModuleName| {
                    if total <= LIMIT && name.as_str().contains(query) {
                        let file_id = module_index.file_for_module(name)?;
                        let module = Module {
                            file: File { file_id },
                        };
                        total += 1;
                        Some(module.to_nav(db))
                    } else {
                        None
                    }
                })
                .collect()
        })
    }

    pub fn goto_definition(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<RangeInfo<Vec<NavigationTarget>>>> {
        self.with_db(|db| goto_definition::goto_definition(db, position))
    }

    pub fn goto_implementation(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<RangeInfo<Vec<NavigationTarget>>>> {
        self.with_db(|db| goto_implementation::goto_implementation(db, position))
    }

    /// Returns the best token at `position` as `(text, kind)`, for telemetry
    /// (e.g. attributing why a goto-definition resolved to nothing). The text of
    /// string literals is omitted to avoid logging their contents; the syntax
    /// kind is always returned. `None` means there was no token at `position`.
    pub fn token_at_position(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<(Option<String>, String)>> {
        self.with_db(|db| {
            let sema = Semantic::new(db);
            let token = find_best_token(&sema, position)?;
            let kind = token.value.kind();
            let text = if kind == SyntaxKind::STRING {
                None
            } else {
                Some(token.value.text().to_string())
            };
            Some((text, format!("{kind:?}")))
        })
    }

    pub fn goto_type_definition(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<RangeInfo<Vec<NavigationTarget>>>> {
        let query_range = FileRange {
            file_id: position.file_id,
            range: TextRange::empty(position.offset),
        };
        self.with_db(|db| {
            let type_info = self.type_at_position(query_range).ok()??;
            let (ty, _range) = &*type_info;
            let refs = self
                .type_references(position.file_id, ty)
                .ok()?
                .into_iter()
                .map(|(_name, range)| range)
                .collect();
            goto_type_definition::goto_type_definition(db, position, refs)
        })
    }

    /// Returns the docs for the symbol at the given position
    pub fn get_docs_at_position(&self, position: FilePosition) -> Cancellable<Option<DocResult>> {
        self.with_db(|db| {
            let sema = hir::Semantic::new(db);
            let token = find_best_token(&sema, position)?;
            let doc = get_docs::get_doc_for_token(db, &sema, &token);
            let range = FileRange {
                file_id: token.file_id,
                range: token.value.text_range(),
            };
            let text = token.value.text().to_string();
            let kind = token.value.kind();
            Some(DocResult {
                doc,
                token_range: range,
                token_text: text,
                token_kind: kind,
            })
        })
    }

    /// Returns available hover actions (rendered as buttons)
    pub fn hover_actions(
        &self,
        position: FilePosition,
        config: &HoverActionsConfig,
    ) -> Cancellable<Vec<HoverAction>> {
        self.with_db(|db| hover::actions(db, position, config))
    }

    /// Finds all usages of the reference at point.
    pub fn find_all_refs(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<Vec<ReferenceSearchResult>>> {
        self.with_db(|db| references::find_all_refs(&Semantic::new(db), position))
    }

    pub fn completions(
        &self,
        position: FilePosition,
        trigger_character: Option<char>,
    ) -> Cancellable<Vec<Completion>> {
        self.with_db(|db| elp_ide_completion::completions(db, position, trigger_character))
    }

    pub fn resolved_includes(&self, file_id: FileId) -> Cancellable<Option<Includes>> {
        self.with_db(|db| db.resolved_includes(file_id))
    }

    /// Returns the edit required to rename the thing at the position to the new
    /// name.
    pub fn rename(
        &self,
        position: FilePosition,
        new_name: &str,
    ) -> Cancellable<Result<SourceChange, RenameError>> {
        self.with_db(|db| rename::rename(db, position, new_name))
    }

    /// Returns the set of folding ranges.
    pub fn folding_ranges(&self, file_id: FileId) -> Cancellable<Vec<FoldingRange>> {
        self.with_db(|db| folding_ranges::folding_ranges(db, file_id))
    }

    /// Computes call hierarchy candidates for the given file position.
    pub fn call_hierarchy_prepare(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<RangeInfo<Vec<NavigationTarget>>>> {
        self.with_db(|db| call_hierarchy::call_hierarchy_prepare(db, position))
    }

    /// Computes incoming calls for the given file position.
    pub fn incoming_calls(&self, position: FilePosition) -> Cancellable<Option<Vec<CallItem>>> {
        self.with_db(|db| call_hierarchy::incoming_calls(db, position))
    }

    /// Computes outgoing calls for the given file position.
    pub fn outgoing_calls(&self, position: FilePosition) -> Cancellable<Option<Vec<CallItem>>> {
        self.with_db(|db| call_hierarchy::outgoing_calls(db, position))
    }

    /// Computes parameter information at the given position.
    pub fn signature_help(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<(Vec<SignatureHelp>, Option<usize>)>> {
        self.with_db(|db| signature_help::signature_help(db, position))
    }

    /// Returns a list of the places in the file where type hints can be displayed.
    pub fn inlay_hints(
        &self,
        config: &InlayHintsConfig,
        file_id: FileId,
        range: Option<TextRange>,
    ) -> Cancellable<Vec<InlayHint>> {
        self.with_db(|db| inlay_hints::inlay_hints(db, file_id, range, config))
    }

    /// Computes syntax highlighting for the given file
    pub fn highlight(
        &self,
        file_id: FileId,
        types: Option<Arc<Vec<(Pos, Type)>>>,
        config: HighlightConfig,
    ) -> Cancellable<Vec<HlRange>> {
        self.with_db(|db| syntax_highlighting::highlight(db, file_id, types, None, config))
    }

    /// Computes all ranges to highlight for a given item in a file.
    pub fn highlight_related(
        &self,
        position: FilePosition,
    ) -> Cancellable<Option<Vec<HighlightedRange>>> {
        self.with_db(|db| highlight_related::highlight_related(&Semantic::new(db), position))
    }

    /// Computes syntax highlighting for the given file range.
    pub fn highlight_range(
        &self,
        types: Option<Arc<Vec<(Pos, Type)>>>,
        frange: FileRange,
        config: HighlightConfig,
    ) -> Cancellable<Vec<HlRange>> {
        self.with_db(|db| {
            syntax_highlighting::highlight(db, frange.file_id, types, Some(frange.range), config)
        })
    }

    pub fn annotations(&self, file_id: FileId) -> Cancellable<Vec<Annotation>> {
        self.with_db(|db| {
            let ct_info = diagnostics::ct_info(db, file_id);
            match ct_info.testcases_lenient() {
                Some(testcases) => {
                    annotations::ct_annotations(db, file_id, testcases.all, testcases.groups)
                }
                None => annotations::ct_annotations(
                    db,
                    file_id,
                    &FxHashSet::default(),
                    &FxHashMap::default(),
                ),
            }
        })
    }

    pub fn runnables(&self, file_id: FileId) -> Cancellable<Vec<Runnable>> {
        self.with_db(|db| {
            let ct_info = diagnostics::ct_info(db, file_id);
            match ct_info.testcases_lenient() {
                Some(testcases) => {
                    runnables::runnables(db, file_id, testcases.all, testcases.groups)
                }
                None => Vec::new(),
            }
        })
    }

    /// Return URL(s) for the documentation of the symbol under the cursor.
    pub fn external_docs(&self, position: FilePosition) -> Cancellable<Option<Vec<DocLink>>> {
        self.with_db(|db| doc_links::external_docs(db, &position))
    }

    /// Return the form enclosing the given position
    pub fn enclosing_form(&self, position: FilePosition) -> Cancellable<Option<ast::Form>> {
        self.with_db(|db| {
            let sema = Semantic::new(db);
            let source = sema.parse(position.file_id);
            let syntax = source.value.syntax();
            let form = ancestors_at_offset(syntax, position.offset)
                .and_then(|mut ns| ns.find_map(ast::Form::cast))?;
            Some(form)
        })
    }

    pub fn def_map(&self, file_id: FileId) -> Cancellable<Arc<DefMap>> {
        self.with_db(|db| db.def_map(file_id))
    }

    pub fn form_list(&self, file_id: FileId) -> Cancellable<Arc<FormList>> {
        self.with_db(|db| db.file_form_list(file_id))
    }

    /// Performs an operation on the database that may be canceled.
    ///
    /// ELP needs to be able to answer semantic questions about the
    /// code while the code is being modified. A common problem is that a
    /// long-running query is being calculated when a new change arrives.
    ///
    /// We can't just apply the change immediately: this will cause the pending
    /// query to see inconsistent state (it will observe an absence of
    /// repeatable read). So what we do is we **cancel** all pending queries
    /// before applying the change.
    ///
    /// Salsa implements cancellation by unwinding with a special value and
    /// catching it on the API boundary.
    pub fn with_db<F, T>(&self, f: F) -> Cancellable<T>
    where
        F: FnOnce(&RootDatabase) -> T + std::panic::UnwindSafe,
    {
        salsa::Cancelled::catch(|| f(&self.db))
    }
}

impl Clone for Analysis {
    fn clone(&self) -> Self {
        Analysis {
            db: self.db.snapshot(),
        }
    }
}

pub fn is_cancelled(e: &(dyn Error + 'static)) -> bool {
    e.downcast_ref::<salsa::Cancelled>().is_some()
}

// ---------------------------------------------------------------------

fn fix(id: &'static str, label: &str, source_change: SourceChange, target: TextRange) -> Assist {
    let mut res = unresolved_fix(id, label, target);
    res.source_change = Some(source_change);
    res
}

fn unresolved_fix(id: &'static str, label: &str, target: TextRange) -> Assist {
    assert!(!id.contains(' '));
    Assist {
        id: AssistId(id, AssistKind::QuickFix),
        label: Label::new(label),
        group: None,
        target,
        source_change: None,
        user_input: None,
        original_diagnostic: None,
    }
}

#[cfg(test)]
mod source_analysis_tests {
    use elp_ide_db::RootDatabase;
    use elp_ide_db::elp_base_db::SourceDatabase;
    use elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_ide_db::elp_base_db::fixture::WithFixture;

    use super::*;

    #[test]
    fn legacy_source_reads_retain_the_existing_queries() {
        let (db, fixture) = RootDatabase::with_fixture(
            r#"//- /app/src/main.erl app:app
-module(main).
f() -> ok.
//- /app/include/main.hrl app:app
-define(VALUE, ok).
"#,
        );
        let file_id = fixture.files[0];
        let header_id = fixture.files[1];
        let project = db.file_app(file_id).unwrap().project(&db);
        let analysis: Analysis = Analysis { db: db.snapshot() };

        assert_eq!(
            analysis.file_text(file_id).unwrap(),
            db.file(file_id).text(&db).clone(),
            "file text uses the same input"
        );
        assert_eq!(
            analysis.project(file_id).unwrap(),
            Some(project),
            "project belongs to the same database"
        );
        assert_eq!(
            analysis.project_root(file_id).unwrap(),
            Some(project.root_dir(&db).to_path_buf()),
            "project root uses the same input"
        );
        assert_eq!(
            analysis.module_name(file_id).unwrap(),
            module_name(&db, file_id),
            "module name uses the same index"
        );
        assert!(Arc::ptr_eq(
            &analysis.module_index(project).unwrap(),
            &db.module_index(project)
        ));
        assert!(Arc::ptr_eq(
            &analysis.include_file_index(project).unwrap(),
            &db.include_file_index(project)
        ));
        assert_eq_expected!(
            Some(file_id),
            analysis.module_file_id(project, "main").unwrap()
        );
        assert_eq_expected!(None, analysis.module_file_id(project, "missing").unwrap());
        assert_eq!(
            analysis.file_app_name(file_id).unwrap(),
            db.file_app_name(file_id),
            "app name uses the same query"
        );
        assert_eq!(
            analysis.file_app_type(file_id).unwrap(),
            db.file_app_type(file_id),
            "app type uses the same query"
        );
        assert_eq_expected!(FileKind::SrcModule, analysis.file_kind(file_id).unwrap());
        assert_eq_expected!(FileKind::Header, analysis.file_kind(header_id).unwrap());
        assert!(Arc::ptr_eq(
            &analysis.line_index(file_id).unwrap(),
            &db.file_line_index(file_id)
        ));
        assert_eq!(
            analysis.file_path(file_id),
            db.file(file_id).path(&db).clone(),
            "file path remains an input-only read"
        );
    }
}
