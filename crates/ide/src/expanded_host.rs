/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::sync::Arc;

use elp_eqwalizer::Mode;
use elp_hir_expanded::Database;
use elp_ide_db::LineIndex;
use elp_ide_db::elp_base_db::AbsPathBuf;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileKind;
use elp_ide_db::elp_base_db::IncludeFileIndex;
use elp_ide_db::elp_base_db::ModuleIndex;
use elp_ide_db::elp_base_db::ModuleName;
use elp_ide_db::elp_base_db::Project;
use elp_ide_db::elp_base_db::RootQueryDb;
use elp_ide_db::elp_base_db::VfsPath;
use elp_ide_db::elp_base_db::salsa::Cancelled;
use elp_project_model::AppName;
use elp_project_model::AppType;

use crate::Analysis;
use crate::AnalysisHost;
use crate::Cancellable;
use crate::SourceAnalysis;
use crate::diagnostics::DiagnosticsConfig;
use crate::diagnostics::DiagnosticsTrigger;
use crate::diagnostics::LabeledDiagnostics;
use crate::diagnostics::expanded;
use crate::diagnostics::expanded::ExpandedLintError;

/// An owning Expanded host. Legacy runs keep using `AnalysisHost` directly.
#[derive(Debug)]
pub struct ExpandedAnalysisHost {
    db: Database,
}

impl Default for ExpandedAnalysisHost {
    fn default() -> Self {
        Self {
            db: Database::with_event_callback(|event| {
                elp_ide_db::salsa_telemetry::record_event(&event.kind);
            }),
        }
    }
}

impl ExpandedAnalysisHost {
    pub fn request_cancellation(&mut self) {
        self.db.request_cancellation();
    }

    pub fn analysis(&self) -> ExpandedAnalysis {
        ExpandedAnalysis {
            db: self.db.snapshot(),
        }
    }
}

/// A read snapshot retaining the identities of its owning Expanded run.
#[derive(Debug)]
pub struct ExpandedAnalysis {
    db: Database,
}

impl Clone for ExpandedAnalysis {
    fn clone(&self) -> Self {
        Self {
            db: self.db.snapshot(),
        }
    }
}

impl ExpandedAnalysis {
    fn source_analysis(&self) -> SourceAnalysis<'_> {
        SourceAnalysis { db: &self.db }
    }

    pub fn project(&self, file_id: FileId) -> Cancellable<Option<Project>> {
        self.source_analysis().project(file_id)
    }

    /// The root of the project of the file's app, if it has one.
    pub fn project_root(&self, file_id: FileId) -> Cancellable<Option<AbsPathBuf>> {
        self.source_analysis().project_root(file_id)
    }

    /// Returns module name.
    pub fn module_name(&self, file_id: FileId) -> Cancellable<Option<ModuleName>> {
        self.source_analysis().module_name(file_id)
    }

    pub fn module_index(&self, project: Project) -> Cancellable<Arc<ModuleIndex>> {
        self.source_analysis().module_index(project)
    }

    /// The header files of a project, which have no `ModuleIndex` entry.
    pub fn include_file_index(&self, project: Project) -> Cancellable<Arc<IncludeFileIndex>> {
        self.source_analysis().include_file_index(project)
    }

    pub fn module_file_id(&self, project: Project, module: &str) -> Cancellable<Option<FileId>> {
        self.source_analysis().module_file_id(project, module)
    }

    /// Returns the contents of a file.
    pub fn file_text(&self, file_id: FileId) -> Cancellable<Arc<str>> {
        self.source_analysis().file_text(file_id)
    }

    /// Reads the file path directly from its source input, without cancellation.
    pub fn file_path(&self, file_id: FileId) -> VfsPath {
        self.source_analysis().file_path(file_id)
    }

    pub fn file_app_name(&self, file_id: FileId) -> Cancellable<Option<AppName>> {
        self.source_analysis().file_app_name(file_id)
    }

    pub fn file_app_type(&self, file_id: FileId) -> Cancellable<Option<AppType>> {
        self.source_analysis().file_app_type(file_id)
    }

    pub fn file_kind(&self, file_id: FileId) -> Cancellable<FileKind> {
        self.source_analysis().file_kind(file_id)
    }

    /// Maps physical offsets to line and column positions.
    pub fn line_index(&self, file_id: FileId) -> Cancellable<Arc<LineIndex>> {
        self.source_analysis().line_index(file_id)
    }

    /// Native lint diagnostics. Unimplemented eligible codes are reported as
    /// an error, never as an empty result.
    pub fn native_diagnostics(
        &self,
        config: &DiagnosticsConfig,
        trigger: &DiagnosticsTrigger,
        file_id: FileId,
    ) -> Cancellable<Result<(LabeledDiagnostics, Option<ExpandedLintError>), ExpandedLintError>>
    {
        Cancelled::catch(|| {
            expanded::native_diagnostics_with_unavailable(&self.db, config, trigger, file_id)
        })
    }
}

/// Cleanup ownership is separate from expensive database destruction.
#[derive(Debug)]
pub enum HostCleanupGuard {
    Legacy(elp_ide_db::SidecarCleanupGuard),
    Expanded,
}

mod sealed {
    pub trait Sealed {}
    impl Sealed for super::AnalysisHost {}
    impl Sealed for super::ExpandedAnalysisHost {}
}

/// The neutral loading contract implemented by the supported owning hosts.
pub trait SourceHost: sealed::Sealed {
    type Analysis;

    fn source_database(&self) -> &dyn RootQueryDb;
    fn source_database_mut(&mut self) -> &mut dyn RootQueryDb;
    fn request_cancellation(&mut self);
    fn analysis(&self) -> Self::Analysis;
    fn cleanup_guard(&self) -> HostCleanupGuard;
    fn set_eqwalizer_mode(&mut self, mode: Mode);
    fn drop_erlang_services(&mut self);
}

impl SourceHost for AnalysisHost {
    type Analysis = Analysis;

    fn source_database(&self) -> &dyn RootQueryDb {
        self.raw_database()
    }
    fn source_database_mut(&mut self) -> &mut dyn RootQueryDb {
        self.raw_database_mut()
    }
    fn request_cancellation(&mut self) {
        self.request_cancellation();
    }
    fn analysis(&self) -> Analysis {
        self.analysis()
    }
    fn cleanup_guard(&self) -> HostCleanupGuard {
        HostCleanupGuard::Legacy(self.raw_database().sidecar_cleanup_guard())
    }
    fn set_eqwalizer_mode(&mut self, mode: Mode) {
        self.raw_database_mut().set_eqwalizer_mode(mode);
    }
    fn drop_erlang_services(&mut self) {
        self.raw_database_mut().drop_erlang_services();
    }
}

impl SourceHost for ExpandedAnalysisHost {
    type Analysis = ExpandedAnalysis;

    fn source_database(&self) -> &dyn RootQueryDb {
        &self.db
    }
    fn source_database_mut(&mut self) -> &mut dyn RootQueryDb {
        &mut self.db
    }
    fn request_cancellation(&mut self) {
        self.request_cancellation();
    }
    fn analysis(&self) -> ExpandedAnalysis {
        self.analysis()
    }
    fn cleanup_guard(&self) -> HostCleanupGuard {
        HostCleanupGuard::Expanded
    }
    fn set_eqwalizer_mode(&mut self, _mode: Mode) {
        //  Expanded storage has no Eqwalizer state yet; mode is intentionally ignored.
    }
    fn drop_erlang_services(&mut self) {}
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use elp_ide_db::elp_base_db::FileMap;
    use elp_ide_db::elp_base_db::LineEndings;
    use elp_ide_db::elp_base_db::VfsPath;
    use elp_ide_db::elp_base_db::assert_eq_expected;

    use super::ExpandedAnalysisHost;
    use super::SourceHost;
    use crate::AnalysisHost;

    #[test]
    fn expanded_host_reports_query_events_to_the_shared_counters() {
        let before = elp_ide_db::salsa_telemetry::counts();
        let host = ExpandedAnalysisHost::default();
        let map = FileMap::default();
        let db = host.source_database();
        let id = map.intern(db, VfsPath::new_virtual_path("/telemetry.erl".to_owned()));
        let _ = db.parse(id);
        let after = elp_ide_db::salsa_telemetry::counts();
        assert!(after.did_intern > before.did_intern);
    }

    #[test]
    fn expanded_snapshots_own_source_identity() {
        let host = ExpandedAnalysisHost::default();
        let map = FileMap::default();
        let db = host.source_database();
        let id = map.intern(db, VfsPath::new_virtual_path("/main.erl".to_owned()));
        let snapshot = host.analysis();
        assert_eq!(
            id,
            map.file_id(&VfsPath::new_virtual_path("/main.erl".to_owned()))
                .unwrap()
        );
        assert!(snapshot.file_text(id).unwrap().is_empty());
    }

    #[test]
    fn expanded_host_never_populates_an_independent_legacy_database() {
        let mut expanded = ExpandedAnalysisHost::default();
        let map = FileMap::default();
        let path = VfsPath::new_virtual_path("/main.erl".to_owned());
        let id = map.intern(expanded.source_database(), path.clone());
        let db = expanded.source_database_mut();
        db.file(id)
            .set_contents(db, Some((Arc::from("-module(token)."), LineEndings::Unix)));
        let expanded_snapshot = expanded.analysis();
        let legacy = AnalysisHost::default();
        let legacy_map = FileMap::default();
        let legacy_id = legacy_map.intern(legacy.source_database(), path);
        assert_eq_expected!(
            "-module(token).",
            &*expanded_snapshot.file_text(id).unwrap()
        );
        assert!(legacy.analysis().file_text(legacy_id).unwrap().is_empty());
    }
}
