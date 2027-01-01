/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! This crate is a temporary parallel version of the hir and related crates, to de-risk
//! the implementation of a macro expansion mechanism based on the way Erlang EPP does it.
//! EPP is token based, and occurs before parsing. Once this implementation is complete,
//! and accepted as a successor of the current version, it will replace the original.

pub mod macro_input;
pub mod source;

use std::fmt;
use std::panic::RefUnwindSafe;
use std::sync::Arc;

use elp_base_db::App;
use elp_base_db::ExtraDynamicCallPatternsInput;
use elp_base_db::File;
use elp_base_db::FileId;
use elp_base_db::FileRange;
use elp_base_db::FileSourceRootInput;
use elp_base_db::Files;
use elp_base_db::InternedFileId;
use elp_base_db::RootQueryDb;
use elp_base_db::SourceDatabase;
use elp_base_db::SourceRoot;
use elp_base_db::SourceRootAppInput;
use elp_base_db::SourceRootId;
use elp_base_db::SourceRootInput;
use elp_base_db::Upcast;
use elp_base_db::Workspace;
use elp_types_db::TypedSemantic;
use elp_types_db::eqwalizer;
use hir::FormList;
use hir::db::InternDatabase;
use hir::form_list::FormIdMap;
use salsa::Database as _;

/// A persistent Expanded query database. Clones are read snapshots of the same run.
#[salsa::db]
#[derive(Clone)]
pub struct Database {
    storage: salsa::Storage<Self>,
    files: Arc<Files>,
}

impl Default for Database {
    fn default() -> Self {
        Self::with_storage(salsa::Storage::default())
    }
}

impl Database {
    /// Installs the owning host's query-event reporting without semantic dependencies.
    pub fn with_event_callback(callback: impl Fn(salsa::Event) + Send + Sync + 'static) -> Self {
        Self::with_storage(salsa::Storage::new(Some(Box::new(callback))))
    }

    fn with_storage(storage: salsa::Storage<Self>) -> Self {
        let mut db = Self {
            storage,
            files: Arc::default(),
        };
        ExtraDynamicCallPatternsInput::set(&mut db, Arc::default());
        Workspace::new(&db, Arc::from([]), Arc::from([]), 0);
        db
    }

    /// Returns source-only typed forms and their corresponding physical map.
    pub fn file_form_list_with_source(&self, file_id: FileId) -> (Arc<FormList>, Arc<FormIdMap>) {
        file_form_list_with_source(self, file_id)
    }

    /// Return the local function definitions selected by the Expanded preprocessor.
    pub fn def_map_local(
        &self,
        file_id: FileId,
    ) -> Result<Arc<macro_input::LocalFunctionDefinitions>, macro_input::ExpansionError> {
        macro_input::local_function_definitions(self, file_id)
    }

    /// Retains the current query storage and its source identities for a reader.
    pub fn snapshot(&self) -> Self {
        self.clone()
    }

    /// Cancels readers before an owning host changes this run's inputs.
    pub fn request_cancellation(&mut self) {
        self.synthetic_write(salsa::Durability::LOW);
    }
}

pub(crate) fn file_form_list_with_source(
    db: &dyn RootQueryDb,
    file_id: FileId,
) -> (Arc<FormList>, Arc<FormIdMap>) {
    file_form_list_with_source_interned(db, InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn file_form_list_with_source_interned(
    db: &dyn RootQueryDb,
    fid: InternedFileId,
) -> (Arc<FormList>, Arc<FormIdMap>) {
    let source = db.parse(fid.file_id(db)).tree();
    let (forms, form_id_map) = FormList::from_source_with_map(db, &source);
    (Arc::new(forms), Arc::new(form_id_map))
}

impl fmt::Debug for Database {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Database").finish_non_exhaustive()
    }
}

impl RefUnwindSafe for Database {}

#[salsa::db]
impl salsa::Database for Database {}

impl Upcast<dyn RootQueryDb> for Database {
    fn upcast(&self) -> &(dyn RootQueryDb + 'static) {
        self
    }
}

impl Upcast<dyn InternDatabase> for Database {
    fn upcast(&self) -> &(dyn InternDatabase + 'static) {
        self
    }
}

impl TypedSemantic for Database {
    fn eqwalizer_diagnostics(
        &self,
        _file_id: FileId,
    ) -> Option<Vec<eqwalizer::EqwalizerDiagnostic>> {
        None
    }

    fn eqwalizer_type_at_position(
        &self,
        _range: FileRange,
    ) -> Option<Arc<(eqwalizer::types::Type, FileRange)>> {
        None
    }

    fn is_eqwalizer_enabled(&self, _file_id: FileId) -> bool {
        false
    }
}

#[salsa::db]
impl SourceDatabase for Database {
    fn file(&self, file_id: FileId) -> File {
        self.files.file(file_id)
    }

    fn insert_file(&self, file_id: FileId, file: File) {
        self.files.insert_file(file_id, file);
    }

    fn source_root(&self, source_root_id: SourceRootId) -> SourceRootInput {
        self.files.source_root(source_root_id)
    }

    fn set_source_root(&mut self, source_root_id: SourceRootId, source_root: Arc<SourceRoot>) {
        let files = self.files.clone();
        files.set_source_root(self, source_root_id, source_root);
    }

    fn file_source_root(&self, id: FileId) -> FileSourceRootInput {
        self.files.file_source_root(id)
    }

    fn set_file_source_root(&mut self, id: FileId, source_root_id: SourceRootId) {
        let files = self.files.clone();
        files.set_file_source_root(self, id, source_root_id);
    }

    fn source_root_app(&self, id: SourceRootId) -> SourceRootAppInput {
        self.files.source_root_app(id)
    }

    fn set_source_root_app(&mut self, id: SourceRootId, app: Option<App>) {
        let files = self.files.clone();
        files.set_source_root_app(self, id, app);
    }
}

#[cfg(test)]
mod cancellation_tests;

#[cfg(test)]
mod physical_input_tests;
#[cfg(test)]
mod source_cancellation_tests;

#[cfg(test)]
mod tests {
    use std::sync::Arc;
    use std::sync::atomic::AtomicUsize;
    use std::sync::atomic::Ordering;

    use elp_base_db::File;
    use elp_base_db::FileId;
    use elp_base_db::LineEndings;
    use elp_base_db::RootQueryDb;
    use elp_base_db::VfsPath;
    use elp_base_db::assert_eq_expected;

    use super::Database;

    fn insert(db: &Database, source: &str) -> File {
        File::create(
            db,
            FileId::from_raw(0),
            VfsPath::new_virtual_path("/test.erl".to_owned()),
            Some((Arc::from(source), LineEndings::Unix)),
        )
    }

    #[test]
    fn source_queries_are_retained_and_invalidated_by_changed_input() {
        let executions = Arc::new(AtomicUsize::new(0));
        let observed = executions.clone();
        let mut db = Database::with_storage(salsa::Storage::new(Some(Box::new(move |event| {
            if matches!(event.kind, salsa::EventKind::WillExecute { .. }) {
                observed.fetch_add(1, Ordering::Relaxed);
            }
        }))));
        let file = insert(&db, "f() -> ok.");
        let file_id = FileId::from_raw(0);

        assert!(db.parse(file_id).errors().is_empty());
        let expected_executions = executions.load(Ordering::Relaxed);
        assert!(
            expected_executions > 0,
            "the control must execute a tracked source query"
        );
        assert!(db.parse(file_id).errors().is_empty());
        assert_eq_expected!(
            expected_executions,
            executions.load(Ordering::Relaxed),
            "repeat queries reuse storage"
        );

        file.set_contents(&mut db, Some((Arc::from("f() -> ok."), LineEndings::Unix)));
        assert!(db.parse(file_id).errors().is_empty());
        assert_eq_expected!(
            expected_executions,
            executions.load(Ordering::Relaxed),
            "unchanged input preserves the memo"
        );

        file.set_contents(&mut db, Some((Arc::from("f() -> ("), LineEndings::Unix)));
        assert!(!db.parse(file_id).errors().is_empty());
        assert!(
            executions.load(Ordering::Relaxed) > expected_executions,
            "changed input recomputes the query"
        );
    }

    #[test]
    fn independent_databases_do_not_share_file_or_query_state() {
        let left = Database::default();
        let right = Database::default();
        insert(&left, "f() -> ok.");
        insert(&right, "f() -> (");

        assert!(left.parse(FileId::from_raw(0)).errors().is_empty());
        assert!(!right.parse(FileId::from_raw(0)).errors().is_empty());
        assert!(left.parse(FileId::from_raw(0)).errors().is_empty());
    }

    #[test]
    fn snapshots_retain_the_owning_runs_source_inputs() {
        let db = Database::default();
        let file = insert(&db, "f() -> ok.");
        let snapshot = db.snapshot();

        assert_eq!(
            file.text(&db),
            file.text(&snapshot),
            "the snapshot retains the same input"
        );
        assert!(snapshot.parse(FileId::from_raw(0)).errors().is_empty());
    }
}
