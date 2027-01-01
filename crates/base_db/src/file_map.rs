/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::fmt;
use std::hash::BuildHasherDefault;
use std::sync::PoisonError;
use std::sync::RwLock;
use std::sync::RwLockReadGuard;
use std::sync::RwLockWriteGuard;

use fxhash::FxHashMap;
use fxhash::FxHasher;
use indexmap::IndexSet;
use vfs::FileId;
use vfs::VfsPath;

use crate::File;
use crate::SourceDatabase;

/// The `FileId` of every path ELP has seen.
///
/// Ids are dense, in first-seen order, and never reused or forgotten. Each has
/// a `File` in the database, created when its path is interned, which keeps
/// whether the file exists: a deleted file keeps its id and its `File`.
#[derive(Default)]
pub struct FileMap {
    data: RwLock<FileMapData>,
}

#[derive(Default)]
struct FileMapData {
    /// A path's index is its `FileId`.
    paths: Paths,
    /// Maps every known spelling of a path to its `FileId`.
    path_to_file_id: FxHashMap<VfsPath, FileId>,
}

type Paths = IndexSet<VfsPath, BuildHasherDefault<FxHasher>>;

impl FileMap {
    /// The id of `path`. A new path gets an id and a `File` that doesn't exist
    /// yet.
    pub fn intern(&self, db: &dyn SourceDatabase, path: VfsPath) -> FileId {
        if let Some(file_id) = self.data().path_to_file_id.get(&path).copied() {
            return file_id;
        }

        // Do filesystem work outside the lock.
        let canonical_path = canonicalize_path(&path);
        let mut data = self.data_mut();

        // Another thread may have interned this spelling while we canonicalized it.
        if let Some(file_id) = data.path_to_file_id.get(&path).copied() {
            return file_id;
        }

        // Reuse an existing ID if another spelling resolves to the same file.
        if let Some(file_id) = canonical_path
            .as_ref()
            .and_then(|canonical_path| data.path_to_file_id.get(canonical_path))
            .copied()
        {
            data.path_to_file_id.insert(path, file_id);
            return file_id;
        }

        let (index, new) = data.paths.insert_full(path.clone());
        let file_id = id_at(index);

        if new {
            // Under the lock, so the id is not handed out before its `File`
            // exists. Creating an input doesn't wait for snapshots.
            File::create(db, file_id, path.clone(), None);
        }

        data.path_to_file_id.insert(path, file_id);
        if let Some(canonical_path) = canonical_path {
            data.path_to_file_id.insert(canonical_path, file_id);
        }

        file_id
    }

    /// The id of `path`, if interned, whether or not the file exists.
    pub fn file_id(&self, path: &VfsPath) -> Option<FileId> {
        if let Some(file_id) = self.data().path_to_file_id.get(path).copied() {
            return Some(file_id);
        }

        let canonical_path = canonicalize_path(path)?;
        let mut data = self.data_mut();

        // Another thread may have populated the alias while we canonicalized it.
        if let Some(file_id) = data.path_to_file_id.get(path).copied() {
            return Some(file_id);
        }

        let file_id = data.path_to_file_id.get(&canonical_path).copied()?;
        data.path_to_file_id.insert(path.clone(), file_id);
        Some(file_id)
    }

    /// The files that exist, in id order.
    pub fn existing_files(&self, db: &dyn SourceDatabase) -> Vec<(FileId, VfsPath)> {
        self.data()
            .paths
            .iter()
            .enumerate()
            .map(|(index, path)| (id_at(index), path))
            .filter(|(file_id, _)| db.file(*file_id).exists(db))
            .map(|(file_id, path)| (file_id, path.clone()))
            .collect()
    }

    pub fn existing_count(&self, db: &dyn SourceDatabase) -> usize {
        let len = self.data().paths.len();
        (0..len)
            .filter(|index| db.file(id_at(*index)).exists(db))
            .count()
    }

    fn data(&self) -> RwLockReadGuard<'_, FileMapData> {
        self.data.read().unwrap_or_else(PoisonError::into_inner)
    }

    fn data_mut(&self) -> RwLockWriteGuard<'_, FileMapData> {
        self.data.write().unwrap_or_else(PoisonError::into_inner)
    }
}

fn canonicalize_path(path: &VfsPath) -> Option<VfsPath> {
    let path = path.as_path()?;
    let canonical_path = dunce::canonicalize(path).ok()?;
    Some(VfsPath::new_real_path(canonical_path.to_str()?.to_owned()))
}

fn id_at(index: usize) -> FileId {
    FileId::from_raw(index as u32)
}

impl fmt::Debug for FileMap {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("FileMap")
            .field("n_files", &self.data().paths.len())
            .finish()
    }
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use vfs::{FileId, VfsPath};

    use super::FileMap;
    use crate::LineEndings;
    use crate::SourceDatabase;
    use crate::assert_eq_expected;
    use crate::fixture::fixture_vfs_path;
    use crate::test_db::TestDB;

    fn fixture_vfs_path(path: &str) -> VfsPath {
        VfsPath::new_virtual_path(path.to_owned())
    }

    fn set_exists(db: &mut TestDB, file_id: FileId, exists: bool) {
        let contents = exists.then(|| (Arc::from(""), LineEndings::Unix));
        db.file(file_id).set_contents(db, contents);
    }

    #[test]
    fn case_mismatched_paths_share_a_file_id_on_case_insensitive_filesystems() {
        use std::fs;

        let temp_dir = tempfile::tempdir().unwrap();
        let actual_dir = temp_dir.path().join("ElpCaseSegmentXYZ");
        fs::create_dir(&actual_dir).unwrap();

        let mismatched_dir = temp_dir.path().join("elpcasesegmentxyz");
        if !mismatched_dir.exists() {
            return;
        }

        let actual_file = actual_dir.join("test.erl");
        fs::write(&actual_file, "").unwrap();

        let mismatched_file = mismatched_dir.join("test.erl");
        let actual_path = VfsPath::new_real_path(actual_file.to_string_lossy().into_owned());
        let mismatched_path =
            VfsPath::new_real_path(mismatched_file.to_string_lossy().into_owned());

        let db = TestDB::default();
        let file_map = FileMap::default();

        let file_id = file_map.intern(&db, actual_path.clone());
        assert_eq!(&actual_path, db.file(file_id).path(&db));
        assert_eq!(Some(file_id), file_map.file_id(&mismatched_path));
        assert_eq!(file_id, file_map.intern(&db, mismatched_path));

        // An alias must not allocate another FileId.
        assert_eq!(1, file_map.data().paths.len());
    }

    #[test]
    fn interning_allocates_one_dense_id_per_path() {
        let db = TestDB::default();
        let file_map = FileMap::default();
        let ids = ["/a.erl", "/b.erl", "/a.erl"].map(|p| file_map.intern(&db, fixture_vfs_path(p)));

        assert_eq_expected!([0, 1, 0].map(FileId::from_raw), ids);
        assert_eq_expected!(&fixture_vfs_path("/b.erl"), db.file(ids[1]).path(&db));
    }

    #[test]
    fn a_file_keeps_its_id_when_deleted_and_recreated() {
        let mut db = TestDB::default();
        let file_map = FileMap::default();
        let id = file_map.intern(&db, fixture_vfs_path("/a.erl"));
        let file = db.file(id);
        assert_eq_expected!(false, file.exists(&db));

        set_exists(&mut db, id, true);
        assert_eq_expected!(true, file.exists(&db));

        set_exists(&mut db, id, false);
        assert_eq_expected!(false, file.exists(&db));
        assert_eq_expected!(id, file_map.intern(&db, fixture_vfs_path("/a.erl")));
        assert_eq_expected!(Some(id), file_map.file_id(&fixture_vfs_path("/a.erl")));

        set_exists(&mut db, id, true);
        assert_eq_expected!(true, file.exists(&db));
        assert_eq!(file, db.file(id), "the file should keep its File");
    }

    #[test]
    fn existing_files_are_listed_in_id_order() {
        let mut db = TestDB::default();
        let file_map = FileMap::default();
        for (p, exists) in [("/c.erl", true), ("/a.erl", false), ("/b.erl", true)] {
            let id = file_map.intern(&db, fixture_vfs_path(p));
            set_exists(&mut db, id, exists);
        }

        let expected = vec![
            (FileId::from_raw(0), fixture_vfs_path("/c.erl")),
            (FileId::from_raw(2), fixture_vfs_path("/b.erl")),
        ];
        assert_eq_expected!(expected, file_map.existing_files(&db));
    }

    #[test]
    fn existing_count_skips_files_that_do_not_exist() {
        let mut db = TestDB::default();
        let file_map = FileMap::default();
        for (p, exists) in [("/a.erl", true), ("/b.erl", false)] {
            let id = file_map.intern(&db, fixture_vfs_path(p));
            set_exists(&mut db, id, exists);
        }

        assert_eq_expected!(1, file_map.existing_count(&db));
    }

    #[test]
    fn a_missing_file_keeps_its_id_when_created() {
        use std::fs;

        let temp_dir = tempfile::tempdir().unwrap();
        let file_path = temp_dir.path().join("created_later.erl");
        let file = VfsPath::new_real_path(file_path.to_string_lossy().into_owned());

        let db = TestDB::default();
        let file_map = FileMap::default();

        let file_id = file_map.intern(&db, file.clone());
        assert_eq!(Some(file_id), file_map.file_id(&file));

        fs::write(&file_path, "").unwrap();

        assert_eq!(Some(file_id), file_map.file_id(&file));
        assert_eq!(file_id, file_map.intern(&db, file));
    }
}
