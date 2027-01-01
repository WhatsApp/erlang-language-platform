/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::borrow::Borrow;
use std::borrow::Cow;
use std::fmt;
use std::hash::Hash;
use std::ops::Deref;
use std::sync::Arc;

use elp_syntax::SmolStr;
use fxhash::FxHashMap;
use fxhash::FxHashSet;

use crate::FileId;
use crate::to_quoted_string;

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ModuleName(SmolStr);

impl ModuleName {
    pub fn new(name: &str) -> Self {
        ModuleName(SmolStr::new(name))
    }

    pub fn as_str(&self) -> &str {
        self
    }

    pub fn to_quoted_string(&self) -> Cow<'_, str> {
        to_quoted_string(self.as_str())
    }
}

impl Deref for ModuleName {
    type Target = str;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl Borrow<str> for ModuleName {
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

pub type Modules = Vec<ModuleName>;

#[derive(Clone, PartialEq, Eq)]
pub struct ModuleIndex {
    /// The index of OTP's modules, which the project's modules shadow.
    otp: Option<Arc<ModuleIndex>>,
    mod2file: FxHashMap<ModuleName, FileId>,
    /// The modules of fixture files, which calls resolve to but which are not
    /// project-owned modules. A project-owned module shadows a fixture.
    fixtures: FxHashMap<ModuleName, FileId>,
    file2mod: FxHashMap<FileId, ModuleName>,
    /// The project-owned modules of a name that more than one of them has.
    duplicated_modules: FxHashMap<ModuleName, FxHashSet<FileId>>,
    /// Every file of a name that a project-owned module shares with fixtures:
    /// the project-owned modules and the fixtures they shadow.
    duplicated_fixtures: FxHashMap<ModuleName, FxHashSet<FileId>>,
}

impl fmt::Debug for ModuleIndex {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("ModuleIndex(")?;
        let mut map = f.debug_map();
        for entry in &self.mod2file {
            map.entry(&entry.0, &entry.1);
        }
        map.finish()?;
        f.write_str(")")
    }
}

impl ModuleIndex {
    pub fn builder() -> Builder {
        Builder::default()
    }

    pub fn file_for_module<Q>(&self, name: &Q) -> Option<FileId>
    where
        ModuleName: Borrow<Q>,
        Q: Hash + Eq + ?Sized,
    {
        self.mod2file
            .get(name)
            .or_else(|| self.fixtures.get(name))
            .copied()
            .or_else(|| self.otp.as_ref()?.file_for_module(name))
    }

    pub fn module_for_file(&self, file_id: FileId) -> Option<&ModuleName> {
        self.file2mod
            .get(&file_id)
            .or_else(|| self.otp.as_ref()?.module_for_file(file_id))
    }

    /// Iterate over project-owned modules, without OTP
    pub fn iter_own(&self) -> impl ExactSizeIterator<Item = (&ModuleName, FileId)> + '_ {
        self.mod2file.iter().map(|(name, id)| (name, *id))
    }

    /// Number of project-owned modules, without OTP
    pub fn len_own(&self) -> usize {
        self.mod2file.len()
    }

    /// All project-owned modules and OTP modules
    pub fn all_modules(&self) -> Modules {
        self.mod2file
            .keys()
            .chain(self.otp.iter().flat_map(|otp| otp.mod2file.keys()))
            .cloned()
            .collect()
    }

    pub fn duplicated_modules(&self, module_name: &ModuleName) -> Option<FxHashSet<FileId>> {
        self.duplicated_modules.get(module_name).cloned()
    }

    pub fn duplicated_fixtures(&self, module_name: &ModuleName) -> Option<FxHashSet<FileId>> {
        self.duplicated_fixtures.get(module_name).cloned()
    }
}

#[derive(Default)]
pub struct Builder {
    mod2file: FxHashMap<ModuleName, FileId>,
    fixtures: FxHashMap<ModuleName, FileId>,
    otp: Option<Arc<ModuleIndex>>,
    duplicated_modules: FxHashMap<ModuleName, FxHashSet<FileId>>,
    duplicated_fixtures: FxHashMap<ModuleName, FxHashSet<FileId>>,
}

impl Builder {
    pub fn insert(&mut self, file_id: FileId, name: ModuleName) {
        if let Some(dup_file_id) = self.mod2file.insert(name.clone(), file_id) {
            self.duplicated_modules
                .entry(name)
                .or_default()
                .extend([dup_file_id, file_id]);
        }
    }

    /// Add the module of a fixture file, which calls resolve to but which is
    /// not a project-owned module.
    pub fn insert_fixture(&mut self, file_id: FileId, name: ModuleName) {
        if let Some(dup_file_id) = self.fixtures.insert(name.clone(), file_id) {
            self.duplicated_fixtures
                .entry(name)
                .or_default()
                .extend([dup_file_id, file_id]);
        }
    }

    /// Use a given, existing index as OTP
    pub fn set_otp(&mut self, otp: Arc<ModuleIndex>) {
        self.otp = Some(otp)
    }

    pub fn build(self) -> Arc<ModuleIndex> {
        let Builder {
            mod2file,
            mut fixtures,
            otp,
            duplicated_modules,
            mut duplicated_fixtures,
        } = self;
        // A project-owned module shadows the fixtures of its name, which are
        // left out like the losing copies of a duplicate module, so that each
        // name in the index points both ways. Fixtures that share a name only
        // with each other resolve to the one added last, like duplicate modules.
        duplicated_fixtures.retain(|name, _| mod2file.contains_key(name));
        fixtures.retain(|name, &mut fixture| {
            let Some(&own) = mod2file.get(name) else {
                return true;
            };
            let modules = duplicated_modules.get(name).into_iter().flatten();
            duplicated_fixtures
                .entry(name.clone())
                .or_insert_with(|| FxHashSet::from_iter([fixture]))
                .extend(modules.copied().chain([own]));
            false
        });
        let file2mod = mod2file
            .iter()
            .chain(&fixtures)
            .map(|(name, file)| (*file, name.clone()))
            .collect::<FxHashMap<_, _>>();

        Arc::new(ModuleIndex {
            otp,
            mod2file,
            fixtures,
            file2mod,
            duplicated_modules,
            duplicated_fixtures,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_eq_expected;

    #[test]
    fn a_fixture_resolves_but_is_not_a_project_owned_module() {
        let own_name = ModuleName::new("own");
        let own = FileId::from_raw(0);
        let fixture = FileId::from_raw(1);
        let shadowed = FileId::from_raw(2);
        let also_shadowed = FileId::from_raw(3);
        let mut builder = ModuleIndex::builder();
        builder.insert(own, own_name.clone());
        builder.insert_fixture(fixture, ModuleName::new("fixture"));
        builder.insert_fixture(shadowed, own_name.clone());
        builder.insert_fixture(also_shadowed, own_name.clone());
        let index = builder.build();

        assert_eq_expected!(Some(fixture), index.file_for_module("fixture"));
        assert_eq_expected!(
            Some(&ModuleName::new("fixture")),
            index.module_for_file(fixture)
        );
        assert_eq_expected!(Some(own), index.file_for_module("own"));
        assert_eq_expected!(None, index.module_for_file(shadowed));
        assert_eq_expected!(None, index.module_for_file(also_shadowed));
        assert_eq_expected!(
            Some(FxHashSet::from_iter([own, shadowed, also_shadowed])),
            index.duplicated_fixtures(&own_name)
        );
        assert_eq_expected!(None, index.duplicated_modules(&own_name));
        let own_modules: Vec<_> = index.iter_own().collect();
        assert_eq_expected!(vec![(&own_name, own)], own_modules);
        assert_eq_expected!(vec![own_name.clone()], index.all_modules());
    }

    #[test]
    fn fixtures_that_share_a_name_resolve_to_the_last_one() {
        let name = ModuleName::new("fixture");
        let first = FileId::from_raw(0);
        let last = FileId::from_raw(1);
        let mut builder = ModuleIndex::builder();
        builder.insert_fixture(first, name.clone());
        builder.insert_fixture(last, name.clone());
        let index = builder.build();

        assert_eq_expected!(Some(last), index.file_for_module(&name));
        assert_eq_expected!(None, index.module_for_file(first));
        assert_eq_expected!(Some(&name), index.module_for_file(last));
        assert_eq_expected!(None, index.duplicated_fixtures(&name));
        assert_eq_expected!(None, index.duplicated_modules(&name));
    }

    #[test]
    fn a_fixture_shares_a_name_with_every_duplicated_module() {
        let name = ModuleName::new("dup");
        let first = FileId::from_raw(0);
        let second = FileId::from_raw(1);
        let fixture = FileId::from_raw(2);
        let mut builder = ModuleIndex::builder();
        builder.insert(first, name.clone());
        builder.insert(second, name.clone());
        builder.insert_fixture(fixture, name.clone());
        let index = builder.build();

        assert_eq_expected!(
            Some(FxHashSet::from_iter([first, second])),
            index.duplicated_modules(&name)
        );
        assert_eq_expected!(
            Some(FxHashSet::from_iter([first, second, fixture])),
            index.duplicated_fixtures(&name)
        );
    }
}
