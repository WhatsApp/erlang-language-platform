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

use elp_base_db::FileId;
use elp_base_db::FileRange;
use elp_base_db::InternedFileId;
use elp_base_db::Project;
use elp_base_db::RootQueryDb;
use elp_base_db::Upcast;
use elp_base_db::salsa;
use elp_base_db::salsa::Database;
use elp_erlang_service::CTInfoRequest;
use elp_erlang_service::common_test::GroupDef;
use elp_erlang_service::common_test::GroupError;
use elp_erlang_service::common_test::Lenient;
use elp_erlang_service::common_test::NotAList;
use elp_erlang_service::common_test::NotATestDefinition;
use elp_erlang_service::common_test::TermPath;
use elp_erlang_service::common_test::TestDef;
use elp_syntax::SmolStr;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use hir::DefMap;
use hir::Name;
use hir::NameArity;
use hir::db::DefDatabase;

use crate::ErlAstDatabase;

mod literal_eval;

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
/// `range` is unavailable when the source map cannot point at the expression,
/// as for one a macro produced.
pub struct DroppedEntry<E> {
    pub error: E,
    pub range: Option<FileRange>,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum CallbackResult<T, E> {
    NotAList {
        range: Option<FileRange>,
    },
    Entries {
        value: T,
        dropped: Vec<DroppedEntry<E>>,
    },
}

impl<T: Default, E: Copy> CallbackResult<T, E> {
    fn new(
        converted: Result<Lenient<T, E>, NotAList>,
        mut locate: impl FnMut(&TermPath) -> Option<FileRange>,
    ) -> Self {
        match converted {
            Ok(lenient) => CallbackResult::Entries {
                value: lenient.value,
                dropped: lenient
                    .dropped
                    .iter()
                    .map(|entry| DroppedEntry {
                        error: entry.error,
                        range: locate(&entry.path),
                    })
                    .collect(),
            },
            // The whole callback is the term at the empty path.
            Err(NotAList) => CallbackResult::NotAList {
                range: locate(&TermPath::new()),
            },
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct Testcases<'a> {
    pub all: &'a FxHashSet<TestDef>,
    pub groups: &'a FxHashMap<SmolStr, GroupDef>,
}

pub type AllResult = CallbackResult<FxHashSet<TestDef>, NotATestDefinition>;
pub type GroupsResult = CallbackResult<FxHashMap<SmolStr, GroupDef>, GroupError>;

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum CommonTestInfo {
    BadAST,
    Skipped,
    Result {
        all: FxHashSet<TestDef>,
        groups: FxHashMap<SmolStr, GroupDef>,
    },
    PartialResult {
        all: AllResult,
        groups: GroupsResult,
    },
    EvalError(String),
    NoProjectInfoError,
}

impl CommonTestInfo {
    pub fn testcases_lenient(&self) -> Option<Testcases<'_>> {
        match self {
            CommonTestInfo::Result { all, groups } => Some(Testcases { all, groups }),
            CommonTestInfo::PartialResult {
                all: CallbackResult::Entries { value: all, .. },
                groups: CallbackResult::Entries { value: groups, .. },
            } => Some(Testcases { all, groups }),
            _ => None,
        }
    }

    pub fn testcases_complete(&self) -> Option<Testcases<'_>> {
        match self {
            CommonTestInfo::Result { all, groups } => Some(Testcases { all, groups }),
            _ => None,
        }
    }

    fn from_callbacks(all: AllResult, groups: GroupsResult) -> Self {
        match (all, groups) {
            (
                CallbackResult::Entries {
                    value: all,
                    dropped: all_dropped,
                },
                CallbackResult::Entries {
                    value: groups,
                    dropped: groups_dropped,
                },
            ) if all_dropped.is_empty() && groups_dropped.is_empty() => {
                CommonTestInfo::Result { all, groups }
            }
            (all, groups) => CommonTestInfo::PartialResult { all, groups },
        }
    }
}

#[salsa::db]
pub trait CommonTestDatabase: DefDatabase + RootQueryDb + CommonTestLoader {
    fn ct_info(&self, file_id: FileId) -> Arc<CommonTestInfo>;

    fn ct_info_interned(&self, fid: InternedFileId) -> Arc<CommonTestInfo>;
}

#[salsa::db]
impl<DB> CommonTestDatabase for DB
where
    DB: DefDatabase + RootQueryDb + CommonTestLoader,
{
    fn ct_info(&self, file_id: FileId) -> Arc<CommonTestInfo> {
        ct_info_dispatch(self, file_id)
    }

    fn ct_info_interned(&self, fid: InternedFileId) -> Arc<CommonTestInfo> {
        ct_info_inner(self, fid)
    }
}

fn ct_info_dispatch(db: &dyn CommonTestDatabase, file_id: FileId) -> Arc<CommonTestInfo> {
    db.ct_info_interned(InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn ct_info_inner(db: &dyn CommonTestDatabase, fid: InternedFileId) -> Arc<CommonTestInfo> {
    ct_info(db, fid.file_id(db))
}

fn ct_info(db: &dyn CommonTestDatabase, file_id: FileId) -> Arc<CommonTestInfo> {
    // Context for T171541590
    let _ = stdx::panic_context::enter(format!("\nct_info: {file_id:?}"));
    let def_map = db.def_map(file_id);
    if let Some(project) = db.file_project(file_id) {
        return Arc::new(db.check(project, file_id, &def_map));
    }
    Arc::new(CommonTestInfo::NoProjectInfoError)
}

pub trait CommonTestLoader {
    fn check(&self, project: Project, file_id: FileId, def_map: &DefMap) -> CommonTestInfo;
}

impl CommonTestLoader for crate::RootDatabase {
    fn check(&self, project: Project, file_id: FileId, def_map: &DefMap) -> CommonTestInfo {
        let should_request_groups =
            def_map.is_function_exported(&NameArity::new(Name::from_erlang_service("groups"), 0));

        // Resolved before the fast path so that a module which does not
        // compile keeps reporting `BadAST`, exactly as it does today. The
        // result is cached and needed by the rest of the lint anyway, so this
        // costs nothing; the round trip worth skipping is the `ct_info` one
        // below, which ships the whole AST back to the service.
        let module_ast = self.module_ast(file_id);
        if !module_ast.is_ok() {
            return CommonTestInfo::BadAST;
        }

        // Suites whose callbacks are literal data need no round trip at all.
        if let Some(info) = literal_eval::try_literal_ct_info(
            self.upcast(),
            file_id,
            def_map,
            should_request_groups,
        ) {
            return info;
        }

        let erlang_service = self.erlang_service_for(project);
        let index = self.module_index(project);
        let module = index.module_for_file(file_id);

        let request = CTInfoRequest {
            should_request_groups,
            file_abstract_forms: module_ast.ast.clone(),
        };
        match erlang_service.ct_info(module, request, || self.unwind_if_revision_cancelled()) {
            // `erl_eval` is given forms whose annotations have been erased.
            Ok(result) => CommonTestInfo::from_callbacks(
                CallbackResult::new(result.all(), |_| None),
                CallbackResult::new(result.groups(), |_| None),
            ),
            Err(err) => CommonTestInfo::EvalError(err),
        }
    }
}
