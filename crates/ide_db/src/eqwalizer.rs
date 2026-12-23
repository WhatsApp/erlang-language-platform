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
use elp_base_db::FileKind;
use elp_base_db::FileRange;
use elp_base_db::InternedFileId;
use elp_base_db::ModuleName;
use elp_base_db::Project;
use elp_base_db::RootQueryDb;
use elp_base_db::SourceDatabase;
use elp_base_db::VfsPath;
use elp_base_db::salsa;
use elp_eqwalizer::EqwalizerDiagnostic;
use elp_eqwalizer::EqwalizerDiagnostics;
use elp_eqwalizer::FunCheckResult;
use elp_eqwalizer::FunToCheck;
use elp_eqwalizer::analyses::EqwalizerAnalysesDatabase;
use elp_eqwalizer::ast::Error;
use elp_eqwalizer::ast::Pos;
use elp_eqwalizer::ast::RemoteId;
use elp_eqwalizer::db::EqwalizerDiagnosticsDatabase;
use elp_eqwalizer::db::EqwalizerErlASTStorage;
use elp_eqwalizer::ipc::IpcHandle;
use elp_syntax::SmolStr;
use elp_syntax::TextRange;
use elp_syntax::ast;
use elp_types_db::eqwalizer;
use elp_types_db::eqwalizer::types::Type;
use fxhash::FxHashSet;
use parking_lot::Mutex;

use crate::ErlAstDatabase;
use crate::LineCol;

pub trait EqwalizerLoader {
    fn typecheck(&self, project: Project, modules: Vec<FileId>) -> EqwalizerDiagnostics;
    fn typecheck_functions(
        &self,
        project: Project,
        funs: Vec<FunToCheck>,
    ) -> Result<Vec<FunCheckResult>, String>;
}

impl EqwalizerLoader for crate::RootDatabase {
    fn typecheck(&self, project: Project, modules: Vec<FileId>) -> EqwalizerDiagnostics {
        let module_index = self.module_index(project);
        let mut module_names = vec![];
        for module in modules {
            match module_index.module_for_file(module) {
                Some(f) => module_names.push(f.as_str()),
                None => {
                    // Context for T171541590
                    let _ = stdx::panic_context::enter(format!("\ntypecheck: {module:?}"));
                    let path = SourceDatabase::file(self, module).path(self);
                    log::error!("Can't find module for path: {path:?}");
                    continue;
                }
            };
        }
        self.eqwalizer.typecheck(self, project, module_names)
    }

    fn typecheck_functions(
        &self,
        project: Project,
        funs: Vec<FunToCheck>,
    ) -> Result<Vec<FunCheckResult>, String> {
        self.eqwalizer
            .typecheck_functions(self, project, funs)
            .map_err(|err| format!("{err:?}"))
    }
}

#[salsa::db]
pub trait EqwalizerDatabase:
    EqwalizerDiagnosticsDatabase
    + EqwalizerAnalysesDatabase
    + RootQueryDb
    + EqwalizerLoader
    + ErlAstDatabase
{
    fn eqwalizer_diagnostics_by_project(
        &self,
        project: Project,
        file_ids: Vec<FileId>,
    ) -> Arc<EqwalizerDiagnostics>;
    fn eqwalizer_stats(
        &self,
        project: Project,
        file_id: FileId,
    ) -> Option<Arc<Vec<EqwalizerDiagnostic>>>;
    fn type_at_position(
        &self,
        position: FileRange,
    ) -> Option<Arc<(eqwalizer::types::Type, FileRange)>>;
    fn type_at_position_interned(
        &self,
        fid: InternedFileId,
        range: TextRange,
    ) -> Option<Arc<(eqwalizer::types::Type, FileRange)>>;
    fn types_for_file(&self, file_id: FileId) -> Option<Arc<Vec<(Pos, Type)>>>;
    fn types_for_file_interned(&self, fid: InternedFileId) -> Option<Arc<Vec<(Pos, Type)>>>;

    fn has_eqwalizer_module_marker(&self, file_id: FileId) -> bool;
    fn has_eqwalizer_module_marker_interned(&self, fid: InternedFileId) -> bool;

    fn has_eqwalizer_ignore_marker(&self, file_id: FileId) -> bool;
    fn has_eqwalizer_ignore_marker_interned(&self, fid: InternedFileId) -> bool;

    fn is_eqwalizer_enabled(&self, file_id: FileId) -> bool;
    fn is_eqwalizer_enabled_interned(&self, fid: InternedFileId) -> bool;
}

#[salsa::db]
impl<DB> EqwalizerDatabase for DB
where
    DB: EqwalizerDiagnosticsDatabase
        + EqwalizerAnalysesDatabase
        + RootQueryDb
        + EqwalizerLoader
        + ErlAstDatabase,
{
    fn eqwalizer_diagnostics_by_project(
        &self,
        project: Project,
        file_ids: Vec<FileId>,
    ) -> Arc<EqwalizerDiagnostics> {
        eqwalizer_diagnostics_by_project(self, project, file_ids)
    }

    fn eqwalizer_stats(
        &self,
        project: Project,
        file_id: FileId,
    ) -> Option<Arc<Vec<EqwalizerDiagnostic>>> {
        eqwalizer_stats(self, project, file_id)
    }

    fn type_at_position(
        &self,
        position: FileRange,
    ) -> Option<Arc<(eqwalizer::types::Type, FileRange)>> {
        type_at_position_dispatch(self, position)
    }

    fn type_at_position_interned(
        &self,
        fid: InternedFileId,
        range: TextRange,
    ) -> Option<Arc<(eqwalizer::types::Type, FileRange)>> {
        type_at_position_inner(self, fid, range)
    }

    fn types_for_file(&self, file_id: FileId) -> Option<Arc<Vec<(Pos, Type)>>> {
        types_for_file_dispatch(self, file_id)
    }

    fn types_for_file_interned(&self, fid: InternedFileId) -> Option<Arc<Vec<(Pos, Type)>>> {
        types_for_file_inner(self, fid)
    }

    fn has_eqwalizer_module_marker(&self, file_id: FileId) -> bool {
        has_eqwalizer_module_marker_dispatch(self, file_id)
    }

    fn has_eqwalizer_module_marker_interned(&self, fid: InternedFileId) -> bool {
        has_eqwalizer_module_marker_inner(self, fid)
    }

    fn has_eqwalizer_ignore_marker(&self, file_id: FileId) -> bool {
        has_eqwalizer_ignore_marker_dispatch(self, file_id)
    }

    fn has_eqwalizer_ignore_marker_interned(&self, fid: InternedFileId) -> bool {
        has_eqwalizer_ignore_marker_inner(self, fid)
    }

    fn is_eqwalizer_enabled(&self, file_id: FileId) -> bool {
        is_eqwalizer_enabled_dispatch(self, file_id)
    }

    fn is_eqwalizer_enabled_interned(&self, fid: InternedFileId) -> bool {
        is_eqwalizer_enabled_inner(self, fid)
    }
}

#[salsa::tracked(returns(clone))]
pub fn eqwalizer_diagnostics_by_project(
    db: &dyn EqwalizerDatabase,
    project: Project,
    file_ids: Vec<FileId>,
) -> Arc<EqwalizerDiagnostics> {
    Arc::new(db.typecheck(project, file_ids))
}

#[salsa::tracked(returns(clone))]
fn eqwalizer_stats(
    db: &dyn EqwalizerDatabase,
    project: Project,
    file_id: FileId,
) -> Option<Arc<Vec<EqwalizerDiagnostic>>> {
    let module_index = db.module_index(project);
    let module_name: &str = module_index.module_for_file(file_id)?.as_str();
    Some(db.compute_eqwalizer_stats(project, ModuleName::new(module_name)))
}

fn type_at_position_dispatch(
    db: &dyn EqwalizerDatabase,
    position: FileRange,
) -> Option<Arc<(eqwalizer::types::Type, FileRange)>> {
    db.type_at_position_interned(InternedFileId::new(db, position.file_id), position.range)
}

#[salsa::tracked(returns(clone))]
fn type_at_position_inner(
    db: &dyn EqwalizerDatabase,
    fid: InternedFileId,
    range: TextRange,
) -> Option<Arc<(eqwalizer::types::Type, FileRange)>> {
    type_at_position(
        db,
        FileRange {
            file_id: fid.file_id(db),
            range,
        },
    )
}

fn type_at_position(
    db: &dyn EqwalizerDatabase,
    range: FileRange,
) -> Option<Arc<(eqwalizer::types::Type, FileRange)>> {
    if !db.is_eqwalizer_enabled(range.file_id) {
        return None;
    }
    let project = db.file_app(range.file_id)?.project(db);
    let module_index = db.module_index(project);
    // Check if this file is actually a module (not an .hrl header file).
    // When analyzing code that originated from an included header file,
    // the FileRange may point to the .hrl file, which is not a module
    // and cannot be typechecked by eqwalizer.
    let module = module_index.module_for_file(range.file_id)?;
    if let EqwalizerDiagnostics::Diagnostics { type_info, .. } =
        &(*eqwalizer_diagnostics_by_project(db, project, vec![range.file_id]))
    {
        let start: u32 = range.range.start().into();
        let end: u32 = range.range.end().into();
        let file_types = type_info.get(module.as_str())?;
        let (text_range, ty) = file_types
            .iter()
            .filter_map(|(pos, ty)| match pos {
                Pos::TextRange(r) => {
                    if r.start_byte > start || r.end_byte < end {
                        None
                    } else {
                        Some((r, ty))
                    }
                }
                _ => None,
            })
            .min_by_key(|(range, _)| range.end_byte - range.start_byte)?;
        let type_range = FileRange {
            file_id: range.file_id,
            range: text_range.clone().into(),
        };
        return Some(Arc::new((ty.clone(), type_range)));
    }
    None
}

fn types_for_file_dispatch(
    db: &dyn EqwalizerDatabase,
    file_id: FileId,
) -> Option<Arc<Vec<(Pos, Type)>>> {
    db.types_for_file_interned(InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn types_for_file_inner(
    db: &dyn EqwalizerDatabase,
    fid: InternedFileId,
) -> Option<Arc<Vec<(Pos, Type)>>> {
    let file_id = fid.file_id(db);
    if !db.is_eqwalizer_enabled(file_id) {
        return None;
    }
    let project = db.file_app(file_id)?.project(db);
    if let EqwalizerDiagnostics::Diagnostics { type_info, .. } =
        &(*eqwalizer_diagnostics_by_project(db, project, vec![file_id]))
    {
        let types = type_info.clone().into_values().next()?;
        return Some(Arc::new(types));
    }
    None
}

fn is_eqwalizer_enabled_dispatch(db: &dyn EqwalizerDatabase, file_id: FileId) -> bool {
    db.is_eqwalizer_enabled_interned(InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn is_eqwalizer_enabled_inner(db: &dyn EqwalizerDatabase, fid: InternedFileId) -> bool {
    let file_id = fid.file_id(db);

    // Context for T171541590
    let _ = stdx::panic_context::enter(format!("\nis_eqwalizer_enabled: {file_id:?}"));
    // Fixtures are in the module index, but are not analysed.
    if db.file_kind(file_id) == FileKind::Fixture {
        return false;
    }
    let Some(app) = db.file_app(file_id) else {
        return false;
    };
    let project = app.project(db);
    let eqwalizer_config = project.eqwalizer_config(db);
    let module_index = db.module_index(project);
    let global_opt_in = eqwalizer_config.enable_all
        && (eqwalizer_config.include_tests
            || db.is_test_suite_or_test_helper(file_id) != Some(true));
    let opt_in = global_opt_in || db.has_eqwalizer_module_marker(file_id);
    let ignored_in_config = if let Some(module_name) = module_index.module_for_file(file_id) {
        eqwalizer_config
            .ignore_modules_compiled_patterns
            .iter()
            .any(|pattern| pattern.matches(module_name.as_str()))
    } else {
        false
    };
    let ignored = ignored_in_config || db.has_eqwalizer_ignore_marker(file_id);
    opt_in && !ignored
}

fn has_eqwalizer_module_marker_dispatch(db: &dyn EqwalizerDatabase, file_id: FileId) -> bool {
    db.has_eqwalizer_module_marker_interned(InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn has_eqwalizer_module_marker_inner(db: &dyn EqwalizerDatabase, fid: InternedFileId) -> bool {
    let file_id = fid.file_id(db);
    let parsed = db.parse(file_id);
    parsed
        .tree()
        .forms()
        .take_while(|form| !matches!(form, ast::Form::FunDecl(_)))
        .filter_map(|form| match form {
            ast::Form::WildAttribute(attr) => Some(attr),
            _ => None,
        })
        .filter(|attr| {
            attr.name()
                .and_then(|attr_name| match attr_name.name()? {
                    ast::Name::Atom(atom) => atom.self_token(),
                    ast::Name::MacroCallExpr(_) | ast::Name::Var(_) => None,
                })
                .map(|token| token.text() == "typing")
                .unwrap_or_default()
        })
        .any(|attr| attr.value().map(has_eqwalizer_atom).unwrap_or_default())
}

fn has_eqwalizer_ignore_marker_dispatch(db: &dyn EqwalizerDatabase, file_id: FileId) -> bool {
    db.has_eqwalizer_ignore_marker_interned(InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn has_eqwalizer_ignore_marker_inner(db: &dyn EqwalizerDatabase, fid: InternedFileId) -> bool {
    let file_id = fid.file_id(db);
    let parsed = db.parse(file_id);
    parsed
        .tree()
        .forms()
        .take_while(|form| !matches!(form, ast::Form::FunDecl(_)))
        .filter_map(|form| match form {
            ast::Form::WildAttribute(attr) => Some(attr),
            _ => None,
        })
        .filter(|attr| {
            attr.name()
                .and_then(|attr_name| match attr_name.name()? {
                    ast::Name::Atom(atom) => atom.self_token(),
                    ast::Name::MacroCallExpr(_) | ast::Name::Var(_) => None,
                })
                .map(|token| token.text() == "eqwalizer")
                .unwrap_or_default()
        })
        .any(|attr| {
            attr.value()
                .map(is_ignore_or_fixme_atom)
                .unwrap_or_default()
        })
}

fn find_path_in_project(
    db: &dyn EqwalizerDatabase,
    project: Project,
    path: &VfsPath,
) -> Option<FileId> {
    let otp_source_roots = project
        .otp(db)
        .map(|otp| otp.source_roots(db).clone())
        .unwrap_or_default();
    project
        .source_roots(db)
        .iter()
        .chain(otp_source_roots.iter())
        .find_map(|&source_root_id| {
            db.source_root(source_root_id)
                .source_root(db)
                .file_for_path(path)
        })
}

fn decl_location(
    db: &dyn EqwalizerDatabase,
    project: Project,
    module: ModuleName,
    pos: &Pos,
) -> Option<FileRange> {
    let module_index = db.module_index(project);
    let module_file_id = module_index.file_for_module(&module)?;
    // Context for T171541590
    let _ = stdx::panic_context::enter(format!("\ndecl_location: {module_file_id:?}"));
    let decl_file_path = db.file(module_file_id).path(db);
    let file_id = find_path_in_project(db, project, decl_file_path)?;
    let range: elp_syntax::TextRange = {
        match pos {
            Pos::LineAndColumn(lc) => {
                let line_index = db.file_line_index(file_id);
                let line_col = LineCol {
                    line: lc.line - 1,
                    col_utf16: lc.column - 1,
                };
                let offset = line_index.offset(line_col);
                elp_syntax::TextRange::empty(offset)
            }
            Pos::TextRange(tr) => tr.to_owned().into(),
        }
    };
    Some(FileRange { file_id, range })
}

fn id_name_and_location(
    db: &dyn EqwalizerDatabase,
    project: Project,
    type_id: &RemoteId,
) -> Option<(SmolStr, FileRange)> {
    let module = ModuleName::new(type_id.module.as_str());
    let stub = db.transitive_stub(project, module.clone()).ok()?;
    let decl = stub.types.get(&type_id.to_owned().into())?;
    let loc = decl_location(db, project, module, &decl.pos)?;
    Some((type_id.to_string().into(), loc))
}

fn record_name_and_location(
    db: &dyn EqwalizerDatabase,
    project: Project,
    record: &eqwalizer::types::RecordType,
) -> Option<(SmolStr, FileRange)> {
    let module = ModuleName::new(record.module.as_str());
    let stub = db.transitive_stub(project, module.clone()).ok()?;
    let decl = stub.records.get(&record.name)?;
    let loc = decl_location(db, project, module, &decl.pos)?;
    Some((format!("#{}:{}", record.module, record.name).into(), loc))
}

fn collect_references(
    db: &dyn EqwalizerDatabase,
    project: Project,
    ty: &eqwalizer::types::Type,
    links: &mut FxHashSet<(SmolStr, FileRange)>,
) {
    match ty {
        eqwalizer::types::Type::RemoteType(rt) => {
            if let Some(link) = id_name_and_location(db, project, &rt.id) {
                links.insert(link);
            };
        }
        eqwalizer::types::Type::RecordType(rt) => {
            if let Some(link) = record_name_and_location(db, project, rt) {
                links.insert(link);
            };
        }
        eqwalizer::types::Type::RefinedRecordType(rt) => {
            if let Some(link) = record_name_and_location(db, project, &rt.rec_type) {
                links.insert(link);
            };
            return;
        }
        _ => (),
    }
    ty.walk::<()>(&mut |ty| {
        collect_references(db, project, ty, links);
        Ok(())
    })
    .ok();
}

pub fn type_references(
    db: &dyn EqwalizerDatabase,
    file_id: FileId,
    ty: &eqwalizer::types::Type,
) -> Vec<(SmolStr, FileRange)> {
    let mut links = FxHashSet::default();
    if let Some(project) = db.file_project(file_id) {
        collect_references(db, project, ty, &mut links);
    }
    links.into_iter().collect()
}

impl EqwalizerErlASTStorage for crate::RootDatabase {
    fn erl_ast_bytes(&self, project: Project, module: ModuleName) -> Result<Arc<Vec<u8>>, Error> {
        if let Some(file_id) = self.module_index(project).file_for_module(&module) {
            let result = self.module_ast(file_id);
            if result.is_ok() {
                Ok(result.ast.clone())
            } else {
                Err(Error::ParseError)
            }
        } else {
            Err(Error::ModuleNotFound(module.as_str().into()))
        }
    }
}

impl elp_eqwalizer::db::ELPDbApi for crate::RootDatabase {
    fn eqwalizing_start(&self, module: String) {
        if let Some(reporter) = self.eqwalizer_progress_reporter.lock().as_mut() {
            reporter.start_module(module)
        }
    }

    fn eqwalizing_done(&self, module: String) {
        if let Some(reporter) = self.eqwalizer_progress_reporter.lock().as_mut() {
            reporter.done_module(&module);
        }
    }

    fn set_module_ipc_handle(&self, module: ModuleName, handle: Option<Arc<Mutex<IpcHandle>>>) {
        match handle {
            Some(handle) => {
                self.ipc_handles
                    .write()
                    .insert(module.as_str().into(), handle);
            }
            None => {
                self.ipc_handles.write().remove(module.as_str());
            }
        }
    }

    fn module_ipc_handle(&self, module: ModuleName) -> Option<Arc<Mutex<IpcHandle>>> {
        self.ipc_handles
            .read()
            .get(module.as_str())
            .map(|v| v.to_owned())
    }
}

fn has_eqwalizer_atom(expr: ast::Expr) -> bool {
    match expr {
        ast::Expr::ExprMax(ast::ExprMax::ParenExpr(expr)) => match expr.expr() {
            Some(ast::Expr::ExprMax(ast::ExprMax::List(list))) => {
                list.exprs().any(|expr| match expr {
                    ast::Expr::ExprMax(ast::ExprMax::Atom(atom)) => atom
                        .self_token()
                        .map(|token| token.text() == "eqwalizer")
                        .unwrap_or_default(),
                    _ => false,
                })
            }
            _ => false,
        },
        _ => false,
    }
}

fn is_ignore_or_fixme_atom(expr: ast::Expr) -> bool {
    match expr {
        ast::Expr::ExprMax(ast::ExprMax::ParenExpr(expr)) => match expr.expr() {
            Some(ast::Expr::ExprMax(ast::ExprMax::Atom(atom))) => atom
                .self_token()
                .map(|token| token.text() == "ignore" || token.text() == "fixme")
                .unwrap_or_default(),
            _ => false,
        },
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use elp_base_db::AppType;
    use elp_base_db::assert_eq_expected;
    use elp_base_db::fixture::WithFixture;
    use elp_base_db::salsa::Setter;

    use super::*;
    use crate::RootDatabase;

    #[test]
    fn eqwalizer_reads_types_from_the_beam_files_of_an_app_with_an_ebin() {
        let (mut db, file_id) = RootDatabase::with_single_file("//- /src/m.erl\n-module(m).\n");
        let app = db.file_app(file_id).expect("m should have an app");
        let project = app.project(&db);
        let ebin = app.dir_path(&db).join("ebin");
        let stub = |db: &RootDatabase| db.converted_stub(project, ModuleName::new("m")).map(|_| ());

        app.set_app_type(&mut db).to(AppType::ThirdParty);
        app.set_ebin(&mut db).to(Some(ebin.clone()));
        let expected_stub = Err(Error::BEAMNotFound(ebin.join("m.beam").into()));
        assert_eq_expected!(expected_stub, stub(&db), "a third-party app with an ebin");

        app.set_app_type(&mut db).to(AppType::Otp);
        app.set_ebin(&mut db).to(None);
        assert_eq_expected!(Ok(()), stub(&db), "an OTP app without one reads its source");
    }

    #[test]
    fn each_module_checked_in_a_batch_keeps_only_its_own_types() {
        let (db, files, _) = RootDatabase::with_many_files(
            r#"
//- eqwalizer
//- /play/src/first.erl app:play
-module(first).
-export([f/0]).
-spec f() -> atom().
f() -> X = ok, X.
//- /play/src/second.erl app:play
-module(second).
-export([g/0]).
-spec g() -> atom().
g() -> Y = ok, Y.
"#,
        );
        let &[first, second] = files.as_slice() else {
            panic!("the fixture should have two files, got {files:?}");
        };
        let project = db
            .file_app(first)
            .expect("first should have an app")
            .project(&db);

        db.typecheck(project, vec![first, second]);

        for module in ["first", "second"] {
            let (diagnostics, _) = db.module_diagnostics(project, module.to_string());
            let EqwalizerDiagnostics::Diagnostics { type_info, .. } = &*diagnostics else {
                panic!("{module} should typecheck, got {diagnostics:?}");
            };
            let typed_modules: Vec<&str> = type_info.keys().map(String::as_str).collect();
            assert_eq_expected!(vec![module], typed_modules, "types cached for {module}");
        }
    }

    #[test]
    fn test_has_eqwalizer_module_marker() {
        let (db, file_id) = RootDatabase::with_single_file(
            r#"
-module(test).
"#,
        );

        assert!(!db.has_eqwalizer_module_marker(file_id));

        let (db, file_id) = RootDatabase::with_single_file(
            r#"
-module(test).

-typing([eqwalizer]).
"#,
        );

        assert!(db.has_eqwalizer_module_marker(file_id));
    }

    #[test]
    fn test_has_eqwalizer_ignore_marker() {
        let (db, file_id) = RootDatabase::with_single_file(
            r#"
-module(test).
"#,
        );

        assert!(!db.has_eqwalizer_ignore_marker(file_id));

        let (db, file_id) = RootDatabase::with_single_file(
            r#"
-module(test).

-eqwalizer(ignore).
"#,
        );

        assert!(db.has_eqwalizer_ignore_marker(file_id));

        let (db, file_id) = RootDatabase::with_single_file(
            r#"
-module(test).

-eqwalizer(fixme).
"#,
        );

        assert!(db.has_eqwalizer_ignore_marker(file_id));
    }
}
