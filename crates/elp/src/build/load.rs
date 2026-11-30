/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Loads a rebar project into a static instance of ELP,
//! without support for incorporating changes
use std::path::Path;
use std::path::PathBuf;

use anyhow::Context;
use anyhow::Result;
use anyhow::bail;
use crossbeam_channel::Receiver;
use crossbeam_channel::unbounded;
use elp_ide::AnalysisHost;
use elp_ide::SourceHost;
use elp_ide::elp_ide_db::elp_base_db::AbsPathBuf;
use elp_ide::elp_ide_db::elp_base_db::FileMap;
use elp_ide::elp_ide_db::elp_base_db::FileSetConfig;
use elp_ide::elp_ide_db::elp_base_db::IncludeOtp;
use elp_ide::elp_ide_db::elp_base_db::ProjectApps;
use elp_ide::elp_ide_db::elp_base_db::loader;
use elp_ide::elp_ide_db::elp_base_db::loader::Handle;
use elp_ide::elp_ide_db::elp_base_db::lower;
use elp_project_model::DiscoverConfig;
use elp_project_model::ELP_CONFIG_FILE;
use elp_project_model::ElpConfig;
use elp_project_model::IncludeParentDirs;
use elp_project_model::Project;
use elp_project_model::ProjectManifest;
use elp_project_model::buck::BuckQueryConfig;
use vfs::loader::LoadingProgress;

use crate::build::types::LoadResult;
use crate::cli::Cli;
use crate::reload::PendingChanges;
use crate::reload::ProjectFolders;
use crate::reload::apply_source_roots;
use crate::reload::bundled_files;
use crate::reload::file_changes;
use crate::reload::write_file_changes;

pub fn canonicalize_project_root(root: &Path) -> Result<AbsPathBuf> {
    let root = match dunce::canonicalize(root) {
        Ok(root) => root,
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => {
            bail!("project does not exist at {}", root.display());
        }
        Err(err) => {
            return Err(err)
                .with_context(|| format!("unable to read project at {}", root.display()));
        }
    };
    Ok(AbsPathBuf::assert_utf8(root))
}

/// Discover the project manifest by walking upward from the given path.
pub fn discover_manifest(
    root: &Path,
    conf: &DiscoverConfig,
) -> Result<(ElpConfig, ProjectManifest)> {
    let root = canonicalize_project_root(root)?;
    if !conf.rebar {
        return ProjectManifest::discover(&root);
    }
    let manifest = ProjectManifest::discover_rebar(
        &root,
        Some(conf.rebar_profile.clone()),
        IncludeParentDirs::Yes,
    )?
    .ok_or_else(|| anyhow::anyhow!("no projects"))?;
    let toml_path = project_root_dir(&manifest).join(ELP_CONFIG_FILE);
    let elp_config = if toml_path.is_file() {
        ElpConfig::try_parse(&AbsPathBuf::assert_utf8(toml_path))?
    } else {
        ElpConfig::default()
    };
    Ok((elp_config, manifest))
}

/// The directory that contains the project manifest file — i.e. the project
/// root. Lint config (`.elp_lint.toml`) discovery is anchored here so it is
/// resolved relative to the same root as the project (`.elp.toml`) config,
/// regardless of the directory `--project` points at. Otherwise the two configs
/// can diverge and the reported diagnostics depend on the current directory.
/// See T271918831.
pub fn project_root_dir(manifest: &ProjectManifest) -> PathBuf {
    let p = manifest.root();
    let root: &Path = p.parent().unwrap_or(p).as_ref();
    root.to_path_buf()
}

/// The order in which loaded files are interned into the file map, which is
/// the order their `FileId`s are allocated in.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FileOrder {
    /// Intern the files in the order the loader delivers them. The loader
    /// reads its directory chunks in parallel, so which `FileId` a given path
    /// gets varies from run to run.
    AsLoaded,
    /// Intern the loaded files in path order, so a given path always gets the
    /// same `FileId` and the run is reproducible. Costs one sort of the file
    /// list -- only worth asking for when the output is compared across runs.
    ByPath,
}

/// How a project is loaded, beyond which project it is: what to pull in
/// alongside it, and how to read and index it.
///
/// Build one with [`LoadConfig::new`] and override the rest through struct
/// update syntax, so a caller only spells out what it does differently:
///
/// ```ignore
/// LoadConfig {
///     file_order: FileOrder::ByPath,
///     ..LoadConfig::new(elp_eqwalizer::Mode::Server, *query_config)
/// }
/// ```
#[derive(Clone, Debug)]
pub struct LoadConfig {
    /// Whether OTP is loaded alongside the project's own applications.
    pub include_otp: IncludeOtp,
    pub eqwalizer_mode: elp_eqwalizer::Mode,
    pub query_config: BuckQueryConfig,
    pub file_order: FileOrder,
}

impl LoadConfig {
    /// Defaults to loading OTP, and to [`FileOrder::AsLoaded`] — reproducible
    /// `FileId`s cost something, so they are asked for rather than assumed.
    pub fn new(eqwalizer_mode: elp_eqwalizer::Mode, query_config: BuckQueryConfig) -> Self {
        Self {
            include_otp: IncludeOtp::Yes,
            eqwalizer_mode,
            query_config,
            file_order: FileOrder::AsLoaded,
        }
    }
}

pub fn load_project_at(
    cli: &dyn Cli,
    root: &Path,
    conf: DiscoverConfig,
    load_config: LoadConfig,
) -> Result<LoadResult> {
    let (elp_config, manifest) = discover_manifest(root, &conf)?;
    load_project_from_manifest(cli, &manifest, &elp_config, load_config)
}

/// Load a project from an already-discovered manifest.
/// Use this when the manifest has been discovered separately (e.g., by the daemon
/// to avoid redundant discovery).
pub fn load_project_from_manifest(
    cli: &dyn Cli,
    manifest: &ProjectManifest,
    elp_config: &ElpConfig,
    load_config: LoadConfig,
) -> Result<LoadResult> {
    load_project_from_manifest_into(
        cli,
        manifest,
        elp_config,
        load_config,
        AnalysisHost::default(),
    )
}

/// Builds the project model and seeds it into an already-selected host.
pub fn load_project_from_manifest_into<H: SourceHost>(
    cli: &dyn Cli,
    manifest: &ProjectManifest,
    elp_config: &ElpConfig,
    load_config: LoadConfig,
    analysis_host: H,
) -> Result<LoadResult<H>> {
    crate::ensure_rayon_pool();
    log::info!("Loading project: {manifest:?}");
    let pb = cli.spinner("Loading build info");
    let project = Project::load(
        manifest,
        elp_config,
        &load_config.query_config,
        &|message| pb.set_message(message.to_string()),
    )?;
    pb.finish();

    load_project_into(cli, project, load_config, analysis_host)
}

/// Load an already-built project model.
pub fn load_project(
    cli: &dyn Cli,
    project: Project,
    load_config: LoadConfig,
) -> Result<LoadResult> {
    load_project_into(cli, project, load_config, AnalysisHost::default())
}

/// Seeds neutral files and project inputs directly into an already-selected host.
pub fn load_project_into<H: SourceHost>(
    cli: &dyn Cli,
    project: Project,
    load_config: LoadConfig,
    mut analysis_host: H,
) -> Result<LoadResult<H>> {
    let (sender, receiver) = unbounded();
    let file_map = FileMap::default();
    let mut loader = {
        let loader = vfs_notify::NotifyHandle::spawn(sender);
        Box::new(loader)
    };

    let projects = [project.clone()];
    let project_apps = ProjectApps::new(&projects, load_config.include_otp);
    let folders = ProjectFolders::new(&project_apps);

    let vfs_loader_config = loader::Config {
        load: folders.load,
        watch: vec![],
        version: 0,
    };
    loader.set_config(vfs_loader_config);

    load_database(
        cli,
        &project_apps,
        &folders.file_set_config,
        &file_map,
        &receiver,
        &load_config,
        &mut analysis_host,
    )?;
    Ok(LoadResult::new(
        analysis_host,
        file_map,
        project,
        folders.file_set_config,
    ))
}

fn load_database(
    cli: &dyn Cli,
    project_apps: &ProjectApps,
    file_set_config: &FileSetConfig,
    file_map: &FileMap,
    receiver: &Receiver<loader::Message>,
    load_config: &LoadConfig,
    analysis_host: &mut impl SourceHost,
) -> Result<()> {
    analysis_host.set_eqwalizer_mode(load_config.eqwalizer_mode.clone());
    let db = analysis_host.source_database_mut();

    let pb = cli.simple_progress(0, "Loading applications");

    let mut pending = PendingChanges::default();
    // Stays empty, and unallocated, under `FileOrder::AsLoaded`.
    let mut deferred: Vec<(AbsPathBuf, Option<Vec<u8>>)> = Vec::new();
    for task in receiver {
        match task {
            loader::Message::Progress {
                n_done, n_total, ..
            } => {
                pb.set_length(n_total as u64);
                match n_done {
                    LoadingProgress::Started => {}
                    LoadingProgress::Progress(n_done) => {
                        pb.set_position(n_done as u64);
                    }
                    LoadingProgress::Finished => {
                        break;
                    }
                }
            }
            loader::Message::Loaded { files } | loader::Message::Changed { files } => {
                match load_config.file_order {
                    FileOrder::AsLoaded => {
                        for (path, contents) in files {
                            pending.insert(path.into(), contents);
                        }
                    }
                    FileOrder::ByPath => deferred.extend(files),
                }
            }
        }
    }

    // `FileId` is the path's insertion index into the file map, and the loader reads
    // its directory chunks with rayon, so interning in arrival order gives a
    // given path a different `FileId` on every run. Anything keyed on `FileId`
    // then varies too — the `src.File` ids in an `elp glean` dump, iteration of
    // an `FxHashSet<FileId>`, the tiebreak of a stable sort over
    // `SourceRoot::iter()`. Interning in path order makes those reproducible,
    // at the cost of a sort, which is why the caller has to ask for it.
    //
    // A stable sort, so that a path loaded and then changed keeps its arrival
    // order and the later contents still win.
    deferred.sort_by(|(a, _), (b, _)| a.cmp(b));
    for (path, contents) in deferred {
        pending.insert(path.into(), contents);
    }
    for (path, contents) in bundled_files(project_apps) {
        pending.insert(path, Some(contents));
    }

    pb.finish();

    let pb = cli.spinner("Seeding database");

    let changes = file_changes(db, file_map, pending);
    write_file_changes(db, changes);

    apply_source_roots(db, file_map, file_set_config);

    lower(db, file_map, project_apps);

    pb.finish();

    Ok(())
}

#[cfg(test)]
mod expanded_loading_tests {
    use elp_ide::ExpandedAnalysisHost;
    use elp_ide::elp_ide_db::elp_base_db::AbsPathBuf;
    use elp_ide::elp_ide_db::elp_base_db::IncludeOtp;
    use elp_ide::elp_ide_db::elp_base_db::VfsPath;
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_project_model::AppName;
    use elp_project_model::Project;
    use elp_project_model::ProjectAppData;
    use elp_project_model::buck::BuckQueryConfig;
    use elp_project_model::otp::Otp;

    use super::LoadConfig;
    use super::load_project_into;
    use crate::cli::Fake;

    #[test]
    fn disk_loader_seeds_an_expanded_host() {
        let dir = tempfile::tempdir().unwrap();
        let root = AbsPathBuf::assert_utf8(dunce::canonicalize(dir.path()).unwrap());
        std::fs::create_dir(root.join("src")).unwrap();
        let path = root.join("src/main.erl");
        std::fs::write(
            &path,
            r#"-module(main).
f() -> ok.
"#,
        )
        .unwrap();
        let app = ProjectAppData::fixture_app_data(
            AppName("selected".to_owned()),
            root.clone(),
            vec![],
            vec![root.join("src")],
            vec![],
        );
        let mut project = Project::empty(Otp {
            lib_dir: root.join("otp/lib"),
        });
        project.add_apps(vec![app]);
        let config = LoadConfig {
            include_otp: IncludeOtp::No,
            ..LoadConfig::new(
                elp_eqwalizer::Mode::Cli,
                BuckQueryConfig::BuildGeneratedCode,
            )
        };
        let mut loaded = load_project_into(
            &Fake::default(),
            project,
            config,
            ExpandedAnalysisHost::default(),
        )
        .unwrap();
        let path = VfsPath::from(path);
        let id = loaded
            .file_id(&path)
            .expect("selected loader must retain the file map's ID");
        assert_eq_expected!(
            r#"-module(main).
f() -> ok.
"#,
            &*loaded.analysis().file_text(id).unwrap()
        );
        assert_eq!(
            Some(loaded.project_input),
            loaded.analysis().project(id).unwrap(),
            "file and project IDs must belong to the selected storage"
        );
        loaded.apply_pending_changes(
            [(
                path.clone(),
                Some(
                    br#"-module(main).
f() -> changed.
"#
                    .to_vec(),
                ),
            )]
            .into_iter()
            .collect(),
        );
        assert_eq_expected!(
            r#"-module(main).
f() -> changed.
"#,
            &*loaded.analysis().file_text(id).unwrap()
        );
        loaded.apply_pending_changes([(path.clone(), None)].into_iter().collect());
        assert!(
            loaded.file_id(&path).is_none(),
            "selected deletion must update the same file map and storage"
        );
    }
}
