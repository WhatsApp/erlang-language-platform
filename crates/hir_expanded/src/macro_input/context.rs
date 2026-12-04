/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Source-ordered written bindings and a separate configured-value overlay.
//! Lossless definition inputs are requested only when a binding is selected.

use elp_base_db::App;
use elp_base_db::FileRange;
use elp_base_db::Project;
use elp_base_db::eetf::Term;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use hir::BuiltInMacro;
use hir::FormList;
use hir::FunctionImports;
use hir::InFile;
use hir::MacroName;
use hir::condition_expr::ConditionDiagnostic;
use hir::db::DefDatabase;
use hir::def_map_includes;
use hir::form_list::FormIdMap;
use hir::form_list::FormIdx;
use hir::form_list::PPConditionResult;
use hir::known;
use hir::preprocessor::ConditionExpansion;
use hir::preprocessor::DirectiveError;
use hir::preprocessor::MacroEnvironment;
use hir::preprocessor::PredefinedOverrides;
use hir::preprocessor::PreprocessorAnalysis;
use hir::preprocessor::PreprocessorFailure;
use hir::preprocessor::PreprocessorMacroDefs;
use hir::preprocessor::PreprocessorState;
use hir::preprocessor::analyze_with_condition_expansion;
use hir::preprocessor::macro_defs_with_condition_expansion;
use thiserror::Error;

use super::*;

#[derive(Clone, Debug, PartialEq)]
enum DefinitionValue {
    Written(InFile<DefineId>),
    Flag,
    Configured(Term),
    ConfiguredPredefined(Term),
    UndefinedPredefined,
    Predefined {
        kind: BuiltInMacroKind,
        value: BuiltInMacroValue,
    },
}

#[derive(Clone, Debug, PartialEq)]
enum BuiltInMacroValue {
    Atom(Name),
    Integer(u32),
    String(String),
}

type MacroValues = FxHashMap<MacroName, Arc<DefinitionValue>>;

impl DefinitionValue {
    fn is_predefined(&self) -> bool {
        matches!(
            self,
            Self::Predefined { .. } | Self::ConfiguredPredefined(_) | Self::UndefinedPredefined
        )
    }
}

#[derive(Debug, PartialEq)]
struct Definitions {
    written: Arc<FxHashMap<MacroName, InFile<DefineId>>>,
    values: Arc<MacroValues>,
    hidden_written: Arc<FxHashSet<Name>>,
}

#[derive(Clone, Copy)]
struct DefinitionScope<'a> {
    written: &'a FxHashMap<MacroName, InFile<DefineId>>,
    values: &'a MacroValues,
    hidden_written: &'a FxHashSet<Name>,
    conditional: Option<&'a PreprocessorState>,
}

impl DefinitionScope<'_> {
    fn value(&self, key: MacroName) -> Option<DefinitionValue> {
        if let Some(state) = self.conditional {
            if !state.has_external_binding(&key) {
                return None;
            }
            let overrides = state.predefined_overrides();
            let value = match *key.name() {
                name if name == *hir::known::MODULE => overrides
                    .module
                    .map(|name| (BuiltInMacro::MODULE, BuiltInMacroValue::Atom(name))),
                name if name == *hir::known::MODULE_STRING => overrides.module_string.map(|name| {
                    (
                        BuiltInMacro::MODULE_STRING,
                        BuiltInMacroValue::String(name.as_str().to_owned()),
                    )
                }),
                _ => None,
            };
            if let Some((builtin, value)) = value {
                return Some(DefinitionValue::Predefined {
                    kind: BuiltInMacroKind::Fixed(builtin),
                    value,
                });
            }
            // The initial FILE value may belong to the includer or predate -file.
            return self
                .values
                .get(&key)
                .map(Arc::as_ref)
                .filter(|value| {
                    !matches!(
                        value,
                        DefinitionValue::Predefined {
                            kind: BuiltInMacroKind::Fixed(BuiltInMacro::FILE),
                            ..
                        }
                    )
                })
                .cloned();
        }
        self.values.get(&key).map(Arc::as_ref).cloned()
    }
}

impl<'a> From<&'a Definitions> for DefinitionScope<'a> {
    fn from(definitions: &'a Definitions) -> Self {
        Self {
            written: &definitions.written,
            values: &definitions.values,
            hidden_written: &definitions.hidden_written,
            conditional: None,
        }
    }
}

#[derive(Debug, PartialEq)]
struct ContextData {
    app: App,
    project: Project,
    form_list: Arc<FormList>,
    form_id_map: Arc<FormIdMap>,
    analysis: Arc<PreprocessorAnalysis>,
    macro_defs: Arc<PreprocessorMacroDefs>,
    values: Arc<MacroValues>,
}

impl ContextData {
    fn directive_error(&self, id: FormId<ast::Form>) -> Option<&DirectiveError> {
        let errors = self.analysis.directive_errors();
        let index = errors
            .binary_search_by_key(&id.index(), |(form, _)| form.index())
            .ok()?;
        Some(&errors[index].1)
    }

    fn before_form(&self, id: FormId<ast::Form>) -> Option<Result<Definitions, MacroContextError>> {
        self.form_id_map.range(id)?;
        if let Some(failure) = self.analysis.failure_before(id) {
            return Some(Err(match failure {
                PreprocessorFailure::Include => MacroContextError::IncludeResolution,
                PreprocessorFailure::Conditional => MacroContextError::ConditionalSelection,
                PreprocessorFailure::RedefinedPredefined(name) => {
                    MacroContextError::RedefinedPredefined { name }
                }
            }));
        }
        if let Some(error) = self.directive_error(id) {
            return Some(Err((*error).into()));
        }
        let pp_ctx = self
            .form_id_map
            .lowered_form(id)
            .and_then(|idx| self.form_list.get(idx).pp_ctx(&self.form_list));
        if let Some(condition) = pp_ctx.and_then(|ctx| ctx.condition) {
            match self.analysis.is_condition_active(condition) {
                PPConditionResult::Active => {}
                PPConditionResult::Inactive => return Some(Err(MacroContextError::InactiveForm)),
                PPConditionResult::Unknown => {
                    return Some(Err(MacroContextError::ConditionalSelection));
                }
            }
        }
        let written = pp_ctx
            .and_then(|ctx| self.macro_defs.macro_defs_for_env(ctx.env))
            .cloned()
            .unwrap_or_default();
        let external = pp_ctx.and_then(|ctx| self.macro_defs.external_bindings_for_env(ctx.env));
        let (values, hidden_written) =
            before_form_values(&self.values, external, self.analysis.predefined_before(id));
        Some(Ok(Definitions {
            written,
            values,
            hidden_written: Arc::new(hidden_written),
        }))
    }
}

/// An unavailable context is not an empty successful definition environment.
#[derive(Clone, Debug, PartialEq, Error)]
pub enum MacroContextError {
    #[error("malformed preprocessor directive")]
    InvalidDirective,
    #[error("cannot apply -file while macro FILE is undefined")]
    FileDirectiveWithoutFile,
    #[error("cannot apply -module while macro {name} has no binding")]
    ModuleDirectiveWithoutBinding { name: Name },
    #[error("bad module declaration")]
    InvalidModuleDeclaration,
    #[error("Expanded HIR requires a literal module name")]
    NonLiteralModule,
    #[error("duplicate module attribute")]
    DuplicateModule,
    #[error("project context for {0:?} is unavailable")]
    MissingProjectContext(FileId),
    #[error("include resolution is not available")]
    IncludeResolution,
    #[error("conditional selection is not available")]
    ConditionalSelection,
    #[error("the form is in an inactive preprocessor branch")]
    InactiveForm,
    #[error("parse transforms are not available")]
    ParseTransform,
    #[error("configured macro is not an atom or a name/value pair")]
    InvalidConfiguration,
    #[error("the selected source has no file name")]
    UnavailableSourceName,
    #[error("cannot redefine predefined macro {name} without undefining it")]
    RedefinedPredefined { name: Name },
    #[error("configured macro {name} is already defined")]
    RedefinedConfigured { name: Name },
    #[error("macro {name} is unavailable in this context")]
    Unresolved { name: Name },
    #[error("macro {name} has no matching function-like arity")]
    WrongArity { name: Name },
    #[error("the definition context has changed")]
    StaleContext,
}

impl From<DirectiveError> for MacroContextError {
    fn from(error: DirectiveError) -> Self {
        match error {
            DirectiveError::MalformedFile => Self::InvalidDirective,
            DirectiveError::MalformedModule => Self::InvalidModuleDeclaration,
            DirectiveError::MissingFileBinding => Self::FileDirectiveWithoutFile,
            DirectiveError::MissingModuleBinding(name) => {
                Self::ModuleDirectiveWithoutBinding { name }
            }
            DirectiveError::RedefinedPredefined(name) => Self::RedefinedPredefined { name },
            DirectiveError::NonLiteralModule => Self::NonLiteralModule,
            DirectiveError::DuplicateModule => Self::DuplicateModule,
        }
    }
}

/// Recoverable macro directive errors, anchored to the directive or macro use.
pub fn macro_directive_errors(
    db: &dyn DefDatabase,
    file_id: FileId,
) -> Result<Vec<(TextRange, DirectiveError)>, MacroContextError> {
    let context = file_macro_availability_interned(db, InternedFileId::new(db, file_id))?;
    Ok(context
        .analysis
        .directive_errors()
        .iter()
        .filter_map(|(form, error)| Some((context.form_id_map.range(*form)?, *error)))
        .collect())
}

/// Include chains truncated by the preprocessor, ordered from the directive in
/// this file to the skipped directive.
pub fn include_depth_errors(
    db: &dyn DefDatabase,
    file_id: FileId,
) -> Result<Vec<Vec<FileRange>>, MacroContextError> {
    let context = file_macro_availability_interned(db, InternedFileId::new(db, file_id))?;
    Ok(context
        .analysis
        .include_depth_errors()
        .iter()
        .map(|chain| {
            chain
                .iter()
                .rev()
                .map(|include| {
                    let forms = db.file_form_list(include.file_id);
                    let range = forms[include.value].file_range(db, include.file_id);
                    FileRange {
                        file_id: include.file_id,
                        range,
                    }
                })
                .collect()
        })
        .collect())
}

fn before_form_values(
    base: &Arc<MacroValues>,
    external: Option<&std::collections::BTreeSet<MacroName>>,
    overrides: Option<&PredefinedOverrides>,
) -> (Arc<MacroValues>, FxHashSet<Name>) {
    let mut values = match external {
        Some(external) if !base.keys().all(|name| external.contains(name)) => Arc::new(
            base.iter()
                .filter(|(name, _)| external.contains(name))
                .map(|(name, value)| (*name, value.clone()))
                .collect(),
        ),
        _ => base.clone(),
    };
    let mut hidden_written = FxHashSet::default();
    if let Some(overrides) = overrides {
        let candidates = [
            (
                BuiltInMacro::FILE,
                overrides.file.as_deref().map(|file| {
                    BuiltInMacroValue::String(deterministic_source_name(file).to_owned())
                }),
            ),
            (
                BuiltInMacro::MODULE,
                overrides.module.map(BuiltInMacroValue::Atom),
            ),
            (
                BuiltInMacro::MODULE_STRING,
                overrides
                    .module_string
                    .map(|name| BuiltInMacroValue::String(name.as_str().to_owned())),
            ),
        ];
        for (builtin, value) in candidates {
            if let Some(value) = value {
                let key = builtin.name();
                hidden_written.insert(*key.name());
                Arc::make_mut(&mut values).insert(
                    key,
                    Arc::new(DefinitionValue::Predefined {
                        kind: BuiltInMacroKind::Fixed(builtin),
                        value,
                    }),
                );
            }
        }
    }
    (values, hidden_written)
}

fn resolve_definition<'a>(
    definitions: impl Into<DefinitionScope<'a>>,
    name: MacroName,
) -> Result<(DefinitionValue, bool), MacroContextError> {
    let definitions = definitions.into();
    let get = |key| {
        definitions.value(key).or_else(|| {
            if definitions.hidden_written.contains(key.name()) {
                return None;
            }
            definitions
                .written
                .get(&key)
                .copied()
                .map(DefinitionValue::Written)
        })
    };
    if let Some(value) = get(name) {
        if matches!(value, DefinitionValue::UndefinedPredefined) {
            return Err(MacroContextError::Unresolved { name: *name.name() });
        }
        return Ok((value, name.arity().is_some()));
    }
    if name.arity().is_some()
        && definitions.written.keys().any(|key| {
            key.name() == name.name()
                && key.arity().is_some()
                && !definitions.hidden_written.contains(key.name())
        })
    {
        return Err(MacroContextError::WrongArity { name: *name.name() });
    }
    get(name.with_arity(None))
        .filter(|value| !matches!(value, DefinitionValue::UndefinedPredefined))
        .map(|value| (value, false))
        .ok_or(MacroContextError::Unresolved { name: *name.name() })
}

fn deterministic_source_name(path: &str) -> &str {
    path.rsplit(['/', '\\'])
        .next()
        .filter(|name| !name.is_empty())
        .unwrap_or(path)
}

fn file_macro_contexts(
    db: &dyn DefDatabase,
    file_id: FileId,
) -> Result<Arc<ContextData>, MacroContextError> {
    file_macro_contexts_interned(db, InternedFileId::new(db, file_id))
}

#[salsa::tracked(returns(clone))]
fn file_macro_contexts_interned(
    db: &dyn DefDatabase,
    fid: InternedFileId,
) -> Result<Arc<ContextData>, MacroContextError> {
    file_macro_contexts_impl(db, fid, true)
}

#[salsa::tracked(returns(clone))]
fn file_macro_availability_interned(
    db: &dyn DefDatabase,
    fid: InternedFileId,
) -> Result<Arc<ContextData>, MacroContextError> {
    file_macro_contexts_impl(db, fid, false)
}

// The root and each include use the same initial dictionary. Keep this query
// independent of branch selection and track changes to the app configuration.
#[salsa::tracked(returns(clone))]
fn initial_macro_values(
    db: &dyn DefDatabase,
    fid: InternedFileId,
) -> Result<Arc<MacroValues>, MacroContextError> {
    let file_id = fid.file_id(db);
    let app = db
        .file_app(file_id)
        .ok_or(MacroContextError::MissingProjectContext(file_id))?;
    if !app.parse_transforms(db).is_empty() {
        return Err(MacroContextError::ParseTransform);
    }
    let (stem, extension) = db
        .file(file_id)
        .path(db)
        .name_and_extension()
        .ok_or(MacroContextError::UnavailableSourceName)?;
    let source_name = extension.map_or_else(|| stem.to_owned(), |ext| format!("{stem}.{ext}"));
    let is_header = extension == Some("hrl");
    let mut values = app_macro_values(db, app)?;
    let file_values = Arc::make_mut(&mut values);
    for (builtin, value) in [
        (
            BuiltInMacro::FILE,
            Some(BuiltInMacroValue::String(source_name)),
        ),
        (
            BuiltInMacro::MODULE,
            is_header.then(|| BuiltInMacroValue::Atom(Name::from_erlang_service("ELP_HEADER"))),
        ),
        (
            BuiltInMacro::MODULE_STRING,
            is_header.then(|| BuiltInMacroValue::String("ELP_HEADER".to_owned())),
        ),
    ] {
        if let Some(value) = value
            && let Some(entry) = file_values.get_mut(&builtin.name())
            && matches!(entry.as_ref(), DefinitionValue::UndefinedPredefined)
        {
            *entry = Arc::new(DefinitionValue::Predefined {
                kind: BuiltInMacroKind::Fixed(builtin),
                value,
            });
        }
    }
    Ok(values)
}

#[salsa::tracked(returns(clone))]
fn app_macro_values(db: &dyn DefDatabase, app: App) -> Result<Arc<MacroValues>, MacroContextError> {
    let mut values = FxHashMap::default();
    for (name, kind, value) in [
        (
            BuiltInMacro::LINE.name(),
            BuiltInMacroKind::Fixed(BuiltInMacro::LINE),
            BuiltInMacroValue::Integer(1),
        ),
        (
            BuiltInMacro::MACHINE.name(),
            BuiltInMacroKind::Fixed(BuiltInMacro::MACHINE),
            BuiltInMacroValue::Atom(*hir::known::BEAM),
        ),
        (
            MacroName::new(*hir::known::BEAM, None),
            BuiltInMacroKind::MachineFlag,
            BuiltInMacroValue::Atom(*hir::known::true_name),
        ),
        (
            BuiltInMacro::OTP_RELEASE.name(),
            BuiltInMacroKind::Fixed(BuiltInMacro::OTP_RELEASE),
            BuiltInMacroValue::Integer(BuiltInMacro::legacy_otp_release()),
        ),
    ] {
        values.insert(name, Arc::new(DefinitionValue::Predefined { kind, value }));
    }
    // Reserve these names before reading explicit configuration overrides.
    for built_in in [
        BuiltInMacro::FILE,
        BuiltInMacro::FUNCTION_NAME,
        BuiltInMacro::FUNCTION_ARITY,
        BuiltInMacro::MODULE,
        BuiltInMacro::MODULE_STRING,
    ] {
        values.insert(
            built_in.name(),
            Arc::new(DefinitionValue::UndefinedPredefined),
        );
    }
    values.insert(
        MacroName::new(Name::from_erlang_service("ELP_ERLANG_SERVICE"), None),
        Arc::new(DefinitionValue::Flag),
    );
    for term in app.macros(db).iter() {
        let (name, value, redefine) = match term {
            Term::Atom(atom) => (&atom.name, DefinitionValue::Flag, false),
            Term::Tuple(tuple) => match tuple.elements.as_slice() {
                [Term::Atom(name), value] => (
                    &name.name,
                    DefinitionValue::Configured(value.clone()),
                    false,
                ),
                [Term::Atom(name), value, Term::Atom(marker)] if marker.name == "redefine" => (
                    &name.name,
                    DefinitionValue::ConfiguredPredefined(value.clone()),
                    true,
                ),
                _ => return Err(MacroContextError::InvalidConfiguration),
            },
            _ => return Err(MacroContextError::InvalidConfiguration),
        };
        let key = MacroName::new(Name::from_erlang_service(name), None);
        if !redefine && let Some(previous) = values.get(&key) {
            return Err(if previous.is_predefined() {
                MacroContextError::RedefinedPredefined { name: *key.name() }
            } else {
                MacroContextError::RedefinedConfigured { name: *key.name() }
            });
        }
        values.insert(key, Arc::new(value));
    }
    Ok(Arc::new(values))
}

fn file_macro_contexts_impl(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    compute_macro_defs: bool,
) -> Result<Arc<ContextData>, MacroContextError> {
    let values = initial_macro_values(db, fid)?;
    let file_id = fid.file_id(db);
    let app = db
        .file_app(file_id)
        .ok_or(MacroContextError::MissingProjectContext(file_id))?;
    let project = app.project(db);
    let (form_list, form_id_map) = crate::file_form_list_with_source(db, file_id);
    let environment = expanded_environment(db, file_id, &values);
    let analysis = expanded_preprocessor_analysis(db, fid, environment.clone());
    let macro_defs = if compute_macro_defs {
        expanded_macro_defs(db, fid, environment)
    } else {
        Arc::default()
    };
    Ok(Arc::new(ContextData {
        app,
        project,
        form_list,
        form_id_map,
        analysis,
        macro_defs,
        values,
    }))
}

struct ExpandedConditions<'db> {
    db: &'db dyn DefDatabase,
    value_source: FileId,
}

impl ConditionExpansion for ExpandedConditions<'_> {
    fn expand(
        &self,
        form: InFile<FormId<ast::Form>>,
        expr: &ast::Expr,
        state: &PreprocessorState,
    ) -> Result<ast::Expr, ConditionDiagnostic> {
        expansion::expand_condition(self.db, form, expr, state, self.value_source)
            .map_err(|error| ConditionDiagnostic::new(error.to_string()))
    }

    fn analyze_include(
        &self,
        file_id: FileId,
        env: Arc<MacroEnvironment>,
    ) -> Arc<PreprocessorAnalysis> {
        expanded_preprocessor_analysis(self.db, InternedFileId::new(self.db, file_id), env)
    }
}

#[salsa::tracked(returns(clone))]
fn expanded_preprocessor_analysis(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorAnalysis> {
    let file_id = fid.file_id(db);
    let value_source = env.expanded_value_source().unwrap_or(file_id);
    analyze_with_condition_expansion(db, file_id, &env, &ExpandedConditions { db, value_source })
}

#[salsa::tracked(returns(clone))]
fn expanded_macro_defs(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorMacroDefs> {
    let file_id = fid.file_id(db);
    let value_source = env.expanded_value_source().unwrap_or(file_id);
    macro_defs_with_condition_expansion(db, file_id, &env, &ExpandedConditions { db, value_source })
}

fn expanded_environment(
    db: &dyn DefDatabase,
    file_id: FileId,
    values: &MacroValues,
) -> Arc<MacroEnvironment> {
    let module = match values.get(&BuiltInMacro::MODULE.name()).map(Arc::as_ref) {
        Some(DefinitionValue::Predefined {
            value: BuiltInMacroValue::Atom(name),
            ..
        }) => Some(*name),
        _ => None,
    };
    let module_string = match values
        .get(&BuiltInMacro::MODULE_STRING.name())
        .map(Arc::as_ref)
    {
        Some(DefinitionValue::Predefined {
            value: BuiltInMacroValue::String(name),
            ..
        }) => Some(Name::from_erlang_service(name)),
        _ => None,
    };
    let is_reserved_module = |name: MacroName, value: &DefinitionValue| {
        matches!(value, DefinitionValue::UndefinedPredefined)
            && [
                BuiltInMacro::MODULE.name(),
                BuiltInMacro::MODULE_STRING.name(),
            ]
            .contains(&name)
    };
    Arc::new(
        (*db.project_macro_environment(file_id))
            .clone()
            .for_expanded_forms()
            .with_initial_module_macros(module, module_string)
            .with_expanded_value_source(file_id)
            .with_predefined_macros(values.iter().filter_map(|(name, value)| {
                (value.is_predefined() && !is_reserved_module(*name, value)).then_some(*name)
            }))
            .with_undefined_predefined_macros(
                values
                    .iter()
                    .filter_map(|(name, value)| is_reserved_module(*name, value).then_some(*name)),
            ),
    )
}

/// Resolve function imports using Expanded branch and include selection.
fn expanded_function_imports(
    db: &dyn DefDatabase,
    file_id: FileId,
) -> Result<Arc<FunctionImports>, ExpansionError> {
    let fid = InternedFileId::new(db, file_id);
    let values = initial_macro_values(db, fid)?;
    function_imports(db, fid, expanded_environment(db, file_id, &values))
}

#[salsa::tracked(returns(clone))]
fn function_imports(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    env: Arc<MacroEnvironment>,
) -> Result<Arc<FunctionImports>, ExpansionError> {
    let file_id = fid.file_id(db);
    let analysis = expanded_preprocessor_analysis(db, fid, env.clone());
    if let Some(failure) = analysis.first_failure() {
        return Err(match failure {
            PreprocessorFailure::Include => MacroContextError::IncludeResolution,
            PreprocessorFailure::Conditional => MacroContextError::ConditionalSelection,
            PreprocessorFailure::RedefinedPredefined(name) => {
                MacroContextError::RedefinedPredefined { name }
            }
        }
        .into());
    }
    if analysis.final_state.is_none() {
        return Err(MacroContextError::IncludeResolution.into());
    }
    let (forms, _) = crate::file_form_list_with_source(db, file_id);
    let mut imports = FunctionImports::default();
    for (included, incoming) in def_map_includes(db, file_id, &forms, &env, &analysis) {
        let child = function_imports(db, InternedFileId::new(db, included), incoming)?;
        imports.merge(&child);
    }
    let parse = db.parse(file_id);
    let tree = parse.tree();
    for &idx in forms.forms() {
        if !matches!(idx, FormIdx::Import(_) | FormIdx::CompileOption(_)) {
            continue;
        }
        let form = forms.get(idx);
        if form
            .pp_ctx(&forms)
            .and_then(|pp| pp.condition)
            .is_some_and(|condition| {
                analysis.is_condition_active(condition) != PPConditionResult::Active
            })
        {
            continue;
        }
        // FormList is the written view. Do not infer a target from an
        // attribute that itself needs expansion.
        let syntax = form.form_id(&forms).get(&tree);
        if syntax
            .syntax()
            .descendants()
            .any(|node| ast::MacroCallExpr::can_cast(node.kind()))
        {
            return Err(MacroContextError::InvalidDirective.into());
        }
        match idx {
            FormIdx::Import(id) => imports.record_import(&forms, &forms[id]),
            FormIdx::CompileOption(id) => {
                if let Some(options) = forms[id].form_id.get(&tree).options() {
                    for atom in options.syntax().descendants().filter_map(ast::Atom::cast) {
                        imports.record_compile_atom(&atom);
                    }
                }
            }
            _ => unreachable!("only imports and compile options were selected"),
        }
    }
    Ok(Arc::new(imports))
}

/// Find forms present only when the project defines `TEST`, using Expanded selection.
pub fn test_only_form_ranges(
    db: &crate::Database,
    file_id: FileId,
) -> Result<Vec<TextRange>, ExpansionError> {
    let fid = InternedFileId::new(db, file_id);
    let values = initial_macro_values(db, fid)?;
    let env = expanded_environment(db, file_id, &values);
    let mut without_test = (*env).clone();
    if !without_test
        .externally_defined
        .remove(&MacroName::new(*known::TEST, None))
    {
        return Ok(Vec::new());
    }
    let configured = expanded_preprocessor_analysis(db, fid, env);
    let without = expanded_preprocessor_analysis(db, fid, Arc::new(without_test));
    let (forms, ids) = crate::file_form_list_with_source(db, file_id);
    Ok(ids
        .forms()
        .filter_map(|id| {
            let idx = ids.lowered_form(id)?;
            let condition = forms.get(idx).pp_ctx(&forms)?.condition?;
            (configured.is_condition_active(condition) == PPConditionResult::Active
                && without.is_condition_active(condition) == PPConditionResult::Inactive)
                .then(|| ids.range(id))
                .flatten()
        })
        .collect())
}

#[cfg(test)]
mod demand_tests;
mod expansion;
#[cfg(test)]
mod module_overlay_tests;
pub use expansion::BuiltInMacroKind;
pub use expansion::ExpandedForm;
pub use expansion::ExpandedFunctionClause;
pub use expansion::ExpandedProjection;
pub use expansion::ExpandedTokenId;
pub use expansion::ExpandedTokenOrigin;
pub use expansion::ExpansionError;
pub use expansion::ExpansionId;
pub use expansion::FormExpansion;
pub use expansion::MacroBoundary;
pub use expansion::MacroBoundaryIndex;
pub use expansion::MacroBoundaryKind;
pub use expansion::ParsedExpandedForm;
pub use expansion::ParsedProjection;

#[cfg(test)]
mod tests;
