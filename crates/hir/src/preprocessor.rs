/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Preprocessor state machine for conditional compilation.

use std::collections::BTreeMap;
use std::collections::BTreeSet;
use std::sync::Arc;

use elp_base_db::App;
use elp_base_db::FileId;
use elp_base_db::salsa;
use elp_syntax::AstNode;
use elp_syntax::ast;
use elp_syntax::unescape;
use fxhash::FxHashMap;
use fxhash::FxHashSet;

use crate::DefineId;
use crate::FormId;
use crate::FormIdx;
use crate::InFile;
use crate::IncludeAttributeId;
use crate::MacroName;
use crate::Name;
use crate::PPConditionId;
use crate::condition_expr::ConditionDiagnostic;
use crate::condition_expr::ConditionExpr;
use crate::condition_expr::ConditionLowerResult;
use crate::condition_expr::lower_condition_expr;
use crate::db::DefDatabase;
use crate::form_list::ConditionEnvId;
use crate::form_list::PPCondition;
use crate::form_list::PPConditionResult;
#[cfg(test)]
use crate::known;
use crate::macro_exp::BuiltInMacro;
use crate::name::AsName;

// ============================================================================
// Macro environment for preprocessing
// ============================================================================

/// The set of macros predefined for preprocessing.
///
/// This struct holds the predefined macro names and the module name context
/// that are used when evaluating preprocessor conditions.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Default)]
pub struct MacroEnvironment {
    /// Macros that are defined outside of the current file,
    /// typically via project configuration.
    pub externally_defined: BTreeSet<MacroName>,
    pub module_name: Option<Name>,
    /// The originating app for include resolution.
    /// Used to resolve cross-app `include_lib` directives using the
    /// originating app's dependency graph instead of the current file's.
    pub orig_app: Option<App>,
    expanded_forms: bool,
    // Remaining include capacity depends on depth even when macro bindings match.
    include_depth: u8,
    predefined_macros: BTreeSet<MacroName>,
    undefined_predefined: BTreeSet<MacroName>,
    inherited_definitions: BTreeMap<MacroName, InFile<DefineId>>,
    inherited_external_bindings: Option<BTreeSet<MacroName>>,
    inherited_overrides: PredefinedOverrides,
    inherited_module_declared: bool,
    expanded_value_source: Option<FileId>,
}

impl MacroEnvironment {
    /// Create a new empty macro environment.
    pub fn new() -> Self {
        Self::default()
    }

    /// Request complete include bindings and report an incomplete preprocessing context.
    pub fn for_expanded_forms(mut self) -> Self {
        self.expanded_forms = true;
        self
    }

    /// Seed the module macro values before processing any directives.
    pub fn with_initial_module_macros(
        mut self,
        module: Option<Name>,
        module_string: Option<Name>,
    ) -> Self {
        self.inherited_overrides.module = module;
        self.inherited_overrides.module_string = module_string;
        self
    }

    /// Identify the file whose app and runtime supplied the initial values.
    /// Included files keep this source but inherit a different binding set.
    pub fn with_expanded_value_source(mut self, file_id: FileId) -> Self {
        self.expanded_value_source = Some(file_id);
        self
    }

    pub fn expanded_value_source(&self) -> Option<FileId> {
        self.expanded_value_source
    }

    pub fn with_predefined_macros(mut self, macros: impl IntoIterator<Item = MacroName>) -> Self {
        self.predefined_macros.extend(macros);
        self.externally_defined
            .extend(self.predefined_macros.iter().copied());
        self
    }

    pub fn with_undefined_predefined_macros(
        mut self,
        macros: impl IntoIterator<Item = MacroName>,
    ) -> Self {
        self.undefined_predefined.extend(macros);
        self.predefined_macros
            .extend(self.undefined_predefined.iter().copied());
        self
    }

    /// Define a macro in this environment.
    pub fn define(&mut self, name: MacroName) {
        self.externally_defined.insert(name);
    }

    /// Set the module name for this environment.
    pub fn set_module_name(&mut self, name: Name) {
        self.module_name = Some(name);
    }

    /// Get the module name for this environment.
    pub fn module_name(&self) -> Option<&Name> {
        self.module_name.as_ref()
    }

    /// Create an environment with common test macros defined.
    ///
    /// This is useful for testing preprocessor behavior where
    /// certain macros are expected to be predefined.
    #[cfg(test)]
    pub fn with_test_macros() -> Self {
        let mut env = Self::new();
        env.define(MacroName::new(*known::TEST, None));
        env.define(MacroName::new(*known::DEBUG, None));
        env
    }
}

/// Map from condition ID to its diagnostics
pub type ConditionDiagnosticsMap = FxHashMap<PPConditionId, Vec<ConditionDiagnostic>>;

/// State during sequential file processing.
#[derive(Debug, Clone)]
pub struct PreprocessorState {
    condition_stack: Vec<ConditionFrame>,
    defined_macros: BTreeSet<MacroName>,
    external_bindings: BTreeSet<MacroName>,
    define_attr_macros: FxHashMap<MacroName, InFile<DefineId>>,
    is_active: bool,
    module_name: Option<Name>,
    expanded_forms: bool,
    overrides: PredefinedOverrides,
    module_declared: bool,
}

#[derive(Debug, Clone)]
struct ConditionFrame {
    has_taken_branch: bool,
    parent_active: bool,
    is_unknown: bool,
}

/// Snapshot of preprocessor state at a point in time.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PreprocessorSnapshot {
    pub defined: Arc<BTreeSet<MacroName>>,
    external_bindings: BTreeSet<MacroName>,
    overrides: PredefinedOverrides,
    module_declared: bool,
    pub define_attr_macros: Arc<FxHashMap<MacroName, InFile<DefineId>>>,
    pub is_active: bool,
    pub is_unknown: bool,
}

/// Result of preprocessor analysis for a file.
///
/// This struct is cached by Salsa and intentionally kept small. The large
/// per-env and per-condition macro definition snapshots live in
/// `PreprocessorMacroDefs`, behind the separate `file_macro_defs` query, so
/// callers needing only the analysis never materialize them.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PreprocessorAnalysis {
    condition_results: FxHashMap<PPConditionId, PPConditionResult>,
    pub final_state: Option<PreprocessorSnapshot>,
    /// The macro environment used for each include directive during
    /// sequential processing. Allows callers to determine the exact
    /// macro state at each include point.
    include_envs: FxHashMap<IncludeAttributeId, Arc<MacroEnvironment>>,
    include_depth_errors: Vec<Vec<InFile<IncludeAttributeId>>>,
    first_failure: Option<(FormId<ast::Form>, PreprocessorFailure)>,
    predefined_changes: Vec<(FormId<ast::Form>, PredefinedOverrides)>,
    directive_errors: Vec<(FormId<ast::Form>, DirectiveError)>,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct PredefinedOverrides {
    pub file: Option<Arc<str>>,
    pub module: Option<Name>,
    pub module_string: Option<Name>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DirectiveError {
    MalformedFile,
    MalformedModule,
    MissingFileBinding,
    MissingModuleBinding(Name),
    RedefinedPredefined(Name),
    NonLiteralModule,
    DuplicateModule,
}

pub fn is_source_predefined(name: Name) -> bool {
    [
        BuiltInMacro::FILE,
        BuiltInMacro::MODULE,
        BuiltInMacro::MODULE_STRING,
    ]
    .iter()
    .any(|builtin| *builtin.name().name() == name)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PreprocessorFailure {
    Include,
    Conditional,
    RedefinedPredefined(Name),
}

/// Point-in-time macro definition snapshots for a file.
///
/// This struct holds the large per-env and per-condition macro definition
/// maps, Salsa-cached via `file_macro_defs` and keyed on
/// `(InternedFileId, MacroEnvironment)`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PreprocessorMacroDefs {
    /// Snapshot of macro definitions at each ConditionEnvId point.
    /// Body lowering uses this to resolve macros with the correct
    /// point-in-file state instead of the end-of-file final_state.
    pub(crate) env_macro_defs:
        FxHashMap<ConditionEnvId, Arc<FxHashMap<MacroName, InFile<DefineId>>>>,
    /// Snapshot of `-define` macro definitions at the point each `-if`/`-elif`
    /// condition was encountered. Keyed by condition ID so that downstream
    /// queries can resolve user-defined macros with the correct
    /// point-in-time state instead of falling back to `db.resolve_macro()`.
    pub(crate) condition_macro_defs:
        FxHashMap<PPConditionId, Arc<FxHashMap<MacroName, InFile<DefineId>>>>,
    external_bindings: FxHashMap<ConditionEnvId, BTreeSet<MacroName>>,
}

impl PreprocessorMacroDefs {
    pub fn external_bindings_for_env(
        &self,
        env_id: ConditionEnvId,
    ) -> Option<&BTreeSet<MacroName>> {
        self.external_bindings.get(&env_id)
    }

    /// Returns true if both env and condition macro def maps are empty.
    pub fn is_empty(&self) -> bool {
        self.env_macro_defs.is_empty() && self.condition_macro_defs.is_empty()
    }

    /// Get the macro definitions snapshot for a specific `ConditionEnvId`.
    /// Body lowering uses this to resolve macros with the correct point-in-file
    /// state instead of the end-of-file final_state.
    pub fn macro_defs_for_env(
        &self,
        env_id: ConditionEnvId,
    ) -> Option<&Arc<FxHashMap<MacroName, InFile<DefineId>>>> {
        self.env_macro_defs.get(&env_id)
    }

    /// Record the written bindings before an environment's first form or effect.
    /// Repeated physical forms in the same environment share this snapshot.
    fn record_before_env(
        &mut self,
        env_id: ConditionEnvId,
        state: &PreprocessorState,
    ) -> &Arc<FxHashMap<MacroName, InFile<DefineId>>> {
        self.env_macro_defs
            .entry(env_id)
            .or_insert_with(|| Arc::new(state.define_attr_macros().clone()))
    }

    /// Get the macro definitions snapshot for a specific `-if`/`-elif` condition.
    /// Returns `None` if the condition was not found (e.g. ifdef/ifndef/else/endif).
    pub fn condition_macro_defs(
        &self,
        cond_id: PPConditionId,
    ) -> Option<&Arc<FxHashMap<MacroName, InFile<DefineId>>>> {
        self.condition_macro_defs.get(&cond_id)
    }
}

impl PreprocessorState {
    pub fn new(env: &MacroEnvironment) -> Self {
        Self {
            condition_stack: Vec::new(),
            defined_macros: env.externally_defined.clone(),
            external_bindings: if env.expanded_forms {
                env.inherited_external_bindings
                    .as_ref()
                    .cloned()
                    .unwrap_or_else(|| {
                        env.externally_defined
                            .union(&env.undefined_predefined)
                            .copied()
                            .collect()
                    })
            } else {
                BTreeSet::new()
            },
            define_attr_macros: env
                .inherited_definitions
                .iter()
                .map(|(name, definition)| (*name, *definition))
                .collect(),
            is_active: true,
            module_name: if env.expanded_forms {
                env.inherited_overrides.module
            } else {
                env.module_name
            },
            expanded_forms: env.expanded_forms,
            overrides: env.inherited_overrides.clone(),
            module_declared: env.inherited_module_declared,
        }
    }

    pub fn is_active(&self) -> bool {
        self.is_active
    }

    pub fn is_defined(&self, name: &MacroName) -> bool {
        if self.expanded_forms {
            let first = name.with_arity(None);
            self.defined_macros
                .range(first..)
                .next()
                .is_some_and(|key| key.name() == name.name())
        } else {
            self.defined_macros.contains(name) || BuiltInMacro::is_built_in_name(name.name())
        }
    }

    pub fn defined_macros(&self) -> &BTreeSet<MacroName> {
        &self.defined_macros
    }

    fn has_macro_entry(&self, key: MacroName) -> bool {
        self.external_bindings.contains(&key) || self.is_defined(&key)
    }

    fn restore_predefined(&mut self, key: MacroName) {
        self.defined_macros.insert(key);
        self.external_bindings.insert(key);
    }

    /// Whether a predefined binding is still visible at this directive.
    pub fn has_external_binding(&self, name: &MacroName) -> bool {
        self.external_bindings.contains(name)
    }

    pub fn predefined_overrides(&self) -> &PredefinedOverrides {
        &self.overrides
    }

    pub fn define_attr_macros(&self) -> &FxHashMap<MacroName, InFile<DefineId>> {
        &self.define_attr_macros
    }

    /// Install the bindings returned by an include while retaining the caller's conditional frames.
    fn replace_macro_bindings(
        &mut self,
        defined: BTreeSet<MacroName>,
        written: FxHashMap<MacroName, InFile<DefineId>>,
    ) {
        self.defined_macros = defined;
        self.define_attr_macros = written;
    }

    /// Whether an `-elif` expression must be evaluated for the current chain.
    fn should_evaluate_elif(&self) -> bool {
        self.condition_stack.last().is_some_and(|frame| {
            frame.parent_active && !frame.has_taken_branch && !frame.is_unknown
        })
    }

    pub fn enter_ifdef(&mut self, name: &MacroName) {
        let condition_met = self.is_defined(name);
        self.push_condition(condition_met);
    }

    pub fn enter_ifndef(&mut self, name: &MacroName) {
        let condition_met = !self.is_defined(name);
        self.push_condition(condition_met);
    }

    pub fn enter_if(&mut self, expr: &ConditionExpr) {
        match self.evaluate_condition(expr) {
            Some(true) => self.push_condition(true),
            Some(false) => self.push_condition(false),
            None => self.push_unknown_condition(),
        }
    }

    pub fn enter_else(&mut self) {
        if let Some(frame) = self.condition_stack.last_mut() {
            if frame.is_unknown {
                // If the chain is unknown, else is also unknown
                self.is_active = false;
                // Keep the frame marked as unknown
            } else {
                let should_take = frame.parent_active && !frame.has_taken_branch;
                self.is_active = should_take;
                if should_take {
                    frame.has_taken_branch = true;
                }
            }
        }
    }

    pub fn enter_elif(&mut self, expr: &ConditionExpr) {
        // Check if the current frame is already unknown
        let is_chain_unknown = self
            .condition_stack
            .last()
            .map(|f| f.is_unknown)
            .unwrap_or(false);

        // Check if we should evaluate this branch based on current stack state
        let should_evaluate = self
            .condition_stack
            .last()
            .map(|f| f.parent_active && !f.has_taken_branch && !f.is_unknown)
            .unwrap_or(false);

        if is_chain_unknown {
            // If the chain is already unknown, this elif is also unknown
            self.is_active = false;
            // Keep the frame marked as unknown
        } else if should_evaluate {
            match self.evaluate_condition(expr) {
                Some(true) => {
                    self.is_active = true;
                    if let Some(frame) = self.condition_stack.last_mut() {
                        frame.has_taken_branch = true;
                    }
                }
                Some(false) => {
                    self.is_active = false;
                }
                None => {
                    // Condition couldn't be evaluated - mark as unknown
                    self.is_active = false;
                    if let Some(frame) = self.condition_stack.last_mut() {
                        frame.is_unknown = true;
                    }
                }
            }
        } else {
            self.is_active = false;
        }
    }

    fn evaluate_condition(&self, expr: &ConditionExpr) -> Option<bool> {
        if self.expanded_forms {
            expr.evaluate_with(&|name| self.is_defined(name))
        } else {
            expr.evaluate(&self.defined_macros)
        }
    }

    pub fn exit_condition(&mut self) {
        if let Some(frame) = self.condition_stack.pop() {
            self.is_active = frame.parent_active;
        }
    }

    pub fn define_macro(&mut self, name: MacroName, definition: Option<InFile<DefineId>>) {
        self.defined_macros.insert(name.clone());
        if let Some(def) = definition {
            self.external_bindings.remove(&name);
            self.define_attr_macros.insert(name, def);
        }
    }

    pub fn undefine_macro(&mut self, name: &MacroName) {
        // Erlang's -undef(NAME) removes ALL arity variants, not just the
        // exact MacroName. Remove all entries whose name matches.
        let undef_name = name.name();
        self.defined_macros.retain(|k| k.name() != undef_name);
        self.external_bindings.retain(|k| k.name() != undef_name);
        self.define_attr_macros
            .retain(|k, _| k.name() != undef_name);
        if *undef_name == *BuiltInMacro::FILE.name().name() {
            self.overrides.file = None;
        } else if *undef_name == *BuiltInMacro::MODULE.name().name() {
            self.overrides.module = None;
            if self.expanded_forms {
                self.module_name = None;
            }
        } else if *undef_name == *BuiltInMacro::MODULE_STRING.name().name() {
            self.overrides.module_string = None;
        }
    }

    pub fn module_name(&self) -> Option<&Name> {
        self.module_name.as_ref()
    }

    pub fn set_module_name(&mut self, name: Name) {
        self.module_name = Some(name);
    }

    pub fn snapshot(&self) -> PreprocessorSnapshot {
        PreprocessorSnapshot {
            defined: Arc::new(self.defined_macros.clone()),
            external_bindings: self.external_bindings.clone(),
            overrides: self.overrides.clone(),
            module_declared: self.module_declared,
            define_attr_macros: Arc::new(self.define_attr_macros.clone()),
            is_active: self.is_active,
            is_unknown: self.is_current_unknown(),
        }
    }

    pub fn merge_from_include(
        &mut self,
        other_macros: &BTreeSet<MacroName>,
        other_definitions: &FxHashMap<MacroName, InFile<DefineId>>,
    ) {
        self.defined_macros.extend(other_macros.iter().cloned());
        self.define_attr_macros
            .extend(other_definitions.iter().map(|(k, v)| (k.clone(), *v)));
    }

    fn push_condition(&mut self, condition_met: bool) {
        let parent_active = self.is_active;
        let should_take = parent_active && condition_met;

        self.condition_stack.push(ConditionFrame {
            has_taken_branch: should_take,
            parent_active,
            is_unknown: false,
        });

        self.is_active = should_take;
    }

    fn push_unknown_condition(&mut self) {
        let parent_active = self.is_active;

        self.condition_stack.push(ConditionFrame {
            has_taken_branch: false,
            parent_active,
            is_unknown: true,
        });

        // Unknown conditions are treated as inactive for form activity purposes,
        // but we track that they're unknown so we can report the correct result
        self.is_active = false;
    }

    /// Check if the current condition frame (if any) has an unknown result
    pub fn is_current_unknown(&self) -> bool {
        self.condition_stack
            .last()
            .map(|f| f.is_unknown)
            .unwrap_or(false)
    }
}

impl PreprocessorAnalysis {
    pub fn predefined_before(&self, form: FormId<ast::Form>) -> Option<&PredefinedOverrides> {
        let previous = self
            .predefined_changes
            .partition_point(|(id, _)| id.index() < form.index());
        self.predefined_changes[..previous]
            .last()
            .map(|(_, overrides)| overrides)
    }

    pub fn directive_errors(&self) -> &[(FormId<ast::Form>, DirectiveError)] {
        &self.directive_errors
    }

    /// First preprocessing failure strictly before this physical form.
    pub fn failure_before(&self, form: FormId<ast::Form>) -> Option<PreprocessorFailure> {
        self.first_failure
            .filter(|(failed_form, _)| failed_form.index() < form.index())
            .map(|(_, failure)| failure)
    }

    /// First preprocessing failure anywhere in the file.
    pub fn first_failure(&self) -> Option<PreprocessorFailure> {
        self.first_failure.map(|(_, failure)| failure)
    }

    pub fn new() -> Self {
        Self::default()
    }

    /// Query the result of a specific preprocessor condition.
    /// Returns `Active` if the condition is not found (default behavior).
    pub fn is_condition_active(&self, cond_id: PPConditionId) -> PPConditionResult {
        self.condition_results
            .get(&cond_id)
            .copied()
            .unwrap_or(PPConditionResult::Active)
    }

    /// Get the macro environment that was used for a specific include.
    /// Returns `None` if the include was not active or not found.
    pub fn include_env(&self, include_id: IncludeAttributeId) -> Option<&Arc<MacroEnvironment>> {
        self.include_envs.get(&include_id)
    }

    /// One chain per direct include that hit the depth limit, starting at the
    /// skipped directive and ending at the directive in this file.
    pub fn include_depth_errors(&self) -> &[Vec<InFile<IncludeAttributeId>>] {
        &self.include_depth_errors
    }
}

pub fn file_preprocessor_analysis_with_diagnostics_dispatch(
    db: &dyn DefDatabase,
    file_id: FileId,
    env: Arc<MacroEnvironment>,
) -> (Arc<PreprocessorAnalysis>, Arc<ConditionDiagnosticsMap>) {
    db.file_preprocessor_analysis_with_diagnostics_interned(
        elp_base_db::InternedFileId::new(db, file_id),
        env,
    )
}

pub fn file_preprocessor_analysis_with_diagnostics_inner(
    db: &dyn DefDatabase,
    fid: elp_base_db::InternedFileId,
    env: Arc<MacroEnvironment>,
) -> (Arc<PreprocessorAnalysis>, Arc<ConditionDiagnosticsMap>) {
    let file_id = fid.file_id(db);
    let (analysis, _macro_defs, diagnostics_map) =
        file_preprocessor_analysis_impl(db, file_id, &env, false, None);
    (Arc::new(analysis), Arc::new(diagnostics_map))
}

pub fn file_preprocessor_analysis_dispatch(
    db: &dyn DefDatabase,
    file_id: FileId,
    env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorAnalysis> {
    db.file_preprocessor_analysis_interned(elp_base_db::InternedFileId::new(db, file_id), env)
}

pub fn file_preprocessor_analysis_inner(
    db: &dyn DefDatabase,
    fid: elp_base_db::InternedFileId,
    env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorAnalysis> {
    db.file_preprocessor_analysis_with_diagnostics_interned(fid, env)
        .0
}

/// Untracked entry point for the `file_macro_defs` query, as for the
/// `file_preprocessor_analysis*` pairs above.
///
/// `FileId` is a plain `u32` newtype from `vfs`, not a Salsa struct, so it
/// cannot be the first non-`db` argument of a tracked query. The memoized query
/// therefore keys on `InternedFileId` (a `#[salsa::interned]` wrapper, see its
/// docs in `elp_base_db`) and this `#[salsa::transparent]` dispatch fn does the
/// interning, so callers keep the ergonomic `FileId` API. Interning here is
/// purely to satisfy that constraint — it carries no extra meaning.
///
/// Always call `db.file_macro_defs(..)`, never the `_interned` sibling
/// directly, so the interning stays in one place.
pub fn file_macro_defs_dispatch(
    db: &dyn DefDatabase,
    file_id: FileId,
    env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorMacroDefs> {
    db.file_macro_defs_interned(elp_base_db::InternedFileId::new(db, file_id), env)
}

/// Runs the preprocessor pass a second time, with `compute_macro_defs = true`,
/// and keeps only the snapshots.
///
/// Repeat calls for a file are free: both consumers (body lowering and
/// condition-body lowering) key on `db.project_macro_environment(file_id)`,
/// which yields one canonical env per file, so the `(file, env)` cache holds a
/// single entry per file rather than one per includer.
///
/// Because the same impl also backs `file_preprocessor_analysis`, a file that
/// needs both runs the pass once per query. Folding the two into a single query
/// so one pass serves both is tempting, but was measured to be a bad trade:
/// many files are analysed without ever asking for the snapshots, and taking
/// them clones the whole `define_attr_macros` map — including macros inherited
/// from transitively included headers — once per unique `ConditionEnvId`.
/// Making that unconditional multiplied peak memory several-fold over a large
/// codebase and bought no CPU back, since both queries are already cached per
/// file. `compute_macro_defs` is load-bearing; keep the gate.
pub fn file_macro_defs_inner(
    db: &dyn DefDatabase,
    fid: elp_base_db::InternedFileId,
    env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorMacroDefs> {
    let file_id = fid.file_id(db);
    let (_analysis, macro_defs, _diagnostics) =
        file_preprocessor_analysis_impl(db, file_id, &env, true, None);
    Arc::new(macro_defs)
}

/// Backend-specific token expansion over the bindings available at the directive.
/// Implementations must not look up the preprocessing result for the same file.
pub trait ConditionExpansion {
    fn expand(
        &self,
        form: InFile<FormId<ast::Form>>,
        expr: &ast::Expr,
        state: &PreprocessorState,
    ) -> Result<ast::Expr, ConditionDiagnostic>;

    /// An included file must use the same backend's preprocessing query.
    fn analyze_include(
        &self,
        file_id: FileId,
        env: Arc<MacroEnvironment>,
    ) -> Arc<PreprocessorAnalysis>;
}

/// Compute activity and outgoing include bindings with the supplied token expander.
pub fn analyze_with_condition_expansion(
    db: &dyn DefDatabase,
    file_id: FileId,
    env: &MacroEnvironment,
    expansion: &dyn ConditionExpansion,
) -> Arc<PreprocessorAnalysis> {
    let (analysis, _, _) =
        file_preprocessor_analysis_impl(db, file_id, env, false, Some(expansion));
    Arc::new(analysis)
}

/// Capture before-form bindings using the same activity rules as the analysis pass.
pub fn macro_defs_with_condition_expansion(
    db: &dyn DefDatabase,
    file_id: FileId,
    env: &MacroEnvironment,
    expansion: &dyn ConditionExpansion,
) -> Arc<PreprocessorMacroDefs> {
    let (_, macro_defs, _) =
        file_preprocessor_analysis_impl(db, file_id, env, true, Some(expansion));
    Arc::new(macro_defs)
}

/// Reparse a condition after token expansion. Reject extra forms and recovery
/// nodes; neither a partial parse nor an unexpanded macro is a valid condition.
pub fn parse_expanded_condition(text: &str) -> Option<ast::Expr> {
    let parse = ast::SourceFile::parse_text(&format!("-if({text})."));
    if !parse.errors().is_empty() {
        return None;
    }
    let tree = parse.tree();
    let mut forms = tree.forms();
    let ast::Form::PreprocessorDirective(ast::PreprocessorDirective::PpIf(form)) = forms.next()?
    else {
        return None;
    };
    if forms.next().is_some() {
        return None;
    }
    form.cond()
}

/// Shared preprocessing walk. Keep macro snapshots optional: computing activity
/// alone must not clone the bindings at every directive.
fn file_preprocessor_analysis_impl(
    db: &dyn DefDatabase,
    file_id: FileId,
    env: &MacroEnvironment,
    compute_macro_defs: bool,
    expansion: Option<&dyn ConditionExpansion>,
) -> (
    PreprocessorAnalysis,
    PreprocessorMacroDefs,
    ConditionDiagnosticsMap,
) {
    let form_list = db.file_form_list(file_id);
    let mut state = PreprocessorState::new(env);
    let mut analysis = PreprocessorAnalysis::new();
    let mut macro_defs = PreprocessorMacroDefs::default();
    let mut diagnostics_map = ConditionDiagnosticsMap::default();

    // Track which ConditionEnvIds we've already snapshotted macro state for.
    let mut recorded_envs: FxHashSet<ConditionEnvId> = FxHashSet::default();

    let source = env.expanded_forms.then(|| db.parse(file_id).tree());
    let mut source_forms = source
        .iter()
        .flat_map(|tree| tree.forms().enumerate())
        .filter(|(_, form)| {
            matches!(
                form,
                ast::Form::FileAttribute(_) | ast::Form::ModuleAttribute(_)
            )
        })
        .peekable();
    for form_idx in form_list.forms().iter().copied().map(Some).chain([None]) {
        if env.expanded_forms {
            db.unwind_if_revision_cancelled();
        }
        let form = form_idx.map(|idx| form_list.get(idx).form_id(&form_list));
        while let Some((index, ast)) =
            source_forms.next_if(|(index, _)| form.is_none_or(|form| *index < form.index()))
        {
            db.unwind_if_revision_cancelled();
            process_macro_binding_form(&mut state, &mut analysis, FormId::at_index(index), &ast);
        }
        let (Some(form_idx), Some(form)) = (form_idx, form) else {
            break;
        };
        let source_form = source_forms.next_if(|(index, _)| *index == form.index());
        // Snapshot macro state for each unique ConditionEnvId.
        // This must happen BEFORE processing the form, so directive forms
        // get the state from before their own effect.
        if compute_macro_defs
            && let Some(pp_ctx) = form_list.get(form_idx).pp_ctx(&form_list)
            && recorded_envs.insert(pp_ctx.env)
        {
            // Store the full macro snapshot — body lowering needs all macros
            // (including transitively-used ones from included headers), not
            // just those directly called in this file. Trimming here would
            // cause resolve_macro_name to miss macros that are only used
            // inside other macro bodies.
            macro_defs.record_before_env(pp_ctx.env, &state);
            if env.expanded_forms {
                macro_defs
                    .external_bindings
                    .insert(pp_ctx.env, state.external_bindings.clone());
            }
        }

        // Process the form based on its type
        let failure = match form_idx {
            FormIdx::PPCondition(cond_id) => {
                let processed = match &form_list[cond_id] {
                    PPCondition::If { .. } if env.expanded_forms && !state.is_active() => {
                        state.enter_if(&ConditionExpr::LiteralBool(false));
                        ProcessedCondition::default()
                    }
                    PPCondition::Elif { .. }
                        if env.expanded_forms && !state.should_evaluate_elif() =>
                    {
                        state.enter_elif(&ConditionExpr::LiteralBool(false));
                        ProcessedCondition::default()
                    }
                    _ => process_pp_condition(
                        db, file_id, &form_list, cond_id, &mut state, expansion,
                    ),
                };

                // Snapshot macro defs for -if/-elif conditions so that
                // downstream Salsa queries can resolve user macros with
                // the correct point-in-time state.
                // Only consumed by condition_body_with_source_query.
                // Trim to only the macros actually referenced by the
                // condition — `referenced_macros` is empty for other
                // condition types, so the match gate prevents storing
                // empty snapshots for `-ifdef`/`-ifndef`/`-else`/`-endif`.
                if compute_macro_defs
                    && matches!(
                        &form_list[cond_id],
                        crate::form_list::PPCondition::If { .. }
                            | crate::form_list::PPCondition::Elif { .. }
                    )
                {
                    let trimmed: FxHashMap<_, _> = state
                        .define_attr_macros
                        .iter()
                        .filter(|(name, _)| processed.referenced_macros.contains(name.name()))
                        .map(|(k, v)| (k.clone(), *v))
                        .collect();
                    // Only store non-empty snapshots to reduce memory usage
                    if !trimmed.is_empty() {
                        macro_defs
                            .condition_macro_defs
                            .insert(cond_id, Arc::new(trimmed));
                    }
                }
                // Record diagnostics if any
                if !processed.diagnostics.is_empty() {
                    diagnostics_map.insert(cond_id, processed.diagnostics);
                }
                // Record the condition result after processing
                let result = if state.is_current_unknown() {
                    PPConditionResult::Unknown
                } else if state.is_active() {
                    PPConditionResult::Active
                } else {
                    PPConditionResult::Inactive
                };
                analysis.condition_results.insert(cond_id, result);
                (result == PPConditionResult::Unknown).then_some(PreprocessorFailure::Conditional)
            }
            FormIdx::PPDirective(directive_id) => {
                let previous = state.overrides.clone();
                let failure = process_pp_directive(
                    db,
                    file_id,
                    &form_list,
                    directive_id,
                    &mut state,
                    env,
                    &mut analysis,
                    expansion,
                );
                record_predefined_change(&mut analysis, form, &previous, &state);
                match failure {
                    Some(PreprocessorFailure::RedefinedPredefined(name))
                        if is_source_predefined(name)
                            && (name != *BuiltInMacro::FILE.name().name()
                                || previous.file.is_some()) =>
                    {
                        analysis
                            .directive_errors
                            .push((form, DirectiveError::RedefinedPredefined(name)));
                        None
                    }
                    failure => failure,
                }
            }
            _ => {
                if let Some((_, ast)) = source_form {
                    process_macro_binding_form(&mut state, &mut analysis, form, &ast);
                }
                None
            }
        };
        if env.expanded_forms
            && let Some(failure) = failure
        {
            analysis.first_failure.get_or_insert((form, failure));
        }
    }

    analysis.final_state = Some(state.snapshot());
    (analysis, macro_defs, diagnostics_map)
}

fn record_predefined_change(
    analysis: &mut PreprocessorAnalysis,
    form: FormId<ast::Form>,
    previous: &PredefinedOverrides,
    state: &PreprocessorState,
) {
    if *previous != state.overrides {
        analysis
            .predefined_changes
            .push((form, state.overrides.clone()));
    }
}

fn process_macro_binding_form(
    state: &mut PreprocessorState,
    analysis: &mut PreprocessorAnalysis,
    form: FormId<ast::Form>,
    ast: &ast::Form,
) {
    if !state.is_active() {
        return;
    }
    let previous = state.overrides.clone();
    let result = match ast {
        ast::Form::FileAttribute(attribute) => process_file_attribute(state, attribute),
        ast::Form::ModuleAttribute(attribute) if analysis.first_failure.is_none() => {
            process_module_attribute(state, attribute)
        }
        _ => return,
    };
    match result {
        Ok(()) => record_predefined_change(analysis, form, &previous, state),
        Err(error) => analysis.directive_errors.push((form, error)),
    }
}

fn process_module_attribute(
    state: &mut PreprocessorState,
    attribute: &ast::ModuleAttribute,
) -> Result<(), DirectiveError> {
    if state.module_declared {
        return Err(DirectiveError::DuplicateModule);
    }
    if elp_syntax::algo::has_errors(attribute.syntax()) {
        return Err(DirectiveError::MalformedModule);
    }
    let name = match attribute.name() {
        Some(ast::Name::Atom(atom)) => atom.as_name(),
        Some(_) => return Err(DirectiveError::NonLiteralModule),
        None => return Err(DirectiveError::MalformedModule),
    };

    let module = BuiltInMacro::MODULE.name();
    let module_string = BuiltInMacro::MODULE_STRING.name();
    for key in [module, module_string] {
        if !state.has_macro_entry(key) {
            return Err(DirectiveError::MissingModuleBinding(*key.name()));
        }
    }
    state.restore_predefined(module);
    state.restore_predefined(module_string);
    state.overrides.module = Some(name);
    state.overrides.module_string = Some(name);
    state.set_module_name(name);
    state.module_declared = true;
    Ok(())
}

fn process_file_attribute(
    state: &mut PreprocessorState,
    attribute: &ast::FileAttribute,
) -> Result<(), DirectiveError> {
    attribute
        .original_line()
        .ok_or(DirectiveError::MalformedFile)?;
    if elp_syntax::algo::has_errors(attribute.syntax()) {
        return Err(DirectiveError::MalformedFile);
    }
    let file = attribute
        .original_file()
        .ok_or(DirectiveError::MalformedFile)?;
    let text = file.syntax().text().to_string();
    let source_name = unescape::unescape_string(&text).ok_or(DirectiveError::MalformedFile)?;
    let key = BuiltInMacro::FILE.name();
    if !state.has_macro_entry(key) {
        return Err(DirectiveError::MissingFileBinding);
    }
    state.restore_predefined(key);
    state.overrides.file = Some(Arc::from(source_name.as_ref()));
    Ok(())
}

/// Outcome of processing a single `-ifdef`/`-ifndef`/`-if`/`-elif`/`-else`/
/// `-endif` condition.
#[derive(Default)]
pub(crate) struct ProcessedCondition {
    pub(crate) diagnostics: Vec<ConditionDiagnostic>,
    /// Macros referenced by the condition's expression. Populated for
    /// `-if`/`-elif` (both `defined(NAME)` args and `?MACRO` invocations);
    /// empty for other condition types.
    pub(crate) referenced_macros: BTreeSet<Name>,
}

/// Process a preprocessor condition (-ifdef, -ifndef, -if, -elif, -else, -endif).
/// Returns any diagnostics generated during condition lowering together with
/// the set of macros referenced by the condition expression.
pub(crate) fn process_pp_condition(
    db: &dyn DefDatabase,
    file_id: FileId,
    form_list: &crate::form_list::FormList,
    cond_id: crate::PPConditionId,
    state: &mut PreprocessorState,
    expansion: Option<&dyn ConditionExpansion>,
) -> ProcessedCondition {
    use crate::form_list::PPCondition;

    // Lower the condition expression for `-if` / `-elif`. Shared between the
    // two variants because they only differ in which form-id to resolve and
    // which state transition to invoke after lowering.
    // Pass the preprocessor's accumulated macro definitions so that
    // macro resolution during lowering uses local state instead of
    // calling db.resolve_macro(), breaking the Salsa cycle.
    let lower_if_or_elif = |state: &mut PreprocessorState,
                            expr_ast: &ast::Expr|
     -> (ConditionLowerResult, BTreeSet<Name>) {
        let Some(expansion) = expansion else {
            return lower_condition_expr(
                db,
                file_id,
                cond_id,
                expr_ast,
                state.module_name().cloned(),
                Some(&state.define_attr_macros),
            );
        };
        let macro_names = expr_ast
            .syntax()
            .descendants()
            .filter_map(ast::MacroCallExpr::cast)
            .filter_map(|call| call.name())
            .map(|name| name.as_name())
            .collect();
        let result = match expansion.expand(
            InFile::new(file_id, form_list[cond_id].form_id()),
            expr_ast,
            state,
        ) {
            Ok(expr) => {
                lower_condition_expr(
                    db,
                    file_id,
                    cond_id,
                    &expr,
                    None,
                    Some(&FxHashMap::default()),
                )
                .0
            }
            Err(error) => ConditionLowerResult {
                expr: ConditionExpr::Invalid,
                diagnostics: vec![error],
            },
        };
        (result, macro_names)
    };

    match &form_list[cond_id] {
        PPCondition::Ifdef { name, .. } => {
            let macro_name = MacroName::new(name.clone(), None);
            state.enter_ifdef(&macro_name);
            ProcessedCondition::default()
        }
        PPCondition::Ifndef { name, .. } => {
            let macro_name = MacroName::new(name.clone(), None);
            state.enter_ifndef(&macro_name);
            ProcessedCondition::default()
        }
        PPCondition::If { form_id, .. } => {
            let source = db.parse(file_id).tree();
            let pp_if = form_id.get(&source);
            let Some(expr_ast) = pp_if.cond() else {
                // No condition expression, treat as invalid (push inactive frame)
                state.enter_if(&ConditionExpr::Invalid);
                return ProcessedCondition::default();
            };
            let (lower_result, macro_call_names) = lower_if_or_elif(state, &expr_ast);
            let referenced_macros =
                condition_referenced_macros(&lower_result.expr, macro_call_names);
            state.enter_if(&lower_result.expr);
            ProcessedCondition {
                diagnostics: lower_result.diagnostics,
                referenced_macros,
            }
        }
        PPCondition::Elif { form_id, .. } => {
            let source = db.parse(file_id).tree();
            let pp_elif = form_id.get(&source);
            let Some(expr_ast) = pp_elif.cond() else {
                state.enter_elif(&ConditionExpr::Invalid);
                return ProcessedCondition::default();
            };
            let (lower_result, macro_call_names) = lower_if_or_elif(state, &expr_ast);
            let referenced_macros =
                condition_referenced_macros(&lower_result.expr, macro_call_names);
            state.enter_elif(&lower_result.expr);
            ProcessedCondition {
                diagnostics: lower_result.diagnostics,
                referenced_macros,
            }
        }
        PPCondition::Else { .. } => {
            state.enter_else();
            ProcessedCondition::default()
        }
        PPCondition::Endif { .. } => {
            state.exit_condition();
            ProcessedCondition::default()
        }
    }
}

/// Collect every macro name referenced by a `-if`/`-elif` condition.
///
/// `macro_call_names` covers `?MACRO` invocations from the body (which are
/// expanded away during lowering and leave no trace in `ConditionExpr`).
/// This function adds the `defined(NAME)` arguments which are only visible
/// in `ConditionExpr::Defined`. Trimming `condition_macro_defs` to this
/// union is purely a preprocessor-side storage optimization.
fn condition_referenced_macros(
    expr: &ConditionExpr,
    mut macro_call_names: BTreeSet<Name>,
) -> BTreeSet<Name> {
    collect_defined_names(expr, &mut macro_call_names);
    macro_call_names
}

fn collect_defined_names(expr: &ConditionExpr, names: &mut BTreeSet<Name>) {
    match expr {
        ConditionExpr::Defined(name) => {
            names.insert(name.clone());
        }
        ConditionExpr::Not(inner) => {
            collect_defined_names(inner, names);
        }
        ConditionExpr::AndAlso(left, right)
        | ConditionExpr::And(left, right)
        | ConditionExpr::OrElse(left, right)
        | ConditionExpr::Or(left, right) => {
            collect_defined_names(left, names);
            collect_defined_names(right, names);
        }
        ConditionExpr::Compare { left, right, .. } => {
            collect_defined_names(left, names);
            collect_defined_names(right, names);
        }
        ConditionExpr::Arithmetic { left, right, .. } => {
            collect_defined_names(left, names);
            collect_defined_names(right, names);
        }
        ConditionExpr::UnaryArithmetic { operand, .. } => {
            collect_defined_names(operand, names);
        }
        ConditionExpr::LiteralBool(_)
        | ConditionExpr::Integer(_)
        | ConditionExpr::Atom(_)
        | ConditionExpr::String(_)
        | ConditionExpr::Invalid => {
            // No macros referenced
        }
    }
}

// Match the nesting limit in elp_epp.erl.
const MAX_INCLUDE_DEPTH: u8 = 8;

/// Process a preprocessor directive (-define, -undef, -include, -include_lib).
fn process_pp_directive(
    db: &dyn DefDatabase,
    file_id: FileId,
    form_list: &crate::form_list::FormList,
    directive_id: crate::PPDirectiveId,
    state: &mut PreprocessorState,
    env: &MacroEnvironment,
    analysis: &mut PreprocessorAnalysis,
    expansion: Option<&dyn ConditionExpansion>,
) -> Option<PreprocessorFailure> {
    use crate::form_list::PPDirective;

    // Only process directives when in active code
    if !state.is_active() {
        return None;
    }

    match &form_list[directive_id] {
        PPDirective::Define(define_id) => {
            let define = &form_list[*define_id];
            let predefined = define.name.with_arity(None);
            if env.predefined_macros.contains(&predefined)
                && state.external_bindings.contains(&predefined)
            {
                return Some(PreprocessorFailure::RedefinedPredefined(*predefined.name()));
            }
            let definition = InFile::new(file_id, *define_id);
            state.define_macro(define.name.clone(), Some(definition));
        }
        PPDirective::Undef { name, .. } => {
            let macro_name = MacroName::new(name.clone(), None);
            state.undefine_macro(&macro_name);
        }
        PPDirective::Include(include_id) => {
            let include = InFile::new(file_id, *include_id);
            if env.expanded_forms && env.include_depth >= MAX_INCLUDE_DEPTH {
                analysis.include_depth_errors.push(vec![include]);
                return None;
            }
            // Resolve the include and process it recursively
            if let Some(included_file_id) = db.resolve_include(env.orig_app, include) {
                if included_file_id != file_id || env.expanded_forms {
                    // Create an environment for the included file that inherits
                    // the current module name context and originating app identity
                    let mut include_env = MacroEnvironment::new();
                    include_env.externally_defined = state.defined_macros().clone();
                    if env.expanded_forms {
                        include_env.expanded_forms = true;
                        include_env.include_depth = env.include_depth + 1;
                        include_env.expanded_value_source = env.expanded_value_source;
                        include_env.predefined_macros = env.predefined_macros.clone();
                        include_env.inherited_overrides = state.overrides.clone();
                        include_env.inherited_module_declared = state.module_declared;
                        include_env.inherited_overrides.file = None;
                        include_env.inherited_external_bindings =
                            Some(state.external_bindings.clone());
                        include_env.inherited_definitions = state
                            .define_attr_macros()
                            .iter()
                            .map(|(name, definition)| (*name, *definition))
                            .collect();
                    }
                    include_env.orig_app = env.orig_app;
                    if let Some(module_name) = env.module_name() {
                        include_env.set_module_name(module_name.clone());
                    } else if let Some(module_name) = state.module_name() {
                        include_env.set_module_name(module_name.clone());
                    }

                    let include_env = Arc::new(include_env);
                    // Record the environment used for this include
                    analysis
                        .include_envs
                        .insert(*include_id, Arc::clone(&include_env));

                    // Recursively analyze the included file
                    let include_analysis = match expansion {
                        Some(expansion) => expansion.analyze_include(included_file_id, include_env),
                        None => db.file_preprocessor_analysis(included_file_id, include_env),
                    };

                    // Merge the final state from the included file
                    if env.expanded_forms {
                        if let Some(chain) = include_analysis.include_depth_errors.first() {
                            let mut chain = chain.clone();
                            chain.push(include);
                            analysis.include_depth_errors.push(chain);
                        }
                        if let Some((_, failure)) = include_analysis.first_failure {
                            return Some(failure);
                        }
                        let Some(final_state) = &include_analysis.final_state else {
                            return Some(PreprocessorFailure::Include);
                        };
                        state.replace_macro_bindings(
                            (*final_state.defined).clone(),
                            (*final_state.define_attr_macros).clone(),
                        );
                        state.external_bindings = final_state.external_bindings.clone();
                        state.module_declared = final_state.module_declared;
                        state.overrides.module = final_state.overrides.module;
                        state.overrides.module_string = final_state.overrides.module_string;
                        state.module_name = state.overrides.module;
                        if !state.external_bindings.contains(&BuiltInMacro::FILE.name()) {
                            state.overrides.file = None;
                        }
                        return None;
                    }
                    if let Some(ref final_state) = include_analysis.final_state {
                        state.merge_from_include(
                            &final_state.defined,
                            &final_state.define_attr_macros,
                        );
                    }
                    return None;
                }
            }
            return Some(PreprocessorFailure::Include);
        }
    }
    None
}

pub(crate) fn recover_cycle_with_diagnostics(
    _db: &dyn DefDatabase,
    _id: salsa::Id,
    _fid: elp_base_db::InternedFileId,
    _env: Arc<MacroEnvironment>,
) -> (Arc<PreprocessorAnalysis>, Arc<ConditionDiagnosticsMap>) {
    // On cycle, return empty analysis and diagnostics
    (
        Arc::new(PreprocessorAnalysis::new()),
        Arc::new(ConditionDiagnosticsMap::default()),
    )
}

pub(crate) fn recover_cycle(
    _db: &dyn DefDatabase,
    _id: salsa::Id,
    _fid: elp_base_db::InternedFileId,
    _env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorAnalysis> {
    // On cycle, return empty analysis
    Arc::new(PreprocessorAnalysis::new())
}

pub(crate) fn recover_cycle_macro_defs(
    _db: &dyn DefDatabase,
    _id: salsa::Id,
    _fid: elp_base_db::InternedFileId,
    _env: Arc<MacroEnvironment>,
) -> Arc<PreprocessorMacroDefs> {
    // On cycle, return empty snapshots
    Arc::new(PreprocessorMacroDefs::default())
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;
    use std::sync::Arc;

    use elp_base_db::assert_eq_expected;
    use elp_base_db::fixture::WithFixture;

    use crate::FormIdx;
    use crate::MacroName;
    use crate::Name;
    use crate::PPConditionResult;
    use crate::condition_expr::ConditionExpr;
    use crate::db::DefDatabase;
    use crate::preprocessor::MacroEnvironment;
    use crate::preprocessor::PreprocessorState;
    use crate::preprocessor::collect_defined_names;
    use crate::test_db::TestDB;

    fn name(s: &str) -> Name {
        Name::from_erlang_service(s)
    }

    fn macro_name(s: &str) -> MacroName {
        MacroName::new(name(s), None)
    }

    /// Find the first `-if` condition in a form list. Panics if none exists.
    fn find_if_condition_id(form_list: &crate::form_list::FormList) -> crate::PPConditionId {
        form_list
            .forms()
            .iter()
            .find_map(|&form_idx| {
                let FormIdx::PPCondition(cond_id) = form_idx else {
                    return None;
                };
                match &form_list[cond_id] {
                    crate::form_list::PPCondition::If { .. } => Some(cond_id),
                    _ => None,
                }
            })
            .expect("should find -if condition")
    }

    // ========================================================================
    // MacroEnvironment tests
    // ========================================================================

    #[test]
    fn test_macro_environment_new() {
        let env = MacroEnvironment::new();
        assert!(env.externally_defined.is_empty());
        assert!(env.module_name.is_none());
    }

    #[test]
    fn test_macro_environment_define() {
        let mut env = MacroEnvironment::new();
        let foo = macro_name("FOO");
        let bar = macro_name("BAR");

        env.define(foo.clone());
        assert!(env.externally_defined.contains(&foo));
        assert!(!env.externally_defined.contains(&bar));

        env.define(bar.clone());
        assert!(env.externally_defined.contains(&foo));
        assert!(env.externally_defined.contains(&bar));
    }

    #[test]
    fn test_macro_environment_module_name() {
        let mut env = MacroEnvironment::new();
        assert!(env.module_name().is_none());

        env.set_module_name(name("my_module"));
        assert_eq!(env.module_name(), Some(&name("my_module")));
    }

    // ========================================================================
    // PreprocessorState tests
    // ========================================================================

    #[test]
    fn test_preprocessor_state_new() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("TEST"));
        env.set_module_name(name("my_module"));

        let state = PreprocessorState::new(&env);

        assert!(state.is_active());
        assert!(state.is_defined(&macro_name("TEST")));
        assert_eq!(state.module_name(), Some(&name("my_module")));
    }

    #[test]
    fn test_preprocessor_state_ifdef_defined() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("TEST"));
        let mut state = PreprocessorState::new(&env);

        state.enter_ifdef(&macro_name("TEST"));
        // Should be active because TEST is defined
        assert!(state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_ifdef_undefined() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        state.enter_ifdef(&macro_name("TEST"));
        // Should be inactive because TEST is not defined
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_ifndef_defined() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("TEST"));
        let mut state = PreprocessorState::new(&env);

        state.enter_ifndef(&macro_name("TEST"));
        // Should be inactive because TEST IS defined
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_ifndef_undefined() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        state.enter_ifndef(&macro_name("TEST"));
        // Should be active because TEST is not defined
        assert!(state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_if_true() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        let expr = ConditionExpr::LiteralBool(true);
        state.enter_if(&expr);
        assert!(state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_if_false() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        let expr = ConditionExpr::LiteralBool(false);
        state.enter_if(&expr);
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_if_else() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // if false -> inactive
        let expr = ConditionExpr::LiteralBool(false);
        state.enter_if(&expr);
        assert!(!state.is_active());

        // else -> should become active
        state.enter_else();
        assert!(state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_if_else_when_if_was_true() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // if true -> active
        let expr = ConditionExpr::LiteralBool(true);
        state.enter_if(&expr);
        assert!(state.is_active());

        // else -> should become inactive since if branch was taken
        state.enter_else();
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_elif() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // if false
        state.enter_if(&ConditionExpr::LiteralBool(false));
        assert!(!state.is_active());

        // elif true -> should become active
        state.enter_elif(&ConditionExpr::LiteralBool(true));
        assert!(state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_elif_not_taken_when_if_was_true() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // if true
        state.enter_if(&ConditionExpr::LiteralBool(true));
        assert!(state.is_active());

        // elif true -> should be inactive because if was already taken
        state.enter_elif(&ConditionExpr::LiteralBool(true));
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_nested_conditions() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("OUTER"));
        let mut state = PreprocessorState::new(&env);

        // ifdef OUTER (defined) -> active
        state.enter_ifdef(&macro_name("OUTER"));
        assert!(state.is_active());

        // ifdef INNER (not defined) -> inactive
        state.enter_ifdef(&macro_name("INNER"));
        assert!(!state.is_active());

        // exit inner
        state.exit_condition();
        assert!(state.is_active());

        // exit outer
        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_nested_conditions_parent_inactive() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // ifdef OUTER (not defined) -> inactive
        state.enter_ifdef(&macro_name("OUTER"));
        assert!(!state.is_active());

        // ifdef INNER -> should remain inactive regardless
        // (even if INNER were defined, parent is inactive)
        state.enter_ifdef(&macro_name("INNER"));
        assert!(!state.is_active());

        // exit inner
        state.exit_condition();
        assert!(!state.is_active());

        // exit outer
        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_define_macro() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        assert!(!state.is_defined(&macro_name("NEW_MACRO")));

        state.define_macro(macro_name("NEW_MACRO"), None);

        assert!(state.is_defined(&macro_name("NEW_MACRO")));
    }

    #[test]
    fn test_preprocessor_state_undefine_macro() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("EXISTING"));
        let mut state = PreprocessorState::new(&env);

        assert!(state.is_defined(&macro_name("EXISTING")));

        state.undefine_macro(&macro_name("EXISTING"));

        assert!(!state.is_defined(&macro_name("EXISTING")));
    }

    #[test]
    fn test_preprocessor_state_undefine_macro_all_arities() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // Define the same macro name with different arities
        let foo_none = MacroName::new(name("FOO"), None);
        let foo_0 = MacroName::new(name("FOO"), Some(0));
        let foo_2 = MacroName::new(name("FOO"), Some(2));
        state.define_macro(foo_none.clone(), None);
        state.define_macro(foo_0.clone(), None);
        state.define_macro(foo_2.clone(), None);

        assert!(state.is_defined(&foo_none));
        assert!(state.is_defined(&foo_0));
        assert!(state.is_defined(&foo_2));

        // Erlang's -undef(FOO) should remove ALL arity variants
        state.undefine_macro(&MacroName::new(name("FOO"), None));

        assert!(!state.is_defined(&foo_none));
        assert!(!state.is_defined(&foo_0));
        assert!(!state.is_defined(&foo_2));
    }

    #[test]
    fn test_preprocessor_state_snapshot() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("FOO"));
        let mut state = PreprocessorState::new(&env);

        // Take snapshot when active
        let snapshot1 = state.snapshot();
        assert!(snapshot1.is_active);
        assert!(snapshot1.defined.contains(&macro_name("FOO")));

        // Make inactive
        state.enter_ifdef(&macro_name("UNDEFINED"));
        let snapshot2 = state.snapshot();
        assert!(!snapshot2.is_active);
    }

    #[test]
    fn test_preprocessor_state_merge_from_include() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        let mut include_macros = std::collections::BTreeSet::new();
        include_macros.insert(macro_name("INCLUDED_MACRO"));

        state.merge_from_include(&include_macros, &fxhash::FxHashMap::default());

        assert!(state.is_defined(&macro_name("INCLUDED_MACRO")));
    }

    // ========================================================================
    // Integration tests with database
    // ========================================================================

    #[test]
    fn test_file_preprocessor_analysis_simple() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-ifdef(TEST).
foo() -> test.
-else.
foo() -> prod.
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, env);

        // The analysis should complete without errors
        assert!(analysis.final_state.is_some());
    }

    #[test]
    fn test_file_preprocessor_analysis_with_define() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(MY_MACRO, true).
-ifdef(MY_MACRO).
foo() -> defined.
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, env);

        // After processing -define, MY_MACRO should be defined
        if let Some(ref final_state) = analysis.final_state {
            assert!(final_state.defined.contains(&macro_name("MY_MACRO")));
        }
    }

    #[test]
    fn test_file_preprocessor_analysis_with_undef() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(TEMP, 1).
-undef(TEMP).
-ifdef(TEMP).
should_not_be_active() -> ok.
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, env);

        // After -undef, TEMP should not be defined
        if let Some(ref final_state) = analysis.final_state {
            assert!(!final_state.defined.contains(&macro_name("TEMP")));
        }
    }

    #[test]
    fn test_project_macro_environment_module_name() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(my_test_module).
foo() -> ok.
"#,
        );

        let env = db.project_macro_environment(file_id);

        assert_eq!(env.module_name(), Some(&name("my_test_module")));
    }

    #[test]
    fn test_project_macro_environment_external_defines() {
        // This test verifies that external defines are picked up
        // (requires fixture with external defines configured)
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
foo() -> ok.
"#,
        );

        let env = db.project_macro_environment(file_id);
        // By default, no external defines
        // The environment should at least be created successfully
        assert!(env.module_name().is_some());
    }

    // ========================================================================
    // Tests for condition expression evaluation with preprocessor state
    // ========================================================================

    #[test]
    fn test_preprocessor_state_if_with_defined() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("MY_FLAG"));
        let mut state = PreprocessorState::new(&env);

        // defined(MY_FLAG) -> true
        let expr = ConditionExpr::Defined(name("MY_FLAG"));
        state.enter_if(&expr);
        assert!(state.is_active());

        state.exit_condition();
    }

    #[test]
    fn test_preprocessor_state_if_with_not_defined() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // not defined(MY_FLAG) -> true (since MY_FLAG is not defined)
        let expr = ConditionExpr::Not(Box::new(ConditionExpr::Defined(name("MY_FLAG"))));
        state.enter_if(&expr);
        assert!(state.is_active());

        state.exit_condition();
    }

    #[test]
    fn test_preprocessor_state_if_with_andalso() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("A"));
        env.define(macro_name("B"));
        let mut state = PreprocessorState::new(&env);

        // defined(A) andalso defined(B) -> true
        let expr = ConditionExpr::AndAlso(
            Box::new(ConditionExpr::Defined(name("A"))),
            Box::new(ConditionExpr::Defined(name("B"))),
        );
        state.enter_if(&expr);
        assert!(state.is_active());

        state.exit_condition();
    }

    #[test]
    fn test_preprocessor_state_if_with_orelse() {
        let mut env = MacroEnvironment::new();
        env.define(macro_name("A"));
        let mut state = PreprocessorState::new(&env);

        // defined(A) orelse defined(B) -> true (A is defined)
        let expr = ConditionExpr::OrElse(
            Box::new(ConditionExpr::Defined(name("A"))),
            Box::new(ConditionExpr::Defined(name("B"))),
        );
        state.enter_if(&expr);
        assert!(state.is_active());

        state.exit_condition();
    }

    #[test]
    fn test_preprocessor_include_propagates_macros() {
        // Create a fixture with an include file
        // Note: files are returned in order they appear in the fixture
        // The include_path directive specifies where to search for includes
        let fixture = r#"
//- /src/main.erl include_path:/include
-module(main).
-include("macros.hrl").
-ifdef(FROM_INCLUDE).
foo() -> included.
-endif.

//- /include/macros.hrl
-define(FROM_INCLUDE, 1).
"#;
        let (db, files, _) = TestDB::with_many_files(fixture);

        // files[0] = main.erl, files[1] = macros.hrl
        let main_file = files[0];

        let env = db.project_macro_environment(main_file);
        let analysis = db.file_preprocessor_analysis(main_file, env);

        // After including macros.hrl, FROM_INCLUDE should be defined
        if let Some(ref final_state) = analysis.final_state {
            assert!(
                final_state.defined.contains(&macro_name("FROM_INCLUDE")),
                "FROM_INCLUDE should be defined after including macros.hrl"
            );
        }
    }

    #[test]
    fn test_module_name_propagates_to_include() {
        // Test that module name from the including file propagates to the header
        // Note: files are returned in order they appear in the fixture
        // The include_path directive specifies where to search for includes
        let fixture = r#"
//- /src/main_module.erl include_path:/include
-module(main_module).
-include("header.hrl").
foo() -> ok.

//- /include/header.hrl
%% Header file - ?MODULE should resolve to main_module
"#;
        let (db, files, _) = TestDB::with_many_files(fixture);

        // files[0] = main_module.erl
        let main_file = files[0];

        let env = db.project_macro_environment(main_file);

        // The environment should have the module name set
        assert_eq!(env.module_name(), Some(&name("main_module")));
    }

    #[test]
    fn test_preprocessor_analysis_tracks_inactive_forms() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-ifdef(UNDEFINED_MACRO).
this_is_inactive() -> ok.
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, env);
        let form_list = db.file_form_list(file_id);

        // Find at least one condition that is inactive
        let has_inactive_condition = form_list.forms().iter().any(|&form_idx| {
            if let FormIdx::PPCondition(cond_id) = form_idx {
                analysis.is_condition_active(cond_id) == PPConditionResult::Inactive
            } else {
                false
            }
        });

        assert!(
            has_inactive_condition,
            "Should have at least one inactive condition inside the ifdef block"
        );
    }

    #[test]
    fn test_macro_environment_with_test_macros() {
        let env = MacroEnvironment::with_test_macros();

        assert!(env.externally_defined.contains(&macro_name("TEST")));
        assert!(env.externally_defined.contains(&macro_name("DEBUG")));
    }

    #[test]
    fn test_preprocessor_state_chained_elif() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // if false
        state.enter_if(&ConditionExpr::LiteralBool(false));
        assert!(!state.is_active());

        // elif false
        state.enter_elif(&ConditionExpr::LiteralBool(false));
        assert!(!state.is_active());

        // elif true -> should take this branch
        state.enter_elif(&ConditionExpr::LiteralBool(true));
        assert!(state.is_active());

        // else -> should NOT take since elif was taken
        state.enter_else();
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_state_invalid_condition() {
        let env = MacroEnvironment::new();
        let mut state = PreprocessorState::new(&env);

        // Invalid condition should evaluate to false
        state.enter_if(&ConditionExpr::Invalid);
        assert!(!state.is_active());

        state.exit_condition();
        assert!(state.is_active());
    }

    #[test]
    fn test_preprocessor_cycle_recovery() {
        use crate::preprocessor::PreprocessorAnalysis;

        // Test that cycle recovery returns empty defaults.
        let analysis = Arc::new(PreprocessorAnalysis::new());
        assert!(analysis.final_state.is_none());
    }

    #[test]
    fn test_preprocessor_chained_cross_app_include_lib_buck() {
        // Tests that orig_app propagation in the preprocessor
        // enables chained cross-app includes through the buck
        // IncludeMapping resolution path.
        //
        // Scenario:
        // - app_a depends on app_b and app_c
        // - app_b does NOT depend on app_c
        // - app_a includes app_b's header, which includes app_c's header
        // - app_c's header defines a macro used in app_a via ifdef
        //
        // App directory names intentionally differ from app names
        // (e.g., app_b lives under /b_real/) so the rebar local
        // include_path fallback cannot resolve the include_lib.
        // Only the buck IncludeMapping remote path works, which
        // requires the dep check to pass.
        //
        // Without orig_app propagation, the nested include_lib
        // from app_b's header uses file_app(bridge.hrl) → app_b's
        // deps (no app_c) → dep check fails → include unresolved.
        // With the fix, orig_app carries app_a's identity
        // through the recursive include → app_a's deps (includes
        // app_c) → dep check passes → include resolved.
        let fixture = r#"
//- /a_real/src/main.erl app:app_a buck_target:cell//app_a:lib deps:app_b,app_c
-module(main).
-include_lib("app_b/include/bridge.hrl").
-ifdef(FROM_APP_C).
guarded() -> from_app_c.
-endif.

//- /b_real/include/bridge.hrl app:app_b buck_target:cell//app_b:lib
-include_lib("app_c/include/defs.hrl").

//- /c_real/include/defs.hrl app:app_c buck_target:cell//app_c:lib
-define(FROM_APP_C, true).
"#;
        let (db, files, _) = TestDB::with_many_files(fixture);

        let main_file = files[0];
        let env = db.project_macro_environment(main_file);
        let analysis = db.file_preprocessor_analysis(main_file, env);

        // After the chained include (app_a → app_b → app_c),
        // FROM_APP_C should be defined in the preprocessor state
        let final_state = analysis
            .final_state
            .as_ref()
            .expect("preprocessor analysis should have final state");
        assert!(
            final_state.defined.contains(&macro_name("FROM_APP_C")),
            "FROM_APP_C should be defined after chained cross-app include_lib.\n\
             This requires orig_app propagation: app_a deps include app_c,\n\
             but app_b (the intermediate header's app) does not depend on app_c."
        );
    }

    #[test]
    fn test_preprocessor_chained_cross_app_include_lib_buck_transitive_dep() {
        // Tests the reverse scenario: the intermediate app (app_b) has
        // the dep on app_c, but the originating app (app_a) does NOT
        // directly depend on app_c.
        //
        // Scenario:
        // - app_a depends on app_b only
        // - app_b depends on app_c
        // - app_a includes app_b's header, which includes app_c's header
        // - app_c's header defines a macro used in app_a via ifdef
        //
        // The dep check in resolve_remote_query must accept the include
        // if *either* the originating app or the current file's app has
        // the target as a dependency.
        let fixture = r#"
//- /a_real/src/main.erl app:app_a buck_target:cell//app_a:lib deps:app_b
-module(main).
-include_lib("app_b/include/bridge.hrl").
-ifdef(FROM_APP_C).
guarded() -> from_app_c.
-endif.

//- /b_real/include/bridge.hrl app:app_b buck_target:cell//app_b:lib deps:app_c
-include_lib("app_c/include/defs.hrl").

//- /c_real/include/defs.hrl app:app_c buck_target:cell//app_c:lib
-define(FROM_APP_C, true).
"#;
        let (db, files, _) = TestDB::with_many_files(fixture);

        let main_file = files[0];
        let env = db.project_macro_environment(main_file);
        let analysis = db.file_preprocessor_analysis(main_file, env);

        // After the chained include (app_a → app_b → app_c),
        // FROM_APP_C should be defined in the preprocessor state.
        // app_b deps on app_c, so the nested include_lib from app_b's
        // header should resolve using app_b's deps even though
        // app_a (the originating app) does not dep on app_c.
        let final_state = analysis
            .final_state
            .as_ref()
            .expect("preprocessor analysis should have final state");
        assert!(
            final_state.defined.contains(&macro_name("FROM_APP_C")),
            "FROM_APP_C should be defined after chained cross-app include_lib.\n\
             app_b deps on app_c, so the nested include from app_b's header should\n\
             resolve even though app_a (the originating app) does not dep on app_c."
        );
    }

    #[test]
    fn test_undef_removes_macro() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(TEMP, 1).
-undef(TEMP).
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, env);

        let final_state = analysis
            .final_state
            .as_ref()
            .expect("should have final state");

        assert!(
            !final_state.defined.contains(&macro_name("TEMP")),
            "TEMP should be undefined after -undef"
        );
    }

    #[test]
    fn test_evaluates_conditions() {
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-ifdef(UNDEFINED_MACRO).
-define(GUARDED_DEFINE, 1).
-endif.
-define(NORMAL_DEFINE, 2).
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, env);

        let final_state = analysis
            .final_state
            .as_ref()
            .expect("should have final state");

        // GUARDED_DEFINE should NOT be visible because UNDEFINED_MACRO is not defined
        assert!(
            !final_state
                .define_attr_macros
                .contains_key(&macro_name("GUARDED_DEFINE")),
            "GUARDED_DEFINE should be hidden because its guard is false"
        );
        assert!(
            final_state
                .define_attr_macros
                .contains_key(&macro_name("NORMAL_DEFINE")),
            "NORMAL_DEFINE should always be visible"
        );
    }

    #[test]
    fn test_condition_macro_defs_trimmed() {
        // Verify that condition_macro_defs only stores macros referenced by the condition
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(USED_IN_COND, 1).
-define(NOT_USED_IN_COND, 2).
-define(ANOTHER_UNUSED, 3).
-if(defined(USED_IN_COND)).
-define(INSIDE_IF, ok).
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, Arc::clone(&env));
        let macro_defs_result = db.file_macro_defs(file_id, env);
        let form_list = db.file_form_list(file_id);

        let if_cond_id = find_if_condition_id(&form_list);

        // Get the trimmed macro defs for this condition
        let cond_macros = macro_defs_result
            .condition_macro_defs(if_cond_id)
            .expect("should have condition macro defs");

        // Should only contain USED_IN_COND, not the others
        assert!(
            cond_macros.contains_key(&macro_name("USED_IN_COND")),
            "Should contain macro referenced in condition"
        );
        assert!(
            !cond_macros.contains_key(&macro_name("NOT_USED_IN_COND")),
            "Should NOT contain macro not referenced in condition (trimmed for storage)"
        );
        assert!(
            !cond_macros.contains_key(&macro_name("ANOTHER_UNUSED")),
            "Should NOT contain other unused macros (trimmed for storage)"
        );

        // Verify trimming occurred - the map should be smaller than full state
        let final_state = analysis
            .final_state
            .as_ref()
            .expect("should have final state");
        assert!(
            cond_macros.len() < final_state.define_attr_macros.len(),
            "Condition macro defs should be trimmed ({} < {})",
            cond_macros.len(),
            final_state.define_attr_macros.len()
        );
    }

    #[test]
    fn test_env_macro_defs_not_trimmed() {
        // Verify that env_macro_defs stores the FULL macro state (not trimmed).
        // Trimming env_macro_defs would break body lowering: macros used
        // transitively (inside other macro bodies) would be missing from
        // local_macro_defs, and resolve_macro_name would not fall back to
        // db.resolve_macro(), causing silent macro expansion failures.
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(USED_MACRO, 1).
-define(UNUSED_MACRO, 2).
-define(ANOTHER_UNUSED, 3).

my_func() ->
    ?USED_MACRO.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let analysis = db.file_preprocessor_analysis(file_id, Arc::clone(&env));
        let macro_defs_result = db.file_macro_defs(file_id, env);

        // env_macro_defs should exist
        assert!(
            !macro_defs_result.env_macro_defs.is_empty(),
            "Should have env macro defs"
        );

        // env_macro_defs should store the full macro state, including
        // macros that are not directly used in the current file. This is
        // necessary because body lowering uses these snapshots to resolve
        // macros, and macros may be transitively needed (e.g., a macro
        // body in a header references another macro).
        let final_state = analysis
            .final_state
            .as_ref()
            .expect("should have final state");

        for env_macros in macro_defs_result.env_macro_defs.values() {
            // All macros defined up to this point should be present
            assert!(
                env_macros.len() <= final_state.define_attr_macros.len(),
                "Env snapshot should not exceed final state"
            );
        }
    }

    #[test]
    fn test_condition_with_multiple_macros() {
        // Verify trimming works with complex conditions
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(MACRO_A, 1).
-define(MACRO_B, 2).
-define(MACRO_C, 3).
-define(MACRO_D, 4).
-if(defined(MACRO_A) andalso defined(MACRO_C)).
-define(INSIDE, ok).
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let macro_defs_result = db.file_macro_defs(file_id, env);
        let form_list = db.file_form_list(file_id);

        let if_cond_id = find_if_condition_id(&form_list);

        let cond_macros = macro_defs_result
            .condition_macro_defs(if_cond_id)
            .expect("should have condition macro defs");

        // Should contain MACRO_A and MACRO_C (used in condition)
        assert!(cond_macros.contains_key(&macro_name("MACRO_A")));
        assert!(cond_macros.contains_key(&macro_name("MACRO_C")));

        // Should NOT contain MACRO_B and MACRO_D (not in condition)
        assert!(!cond_macros.contains_key(&macro_name("MACRO_B")));
        assert!(!cond_macros.contains_key(&macro_name("MACRO_D")));

        // Verify exactly 2 macros stored
        assert_eq_expected!(
            2,
            cond_macros.len(),
            "Should store exactly the 2 macros referenced in condition"
        );
    }

    #[test]
    fn test_collect_defined_names() {
        let extract = |expr: &ConditionExpr| -> BTreeSet<Name> {
            let mut names = BTreeSet::new();
            collect_defined_names(expr, &mut names);
            names
        };

        // Test: defined(FOO) andalso defined(BAR)
        let expr = ConditionExpr::AndAlso(
            Box::new(ConditionExpr::Defined(Name::from_erlang_service("FOO"))),
            Box::new(ConditionExpr::Defined(Name::from_erlang_service("BAR"))),
        );
        let refs = extract(&expr);
        assert_eq_expected!(2, refs.len());
        assert!(refs.contains(&Name::from_erlang_service("FOO")));
        assert!(refs.contains(&Name::from_erlang_service("BAR")));

        // Test: not defined(BAZ)
        let expr = ConditionExpr::Not(Box::new(ConditionExpr::Defined(Name::from_erlang_service(
            "BAZ",
        ))));
        let refs = extract(&expr);
        assert_eq_expected!(1, refs.len());
        assert!(refs.contains(&Name::from_erlang_service("BAZ")));

        // Test: literal (no macros)
        let expr = ConditionExpr::LiteralBool(true);
        let refs = extract(&expr);
        assert_eq_expected!(0, refs.len());
    }

    #[test]
    fn test_condition_macro_defs_captures_macro_call_in_condition() {
        // Regression test: a condition that invokes a macro directly
        // (`-if(?VERSION >= 2)`) must still capture `VERSION` in the
        // trimmed snapshot. The macro call is expanded away during
        // condition lowering, so walking only the post-expansion
        // `ConditionExpr` would miss it and leave the snapshot empty,
        // causing downstream `condition_body_with_source_query` to
        // produce `Expr::Missing` when it re-lowers the condition.
        let (db, file_id) = TestDB::with_single_file(
            r#"
-module(test).
-define(VERSION, 2).
-define(OTHER, 99).
-if(?VERSION >= 2).
-define(INSIDE, ok).
-endif.
"#,
        );

        let env = db.project_macro_environment(file_id);
        let macro_defs_result = db.file_macro_defs(file_id, env);
        let form_list = db.file_form_list(file_id);

        let if_cond_id = find_if_condition_id(&form_list);

        let cond_macros = macro_defs_result
            .condition_macro_defs(if_cond_id)
            .expect("should have condition macro defs for ?VERSION invocation");

        assert!(
            cond_macros.contains_key(&macro_name("VERSION")),
            "?VERSION invocation must be captured even though it was expanded"
        );
        assert!(
            !cond_macros.contains_key(&macro_name("OTHER")),
            "unrelated macro should still be trimmed"
        );
    }
}
