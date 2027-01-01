/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::borrow::Cow;
use std::cell::OnceCell;
use std::collections::BTreeSet;
use std::fmt;
use std::path::Path;
use std::sync::Arc;
use std::sync::LazyLock;
use std::sync::OnceLock;

use anyhow::Result;
use anyhow::bail;
use elp_eqwalizer::EqwalizerDiagnostic;
use elp_ide_assists::AssistConfig;
use elp_ide_assists::AssistId;
use elp_ide_assists::AssistKind;
use elp_ide_assists::AssistResolveStrategy;
use elp_ide_assists::GroupLabel;
use elp_ide_db::EqwalizerDatabase;
use elp_ide_db::EqwalizerDiagnostics;
use elp_ide_db::ErlAstDatabase;
use elp_ide_db::LineIndex;
use elp_ide_db::LineIndexDatabase;
use elp_ide_db::assists::Assist;
use elp_ide_db::assists::AssistContextDiagnostic;
use elp_ide_db::assists::AssistContextDiagnosticCode;
use elp_ide_db::assists::AssistUserInput;
use elp_ide_db::assists::AssistUserInputType;
use elp_ide_db::common_test::CommonTestDatabase;
use elp_ide_db::common_test::CommonTestInfo;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FileKind;
use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::elp_base_db::GeneratedStatus;
use elp_ide_db::elp_base_db::ModuleName;
use elp_ide_db::elp_base_db::Project;
use elp_ide_db::elp_base_db::RootQueryDb;
use elp_ide_db::elp_base_db::VfsPath;
use elp_ide_db::elp_base_db::in_flight;
use elp_ide_db::elp_base_db::module_name;
use elp_ide_db::erlang_service::DiagnosticLocation;
use elp_ide_db::erlang_service::ParseError;
use elp_ide_db::metadata::Kind;
use elp_ide_db::metadata::Metadata;
use elp_ide_db::metadata::Source;
use elp_ide_db::source_change::SourceChange;
use elp_ide_db::text_edit::TextEdit;
use elp_ide_ssr::Match;
use elp_ide_ssr::SsrSearchScope;
use elp_ide_ssr::match_pattern;
use elp_project_model::AppName;
use elp_syntax::Parse;
use elp_syntax::SourceFile;
use elp_syntax::SyntaxKind;
use elp_syntax::SyntaxNode;
use elp_syntax::TextRange;
use elp_syntax::TextSize;
use elp_syntax::algo;
use elp_syntax::ast;
use elp_syntax::ast::AstNode;
use elp_syntax::ast::HasLabel;
use elp_syntax::ast::edit::IndentLevel;
use elp_syntax::ast::edit::start_of_line;
use elp_syntax::label::Label;
use elp_types_db::TypedSemantic;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use glob::Pattern;
use glob::PatternError;
use hir::FormIdx;
use hir::InFile;
use hir::InFunctionClauseBody;
use hir::IncludeAttributeId;
use hir::MacroName;
use hir::Name;
use hir::PPConditionId;
use hir::PPConditionResult;
use hir::PPDirective;
use hir::Semantic;
use hir::db::DefDatabase;
use hir::fold::AnyCallBackCtx;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;
use hir::fold::Strategy;
use hir::known;
use itertools::Itertools;
use regex::Regex;
use serde::Deserialize;
use serde::Serialize;

use crate::FunctionMatch;
use crate::RootDatabase;
use crate::SourceDatabase;
use crate::codemod_helpers::CheckCallCtx;
use crate::codemod_helpers::FunctionMatcher;
use crate::codemod_helpers::MatchCtx;
use crate::codemod_helpers::UseRange;
use crate::codemod_helpers::find_call_in_function_with_matchers;

mod application_env;
mod ast_grep_match;
mod atoms_exhaustion;
mod attribute_order;
mod avoid_any_type;
mod avoid_type_defs_in_header;
mod bad_dialyzer_attribute;
mod binary_string_to_sigil;
mod boolean_precedence;
mod bound_variable;
mod cannot_evaluate_ct_callbacks;
mod cannot_interpret_ct_callback;
mod could_be_a_string_literal;
mod cross_node_eval;
mod debugging_function;
mod dependent_header;
mod deprecated_function;
mod discouraged_type;
mod duplicate_ct_callback_clause;
mod duplicate_include;
mod duplicate_module;
mod dynamic_calls;
mod effect_free_statement;
mod elp_ci_test_diagnostic;
mod encode_hex_with_case;
mod equality_check_with_unnecessary_operator;
mod eqwalizer_assists;
mod eqwalizer_escape_hatches;
mod ets_lookup_to_lookup_element;
pub mod expanded;
mod expression_can_be_simplified;
mod from_config;
mod head_mismatch;
mod inefficient_enumerate;
mod inefficient_flatlength;
mod inefficient_last;
mod inefficient_list_empty_check;
mod inline_nested_list_comprehension;
mod invalid_pp_condition;
mod issue_in_included_file;
mod lists_map_to_comprehension;
mod lists_reverse_append;
mod macro_precedence_surprise;
mod manual_integer_range_check;
mod map_comprehension_to_from_keys;
mod map_find_to_syntax;
mod map_insertion_to_syntax;
mod meck_missing_no_link_in_init_per_suite;
mod meck_restricted;
// @fb-only: mod meta_only;
mod missing_compile_warn_missing_spec;
mod missing_function_spec;
mod missing_module;
mod missing_ms_transform_include;
mod missing_separator;
mod misspelled_attribute;
mod mixed_strict_relaxed_generators;
mod module_mismatch;
mod mutable_variable;
mod no_and_or;
mod no_catch;
mod no_ct_config_macro;
mod no_dialyzer_attribute;
mod no_error_logger;
mod no_garbage_collect;
mod no_nowarn_suppressions;
mod no_size;
mod nonstandard_integer_formatting;
mod old_edoc_syntax;
mod record_tuple_match;
mod redundant_assignment;
mod redundant_ct_callback;
mod redundant_fun_wrapper;
mod redundant_suppression;
mod replace_call;
mod replace_in_spec;
mod sets_version_2;
mod simplify_maps_merge;
mod simplify_negation;
mod ssr;
mod trivial_match;
mod unavailable_function;
mod unavailable_module;
mod unavailable_type;
mod undefined_function;
mod undefined_macro;
mod undefined_module;
mod undefined_record;
mod undocumented_function;
mod undocumented_module;
mod unexported_function;
mod unnecessary_fold_to_build_map;
mod unnecessary_function_arg;
mod unnecessary_map_from_list_around_comprehension;
mod unnecessary_map_to_list_in_comprehension;
mod unreachable_test;
mod unresolved_include;
mod unresolved_macro;
mod unspecific_include;
mod unused_callback;
mod unused_exported_function;
mod unused_exported_type;
mod unused_header;
mod unused_include;
mod unused_macro;
mod unused_record_field;
mod used_ignored_variable;

pub use ast_grep_match::AstGrepSearch;
pub use ast_grep_match::ast_grep_diagnostics;
pub use discouraged_type::DiscouragedTypeConfig;
pub use dynamic_calls::DynamicCallsConfig;
pub use dynamic_calls::parse_dynamic_call_pattern;
pub use elp_ide_db::DiagnosticCode;
pub use from_config::Lint;
pub use from_config::LintsFromConfig;
pub use from_config::MatchSsr;
pub use from_config::ReplaceCall;
pub use from_config::ReplaceCallAction;
pub use from_config::SsrPattern;
pub use replace_call::Replacement;
pub use replace_in_spec::TypeReplacement;
pub use ssr::SsrCapture;
pub use ssr::SsrCaptureElement;
pub use ssr::SsrCaptureKind;
pub use ssr::SsrMatchInfo;
pub use ssr::SsrSourceRange;

use self::eqwalizer_assists::add_eqwalizer_assists;

/// Macro to create lazily-evaluated function matches for linters
/// This centralizes the lazy static logic to avoid repetition in every linter
#[macro_export]
macro_rules! lazy_function_matches {
    ($($matches:expr),* $(,)?) => {{
        static MATCHES: std::sync::LazyLock<Vec<$crate::FunctionMatch>> = std::sync::LazyLock::new(|| {
            vec![$($matches),*].into_iter().flatten().collect()
        });

        MATCHES.clone()
    }};
}

pub const DIAGNOSTIC_WHOLE_FILE_RANGE: TextRange = TextRange::empty(TextSize::new(0));

/// A diagnostic may have a tag, which the client is allowed to use
/// when rendereing the item at its range. e.g. grey for Unused,
/// strikethough for Deprecated
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DiagnosticTag {
    Unused,
    Deprecated,
}

#[derive(Debug, Clone, Default)]
pub struct Diagnostic {
    pub message: String,
    pub range: TextRange,
    pub severity: Severity,
    pub cli_severity: Option<Severity>,
    pub tag: Option<DiagnosticTag>,
    pub categories: FxHashSet<Category>,
    pub fixes: Option<Vec<Assist>>,
    pub related_info: Option<Vec<RelatedInformation>>,
    pub code: DiagnosticCode,
    pub code_doc_uri: Option<String>,
    /// Documentation path to report instead of the one derived from `code`.
    /// Config-declared lints have no entry in the error index, so they supply
    /// their own, pointing at wherever the project documents them.
    pub doc_path_override: Option<String>,
    /// Producer-specific data; see `DiagnosticExtra`.
    pub extra: Option<DiagnosticExtra>,
}

#[derive(Debug, Clone)]
pub enum DiagnosticExtra {
    Ssr {
        /// Optional human-readable label for the pattern (CLI-supplied).
        pattern_label: Option<String>,
        placeholders: Vec<PlaceholderBinding>,
        /// Lossless SSR search data; absent for ast-grep diagnostics.
        ssr: Option<SsrMatchInfo>,
    },
}

#[derive(Debug, Clone)]
pub struct PlaceholderBinding {
    pub name: String,
    pub text: String,
    pub range: TextRange,
}

struct SuppressionFixLocation {
    offset: TextSize,
    indent: String,
    suffix: &'static str,
}

impl SuppressionFixLocation {
    fn at_offset(syntax: &SyntaxNode, offset: TextSize) -> Option<Self> {
        let token = syntax.token_at_offset(offset).right_biased()?;
        Some(Self {
            offset: start_of_line(&token),
            indent: IndentLevel::from_token(&token).to_string(),
            suffix: "",
        })
    }
}

impl Diagnostic {
    pub fn new(code: DiagnosticCode, message: impl Into<String>, range: TextRange) -> Diagnostic {
        let message = message.into();
        Diagnostic {
            code: code.clone(),
            message,
            range,
            severity: Severity::Error,
            cli_severity: None,
            tag: None,
            categories: FxHashSet::default(),
            fixes: None,
            related_info: None,
            code_doc_uri: code.as_uri(),
            doc_path_override: None,
            extra: None,
        }
    }

    pub(crate) fn with_extra(mut self, extra: DiagnosticExtra) -> Diagnostic {
        self.extra = Some(extra);
        self
    }

    pub(crate) fn with_doc_path_override(mut self, doc_path: Option<String>) -> Diagnostic {
        self.doc_path_override = doc_path;
        self
    }

    pub(crate) fn with_related(
        mut self,
        related_info: Option<Vec<RelatedInformation>>,
    ) -> Diagnostic {
        self.related_info = related_info;
        self
    }

    pub(crate) fn as_related(&self, file_id: FileId) -> RelatedInformation {
        RelatedInformation {
            file_id,
            range: self.range,
            message: self.message.clone(),
        }
    }

    fn error(code: DiagnosticCode, range: TextRange, message: String) -> Self {
        Self::new(code, message, range).with_severity(Severity::Error)
    }

    pub(crate) fn with_severity(mut self, severity: Severity) -> Diagnostic {
        self.severity = severity;
        self
    }

    pub(crate) fn with_cli_severity(mut self, severity: Severity) -> Diagnostic {
        self.cli_severity = Some(severity);
        self
    }

    fn with_lint_severity(self, severity: LintSeverity) -> Diagnostic {
        self.with_severity(severity.regular)
            .with_cli_severity(severity.cli)
    }

    pub(crate) fn with_tag(mut self, tag: Option<DiagnosticTag>) -> Diagnostic {
        self.tag = tag;
        self
    }

    pub(crate) fn unused(mut self) -> Diagnostic {
        self.tag = Some(DiagnosticTag::Unused);
        self
    }

    pub(crate) fn deprecated(mut self) -> Diagnostic {
        self.tag = Some(DiagnosticTag::Deprecated);
        self
    }

    pub(crate) fn with_fixes(mut self, fixes: Option<Vec<Assist>>) -> Diagnostic {
        self.fixes = fixes;
        self
    }

    pub(crate) fn add_fix(&mut self, fix: Assist) {
        if let Some(fixes) = &mut self.fixes {
            fixes.push(fix);
        } else {
            self.fixes = Some(vec![fix]);
        }
    }

    pub(crate) fn experimental(self) -> Diagnostic {
        self.add_categories([Category::Experimental])
    }

    pub fn has_category(&self, category: Category) -> bool {
        self.categories.contains(&category)
    }

    pub(crate) fn add_categories<I: IntoIterator<Item = Category>>(
        mut self,
        iter: I,
    ) -> Diagnostic {
        self.categories.extend(iter);
        self
    }

    pub(crate) fn should_be_suppressed(
        &self,
        metadata: &Metadata,
        config: &DiagnosticsConfig,
    ) -> bool {
        metadata.by_source(Source::Elp).any(|annotation| {
            if config.include_suppressed && annotation.kind == Kind::Fixme {
                return false;
            }
            annotation.codes.contains(&self.code)
                && (annotation.suppression_range.contains(self.range.start())
                    || self.range == DIAGNOSTIC_WHOLE_FILE_RANGE)
        })
    }

    #[cfg(test)]
    pub(crate) fn with_ignore_fix(self, sema: &Semantic, file_id: FileId) -> Diagnostic {
        self.with_suppression_fix(
            sema,
            file_id,
            "ignore_problem",
            "Ignore problem",
            "ignore",
            GroupLabel::ignore(),
            None,
        )
    }

    pub(crate) fn with_default_suppression_fixes(
        self,
        sema: &Semantic,
        file_id: FileId,
    ) -> Diagnostic {
        let location = self.suppression_fix_location(sema, file_id);
        self.with_default_suppression_fixes_at(file_id, location)
    }

    fn with_default_suppression_fixes_at(
        mut self,
        file_id: FileId,
        location: Option<SuppressionFixLocation>,
    ) -> Diagnostic {
        if let Some(location) = location {
            self.push_suppression_fix(
                file_id,
                &location,
                "ignore_problem",
                "Ignore problem",
                "ignore",
                GroupLabel::ignore(),
                None,
            );
            self.push_suppression_fix(
                file_id,
                &location,
                "fixme_problem",
                "Add fixme comment",
                "fixme",
                GroupLabel::fixme(),
                Some(AssistUserInput {
                    input_type: AssistUserInputType::StringAndTaskId,
                    prompt: Some("Enter reason for fixme, including task number".to_string()),
                    value: "".to_string(),
                    task_id: None,
                }),
            );
        }
        self
    }

    #[cfg(test)]
    #[allow(clippy::too_many_arguments)]
    fn with_suppression_fix(
        mut self,
        sema: &Semantic,
        file_id: FileId,
        assist_id: &'static str,
        label: &'static str,
        keyword: &str,
        group: GroupLabel,
        user_input: Option<AssistUserInput>,
    ) -> Diagnostic {
        if let Some(location) = self.suppression_fix_location(sema, file_id) {
            self.push_suppression_fix(
                file_id, &location, assist_id, label, keyword, group, user_input,
            );
        }
        self
    }

    fn suppression_fix_location(
        &self,
        sema: &Semantic,
        file_id: FileId,
    ) -> Option<SuppressionFixLocation> {
        let parsed = sema.parse(file_id);
        let syntax = parsed.value.syntax();
        let mut location = SuppressionFixLocation::at_offset(syntax, self.range.start())?;

        if self.range == DIAGNOSTIC_WHOLE_FILE_RANGE {
            // Change the location to be just before the module form if it exists
            let form_list = sema.form_list(file_id);
            if let Some(module_attribute) = form_list.module_attribute() {
                let ma_form = module_attribute.form_id.get(&parsed.value);
                if let Some(ma_token) = syntax
                    .token_at_offset(ma_form.syntax().text_range().start())
                    .right_biased()
                {
                    location.offset = start_of_line(&ma_token);
                }
            } else {
                location.suffix = "\n";
            }
        }

        Some(location)
    }

    #[allow(clippy::too_many_arguments)]
    fn push_suppression_fix(
        &mut self,
        file_id: FileId,
        location: &SuppressionFixLocation,
        assist_id: &'static str,
        label: &'static str,
        keyword: &str,
        group: GroupLabel,
        user_input: Option<AssistUserInput>,
    ) {
        let mut builder = TextEdit::builder();
        let text = format!(
            "\n{}% elp:{} {}{}",
            location.indent,
            keyword,
            self.code.as_labeled_code(),
            location.suffix
        );
        builder.insert(location.offset, text);
        let edit = builder.finish();
        let source_change = SourceChange::from_text_edit(file_id, edit);
        let fix = Assist {
            id: AssistId(assist_id, AssistKind::QuickFix),
            label: Label::new(label),
            group: Some(group),
            target: self.range,
            source_change: Some(source_change),
            user_input,
            original_diagnostic: None,
        };
        match &mut self.fixes {
            Some(fixes) => fixes.push(fix),
            None => self.fixes = Some(vec![fix]),
        };
    }

    pub fn print(&self, line_index: &LineIndex, use_cli_severity: bool) -> String {
        let start = line_index.line_col(self.range.start());
        let end = line_index.line_col(self.range.end());

        format!(
            "{}:{}-{}:{}::[{:?}] [{}] {}",
            start.line + 1,
            start.col_utf16 + 1,
            end.line + 1,
            end.col_utf16 + 1,
            self.severity(use_cli_severity),
            self.code,
            self.message
        )
    }

    pub fn severity(&self, use_cli_severity: bool) -> Severity {
        if use_cli_severity {
            match self.cli_severity {
                Some(severity) => severity,
                None => self.severity,
            }
        } else {
            self.severity
        }
    }

    pub fn as_assist_context_diagnostic(&self) -> AssistContextDiagnostic {
        // We must be careful with the AssistContextDiagnosticCode. It
        // is not a straight mapping to an ElpDiagnosticCode, because
        // it breaks out certain of the Erlang Service error codes
        let code = if let Some(code) =
            AssistContextDiagnosticCode::maybe_from_string(self.code.as_code().as_str())
        {
            code
        } else {
            AssistContextDiagnosticCode::ElpDiagnostic(self.code.clone())
        };

        AssistContextDiagnostic::new(code, self.message.clone(), self.range)
    }

    pub fn get_diagnostic_fixes(&self, db: &RootDatabase, file_id: FileId) -> Vec<Assist> {
        let range = FileRange {
            file_id,
            range: self.range,
        };
        let context_diagnostic = self.as_assist_context_diagnostic();
        let code_action_assists = elp_ide_assists::assists_for_diagnostic(
            db,
            &AssistConfig {
                snippet_cap: None,
                allowed: None,
            },
            AssistResolveStrategy::All,
            range,
            &context_diagnostic,
        );
        // Make sure the assists are related to the original diagnostic.
        let assists = code_action_assists
            .into_iter()
            .filter(|assist| assist.original_diagnostic == Some(context_diagnostic.clone()));
        if let Some(fixes) = &self.fixes {
            assists.chain(fixes.clone()).collect_vec()
        } else {
            assists.collect_vec()
        }
    }
}

#[derive(Debug, Clone)]
pub struct RelatedInformation {
    pub file_id: FileId,
    pub range: TextRange,
    pub message: String,
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "({}, {:?} {:?} {:?})",
            self.message, self.range, self.severity, self.code
        )
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Default)]
pub enum Severity {
    Error,
    #[default]
    Warning,
    // `WeakWarning` maps onto a Notice warning when used in the LSP
    // environment, and in VS Code this means it does not show up in
    // the problems pane, has an unobtrusive underline, but does show
    // up on hover if the cursor is placed on it.
    WeakWarning,
    Information,
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub enum Category {
    Experimental,

    // During codemods, this diagnostic should be used automatically as rewrite-rule
    // to clean-up the code
    SimplificationRule,
}

// ---------------------------------------------------------------------

pub trait AdhocSemanticDiagnostics:
    Fn(&mut Vec<Diagnostic>, &Semantic, FileId, FileKind) + std::panic::RefUnwindSafe + Sync
{
}
impl<F> AdhocSemanticDiagnostics for F where
    F: Fn(&mut Vec<Diagnostic>, &Semantic, FileId, FileKind) + std::panic::RefUnwindSafe + Sync
{
}

// A base trait for linters
pub(crate) trait Linter: Sync {
    // A unique identifier for the linter.
    fn id(&self) -> DiagnosticCode;

    // A plain-text description for the linter. Displayed to the end user.
    fn description(&self) -> &'static str;

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::Warning
    }

    // For CLI, when using the --use-cli-severity flag. It defaults to `severity()`
    fn cli_severity(&self, sema: &Semantic, file_id: FileId) -> Severity {
        self.severity(sema, file_id)
    }

    // Specify if the linter issues can be suppressed via a `% elp:ignore` comment.
    fn can_be_suppressed(&self) -> bool {
        true
    }

    // Specify if the linter should only run when the `--experimental` flag is specified.
    fn is_experimental(&self) -> bool {
        false
    }

    // Specify if the linter is enabled by default.
    fn is_enabled(&self) -> bool {
        true
    }

    // Specify if the linter should process generated files.
    fn should_process_generated_files(&self) -> bool {
        false
    }

    // Specify if the linter should process generated test files (including test helpers)
    fn should_process_test_files(&self) -> bool {
        true
    }

    // Specify if the linter should process header files.
    fn should_process_headers(&self) -> bool {
        true
    }

    // Specify if the linter should process the given file id.
    fn should_process_file_id(&self, _sema: &Semantic, _file_id: FileId) -> bool {
        true
    }

    // Specify if the linter should only run on save events (not on every keystroke)
    // in IDE/server mode. Linters performing heavy computation (e.g. evaluating
    // Erlang callbacks via the erlang service) should return true.
    // This has no effect in CLI mode (`elp lint`), where all linters always run.
    // Default: false (runs on every change).
    fn runs_on_save_only(&self) -> bool {
        false
    }
}

#[derive(Clone, Copy)]
pub(crate) struct LintSeverity {
    regular: Severity,
    cli: Severity,
}

impl LintSeverity {
    fn resolve(
        configured: Option<Severity>,
        linter: &dyn Linter,
        sema: &Semantic,
        file_id: FileId,
    ) -> Self {
        configured.map_or_else(
            || Self::from_linter_context(linter, sema, file_id),
            |severity| Self {
                regular: severity,
                cli: severity,
            },
        )
    }

    fn from_linter_context(linter: &dyn Linter, sema: &Semantic, file_id: FileId) -> Self {
        Self {
            regular: linter.severity(sema, file_id),
            cli: linter.cli_severity(sema, file_id),
        }
    }

    fn for_function_call(self, defaults: Self, match_severity: impl Fn() -> Severity) -> Self {
        // Legacy function calls use the match severity for each channel whose
        // resolved value equals the lint default for that channel.
        let resolve = |severity, default| {
            if severity == default {
                match_severity()
            } else {
                severity
            }
        };
        Self {
            regular: resolve(self.regular, defaults.regular),
            cli: resolve(self.cli, defaults.cli),
        }
    }
}

fn should_process_file(
    app_name: &Option<AppName>,
    module_name: &Option<ModuleName>,
    config: &DiagnosticsConfig,
    diagnostic_code: &DiagnosticCode,
) -> bool {
    let Some(linter_config) = config
        .lint_config
        .as_ref()
        .and_then(|lint_config| lint_config.linters.get(diagnostic_code))
    else {
        return true;
    };

    let is_excluded = |patterns: &Option<Vec<NamePattern>>, name: Option<&str>| {
        patterns
            .as_ref()
            .zip(name)
            .is_some_and(|(patterns, name)| patterns.iter().any(|pattern| pattern.matches(name)))
    };

    !is_excluded(
        &linter_config.exclude_apps,
        app_name.as_ref().map(AppName::as_str),
    ) && !is_excluded(
        &linter_config.exclude_modules,
        module_name.as_ref().map(ModuleName::as_str),
    )
}

fn is_diagnostic_enabled(config: &DiagnosticsConfig, code: &DiagnosticCode, default: bool) -> bool {
    if let Some(lint_config) = config.lint_config.as_ref() {
        lint_config.get_is_enabled_override(code).unwrap_or(default)
    } else {
        default
    }
}

fn include_tests(linter: &dyn Linter, config: &DiagnosticsConfig) -> bool {
    if let Some(lint_config) = config.lint_config.as_ref() {
        lint_config
            .get_include_tests_override(&linter.id())
            .unwrap_or_else(|| linter.should_process_test_files())
    } else {
        linter.should_process_test_files()
    }
}

/// Ranges of the forms that are compiled only when the `TEST` macro is
/// defined, such as the body of an `-ifdef(TEST).` block in a production
/// module.
///
/// Membership is decided by re-running the preprocessor with `TEST` removed
/// from the macro environment: a form that is active as configured but
/// inactive without `TEST` exists purely for tests. This covers `-ifndef`,
/// `-else`, `-elif` and nesting without having to interpret the condition
/// chain here.
fn test_only_form_ranges(db: &dyn DefDatabase, file_id: FileId) -> Vec<TextRange> {
    let env = db.project_macro_environment(file_id);
    let test_macro = MacroName::new(*known::TEST, None);
    if !env.externally_defined.contains(&test_macro) {
        return Vec::new();
    }
    let mut without_test = (*env).clone();
    without_test.externally_defined.remove(&test_macro);
    let without_test = Arc::new(without_test);

    let form_list = db.file_form_list(file_id);
    form_list
        .forms()
        .iter()
        .filter_map(|&form_idx| {
            let form = form_list.get(form_idx);
            let pp_ctx = form.pp_ctx(&form_list)?;
            pp_ctx.condition?;
            if form_list.is_form_active_with_env(db, file_id, pp_ctx, env.clone())
                != PPConditionResult::Active
            {
                return None;
            }
            match form_list.is_form_active_with_env(db, file_id, pp_ctx, without_test.clone()) {
                PPConditionResult::Inactive => Some(form_list.form_range(form_idx, db, file_id)),
                PPConditionResult::Active | PPConditionResult::Unknown => None,
            }
        })
        .collect()
}

fn should_run(
    linter: &dyn Linter,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    app_name: &Option<AppName>,
    module_name: &Option<ModuleName>,
    is_generated: bool,
    is_test: bool,
    is_header: bool,
) -> bool {
    if config.disabled.contains(&linter.id()) || !config.matches_diagnostic_filter(&linter.id()) {
        return false;
    }
    let runs_on_save_only = if let Some(lint_config) = config.lint_config.as_ref() {
        lint_config
            .get_runs_on_save_only_override(&linter.id())
            .unwrap_or_else(|| linter.runs_on_save_only())
    } else {
        linter.runs_on_save_only()
    };
    if runs_on_save_only && *trigger == DiagnosticsTrigger::Change {
        return false;
    }
    if !should_process_file(app_name, module_name, config, &linter.id()) {
        return false;
    }
    let is_enabled = is_diagnostic_enabled(config, &linter.id(), linter.is_enabled());
    if !is_enabled {
        return false;
    }

    let include_headers = if let Some(lint_config) = config.lint_config.as_ref() {
        lint_config
            .get_include_headers_override(&linter.id())
            .unwrap_or_else(|| linter.should_process_headers())
    } else {
        linter.should_process_headers()
    };
    if is_header && !include_headers {
        return false;
    }

    let include_tests = include_tests(linter, config);
    let include_generated = if let Some(lint_config) = config.lint_config.as_ref() {
        lint_config
            .get_include_generated_override(&linter.id())
            .unwrap_or_else(|| linter.should_process_generated_files())
    } else {
        linter.should_process_generated_files()
    };
    let experimental = if let Some(lint_config) = config.lint_config.as_ref() {
        lint_config
            .get_experimental_override(&linter.id())
            .unwrap_or_else(|| linter.is_experimental())
    } else {
        linter.is_experimental()
    };
    let conditions = DiagnosticConditions {
        experimental,
        include_generated,
        include_tests,
        default_disabled: !linter.is_enabled(),
    };
    conditions.enabled(config, is_generated, is_test)
}

// A trait that simplifies writing linters matching function calls
pub(crate) trait FunctionCallLinter: Linter {
    /// Associated type - each linter defines its own
    type Context: Clone + fmt::Debug + PartialEq + Default;

    /// Customize the description based on each match.
    /// If implemented, it overrides the value of the `description()`.
    fn match_description(&self, _context: &Self::Context) -> Cow<'_, str> {
        Cow::Borrowed(self.description())
    }

    /// Customize the severity based on each match.
    /// If implemented, it overrides the value of the `severity()`.
    fn match_severity(&self, _context: &Self::Context, ctx: &LinterContext) -> Severity {
        self.severity(ctx.sema, ctx.file_id)
    }

    // Specify the list of functions the linter should emit issues for
    fn matches_functions(&self) -> Vec<FunctionMatch> {
        vec![]
    }

    // Specify a list of functions the linter should exclude from the check.
    fn excludes_functions(&self) -> Vec<FunctionMatch> {
        vec![]
    }

    // Custom check for the function call. Returning None for a given call skips processing.
    // By default all calls are included.
    // The callback returns a function that can be used in subsequent callbacks.
    fn check_match(&self, _check_call_context: &CheckCallCtx<'_, ()>) -> Option<Self::Context> {
        Some(Self::Context::default())
    }

    fn check_match_with_context(
        &self,
        check_call_context: &CheckCallCtx<'_, ()>,
        _ctx: &LinterContext,
    ) -> Option<Self::Context> {
        self.check_match(check_call_context)
    }

    /// Customize the range of each match.
    /// By default, the `module:function` part of the call.
    fn match_range(&self, match_ctx: &MatchCtx<Self::Context>) -> FileRange {
        match_ctx.range(&UseRange::NameOnly)
    }

    /// Return an optional vector of quick-fixes
    fn fixes(
        &self,
        _match_context: &MatchCtx<Self::Context>,
        _ctx: &LinterContext,
    ) -> Option<Vec<Assist>> {
        None
    }

    /// Return an optional diagnostic tag (e.g. Deprecated, Unused) for the diagnostic.
    fn diagnostic_tag(&self, _ctx: &Self::Context) -> Option<DiagnosticTag> {
        None
    }
}

fn call_diagnostic<T: FunctionCallLinter>(
    linter: &T,
    context: &T::Context,
    range: TextRange,
    severity: LintSeverity,
) -> Diagnostic {
    Diagnostic::new(linter.id(), linter.match_description(context), range)
        .with_lint_severity(severity)
        .with_tag(linter.diagnostic_tag(context))
}

struct FunctionCallPatterns {
    include: Vec<FunctionMatch>,
    exclude: Vec<FunctionMatch>,
}

impl FunctionCallPatterns {
    fn new(linter: &impl FunctionCallLinter, config: &FunctionCallLinterConfig) -> Self {
        let mut include = linter.matches_functions();
        include.extend(config.include.iter().flatten().cloned());
        let mut exclude = linter.excludes_functions();
        exclude.extend(config.exclude.iter().flatten().cloned());
        Self { include, exclude }
    }

    fn with_matchers<T>(
        &self,
        f: impl FnOnce(&FunctionMatcher<'_, ()>, &FunctionMatcher<'_, ()>) -> T,
    ) -> T {
        let include: Vec<_> = self.include.iter().map(|m| (m, ())).collect();
        let exclude: Vec<_> = self.exclude.iter().map(|m| (m, ())).collect();
        f(
            &FunctionMatcher::new(&include),
            &FunctionMatcher::new(&exclude),
        )
    }
}

// Instances of the FunctionCallLinter trait can specify a custom `Context` type,
// which is passed around in callbacks.
// To be able to keep a registry of all linters we define a blanket implementation for all the methods using the `Context`,
// to keep the code generic while allowing individual linters to specify their own context type.
pub(crate) trait FunctionCallDiagnostics: Linter {
    fn diagnostics(
        &self,
        ctx: &LinterContext,
        severity: LintSeverity,
        config: &FunctionCallLinterConfig,
        include_fixes: bool,
    ) -> Vec<Diagnostic>;
}

impl<T: FunctionCallLinter> FunctionCallDiagnostics for T {
    fn diagnostics(
        &self,
        ctx: &LinterContext,
        severity: LintSeverity,
        config: &FunctionCallLinterConfig,
        include_fixes: bool,
    ) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        FunctionCallPatterns::new(self, config).with_matchers(|matcher, excluded_matcher| {
            let defaults = LintSeverity::from_linter_context(self, ctx.sema, ctx.file_id);
            ctx.sema
                .def_map_local(ctx.file_id)
                .get_functions()
                .for_each(|(_, def)| {
                    find_call_in_function_with_matchers(
                        &mut diagnostics,
                        ctx.sema,
                        def,
                        matcher,
                        excluded_matcher,
                        &move |check_ctx| self.check_match_with_context(&check_ctx, ctx),
                        &move |match_ctx @ MatchCtx {
                                   sema,
                                   def_fb,
                                   extra,
                                   ..
                               }| {
                            let range = self.match_range(&match_ctx);
                            if range.file_id == def.file.file_id {
                                let fixes =
                                    include_fixes.then(|| self.fixes(&match_ctx, ctx)).flatten();
                                let severity = severity.for_function_call(defaults, || {
                                    self.match_severity(extra, ctx)
                                });
                                let mut diag = call_diagnostic(self, extra, range.range, severity)
                                    .with_fixes(fixes);
                                if include_fixes && self.can_be_suppressed() {
                                    diag =
                                        diag.with_default_suppression_fixes(sema, def_fb.file_id());
                                };
                                Some(diag)
                            } else {
                                None
                            }
                        },
                    );
                });
        });
        diagnostics
    }
}

/// A trait that simplifies writing linters using SSR patterns
pub(crate) trait SsrPatternsLinter: Linter {
    /// Associated type for the pattern enum - each linter defines its own
    type Context: Clone + fmt::Debug + PartialEq + 'static;

    /// Specify the SSR patterns to match
    /// Use the `Context` to distinguish between each variant
    fn patterns(&self) -> &'static [(String, Self::Context)];

    /// Filter a match before validation. The default implementation rejects
    /// matches from a different file than the one being analyzed:
    /// SSR can return matches with file_id from header files due to macro
    /// expansion). Override to allow cross-file matches if needed.
    fn filter_match(&self, matched: &elp_ide_ssr::Match, ctx: &LinterContext) -> bool {
        matched.range.file_id == ctx.file_id
    }

    /// Customize the description based on each matched pattern.
    /// If implemented, it overrides the value of the `description()`.
    fn pattern_description(&self, _context: &Self::Context) -> &'static str {
        self.description()
    }

    /// Check if a match is valid
    fn is_match_valid(
        &self,
        _context: &Self::Context,
        _matched: &elp_ide_ssr::Match,
        _ctx: &LinterContext,
    ) -> Option<bool> {
        Some(true)
    }

    /// Whole-match rewrites normally require written source and local captures.
    /// A linter that independently validates its precise edit can opt out.
    fn restrict_fixes_to_written_source(&self) -> bool {
        true
    }

    /// Calculate fixes for a specific match
    fn fixes(
        &self,
        _context: &Self::Context,
        _matched: &elp_ide_ssr::Match,
        _ctx: &LinterContext,
    ) -> Option<Vec<Assist>> {
        None
    }

    /// Additional categories for each diagnostic produced.
    /// See the `Category` type for details.
    fn add_categories(&self, _context: &Self::Context) -> Vec<Category> {
        vec![]
    }

    /// Specify how to treat macros and parentheses.
    /// See the `Strategy` type for details.
    fn strategy(&self) -> Strategy {
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        }
    }

    /// Specify the search scope: the entire file or function definitions only
    fn scope(&self, ctx: &LinterContext) -> SsrSearchScope {
        SsrSearchScope::FunctionsOnly(ctx.file_id)
    }

    /// Customize the range of the diagnostic. Default to the range of the entire
    /// matched element.
    fn range(&self, _ctx: &LinterContext, _matched: &Match) -> Option<TextRange> {
        // Notice we don't default here to the matched range directly,
        // since we want to specify a meaningful in case the user override returns None.
        None
    }
}

// Instances of the SsrPatternsLinter trait can specify a custom `Context` type,
// which is passed around in callbacks.
// To be able to keep a registry of all linters we define a blanket implementation for all the methods using the `Context`,
// to keep the code generic while allowing individual linters to specify their own context type.
pub(crate) trait SsrPatternsDiagnostics: Linter {
    fn diagnostics(
        &self,
        ctx: &LinterContext,
        severity: LintSeverity,
        linter_config: &SsrPatternsLinterConfig,
        include_fixes: bool,
    ) -> Vec<Diagnostic>;
}

impl<T: SsrPatternsLinter> SsrPatternsDiagnostics for T {
    fn diagnostics(
        &self,
        ctx: &LinterContext,
        severity: LintSeverity,
        linter_config: &SsrPatternsLinterConfig,
        include_fixes: bool,
    ) -> Vec<Diagnostic> {
        let restrict_fixes = linter_config
            .restrict_fixes_to_written_source
            .unwrap_or_else(|| self.restrict_fixes_to_written_source());
        let mut res = Vec::new();
        for (pattern, context) in self.patterns() {
            let strategy = self.strategy();
            let scope = self.scope(ctx);
            let matches = match_pattern(ctx.sema, strategy, pattern, scope);
            for matched in &matches.matches {
                if !self.filter_match(matched, ctx) {
                    continue;
                }
                if Some(true) == self.is_match_valid(context, matched, ctx) {
                    let message = self.pattern_description(context);
                    let can_fix = include_fixes
                        && (!restrict_fixes
                            || matched
                                .written_replacement_range(ctx.sema, ctx.file_id, strategy.macros)
                                .is_some());
                    let fixes = can_fix.then(|| self.fixes(context, matched, ctx)).flatten();
                    let categories = self.add_categories(context);
                    let range = match self.range(ctx, matched) {
                        None => matched.range.range,
                        Some(range) => range,
                    };
                    let mut d = Diagnostic::new(self.id(), message, range)
                        .with_fixes(fixes)
                        .add_categories(categories)
                        .with_lint_severity(severity);
                    if include_fixes && self.can_be_suppressed() {
                        d = d.with_default_suppression_fixes(ctx.sema, ctx.file_id);
                    }
                    res.push(d);
                }
            }
        }
        res
    }
}

pub(crate) struct LinterContext<'a> {
    pub sema: &'a Semantic<'a>,
    pub file_id: FileId,
    db: &'a RootDatabase,
    lint_config: Option<&'a LintConfig>,
    non_strict_mocks: OnceCell<FxHashSet<Name>>,
}

impl<'a> LinterContext<'a> {
    pub(crate) fn new(
        sema: &'a Semantic<'a>,
        file_id: FileId,
        db: &'a RootDatabase,
        lint_config: Option<&'a LintConfig>,
    ) -> Self {
        Self {
            sema,
            file_id,
            db,
            lint_config,
            non_strict_mocks: OnceCell::new(),
        }
    }

    pub(crate) fn is_non_strict_mock(&self, module: &Name) -> bool {
        self.non_strict_mocks
            .get_or_init(|| undefined_function::non_strict_mocks(self.sema, self.file_id))
            .contains(module)
    }

    pub(crate) fn lint_config(&self) -> Option<&LintConfig> {
        self.lint_config
    }

    pub(crate) fn ct_info(&self) -> Arc<CommonTestInfo> {
        ct_info(self.db, self.file_id)
    }
}

/// Visit the folded nodes of each lowered clause, retaining its HIR and source map.
fn for_each_lowered_clause_node<T>(
    clauses: &[InFunctionClauseBody<'_, T>],
    macros: MacroStrategy,
    mut visit: impl FnMut(&InFunctionClauseBody<'_, T>, AnyCallBackCtx),
) {
    let strategy = Strategy {
        macros,
        parens: ParenStrategy::InvisibleParens,
    };
    for clause in clauses {
        clause.fold_clause(strategy, (), &mut |(), ctx| visit(clause, ctx));
    }
}

pub(crate) struct GenericLinterMatchContext<Context> {
    pub range: FileRange,
    pub context: Context,
}

// A trait that simplifies writing generic linters
pub(crate) trait GenericLinter: Linter {
    /// Associated type - each linter defines its own
    type Context: Clone + fmt::Debug;

    /// Return a list of matches for the linter
    fn matches(
        &self,
        _ctx: &LinterContext,
    ) -> Option<Vec<GenericLinterMatchContext<Self::Context>>> {
        None
    }

    /// Filter a match before processing. The default implementation rejects
    /// matches from a different file than the one being analyzed (which can
    /// happen due to macro expansion across files). Override to allow
    /// cross-file matches if needed.
    fn filter_match(
        &self,
        matched: &GenericLinterMatchContext<Self::Context>,
        file_id: FileId,
    ) -> bool {
        matched.range.file_id == file_id
    }

    /// Customize the description based on each match.
    /// If implemented, it overrides the value of the `description()`.
    fn match_description(&self, _context: &Self::Context) -> Cow<'_, str> {
        Cow::Borrowed(self.description())
    }

    fn tag(&self, _context: &Self::Context) -> Option<DiagnosticTag> {
        None
    }

    /// Return an optional vector of quick-fixes
    fn fixes(
        &self,
        _context: &Self::Context,
        _range: TextRange,
        _ctx: &LinterContext,
    ) -> Option<Vec<Assist>> {
        None
    }

    /// Return optional related information for the diagnostic
    fn related(
        &self,
        _context: &Self::Context,
        _ctx: &LinterContext,
    ) -> Option<Vec<RelatedInformation>> {
        None
    }

    /// Additional categories for each diagnostic produced.
    /// See the `Category` type for details.
    fn add_categories(&self, _context: &Self::Context) -> Vec<Category> {
        vec![]
    }
}

// Instances of the GenericLinter trait can specify a custom `Context` type,
// which is passed around in callbacks.
// To be able to keep a registry of all linters we define a blanket implementation for all the methods using the `Context`,
// to keep the code generic while allowing individual linters to specify their own context type.
trait GenericDiagnostics: Linter {
    fn diagnostics(
        &self,
        ctx: &LinterContext,
        severity: LintSeverity,
        include_fixes: bool,
    ) -> Vec<Diagnostic>;
}

impl<T: GenericLinter> GenericDiagnostics for T {
    fn diagnostics(
        &self,
        ctx: &LinterContext,
        severity: LintSeverity,
        include_fixes: bool,
    ) -> Vec<Diagnostic> {
        let mut res = Vec::new();
        // Syntax written once can be lowered more than once, e.g. a macro
        // argument used in several clauses the macro expands to: report each
        // identical diagnostic once. The context is part of the key, so
        // distinct matches at the same range, e.g. with different fixes,
        // are all reported.
        let mut reported: FxHashSet<(TextRange, String, String)> = FxHashSet::default();
        if let Some(matches) = self.matches(ctx) {
            for matched in matches {
                if !self.filter_match(&matched, ctx.file_id) {
                    continue;
                }
                let range = matched.range.range;
                let message = self.match_description(&matched.context);
                if !reported.insert((range, message.to_string(), format!("{:?}", matched.context)))
                {
                    continue;
                }
                let fixes = include_fixes
                    .then(|| self.fixes(&matched.context, range, ctx))
                    .flatten();
                let tag = self.tag(&matched.context);
                let related = self.related(&matched.context, ctx);
                let mut d = Diagnostic::new(self.id(), message, range)
                    .with_fixes(fixes)
                    .with_tag(tag)
                    .with_related(related)
                    .add_categories(self.add_categories(&matched.context))
                    .with_lint_severity(severity);
                if include_fixes && self.can_be_suppressed() {
                    d = d.with_default_suppression_fixes(ctx.sema, ctx.file_id);
                }
                res.push(d);
            }
        }
        res
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DiagnosticConditions {
    pub experimental: bool,
    pub include_generated: bool,
    pub include_tests: bool,
    /// By default this diagnostic is disabled. It must be explicitly enabled via
    /// `[linters.<code>] enabled = true` in the lint config.
    pub default_disabled: bool,
}

impl DiagnosticConditions {
    fn enabled(&self, config: &DiagnosticsConfig, is_generated: bool, is_test: bool) -> bool {
        let generated_ok = (self.include_generated && config.include_generated) || !is_generated;
        let test_ok = self.include_tests || !is_test;
        let experimental_ok = config.experimental || !self.experimental;

        generated_ok && test_ok && experimental_ok
    }
}

// ---------------------------------------------------------------------

#[derive(Default, Clone, Debug)]
pub struct EnabledDiagnostics {
    enable_all: bool,
    enabled: FxHashSet<DiagnosticCode>,
}

impl EnabledDiagnostics {
    pub fn new() -> EnabledDiagnostics {
        EnabledDiagnostics {
            enable_all: false,
            enabled: FxHashSet::default(),
        }
    }
    pub fn from_set(enabled: FxHashSet<DiagnosticCode>) -> EnabledDiagnostics {
        EnabledDiagnostics {
            enable_all: false,
            enabled,
        }
    }
    pub fn enable_all() -> EnabledDiagnostics {
        EnabledDiagnostics {
            enable_all: true,
            enabled: FxHashSet::default(),
        }
    }

    pub fn enable(&mut self, code: DiagnosticCode) -> &EnabledDiagnostics {
        self.enabled.insert(code);
        self
    }

    pub fn contains(&self, code: &DiagnosticCode) -> bool {
        if self.enable_all {
            true
        } else {
            self.enabled.contains(code)
        }
    }

    pub fn all_enabled(&self) -> bool {
        self.enable_all
    }

    /// The individually enabled codes, regardless of `all_enabled`.
    pub fn codes(&self) -> impl Iterator<Item = &DiagnosticCode> {
        self.enabled.iter()
    }
}

#[derive(Default, Clone, Debug, PartialEq, Eq)]
pub enum DiagnosticsTrigger {
    /// CLI invocations (elp lint, elp parse-all, etc.) — always runs all linters.
    #[default]
    Cli,
    /// LSP server: triggered by didOpen or didSave — runs all linters.
    Save,
    /// LSP server: triggered by didChange (keystroke) — skips save-only linters.
    Change,
}

#[derive(Clone, Debug)]
pub struct DiagnosticsConfig {
    pub experimental: bool,
    pub disabled: FxHashSet<DiagnosticCode>,
    pub enabled: EnabledDiagnostics,
    pub lint_config: Option<LintConfig>,
    pub diagnostic_filter: FxHashSet<DiagnosticCode>,
    pub include_generated: bool,
    pub include_suppressed: bool,
    pub include_otp: bool,
    pub include_fixes: bool,
    pub use_cli_severity: bool,
    pub recursive: bool,
    pub ssr_expanded_captures: bool,
    /// Used in `elp lint` to request erlang service diagnostics if
    /// needed.
    pub request_erlang_service_diagnostics: bool,
}

impl Default for DiagnosticsConfig {
    fn default() -> Self {
        Self {
            experimental: false,
            disabled: FxHashSet::default(),
            enabled: EnabledDiagnostics::new(),
            lint_config: None,
            diagnostic_filter: FxHashSet::default(),
            include_generated: false,
            include_suppressed: false,
            include_otp: false,
            include_fixes: true,
            use_cli_severity: false,
            recursive: false,
            ssr_expanded_captures: false,
            request_erlang_service_diagnostics: false,
        }
    }
}

impl DiagnosticsConfig {
    /// Restrict an unfiltered Expanded CLI run to its implemented native linters.
    pub fn restrict_to_expanded_default_linters(&mut self) {
        if self.diagnostic_filter.is_empty() {
            self.diagnostic_filter.extend(expanded::lint_codes());
        }
    }

    fn matches_diagnostic_filter(&self, code: &DiagnosticCode) -> bool {
        self.diagnostic_filter.is_empty()
            || self.diagnostic_filter.contains(code)
            || self.recursive
            || self.diagnostic_filter.iter().any(|filter| {
                filter.requires_all_linters_to_run() && !self.disabled.contains(filter)
            })
    }

    pub fn configure_diagnostics(
        mut self,
        lint_config: &LintConfig,
        diagnostic_filter: &[String],
        diagnostic_ignore: &[String],
    ) -> Result<DiagnosticsConfig> {
        let mut disabled_diagnostics: FxHashSet<DiagnosticCode> = FxHashSet::default();
        let mut filter_codes: FxHashSet<DiagnosticCode> = FxHashSet::default();

        for diagnostic_ignore in diagnostic_ignore {
            let diagnostic_ignore = DiagnosticCode::from(diagnostic_ignore.as_str());
            disabled_diagnostics.insert(diagnostic_ignore);
        }

        for diagnostic_filter in diagnostic_filter {
            // We have replaced L1500 with W0020. Generate an error if we get L1500.
            if diagnostic_filter == "L1500" {
                bail!("Code L1500 has been superseded by W0020");
            }

            filter_codes.insert(DiagnosticCode::from(diagnostic_filter.as_str()));
        }

        // When a code is both filtered for (`--diagnostic-filter`) and ignored
        // (`--diagnostic-ignore`), the ignore wins: it stays in `disabled`, which
        // `code_reportable` checks before the filter/enabled state, so the code is
        // dropped. The filter set still restricts which other codes are reported.
        self.disabled = disabled_diagnostics;
        if filter_codes.is_empty() {
            self.enabled = EnabledDiagnostics::enable_all();
        } else {
            self.enabled = EnabledDiagnostics::from_set(filter_codes.clone());
        }
        self.lint_config = Some(lint_config.clone());

        // For each requested filter code, enable the corresponding linter in lint_config
        for diagnostic_filter_code in &filter_codes {
            self.set_linter_enabled(diagnostic_filter_code.clone(), true);
        }
        self.diagnostic_filter = filter_codes;

        self.request_erlang_service_diagnostics = self.request_erlang_service_diagnostics();
        Ok(self)
    }

    pub fn set_experimental(mut self, value: bool) -> DiagnosticsConfig {
        self.experimental = value;
        self
    }

    pub fn set_include_otp(mut self, value: bool) -> DiagnosticsConfig {
        self.include_otp = value;
        self
    }

    pub fn set_include_generated(mut self, value: bool) -> DiagnosticsConfig {
        self.include_generated = value;
        self
    }

    pub fn set_include_suppressed(mut self, value: bool) -> DiagnosticsConfig {
        self.include_suppressed = value;
        self
    }

    pub fn set_include_fixes(mut self, value: bool) -> DiagnosticsConfig {
        self.include_fixes = value;
        self
    }

    pub fn set_use_cli_severity(mut self, value: bool) -> DiagnosticsConfig {
        self.use_cli_severity = value;
        self
    }

    pub fn set_recursive(mut self, value: bool) -> DiagnosticsConfig {
        self.recursive = value;
        self
    }

    pub fn enable(mut self, code: DiagnosticCode) -> DiagnosticsConfig {
        self.set_linter_enabled(code, true);
        self
    }

    pub fn disable(mut self, code: DiagnosticCode) -> DiagnosticsConfig {
        self.disabled.insert(code.clone());
        self.set_linter_enabled(code, false);
        self
    }

    fn set_linter_enabled(&mut self, code: DiagnosticCode, is_enabled: bool) {
        let lint_config = self.lint_config.get_or_insert_with(LintConfig::default);
        lint_config
            .linters
            .entry(code)
            .and_modify(|linter_config| {
                linter_config.is_enabled = Some(is_enabled);
            })
            .or_insert_with(|| LinterConfig {
                is_enabled: Some(is_enabled),
                ..Default::default()
            });
    }

    pub fn set_lints_from_config(
        mut self,
        lints_from_config: &LintsFromConfig,
    ) -> DiagnosticsConfig {
        self.lint_config
            .get_or_insert_with(LintConfig::default)
            .ad_hoc_lints = lints_from_config.clone();
        self
    }

    /// Ad-hoc lints from the lint config, if any are configured.
    pub fn ad_hoc_lints(&self) -> Option<&LintsFromConfig> {
        self.lint_config.as_ref().map(|c| &c.ad_hoc_lints)
    }

    /// If any diagnostics are enabled that are produced by the erlang
    /// service, tell `elp lint` to request diagnostics from that source.
    fn request_erlang_service_diagnostics(&self) -> bool {
        self.enabled.enable_all
            || self.enabled.enabled.iter().any(|code| match code {
                DiagnosticCode::ErlangService(_) => true,
                _ => false,
            })
    }

    fn erlang_service_warning_severity(&self) -> Severity {
        if let Some(lint_config) = &self.lint_config
            && lint_config.erlang_service.warnings_as_errors
        {
            return Severity::Error;
        }
        Severity::Warning
    }
}

impl LintConfig {
    /// Merges this LintConfig with another, with the other config taking precedence.
    pub fn merge(mut self, other: LintConfig) -> LintConfig {
        if other.erlang_service.warnings_as_errors {
            self.erlang_service.warnings_as_errors = true;
        }

        self.ad_hoc_lints.lints.extend(other.ad_hoc_lints.lints);

        for (key, other_linter_config) in other.linters {
            self.linters
                .entry(key)
                .and_modify(|existing| {
                    *existing = existing.clone().merge(other_linter_config.clone())
                })
                .or_insert(other_linter_config);
        }

        if !other.attribute_order.order.is_empty() {
            self.attribute_order = other.attribute_order;
        }

        if !other.discouraged_type.is_empty() {
            self.discouraged_type = other.discouraged_type;
        }

        self
    }

    /// Get the is_enabled override for a linter based on its diagnostic code
    pub fn get_is_enabled_override(&self, diagnostic_code: &DiagnosticCode) -> Option<bool> {
        self.linters.get(diagnostic_code)?.is_enabled
    }

    /// Get the severity override for a linter based on its diagnostic code
    pub fn get_severity_override(&self, diagnostic_code: &DiagnosticCode) -> Option<Severity> {
        self.linters.get(diagnostic_code)?.severity
    }

    /// Get the include_tests override for a linter based on its diagnostic code
    pub fn get_include_tests_override(&self, diagnostic_code: &DiagnosticCode) -> Option<bool> {
        self.linters.get(diagnostic_code)?.include_tests
    }

    /// Get the include_generated override for a linter based on its diagnostic code
    pub fn get_include_generated_override(&self, diagnostic_code: &DiagnosticCode) -> Option<bool> {
        self.linters.get(diagnostic_code)?.include_generated
    }

    /// Get the include_headers override for a linter based on its diagnostic code
    pub fn get_include_headers_override(&self, diagnostic_code: &DiagnosticCode) -> Option<bool> {
        self.linters.get(diagnostic_code)?.include_headers
    }

    /// Get the experimental override for a linter based on its diagnostic code
    pub fn get_experimental_override(&self, diagnostic_code: &DiagnosticCode) -> Option<bool> {
        self.linters.get(diagnostic_code)?.experimental
    }

    /// Get the exclude_apps override for a linter based on its diagnostic code.
    pub fn get_exclude_apps_override(
        &self,
        diagnostic_code: &DiagnosticCode,
    ) -> Option<Vec<NamePattern>> {
        self.linters
            .get(diagnostic_code)
            .and_then(|c| c.exclude_apps.clone())
    }

    /// Get the exclude_modules override for a linter based on its diagnostic code.
    pub fn get_exclude_modules_override(
        &self,
        diagnostic_code: &DiagnosticCode,
    ) -> Option<Vec<NamePattern>> {
        self.linters
            .get(diagnostic_code)
            .and_then(|c| c.exclude_modules.clone())
    }

    /// Get the runs_on_save_only override for a linter based on its diagnostic code.
    pub fn get_runs_on_save_only_override(&self, diagnostic_code: &DiagnosticCode) -> Option<bool> {
        self.linters.get(diagnostic_code)?.runs_on_save_only
    }

    pub fn get_function_call_linter_config(
        &self,
        diagnostic_code: &DiagnosticCode,
    ) -> Option<FunctionCallLinterConfig> {
        match self.linters.get(diagnostic_code)?.config.clone()? {
            LinterTraitConfig::FunctionCallLinterConfig(config) => Some(config),
            _ => None,
        }
    }

    pub fn get_ssr_patterns_linter_config(
        &self,
        diagnostic_code: &DiagnosticCode,
    ) -> Option<SsrPatternsLinterConfig> {
        match self.linters.get(diagnostic_code)?.config.clone()? {
            LinterTraitConfig::SsrPatternsLinterConfig(config) => Some(config),
            _ => None,
        }
    }
}

// ---------------------------------------------------------------------

/// Configuration file format for lints. Deserialized from .toml
/// initially.  But could by anything supported by serde.
#[derive(Deserialize, Serialize, Default, Debug, Clone)]
#[serde(deny_unknown_fields)]
pub struct LintConfig {
    #[serde(default)]
    pub erlang_service: ErlangServiceConfig,
    #[serde(default)]
    pub ad_hoc_lints: LintsFromConfig,
    #[serde(default)]
    pub linters: FxHashMap<DiagnosticCode, LinterConfig>,
    #[serde(default)]
    pub dynamic_calls: DynamicCallsConfig,
    #[serde(default)]
    pub attribute_order: AttributeOrderConfig,
    #[serde(default)]
    pub discouraged_type: DiscouragedTypeConfig,
}

/// Configuration for the `attribute_order` (W0084) linter. Kept as a dedicated
/// top-level section rather than a field on `LinterConfig`, which is shared by
/// every linter.
#[derive(Deserialize, Serialize, Default, Clone)]
#[serde(deny_unknown_fields)]
pub struct AttributeOrderConfig {
    /// Ordered ranks of attribute names. Empty means the linter is a no-op.
    #[serde(default)]
    pub order: Vec<OrderEntry>,
    /// Map from attribute name to its rank in `order`, derived from `order` on
    /// first use and cached so the linter doesn't rebuild it for every file it
    /// checks.
    #[serde(skip)]
    rank_of: OnceLock<FxHashMap<String, usize>>,
}

impl AttributeOrderConfig {
    /// Map from attribute name to its rank in `order`; members of a group share
    /// the group's rank. Built once on first access and cached.
    pub(crate) fn rank_of(&self) -> &FxHashMap<String, usize> {
        self.rank_of.get_or_init(|| {
            let mut rank_of = FxHashMap::default();
            for (rank, entry) in self.order.iter().enumerate() {
                match entry {
                    OrderEntry::Single(name) => {
                        rank_of.insert(name.clone(), rank);
                    }
                    OrderEntry::Group(names) => {
                        for name in names {
                            rank_of.insert(name.clone(), rank);
                        }
                    }
                }
            }
            rank_of
        })
    }
}

// `rank_of` is a derived cache, so it's omitted from the debug representation.
impl fmt::Debug for AttributeOrderConfig {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("AttributeOrderConfig")
            .field("order", &self.order)
            .finish()
    }
}

/// A single rank in the attribute order: either one attribute name, or a group
/// of interchangeable names that share the rank (any order among them is
/// accepted).
#[derive(Deserialize, Serialize, Debug, Clone, PartialEq, Eq)]
#[serde(untagged)]
pub enum OrderEntry {
    Single(String),
    Group(Vec<String>),
}

#[derive(Deserialize, Serialize, Default, Debug, Clone)]
pub struct ErlangServiceConfig {
    #[serde(default)]
    pub warnings_as_errors: bool,
}

#[derive(Deserialize, Serialize, Default, Debug, Clone)]
#[serde(deny_unknown_fields)]
pub struct FunctionCallLinterConfig {
    include: Option<Vec<FunctionMatch>>,
    exclude: Option<Vec<FunctionMatch>>,
}

impl FunctionCallLinterConfig {
    /// Merges this FunctionCallLinterConfig with another, extending the include and exclude lists.
    pub fn merge(self, other: FunctionCallLinterConfig) -> FunctionCallLinterConfig {
        let mut merged_include = self.include.unwrap_or_default();
        if let Some(other_include) = other.include {
            merged_include.extend(other_include);
        }
        let include = if merged_include.is_empty() {
            None
        } else {
            Some(merged_include)
        };

        let mut merged_exclude = self.exclude.unwrap_or_default();
        if let Some(other_exclude) = other.exclude {
            merged_exclude.extend(other_exclude);
        }
        let exclude = if merged_exclude.is_empty() {
            None
        } else {
            Some(merged_exclude)
        };

        FunctionCallLinterConfig { include, exclude }
    }
}

#[derive(Deserialize, Serialize, Default, Debug, Clone)]
#[serde(deny_unknown_fields)]
pub struct SsrPatternsLinterConfig {
    restrict_fixes_to_written_source: Option<bool>,
}

impl SsrPatternsLinterConfig {
    pub fn merge(self, other: SsrPatternsLinterConfig) -> SsrPatternsLinterConfig {
        SsrPatternsLinterConfig {
            restrict_fixes_to_written_source: other
                .restrict_fixes_to_written_source
                .or(self.restrict_fixes_to_written_source),
        }
    }
}

#[derive(Deserialize, Serialize, Debug, Clone)]
#[serde(untagged)]
pub enum LinterTraitConfig {
    FunctionCallLinterConfig(FunctionCallLinterConfig),
    SsrPatternsLinterConfig(SsrPatternsLinterConfig),
}

impl LinterTraitConfig {
    /// Merges this LinterTraitConfig with another. An empty overlay leaves
    /// the base alone; a nonempty overlay of a different kind takes precedence.
    pub fn merge(self, other: LinterTraitConfig) -> LinterTraitConfig {
        match (self, other) {
            (
                LinterTraitConfig::FunctionCallLinterConfig(self_config),
                LinterTraitConfig::FunctionCallLinterConfig(other_config),
            ) => LinterTraitConfig::FunctionCallLinterConfig(self_config.merge(other_config)),
            (
                LinterTraitConfig::SsrPatternsLinterConfig(self_config),
                LinterTraitConfig::SsrPatternsLinterConfig(other_config),
            ) => LinterTraitConfig::SsrPatternsLinterConfig(self_config.merge(other_config)),
            (base, overlay) if overlay.is_empty() => base,
            (_, other) => other,
        }
    }

    fn is_empty(&self) -> bool {
        match self {
            Self::FunctionCallLinterConfig(config) => {
                config.include.is_none() && config.exclude.is_none()
            }
            Self::SsrPatternsLinterConfig(config) => {
                config.restrict_fixes_to_written_source.is_none()
            }
        }
    }
}

/// A glob pattern matched against application or module names, used by
/// `exclude_apps` and `exclude_modules`.
///
/// A pattern with no metacharacter matches that name and nothing else, so plain
/// names behave as they always have. Wildcards matter for build
/// systems that split one source directory across several applications: Buck
/// gives every Common Test suite its own application named after the suite
/// module, so `my_app*` is the way to cover `my_app` together with its
/// `my_app_..._SUITE` siblings.
///
/// `*`, `?`, `[` and `]` are metacharacters, which is a behaviour change from
/// the exact string comparison this replaced. An entry containing `*` or `?`
/// still matches its own literal name but now matches others too; a balanced
/// `[...]` becomes a character class and stops matching the literal name; an
/// unbalanced `[` is not a valid pattern and is rejected when the config is
/// parsed. No application name Buck can produce, and no module name in common
/// use, contains these characters; where one does, [`Pattern::escape`]
/// converts a literal name into the equivalent pattern.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamePattern(Pattern);

impl NamePattern {
    pub fn try_new(pattern: &str) -> Result<Self, PatternError> {
        Pattern::new(pattern).map(Self)
    }

    pub fn matches(&self, name: &str) -> bool {
        self.0.matches(name)
    }

    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }
}

impl<'de> Deserialize<'de> for NamePattern {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let s = String::deserialize(deserializer)?;
        NamePattern::try_new(&s)
            .map_err(|err| serde::de::Error::custom(format!("Invalid name pattern '{s}': {err}")))
    }
}

impl Serialize for NamePattern {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_str(self.as_str())
    }
}

/// Configuration for a specific linter that allows overriding default settings
#[derive(Deserialize, Serialize, Debug, Clone, Default)]
pub struct LinterConfig {
    #[serde(rename = "enabled")]
    pub is_enabled: Option<bool>,
    pub severity: Option<Severity>,
    pub include_tests: Option<bool>,
    pub include_generated: Option<bool>,
    pub include_headers: Option<bool>,
    pub experimental: Option<bool>,
    pub exclude_apps: Option<Vec<NamePattern>>,
    pub exclude_modules: Option<Vec<NamePattern>>,
    pub runs_on_save_only: Option<bool>,
    #[serde(flatten)]
    pub config: Option<LinterTraitConfig>,
}

impl LinterConfig {
    /// Merges this LinterConfig with another, with the other config taking precedence
    /// for any fields that are Some.
    pub fn merge(self, other: LinterConfig) -> LinterConfig {
        let merged_config = match (self.config, other.config) {
            (Some(self_cfg), Some(other_cfg)) => Some(self_cfg.merge(other_cfg)),
            (None, some_cfg) => some_cfg,
            (some_cfg, None) => some_cfg,
        };

        LinterConfig {
            is_enabled: other.is_enabled.or(self.is_enabled),
            severity: other.severity.or(self.severity),
            include_tests: other.include_tests.or(self.include_tests),
            include_generated: other.include_generated.or(self.include_generated),
            include_headers: other.include_headers.or(self.include_headers),
            experimental: other.experimental.or(self.experimental),
            exclude_apps: other.exclude_apps.or(self.exclude_apps),
            exclude_modules: other.exclude_modules.or(self.exclude_modules),
            runs_on_save_only: other.runs_on_save_only.or(self.runs_on_save_only),
            config: merged_config,
        }
    }
}

impl<'de> Deserialize<'de> for Severity {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let s = String::deserialize(deserializer)?;
        match s.to_lowercase().as_str() {
            "error" => Ok(Severity::Error),
            "warning" => Ok(Severity::Warning),
            "weak" => Ok(Severity::WeakWarning),
            "info" => Ok(Severity::Information),
            _ => Err(serde::de::Error::custom(format!(
                "Unknown severity: {}. Expected one of: error, warning, info, weak",
                s
            ))),
        }
    }
}

impl Serialize for Severity {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        let s = match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::WeakWarning => "weak",
            Severity::Information => "info",
        };
        serializer.serialize_str(s)
    }
}

// ---------------------------------------------------------------------

pub type Labeled = FxHashMap<Option<DiagnosticLabel>, Vec<Diagnostic>>;

/// Label for a given diagnostic, giving an MFA as a string if the
/// diagnostic is in a FunDecl, or the range of the enclosing form
/// otherwise.
#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum DiagnosticLabel {
    MFA(Label),
    Range(TextRange),
}

#[derive(Debug, Clone)]
#[derive(Default)]
pub struct LabeledDiagnostics {
    pub normal: Vec<Diagnostic>,
    /// Syntax error diagnostics labeled by the name/arity of the function enclosing them
    pub labeled_syntax_errors: Labeled,
    /// "Undefined XXX" diagnostics labeled by the name/arity of XXX.
    pub labeled_undefined_errors: Labeled,
}

impl LabeledDiagnostics {
    pub fn new(diagnostics: Vec<Diagnostic>) -> LabeledDiagnostics {
        LabeledDiagnostics {
            normal: diagnostics,
            labeled_syntax_errors: FxHashMap::default(),
            labeled_undefined_errors: FxHashMap::default(),
        }
    }

    pub fn iter(&self) -> impl Iterator<Item = &Diagnostic> + '_ {
        self.normal
            .iter()
            .chain(self.labeled_syntax_errors.values().flatten())
            .chain(self.labeled_undefined_errors.values().flatten())
    }

    pub fn is_empty(&self) -> bool {
        self.normal.is_empty()
            && self.labeled_syntax_errors.is_empty()
            && self.labeled_undefined_errors.is_empty()
    }

    pub fn len(&self) -> usize {
        self.normal.len() + self.labeled_syntax_errors.len() + self.labeled_undefined_errors.len()
    }

    pub fn extend<I: IntoIterator<Item = Diagnostic>>(&mut self, iter: I) {
        self.normal.extend(iter)
    }
}

pub fn eqwalizer_to_diagnostic(
    sema: &Semantic,
    file_id: FileId,
    d: &EqwalizerDiagnostic,
    eqwalizer_enabled: bool,
) -> Diagnostic {
    let range = d.range;
    let severity = if eqwalizer_enabled {
        Severity::Error
    } else {
        Severity::Information
    };
    let explanation = match &d.explanation {
        Some(s) => format!("\n\n{s}"),
        None => "".to_string(),
    };
    let message = format!(
        "{}{}{}\n        See {}",
        d.expr_string(),
        d.message,
        explanation,
        d.uri
    );
    let mut diagnostic = Diagnostic {
        range,
        severity,
        cli_severity: None,
        tag: None,
        code: DiagnosticCode::Eqwalizer(d.code.clone()),
        message,
        categories: FxHashSet::default(),
        fixes: None,
        related_info: None,
        code_doc_uri: Some(d.uri.clone()),
        doc_path_override: None,
        extra: None,
    };
    add_eqwalizer_assists(sema, file_id, d, &mut diagnostic);
    diagnostic
}

/// Main entry point to calculate ELP-native diagnostics for a file
pub fn native_diagnostics(
    db: &RootDatabase,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    adhoc_semantic_diagnostics: &Vec<&dyn AdhocSemanticDiagnostics>,
    file_id: FileId,
) -> LabeledDiagnostics {
    let source = NativeDiagnosticSource::new(db, file_id);

    let mut res = Vec::new();

    // Also needed by `code_reportable` below, which is built for every file,
    // not only the ones we report diagnostics for.
    let sema = Semantic::new(db);

    if source.reports_diagnostics() {
        {
            let _guard = in_flight::begin("native:adhoc_semantic");
            adhoc_semantic_diagnostics
                .iter()
                .for_each(|f| f(&mut res, &sema, file_id, source.kind));
        }
        {
            let _guard = in_flight::begin("native:ad_hoc_lints");
            if let Some(lints) = config.ad_hoc_lints() {
                lints.get_diagnostics(&mut res, &sema, file_id, config);
            }
        }
        {
            let _guard = in_flight::begin("native:linters");
            let linter_ctx = LinterContext::new(&sema, file_id, db, config.lint_config.as_ref());
            diagnostics_from_linters(&mut res, &linter_ctx, config, trigger, &source, linters());
        }
    }
    let labeled_syntax_errors = source.syntax_diagnostics();
    let metadata = db.elp_metadata(file_id);

    // `code_reportable` mirrors the per-code conditions inside `should_run`
    // and the retain step so the redundant-suppression post-pass never
    // flags a code whose target diagnostic was never going to be reported
    // anyway.
    let all_linters = linters();
    let linters_by_code: FxHashMap<DiagnosticCode, &dyn Linter> = all_linters
        .iter()
        .map(|l| {
            let linter = l.as_linter();
            (linter.id(), linter)
        })
        .collect();
    let code_reportable = |code: &DiagnosticCode| -> bool {
        if config.disabled.contains(code) {
            return false;
        }
        if !config.matches_diagnostic_filter(code) {
            return false;
        }
        if !should_process_file(&source.app_name, &source.module_name, config, code) {
            return false;
        }
        // If a Linter is registered for this code, apply the same pair of
        // gates the linter run itself uses: `should_process_file_id` for
        // per-file opt-outs, and `should_run` for the trigger / experimental /
        // runs_on_save_only / EnabledDiagnostics checks. Checking only the
        // latter would call a suppression redundant on a file the linter
        // declines outright — e.g. W0077 skips `_SUITE` modules. Codes without
        // a registered Linter (e.g. SyntaxError, MissingSeparator coming from
        // parse errors) are assumed reportable if they passed the cheap
        // config-level checks above.
        match linters_by_code.get(code) {
            Some(linter) => {
                linter.should_process_file_id(&sema, file_id)
                    && source.should_run(*linter, config, trigger)
            }
            None => true,
        }
    };
    let line_index = db.file_line_index(file_id);
    let file = db.file(file_id);

    // Run the redundant-suppression post-pass BEFORE the retain step so it
    // observes diagnostics that retain is about to filter out (via
    // `config.disabled`, the experimental gate, or `should_process_file`).
    // Without this an annotation that successfully suppressed a
    // `--diagnostic-ignore`d code would be falsely flagged as redundant.
    // Its output bypasses retain — W0081 handles its own internal
    // suppression. Enablement uses the same `should_run` gate as the
    // regular linter registries.
    let post_pass_diags = if !config
        .disabled
        .contains(&DiagnosticCode::RedundantSuppression)
        && source.should_run(&redundant_suppression::LINTER, config, trigger)
    {
        let _guard = in_flight::begin("native:redundant_suppression");
        // Forms excluded by conditional compilation are not lowered, so a
        // suppression annotation inside such a leg can never be matched by a
        // diagnostic and would otherwise be falsely flagged as redundant.
        // Computed only when annotations exist to avoid form-list work on the
        // common annotation-free file.
        let inactive_ranges = if metadata.elp_annotations_indexed().next().is_some() {
            redundant_suppression::inactive_form_ranges(db, file_id)
        } else {
            Vec::new()
        };
        redundant_suppression::run(
            &metadata,
            config,
            file_id,
            &line_index,
            file.text(db),
            &code_reportable,
            &inactive_ranges,
            &res,
        )
    } else {
        Vec::new()
    };

    // TODO: can we  ever disable DiagnosticCode::SyntaxError?
    //       In which case we must check labeled_syntax_errors
    let mut diagnostics = source.finish_diagnostics(res, labeled_syntax_errors, config, &metadata);
    diagnostics.normal.extend(post_pass_diags);
    diagnostics
}

struct NativeDiagnosticSource {
    parse: Parse<SourceFile>,
    kind: FileKind,
    app_name: Option<AppName>,
    module_name: Option<ModuleName>,
    generated_status: GeneratedStatus,
    is_test: bool,
}

impl NativeDiagnosticSource {
    fn new(db: &dyn RootQueryDb, file_id: FileId) -> Self {
        Self {
            parse: db.parse(file_id),
            kind: db.file_kind(file_id),
            app_name: db.file_app_name(file_id),
            module_name: module_name(db, file_id),
            generated_status: db.generated_status(file_id),
            is_test: db.is_test_suite_or_test_helper(file_id).unwrap_or(false),
        }
    }

    fn reports_diagnostics(&self) -> bool {
        self.kind.is_module() || self.kind == FileKind::Header
    }

    fn should_run(
        &self,
        linter: &dyn Linter,
        config: &DiagnosticsConfig,
        trigger: &DiagnosticsTrigger,
    ) -> bool {
        should_run(
            linter,
            config,
            trigger,
            &self.app_name,
            &self.module_name,
            self.generated_status.is_generated(),
            self.is_test,
            self.kind == FileKind::Header,
        )
    }

    fn manual_ranges(&self, db: &dyn RootQueryDb, file_id: FileId) -> Option<Arc<Vec<TextRange>>> {
        self.generated_status
            .is_partially_generated()
            .then(|| db.manual_section_ranges(file_id))
    }

    fn syntax_diagnostics(&self) -> Labeled {
        if !self.reports_diagnostics() {
            return FxHashMap::default();
        }
        let _guard = in_flight::begin("native:syntax_errors");
        let parse_diagnostics = self.parse.errors().iter().take(128).map(|err| {
            let (code, message) = match err {
                elp_syntax::SyntaxError::Error(_) => {
                    (DiagnosticCode::SyntaxError, "Syntax Error".to_string())
                }
                elp_syntax::SyntaxError::Missing(m, _) => {
                    (DiagnosticCode::MissingSeparator, format!("Missing '{m}'"))
                }
            };
            Diagnostic::error(code, widen_range(err.range()), message)
        });
        label_syntax_errors(&self.parse.tree(), parse_diagnostics)
    }

    fn finish_diagnostics(
        &self,
        mut res: Vec<Diagnostic>,
        labeled_syntax_errors: Labeled,
        config: &DiagnosticsConfig,
        metadata: &Metadata,
    ) -> LabeledDiagnostics {
        res.retain(|d| {
            !config.disabled.contains(&d.code)
                && (config.experimental && d.has_category(Category::Experimental)
                    || !d.has_category(Category::Experimental))
                && !d.should_be_suppressed(metadata, config)
                && should_process_file(&self.app_name, &self.module_name, config, &d.code)
        });
        LabeledDiagnostics {
            normal: res,
            labeled_syntax_errors,
            labeled_undefined_errors: FxHashMap::default(),
        }
    }
}

fn configured_severity_override(
    config: &DiagnosticsConfig,
    code: &DiagnosticCode,
) -> Option<Severity> {
    config
        .lint_config
        .as_ref()
        .and_then(|lint_config| lint_config.get_severity_override(code))
}

fn filter_generated_diagnostics(
    diagnostics: Vec<Diagnostic>,
    manual_ranges: Option<&[TextRange]>,
    include_generated: bool,
) -> Vec<Diagnostic> {
    if let Some(ranges) = manual_ranges {
        diagnostics
            .into_iter()
            .filter_map(|mut diag| {
                let in_manual_section = ranges.iter().any(|r| r.contains_range(diag.range));
                if in_manual_section {
                    // Diagnostic is in manual section, keep as-is
                    Some(diag)
                } else if include_generated {
                    // Diagnostic is in generated section but include_generated is true
                    // Include it but strip fixes
                    diag.fixes = None;
                    Some(diag)
                } else {
                    // Diagnostic is in generated section, filter it out
                    None
                }
            })
            .collect()
    } else {
        diagnostics
    }
}

/// Enum to represent either type of linter for unified processing
enum DiagnosticLinter {
    FunctionCall(&'static dyn FunctionCallDiagnostics),
    SsrPatterns(&'static dyn SsrPatternsDiagnostics),
    Generic(&'static dyn GenericDiagnostics),
}

impl DiagnosticLinter {
    fn as_linter(&self) -> &dyn Linter {
        match self {
            DiagnosticLinter::FunctionCall(linter) => *linter,
            DiagnosticLinter::SsrPatterns(linter) => *linter,
            DiagnosticLinter::Generic(linter) => *linter,
        }
    }
}

/// Function call linters that detect issues in function calls
const FUNCTION_CALL_LINTERS: &[&dyn FunctionCallDiagnostics] = &[
    &application_env::LINTER,
    &sets_version_2::LINTER,
    &no_garbage_collect::LINTER,
    &no_size::LINTER,
    &no_error_logger::LINTER,
    &debugging_function::LINTER,
    &atoms_exhaustion::LINTER,
    &undefined_function::LINTER,
    &unavailable_function::LINTER,
    &undefined_module::LINTER,
    &unavailable_module::LINTER,
    &unexported_function::LINTER,
    &cross_node_eval::LINTER,
    &meck_restricted::LINTER,
    &deprecated_function::LINTER,
    &elp_ci_test_diagnostic::LINTER,
];

/// SSR pattern linters that use structural search and replace patterns
const SSR_PATTERN_LINTERS: &[&dyn SsrPatternsDiagnostics] = &[
    &unnecessary_fold_to_build_map::LINTER,
    &binary_string_to_sigil::LINTER,
    &unnecessary_map_to_list_in_comprehension::LINTER,
    &unnecessary_map_from_list_around_comprehension::LINTER,
    &map_comprehension_to_from_keys::LINTER,
    &could_be_a_string_literal::LINTER,
    &lists_reverse_append::LINTER,
    &ets_lookup_to_lookup_element::LINTER,
    &inefficient_list_empty_check::LINTER,
    &equality_check_with_unnecessary_operator::LINTER,
    &inefficient_enumerate::LINTER,
    &inefficient_last::LINTER,
    &inefficient_flatlength::LINTER,
    &map_insertion_to_syntax::MAP_PUT_LINTER,
    &map_insertion_to_syntax::MAP_UPDATE_LINTER,
    &simplify_maps_merge::LINTER,
    &lists_map_to_comprehension::LINTER,
    &no_and_or::LINTER,
    &inline_nested_list_comprehension::LINTER,
    &encode_hex_with_case::LINTER,
    &eqwalizer_escape_hatches::UNCHECKED_CAST_LINTER,
    &simplify_negation::LINTER,
    &no_ct_config_macro::LINTER,
];

/// Generic linters
const GENERIC_LINTERS: &[&dyn GenericDiagnostics] = &[
    &attribute_order::LINTER,
    &unused_macro::LINTER,
    &missing_compile_warn_missing_spec::LINTER,
    &missing_function_spec::LINTER,
    &undocumented_module::LINTER,
    &undocumented_function::LINTER,
    &no_catch::LINTER,
    &unavailable_type::LINTER,
    &no_dialyzer_attribute::LINTER,
    &duplicate_include::LINTER,
    &duplicate_module::LINTER,
    &no_nowarn_suppressions::LINTER,
    &macro_precedence_surprise::LINTER,
    &old_edoc_syntax::LINTER,
    &missing_module::LINTER,
    &unused_include::LINTER,
    &unspecific_include::LINTER,
    &misspelled_attribute::LINTER,
    &boolean_precedence::LINTER,
    &bound_variable::LINTER,
    &unused_record_field::LINTER,
    &unused_exported_function::LINTER,
    &unused_exported_type::LINTER,
    &unresolved_macro::LINTER,
    &unresolved_include::LINTER,
    &invalid_pp_condition::LINTER,
    &issue_in_included_file::LINTER,
    &mixed_strict_relaxed_generators::LINTER,
    &missing_ms_transform_include::LINTER,
    &redundant_fun_wrapper::LINTER,
    &missing_separator::LINTER,
    &eqwalizer_escape_hatches::EQWALIZER_FIXME_LINTER,
    &eqwalizer_escape_hatches::EQWALIZER_IGNORE_LINTER,
    &mutable_variable::LINTER,
    &record_tuple_match::LINTER,
    &trivial_match::LINTER,
    &redundant_assignment::LINTER,
    &map_find_to_syntax::LINTER,
    &unnecessary_function_arg::LINTER,
    &effect_free_statement::LINTER,
    &head_mismatch::LINTER,
    &dependent_header::LINTER,
    &expression_can_be_simplified::LINTER,
    &nonstandard_integer_formatting::LINTER,
    &bad_dialyzer_attribute::LINTER,
    &module_mismatch::LINTER,
    &meck_missing_no_link_in_init_per_suite::LINTER,
    &cannot_evaluate_ct_callbacks::LINTER,
    &cannot_interpret_ct_callback::LINTER,
    &unreachable_test::LINTER,
    &avoid_any_type::LINTER,
    &avoid_type_defs_in_header::LINTER,
    &discouraged_type::LINTER,
    &unused_header::LINTER,
    &redundant_ct_callback::LINTER,
    &used_ignored_variable::LINTER,
    &manual_integer_range_check::LINTER,
    &unused_callback::LINTER,
    &duplicate_ct_callback_clause::LINTER,
];

/// Unified registry for all types of linters, initialized once and reused.
fn linters() -> &'static [DiagnosticLinter] {
    static LINTERS: std::sync::LazyLock<Vec<DiagnosticLinter>> = std::sync::LazyLock::new(|| {
        let mut all_linters = Vec::new();

        // Add function call linters
        all_linters.extend(
            FUNCTION_CALL_LINTERS
                .iter()
                .map(|linter| DiagnosticLinter::FunctionCall(*linter)),
        );

        // Add SSR pattern linters
        all_linters.extend(
            SSR_PATTERN_LINTERS
                .iter()
                .map(|linter| DiagnosticLinter::SsrPatterns(*linter)),
        );

        // Add generic linters
        all_linters.extend(
            GENERIC_LINTERS
                .iter()
                .map(|linter| DiagnosticLinter::Generic(*linter)),
        );

        // Add meta-only linters
        // @fb-only: all_linters.extend(meta_only::linters());

        all_linters
    });
    &LINTERS
}

fn diagnostics_from_linters(
    res: &mut Vec<Diagnostic>,
    ctx: &LinterContext,
    config: &DiagnosticsConfig,
    trigger: &DiagnosticsTrigger,
    source: &NativeDiagnosticSource,
    linters: &[DiagnosticLinter],
) {
    let sema = ctx.sema;
    let file_id = ctx.file_id;

    // For partially-generated files, always get the manual section ranges
    // (we need them to strip fixes from generated sections even when include_generated is true)
    let manual_ranges = source.manual_ranges(ctx.db, file_id);

    // Only needed by linters that opt out of test files, and only in modules
    // that are not already test files, so compute it on first use.
    let test_ranges: OnceCell<Vec<TextRange>> = OnceCell::new();

    for l in linters {
        let linter = l.as_linter();

        if linter.should_process_file_id(sema, file_id)
            && source.should_run(linter, config, trigger)
        {
            let severity = LintSeverity::resolve(
                configured_severity_override(config, &linter.id()),
                linter,
                sema,
                file_id,
            );

            let skip_test_sections = !source.is_test && !include_tests(linter, config);

            let filter_test_sections = |diagnostics: Vec<Diagnostic>| -> Vec<Diagnostic> {
                if !skip_test_sections {
                    return diagnostics;
                }
                let ranges = test_ranges.get_or_init(|| test_only_form_ranges(sema.db, file_id));
                if ranges.is_empty() {
                    return diagnostics;
                }
                diagnostics
                    .into_iter()
                    .filter(|diag| !ranges.iter().any(|r| r.contains_range(diag.range)))
                    .collect()
            };

            let filter_linter_diagnostics = |diagnostics: Vec<Diagnostic>| -> Vec<Diagnostic> {
                let diagnostics = filter_test_sections(diagnostics);
                filter_generated_diagnostics(
                    diagnostics,
                    manual_ranges.as_deref().map(Vec::as_slice),
                    config.include_generated,
                )
            };

            match l {
                DiagnosticLinter::FunctionCall(function_linter) => {
                    let linter_config = if let Some(lint_config) = config.lint_config.as_ref() {
                        lint_config
                            .get_function_call_linter_config(&linter.id())
                            .unwrap_or_else(FunctionCallLinterConfig::default)
                    } else {
                        FunctionCallLinterConfig::default()
                    };
                    let diagnostics = function_linter.diagnostics(
                        ctx,
                        severity,
                        &linter_config,
                        config.include_fixes,
                    );
                    res.extend(filter_linter_diagnostics(diagnostics));
                }
                DiagnosticLinter::SsrPatterns(ssr_linter) => {
                    let linter_config = if let Some(lint_config) = config.lint_config.as_ref() {
                        lint_config
                            .get_ssr_patterns_linter_config(&linter.id())
                            .unwrap_or_else(SsrPatternsLinterConfig::default)
                    } else {
                        SsrPatternsLinterConfig::default()
                    };
                    let diagnostics =
                        ssr_linter.diagnostics(ctx, severity, &linter_config, config.include_fixes);
                    res.extend(filter_linter_diagnostics(diagnostics));
                }
                DiagnosticLinter::Generic(generic_linter) => {
                    let diagnostics =
                        generic_linter.diagnostics(ctx, severity, config.include_fixes);
                    res.extend(filter_linter_diagnostics(diagnostics));
                }
            }
        }
    }
}

fn label_syntax_errors(
    source_file: &SourceFile,
    diagnostics: impl Iterator<Item = Diagnostic>,
) -> Labeled {
    let mut map: Labeled = FxHashMap::default();
    diagnostics.for_each(|d| {
        map.entry(diagnostic_label(&d, source_file))
            .or_default()
            .push(d);
    });
    map
}

/// Label a syntax error diagnostic with either its enclosing
/// `FunDecl` as an MFA string, the range of an enclosing form, if
/// any.
fn diagnostic_label(d: &Diagnostic, source_file: &SourceFile) -> Option<DiagnosticLabel> {
    if d.code.is_syntax_error() {
        let syntax = source_file
            .syntax()
            .token_at_offset(d.range.start())
            .right_biased()
            .and_then(|t| t.parent())?;

        if let Some(fun_decl) = syntax.ancestors().find_map(ast::FunDecl::cast) {
            let fun_label = fun_decl.label()?;
            return Some(DiagnosticLabel::MFA(fun_label));
        } else if let Some(form) = syntax.ancestors().find_map(ast::Form::cast) {
            return Some(DiagnosticLabel::Range(form.syntax().text_range()));
        } else if syntax.ancestors().any(|s| s.kind() == SyntaxKind::ERROR) {
            // we are in an error block after a fun decl, find the preceding form
            let preceding_form = source_file
                .forms()
                .filter(|f| f.syntax().text_range().end() < syntax.text_range().start())
                .last()?;
            // Check it is a FunDecl
            let fun_decl = ast::FunDecl::cast(preceding_form.syntax().clone())?;
            let fun_label = fun_decl.label()?;
            return Some(DiagnosticLabel::MFA(fun_label));
        }
    }
    None
}

/// Promote a zero-width `TextRange` to have width one
fn widen_range(range: TextRange) -> TextRange {
    if range.start() == range.end() {
        TextRange::new(range.start(), range.end() + TextSize::from(1))
    } else {
        range
    }
}

pub fn filter_diagnostics(diagnostics: Vec<Diagnostic>, code: DiagnosticCode) -> Vec<Diagnostic> {
    diagnostics.into_iter().filter(|d| d.code == code).collect()
}

/// Retrieve all BodyDiagnostic values from the BodySourceMaps from lowering
/// all the bodies for a given FileId.
///
/// This function iterates through all forms in the file and collects diagnostics
/// from the BodySourceMaps associated with each form's body.
pub fn collect_body_diagnostics(sema: &Semantic, file_id: FileId) -> Vec<hir::BodyDiagnostic> {
    let form_list = sema.form_list(file_id);
    let mut diagnostics = Vec::new();

    for form_idx in form_list.forms().iter() {
        let body_map = match form_idx {
            FormIdx::FunctionClause(function_clause_id) => {
                let (_, body_map) = sema
                    .db
                    .function_form_body_with_source(InFile::new(file_id, *function_clause_id));
                Some(body_map)
            }
            FormIdx::TypeAlias(type_alias_id) => {
                let (_, body_map) = sema
                    .db
                    .type_body_with_source(InFile::new(file_id, *type_alias_id));
                Some(body_map)
            }
            FormIdx::Spec(spec_id) => {
                let (_, body_map) = sema
                    .db
                    .spec_body_with_source(InFile::new(file_id, *spec_id));
                Some(body_map)
            }
            FormIdx::Callback(callback_id) => {
                let (_, body_map) = sema
                    .db
                    .callback_body_with_source(InFile::new(file_id, *callback_id));
                Some(body_map)
            }
            FormIdx::Record(record_id) => {
                let (_, body_map) = sema
                    .db
                    .record_body_with_source(InFile::new(file_id, *record_id));
                Some(body_map)
            }
            FormIdx::Attribute(attribute_id) => {
                let (_, body_map) = sema
                    .db
                    .attribute_body_with_source(InFile::new(file_id, *attribute_id));
                Some(body_map)
            }
            FormIdx::CompileOption(compile_option_id) => {
                let (_, body_map) = sema
                    .db
                    .compile_body_with_source(InFile::new(file_id, *compile_option_id));
                Some(body_map)
            }
            FormIdx::PPDirective(idx) => {
                match &form_list[*idx] {
                    PPDirective::Define(define_id) => {
                        let (_, body_map) = sema
                            .db
                            .define_body_with_source(InFile::new(file_id, *define_id));
                        Some(body_map)
                    }
                    PPDirective::Include(include_id) => {
                        // Try to resolve the include
                        if sema
                            .db
                            .resolve_include(
                                sema.db.file_app(file_id),
                                InFile::new(file_id, *include_id),
                            )
                            .is_none()
                        {
                            // Include resolution failed, create a diagnostic
                            diagnostics.push(hir::BodyDiagnostic::UnresolvedInclude(InFile::new(
                                file_id,
                                *include_id,
                            )));
                        }
                        None
                    }
                    _ => None,
                }
            }
            _ => None,
        };

        if let Some(body_map) = body_map {
            diagnostics.extend_from_slice(body_map.diagnostics());
        }
    }

    diagnostics
}

#[derive(Debug, PartialEq, Eq)]
pub enum RemoveElpReported {
    Yes,
    No,
}

pub fn erlang_service_diagnostics(
    db: &RootDatabase,
    file_id: FileId,
    config: &DiagnosticsConfig,
    remove_elp_reported: RemoveElpReported,
) -> Vec<(FileId, LabeledDiagnostics)> {
    static EXTENSIONS: LazyLock<FxHashSet<FileKind>> = LazyLock::new(|| {
        FxHashSet::from_iter(vec![
            FileKind::SrcModule,
            FileKind::Escript,
            FileKind::TestModule,
            FileKind::Header,
        ])
    });

    let file_kind = db.file_kind(file_id);
    let report_diagnostics = EXTENSIONS.contains(&file_kind);

    if report_diagnostics
        && (config.include_generated || !db.generated_status(file_id).is_generated())
    {
        let res = db.module_ast(file_id);

        // We use a BTreeSet of a tuple because neither ParseError nor
        // Diagnostic nor TextRange has an Ord instance
        let mut error_info: BTreeSet<(FileId, TextSize, TextSize, String, String)> =
            BTreeSet::default();
        let mut warning_info: BTreeSet<(FileId, TextSize, TextSize, String, String)> =
            BTreeSet::default();

        // Track related information for L0000 diagnostics from included files
        let mut related_info_map: FxHashMap<(FileId, TextSize, TextSize), Vec<RelatedInformation>> =
            FxHashMap::default();

        res.errors
            .iter()
            .filter_map(|d| parse_error_to_diagnostic_info(db, file_id, d, &mut related_info_map))
            .for_each(|val| {
                error_info.insert(val);
            });
        res.warnings
            .iter()
            .filter_map(|d| parse_error_to_diagnostic_info(db, file_id, d, &mut related_info_map))
            .for_each(|val| {
                warning_info.insert(val);
            });

        let warning_severity = config.erlang_service_warning_severity();

        let to_diagnostic = |file_id: FileId,
                             start: TextSize,
                             end: TextSize,
                             code: String,
                             msg: String,
                             severity: Severity| {
            let range = TextRange::new(start, end);
            let mut diagnostic = tag_erlang_service_diagnostic(
                Diagnostic::new(DiagnosticCode::ErlangService(code.clone()), msg, range)
                    .with_severity(severity),
            );
            if code == "L0000"
                && let Some(related) = related_info_map.get(&(file_id, start, end))
            {
                diagnostic = diagnostic.with_related(Some(related.clone()));
            }
            (file_id, diagnostic)
        };

        let diags: Vec<(FileId, Diagnostic)> = error_info
            .into_iter()
            .map(|(file_id, start, end, code, msg)| {
                to_diagnostic(file_id, start, end, code, msg, Severity::Error)
            })
            .chain(
                warning_info
                    .into_iter()
                    .map(|(file_id, start, end, code, msg)| {
                        to_diagnostic(file_id, start, end, code, msg, warning_severity)
                    }),
            )
            .collect();

        // Remove diagnostics kinds already reported by ELP, and add
        // any ELP-generated assists to those that remain
        let file_kind = db.file_kind(file_id);
        let diags: Vec<(FileId, Diagnostic)> = if remove_elp_reported == RemoveElpReported::Yes {
            diags
                .into_iter()
                .filter(|(_, d)| !is_implemented_in_elp(&d.code, file_kind))
                .collect()
        } else {
            diags
        };

        let app_name = db.file_app_name(file_id);
        let module_name = module_name(db, file_id);
        let metadata = db.elp_metadata(file_id);
        let diags = diags
            .into_iter()
            .filter(|(_file_id, d)| {
                !d.should_be_suppressed(&metadata, config)
                    && !config.disabled.contains(&d.code)
                    && is_diagnostic_enabled(config, &d.code, true)
                    && should_process_file(&app_name, &module_name, config, &d.code)
            })
            .collect_vec();
        let diags = add_elp_assists_to_erlang_service_diagnostics(db, file_id, diags);
        let diags = if diags.is_empty() {
            // If there are no diagnostics reported, return an empty list
            // against the `file_id` to clear the list of diagnostics for
            // the file.
            vec![(file_id, vec![])]
        } else {
            let mut diags_map: FxHashMap<FileId, Vec<Diagnostic>> = FxHashMap::default();
            diags.into_iter().for_each(|(file_id, diag)| {
                diags_map
                    .entry(file_id)
                    .and_modify(|existing| existing.push(diag.clone()))
                    .or_insert(vec![diag.clone()]);
            });
            diags_map.into_iter().collect()
        };

        label_erlang_service_diagnostics(db, diags)
    } else {
        vec![]
    }
}

fn tag_erlang_service_diagnostic(d: Diagnostic) -> Diagnostic {
    if is_erlang_service_unused_x_diagnostic(&d.code) {
        d.unused()
    } else if is_erlang_service_deprecated_diagnostic(&d.code) {
        d.deprecated()
    } else {
        d
    }
}

fn add_elp_assists_to_erlang_service_diagnostics(
    db: &RootDatabase,
    file_id: FileId,
    diags: Vec<(FileId, Diagnostic)>,
) -> Vec<(FileId, Diagnostic)> {
    // Check if any diagnostics need assists before building indexes
    let needs_macro_index = diags.iter().any(|(_, d)| matches!(&d.code, DiagnosticCode::ErlangService(s) if s == "E1507" || s == "E1508"));
    let needs_record_index = diags
        .iter()
        .any(|(_, d)| matches!(&d.code, DiagnosticCode::ErlangService(s) if s == "L1252"));

    if !needs_macro_index && !needs_record_index {
        return diags;
    }

    let sema = Semantic::new(db);
    let project = sema.db.file_project(file_id);

    let macro_index = if needs_macro_index {
        project.map(|pid| sema.macro_define_index(pid))
    } else {
        None
    };
    let record_index = if needs_record_index {
        project.map(|pid| sema.record_define_index(pid))
    } else {
        None
    };

    diags
        .into_iter()
        .map(|(fid, d)| {
            let d = match &d.code {
                DiagnosticCode::ErlangService(s) => match s.as_str() {
                    "E1507" | "E1508" => {
                        if let Some(ref index) = macro_index {
                            let mut d = d.clone();
                            undefined_macro::add_assist(&sema, fid, index, &mut d);
                            d
                        } else {
                            d
                        }
                    }
                    "L1252" => {
                        if let Some(ref index) = record_index {
                            let mut d = d.clone();
                            undefined_record::add_assist(&sema, fid, index, &mut d);
                            d
                        } else {
                            d
                        }
                    }
                    _ => d,
                },
                _ => d,
            };
            (fid, d)
        })
        .collect()
}

/// We split erlang service diagnostics into syntax errors and others.
///
/// The syntax errors we label with either the MFA string of an
/// enclosing `ast::Fundecl`, or the range of an enclosing form, if
/// any.
///
/// Any of the others with references to undefined function or
/// undefined spec get labeled with the corresponding MFA string.
/// This is so we can tie them up to ELP native parse errors occurring
/// in a function that has the same label.
fn label_erlang_service_diagnostics(
    db: &RootDatabase,
    diagnostics: Vec<(FileId, Vec<Diagnostic>)>,
) -> Vec<(FileId, LabeledDiagnostics)> {
    diagnostics
        .into_iter()
        .map(|(file_id, ds)| {
            let source_file = db.parse(file_id).tree();
            let mut labeled_undefined_errors: Labeled = FxHashMap::default();
            let mut labeled_syntax_errors: Labeled = FxHashMap::default();
            ds.into_iter().for_each(|d| {
                if d.code.is_syntax_error() {
                    labeled_syntax_errors
                        .entry(diagnostic_label(&d, &source_file))
                        .or_default()
                        .push(d);
                } else {
                    labeled_undefined_errors
                        .entry(erlang_service_label(&d))
                        .or_default()
                        .push(d);
                }
            });
            (
                file_id,
                LabeledDiagnostics {
                    normal: Vec::default(),
                    labeled_syntax_errors,
                    labeled_undefined_errors,
                },
            )
        })
        .collect_vec()
}

pub fn eqwalizer_diagnostics(db: &RootDatabase, file_id: FileId) -> Option<Vec<Diagnostic>> {
    let eqwalizer_diagnostics = db.eqwalizer_diagnostics(file_id)?;
    // Because of the way db.eqwalizer_diagnostics() is implemented,
    // we only get diagnostics if it is enabled.
    let eqwalizer_enabled = true;
    let sema = Semantic::new(db);
    Some(
        eqwalizer_diagnostics
            .iter()
            .map(|d| eqwalizer_to_diagnostic(&sema, file_id, d, eqwalizer_enabled))
            .collect(),
    )
}

pub fn to_standard_diagnostics(
    db: &RootDatabase,
    project: Project,
    diagnostics: EqwalizerDiagnostics,
) -> Option<Vec<(FileId, Vec<Diagnostic>)>> {
    let sema = Semantic::new(db);
    let module_index = db.module_index(project);

    let mut res = FxHashMap::default();
    if let elp_eqwalizer::EqwalizerDiagnostics::Diagnostics { errors, .. } = diagnostics {
        errors
            .iter()
            .map(|(module, ds)| {
                for d in ds {
                    if let Some(file_id) = module_index.file_for_module(module.as_str()) {
                        let value = res.entry(file_id).or_insert(Vec::new());
                        value.push(eqwalizer_to_diagnostic(&sema, file_id, d, true))
                    }
                }
            })
            .collect()
    }
    Some(res.into_iter().collect())
}

pub fn eqwalizer_stats(
    db: &RootDatabase,
    project: Project,
    file_id: FileId,
) -> Option<Vec<Diagnostic>> {
    let eqwalizer_diagnostics = db.eqwalizer_stats(project, file_id)?;
    // Report as info
    let eqwalizer_enabled = false;
    let sema = Semantic::new(db);
    Some(
        eqwalizer_diagnostics
            .iter()
            .map(|d| eqwalizer_to_diagnostic(&sema, file_id, d, eqwalizer_enabled))
            .collect(),
    )
}

pub fn ct_info(db: &RootDatabase, file_id: FileId) -> Arc<CommonTestInfo> {
    if db.file_kind(file_id) != FileKind::TestModule {
        return Arc::new(CommonTestInfo::Skipped);
    }

    db.ct_info(file_id)
}

/// Match the message part of the diagnostics produced by the
/// erlang_service but already implemented natively in ELP
pub fn is_implemented_in_elp(code: &DiagnosticCode, file_kind: FileKind) -> bool {
    if file_kind == FileKind::Escript {
        false
    } else {
        match code {
            DiagnosticCode::ErlangService(s) => match s.as_str() {
                "P1700" => true, // "head mismatch"
                "L1201" => true, // "no module definition"
                _ => false,
            },
            _ => false,
        }
    }
}

pub fn is_erlang_service_syntax_error(code: &DiagnosticCode) -> bool {
    match code {
        DiagnosticCode::ErlangService(s) => match s.as_str() {
            "P1711" => true, // Syntax error
            _ => false,
        },
        _ => false,
    }
}

pub fn is_erlang_service_unused_x_diagnostic(code: &DiagnosticCode) -> bool {
    match code {
        DiagnosticCode::ErlangService(s) => match s.as_str() {
            "L1226" => true, // Unused import
            "L1230" => true, // Unused function
            "L1260" => true, // Unused record
            "L1268" => true, // Unused var
            "L1296" => true, // Unused type
            _ => false,
        },
        _ => false,
    }
}

pub fn is_erlang_service_deprecated_diagnostic(code: &DiagnosticCode) -> bool {
    match code {
        DiagnosticCode::ErlangService(s) => match s.as_str() {
            "L1235" => true, // Deprecated
            "L1236" => true, // Deprecated
            "L1237" => true, // Deprecated type
            "L1238" => true, // Deprecated type
            "L1312" => true, // Deprecated builtin type
            "L1319" => true, // Deprecated callback
            "L1320" => true, // Deprecated callback
            _ => false,
        },
        _ => false,
    }
}

fn parse_error_to_diagnostic_info(
    db: &RootDatabase,
    file_id: FileId,
    parse_error: &ParseError,
    related_info_map: &mut FxHashMap<(FileId, TextSize, TextSize), Vec<RelatedInformation>>,
) -> Option<(FileId, TextSize, TextSize, String, String)> {
    match &parse_error.location {
        Some(DiagnosticLocation::Included {
            file_attribute_location,
            error_path,
            error_location,
        }) => {
            // Get the FileId for the file containing the error by searching through source roots

            // Note: we can have our .erl file which includes A.hrl which includes B.hrl, and B.hrl has an error.
            // In this case, the error location will be in B.hrl, but the file_attribute_location will be 1..1, for the entry into B.hrl.
            // The parse_error.path will correctly refer to B.hrl
            // In this case, we need to report the error in the .erl file, at the include directive location.
            // But how do we detemine that? We need to find an include chain from the .erl file to the included
            // file. The A->B chain can be arbitrarily long.
            // So, in the erlang service, we must report the chain of `file` attributes seen.

            // For errors in included files, report L0000 at the include directive location
            // and add the actual error as related information
            if let Some(directive_range) =
                include_directive_range(db, file_id, *file_attribute_location)
            {
                // Store related info about the actual error in the included file
                if let Some(error_file_id) = related_file_id(db, file_id, error_path) {
                    let related_info = RelatedInformation {
                        file_id: error_file_id,
                        range: *error_location,
                        message: format!("{}: {}", parse_error.code, parse_error.msg),
                    };
                    related_info_map
                        .entry((file_id, directive_range.start(), directive_range.end()))
                        .or_default()
                        .push(related_info);
                } else {
                    log::warn!("Could not find file for path {}", error_path.display());
                }

                // Return diagnostic at the include directive with code L0000
                Some((
                    file_id,
                    directive_range.start(),
                    directive_range.end(),
                    "L0000".to_string(),
                    "Issue in included file".to_string(),
                ))
            } else {
                // Fallback: if we can't find the include directive range, try to report
                // at the included file itself
                included_file_file_id(db, file_id, *file_attribute_location).map(
                    |included_file_id| {
                        (
                            included_file_id,
                            error_location.start(),
                            error_location.end(),
                            parse_error.code.clone(),
                            parse_error.msg.clone(),
                        )
                    },
                )
            }
        }
        Some(DiagnosticLocation::Normal(range)) => {
            let default_range = (
                file_id,
                range.start(),
                range.end(),
                parse_error.code.clone(),
                parse_error.msg.clone(),
            );
            match parse_error.code.as_str() {
                // Do not report L0000, it is already reported via a DiagnosticLocation::Included parse error
                "L0000" => None,
                // For certain warnings, OTP returns a diagnostic with a wide range (e.g. a full record definition)
                // That can be very verbose and distracting, so we try restricting the range to the relevant parts only.
                "L1227" => {
                    let name = function_undefined_from_message(&parse_error.msg);
                    match exported_function_name_range(db, file_id, name, *range) {
                        Some(name_range) => Some((
                            file_id,
                            name_range.start(),
                            name_range.end(),
                            parse_error.code.clone(),
                            parse_error.msg.clone(),
                        )),
                        None => Some(default_range),
                    }
                }
                "L1295" => {
                    let name = type_undefined_from_message(&parse_error.msg);
                    match exported_type_name_range(db, file_id, name, *range) {
                        Some(name_range) => Some((
                            file_id,
                            name_range.start(),
                            name_range.end(),
                            parse_error.code.clone(),
                            parse_error.msg.clone(),
                        )),
                        None => Some(default_range),
                    }
                }
                "L1230" | "L1309" => match function_name_range(db, file_id, *range) {
                    Some(name_range) => Some((
                        file_id,
                        name_range.start(),
                        name_range.end(),
                        parse_error.code.clone(),
                        parse_error.msg.clone(),
                    )),
                    None => Some(default_range),
                },
                "L1296" => match type_alias_name_range(db, file_id, *range) {
                    Some(name_range) => Some((
                        file_id,
                        name_range.start(),
                        name_range.end(),
                        parse_error.code.clone(),
                        parse_error.msg.clone(),
                    )),
                    None => Some(default_range),
                },
                "L1308" => match spec_name_range(db, file_id, *range) {
                    Some(name_range) => Some((
                        file_id,
                        name_range.start(),
                        name_range.end(),
                        parse_error.code.clone(),
                        parse_error.msg.clone(),
                    )),
                    None => Some(default_range),
                },
                "L1260" => match record_name_range(db, file_id, *range) {
                    Some(name_range) => Some((
                        file_id,
                        name_range.start(),
                        name_range.end(),
                        parse_error.code.clone(),
                        parse_error.msg.clone(),
                    )),
                    None => Some(default_range),
                },
                _ => Some(default_range),
            }
        }
        None => Some((
            file_id,
            TextSize::default(),
            TextSize::default(),
            parse_error.code.clone(),
            parse_error.msg.clone(),
        )),
    }
}

fn related_file_id(db: &RootDatabase, file_id: FileId, path: &Path) -> Option<FileId> {
    db.file_project(file_id).and_then(|project| {
        let path_str = path.to_string_lossy();
        let vfs_path = if path.is_absolute() {
            VfsPath::new_real_path(path_str.as_ref().to_string())
        } else {
            db.file(file_id)
                .path(db)
                .parent()?
                .join(path_str.as_ref())?
        };

        // Search through all source roots in the project to find the file
        project.source_roots(db).iter().find_map(|&source_root_id| {
            let source_root = db.source_root(source_root_id).source_root(db);
            source_root.file_for_path(&vfs_path)
        })
    })
}

fn exported_function_name_range(
    db: &RootDatabase,
    file_id: FileId,
    name: Option<String>,
    range: TextRange,
) -> Option<TextRange> {
    let name = name?;
    let sema = Semantic::new(db);
    let source_file = sema.parse(file_id);
    let export = algo::find_node_at_offset::<ast::ExportAttribute>(
        source_file.value.syntax(),
        range.start(),
    )?;
    export.funs().find_map(|fun| {
        if fun.to_string() == name {
            Some(fun.syntax().text_range())
        } else {
            None
        }
    })
}

fn exported_type_name_range(
    db: &RootDatabase,
    file_id: FileId,
    name: Option<String>,
    range: TextRange,
) -> Option<TextRange> {
    let name = name?;
    let sema = Semantic::new(db);
    let source_file = sema.parse(file_id);
    let export_type = algo::find_node_at_offset::<ast::ExportTypeAttribute>(
        source_file.value.syntax(),
        range.start(),
    )?;
    export_type.types().find_map(|fun| {
        if fun.to_string() == name {
            Some(fun.syntax().text_range())
        } else {
            None
        }
    })
}

fn function_name_range(db: &RootDatabase, file_id: FileId, range: TextRange) -> Option<TextRange> {
    let sema = Semantic::new(db);
    let source_file = sema.parse(file_id);
    let function =
        algo::find_node_at_offset::<ast::FunDecl>(source_file.value.syntax(), range.start())?;
    Some(function.name()?.syntax().text_range())
}

fn record_name_range(db: &RootDatabase, file_id: FileId, range: TextRange) -> Option<TextRange> {
    let sema = Semantic::new(db);
    let source_file = sema.parse(file_id);
    let record =
        algo::find_node_at_offset::<ast::RecordDecl>(source_file.value.syntax(), range.start())?;
    Some(record.name()?.syntax().text_range())
}

fn spec_name_range(db: &RootDatabase, file_id: FileId, range: TextRange) -> Option<TextRange> {
    let sema = Semantic::new(db);
    let source_file = sema.parse(file_id);
    let spec = algo::find_node_at_offset::<ast::Spec>(source_file.value.syntax(), range.start())?;
    Some(spec.fun()?.syntax().text_range())
}

fn type_alias_name_range(
    db: &RootDatabase,
    file_id: FileId,
    range: TextRange,
) -> Option<TextRange> {
    let sema = Semantic::new(db);
    let source_file = sema.parse(file_id);
    let type_alias =
        algo::find_node_at_offset::<ast::TypeAlias>(source_file.value.syntax(), range.start())?;
    Some(type_alias.name()?.name()?.syntax().text_range())
}

/// For an error in an included file, find the include directive, work
/// out what include file it refers to, get its FileId
pub fn included_file_file_id(
    db: &RootDatabase,
    file_id: FileId,
    file_attribute_location: TextRange,
) -> Option<FileId> {
    let parsed = db.parse(file_id);
    let form_list = db.file_form_list(file_id);
    let include = form_list.includes().find_map(|(idx, include)| {
        let form = include.form_id().get(&parsed.tree());
        if form.syntax().text_range().start() >= file_attribute_location.start() {
            db.resolve_include(db.file_app(file_id), InFile::new(file_id, idx))
        } else {
            None
        }
    })?;
    Some(include)
}

/// Find the include directive in `file_id` that brought in `included_file_id`.
/// Returns the IncludeAttributeId and a reference to the IncludeAttribute if found.
pub(crate) fn find_include_directive_for_file(
    db: &dyn DefDatabase,
    file_id: FileId,
    included_file_id: FileId,
) -> Option<(IncludeAttributeId, TextRange)> {
    let form_list = db.file_form_list(file_id);

    for (idx, include) in form_list.includes() {
        if let Some(resolved) = db.resolve_include(db.file_app(file_id), InFile::new(file_id, idx))
            && resolved == included_file_id
        {
            // Use file_range to get just the include path, not the whole directive
            let range = include.file_range(db, file_id);
            return Some((idx, range));
        }
    }
    None
}

/// Compute the text range for a preprocessor condition directive.
/// For -if and -elif, this returns the range of the condition expression if available,
/// otherwise the range of the whole directive.
pub(crate) fn compute_pp_condition_range(
    db: &dyn DefDatabase,
    file_id: FileId,
    cond_id: PPConditionId,
) -> TextRange {
    let form_list = db.file_form_list(file_id);
    let condition = &form_list[cond_id];
    let parsed = db.parse(file_id);
    let tree = parsed.tree();

    // Get the form and try to extract the condition expression range
    match condition {
        hir::PPCondition::If { form_id, .. } => {
            let form = form_id.get(&tree);
            // Try to get just the condition expression range
            form.cond()
                .map(|cond| cond.syntax().text_range())
                .unwrap_or_else(|| form.syntax().text_range())
        }
        hir::PPCondition::Elif { form_id, .. } => {
            let form = form_id.get(&tree);
            // Try to get just the condition expression range
            form.cond()
                .map(|cond| cond.syntax().text_range())
                .unwrap_or_else(|| form.syntax().text_range())
        }
        // For other conditions, return the whole directive range
        _ => condition.form_id().range(db, file_id),
    }
}

/// For an error in an included file, find the next form occurring after `file_attribute_location`
/// in the file, and return its full syntax range provided it is an include or include_lib
fn include_directive_range(
    db: &RootDatabase,
    file_id: FileId,
    file_attribute_location: TextRange,
) -> Option<TextRange> {
    let form_list = db.file_form_list(file_id);

    form_list.includes().find_map(|(_, include)| {
        let form_range = include.form_id().range(db, file_id);

        // Check if this form starts after directive_location
        if form_range.start() >= file_attribute_location.start() {
            // Return the full syntax range of the include directive
            Some(form_range)
        } else {
            None
        }
    })
}

/// Given syntax errors from ELP native and erlang service, combine
/// them by discarding any erlang service syntax errors for a form if
/// ELP has reported any too.  This is done by merging labels, with
/// ELP native taking priority.
fn combine_syntax_errors(native: &Labeled, erlang_service: &Labeled) -> Labeled {
    let mut res = native.clone();
    erlang_service.iter().for_each(|(label, diags)| {
        if label.is_some() {
            res.entry(label.clone()).or_insert(diags.clone());
        } else {
            // If there is no enclosing form, keep both sets
            res.entry(label.clone())
                .or_default()
                .extend(diags.iter().cloned());
        }
    });
    res
}

/// Combine the ELP and erlang_service diagnostics.  In particular,
/// flatten any cascading diagnostics if possible.
pub fn attach_related_diagnostics(
    file_id: FileId,
    native: LabeledDiagnostics,
    erlang_service: LabeledDiagnostics,
) -> Vec<Diagnostic> {
    // Requirements
    // - Both ELP and Erlang Service report syntax errors. Ensure only
    //   one of these sources is used per form, giving ELP priority.
    // - Erlang Service reports "undefined XXX" errors wherever
    //   a function with a syntax error is used.  In this case, make
    //   the "undefined" error a related diagnostic to they syntax
    //   error, rather than a stand alone one.

    // There is a many-to-many relationship between syntax errors and
    // related info, because there can be more than one syntax error
    // in a given function, and the function may be used in multiple
    // places so generate many "undefined XXX" diagnostics.  So we
    // keep track of "undefined XXX" diagnostics that have been used
    // as related info, then remove them at the end.

    // Step one.
    // Harmonise the ELP native and erlang service syntax errors.
    let combined_labeled_syntax_errors = combine_syntax_errors(
        &native.labeled_syntax_errors,
        &erlang_service.labeled_syntax_errors,
    );

    // Step two.
    // - Attach related info to any syntax errors in a given MFA that
    //   cause an "undefined MFA" diagnostic.
    // - Mark the MFA as being dealt with, and so added to the `to_remove` list.
    let mut undefineds_to_remove: FxHashSet<&Option<DiagnosticLabel>> = FxHashSet::default();
    let syntax_errors_with_related = combined_labeled_syntax_errors
        .iter()
        .flat_map(|(mfa_label, syntax_error_diags)| {
            if let Some(related) = erlang_service.labeled_undefined_errors.get(mfa_label) {
                undefineds_to_remove.insert(mfa_label);
                let related_info = related.iter().map(|d| d.as_related(file_id)).collect_vec();
                syntax_error_diags
                    .iter()
                    .map(|d| d.clone().with_related(Some(related_info.clone())))
                    .collect_vec()
            } else {
                syntax_error_diags.to_vec()
            }
        })
        .collect_vec();

    // Step 3.
    // Filter the "undefined XXX" syntax errors to remove the ones
    // that will be reported as related information in a syntax error
    // diagnostic.
    let erlang_service_undefined_not_related = erlang_service
        .labeled_undefined_errors
        .iter()
        .filter(|(k, _)| !undefineds_to_remove.contains(k))
        .flat_map(|(_, v)| v);

    // Step 4.
    // Split erlang service normal diagnostics into undefined macro diagnostics (E1507/E1508),
    // unresolved include diagnostics (E1516), and other diagnostics in a single pass
    let mut erlang_service_undefined_macros = Vec::new();
    let mut erlang_service_unresolved_includes = Vec::new();
    let mut erlang_service_other = Vec::new();

    for d in erlang_service.normal {
        match &d.code {
            DiagnosticCode::ErlangService(code) if code == "E1507" || code == "E1508" => {
                erlang_service_undefined_macros.push(d);
            }
            DiagnosticCode::ErlangService(code) if code == "E1516" => {
                erlang_service_unresolved_includes.push(d);
            }
            _ => {
                erlang_service_other.push(d);
            }
        }
    }

    // Collect E1507/E1508 from labeled_undefined_errors for filtering
    let undefined_macros_from_labeled: Vec<_> = erlang_service_undefined_not_related
        .clone()
        .filter(|d| {
            matches!(&d.code, DiagnosticCode::ErlangService(code) if code == "E1507" || code == "E1508")
        })
        .cloned()
        .collect();

    // Collect E1516 from labeled_undefined_errors for filtering
    let unresolved_includes_from_labeled: Vec<_> = erlang_service_undefined_not_related
        .clone()
        .filter(|d| matches!(&d.code, DiagnosticCode::ErlangService(code) if code == "E1516"))
        .cloned()
        .collect();

    // Combine all E1507/E1508 diagnostics for filtering (clone to avoid borrow issues)
    let all_undefined_macros: Vec<_> = erlang_service_undefined_macros
        .iter()
        .cloned()
        .chain(undefined_macros_from_labeled)
        .collect();

    // Combine all E1516 diagnostics for filtering
    let all_unresolved_includes: Vec<_> = erlang_service_unresolved_includes
        .iter()
        .cloned()
        .chain(unresolved_includes_from_labeled)
        .collect();

    // Step 5.
    // Filter out W0056 diagnostics if there's a matching E1507/E1508 for the same macro
    // Filter out W0057 diagnostics if there's a matching E1516 for the same include
    let filtered_native_normal = native.normal.into_iter().filter(|d| {
        if d.code == DiagnosticCode::HirUnresolvedMacro {
            // Check if there's a matching E1507/E1508 diagnostic
            let has_matching_erlang_service = all_undefined_macros.iter().any(|es_diag| {
                // Check if ranges overlap
                d.range.intersect(es_diag.range).is_some()
            });

            // Keep W0056 only if there's no matching E1507/E1508
            return !has_matching_erlang_service;
        }

        if d.code == DiagnosticCode::HirUnresolvedInclude {
            // Check if there's a matching E1516 diagnostic
            let has_matching_erlang_service = all_unresolved_includes.iter().any(|es_diag| {
                // Check if ranges overlap
                d.range.intersect(es_diag.range).is_some()
            });

            // Keep W0057 only if there's no matching E1516
            return !has_matching_erlang_service;
        }

        true // Keep all other diagnostics
    });

    filtered_native_normal
        .chain(erlang_service_other)
        .chain(erlang_service_undefined_macros)
        .chain(erlang_service_unresolved_includes)
        .chain(syntax_errors_with_related)
        .chain(erlang_service_undefined_not_related.cloned())
        // TODO:AZ: consider returning an iterator
        .collect_vec()
}

fn erlang_service_label(diagnostic: &Diagnostic) -> Option<DiagnosticLabel> {
    match &diagnostic.code {
        DiagnosticCode::ErlangService(s) => match s.as_str() {
            "L1227" => function_undefined_from_message(&diagnostic.message)
                .map(|s| DiagnosticLabel::MFA(Label::new_raw(s))),
            "L1308" => spec_for_undefined_function_from_message(&diagnostic.message)
                .map(|s| DiagnosticLabel::MFA(Label::new_raw(s))),
            _ => None,
        },
        _ => None,
    }
}

pub fn function_undefined_from_message(s: &str) -> Option<String> {
    static RE: LazyLock<Regex> =
        LazyLock::new(|| Regex::new(r"^function ([^\s]+) undefined$").expect("valid regex"));

    RE.captures_iter(s).next().map(|c| c[1].to_string())
}

pub fn type_undefined_from_message(s: &str) -> Option<String> {
    static RE: LazyLock<Regex> =
        LazyLock::new(|| Regex::new(r"^type ([^\s]+) undefined$").expect("valid regex"));

    RE.captures_iter(s).next().map(|c| c[1].to_string())
}

pub fn spec_for_undefined_function_from_message(s: &str) -> Option<String> {
    static RE: LazyLock<Regex> = LazyLock::new(|| {
        Regex::new(r"^spec for undefined function ([^\s]+)$").expect("valid regex")
    });

    RE.captures_iter(s).next().map(|c| c[1].to_string())
}

// ---------------------------------------------------------------------

// To run the tests via cargo
// cargo test --package elp_ide --lib
#[cfg(test)]
mod tests {
    use elp_ide_db::elp_base_db::assert_eq_expected;
    use elp_ide_db::elp_base_db::fixture::WithFixture;
    use expect_test::expect;

    use super::*;
    use crate::codemod_helpers::FunctionMatch;
    use crate::codemod_helpers::MFA;
    use crate::diagnostics::DiagnosticCode;
    use crate::tests::check_diagnostics;
    use crate::tests::check_diagnostics_with_config;
    use crate::tests::check_diagnostics_with_config_and_ad_hoc;
    use crate::tests::check_diagnostics_with_config_and_extra;
    use crate::tests::check_specific_fix;

    #[test]
    fn ssr_whole_match_fixes_require_written_source() {
        for (code, expression) in [
            ("W0028", "length(lists:flatten([[X], [b]]))"),
            ("W0029", "hd(lists:reverse([a, X]))"),
            ("W0033", "lists:zip(lists:seq(2, length([a, X])), [a, X])"),
            (
                "W0035",
                "lists:foldl(fun({K, V}, Acc) -> Acc#{K => V} end, #{}, [{a, X}])",
            ),
            ("W0056", "lists:reverse([X, a]) ++ [b]"),
            (
                "W0065",
                "case length([a, X]) of 0 -> empty; _ -> non_empty end",
            ),
            ("W0069", "X and true"),
            ("W0070", "[A + 1 || A <- [B * 2 || B <- [X, 2]]]"),
            ("W0072", "string:lowercase(binary:encode_hex(<<X>>))"),
            // @fb-only: ("WA034", "ct_helper:setup_many([], [{key, X}])"),
        ] {
            let config = DiagnosticsConfig::default()
                .configure_diagnostics(&LintConfig::default(), &[code.to_owned()], &[])
                .unwrap()
                .set_experimental(true);
            let fixture_header = format!(
                "//- /include/macros.hrl include_path:/include\n-define(HEADER(X), {expression}).\n\
                 //- /src/probe.erl\n-module(probe).\n-include(\"macros.hrl\").\n\
                 -define(LOCAL(X), {expression}).\n"
            );
            for (body, expected_fix) in [
                ("?HEADER(X)", false),
                ("?LOCAL(X)", false),
                (expression, true),
            ] {
                let source = format!("{fixture_header}~probe(X) -> {body}.\n");
                let (db, fixture) = RootDatabase::with_fixture(&source);
                let diags = native_diagnostics(
                    &db,
                    &config,
                    &DiagnosticsTrigger::Cli,
                    &Vec::new(),
                    fixture.file_id(),
                );
                let [diag] = diags.normal.as_slice() else {
                    panic!(
                        "expected one {code} diagnostic for {body}, got {:?}",
                        diags.normal
                    );
                };
                let has_rewrite = diag.fixes.iter().flatten().any(|fix| {
                    fix.group != Some(GroupLabel::ignore())
                        && fix.group != Some(GroupLabel::fixme())
                });
                assert!(
                    has_rewrite == expected_fix,
                    "{code} on {body}: rewrite = {has_rewrite}"
                );
            }
        }
    }

    #[test]
    fn ssr_linter_config_can_override_written_source_fix_restriction() {
        let source = r#"
//- /include/macros.hrl include_path:/include
-define(REVERSE(X), lists:reverse([X, a]) ++ [b]).
//- /src/probe.erl
-module(probe).
-include("macros.hrl").
~probe(Actual) -> ?REVERSE(Actual).
"#;
        let (db, fixture) = RootDatabase::with_fixture(source);
        for (restrict, expected_rewrite) in [(true, false), (false, true)] {
            let lint_config: LintConfig = toml::from_str(&format!(
                "[linters.lists_reverse_append]\nrestrict_fixes_to_written_source = {restrict}"
            ))
            .unwrap();
            let config = DiagnosticsConfig::default()
                .configure_diagnostics(&lint_config, &["W0056".to_owned()], &[])
                .unwrap();
            let diags = native_diagnostics(
                &db,
                &config,
                &DiagnosticsTrigger::Cli,
                &Vec::new(),
                fixture.file_id(),
            );
            let [diag] = diags.normal.as_slice() else {
                panic!("expected one W0056 diagnostic, got {:?}", diags.normal);
            };
            let has_rewrite = diag
                .fixes
                .iter()
                .flatten()
                .any(|fix| fix.id.0 == "lists_reverse_append");
            assert_eq_expected!(expected_rewrite, has_rewrite);
        }
    }

    #[test]
    fn ssr_fix_restriction_survives_layered_lint_config() {
        let code = DiagnosticCode::ListsReverseAppend;
        let base: LintConfig = toml::from_str(
            "[linters.lists_reverse_append]\nrestrict_fixes_to_written_source = false",
        )
        .unwrap();
        let common: LintConfig =
            toml::from_str("[linters.lists_reverse_append]\nenabled = true").unwrap();
        let override_restriction: LintConfig = toml::from_str(
            "[linters.lists_reverse_append]\nrestrict_fixes_to_written_source = true",
        )
        .unwrap();
        let merged = base.merge(common);
        assert_eq_expected!(Some(true), merged.get_is_enabled_override(&code));
        let restriction = |config: &LintConfig| {
            config
                .get_ssr_patterns_linter_config(&code)
                .and_then(|config| config.restrict_fixes_to_written_source)
        };
        assert_eq_expected!(Some(false), restriction(&merged));
        assert_eq_expected!(Some(true), restriction(&merged.merge(override_restriction)));
    }

    #[test]
    fn syntax_error() {
        check_diagnostics(
            r#"
//- expect_parse_errors
-module(main).
foo() -> XX 3.0.
    %%   ^^ error: P1711: Syntax Error
"#,
        );
    }

    #[test]
    fn record_decl_no_warning() {
        check_diagnostics(
            r#"
-module(main).
-define(NAME, name).
-record(?NAME, {}).
"#,
        )
    }

    // #[test]
    // fn define_type_missing_comma() {
    //     let mut parser = Parser::new();
    //     let text = concat!("-define(foo,  [?F1, ?F2]).");

    //     let source_fn = |range: Range<usize>| text[range.start..range.end].to_string();
    //     let parsed = Arc::new(to_sourcefile(&parser.parse(&text), &source_fn));
    //     let d = crate::diagnostics::form_missing_separator_diagnostics(parsed);
    //     assert_eq!(
    //         format!("{:?}", d),
    //         "[Diagnostic { message: \"Missing ','\", range: 8..11, severity: Warning, code: Some(DiagnosticCode(\"missing_comma\")) }]"
    //     )
    // }

    #[test]
    fn filter_diagnostics() {
        let diag1 = DiagnosticCode::ErlangService("P1700".to_string());
        let diag2 = DiagnosticCode::ErlangService("L1201".to_string());
        let diag3 = DiagnosticCode::ErlangService("P1711".to_string());
        let diagk = DiagnosticCode::ErlangService("another diagnostic".to_string());
        let diags = vec![diag1, diag2, diag3.clone(), diagk.clone()];
        assert_eq!(
            diags
                .into_iter()
                .filter(|d| !is_implemented_in_elp(d, FileKind::SrcModule))
                .collect::<Vec<_>>(),
            vec![diag3, diagk]
        );
    }

    #[test]
    fn filter_diagnostics_escript() {
        let diag1 = DiagnosticCode::ErlangService("P1700".to_string());
        let diag2 = DiagnosticCode::ErlangService("L1201".to_string());
        let diag3 = DiagnosticCode::ErlangService("P1711".to_string());
        let diagk = DiagnosticCode::ErlangService("another diagnostic".to_string());
        let diags = vec![diag1.clone(), diag2.clone(), diag3.clone(), diagk.clone()];
        assert_eq!(
            diags
                .into_iter()
                .filter(|d| !is_implemented_in_elp(d, FileKind::Escript))
                .collect::<Vec<_>>(),
            vec![diag1, diag2, diag3, diagk]
        );
    }

    #[test]
    fn filter_experimental() {
        let config = DiagnosticsConfig::default().disable(DiagnosticCode::UndefinedFunction);
        check_diagnostics_with_config_and_ad_hoc(
            DiagnosticsConfig {
                experimental: true,
                ..config.clone()
            },
            &vec![&|acc, sema, file_id, _ext| {
                replace_call::replace_call_site(
                    &FunctionMatch::MFA {
                        mfa: MFA {
                            module: "foo".into(),
                            name: "bar".into(),
                            arity: 0,
                        },
                    },
                    replace_call::Replacement::UseOk,
                    &replace_call::adhoc_diagnostic,
                    acc,
                    sema,
                    file_id,
                )
            }],
            r#"
            //- /src/main.erl
            -module(main).

            do_foo() ->
              X = foo:bar(),
            %%    ^^^^^^^^^ weak: ad-hoc:foo:bar/0: 'foo:bar/0' called
            %%            | 💡 Replace call to '"foo:bar/0"' with ok
              X.
            //- /src/foo.erl
            -module(foo).
            -export([bar/0]).
            bar() -> ok.
            "#,
        );
        check_diagnostics_with_config(
            DiagnosticsConfig {
                experimental: false,
                ..config
            },
            r#"
            -module(main).

            do_foo() ->
              X = foo:bar(),
              X.
            "#,
        )
    }

    #[test]
    fn label_syntax_error_not_function() {
        let fixture_str = r#"
  //- expect_parse_errors
    -module(main).
    -record(person, {(name + XXX)}).
  %%                 ^^^^^^^ error: P1711: Syntax Error
  %%                            ^ error: P1711: Syntax Error
"#;
        check_diagnostics(fixture_str);
        let diagnostic = Diagnostic::error(
            DiagnosticCode::SyntaxError,
            TextRange::new(36.into(), 43.into()),
            "Syntax Error".to_owned(),
        );
        let source_file = SourceFile::parse_text(fixture_str);
        expect![[r#"
            Some(
                Range(
                    5..45,
                ),
            )
        "#]]
        .assert_debug_eq(&diagnostic_label(&diagnostic, &source_file.tree()));
    }

    #[test]
    fn elp_ignore_1() {
        check_diagnostics(
            r#"
  baz(1)->4.
%%^^^^^^^^^^ error: L1201: no module definition
%%         | 💡 <suppression>
  foo(2)->3.
"#,
        );
    }

    #[test]
    fn elp_ignore_2() {
        check_diagnostics(
            r#"
 %% elp:ignore L1201
  baz(1)->4.
  foo(2)->3.
"#,
        );
    }

    #[test]
    fn elp_ignore_3() {
        // The `%% elp:ignore L1201` annotation is on the line *above* the
        // blank line, so its suppression range covers the blank — not the
        // `baz(1)->4.` that triggers L1201. The L1201 still fires, AND
        // W0081 (redundant_suppression) now correctly flags the misplaced
        // annotation, anchored on the stale `L1201` code.
        check_diagnostics(
            r#"
 %% elp:ignore L1201
%%             ^^^^^ warning: W0081: Redundant suppression: no `L1201 (missing_module)` diagnostic in suppressed range
%%                 | 💡 Delete redundant suppression

  baz(1)->4.
%%^^^^^^^^^^ error: L1201: no module definition
%%         | 💡 <suppression>
  foo(2)->3.
"#,
        );
    }

    #[test]
    fn elp_ignore_4() {
        check_diagnostics(
            r#"
             -module(main).

             baz()->
               Foo = 1,
             %%^^^ warning: W0007: match is redundant
             %%  | 💡 Remove match
             %%  | 💡 <suppression>
               % elp:ignore W0007
               Bar = 2,
               ok.
             "#,
        );
    }

    #[test]
    fn elp_ignore_5() {
        // The `% elp:ignore W0007` annotation has a blank line below it, so
        // its suppression range covers that blank. W0007 still fires on the
        // `Bar = 2,` line below the blank, and W0081 now correctly flags
        // the stale `W0007` code in the misplaced annotation.
        check_diagnostics(
            r#"
             -module(main).

             baz()->
               Foo = 1,
             %%^^^ warning: W0007: match is redundant
             %%  | 💡 Remove match
             %%  | 💡 <suppression>
               % elp:ignore W0007
             %%             ^^^^^ warning: W0081: Redundant suppression: no `W0007 (trivial_match)` diagnostic in suppressed range
             %%                 | 💡 Delete redundant suppression

               Bar = 2,
             %%^^^ warning: W0007: match is redundant
             %%  | 💡 Remove match
             %%  | 💡 <suppression>
               ok.
             "#,
        );
    }

    #[test]
    fn group_related_diagnostics_1() {
        let labeled_undefined_errors = FxHashMap::from_iter([(
            Some(DiagnosticLabel::MFA(Label::new_raw("foo/0"))),
            vec![
                Diagnostic {
                    message: "function foo/0 undefined".to_string(),
                    range: TextRange::new(21.into(), 43.into()),
                    severity: Severity::Error,
                    cli_severity: None,
                    tag: None,
                    categories: FxHashSet::default(),
                    fixes: None,
                    related_info: None,
                    code: "L1227".into(),
                    code_doc_uri: None,
                    doc_path_override: None,
                    extra: None,
                },
                Diagnostic {
                    message: "function foo/0 undefined".to_string(),
                    range: TextRange::new(74.into(), 79.into()),
                    severity: Severity::Error,
                    cli_severity: None,
                    tag: None,
                    categories: FxHashSet::default(),
                    fixes: None,
                    related_info: None,
                    code: "L1227".into(),
                    code_doc_uri: None,
                    doc_path_override: None,
                    extra: None,
                },
                Diagnostic {
                    message: "spec for undefined function foo/0".to_string(),
                    range: TextRange::new(82.into(), 99.into()),
                    severity: Severity::Error,
                    cli_severity: None,
                    tag: None,
                    categories: FxHashSet::default(),
                    fixes: None,
                    related_info: None,
                    code: "L1308".into(),
                    code_doc_uri: None,
                    doc_path_override: None,
                    extra: None,
                },
            ],
        )]);
        let labeled_syntax_errors = FxHashMap::from_iter([(
            Some(DiagnosticLabel::MFA(Label::new_raw("foo/0"))),
            vec![Diagnostic {
                message: "syntax error before: '->'".to_string(),
                range: TextRange::new(106.into(), 108.into()),
                severity: Severity::Error,
                cli_severity: None,
                tag: None,
                categories: FxHashSet::default(),
                fixes: None,
                related_info: None,
                code: "P1711".into(),
                code_doc_uri: None,
                doc_path_override: None,
                extra: None,
            }],
        )]);
        let extra_diags = LabeledDiagnostics {
            normal: vec![],
            labeled_syntax_errors,
            labeled_undefined_errors,
        };

        let config = DiagnosticsConfig::default();
        check_diagnostics_with_config_and_extra(
            config,
            &extra_diags,
            r#"
             //- expect_parse_errors
             -module(main).

             -export([foo/0,bar/0]).

             -spec bar() -> ok.
             bar() -> foo().

             -spec foo() -> ok.
             foo( -> ok. %%
             %%  ^ error: W0004: Missing ')'
             %%  | Related info: 0:21-43 function foo/0 undefined
             %%  | Related info: 0:74-79 function foo/0 undefined
             %%  | Related info: 0:82-99 spec for undefined function foo/0
            "#,
        );
    }

    #[test]
    fn group_related_diagnostics_elp_only() {
        // Demonstrate that ELP does not pick up a syntax error in the
        // spec, same code as in test/test_projects/diagnostics/app_a/src/syntax.erl
        check_diagnostics(
            r#"
             -module(main).

             -spec blah(Pred :: fun ((T) -> erlang:boolean), List :: [T]) -> erlang:boolean().
             blah(0, _Y) -> 1;
             %%      ^^ warning: W0088: Argument 2 of blah/2 is ignored by every clause and only passed by local calls, so it can be removed.
             %%       | 💡 <suppression>
             blah(X, _Y) -> X + 1.
            "#,
        );
    }

    #[test]
    fn group_related_diagnostics_export_unknown() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- expect_parse_errors
             //- /src/a_mod.erl app:app_a
             -module(a_mod).
             -export([foo/0]).

             foo() -> syntax error oops.
             %%              ^^^^^ error: P1711: syntax error before: error
             %%                  | Related info: 0:25-30 function foo/0 undefined
            "#,
        );
    }

    #[test]
    fn group_related_diagnostics_wtf() {
        // Note: the cascade fails because ELP errors out to such an
        // extent we do not even see bar() as a function.
        check_diagnostics(
            r#"
             //- erlang_service
             //- expect_parse_errors
             //- native
             //- /src/a_mod.erl app:app_a
             -module(a_mod).
             -export([foo/0]).

             foo() ->
                  bar().
             %%   ^^^^^ error: L1227: function bar/0 undefined

             bar() -> !!! %% syntax error
             %%<^^^^^^^^^ error: P1711: Syntax Error
            "#,
        );
    }

    // --- Native records (EEP-79), surfaced via the erlang_service ---

    #[test]
    fn native_record_parses_and_is_accepted() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([f/1, g/1, h/1]).
             -record(#point {x, y}).
             -record(#if {a}).
             f(V) -> #point{x = V, y = 0}.
             g(R) -> R#point.x.
             h(V) -> #if{a = V}.
            "#,
        );
    }

    #[test]
    fn native_record_bad_declaration() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- expect_parse_errors
             //- /src/main.erl
             -module(main).
             -record foo.
             %%      ^^^ error: P1798: bad record declaration
            "#,
        );
    }

    #[test]
    fn native_record_tuple_only_syntax_is_rejected() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([idx/0, info/0, guard/1]).
             -record(#point {x, y}).
             idx() -> #point.x.
             %%       ^^^^^^^^ error: L1343: syntax #point.x is only supported for tuple records
             info() -> record_info(size, point).
             %%                    ^^^^ error: L1342: record_info/2 is only supported for tuple records
             guard(V) when #point{x = V, y = V} =:= V -> ok.
             %%            ^^^^^^^^^^^^^^^^^^^^ error: L1337: creating a record in a guard is only supported for tuple records
            "#,
        );
    }

    #[test]
    fn native_import_record_after_function_definition() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([g/0, f/1]).
             g() -> ok.
             -import_record(other, [r]).
             f(V) -> #r{a = V}.
            "#,
        );
    }

    #[test]
    fn native_record_local_creation_must_be_complete() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([missing/0, unknown/0]).
             -record(#point {x, y}).
             missing() -> #point{x = 1}.
             %%           ^^^^^^^^^^^^^ error: L1335: field y is not initialized in native record point
             unknown() -> #point{z = 1}.
             %%                  ^ error: L1256: field z undefined in record point
            "#,
        );
    }

    #[test]
    fn native_record_type_cannot_be_restricted() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export_type([t/0]).
             -record(#xy {x, y}).
             -type t() :: #xy{x :: integer()}.
             %%               ^^^^^^^^^^^^ error: L1339: native records do not allow special field types
            "#,
        );
    }

    #[test]
    fn native_record_defined_in_header_warns() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([f/1]).
             -include("rec.hrl").
             %%<^^^^^^^^^^^^^^^^^ warning: L0000: Issue in included file
             %%                 | Related info: 1:0-18 L1345: record h is defined in a header file
             f(V) -> #h{a = V, b = 0}.
             //- /src/rec.hrl
             -record(#h {a, b}).
            "#,
        );
    }

    #[test]
    fn native_record_export_record_diagnostics() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -record(tup, {a}).
             -export_record([tup]).
             %%<^^^^^^^^^^^^^^^^^^ error: L1340: tuple records cannot be exported; only native records can
             -export_record([nope]).
             %%<^^^^^^^^^^^^^^^^^^^ error: L1334: native record nope undefined
             -export_record([nope]).
             %%<^^^^^^^^^^^^^^^^^^^ error: L1344: native record nope already exported
            "#,
        );
    }

    // Pins the (deliberately upstream-faithful) asymmetry in
    // `check_export_record_2`: a duplicate export of an *existing native*
    // record does NOT produce `native_record_already_exported`, even though a
    // duplicate export of a tuple/undefined record does (see
    // `native_record_export_record_diagnostics`).
    //
    // The native success branch recurses with the pre-update `Seen0` rather
    // than `Seen = sets:add_element(R, Seen0)`, so the native record name is
    // never added to the seen-set and the second export is treated as fresh.
    // This matches upstream OTP `erl_lint.erl` `check_export_record_2/5`
    // verbatim (the native branch passes `Seen0`; the tuple and undefined
    // branches pass `Seen`) as of OTP HEAD. If this test starts emitting
    // L1344, the port has diverged from upstream.
    #[test]
    fn native_record_duplicate_export_not_flagged() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -record(#r {x}).
             -export_record([r]).
             -export_record([r]).
            "#,
        );
    }

    // ELP's own (tree-sitter) grammar also rejects the malformed
    // `-export_record`, so `//- expect_parse_errors` lets the fixture through
    // to assert the erlang_service lint message.
    #[test]
    fn native_record_bad_export_record() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- expect_parse_errors
             //- /src/main.erl
             -module(main).
             -record(#point {x, y}).
             %%       ^^^^^ warning: L1260: record point is unused
             -export_record(point).
             %%<^^^^^^^^^^^^^^^^^^ error: L1341: badly formed -export_record(); expected a list of record names
            "#,
        );
    }

    #[test]
    fn native_record_import_redefine_conflicts() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/redefine_imported.erl
             -module(redefine_imported).
             -import_record(other, [r]).
             -record(#r {x}).
             %%<^^^^^^^^^^^^ error: L1332: record r already imported from other
             //- /src/redefine_local.erl
             -module(redefine_local).
             -record(#r {x}).
             %%       ^ warning: L1260: record r is unused
             -import_record(other, [r]).
             %%<^^^^^^^^^^^^^^^^^^^^^^^ error: L1333: record r is already defined locally
            "#,
        );
    }

    #[test]
    fn native_record_default_must_be_constant() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([f/0]).
             -record(#p {x = self(), y}).
             %%          ^ error: L1336: illegal default value for field x in native record p
             f() -> #p{x = 1, y = 2}.
            "#,
        );
    }

    #[test]
    fn native_record_multi_field_init_rejected() {
        check_diagnostics(
            r#"
             //- erlang_service
             //- /src/main.erl
             -module(main).
             -export([f/0]).
             -record(#p {x, y}).
             f() -> #p{_ = 0}.
             %%        ^ error: L1338: multi-field initialization (assigning to _) is only supported for tuple records
            "#,
        );
    }

    #[test]
    fn check_specific_fix_works() {
        check_specific_fix(
            "Remove match",
            r#"
             -module(main).

             baz()->
               Fo~o = 1.
             %%^^^ warning: W0007: match is redundant
             %%  | 💡 Remove match
             %%  | 💡 <suppression>
             "#,
            expect![[r#"
             -module(main).

             baz()->
               1.
             "#]],
        );
    }

    #[test]
    #[should_panic]
    fn check_specific_fix_mismatch() {
        check_specific_fix(
            "mismatched diagnostic message",
            r#"
             -module(main).

             baz()->
               Fo~o = 1.
             %%^^^ warning: W0007: match is redundant
             %%  | 💡 Remove match
             %%  | 💡 <suppression>
             "#,
            expect![[r#"
             -module(main).

             baz()->
               1.
             %%^^^^^^^ 💡 warning: match is redundant
             "#]],
        );
    }

    #[test]
    fn test_eqwalizer_diagnostics() {
        check_diagnostics(
            r#"
            //- eqwalizer
            //- /play/src/bar1e.erl app:play
                -module(bar1e).

                -spec baz() -> ok.
                baz() -> something_else.
            %%           ^^^^^^^^^^^^^^ error: eqwalizer: incompatible_types: eqwalizer: incompatible_types
            %%                        | 💡 Update returned value to 'ok'
            %%                        | 💡 Update function spec to return 'something_else'
            "#,
        );
    }

    #[test]
    fn test_nested_syntax_errors() {
        check_diagnostics(
            r#"
            //- expect_parse_errors
            -module(main).
            run() ->
                ExitCode =
                    try
                        Root = project_root(),
                        to_exit_code(run1(Root)),
                    catch
                        _:Reason -> to_exit_code(Reason)
            %%            ^^^^^^^^^  error: P1711: Syntax Error
                    end,
            %%      ^^^  error: P1711: Syntax Error

                erlang:halt(ExitCode).
            "#,
        );
    }

    #[test]
    fn restricted_range_for_undefined_function_diagnostic() {
        check_diagnostics(
            r#"
//- erlang_service
  -module(main).
  -export([foo/0, bar/0]).
%%                ^^^^^  error: L1227: function bar/0 undefined
  foo() -> ok.
"#,
        );
    }

    #[test]
    fn restricted_range_for_undefined_type_diagnostic() {
        check_diagnostics(
            r#"
//- erlang_service
  -module(main).
  -export_type([foo/0, bar/3]).
%%                     ^^^^^  error: L1295: type bar/3 undefined
  -type foo() :: integer().
"#,
        );
    }

    #[test]
    fn restricted_range_for_spec_for_undefined_function_diagnostic() {
        check_diagnostics(
            r#"
//- erlang_service
    -module(main).
    -export([foo/0]).
    -spec bar() -> ok.
%%        ^^^  error: L1308: spec for undefined function bar/0
    foo() -> ok.
"#,
        );
    }

    #[test]
    fn restricted_range_for_unused_type_diagnostic() {
        check_diagnostics(
            r#"
//- erlang_service
    -module(main).

    -type foo() :: ok.
%%        ^^^  warning: L1296: type foo() is unused
"#,
        );

        check_diagnostics(
            r#"
//- erlang_service
    -module(main).

    -type foo(A, B) :: {A, B}.
%%        ^^^  warning: L1296: type foo(_,_) is unused
"#,
        );
    }

    // https://github.com/WhatsApp/erlang-language-platform/issues/24
    #[test]
    fn byte_index_2001_not_a_char_boundary() {
        check_diagnostics(
            r#"
    %%  öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    %% öööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööööö
    -module(main).
    -spec main() -> ok.
    main() -> ok.
"#,
        );
    }

    // https://github.com/WhatsApp/erlang-language-platform/issues/39
    #[test]
    fn can_ignore_parse_transform_error() {
        check_diagnostics(
            r#"
            //- erlang_service
            //- /my_app/src/a_file.erl
              -module(a_file).
              % elp:ignore L0002
              -compile({parse_transform, epipe}).
              foo() -> ok.

            "#,
        );
    }

    #[test]
    fn file_not_found_doc_attribute_warning() {
        check_diagnostics(
            r#"
            //- erlang_service
            //- native
            //- /my_app/src/a_file.erl
              -module(a_file).

              -doc {file,"../../doc/src/info.md"}.
             %%          ^^^^^^^^^^^^^^^^^^^^^^^ warning: E1599: can't find doc file "../../doc/src/info.md"

            "#,
        );
    }

    #[test]
    fn file_not_found_doc_attribute_warning_in_erlang() {
        check_diagnostics(
            r#"
            //- erlang_service
            //- native
            //- /my_app/src/erlang.erl
              -module(erlang).

              -doc {file,"../../doc/src/info.md"}.
             %%          ^^^^^^^^^^^^^^^^^^^^^^^ warning: E1599: can't find doc file "../../doc/src/info.md"
            "#,
        );
    }

    #[test]
    fn erlang_service_include_resolution() {
        check_diagnostics(
            r#"
               //- erlang_service
               //- /src/main.erl
                   -module(main).
                   -export([foo/0]).
                   -include("header.hrl").

                   foo() -> bar().

               //- /src/header.hrl
                   bar() -> ok.
            "#,
        );
    }

    #[test]
    fn erlang_service_nested_include_resolution() {
        check_diagnostics(
            r#"
               //- erlang_service
               //- /src/app_a_include.erl
                   -module(app_a_include).
                   -export([test/0]).
                %%          ^^^^^^ error: L1227: function test/0 undefined

                   -include("first.hrl").
                %% ^^^^^^^^^^^^^^^^^^^^^^ error: L0000: Issue in included file
                %%                      | Related info: 1:13-30 E1516: can't find include file "second_typo.hrl"

                   test() ->
                       ?FIRST_MACRO,
                       ?SECOND_MACRO.
                    %% ^^^^^^^^^^^^^ error: E1507: undefined macro 'SECOND_MACRO'

               //- /src/first.hrl
                   -include("second_typo.hrl").
                %%          ^^^^^^^^^^^^^^^^^ error: E1516: can't find include file "second_typo.hrl"

                   -define(FIRST_MACRO, 1).

               //- /src/second.hrl
                   -define(SECOND_MACRO, "Hello from nested header").
            "#,
        );
    }

    #[test]
    fn erlang_service_relative_error_path_resolution() {
        // A `-file` attribute inside an included file makes the Erlang service
        // report the error at a path relative to the referencing file (as happens
        // for yecc/leex-generated modules, e.g. core_parse referring to
        // core_parse.yrl). The relative path is resolved against the referencing
        // file's directory to attach the related info, rather than panicking.
        check_diagnostics(
            r#"
               //- erlang_service
               //- /src/gen.erl
                   -module(gen).
                   -export([foo/0]).
                   -include("gen.hrl").
                %% ^^^^^^^^^^^^^^^^^^^^ error: L0000: Issue in included file
                %%                     | Related info: 2:38-43 L1227: function bar/0 undefined

               //- /src/gen.hrl
                   -file("gen.yrl", 3).
                   foo() -> bar().

               //- /src/gen.yrl
                   nonterminals foo.
            "#,
        );
    }

    #[test]
    fn erlang_service_include_resolution_doc() {
        check_diagnostics(
            r#"
            //- erlang_service
            //- native
            //- /my_app/src/a_file.erl
              -module(a_file).

              -doc {file,"../doc/info.md"}.

            //- /my_app/doc/info.md
              % Doc stuff included in file

            "#,
        );
    }

    #[test]
    fn erlang_service_file_open_encoding() {
        check_diagnostics(
            // Note: \~ gets replaced by ~ in the fixture parsing
            r#"
               //- erlang_service
               //- /src/main.erl
                   -module(main).
                   -export([foo/0]).

                   foo() ->
                     \~"\"\\µA\"" = \~/"\\µA"/
                     X = 3.
                  %% ^ error: P1711: syntax error before: X
                  %% | Related info: 0:32-37 function foo/0 undefined
            "#,
        );
    }

    #[test]
    fn erlang_service_strict_generators() {
        check_diagnostics(
            r#"
               //- erlang_service
               //- /src/main.erl
                   -module(main).
                   -export([foo/3]).

                   foo(List, Bytes, Map) ->
                       [X || X <:- List, X >= 5],
                       << Byte || <<Byte>> <:= Bytes, Byte >= 5>>,
                       #{KK => VV || KK := VV <:- Map}.
            "#,
        );
    }

    #[test]
    fn test_linter_severity_override() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: None,
                severity: Some(Severity::Error),
                include_tests: None,
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main.erl
            -module(main).
            -export([error/0]).

            -spec error() -> ok.
            error() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ error: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn function_call_severity_preserves_legacy_match_precedence() {
        let provoke = r#"
            -module(main).
            go() -> elp_ci:provoke_diagnostic("boom", error).
        "#;
        let debugging = r#"
            //- /src/main.erl
            -module(main).
            go() -> redbug:stop().
            //- /src/redbug.erl
            -module(redbug).
            -export([stop/0]).
            stop() -> ok.
        "#;
        let cases = [
            (
                provoke,
                DiagnosticCode::ElpCiTestDiagnostic,
                Some(Severity::Warning),
                (Severity::Error, Some(Severity::Error)),
            ),
            (
                debugging,
                DiagnosticCode::DebuggingFunction,
                None,
                (Severity::WeakWarning, Some(Severity::WeakWarning)),
            ),
            (
                debugging,
                DiagnosticCode::DebuggingFunction,
                Some(Severity::Error),
                (Severity::Error, Some(Severity::WeakWarning)),
            ),
        ];
        for (source, code, severity, expected) in cases {
            let (db, fixture) = RootDatabase::with_fixture(source);
            let mut lint_config = LintConfig::default();
            lint_config.linters.insert(
                code.clone(),
                LinterConfig {
                    severity,
                    ..Default::default()
                },
            );
            let config = DiagnosticsConfig::default()
                .configure_diagnostics(&lint_config, &[code.as_code()], &[])
                .unwrap();
            let result = native_diagnostics(
                &db,
                &config,
                &DiagnosticsTrigger::Cli,
                &Vec::new(),
                fixture.file_id(),
            );
            let [diagnostic] = result.normal.as_slice() else {
                panic!(
                    "expected one diagnostic for {code}, got {:?}",
                    result.normal
                );
            };
            assert_eq_expected!(expected, (diagnostic.severity, diagnostic.cli_severity));
        }
    }

    #[test]
    fn test_linter_include_tests_override() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: None,
                severity: None,
                include_tests: Some(true),
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /test/main_SUITE.erl extra:test
            -module(main_SUITE).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    fn no_garbage_collect_config() -> DiagnosticsConfig {
        DiagnosticsConfig::default()
            .configure_diagnostics(
                &LintConfig::default(),
                &["no_garbage_collect".to_string()],
                &[],
            )
            .unwrap()
    }

    #[test]
    fn test_ifdef_test_section_is_test_code() {
        check_diagnostics_with_config(
            no_garbage_collect_config(),
            r#"
            //- /src/main.erl macros:[TEST]
            -module(main).
            -export([prod/0]).

            prod() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>

            -ifdef(TEST).
            -export([test_helper/0]).
            test_helper() ->
                erlang:garbage_collect().
            -endif.
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_ifndef_test_else_branch_is_test_code() {
        check_diagnostics_with_config(
            no_garbage_collect_config(),
            r#"
            //- /src/main.erl macros:[TEST]
            -module(main).
            -export([collect/0]).

            -ifndef(TEST).
            collect() ->
                erlang:garbage_collect().
            -else.
            collect() ->
                erlang:garbage_collect().
            -endif.
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_ifdef_other_macro_is_not_test_code() {
        check_diagnostics_with_config(
            no_garbage_collect_config(),
            r#"
            //- /src/main.erl macros:[TEST,DEBUG]
            -module(main).
            -export([debug/0]).

            -ifdef(DEBUG).
            debug() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            -endif.
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_linter_include_generated_override() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: None,
                severity: None,
                include_tests: None,
                include_generated: Some(true),
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap()
            .set_include_generated(true);
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main_generated.erl extra:generated
            -module(main_generated).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_linter_include_headers_override_enables() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::UnusedMacro,
            LinterConfig {
                is_enabled: None,
                severity: None,
                include_tests: None,
                include_generated: None,
                include_headers: Some(true),
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["unused_macro".to_string()], &[])
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main.hrl
            -define(MEANING_OF_LIFE, 42).
            %%      ^^^^^^^^^^^^^^^ warning: W0002: Unused macro (MEANING_OF_LIFE)
            %%                    | 💡 Delete unused macro (MEANING_OF_LIFE)
            %%                    | 💡 <suppression>
            "#,
        );
    }

    #[test]
    fn test_linter_include_headers_override_disables() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::AvoidTypeDefsInHeader,
            LinterConfig {
                is_enabled: None,
                severity: None,
                include_tests: None,
                include_generated: None,
                include_headers: Some(false),
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(
                &lint_config,
                &["avoid_type_defs_in_header".to_string()],
                &[],
            )
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main.hrl
            -type my_type() :: term().
            "#,
        );
    }

    #[test]
    fn test_linter_experimental_override() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: None,
                severity: None,
                include_tests: None,
                include_generated: None,
                include_headers: None,
                experimental: Some(true),
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap();
        check_diagnostics_with_config(
            config,
            &format!(
                r#"
            //- /src/main.erl
            % @{}
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
                "generated" // Separate string, to avoid to mark this module itself as generated
            ),
        );
    }

    #[test]
    fn test_linter_is_enabled_override() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: Some(false),
                severity: None,
                include_tests: None,
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main.erl
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_diagnostic_ignore_wins_over_filter_and_config_enable() {
        // A code that is disabled in the lint config, force-enabled by
        // `--diagnostic-filter`, and also `--diagnostic-ignore`d must stay
        // suppressed: the ignore keeps it in `disabled`, which `code_reportable`
        // checks before the filter/enabled state. Absence of an annotation on the
        // `garbage_collect()` call asserts W0047 is not reported.
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: Some(false),
                severity: None,
                include_tests: None,
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(
                &lint_config,
                &["no_garbage_collect".to_string()],
                &["no_garbage_collect".to_string()],
            )
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main.erl
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_linter_exclude_apps_override() {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                is_enabled: Some(false),
                severity: None,
                include_tests: None,
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: Some(vec![NamePattern::try_new("my_app").unwrap()]),
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let config = DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap();
        check_diagnostics_with_config(
            config,
            r#"
            //- /src/main.erl app:my_app
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    fn exclude_apps_config(patterns: &[&str]) -> DiagnosticsConfig {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                exclude_apps: Some(
                    patterns
                        .iter()
                        .map(|p| NamePattern::try_new(p).unwrap())
                        .collect(),
                ),
                ..Default::default()
            },
        );
        DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap()
    }

    // A wildcard covers an application and the sibling applications sharing
    // its prefix. Buck gives each Common Test suite its own application, so
    // `my_app` alone would leave `my_app_x_SUITE` reported.
    #[test]
    fn test_linter_exclude_apps_wildcard() {
        check_diagnostics_with_config(
            exclude_apps_config(&["my_app*"]),
            r#"
            //- /src/main.erl app:my_app
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /test/my_app_x_SUITE.erl app:my_app_x_SUITE
            -module(my_app_x_SUITE).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    // Without a wildcard the name still matches exactly and nothing else, so
    // pre-existing configurations keep their meaning.
    #[test]
    fn test_linter_exclude_apps_exact_name_does_not_match_prefix() {
        check_diagnostics_with_config(
            exclude_apps_config(&["my_app"]),
            r#"
            //- /src/main.erl app:my_app
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /test/my_app_x_SUITE.erl app:my_app_x_SUITE
            -module(my_app_x_SUITE).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    // A wildcard that does not cover the application leaves it reported.
    #[test]
    fn test_linter_exclude_apps_non_matching_wildcard() {
        check_diagnostics_with_config(
            exclude_apps_config(&["other_app*"]),
            r#"
            //- /src/main.erl app:my_app
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    fn exclude_modules_config(patterns: &[&str]) -> DiagnosticsConfig {
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::NoGarbageCollect,
            LinterConfig {
                exclude_modules: Some(
                    patterns
                        .iter()
                        .map(|p| NamePattern::try_new(p).unwrap())
                        .collect(),
                ),
                ..Default::default()
            },
        );
        DiagnosticsConfig::default()
            .configure_diagnostics(&lint_config, &["no_garbage_collect".to_string()], &[])
            .unwrap()
    }

    // Only the named module is skipped; another module in the same
    // application is still reported.
    #[test]
    fn test_linter_exclude_modules() {
        check_diagnostics_with_config(
            exclude_modules_config(&["main"]),
            r#"
            //- /src/main.erl app:my_app
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /src/main_helper.erl app:my_app
            -module(main_helper).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_linter_exclude_modules_wildcard() {
        check_diagnostics_with_config(
            exclude_modules_config(&["legacy_*"]),
            r#"
            //- /src/legacy_main.erl app:my_app
            -module(legacy_main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            //- /src/main.erl app:my_app
            -module(main).
            -export([warning/0]).

            warning() ->
                erlang:garbage_collect().
            %%  ^^^^^^^^^^^^^^^^^^^^^^ warning: W0047: Avoid forcing garbage collection.
            %%                       | 💡 <suppression>
            //- /opt/lib/stdlib-3.17/src/erlang.erl otp_app:/opt/lib/stdlib-3.17
            -module(erlang).
            -export([garbage_collect/0]).
            garbage_collect() -> ok.
            "#,
        );
    }

    #[test]
    fn test_exclude_modules_deserialize() {
        let toml = r#"
            [linters.no_garbage_collect]
            exclude_modules = ["legacy_*", "main"]
        "#;
        let config: LintConfig = toml::from_str(toml).unwrap();
        let patterns = config
            .get_exclude_modules_override(&DiagnosticCode::NoGarbageCollect)
            .unwrap();
        let expected_patterns = vec!["legacy_*", "main"];
        assert_eq_expected!(
            expected_patterns,
            patterns.iter().map(|p| p.as_str()).collect::<Vec<_>>()
        );
    }

    #[test]
    fn test_app_pattern_matches() {
        let exact = NamePattern::try_new("my_app").unwrap();
        assert!(exact.matches("my_app"));
        assert!(!exact.matches("my_app_x_SUITE"));
        assert!(!exact.matches("your_app"));

        let prefix = NamePattern::try_new("my_app*").unwrap();
        assert!(prefix.matches("my_app"));
        assert!(prefix.matches("my_app_x_SUITE"));
        assert!(!prefix.matches("your_app"));

        let infix = NamePattern::try_new("*_SUITE").unwrap();
        assert!(infix.matches("my_app_x_SUITE"));
        assert!(!infix.matches("my_app"));
    }

    // `*`, `?`, `[` and `]` are glob metacharacters, so an entry containing one
    // no longer means what the previous exact string comparison meant. The
    // three outcomes differ, and only one of them stops the literal name from
    // matching, so pin each down along with the escape hatch.
    #[test]
    fn test_app_pattern_metacharacter_semantics() {
        // `?` and `*` widen: the literal name still matches, but so do others,
        // which over-excludes rather than under-excludes.
        let question = NamePattern::try_new("my_app?").unwrap();
        assert!(question.matches("my_app?"));
        assert!(question.matches("my_appX"));
        assert!(!question.matches("my_app"));

        let star = NamePattern::try_new("my_app*").unwrap();
        assert!(star.matches("my_app*"));
        assert!(star.matches("my_app_x_SUITE"));

        // A balanced bracket pair is a character class, and is the one case
        // where the literal name stops matching.
        let class = NamePattern::try_new("my_[ab]").unwrap();
        assert!(class.matches("my_a"));
        assert!(class.matches("my_b"));
        assert!(!class.matches("my_[ab]"));

        // An unbalanced bracket is not a valid glob, so it is rejected at parse
        // time instead of being compared as text.
        assert!(NamePattern::try_new("my_app[").is_err());

        // `Pattern::escape` turns any literal name back into a pattern matching
        // exactly it. The spelling is asserted because it is what the
        // `.elp_lint.toml` documentation tells users to write by hand.
        let expected_escaped = "my_[[]ab[]]";
        assert_eq_expected!(expected_escaped, Pattern::escape("my_[ab]"));
        let escaped = NamePattern::try_new(expected_escaped).unwrap();
        assert!(escaped.matches("my_[ab]"));
        assert!(!escaped.matches("my_a"));
    }

    #[test]
    fn test_app_pattern_deserialize_reports_invalid_glob() {
        let toml = r#"
            [linters.no_garbage_collect]
            exclude_apps = ["my_app[", "other_app"]
        "#;
        let err = toml::from_str::<LintConfig>(toml).unwrap_err();
        assert!(
            err.to_string().contains("Invalid name pattern 'my_app['"),
            "unexpected error: {err}"
        );
    }

    #[test]
    fn test_app_pattern_round_trips_through_serde() {
        let toml = r#"
            [linters.no_garbage_collect]
            exclude_apps = ["my_app*", "other_app"]
        "#;
        let config: LintConfig = toml::from_str(toml).unwrap();
        let patterns = config
            .get_exclude_apps_override(&DiagnosticCode::NoGarbageCollect)
            .unwrap();
        let expected_patterns = vec!["my_app*", "other_app"];
        assert_eq_expected!(
            expected_patterns,
            patterns.iter().map(|p| p.as_str()).collect::<Vec<_>>()
        );
        assert!(toml::to_string(&config).unwrap().contains("my_app*"));
    }

    #[test]
    fn no_unused_macro_in_macro_rhs_for_function_name() {
        let config = DiagnosticsConfig::default()
            .set_experimental(true)
            .disable(DiagnosticCode::UnspecificInclude)
            .disable(DiagnosticCode::BinaryStringToSigil);
        check_diagnostics_with_config(
            config,
            r#"
            //- /my_app/src/a_file.erl
              -module(a_file).
              -define(A_MACRO, ?FUNCTION_NAME).
              foo() -> ?A_MACRO.

            "#,
        );
    }

    #[test]
    fn test_lint_config_merge() {
        let code1 = DiagnosticCode::from("W0001");
        let code2 = DiagnosticCode::from("W0002");

        let mut config1 = LintConfig {
            ..Default::default()
        };
        config1.erlang_service.warnings_as_errors = false;

        config1
            .ad_hoc_lints
            .lints
            .push(Lint::ReplaceCall(ReplaceCall {
                matcher: FunctionMatch::mf("mod1", "func1"),
                action: ReplaceCallAction::Replace(Replacement::UseOk),
            }));

        config1.linters.insert(
            code1.clone(),
            LinterConfig {
                is_enabled: Some(true),
                severity: Some(Severity::Error),
                include_tests: None,
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: Some(LinterTraitConfig::FunctionCallLinterConfig(
                    FunctionCallLinterConfig {
                        include: Some(vec![FunctionMatch::mf("mod_a", "func_a")]),
                        exclude: None,
                    },
                )),
            },
        );

        let mut config2 = LintConfig {
            ..Default::default()
        };
        config2.erlang_service.warnings_as_errors = true;

        config2
            .ad_hoc_lints
            .lints
            .push(Lint::ReplaceCall(ReplaceCall {
                matcher: FunctionMatch::mf("mod2", "func2"),
                action: ReplaceCallAction::Replace(Replacement::UseOk),
            }));

        config2.linters.insert(
            code1.clone(),
            LinterConfig {
                is_enabled: Some(false),
                severity: Some(Severity::Warning),
                include_tests: Some(true),
                include_generated: None,
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: Some(LinterTraitConfig::FunctionCallLinterConfig(
                    FunctionCallLinterConfig {
                        include: Some(vec![FunctionMatch::mf("mod_b", "func_b")]),
                        exclude: Some(vec![FunctionMatch::mf("mod_c", "func_c")]),
                    },
                )),
            },
        );

        config2.linters.insert(
            code2.clone(),
            LinterConfig {
                is_enabled: Some(true),
                severity: None,
                include_tests: None,
                include_generated: Some(true),
                include_headers: None,
                experimental: None,
                exclude_apps: None,
                exclude_modules: None,
                runs_on_save_only: None,
                config: None,
            },
        );

        let merged = config1.merge(config2);

        assert!(merged.erlang_service.warnings_as_errors);

        assert_eq!(merged.ad_hoc_lints.lints.len(), 2);

        assert_eq!(merged.linters.len(), 2);
        let linter_config1 = merged.linters.get(&code1).unwrap();
        assert_eq!(linter_config1.is_enabled, Some(false));
        assert_eq!(linter_config1.severity, Some(Severity::Warning));
        assert_eq!(linter_config1.include_tests, Some(true));

        if let Some(LinterTraitConfig::FunctionCallLinterConfig(function_config)) =
            &linter_config1.config
        {
            assert_eq!(function_config.include.as_ref().unwrap().len(), 2);
            assert!(
                function_config
                    .include
                    .as_ref()
                    .unwrap()
                    .contains(&FunctionMatch::mf("mod_a", "func_a"))
            );
            assert!(
                function_config
                    .include
                    .as_ref()
                    .unwrap()
                    .contains(&FunctionMatch::mf("mod_b", "func_b"))
            );
            assert_eq!(function_config.exclude.as_ref().unwrap().len(), 1);
            assert!(
                function_config
                    .exclude
                    .as_ref()
                    .unwrap()
                    .contains(&FunctionMatch::mf("mod_c", "func_c"))
            );
        } else {
            panic!("Expected FunctionCallLinterConfig");
        }

        let linter_config2 = merged.linters.get(&code2).unwrap();
        assert_eq!(linter_config2.is_enabled, Some(true));
        assert_eq!(linter_config2.include_generated, Some(true));
    }

    #[test]
    fn test_hir_unresolved_macro_can_be_disabled() {
        // Test that HIR diagnostics (W0057) can be disabled via LintConfig
        let mut lint_config = LintConfig::default();
        lint_config.linters.insert(
            DiagnosticCode::HirUnresolvedMacro,
            LinterConfig {
                is_enabled: Some(false),
                ..Default::default()
            },
        );
        let config = DiagnosticsConfig {
            lint_config: Some(lint_config),
            ..Default::default()
        };

        // With W0057 disabled, the unresolved macro should not generate a diagnostic
        check_diagnostics_with_config(
            config,
            r#"
-module(main).
foo() -> ?UNDEFINED_MACRO.
"#,
        );
    }

    #[test]
    fn test_partially_generated_files_lint_manual_sections_only() {
        // Test that partially-generated files only emit diagnostics for manual sections
        // We use the expression_can_be_simplified diagnostic (W0019) as our test case
        let config = DiagnosticsConfig::default()
            .set_experimental(true)
            .disable(DiagnosticCode::UndefinedFunction);
        check_diagnostics_with_config(
            config,
            &format!(
                r#"
            //- /src/partial.erl
            % This file is partially generated
            % @{}
            -module(partial).

            %% Generated section - no diagnostics should be reported
            generated_fun() ->
                0 + 42.

            % BEGIN MANUAL SECTION handlers

            %% Manual section - diagnostics SHOULD be reported
            manual_fun() ->
                0 + 123.
             %% ^^^^^^^ warning: W0019: Can be simplified to `123`.
             %%        | 💡 Replace by `123`
             %%        | 💡 <suppression>

            % END MANUAL SECTION

            %% Back to generated - no diagnostics
            another_generated_fun() ->
                0 + 456.
            "#,
                "partially-generated"
            ),
        );
    }

    #[test]
    fn test_partially_generated_files_with_include_generated() {
        // Test that when include_generated is true, ALL diagnostics are reported
        // (not just those in manual sections), but only manual section diagnostics
        // have fixes (indicated by 💡)
        let config = DiagnosticsConfig::default()
            .set_experimental(true)
            .set_include_generated(true)
            .disable(DiagnosticCode::UndefinedFunction);
        check_diagnostics_with_config(
            config,
            &format!(
                r#"
            //- /src/partial.erl
            % This file is partially generated
            % @{}
            -module(partial).

            %% Generated section - diagnostics reported but WITHOUT fixes (no 💡)
            generated_fun() ->
                0 + 42.
             %% ^^^^^^ warning: W0019: Can be simplified to `42`.

            % BEGIN MANUAL SECTION handlers

            %% Manual section - diagnostics reported WITH fixes (💡)
            manual_fun() ->
                0 + 123.
             %% ^^^^^^^ warning: W0019: Can be simplified to `123`.
             %%        | 💡 Replace by `123`
             %%        | 💡 <suppression>

            % END MANUAL SECTION

            %% Back to generated - diagnostics reported but WITHOUT fixes (no 💡)
            another_generated_fun() ->
                0 + 456.
             %% ^^^^^^^ warning: W0019: Can be simplified to `456`.
            "#,
                "partially-generated"
            ),
        );
    }

    #[test]
    fn test_partially_generated_file_no_manual_sections() {
        // Test that partially-generated files with no manual sections emit no diagnostics
        let config = DiagnosticsConfig::default()
            .set_experimental(true)
            .disable(DiagnosticCode::UndefinedFunction);
        check_diagnostics_with_config(
            config,
            &format!(
                r#"
            //- /src/partial_no_sections.erl
            % @{}
            -module(partial_no_sections).

            %% No manual sections, so no diagnostics should be reported
            some_fun() ->
                0 + 42.
            "#,
                "partially-generated"
            ),
        );
    }

    #[test]
    fn test_fully_generated_file_no_diagnostics() {
        // Test that fully generated files emit no diagnostics (existing behavior)
        let config = DiagnosticsConfig::default()
            .set_experimental(true)
            .disable(DiagnosticCode::UndefinedFunction);
        check_diagnostics_with_config(
            config,
            &format!(
                r#"
            //- /src/generated.erl
            % @{}
            -module(generated).

            %% Fully generated - no diagnostics
            some_fun() ->
                0 + 42.
            "#,
                "generated"
            ),
        );
    }

    #[test]
    fn test_partially_generated_unmatched_begin_section() {
        // Test that when BEGIN MANUAL SECTION has no matching END,
        // the rest of the file is considered generated (no diagnostics)
        let config = DiagnosticsConfig::default()
            .set_experimental(true)
            .disable(DiagnosticCode::UndefinedFunction);
        check_diagnostics_with_config(
            config,
            &format!(
                r#"
            //- /src/partial_unmatched.erl
            % @{}
            -module(partial_unmatched).

            %% Generated section
            generated_fun() ->
                0 + 42.

            % BEGIN MANUAL SECTION handlers
            %% No END marker - rest of file should be considered generated
            unmatched_section_fun() ->
                0 + 123.
            "#,
                "partially-generated"
            ),
        );
    }

    #[test]
    fn test_is_partially_generated_detection() {
        // Test the generated_status detection for partially-generated files
        use elp_ide_db::RootDatabase;
        use elp_ide_db::elp_base_db::GeneratedStatus;
        use elp_ide_db::elp_base_db::fixture::WithFixture;

        let (db, fixture) = RootDatabase::with_fixture(&format!(
            r#"
            //- /src/partial.erl
            % @{}
            -module(partial).
            foo() -> ok.
            "#,
            "partially-generated"
        ));

        for file_id in &fixture.files {
            assert_eq!(
                db.generated_status(*file_id),
                GeneratedStatus::PartiallyGenerated,
                "File should be detected as partially-generated"
            );
        }
    }

    #[test]
    fn test_manual_section_ranges_parsing() {
        // Test manual section ranges are correctly parsed
        use elp_ide_db::RootDatabase;
        use elp_ide_db::elp_base_db::fixture::WithFixture;

        let (db, fixture) = RootDatabase::with_fixture(&format!(
            r#"
            //- /src/partial.erl
            % @{}
            -module(partial).
            % BEGIN MANUAL SECTION first
            manual_code_1() -> ok.
            % END MANUAL SECTION
            generated_code() -> ok.
            % BEGIN MANUAL SECTION second
            manual_code_2() -> ok.
            % END MANUAL SECTION
            "#,
            "partially-generated"
        ));

        for file_id in &fixture.files {
            let ranges = db.manual_section_ranges(*file_id);
            assert_eq!(
                ranges.len(),
                2,
                "Should have 2 manual sections, got {:?}",
                ranges
            );
        }
    }

    #[test]
    fn test_generated_takes_precedence_over_partially_generated() {
        // Test that when a file contains both `generated` and `partially-generated` tags,
        // it should be recognized as Generated (not PartiallyGenerated)
        use elp_ide_db::RootDatabase;
        use elp_ide_db::elp_base_db::GeneratedStatus;
        use elp_ide_db::elp_base_db::fixture::WithFixture;

        let (db, fixture) = RootDatabase::with_fixture(&format!(
            r#"
            //- /src/both_markers.erl
            % @{}
            % @{}
            -module(both_markers).
            foo() -> ok.
            "#,
            "generated", "partially-generated"
        ));

        for file_id in &fixture.files {
            assert_eq!(
                db.generated_status(*file_id),
                GeneratedStatus::Generated,
                "File with both markers should be detected as Generated"
            );
        }
    }

    #[test]
    fn should_run_skips_disabled_linter() {
        let config = DiagnosticsConfig {
            experimental: true,
            disabled: FxHashSet::from_iter([DiagnosticCode::TrivialMatch]),
            ..DiagnosticsConfig::default()
        };
        assert!(
            !should_run(
                &trivial_match::LINTER,
                &config,
                &DiagnosticsTrigger::Cli,
                &None,
                &None,
                false,
                false,
                false,
            ),
            "disabled linter should be skipped before running"
        );
    }

    #[test]
    fn top_level_macro_multi_clause_function_with_nested_macro() {
        check_diagnostics(
            r#"
-module(main).
-export([p/1]).
-define(LIST, [y]).
-define(P, p(a) -> ok; p(?LIST) -> ok).
?P.
"#,
        );
    }
}
