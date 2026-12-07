/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Canonical ordinary-macro expansion over the written-input and context stages.
//! This is a token stream, not a semantic body or a successful parser outcome.

use std::collections::VecDeque;

use elp_base_db::FileRange;
#[cfg(test)]
use elp_base_db::SourceDatabase;
use hir::BuiltInMacro;
use hir::FormId;
use hir::InFile;
use hir::known;
use hir::preprocessor::is_source_predefined;
use hir::preprocessor::parse_expanded_condition;
use salsa::Database as _;

use super::*;
use crate::Database;
use crate::source::SourceRangePurpose;

/// Expansion failure never publishes a partial successful stream.
#[derive(Clone, Debug, PartialEq, Error)]
pub enum ExpansionError {
    #[error(transparent)]
    Context(#[from] MacroContextError),
    #[error(transparent)]
    Directive(MacroContextError),
    #[error("the physical form ordinal is unavailable")]
    InvalidForm,
    #[error("source file {0:?} is unavailable")]
    MissingSource(FileId),
    #[error("a macro definition is not an expanded form")]
    MacroDefinition,
    #[error("undefined macro '{name}'")]
    UndefinedMacro { name: Name, location: FileRange },
    #[error("malformed macro argument list")]
    MalformedCall,
    #[error("circular expansion of macro {name}")]
    CircularExpansion { name: Name },
    #[error("the macro expansion exceeded its work budget")]
    ExpansionLimit,
    #[error("the macro expansion nesting limit was reached")]
    ExpansionDepthLimit,
    #[error("builtin {name} requires its contextual expansion capability")]
    UnsupportedBuiltin { name: Name },
    #[error("function builtin requires a complete expanded first function head")]
    UnavailableFunctionContext,
    #[error("configured macro value must be an atom or an integer representable as i128")]
    UnsupportedConfiguredValue,
    #[error("stringification expansion is not available")]
    UnsupportedStringification,
    #[error("the handle belongs to a different expanded stream")]
    ForeignExpansion,
    #[error("the expanded token stream is not complete valid syntax")]
    ExpandedSyntax,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct PhysicalSource {
    form: InFile<FormId<ast::Form>>,
    range: TextRange,
}

/// The contextual builtin that generated an occurrence.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum BuiltInMacroKind {
    /// A builtin the Erlang preprocessor always defines.
    Fixed(BuiltInMacro),
    /// The predefined `BEAM` flag.
    MachineFlag,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct ExpansionIndex(usize);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Origin {
    Direct,
    Definition(ExpansionIndex),
    Argument {
        expansion: ExpansionIndex,
        argument: usize,
    },
    Stringified {
        expansion: ExpansionIndex,
        argument: usize,
        segments: Arc<[PhysicalSource]>,
    },
    Flag(ExpansionIndex),
    Configured(ExpansionIndex),
    BuiltIn {
        expansion: ExpansionIndex,
        kind: BuiltInMacroKind,
    },
    Separator,
}

impl Origin {
    fn expansion(&self) -> Option<ExpansionIndex> {
        match self {
            Self::Definition(expansion)
            | Self::Flag(expansion)
            | Self::Configured(expansion)
            | Self::BuiltIn { expansion, .. }
            | Self::Stringified { expansion, .. }
            | Self::Argument { expansion, .. } => Some(*expansion),
            Self::Direct | Self::Separator => None,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct MembershipId(u32);

#[derive(Clone, Debug, PartialEq, Eq)]
struct TokenData {
    kind: SyntaxKind,
    text: SmolStr,
    source: Option<PhysicalSource>,
    origin: Origin,
    recursion_parent: Option<ExpansionIndex>,
    membership: MembershipId,
}

impl TokenData {
    fn sources(&self) -> &[PhysicalSource] {
        match &self.origin {
            Origin::Stringified { segments, .. } => segments,
            _ => self.source.as_slice(),
        }
    }
}

impl MacroTokenLike for TokenData {
    fn kind(&self) -> SyntaxKind {
        self.kind
    }
    fn text(&self) -> &str {
        &self.text
    }
}

#[derive(Debug, PartialEq, Eq)]
struct Expansion {
    key: MacroName,
    source: PhysicalSource,
    arguments: Vec<Option<PhysicalSource>>,
    parent: Option<ExpansionIndex>,
    recursion_parent: Option<ExpansionIndex>,
}

#[derive(Debug, PartialEq)]
struct ExpansionProvenance {
    expansions: Vec<Expansion>,
    memberships: Vec<Arc<[(ExpansionIndex, usize)]>>,
}

#[derive(Debug, PartialEq)]
struct ExpansionData {
    tokens: Vec<TokenData>,
    provenance: ExpansionProvenance,
}

impl ExpansionProvenance {
    fn display_source(&self, mut index: ExpansionIndex) -> PhysicalSource {
        while let Some(parent) = self.expansions[index.0].parent {
            index = parent;
        }
        self.expansions[index.0].source
    }
}

/// One all-or-nothing token expansion borrowed from the database.
#[derive(Clone, Debug)]
pub struct ExpandedForm<'db> {
    db: &'db Database,
    form: InFile<FormId<ast::Form>>,
    data: &'db ExpansionData,
}

/// An emitted occurrence, borrowed from exactly one expanded form.
#[derive(Clone, Copy, Debug)]
pub struct ExpandedTokenId<'form> {
    owner: &'form ExpansionData,
    token: &'form TokenData,
}

/// A macro operation's identity is local to its immutable expanded stream.
#[derive(Clone, Copy, Debug)]
pub struct ExpansionId<'form> {
    owner: &'form ExpansionProvenance,
    index: ExpansionIndex,
}

/// Physical correspondence and the operation that produced an occurrence differ.
#[derive(Clone, Copy, Debug)]
pub enum ExpandedTokenOrigin<'form> {
    Direct,
    Definition {
        expansion: ExpansionId<'form>,
    },
    Argument {
        expansion: ExpansionId<'form>,
        argument: usize,
    },
    Stringified {
        expansion: ExpansionId<'form>,
        argument: usize,
    },
    ConfiguredFlag {
        expansion: ExpansionId<'form>,
    },
    ConfiguredValue {
        expansion: ExpansionId<'form>,
    },
    BuiltIn {
        expansion: ExpansionId<'form>,
        kind: BuiltInMacroKind,
    },
    GeneratedSeparator,
}

impl<'form> ExpandedTokenId<'form> {
    pub fn kind(self) -> SyntaxKind {
        self.token.kind
    }
    pub fn text(self) -> &'form str {
        &self.token.text
    }
    /// Complete logical argument memberships, independent of immediate origin.
    pub fn argument_origins(self) -> impl Iterator<Item = (ExpansionId<'form>, usize)> {
        self.owner.provenance.memberships[self.token.membership.0 as usize]
            .iter()
            .map(|&(index, argument)| {
                (
                    ExpansionId {
                        owner: &self.owner.provenance,
                        index,
                    },
                    argument,
                )
            })
    }

    pub fn origin(self) -> ExpandedTokenOrigin<'form> {
        let expansion = |index| ExpansionId {
            owner: &self.owner.provenance,
            index,
        };
        match self.token.origin {
            Origin::Direct => ExpandedTokenOrigin::Direct,
            Origin::Definition(index) => ExpandedTokenOrigin::Definition {
                expansion: expansion(index),
            },
            Origin::Argument {
                expansion: index,
                argument,
            } => ExpandedTokenOrigin::Argument {
                expansion: expansion(index),
                argument,
            },
            Origin::Stringified {
                expansion: index,
                argument,
                ..
            } => ExpandedTokenOrigin::Stringified {
                expansion: expansion(index),
                argument,
            },
            Origin::Flag(index) => ExpandedTokenOrigin::ConfiguredFlag {
                expansion: expansion(index),
            },
            Origin::Configured(index) => ExpandedTokenOrigin::ConfiguredValue {
                expansion: expansion(index),
            },
            Origin::BuiltIn {
                expansion: index,
                kind,
            } => ExpandedTokenOrigin::BuiltIn {
                expansion: expansion(index),
                kind,
            },
            Origin::Separator => ExpandedTokenOrigin::GeneratedSeparator,
        }
    }
}

impl<'form> ExpansionId<'form> {
    pub fn name(self) -> &'form str {
        self.owner.expansions[self.index.0].key.name().as_str()
    }
    pub fn arity(self) -> Option<u32> {
        self.owner.expansions[self.index.0].key.arity()
    }
    pub fn parent(self) -> Option<Self> {
        self.owner.expansions[self.index.0]
            .parent
            .map(|index| Self {
                owner: self.owner,
                index,
            })
    }
}

impl ExpandedForm<'_> {
    pub fn tokens(&self) -> impl Iterator<Item = ExpandedTokenId<'_>> {
        self.data.tokens.iter().map(|token| ExpandedTokenId {
            owner: self.data,
            token,
        })
    }

    pub fn expansions(&self) -> impl Iterator<Item = ExpansionId<'_>> {
        (0..self.data.provenance.expansions.len()).map(|index| ExpansionId {
            owner: &self.data.provenance,
            index: ExpansionIndex(index),
        })
    }

    pub fn text(&self) -> String {
        self.data.tokens.iter().map(TokenData::text).collect()
    }

    /// Map occurrences through the database that produced this expansion.
    pub fn projection(&self) -> ExpandedProjection<'_> {
        self.db.unwind_if_revision_cancelled();
        ExpandedProjection { form: self }
    }
}

fn physical_range(
    db: &dyn DefDatabase,
    source: PhysicalSource,
) -> Result<FileRange, ExpansionError> {
    let physical = crate::file_form_list_with_source(db, source.form.file_id)
        .1
        .range(source.form.value)
        .ok_or(ExpansionError::InvalidForm)?;
    if source.range.end() > physical.len() {
        return Err(ExpansionError::InvalidForm);
    }
    Ok(FileRange {
        file_id: source.form.file_id,
        range: TextRange::new(
            physical.start() + source.range.start(),
            physical.start() + source.range.end(),
        ),
    })
}

/// Source observations within the expansion's database borrow.
pub struct ExpandedProjection<'form> {
    form: &'form ExpandedForm<'form>,
}

impl ExpandedProjection<'_> {
    fn physical(&self, source: PhysicalSource) -> Result<FileRange, ExpansionError> {
        physical_range(self.form.db, source)
    }

    fn display_source(&self, index: ExpansionIndex) -> PhysicalSource {
        self.form.data.provenance.display_source(index)
    }

    pub fn expansion_range(&self, id: ExpansionId<'_>) -> Result<FileRange, ExpansionError> {
        if !std::ptr::eq(&self.form.data.provenance, id.owner) {
            return Err(ExpansionError::ForeignExpansion);
        }
        self.physical(self.display_source(id.index))
    }

    /// Inspect a definition/argument source without conflating it with substitution.
    pub fn physical_token_source(
        &self,
        id: ExpandedTokenId<'_>,
    ) -> Result<Option<FileRange>, ExpansionError> {
        if !std::ptr::eq(self.form.data, id.owner) {
            return Err(ExpansionError::ForeignExpansion);
        }
        id.token
            .source
            .map(|source| self.physical(source))
            .transpose()
    }

    /// Inspect all contributing physical segments, including generated strings.
    /// These observations do not imply exact or substitutable output text.
    pub fn physical_token_sources(
        &self,
        id: ExpandedTokenId<'_>,
    ) -> Result<Vec<FileRange>, ExpansionError> {
        if !std::ptr::eq(self.form.data, id.owner) {
            return Err(ExpansionError::ForeignExpansion);
        }
        id.token
            .sources()
            .iter()
            .map(|source| self.physical(*source))
            .collect()
    }

    pub fn token_range(
        &self,
        id: ExpandedTokenId<'_>,
        purpose: SourceRangePurpose,
    ) -> Result<Option<FileRange>, ExpansionError> {
        if !std::ptr::eq(self.form.data, id.owner) {
            return Err(ExpansionError::ForeignExpansion);
        }
        let exact = id.token.source.filter(|source| {
            source.form == self.form.form
                && matches!(id.token.origin, Origin::Direct | Origin::Argument { .. })
        });
        match purpose {
            SourceRangePurpose::Display => {
                if let Some(source) = exact {
                    return self.physical(source).map(Some);
                }
                id.token
                    .origin
                    .expansion()
                    .map(|index| self.physical(self.display_source(index)))
                    .transpose()
            }
            SourceRangePurpose::Exact => exact.map(|source| self.physical(source)).transpose(),
            SourceRangePurpose::Substitutable => {
                let unique = exact.filter(|source| {
                    self.form
                        .data
                        .tokens
                        .iter()
                        .filter(|token| token.source == Some(*source))
                        .count()
                        == 1
                });
                unique.map(|source| self.physical(source)).transpose()
            }
        }
    }
}

pub(super) fn root_expanded_form_tree(
    db: &dyn DefDatabase,
    file_id: FileId,
    form_id: FormId<ast::Form>,
) -> Result<ast::SourceFile, ExpansionError> {
    Ok(parsed::parse_expanded_form(db, file_id, form_id)?.tree())
}

/// Macro expansion for a shared physical form in the current database borrow.
pub trait FormExpansion {
    fn expanded_form<'db>(&self, db: &'db Database) -> Result<ExpandedForm<'db>, ExpansionError>;

    /// Parse directly without retaining an independently requested token view.
    fn parsed_expanded_form<'db>(
        &self,
        db: &'db Database,
    ) -> Result<ParsedExpandedForm<'db>, ExpansionError>;
}

impl FormExpansion for InFile<FormId<ast::Form>> {
    fn parsed_expanded_form<'db>(
        &self,
        db: &'db Database,
    ) -> Result<ParsedExpandedForm<'db>, ExpansionError> {
        let data = parsed::parse_expanded_form(db, self.file_id, self.value)?;
        Ok(ParsedExpandedForm {
            form: *self,
            db,
            data,
        })
    }

    fn expanded_form<'db>(&self, db: &'db Database) -> Result<ExpandedForm<'db>, ExpansionError> {
        let data = form_expansion(db, self.file_id, self.value)
            .as_ref()
            .map_err(Clone::clone)?;
        Ok(ExpandedForm {
            form: *self,
            db,
            data,
        })
    }
}

#[salsa::tracked]
fn form_expansion(
    db: &dyn DefDatabase,
    file_id: FileId,
    form_id: FormId<ast::Form>,
) -> Result<ExpansionData, ExpansionError> {
    expand_form(db, file_id, form_id)
}

fn expand_form(
    db: &dyn DefDatabase,
    file_id: FileId,
    form_id: FormId<ast::Form>,
) -> Result<ExpansionData, ExpansionError> {
    if !db.file(file_id).exists(db) {
        return Err(ExpansionError::MissingSource(file_id));
    }
    let parse = db.parse(file_id);
    let (_, form_id_map) = crate::file_form_list_with_source(db, file_id);
    if form_id_map.range(form_id).is_none() {
        file_macro_contexts(db, file_id)?;
        return Err(ExpansionError::InvalidForm);
    }
    let form = form_id.get(&parse.tree());
    let in_file = InFile::new(file_id, form_id);
    let requires_definitions = form.syntax().descendants_with_tokens().any(|element| {
        element
            .into_token()
            .is_some_and(|token| token.kind() == SyntaxKind::ANON_QMARK)
    });
    let context = if requires_definitions {
        file_macro_contexts(db, file_id)?
    } else {
        file_macro_availability_interned(db, InternedFileId::new(db, file_id))?
    };
    if let Some(error) = context.directive_error(form_id) {
        return Err(ExpansionError::Directive((*error).into()));
    }
    let definitions = context
        .before_form(form_id)
        .ok_or(ExpansionError::InvalidForm)??;
    if context.form_id_map.kind(form_id) == Some(SyntaxKind::PP_DEFINE) {
        return Err(ExpansionError::MacroDefinition);
    }
    if !requires_definitions {
        let start = form.syntax().text_range().start();
        let tokens = form
            .syntax()
            .descendants_with_tokens()
            .filter_map(|element| element.into_token())
            .map(|token| TokenData {
                kind: token.kind(),
                text: SmolStr::new(token.text()),
                source: Some(PhysicalSource {
                    form: in_file,
                    range: relative(token.text_range(), start),
                }),
                origin: Origin::Direct,
                recursion_parent: None,
                membership: MembershipId::default(),
            })
            .collect();
        return Ok(ExpansionData {
            tokens: separate_tokens(tokens),
            provenance: ExpansionProvenance {
                expansions: Vec::new(),
                memberships: vec![Arc::from([])],
            },
        });
    }
    let input = form_macro_input(db, file_id, form_id).ok_or(ExpansionError::InvalidForm)?;
    let mut engine = Engine::new(db, (&definitions).into(), &input, in_file);
    let tokens = engine.expand_form()?;
    let expansions = engine.expansions;
    let memberships = engine.memberships;
    Ok(ExpansionData {
        tokens,
        provenance: ExpansionProvenance {
            expansions,
            memberships,
        },
    })
}

fn definition_input(
    db: &dyn RootQueryDb,
    definition: InFile<DefineId>,
) -> Result<(InFile<FormId<ast::Form>>, Arc<MacroInputData>), ExpansionError> {
    if !db.file(definition.file_id).exists(db) {
        return Err(ExpansionError::MissingSource(definition.file_id));
    }
    let (form_list, form_id_map) = crate::file_form_list_with_source(db, definition.file_id);
    let idx = form_list
        .find_define_form(&definition.value)
        .ok_or(ExpansionError::InvalidForm)?;
    let Form::PPDirective(PPDirective::Define(id)) = form_list.get(idx) else {
        return Err(ExpansionError::InvalidForm);
    };
    if *id != definition.value {
        return Err(ExpansionError::InvalidForm);
    }
    let form = form_list[*id].form_id.upcast();
    if form_id_map.lowered_form(form) != Some(idx) {
        return Err(ExpansionError::InvalidForm);
    }
    let input =
        form_macro_input(db, definition.file_id, form).ok_or(ExpansionError::InvalidForm)?;
    if input.definition.as_ref().map(|input| input.define) != Some(definition.value) {
        return Err(MacroContextError::InvalidDirective.into());
    }
    Ok((definition.with_value(form), input))
}

/// Expand just the condition's tokens over the bindings already accumulated by
/// the preprocessor. The enclosing form supplies physical call-site identity.
pub(super) fn expand_condition(
    db: &dyn DefDatabase,
    form: InFile<FormId<ast::Form>>,
    expr: &ast::Expr,
    state: &PreprocessorState,
    value_source: FileId,
) -> Result<ast::Expr, ExpansionError> {
    if !expr.syntax().descendants_with_tokens().any(|element| {
        element
            .into_token()
            .is_some_and(|token| token.kind() == SyntaxKind::ANON_QMARK)
    }) {
        return Ok(expr.clone());
    }
    let input =
        form_macro_input(db, form.file_id, form.value).ok_or(ExpansionError::InvalidForm)?;
    let (.., map) = crate::file_form_list_with_source(db, form.file_id);
    let start = map
        .range(form.value)
        .ok_or(ExpansionError::InvalidForm)?
        .start();
    let range = relative(expr.syntax().text_range(), start);
    let first = input
        .tokens
        .partition_point(|token| token.range.end() <= range.start());
    let last = input
        .tokens
        .partition_point(|token| token.range.start() < range.end());

    let values = initial_macro_values(db, InternedFileId::new(db, value_source))?;
    let overrides = state.predefined_overrides();
    let hidden_written = [
        overrides.file.is_some().then_some(*known::FILE),
        overrides.module.map(|_| *known::MODULE),
        overrides.module_string.map(|_| *known::MODULE_STRING),
    ]
    .into_iter()
    .flatten()
    .collect();
    let scope = DefinitionScope {
        written: state.define_attr_macros(),
        values: &values,
        hidden_written: &hidden_written,
        conditional: Some(state),
    };
    let mut engine = Engine::new(db, scope, &input, form);
    let tokens = engine.expand(engine.direct_tokens(&input.tokens[first..last]), false)?;
    if tokens
        .iter()
        .any(|token| token.kind == SyntaxKind::ANON_QMARK)
    {
        return Err(ExpansionError::UnavailableFunctionContext);
    }
    let tokens = separate_tokens(tokens);
    let text: String = tokens.iter().map(TokenData::text).collect();
    parse_expanded_condition(&text).ok_or(ExpansionError::ExpandedSyntax)
}

// Estimate token handling, text growth, and provenance in a single per-form budget.
const MAX_EXPANSION_WORK: usize = 16 * 1024 * 1024;
const TOKEN_WORK: usize = 32;
// Normalizing and escaping a token can make its spelling longer.
const STRINGIFICATION_TEXT_WORK: usize = 4;
const MAX_EXPANSION_DEPTH: usize = 128;

struct Engine<'input> {
    db: &'input dyn DefDatabase,
    definitions: DefinitionScope<'input>,
    input: &'input MacroInputData,
    root: InFile<FormId<ast::Form>>,
    selected_inputs: FxHashMap<InFile<FormId<ast::Form>>, Arc<MacroInputData>>,
    expansions: Vec<Expansion>,
    remaining_work: usize,
    memberships: Vec<Arc<[(ExpansionIndex, usize)]>>,
    membership_ids: FxHashMap<Arc<[(ExpansionIndex, usize)]>, MembershipId>,
}

impl<'input> Engine<'input> {
    fn new(
        db: &'input dyn DefDatabase,
        definitions: DefinitionScope<'input>,
        input: &'input MacroInputData,
        root: InFile<FormId<ast::Form>>,
    ) -> Self {
        Self {
            db,
            definitions,
            input,
            root,
            selected_inputs: FxHashMap::default(),
            expansions: Vec::new(),
            remaining_work: MAX_EXPANSION_WORK,
            memberships: vec![Arc::from([])],
            membership_ids: FxHashMap::default(),
        }
    }

    fn direct_tokens(&self, tokens: &[MacroToken]) -> Vec<TokenData> {
        tokens
            .iter()
            .map(|token| TokenData {
                kind: token.kind,
                text: token.text.clone(),
                source: Some(PhysicalSource {
                    form: self.root,
                    range: token.range,
                }),
                origin: Origin::Direct,
                recursion_parent: None,
                membership: MembershipId::default(),
            })
            .collect()
    }

    fn extend_membership(
        &mut self,
        id: MembershipId,
        bindings: &[(ExpansionIndex, usize)],
    ) -> Result<MembershipId, ExpansionError> {
        if bindings.is_empty() {
            return Ok(id);
        }
        let previous = self.memberships[id.0 as usize].clone();
        let len = previous.len().saturating_add(bindings.len());
        self.charge_membership_work(len)?;
        let mut members = Vec::with_capacity(len);
        members.extend_from_slice(&previous);
        members.extend_from_slice(bindings);
        Ok(self.intern_membership(members))
    }

    fn intern_membership(&mut self, mut members: Vec<(ExpansionIndex, usize)>) -> MembershipId {
        members.sort_unstable();
        members.dedup();
        if let Some(id) = self.membership_ids.get(members.as_slice()) {
            return *id;
        }
        let id = MembershipId(
            u32::try_from(self.memberships.len()).expect("argument membership indices fit in u32"),
        );
        let members: Arc<[(ExpansionIndex, usize)]> = members.into();
        self.memberships.push(members.clone());
        self.membership_ids.insert(members, id);
        id
    }

    fn begin_expansion(
        &mut self,
        mut ancestor: Option<ExpansionIndex>,
        key: MacroName,
    ) -> Result<(), ExpansionError> {
        let mut depth = 0;
        // Only replacement ancestry participates: unsubstituted argument
        // tokens retain their previous recursion parent.
        while let Some(index) = ancestor {
            let expansion = &self.expansions[index.0];
            if expansion.key == key {
                return Err(ExpansionError::CircularExpansion { name: *key.name() });
            }
            depth += 1;
            ancestor = expansion.recursion_parent;
        }
        if depth >= MAX_EXPANSION_DEPTH {
            return Err(ExpansionError::ExpansionDepthLimit);
        }
        self.charge_work(1, size_of::<Expansion>())
    }

    fn charge_work(&mut self, tokens: usize, bytes: usize) -> Result<(), ExpansionError> {
        let work = tokens.saturating_mul(TOKEN_WORK).saturating_add(bytes);
        self.remaining_work = self
            .remaining_work
            .checked_sub(work)
            .ok_or(ExpansionError::ExpansionLimit)?;
        Ok(())
    }

    fn charge_membership_work(&mut self, len: usize) -> Result<(), ExpansionError> {
        self.charge_work(0, len.saturating_mul(size_of::<(ExpansionIndex, usize)>()))
    }

    fn expand_form(&mut self) -> Result<Vec<TokenData>, ExpansionError> {
        let direct = self.direct_tokens(&self.input.tokens);
        let expanded = self.expand(direct, false)?;
        let expanded = self.expand_function_context(expanded)?;
        Ok(separate_tokens(expanded))
    }

    fn expand(
        &mut self,
        tokens: Vec<TokenData>,
        isolated: bool,
    ) -> Result<Vec<TokenData>, ExpansionError> {
        if !tokens
            .iter()
            .any(|token| token.kind == SyntaxKind::ANON_QMARK)
        {
            return Ok(tokens);
        }
        let mut pending = VecDeque::from(tokens);
        let mut expanded = Vec::new();
        let mut after_question = false;
        while !pending.is_empty() {
            let call = if !after_question && pending[0].kind == SyntaxKind::ANON_QMARK {
                let tokens = pending.make_contiguous();
                macro_name_index(tokens, 0).map(|name_index| (tokens, name_index))
            } else {
                None
            };
            let Some((tokens, name_index)) = call else {
                let token = pending.pop_front().expect("pending has a front token");
                if !token.kind.is_trivia() {
                    after_question = token.kind == SyntaxKind::ANON_QMARK;
                }
                expanded.push(token);
                continue;
            };
            let question = &tokens[0];
            self.db.unwind_if_revision_cancelled();
            let name = Name::resolve(tokens[name_index].text());
            // Keep this dispatch in sync with expand_macros/2 in
            // erlang_service/src/elp_epp.erl. Its FUNCTION_NAME, FUNCTION_ARITY
            // and LINE clauses apply only to `var` tokens. The scanner emits
            // `atom` tokens for quoted names, so those use the macro dictionary.
            // See scan_variable/5 and scan_qatom/5 in erlang_service/src/elp_scan.erl.
            if function::kind(&tokens[name_index]).is_some() {
                expanded.extend(pending.drain(..name_index + 1));
                continue;
            }
            if name == *known::LINE && tokens[name_index].kind == SyntaxKind::VAR {
                self.begin_expansion(question.recursion_parent, BuiltInMacro::LINE.name())?;
                let (source, arguments) = self.call_source(tokens, 0, None)?;
                let expansion = ExpansionIndex(self.expansions.len());
                self.expansions.push(Expansion {
                    key: BuiltInMacro::LINE.name(),
                    source,
                    arguments,
                    parent: question.origin.expansion(),
                    recursion_parent: question.recursion_parent,
                });
                expanded.push(TokenData {
                    kind: SyntaxKind::INTEGER,
                    // The Erlang service's `elp_scan:line/1` returns zero.
                    text: SmolStr::new_static("0"),
                    source: None,
                    origin: Origin::BuiltIn {
                        expansion,
                        kind: BuiltInMacroKind::Fixed(BuiltInMacro::LINE),
                    },
                    recursion_parent: Some(expansion),
                    membership: question.membership,
                });
                drop(pending.drain(..name_index + 1));
                continue;
            }
            let arguments = next_non_trivia_index(tokens, name_index)
                .filter(|&i| tokens[i].kind == SyntaxKind::ANON_LPAREN)
                .map(|opening| scan_macro_arguments(tokens, opening, tokens.len()));
            if arguments
                .as_ref()
                .is_some_and(|args| args.closing_index.is_none())
            {
                return Err(ExpansionError::MalformedCall);
            }
            let arity = arguments
                .as_ref()
                .and_then(|args| args.argument_ranges.len().try_into().ok());
            let written = MacroName::new(name, arity);
            let (value, consumes) = match resolve_definition(self.definitions, written) {
                Err(MacroContextError::Unresolved { .. }) if is_source_predefined(name) => {
                    let (mut source, _) = self.call_source(tokens, 0, None)?;
                    let mut parent = question.origin.expansion();
                    while source.form != self.root
                        && let Some(index) = parent
                    {
                        let expansion = &self.expansions[index.0];
                        source = expansion.source;
                        parent = expansion.parent;
                    }
                    return Err(ExpansionError::UndefinedMacro {
                        name,
                        location: physical_range(self.db, source)?,
                    });
                }
                definition => definition?,
            };
            let key = if consumes {
                written
            } else {
                written.with_arity(None)
            };
            let recursion_parent = question.recursion_parent;

            let end = if consumes {
                arguments
                    .as_ref()
                    .expect("consumed list is present")
                    .call_end
            } else {
                name_index + 1
            };
            self.begin_expansion(recursion_parent, key)?;
            let arguments = arguments.as_ref().filter(|_| consumes);
            let argument_count = arguments.map_or(0, |args| args.argument_ranges.len());
            self.charge_work(
                0,
                argument_count.saturating_mul(size_of::<Option<PhysicalSource>>()),
            )?;
            let (source, written_arguments) = self.call_source(tokens, 0, arguments)?;
            let expansion = ExpansionIndex(self.expansions.len());
            self.expansions.push(Expansion {
                key,
                source,
                arguments: written_arguments,
                parent: question.origin.expansion(),
                recursion_parent,
            });
            let written_replacement = matches!(&value, DefinitionValue::Written(_));
            let mut replacement = match value {
                DefinitionValue::Flag => vec![TokenData {
                    kind: SyntaxKind::ATOM,
                    text: SmolStr::new("true"),
                    source: None,
                    origin: Origin::Flag(expansion),
                    recursion_parent: Some(expansion),
                    membership: MembershipId::default(),
                }],
                DefinitionValue::Configured(value)
                | DefinitionValue::ConfiguredPredefined(value) => {
                    configured::tokens(self.db, &value, expansion)?
                }
                DefinitionValue::UndefinedPredefined => {
                    unreachable!("undefined predefinitions do not resolve")
                }
                DefinitionValue::Predefined { kind, value } => {
                    let (token_kind, text) = match value {
                        BuiltInMacroValue::Atom(name) => (
                            SyntaxKind::ATOM,
                            stringification::atom_spelling(name.as_str()),
                        ),
                        BuiltInMacroValue::Integer(value) => {
                            (SyntaxKind::INTEGER, value.to_string())
                        }
                        BuiltInMacroValue::String(value) => {
                            (SyntaxKind::STRING, stringification::quote_string(&value))
                        }
                    };
                    vec![TokenData {
                        kind: token_kind,
                        text: SmolStr::new(text),
                        source: None,
                        origin: Origin::BuiltIn { expansion, kind },
                        recursion_parent: Some(expansion),
                        membership: MembershipId::default(),
                    }]
                }
                DefinitionValue::Written(written) => {
                    let (form, input) = definition_input(self.db, written)?;
                    self.selected_inputs.insert(form, input.clone());
                    let definition = input
                        .definition
                        .as_ref()
                        .expect("selected input is a definition");
                    let arguments: Vec<_> = arguments
                        .map(|args| {
                            args.argument_ranges
                                .iter()
                                .map(|range| &tokens[range.clone()])
                                .collect()
                        })
                        .unwrap_or_default();
                    self.replacement(&input, definition, form, expansion, &arguments)?
                }
            };
            if !written_replacement {
                self.charge_work(0, replacement.iter().map(|token| token.text.len()).sum())?;
            }
            // Compare before restoring the suffix, which may supply a new set of arguments.
            if consumes && starts_with_invocation(&replacement, &tokens[..end]) {
                return Err(ExpansionError::CircularExpansion { name });
            }
            let inherited = self.memberships[question.membership.0 as usize].clone();
            for token in &mut replacement {
                token.membership = self.extend_membership(token.membership, &inherited)?;
            }
            drop(pending.drain(..end));
            if !consumes && !isolated {
                // Object macros at form scope expand without seeing the written suffix.
                expanded.extend(self.expand(replacement, true)?);
            } else {
                // A replacement can introduce a macro call that takes arguments from the suffix.
                for token in replacement.into_iter().rev() {
                    pending.push_front(token);
                }
            }
        }
        if expanded.iter().enumerate().any(|(index, token)| {
            token.kind == SyntaxKind::ANON_QMARK
                && !is_dynamic_pattern_marker(&expanded, index)
                && !macro_name_index(&expanded, index)
                    .is_some_and(|name| function::kind(&expanded[name]).is_some())
        }) {
            return Err(ExpansionError::UnsupportedStringification);
        }
        Ok(expanded)
    }

    fn expand_function_context(
        &mut self,
        tokens: Vec<TokenData>,
    ) -> Result<Vec<TokenData>, ExpansionError> {
        if !tokens.iter().enumerate().any(|(index, _)| {
            macro_name_index(&tokens, index)
                .is_some_and(|name| function::kind(&tokens[name]).is_some())
        }) {
            return Ok(tokens);
        }
        let context =
            function::first_head(&tokens).ok_or(ExpansionError::UnavailableFunctionContext)?;
        let mut pending = tokens.into_iter();
        let mut expanded = Vec::new();
        loop {
            let tokens = pending.as_slice();
            let Some((question, name_index, kind)) =
                tokens.iter().enumerate().find_map(|(index, _)| {
                    let name = macro_name_index(tokens, index)?;
                    function::kind(&tokens[name]).map(|kind| (index, name, kind))
                })
            else {
                break;
            };
            self.db.unwind_if_revision_cancelled();
            self.begin_expansion(tokens[question].recursion_parent, kind.name())?;
            let (source, arguments) = self.call_source(tokens, question, None)?;
            let expansion = ExpansionIndex(self.expansions.len());
            self.expansions.push(Expansion {
                key: kind.name(),
                source,
                arguments,
                parent: tokens[question].origin.expansion(),
                recursion_parent: tokens[question].recursion_parent,
            });
            let (token_kind, text) = match kind {
                BuiltInMacro::FUNCTION_NAME => (
                    SyntaxKind::ATOM,
                    stringification::atom_spelling(context.name()),
                ),
                BuiltInMacro::FUNCTION_ARITY => (SyntaxKind::INTEGER, context.arity().to_string()),
                BuiltInMacro::FILE
                | BuiltInMacro::LINE
                | BuiltInMacro::MODULE
                | BuiltInMacro::MODULE_STRING
                | BuiltInMacro::MACHINE
                | BuiltInMacro::OTP_RELEASE => {
                    unreachable!("function pass selects only function builtins")
                }
            };
            self.charge_work(0, text.len())?;
            let membership = tokens[question].membership;
            expanded.extend(pending.by_ref().take(question));
            drop(pending.nth(name_index - question));
            expanded.push(TokenData {
                kind: token_kind,
                text: SmolStr::new(text),
                source: None,
                origin: Origin::BuiltIn {
                    expansion,
                    kind: BuiltInMacroKind::Fixed(kind),
                },
                recursion_parent: Some(expansion),
                membership,
            });
        }
        expanded.extend(pending);
        Ok(expanded)
    }

    fn call_source(
        &self,
        tokens: &[TokenData],
        question: usize,
        arguments: Option<&ScannedArguments>,
    ) -> Result<(PhysicalSource, Vec<Option<PhysicalSource>>), ExpansionError> {
        let source = tokens[question]
            .source
            .ok_or(ExpansionError::MalformedCall)?;
        let input = if source.form == self.root {
            self.input
        } else {
            self.selected_inputs
                .get(&source.form)
                .map(Arc::as_ref)
                .ok_or(ExpansionError::MalformedCall)?
        };
        let start = source.range.start();
        let index = input
            .calls
            .partition_point(|call| call.range.start() < start);
        let call = input
            .calls
            .get(index)
            .filter(|call| call.range.start() == start)
            .ok_or(ExpansionError::MalformedCall)?;
        let source = PhysicalSource {
            form: source.form,
            range: call.range,
        };
        let Some(arguments) = arguments else {
            return Ok((source, Vec::new()));
        };
        let Some(first) = arguments.argument_ranges.first() else {
            return Ok((source, Vec::new()));
        };
        let opening = tokens[first.start - 1].source;
        let closing = tokens[arguments.call_end - 1].source;
        let written = call.arguments.as_ref().filter(|written| {
            written.complete
                && written.spans.len() == arguments.argument_ranges.len()
                && opening.is_some_and(|opening| {
                    opening.form == source.form && source.range.contains_range(opening.range)
                })
                && closing.is_some_and(|closing| {
                    closing.form == source.form && closing.range.end() == source.range.end()
                })
        });
        let arguments = match written {
            Some(written) => written
                .spans
                .iter()
                .map(|span| {
                    let tokens = &input.tokens[span.tokens.clone()];
                    let first = tokens.iter().find(|token| !token.kind.is_trivia());
                    let last = tokens.iter().rfind(|token| !token.kind.is_trivia());
                    Some(PhysicalSource {
                        form: source.form,
                        range: first.zip(last).map_or(span.range, |(first, last)| {
                            TextRange::new(first.range.start(), last.range.end())
                        }),
                    })
                })
                .collect(),
            None => arguments
                .argument_ranges
                .iter()
                .map(|range| scanned_argument_source(tokens, range.clone()))
                .collect(),
        };
        Ok((source, arguments))
    }

    fn replacement(
        &mut self,
        input: &MacroInputData,
        definition: &DefinitionData,
        form: InFile<FormId<ast::Form>>,
        expansion: ExpansionIndex,
        arguments: &[&[TokenData]],
    ) -> Result<Vec<TokenData>, ExpansionError> {
        let replacement = &input.tokens[definition.replacement.tokens.clone()];
        self.charge_work(
            replacement.len(),
            usize::from(definition.replacement.range.len()),
        )?;
        let mut emitted = Vec::new();
        let mut index = 0;
        while index < replacement.len() {
            let token = &replacement[index];
            if token.kind == SyntaxKind::ANON_QMARK
                && let Some(second) = next_non_trivia_index(replacement, index)
                && replacement[second].kind == SyntaxKind::ANON_QMARK
            {
                let operand = next_non_trivia_index(replacement, second)
                    .ok_or(ExpansionError::MalformedCall)?;
                if replacement[operand].kind != SyntaxKind::VAR {
                    return Err(ExpansionError::MalformedCall);
                }
                let parameter = definition.parameters.as_ref().and_then(|parameters| {
                    parameters
                        .iter()
                        .position(|parameter| parameter == replacement[operand].text())
                });
                if let Some(argument) = parameter {
                    let &tokens = arguments
                        .get(argument)
                        .ok_or(ExpansionError::MalformedCall)?;
                    self.charge_work(
                        tokens.len(),
                        token_text_bytes(tokens).saturating_mul(STRINGIFICATION_TEXT_WORK),
                    )?;
                    let mut binding_count = 1_usize;
                    let mut segment_count = 0_usize;
                    for token in tokens {
                        binding_count = binding_count
                            .saturating_add(self.memberships[token.membership.0 as usize].len());
                        if !token.kind.is_trivia() {
                            segment_count = segment_count.saturating_add(token.sources().len());
                        }
                    }
                    self.charge_membership_work(binding_count)?;
                    self.charge_work(0, segment_count.saturating_mul(size_of::<PhysicalSource>()))?;
                    let text = stringification::stringify(tokens);
                    let mut bindings = Vec::with_capacity(binding_count);
                    let mut segments = Vec::with_capacity(segment_count);
                    for token in tokens {
                        bindings.extend_from_slice(&self.memberships[token.membership.0 as usize]);
                        if !token.kind.is_trivia() {
                            segments.extend_from_slice(token.sources());
                        }
                    }
                    bindings.push((expansion, argument));
                    let membership = self.intern_membership(bindings);
                    emitted.push(TokenData {
                        kind: SyntaxKind::STRING,
                        text: SmolStr::new(text),
                        source: None,
                        origin: Origin::Stringified {
                            expansion,
                            argument,
                            segments: segments.into(),
                        },
                        recursion_parent: Some(expansion),
                        membership,
                    });
                } else {
                    let token = &replacement[operand];
                    emitted.push(TokenData {
                        kind: token.kind,
                        text: token.text.clone(),
                        source: Some(PhysicalSource {
                            form,
                            range: token.range,
                        }),
                        origin: Origin::Definition(expansion),
                        recursion_parent: Some(expansion),
                        membership: MembershipId::default(),
                    });
                }
                index = operand + 1;
                continue;
            }
            let parameter = (token.kind == SyntaxKind::VAR)
                .then(|| {
                    definition.parameters.as_ref().and_then(|parameters| {
                        parameters
                            .iter()
                            .position(|parameter| parameter == token.text())
                    })
                })
                .flatten();
            if let Some(parameter) = parameter {
                let argument = trim_argument(
                    arguments
                        .get(parameter)
                        .ok_or(ExpansionError::MalformedCall)?,
                );
                self.charge_work(argument.len(), token_text_bytes(argument))?;
                for token in argument {
                    let mut token = token.clone();
                    token.membership =
                        self.extend_membership(token.membership, &[(expansion, parameter)])?;
                    if token.source.is_some() {
                        token.origin = Origin::Argument {
                            expansion,
                            argument: parameter,
                        };
                    }
                    emitted.push(token);
                }
            } else {
                emitted.push(TokenData {
                    kind: token.kind,
                    text: token.text.clone(),
                    source: Some(PhysicalSource {
                        form,
                        range: token.range,
                    }),
                    origin: Origin::Definition(expansion),
                    recursion_parent: Some(expansion),
                    membership: MembershipId::default(),
                });
            }
            index += 1;
        }
        Ok(emitted)
    }
}

fn starts_with_invocation(replacement: &[TokenData], invocation: &[TokenData]) -> bool {
    replacement
        .iter()
        .skip_while(|token| token.kind.is_trivia())
        .zip(invocation.iter())
        .take_while(|(replacement, call)| {
            replacement.kind == call.kind && replacement.text == call.text
        })
        .count()
        == invocation.len()
}

fn token_text_bytes(tokens: &[TokenData]) -> usize {
    tokens.iter().fold(0_usize, |bytes, token| {
        bytes.saturating_add(token.text().len())
    })
}

fn is_dynamic_pattern_marker(tokens: &[TokenData], question: usize) -> bool {
    // EPP matches the preprocessed token sequence across trivia and source boundaries.
    tokens[..question]
        .iter()
        .rfind(|token| !token.kind.is_trivia())
        .is_some_and(|token| token.kind == SyntaxKind::ANON_COLON)
}

fn scanned_argument_source(tokens: &[TokenData], range: Range<usize>) -> Option<PhysicalSource> {
    let argument = &tokens[range.clone()];
    let significant = |token: &TokenData| !token.kind.is_trivia();
    let (span, empty) = match argument.iter().position(significant) {
        Some(first) => (
            &argument[first..=argument.iter().rposition(significant)?],
            false,
        ),
        None => (&tokens[range.start - 1..=range.end], true),
    };
    let first = span.first()?.source?;
    let end = span[1..].iter().try_fold(first.range.end(), |end, token| {
        let source = token.source?;
        (source.form == first.form && source.range.start() == end).then_some(source.range.end())
    })?;
    let range = if empty {
        TextRange::new(first.range.end(), span.last()?.source?.range.start())
    } else {
        TextRange::new(first.range.start(), end)
    };
    Some(PhysicalSource { range, ..first })
}

fn trim_argument(tokens: &[TokenData]) -> &[TokenData] {
    let removable =
        |token: &TokenData| token.kind.is_trivia() && !token.text.contains(['\n', '\r']);
    let Some(start) = tokens.iter().position(|token| !removable(token)) else {
        return &[];
    };
    let end = tokens
        .iter()
        .rposition(|token| !removable(token))
        .expect("argument start implies end")
        + 1;
    &tokens[start..end]
}

fn separate_tokens(tokens: Vec<TokenData>) -> Vec<TokenData> {
    let mut separated: Vec<TokenData> = Vec::new();
    let mut previous_dot = None;
    let mut dropped = vec![false; tokens.len()];
    for (index, token) in tokens.iter().enumerate() {
        if token.kind.is_trivia() {
            continue;
        }
        if let Some(dot) = previous_dot.take()
            && !token.text.starts_with('.')
        {
            dropped[dot + 1..index].fill(true);
        }
        previous_dot = (token.kind == SyntaxKind::ANON_DOT).then_some(index);
    }
    for (token, dropped) in tokens.into_iter().zip(dropped) {
        if dropped {
            continue;
        }
        if separated.last().is_some_and(|previous| {
            !previous.kind.is_trivia()
                && !token.kind.is_trivia()
                && !(previous.kind == SyntaxKind::ANON_DOT && !token.text.starts_with('.'))
                && !previous
                    .source
                    .zip(token.source)
                    .is_some_and(|(previous, next)| {
                        previous.form == next.form && previous.range.end() == next.range.start()
                    })
        }) {
            separated.push(TokenData {
                kind: SyntaxKind::WHITESPACE,
                text: SmolStr::new(" "),
                source: None,
                origin: Origin::Separator,
                recursion_parent: None,
                membership: MembershipId::default(),
            });
        }
        separated.push(token);
    }
    separated
}

mod configured;
#[cfg(test)]
mod demand_tests;
mod function;
mod stringification;

mod parsed;
pub use parsed::ExpandedFunctionClause;
pub use parsed::MacroBoundary;
pub use parsed::MacroBoundaryIndex;
pub use parsed::MacroBoundaryKind;
pub use parsed::ParsedExpandedForm;
pub use parsed::ParsedProjection;

#[cfg(test)]
mod tests;
