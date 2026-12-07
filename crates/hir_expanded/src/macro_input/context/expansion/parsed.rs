/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Parsed expanded syntax with virtual-range provenance and macro boundaries.
//! Virtual ranges index the expanded text, never the physical source file.

use elp_syntax::Parse;
use elp_syntax::SyntaxNode;
use hir::ExpandedBodySourceMap;
use hir::ExpandedClauseOrdinal;
use hir::ExpandedTextRange;
use hir::ExprId;
use hir::FunctionClauseBody;

use super::*;

/// A complete, macro-free parse of one expanded form, without its transient tokens.
#[derive(Clone, Debug)]
pub struct ParsedExpandedForm<'db> {
    pub(super) db: &'db Database,
    pub(super) form: InFile<FormId<ast::Form>>,
    pub(super) data: &'db ParsedData,
}

/// A clause arena with projection through the parse that supplied its source.
pub struct ExpandedFunctionClause<'form, 'db> {
    parsed: &'form ParsedExpandedForm<'db>,
    clause: &'db FunctionClauseBody,
    source_map: &'db ExpandedBodySourceMap,
}

impl ExpandedFunctionClause<'_, '_> {
    /// Shared HIR for this clause, whose expression IDs are local to this arena.
    pub fn body(&self) -> &FunctionClauseBody {
        self.clause
    }

    /// Project the span of one expression, or the span from it to another.
    pub fn project_expr(
        &self,
        expr: ExprId,
        end: Option<ExprId>,
        purpose: SourceRangePurpose,
    ) -> Result<Option<FileRange>, ExpansionError> {
        let Some(start) = self.source_map.expr_range(expr) else {
            return Ok(None);
        };
        let range = match end {
            Some(end) => {
                let Some(end) = self.source_map.expr_range(end) else {
                    return Ok(None);
                };
                start.cover(end)
            }
            None => start,
        };
        self.parsed.projection().expanded_range(range, purpose)
    }
}

#[salsa::tracked]
fn expanded_function_clauses(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    form: FormId<ast::Form>,
) -> Result<Vec<(FunctionClauseBody, ExpandedBodySourceMap)>, ExpansionError> {
    let file_id = fid.file_id(db);
    let data = parse_expanded_form(db, file_id, form)?;
    let imports = expanded_function_imports(db, file_id)?;
    let tree = data.parse.tree();
    let clauses = tree
        .forms_only()
        .enumerate()
        .map(|(ordinal, declaration)| {
            let ast::Form::FunDecl(declaration) = declaration else {
                return Err(ExpansionError::ExpandedSyntax);
            };
            let Some(ast::FunctionOrMacroClause::FunctionClause(clause)) = declaration.clause()
            else {
                return Err(ExpansionError::ExpandedSyntax);
            };
            Ok(FunctionClauseBody::from_expanded_clause(
                InFile::new(file_id, form),
                ExpandedClauseOrdinal::new(ordinal),
                &clause,
                &imports,
            ))
        })
        .collect::<Result<Vec<_>, _>>()?;
    if clauses.is_empty() {
        return Err(ExpansionError::ExpandedSyntax);
    }
    Ok(clauses)
}

#[derive(Debug, PartialEq)]
pub(super) struct ParsedData {
    parse: Parse<ast::SourceFile>,
    provenance: ExpansionProvenance,
    runs: Vec<OriginRun>,
    origins: Vec<Origin>,
    sources: Vec<InFile<FormId<ast::Form>>>,
}

impl ParsedData {
    pub(super) fn tree(&self) -> ast::SourceFile {
        self.parse.tree()
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct PackedSource {
    anchor: u32,
    start: TextSize,
}

#[derive(Debug, PartialEq, Eq)]
struct OriginRun {
    end: TextSize,
    origin: u32,
    source: Option<PackedSource>,
    membership: MembershipId,
}

#[derive(Clone, Copy)]
struct OriginView<'a> {
    origin: &'a Origin,
    source: Option<PhysicalSource>,
    membership: MembershipId,
}

/// Whether a boundary is the whole written call or one written argument.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum MacroBoundaryKind {
    Call,
    Argument(usize),
}

/// One written call or argument and its occurrences in the expanded syntax.
#[derive(Clone, Debug)]
pub struct MacroBoundary<'form> {
    owner: &'form ExpansionProvenance,
    kind: MacroBoundaryKind,
    expansion: ExpansionIndex,
    virtual_ranges: Vec<TextRange>,
}

impl<'form> MacroBoundary<'form> {
    pub fn kind(&self) -> MacroBoundaryKind {
        self.kind
    }

    pub fn expansion(&self) -> ExpansionId<'form> {
        ExpansionId {
            owner: self.owner,
            index: self.expansion,
        }
    }

    /// The outermost written call containing this boundary's expansion.
    pub fn outermost(&self) -> ExpansionId<'form> {
        let mut index = self.expansion;
        while let Some(parent) = self.owner.expansions[index.0].parent {
            index = parent;
        }
        ExpansionId {
            owner: self.owner,
            index,
        }
    }

    pub fn virtual_ranges(&self) -> &[TextRange] {
        &self.virtual_ranges
    }

    fn written(&self) -> Option<PhysicalSource> {
        let expansion = &self.owner.expansions[self.expansion.0];
        match self.kind {
            MacroBoundaryKind::Call => Some(expansion.source),
            MacroBoundaryKind::Argument(index) => expansion.arguments.get(index).copied().flatten(),
        }
    }
}

/// Call and argument boundaries collected once for an analysis of a parsed form.
pub struct MacroBoundaryIndex<'form> {
    parsed: &'form ParsedExpandedForm<'form>,
    boundaries: Vec<MacroBoundary<'form>>,
    indices: FxHashMap<(ExpansionIndex, MacroBoundaryKind), usize>,
}

impl<'form> MacroBoundaryIndex<'form> {
    /// Whether the form has any written macro boundaries.
    pub fn is_empty(&self) -> bool {
        self.boundaries.is_empty()
    }

    /// The boundary whose immediate expansion emitted the token covering `range`.
    pub fn immediate_boundary(&self, range: TextRange) -> Option<&MacroBoundary<'form>> {
        let key = self.parsed.immediate_boundary_key(range)?;
        Some(&self.boundaries[*self.indices.get(&key)?])
    }

    /// Contiguous occurrences; argument occurrences split at surrounding text.
    pub fn occurrence_ranges(
        &self,
        boundary: &MacroBoundary<'_>,
    ) -> Result<Vec<TextRange>, ExpansionError> {
        self.parsed.occurrence_ranges(boundary)
    }
}

impl<'db> ExpandedForm<'db> {
    /// Parse failure is explicit; an expansion is not a body without syntax.
    pub fn parse(&self) -> Result<ParsedExpandedForm<'db>, ExpansionError> {
        self.form.parsed_expanded_form(self.db)
    }
}

pub(super) fn parse_expanded_form(
    db: &dyn DefDatabase,
    file_id: FileId,
    form_id: FormId<ast::Form>,
) -> Result<&ParsedData, ExpansionError> {
    parse_expanded_form_interned(db, InternedFileId::new(db, file_id), form_id)
        .as_ref()
        .map_err(Clone::clone)
}

#[salsa::tracked]
fn parse_expanded_form_interned(
    db: &dyn DefDatabase,
    fid: InternedFileId,
    form_id: FormId<ast::Form>,
) -> Result<ParsedData, ExpansionError> {
    let file_id = fid.file_id(db);
    let expanded = expand_form(db, file_id, form_id)?;
    let text: String = expanded
        .tokens
        .iter()
        .map(|token| token.text.as_str())
        .collect();
    let parse = ast::SourceFile::parse_text(&text);
    if parse.syntax_node().text_range().len() != TextSize::of(text.as_str())
        || !parse.errors().is_empty()
    {
        return Err(ExpansionError::ExpandedSyntax);
    }
    let mut data = ParsedData {
        parse,
        provenance: expanded.provenance,
        runs: Vec::new(),
        origins: Vec::new(),
        sources: Vec::new(),
    };
    let mut origin_indices = FxHashMap::default();
    let mut source_indices = FxHashMap::default();
    let mut offset = TextSize::from(0);
    for token in &expanded.tokens {
        // A question mark is only legal in macro-free syntax as part of `:?`.
        if token.kind == SyntaxKind::ANON_QMARK
            && !data
                .parse
                .syntax_node()
                .token_at_offset(offset)
                .right_biased()
                .and_then(|token| token.parent())
                .is_some_and(|parent| parent.kind() == SyntaxKind::DYN_PATTERN_MARKER)
        {
            return Err(ExpansionError::ExpandedSyntax);
        }
        let next_origin = u32::try_from(data.origins.len()).expect("origin indices fit in u32");
        let origin = *origin_indices
            .entry(token.origin.clone())
            .or_insert_with(|| {
                data.origins.push(token.origin.clone());
                next_origin
            });
        let source = token.source.map(|source| {
            let next = u32::try_from(data.sources.len()).expect("source indices fit in u32");
            let anchor = *source_indices.entry(source.form).or_insert_with(|| {
                data.sources.push(source.form);
                next
            });
            PackedSource {
                anchor,
                start: source.range.start(),
            }
        });
        let end = offset + TextSize::of(token.text.as_str());
        let continues = data.runs.last().is_some_and(|previous| {
            let previous_start = data
                .runs
                .iter()
                .rev()
                .nth(1)
                .map_or(TextSize::from(0), |run| run.end);
            previous.origin == origin
                && previous.membership == token.membership
                && previous
                    .source
                    .zip(source)
                    .is_some_and(|(previous_source, source)| {
                        previous_source.anchor == source.anchor
                            && previous_source.start + (offset - previous_start) == source.start
                            && token
                                .source
                                .is_some_and(|physical| physical.range.len() == end - offset)
                    })
        });
        if continues {
            data.runs.last_mut().expect("a continuing run exists").end = end;
        } else {
            data.runs.push(OriginRun {
                end,
                origin,
                source,
                membership: token.membership,
            });
        }
        offset = end;
    }
    Ok(data)
}

impl<'db> ParsedExpandedForm<'db> {
    pub fn syntax(&self) -> SyntaxNode {
        self.data.parse.syntax_node()
    }

    /// Lower every clause of this physical function form, including clauses generated by macros.
    pub fn function_clauses(
        &self,
    ) -> Result<impl Iterator<Item = ExpandedFunctionClause<'_, 'db>>, ExpansionError> {
        let fid = InternedFileId::new(self.db, self.form.file_id);
        let clauses = expanded_function_clauses(self.db, fid, self.form.value)
            .as_ref()
            .map_err(Clone::clone)?;
        Ok(clauses
            .iter()
            .map(|(clause, source_map)| ExpandedFunctionClause {
                parsed: self,
                clause,
                source_map,
            }))
    }

    fn run_range(&self, index: usize) -> TextRange {
        TextRange::new(
            index
                .checked_sub(1)
                .map_or(TextSize::from(0), |previous| self.data.runs[previous].end),
            self.data.runs[index].end,
        )
    }

    fn origins(&self, range: TextRange) -> impl Iterator<Item = (TextRange, OriginView<'_>)> {
        let syntax = self.syntax();
        let first = syntax.token_at_offset(range.start()).right_biased();
        let last = if range.is_empty() {
            first.clone()
        } else {
            syntax.token_at_offset(range.end()).left_biased()
        };
        let selected = first.zip(last).map_or(range, |(first, last)| {
            TextRange::new(first.text_range().start(), last.text_range().end())
        });
        self.origins_in_range(selected)
    }

    fn origins_in_range(
        &self,
        range: TextRange,
    ) -> impl Iterator<Item = (TextRange, OriginView<'_>)> {
        let start = self
            .data
            .runs
            .partition_point(|run| run.end <= range.start());
        self.data
            .runs
            .iter()
            .enumerate()
            .skip(start)
            .take_while(move |(index, _)| {
                self.run_range(*index).start() < range.end()
                    || (range.is_empty() && self.run_range(*index).contains_range(range))
            })
            .filter_map(move |(index, run)| {
                let full = self.run_range(index);
                let overlap = full.intersect(range)?;
                let source = run.source.map(|source| PhysicalSource {
                    form: self.data.sources[source.anchor as usize],
                    range: TextRange::at(
                        source.start + (overlap.start() - full.start()),
                        overlap.len(),
                    ),
                });
                Some((
                    overlap,
                    OriginView {
                        origin: &self.data.origins[run.origin as usize],
                        source,
                        membership: run.membership,
                    },
                ))
            })
    }

    /// Every written call/argument boundary and its virtual occurrences.
    pub fn boundaries(&self) -> Vec<MacroBoundary<'_>> {
        self.boundary_index().boundaries
    }

    /// Prepare repeated boundary lookups without rebuilding the form's boundaries.
    pub fn boundary_index(&self) -> MacroBoundaryIndex<'_> {
        let data = &self.data.provenance;
        let mut index = MacroBoundaryIndex {
            parsed: self,
            boundaries: Vec::new(),
            indices: FxHashMap::default(),
        };
        if data.expansions.is_empty() {
            return index;
        }
        for (position, recorded) in data.expansions.iter().enumerate() {
            let expansion = ExpansionIndex(position);
            let kinds = std::iter::once(MacroBoundaryKind::Call).chain(
                recorded
                    .arguments
                    .iter()
                    .enumerate()
                    .filter_map(|(index, source)| {
                        source.map(|_| MacroBoundaryKind::Argument(index))
                    }),
            );
            for kind in kinds {
                index
                    .indices
                    .insert((expansion, kind), index.boundaries.len());
                index.boundaries.push(MacroBoundary {
                    owner: data,
                    kind,
                    expansion,
                    virtual_ranges: Vec::new(),
                });
            }
        }
        let mut add = |expansion, kind, range| {
            if let Some(&position) = index.indices.get(&(expansion, kind)) {
                push_virtual_range(&mut index.boundaries[position].virtual_ranges, range);
            }
        };
        for (range, token) in self.origins(self.syntax().text_range()) {
            if let Some(immediate) = token.origin.expansion() {
                let mut ancestor = Some(immediate);
                while let Some(expansion) = ancestor {
                    add(expansion, MacroBoundaryKind::Call, range);
                    ancestor = data.expansions[expansion.0].parent;
                }
            }
            for &(expansion, argument) in &*data.memberships[token.membership.0 as usize] {
                add(expansion, MacroBoundaryKind::Argument(argument), range);
            }
        }
        index
    }

    /// Contiguous occurrences; argument occurrences split at surrounding text.
    pub fn occurrence_ranges(
        &self,
        boundary: &MacroBoundary<'_>,
    ) -> Result<Vec<TextRange>, ExpansionError> {
        self.owns(boundary)?;
        let MacroBoundaryKind::Argument(argument) = boundary.kind else {
            return Ok(boundary
                .virtual_ranges
                .first()
                .zip(boundary.virtual_ranges.last())
                .map(|(first, last)| TextRange::new(first.start(), last.end()))
                .into_iter()
                .collect());
        };
        let argument = (boundary.expansion, argument);
        Ok(boundary.virtual_ranges.iter().fold(
            Vec::new(),
            |mut occurrences: Vec<TextRange>, &range| {
                if let Some(previous) = occurrences.last_mut() {
                    let gap = TextRange::new(previous.end(), range.start());
                    if !self.has_argument_separator(gap, argument) {
                        *previous = TextRange::new(previous.start(), range.end());
                        return occurrences;
                    }
                }
                occurrences.push(range);
                occurrences
            },
        ))
    }

    fn has_argument_separator(&self, gap: TextRange, argument: (ExpansionIndex, usize)) -> bool {
        let first = self.syntax().token_at_offset(gap.start()).right_biased();
        std::iter::successors(first, |token| token.next_token())
            .take_while(|token| token.text_range().end() <= gap.end())
            .any(|token| {
                let range = token.text_range();
                !token.kind().is_trivia()
                    && gap.contains_range(range)
                    && self.origins_in_range(range).any(|(_, origin)| {
                        !self.data.provenance.memberships[origin.membership.0 as usize]
                            .contains(&argument)
                    })
            })
    }

    /// The boundary whose immediate expansion emitted the token covering `range`.
    pub fn immediate_boundary(&self, range: TextRange) -> Option<MacroBoundary<'_>> {
        let key = self.immediate_boundary_key(range)?;
        let index = self.boundary_index();
        let position = *index.indices.get(&key)?;
        index.boundaries.into_iter().nth(position)
    }

    fn immediate_boundary_key(
        &self,
        range: TextRange,
    ) -> Option<(ExpansionIndex, MacroBoundaryKind)> {
        self.origins(range).find_map(|(token_range, token)| {
            token_range.contains_range(range).then_some(())?;
            let expansion = token.origin.expansion()?;
            let kind = match token.origin {
                Origin::Argument { argument, .. } => MacroBoundaryKind::Argument(*argument),
                _ => MacroBoundaryKind::Call,
            };
            Some((expansion, kind))
        })
    }

    /// Whether `range` contains definition text of the boundary's expansion.
    pub fn range_is_from_definition(
        &self,
        range: TextRange,
        boundary: &MacroBoundary<'_>,
    ) -> Result<bool, ExpansionError> {
        self.owns(boundary)?;
        Ok(self.origins(range).any(|(_, token)| {
            matches!(token.origin, Origin::Definition(expansion) if *expansion == boundary.expansion)
        }))
    }

    /// Map virtual ranges through the database that produced this parse.
    pub fn projection(&self) -> ParsedProjection<'_> {
        self.db.unwind_if_revision_cancelled();
        ParsedProjection { parsed: self }
    }

    fn owns(&self, boundary: &MacroBoundary<'_>) -> Result<(), ExpansionError> {
        if std::ptr::eq(&self.data.provenance, boundary.owner) {
            Ok(())
        } else {
            Err(ExpansionError::ForeignExpansion)
        }
    }
}

/// Source observations within the parsed form's database borrow.
pub struct ParsedProjection<'form> {
    parsed: &'form ParsedExpandedForm<'form>,
}

impl ParsedProjection<'_> {
    fn physical(&self, source: PhysicalSource) -> Result<FileRange, ExpansionError> {
        physical_range(self.parsed.db, source)
    }

    pub fn expansion_range(&self, id: ExpansionId<'_>) -> Result<FileRange, ExpansionError> {
        if !std::ptr::eq(&self.parsed.data.provenance, id.owner) {
            return Err(ExpansionError::ForeignExpansion);
        }
        self.physical(self.parsed.data.provenance.display_source(id.index))
    }

    fn expanded_range(
        &self,
        range: ExpandedTextRange,
        purpose: SourceRangePurpose,
    ) -> Result<Option<FileRange>, ExpansionError> {
        self.range(range.into_text_range(), purpose)
    }

    /// Display falls back to the outermost written call. Exact needs one complete
    /// verbatim use-site segment of direct or argument text in the owning form;
    /// definition text is observable through token sources, not here.
    /// Substitution also needs every contributing written token to occur once.
    pub fn range(
        &self,
        range: TextRange,
        purpose: SourceRangePurpose,
    ) -> Result<Option<FileRange>, ExpansionError> {
        let syntax = self.parsed.syntax();
        let on_token_boundary = |offset| {
            syntax
                .token_at_offset(offset)
                .left_biased()
                .is_none_or(|token| {
                    let token = token.text_range();
                    token.start() == offset || token.end() == offset
                })
        };
        let complete = on_token_boundary(range.start()) && on_token_boundary(range.end());
        let mut verbatim = true;
        let mut use_site = true;
        let mut anchor = None;
        let mut first_source = None;
        let mut segments: Vec<FileRange> = Vec::new();
        for (_, token) in self.parsed.origins(range) {
            if anchor.is_none() {
                anchor = token.origin.expansion();
            }
            match token.origin {
                Origin::Direct | Origin::Argument { .. } => {}
                Origin::Definition(_) => use_site = false,
                Origin::Flag(_)
                | Origin::Configured(_)
                | Origin::BuiltIn { .. }
                | Origin::Stringified { .. }
                | Origin::Separator => verbatim = false,
            }
            let Some(source) = token.source else {
                continue;
            };
            use_site &= source.form == self.parsed.form;
            first_source.get_or_insert(source);
            let physical = self.physical(source)?;
            match segments.last_mut() {
                Some(previous)
                    if previous.file_id == physical.file_id
                        && previous.range.end() == physical.range.start() =>
                {
                    previous.range = TextRange::new(previous.range.start(), physical.range.end());
                }
                _ => segments.push(physical),
            }
        }
        let exact = (complete && verbatim && use_site && segments.len() == 1 && !range.is_empty())
            .then(|| segments[0]);
        Ok(match purpose {
            SourceRangePurpose::Exact => exact,
            SourceRangePurpose::Substitutable => exact.filter(|exact| {
                let source = first_source.expect("an exact segment has a physical source");
                let source = PhysicalSource {
                    range: TextRange::at(source.range.start(), exact.range.len()),
                    ..source
                };
                // The exact segment already covers each byte once. Any extra
                // source overlap therefore increases the total covered length.
                self.parsed
                    .origins(syntax.text_range())
                    .filter_map(|(_, token)| token.source)
                    .filter(|other| other.form == source.form)
                    .filter_map(|other| other.range.intersect(source.range))
                    .fold(TextSize::from(0), |length, overlap| length + overlap.len())
                    == source.range.len()
            }),
            SourceRangePurpose::Display => match exact {
                Some(exact) => Some(exact),
                None => match anchor {
                    Some(index) => {
                        Some(self.physical(self.parsed.data.provenance.display_source(index))?)
                    }
                    None => segments.first().copied(),
                },
            },
        })
    }

    /// The written call or argument range; an observation, not an edit permit.
    pub fn boundary_range(
        &self,
        boundary: &MacroBoundary<'_>,
    ) -> Result<FileRange, ExpansionError> {
        self.parsed.owns(boundary)?;
        self.physical(boundary.written().ok_or(ExpansionError::MalformedCall)?)
    }

    /// Whether every contributor to `range` is written inside `source`,
    /// directly or through a nested call written there.
    pub fn range_origins_are_within_source(
        &self,
        range: TextRange,
        source: FileRange,
    ) -> Result<bool, ExpansionError> {
        let is_within = |physical| {
            let physical = self.physical(physical)?;
            Ok::<_, ExpansionError>(
                physical.file_id == source.file_id && source.range.contains_range(physical.range),
            )
        };
        let mut call_is_within = FxHashMap::default();
        for (_, token) in self.parsed.origins(range) {
            if *token.origin == Origin::Separator {
                continue;
            }
            let written = match token.source {
                Some(written) => is_within(written)?,
                None => false,
            };
            let called = match token.origin.expansion() {
                Some(expansion) => {
                    if let Some(&called) = call_is_within.get(&expansion) {
                        called
                    } else {
                        let called =
                            is_within(self.parsed.data.provenance.expansions[expansion.0].source)?;
                        call_is_within.insert(expansion, called);
                        called
                    }
                }
                None => false,
            };
            if !written && !called {
                return Ok(false);
            }
        }
        Ok(true)
    }
}

fn push_virtual_range(ranges: &mut Vec<TextRange>, range: TextRange) {
    if let Some(previous) = ranges.last_mut()
        && previous.end() >= range.start()
    {
        *previous = TextRange::new(previous.start(), previous.end().max(range.end()));
        return;
    }
    ranges.push(range);
}

#[cfg(test)]
mod tests;
