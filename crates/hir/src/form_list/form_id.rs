/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! `FormId` allows to create stable IDs for forms in a file.
//!
//! Specifically, it uses the sequential position of the form in the file
//! as the ID. That way, ids don't change unless the set of forms itself changes.

use std::any::type_name;
use std::fmt;
use std::hash::Hash;
use std::hash::Hasher;
use std::marker::PhantomData;

use elp_base_db::FileId;
use elp_base_db::RootQueryDb;
use elp_syntax::AstNode;
use elp_syntax::SyntaxKind;
use elp_syntax::SyntaxNode;
use elp_syntax::SyntaxNodePtr;
use elp_syntax::TextRange;
use elp_syntax::ast;
use fxhash::FxHashMap;

use super::FormIdx;

#[derive(Copy, Clone, PartialEq, Eq, Hash, Debug)]
struct RawId(u32);

/// `FormId` points to an AST node encoding type & position of the node.
/// Use `FormId::get()` to reconstitute the AST node
pub struct FormId<N> {
    raw: RawId,
    _ty: PhantomData<fn() -> N>,
}

impl<N> Clone for FormId<N> {
    fn clone(&self) -> FormId<N> {
        *self
    }
}
impl<N> Copy for FormId<N> {}

impl<N> PartialEq for FormId<N> {
    fn eq(&self, other: &Self) -> bool {
        self.raw == other.raw
    }
}
impl<N> Eq for FormId<N> {}
impl<N> Hash for FormId<N> {
    fn hash<H: Hasher>(&self, hasher: &mut H) {
        self.raw.hash(hasher);
    }
}

impl<N> fmt::Debug for FormId<N> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "FormId::<{}>({})", type_name::<N>(), self.raw.0)
    }
}

impl<N> FormId<N> {
    pub(crate) fn at_index(index: usize) -> Self {
        Self {
            raw: RawId(index.try_into().expect("form count fits in u32")),
            _ty: PhantomData,
        }
    }

    /// Returns this form's zero-based position in its source file.
    pub fn index(self) -> usize {
        self.raw.0 as usize
    }
}

impl<N: AstNode> FormId<N> {
    pub fn get(&self, source_file: &ast::SourceFile) -> N {
        source_file
            .forms()
            .nth(self.raw.0 as usize)
            .and_then(|form| N::cast(form.syntax().clone()))
            .expect("form at index should exist and cast successfully")
    }

    pub fn get_ast(&self, db: &dyn RootQueryDb, file_id: FileId) -> N {
        let pointers = db.file_form_pointers(file_id);
        self.to_node(&pointers, &db.parse(file_id).syntax_node())
    }

    pub(crate) fn to_node(&self, pointers: &[SyntaxNodePtr], root: &SyntaxNode) -> N {
        let pointer = pointers
            .get(self.index())
            .expect("form at index should exist");
        N::cast(pointer.to_node(root)).expect("form at index should cast successfully")
    }

    pub fn range(&self, db: &dyn RootQueryDb, file_id: FileId) -> TextRange {
        db.file_form_pointers(file_id)[self.index()].range()
    }
}

impl<T: Into<ast::Form>> FormId<T> {
    pub fn upcast(self) -> FormId<ast::Form> {
        FormId {
            raw: self.raw,
            _ty: PhantomData,
        }
    }
}

/// Physical form ordinals and current pointers, paired with their source form list.
#[derive(Debug, Default, Clone, Eq, PartialEq)]
pub struct FormIdMap {
    arena: FxHashMap<SyntaxNodePtr, RawId>,
    source: Vec<(SyntaxNodePtr, SyntaxKind, Option<FormIdx>)>,
}

impl FormIdMap {
    pub fn from_source_file(source_file: &ast::SourceFile) -> Self {
        let mut map = Self::default();
        for (id, form) in source_file.forms().enumerate() {
            let ptr = SyntaxNodePtr::new(form.syntax());
            let raw_id = RawId(id.try_into().expect("form count fits in u32"));
            map.arena.insert(ptr, raw_id);
            map.source.push((ptr, form.syntax().kind(), None));
        }
        map
    }

    /// Enumerates all castable recovered forms, including forms skipped by lowering.
    pub fn forms(&self) -> impl Iterator<Item = FormId<ast::Form>> + '_ {
        (0..self.source.len()).map(FormId::at_index)
    }

    /// Returns the range in the parse paired with this map.
    pub fn range(&self, id: FormId<ast::Form>) -> Option<TextRange> {
        self.source.get(id.index()).map(|(ptr, _, _)| ptr.range())
    }

    /// Returns the recovered physical syntax kind, not an expanded form kind.
    pub fn kind(&self, id: FormId<ast::Form>) -> Option<SyntaxKind> {
        self.source.get(id.index()).map(|(_, kind, _)| *kind)
    }

    /// Returns the corresponding typed record in the paired list, if extracted.
    pub fn lowered_form(&self, id: FormId<ast::Form>) -> Option<FormIdx> {
        self.source.get(id.index()).and_then(|(_, _, idx)| *idx)
    }

    /// Finds a physical ordinal by its current source pointer.
    pub fn find_form<N: AstNode>(&self, node: &N) -> Option<FormId<N>> {
        self.arena
            .get(&SyntaxNodePtr::new(node.syntax()))
            .map(|raw| FormId {
                raw: *raw,
                _ty: PhantomData,
            })
    }

    pub(super) fn set_lowered(&mut self, form: &ast::Form, idx: FormIdx) {
        let id = self.get_id(form);
        self.source[id.index()].2 = Some(idx);
    }

    pub fn get_id<N: AstNode>(&self, node: &N) -> FormId<N> {
        let raw_id = self
            .arena
            .get(&SyntaxNodePtr::new(node.syntax()))
            .expect("node should be in FormIdMap");
        FormId {
            raw: *raw_id,
            _ty: PhantomData,
        }
    }
}
