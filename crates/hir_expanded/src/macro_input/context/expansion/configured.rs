/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use super::*;

pub(super) fn tokens(
    db: &dyn RootQueryDb,
    value: &Term,
    expansion: ExpansionIndex,
) -> Result<Vec<TokenData>, ExpansionError> {
    db.unwind_if_revision_cancelled();
    let (kind, text) = match value {
        Term::Atom(atom) => (SyntaxKind::ATOM, stringification::atom_spelling(&atom.name)),
        Term::FixInteger(integer) => (SyntaxKind::INTEGER, integer.value.to_string()),
        Term::BigInteger(integer) => {
            let value = i128::try_from(&integer.value)
                .map_err(|_| ExpansionError::UnsupportedConfiguredValue)?;
            (SyntaxKind::INTEGER, value.to_string())
        }
        _ => return Err(ExpansionError::UnsupportedConfiguredValue),
    };
    Ok(vec![TokenData {
        kind,
        text: SmolStr::new(text),
        source: None,
        origin: Origin::Configured(expansion),
        recursion_parent: Some(expansion),
        membership: MembershipId::default(),
    }])
}
