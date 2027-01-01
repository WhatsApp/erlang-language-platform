/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! First-head function context after ordinary macro expansion.

use hir::NameArity;

use super::*;

pub(super) fn kind(token: &TokenData) -> Option<BuiltInMacro> {
    if token.kind != SyntaxKind::VAR {
        return None;
    }
    let name = Name::resolve(&token.text);
    if name == *known::FUNCTION_NAME {
        Some(BuiltInMacro::FUNCTION_NAME)
    } else if name == *known::FUNCTION_ARITY {
        Some(BuiltInMacro::FUNCTION_ARITY)
    } else {
        None
    }
}

pub(super) fn first_head(tokens: &[TokenData]) -> Option<NameArity> {
    let mut tokens = tokens.iter().filter(|token| !token.kind.is_trivia());
    let name = tokens.next()?;
    if name.kind != SyntaxKind::ATOM || tokens.next()?.kind != SyntaxKind::ANON_LPAREN {
        return None;
    }
    let name = Name::resolve(name.text());
    let mut nesting = 1;
    let mut epp_arity = 0;
    for token in tokens {
        match token.kind {
            SyntaxKind::ANON_COMMA if nesting == 1 => {
                epp_arity += 1;
            }
            SyntaxKind::ANON_LPAREN
            | SyntaxKind::ANON_LBRACK
            | SyntaxKind::ANON_LBRACE
            | SyntaxKind::ANON_LT_LT => {
                nesting += 1;
                if epp_arity == 0 {
                    epp_arity = 1;
                }
            }
            SyntaxKind::ANON_RPAREN
            | SyntaxKind::ANON_RBRACK
            | SyntaxKind::ANON_RRACE
            | SyntaxKind::ANON_GT_GT
                if nesting == 1 =>
            {
                return Some(NameArity::new(name, epp_arity));
            }
            SyntaxKind::ANON_RPAREN
            | SyntaxKind::ANON_RBRACK
            | SyntaxKind::ANON_RRACE
            | SyntaxKind::ANON_GT_GT => {
                nesting -= 1;
            }
            _ => {
                if epp_arity == 0 {
                    epp_arity = 1;
                }
            }
        }
    }
    None
}
