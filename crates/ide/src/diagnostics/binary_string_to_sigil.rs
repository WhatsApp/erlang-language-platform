/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Lint: binary_string_to_sigil
//!
//! Warn on code of the form `<<"bar">>` and suggest `~"bar"` (Erlang sigil syntax)

use std::sync::LazyLock;

use elp_ide_assists::Assist;
use elp_ide_db::DiagnosticCode;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::source_change::SourceChangeBuilder;
use hir::Semantic;
use hir::Strategy;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;

use crate::diagnostics::Linter;
use crate::diagnostics::LinterContext;
use crate::diagnostics::Severity;
use crate::diagnostics::SsrPatternsLinter;
use crate::fix;

pub(crate) struct BinaryStringToSigilLinter;

impl Linter for BinaryStringToSigilLinter {
    fn id(&self) -> DiagnosticCode {
        DiagnosticCode::BinaryStringToSigil
    }

    fn description(&self) -> &'static str {
        "Binary string can be written using sigil syntax."
    }

    fn severity(&self, _sema: &Semantic, _file_id: FileId) -> Severity {
        Severity::WeakWarning
    }

    fn is_enabled(&self) -> bool {
        false
    }
}

impl SsrPatternsLinter for BinaryStringToSigilLinter {
    type Context = ();

    fn patterns(&self) -> &'static [(String, Self::Context)] {
        static PATTERNS: LazyLock<Vec<(String, ())>> =
            LazyLock::new(|| vec![(format!("ssr: <<{STRING_CONTENT_VAR}>>."), ())]);

        &PATTERNS
    }

    fn is_match_valid(
        &self,
        _context: &Self::Context,
        matched: &elp_ide_ssr::Match,
        ctx: &LinterContext,
    ) -> Option<bool> {
        let string_content_match_src = matched.placeholder_text(ctx.sema, STRING_CONTENT_VAR)?;
        // Ignore multi-line binary strings
        if string_content_match_src.contains('\n') {
            return None;
        }
        // Only process a single string literal whose characters are all ASCII:
        // anything else would not be preserved by the sigil rewrite.
        if !is_single_ascii_string_literal(&string_content_match_src) {
            return None;
        }
        Some(true)
    }

    fn fixes(
        &self,
        _context: &Self::Context,
        matched: &elp_ide_ssr::Match,
        ctx: &LinterContext,
    ) -> Option<Vec<Assist>> {
        let string_content_match_src = matched.placeholder_text(ctx.sema, STRING_CONTENT_VAR)?;
        let mut builder = SourceChangeBuilder::new(matched.range.file_id);
        let sigil_string = format!("~{string_content_match_src}");
        let binary_string_range = matched.range.range;
        builder.replace(binary_string_range, sigil_string);
        let fixes = vec![fix(
            "binary_string_to_sigil",
            "Convert to sigil syntax",
            builder.finish(),
            binary_string_range,
        )];
        Some(fixes)
    }

    fn strategy(&self) -> Strategy {
        Strategy {
            macros: MacroStrategy::DoNotExpand,
            parens: ParenStrategy::InvisibleParens,
        }
    }
}

pub(crate) static LINTER: BinaryStringToSigilLinter = BinaryStringToSigilLinter;

/// Returns true if `src` is exactly one string literal (e.g. `"foo"`) and every
/// character it denotes, including escaped ones, is ASCII.
///
/// In `<<"...">>` each character is stored as a single Latin-1 byte, while
/// `~"..."` is UTF-8 encoded, so characters above 127 (such as `\xca` or `é`)
/// would produce a different binary after the rewrite. Text made of several
/// literals or containing a macro, such as `"" ?PREFIX "-x"`, cannot be turned
/// into a single sigil string either.
fn is_single_ascii_string_literal(src: &str) -> bool {
    let Some(inner) = src
        .strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
    else {
        return false;
    };
    let mut chars = inner.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            // An unescaped quote ends the first literal before the end of `src`.
            '"' => return false,
            '\\' => {
                let value = match chars.next() {
                    Some('x') => {
                        let mut digits = String::new();
                        if chars.next_if_eq(&'{').is_some() {
                            while let Some(d) = chars.next_if(|d| *d != '}') {
                                digits.push(d);
                            }
                            if chars.next_if_eq(&'}').is_none() {
                                return false;
                            }
                        } else {
                            while digits.len() < 2 {
                                match chars.next_if(|d| d.is_ascii_hexdigit()) {
                                    Some(d) => digits.push(d),
                                    None => break,
                                }
                            }
                        }
                        u32::from_str_radix(&digits, 16).ok()
                    }
                    Some(d @ '0'..='7') => {
                        let mut digits = String::from(d);
                        while digits.len() < 3 {
                            match chars.next_if(|d| ('0'..='7').contains(d)) {
                                Some(d) => digits.push(d),
                                None => break,
                            }
                        }
                        u32::from_str_radix(&digits, 8).ok()
                    }
                    Some(_) => Some(0),
                    None => None,
                };
                match value {
                    Some(v) if v <= 0x7f => {}
                    _ => return false,
                }
            }
            c if !c.is_ascii() => return false,
            _ => {}
        }
    }
    true
}

static STRING_CONTENT_VAR: &str = "_@StringContent";

#[cfg(test)]
mod tests {

    use expect_test::Expect;
    use expect_test::expect;

    use crate::diagnostics::Diagnostic;
    use crate::diagnostics::DiagnosticCode;
    use crate::diagnostics::DiagnosticsConfig;
    use crate::tests;

    fn filter(d: &Diagnostic) -> bool {
        d.code == DiagnosticCode::BinaryStringToSigil
    }

    #[track_caller]
    fn check_diagnostics(fixture: &str) {
        let config = DiagnosticsConfig::default().enable(DiagnosticCode::BinaryStringToSigil);
        tests::check_filtered_diagnostics_with_config(config, &vec![], fixture, &filter)
    }

    #[track_caller]
    fn check_fix(fixture_before: &str, fixture_after: Expect) {
        let config = DiagnosticsConfig::default().enable(DiagnosticCode::BinaryStringToSigil);
        tests::check_fix_with_config(config, fixture_before, fixture_after)
    }

    #[test]
    fn detects_binary_string() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"hello">>.
         %%      ^^^^^^^^^^^ weak: W0051: Binary string can be written using sigil syntax.
         %%                | 💡 Convert to sigil syntax
         %%                | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn ignores_binary_string_in_macro() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         -define(HELLO, <<"hello">>).
         fn() -> ?HELLO.
            "#,
        )
    }

    #[test]
    fn ignores_non_binary_string() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn(X) -> <<X>>.
            "#,
        )
    }

    #[test]
    fn ignores_binary_sigil_string() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() ->
             ~"monkey ~2..0b\n",
             ~b"monkey ~2..0b\n".
            "#,
        )
    }

    #[test]
    fn ignores_multi_line_binary_string() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"Hello everyone! "
                   "Nice to meet you?">>.
            "#,
        )
    }

    #[test]
    fn ignores_binary_string_with_non_ascii_escapes() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> {<<"\xca\xfe">>, <<"\x{e9}">>, <<"\351">>}.
            "#,
        )
    }

    #[test]
    fn ignores_binary_string_with_non_ascii_characters() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"café">>.
            "#,
        )
    }

    #[test]
    fn ignores_binary_string_with_macro_interpolation() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         -define(PREFIX, "prefix").
         fn() -> <<"" ?PREFIX "-and-then">>.
            "#,
        )
    }

    #[test]
    fn ignores_adjacent_string_literals() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"hello " "world">>.
            "#,
        )
    }

    #[test]
    fn detects_binary_string_with_ascii_escapes() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"\x41\101\n">>.
         %%      ^^^^^^^^^^^^^^^^ weak: W0051: Binary string can be written using sigil syntax.
         %%                     | 💡 Convert to sigil syntax
         %%                     | 💡 <suppression>
            "#,
        )
    }

    #[test]
    fn fixes_binary_string_to_sigil() {
        check_fix(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"he~llo">>.
            "#,
            expect![[r#"
         -module(binary_string_to_sigil).

         fn() -> ~"hello".
            "#]],
        )
    }

    #[test]
    fn fixes_binary_string_with_escapes() {
        check_fix(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"hel~lo \"world\"">>.
            "#,
            expect![[r#"
         -module(binary_string_to_sigil).

         fn() -> ~"hello \"world\"".
            "#]],
        )
    }

    // T259230183: W0051 must fire inside a map inside a macro argument.
    // The `:=` map field used to be dropped during HIR lowering for `Expr::Map`,
    // hiding `<<"foo">>` from the SSR fold.
    #[test]
    fn detects_binary_string_in_map_in_assert_match() {
        check_diagnostics(
            r#"
         //- /assert/include/assert.hrl app:assert include_path:/assert/include
         -define(assertMatch(Guard, Expr),
             ((fun () ->
                 case (Expr) of
                     Guard -> ok;
                     _ -> erlang:error({assertMatch_failed})
                 end
              end)())).

         //- /src/test.erl app:test
         -module(test).
         -include_lib("assert/include/assert.hrl").
         fn(Bar) ->
             ?assertMatch(#{key := <<"foo">>}, Bar).
         %%                        ^^^^^^^^^ weak: W0051: Binary string can be written using sigil syntax.
         %%                                | 💡 Convert to sigil syntax
         %%                                | 💡 <suppression>
            "#,
        )
    }
}
