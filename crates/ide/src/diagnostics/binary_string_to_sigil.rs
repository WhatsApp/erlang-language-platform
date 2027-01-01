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
use elp_syntax::AstNode;
use elp_syntax::algo::find_node_at_range;
use elp_syntax::ast;
use elp_syntax::unescape::unescape_string;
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
        let file = ctx.sema.parse(matched.range.file_id);
        let binary = find_node_at_range::<ast::Binary>(file.value.syntax(), matched.range.range)?;
        if binary.syntax().text_range() != matched.range.range {
            return None;
        }
        let mut elements = binary.elements();
        let segment = elements.next()?;
        if elements.next().is_some() || segment.size().is_some() {
            return None;
        }
        let ast::BitExpr::ExprMax(ast::ExprMax::String(literal)) = segment.element()? else {
            return None;
        };
        let src = literal.text();
        if !src.starts_with('"') || !src.ends_with('"') || src.contains('\n') {
            return None;
        }

        let decoded = unescape_string(&src)?;
        match segment.types() {
            // Untyped segments store each character in one byte; sigils use UTF-8.
            None if decoded.is_ascii() => Some(true),
            Some(types) => {
                let mut types = types.types();
                (types.next()?.to_string() == "utf8" && types.next().is_none()).then_some(true)
            }
            _ => None,
        }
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
    fn ignores_binary_string_with_backslash_escaped_non_ascii_character() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"\é">>.
            "#,
        )
    }

    #[test]
    fn ignores_other_binary_segment_forms() {
        check_diagnostics(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> {<<"hello"/utf16>>, <<"a":8>>, <<"a", "b"/utf8>>, <<"a" "b"/utf8>>}.
            "#,
        )
    }

    #[test]
    fn fixes_binary_string_with_utf8_segment() {
        check_fix(
            r#"
         //- /src/binary_string_to_sigil.erl
         -module(binary_string_to_sigil).

         fn() -> <<"~åéîøü\x{1f600}\é"/utf8>>.
            "#,
            expect![[r#"
         -module(binary_string_to_sigil).

         fn() -> ~"åéîøü\x{1f600}\é".
            "#]],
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
