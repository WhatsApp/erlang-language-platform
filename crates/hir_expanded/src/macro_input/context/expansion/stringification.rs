/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Token spelling used by `expand_macro/4`, `stringify/2` and `token_src/1`
//! in `erlang_service/src/elp_epp.erl`. Keep the cases here in sync with
//! `elp_scan.erl` and with the OTP release used by the Erlang service.
//!
//! OTP 29 references: [`io_lib:write_string/1`, `write_char/1` and
//! `write_atom_as_latin1/1`](https://github.com/erlang/otp/blob/OTP-29.0/lib/stdlib/src/io_lib.erl),
//! [`io_lib_format:fwrite_g/1`](https://github.com/erlang/otp/blob/OTP-29.0/lib/stdlib/src/io_lib_format.erl),
//! and [`erl_scan:reserved_word/1`](https://github.com/erlang/otp/blob/OTP-29.0/lib/stdlib/src/erl_scan.erl).

use elp_syntax::SyntaxKind;
use elp_syntax::unescape;
use hir::quote::atom_needs_escape;
use num_bigint::BigUint;

use crate::macro_input::MacroTokenLike;

pub(super) fn stringify<T: MacroTokenLike>(tokens: &[T]) -> String {
    let text = tokens
        .iter()
        .filter(|token| !token.kind().is_trivia())
        .map(|token| token_spelling(token.kind(), token.text()))
        .collect::<Vec<_>>()
        .join(" ");
    quote_string(&text)
}

fn token_spelling(kind: SyntaxKind, text: &str) -> String {
    match kind {
        SyntaxKind::ATOM => unescape::unescape_string(text)
            .map(|text| atom_spelling(&text))
            .unwrap_or_else(|| text.to_owned()),
        SyntaxKind::STRING => string_spelling(text).unwrap_or_else(|| text.to_owned()),
        SyntaxKind::CHAR => char_spelling(text).unwrap_or_else(|| text.to_owned()),
        SyntaxKind::INTEGER => integer_spelling(text).unwrap_or_else(|| text.to_owned()),
        SyntaxKind::FLOAT => float_spelling(text).unwrap_or_else(|| text.to_owned()),
        _ => text.to_owned(),
    }
}

fn string_spelling(text: &str) -> Option<String> {
    if text.starts_with('"') && !text.starts_with("\"\"\"") {
        return Some(quote_string(&unescape::unescape_string(text)?));
    }
    let (sigil, literal) = match text.strip_prefix('~') {
        Some(text) => {
            let end = text.find(|character: char| !character.is_ascii_alphanumeric())?;
            (Some(&text[..end]), &text[end..])
        }
        None => (None, text),
    };
    let contents = if literal.starts_with("\"\"\"") {
        let contents = triple_quoted_contents(literal)?;
        if matches!(sigil, Some("b" | "s")) {
            unescape::unescape_string(&format!("\"{contents}\""))?.into_owned()
        } else {
            contents
        }
    } else if matches!(sigil, Some("B" | "S")) {
        literal.get(1..literal.len().checked_sub(1)?)?.to_owned()
    } else {
        unescape::unescape_string(&format!(
            "\"{}\"",
            literal.get(1..literal.len().checked_sub(1)?)?
        ))?
        .into_owned()
    };
    let quoted = quote_string(&contents);
    // `elp_scan:scan_sigil_prefix/5` and `scan_sigil_suffix/5` emit separate
    // tokens around the string. The syntax token includes both delimiters,
    // and an omitted suffix corresponds to the empty list.
    Some(match sigil {
        Some(sigil) => format!("{} {quoted} []", atom_spelling(sigil)),
        None => quoted,
    })
}

// `elp_scan:scan_tqstring_finish/5` takes indentation from the closing line
// and keeps line endings inside the string.
fn triple_quoted_contents(literal: &str) -> Option<String> {
    let delimiter = &literal[..literal.bytes().take_while(|&byte| byte == b'"').count()];
    let (opening, lines) = literal.strip_prefix(delimiter)?.split_once('\n')?;
    let lines = lines.strip_suffix(delimiter)?;
    let (body, closing) = lines.rsplit_once('\n').unwrap_or(("", lines));
    if !opening.trim().is_empty() || !closing.trim().is_empty() {
        return None;
    }
    let mut content = String::new();
    for line in body
        .strip_suffix('\r')
        .unwrap_or(body)
        .split_inclusive('\n')
    {
        content.push_str(if matches!(line, "\n" | "\r\n") {
            line
        } else {
            line.strip_prefix(closing)?
        });
    }
    Some(content)
}

pub(super) fn quote_string(raw: &str) -> String {
    let mut quoted = String::from("\"");
    for character in raw.chars() {
        match character {
            '"' => quoted.push_str(r#"\""#),
            _ => push_escaped(&mut quoted, character, false),
        }
    }
    quoted.push('"');
    quoted
}

pub(super) fn atom_spelling(text: &str) -> String {
    // `io_lib` asks `erl_scan:reserved_word/1`, which includes the enabled
    // feature keywords. OTP 29 enables `maybe_expr` permanently.
    if !matches!(text, "maybe" | "else") && !atom_needs_escape(text) {
        return text.to_owned();
    }
    let mut quoted = String::from("'");
    for character in text.chars() {
        if character == '\'' {
            quoted.push_str(r"\'");
        } else {
            push_escaped(&mut quoted, character, true);
        }
    }
    quoted.push('\'');
    quoted
}

fn push_escaped(out: &mut String, character: char, latin1: bool) {
    let escape = match character {
        '\n' => r"\n",
        '\t' => r"\t",
        '\r' => r"\r",
        '\x0B' => r"\v",
        '\x08' => r"\b",
        '\x0C' => r"\f",
        '\x1B' => r"\e",
        '\x7F' => r"\d",
        '\\' => r"\\",
        _ if character < ' ' || ('\u{80}'..'\u{a0}').contains(&character) => {
            out.push_str(&format!(r"\{:03o}", u32::from(character)));
            return;
        }
        _ if latin1 && character > '\u{ff}' => {
            out.push_str(&format!(r"\x{{{:X}}}", u32::from(character)));
            return;
        }
        _ => {
            out.push(character);
            return;
        }
    };
    out.push_str(escape);
}

fn char_spelling(text: &str) -> Option<String> {
    let character = unescape::unescape_string(text)?.chars().next()?;
    if character == ' ' {
        return Some(r"$\s".to_owned());
    }
    let mut spelling = String::from("$");
    push_escaped(&mut spelling, character, false);
    Some(spelling)
}

fn integer_spelling(text: &str) -> Option<String> {
    let text = text.replace('_', "");
    let (base, digits) = literal_base(&text)?;
    Some(BigUint::parse_bytes(digits.as_bytes(), base)?.to_str_radix(10))
}

fn literal_base(text: &str) -> Option<(u32, &str)> {
    let Some((base, digits)) = text.split_once('#') else {
        return Some((10, text));
    };
    let base = base.parse().ok()?;
    (2..=36).contains(&base).then_some((base, digits))
}

fn float_spelling(text: &str) -> Option<String> {
    let text = text.replace('_', "");
    let (base, digits) = literal_base(&text)?;
    let value = if base == 10 {
        digits.replace('#', "").parse::<f64>().ok()?
    } else {
        based_float(base, digits)?
    };
    if !value.is_finite() {
        return None;
    }
    Some(short_float(value))
}

fn short_float(value: f64) -> String {
    // `fwrite_g/1` uses `float_to_list(Float, [short])`. Choose a shortest
    // round-trip significand with nearest-even ties, as OTP does.
    let mut buffer = ryu::Buffer::new();
    let shortest = buffer.format_finite(value);
    let (sign, shortest) = shortest
        .strip_prefix('-')
        .map_or(("", shortest), |s| ("-", s));
    let (mantissa, exponent) = shortest.split_once('e').map_or((shortest, 0), |(m, e)| {
        (m, e.parse::<i32>().expect("Ryu emits a valid exponent"))
    });
    let (whole, fraction) = mantissa.split_once('.').unwrap_or((mantissa, ""));
    let digits = [whole, fraction].concat();
    let significant = digits.trim_start_matches('0');
    if significant.is_empty() {
        return format!("{sign}0.0");
    }

    let point = whole.len() as i32 + exponent - (digits.len() - significant.len()) as i32;
    let significant = significant.trim_end_matches('0');
    let (leading, fraction) = significant.split_at(1);
    let fraction = if fraction.is_empty() { "0" } else { fraction };
    let scientific = format!("{sign}{leading}.{fraction}e{}", point - 1);
    if value.abs() >= 9_007_199_254_740_992.0 {
        return scientific;
    }

    let fixed = if point <= 0 {
        format!("{sign}0.{}{significant}", "0".repeat((-point) as usize))
    } else {
        let point = point as usize;
        if point >= significant.len() {
            format!(
                "{sign}{significant}{}.0",
                "0".repeat(point - significant.len())
            )
        } else {
            let (whole, fraction) = significant.split_at(point);
            format!("{sign}{whole}.{fraction}")
        }
    };

    // Below 2^53 OTP prefers fixed notation on a tie in length.
    if fixed.len() <= scientific.len() {
        fixed
    } else {
        scientific
    }
}

// `elp_scan:based_float_end/9` converts a non-decimal significand to an
// integer, then scales it with `math:pow/2`.
fn based_float(base: u32, digits: &str) -> Option<f64> {
    let (significand, exponent) = match digits.split_once('#') {
        Some((significand, exponent)) => (
            significand,
            exponent.strip_prefix(['e', 'E'])?.parse::<i64>().ok()?,
        ),
        None => (digits, 0),
    };
    let (whole, fraction) = significand.split_once('.')?;
    let fraction = fraction.trim_end_matches('0');
    let fraction = if fraction.is_empty() { "0" } else { fraction };
    let integer = BigUint::parse_bytes(format!("{whole}{fraction}").as_bytes(), base)?;
    let integer = integer.to_str_radix(10).parse::<f64>().ok()?;
    let exponent = exponent as f64 - fraction.len() as f64;
    Some(integer * f64::from(base).powf(exponent))
}
