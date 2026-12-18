/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::collections::BTreeSet;

use elp_ide_db::RootDatabase;
use elp_ide_db::elp_base_db::CURSOR_MARKER;
use elp_ide_db::elp_base_db::FileId;
use elp_ide_db::elp_base_db::FilePosition;
use elp_ide_db::elp_base_db::FileRange;
use elp_ide_db::elp_base_db::RangeOrOffset;
use elp_ide_db::elp_base_db::assert_eq_expected;
use elp_ide_db::elp_base_db::fixture::WithFixture;
use elp_syntax::TextRange;
use expect_test::Expect;
use expect_test::expect;
use hir::AnyExpr;
use hir::AnyExprRef;
use hir::Expr;
use hir::Pat;
use hir::Semantic;
use hir::Strategy;
use hir::fold::MacroStrategy;
use hir::fold::ParenStrategy;

type MatchExpected<'a> = &'a [(&'a str, &'a [(&'a str, &'a [&'a str])])];
type MatchResult = Vec<(String, Vec<(String, Vec<String>)>)>;

use crate::Match;
use crate::MatchFinder;
use crate::SsrRule;
use crate::SsrSearchScope;
use crate::matching::PatternIterator;

#[track_caller]
fn parse_error_text(query: &str) -> String {
    let (db, _file_id) = RootDatabase::with_single_file(query);
    let pattern = SsrRule::parse_str(&db, query);
    format!("{}", pattern.unwrap_err())
}

#[track_caller]
fn parse_good_text(query: &str, expect: Expect) {
    let (db, _file_id) = RootDatabase::with_single_file(query);
    let pattern = SsrRule::parse_str(&db, query);
    let actual = pattern.unwrap().tree_print();
    expect.assert_eq(actual.as_str());
}

#[test]
fn ssr_anonymous_single_occurrences_are_independent_and_uncaptured() {
    assert_matches(
        "ssr: audit:emit(_@_, _@_).",
        "run() -> {audit:emit(first, different), audit:emit(same, same)}.",
        &[
            ("audit:emit(first, different)", &[]),
            ("audit:emit(same, same)", &[]),
        ],
    );
    assert_matches(
        "ssr: {_@_, _@_}.",
        "run({First, Different}) -> ok.",
        &[("{First, Different}", &[])],
    );
}

#[test]
fn ssr_named_single_occurrences_still_enforce_equality() {
    assert_matches(
        "ssr: audit:emit(_@A, _@A).",
        "run() -> {audit:emit(first, different), audit:emit(same, same)}.",
        &[("audit:emit(same, same)", &[("_@A", &["same", "same"])])],
    );
}

#[test]
fn ssr_placeholder_spellings_in_code_are_not_placeholders_in_equivalence() {
    assert_matches(
        "ssr: audit:emit(_@A, _@A).",
        "run() -> {audit:emit(other, _@X), audit:emit(_@X, _@X)}.",
        &[("audit:emit(_@X, _@X)", &[("_@A", &["_@X", "_@X"])])],
    );
    assert_matches(
        "ssr: audit:emit(_@A, _@A).",
        "run() -> {audit:emit(other, '@X'), audit:emit('@X', '@X')}.",
        &[("audit:emit('@X', '@X')", &[("_@A", &["'@X'", "'@X'"])])],
    );
    assert_matches(
        "ssr: foo({_@@A}, {_@@A}).",
        "run() -> {foo({_@X}, {other}), foo({_@X}, {_@X})}.",
        &[("foo({_@X}, {_@X})", &[("_@@A", &["_@X", "_@X"])])],
    );
}

#[test]
fn ssr_pattern_iterator_leaf_agrees_with_new_any_expr() {
    let (db, file_id) = RootDatabase::with_single_file(
        r#"
        -module(leaf).
        -record(rec, {field}).
        -define(M(A), A).
        -type t() :: {integer(), atom()}.
        -foo({a, 1}).
        pats({a, [B | C], <<D/binary>>, -1, E + 1, F = {g}, #rec{field = H},
              #rec.field, #mod:name{k = I}, #{k := J}, ?M(K), (L)}) -> ok.
        exprs(X, R, M) ->
            A = X,
            B = {a, [X | X], <<X/binary>>, -X, X + 1, (X)},
            C = {#rec{field = X}, R#rec{field = X}, #rec.field, R#rec.field},
            D = {#mod:name{k = X}, X#mod:name{k = X}, X#mod:name.k},
            E = {#{k => X}, M#{k := X}, catch X, ?M(X), local(X),
                 [Y || Y <- X]},
            F = begin X end,
            G = if X -> a; true -> b end,
            H = case X of a -> b end,
            I = receive a -> b after 0 -> c end,
            J = try X of a -> b catch _:_ -> c after ok end,
            K = {fun exprs/3, fun(Y) -> Y end},
            L = maybe Y ?= X, Y else _ -> ok end,
            {A, B, C, D, E, F, G, H, I, J, K, L}.
        local(X) -> X.
        "#,
    );
    let sema = Semantic::new(&db);
    let mut items = vec![AnyExpr::Expr(Expr::Missing), AnyExpr::Pat(Pat::Missing)];
    SsrSearchScope::WholeFile(file_id).fold(
        &sema,
        Strategy {
            macros: MacroStrategy::DoNotExpand,
            parens: ParenStrategy::VisibleParens,
        },
        (),
        &mut |(), ctx| items.push(ctx.item),
        &mut |(), _, _| (),
    );
    let mut expr_variants = BTreeSet::new();
    let mut pat_variants = BTreeSet::new();
    let mut saw_type_expr = false;
    let mut saw_term = false;
    for item in &items {
        let item_ref = match item {
            AnyExpr::Expr(expr) => AnyExprRef::Expr(expr),
            AnyExpr::Pat(pat) => AnyExprRef::Pat(pat),
            AnyExpr::TypeExpr(type_expr) => AnyExprRef::TypeExpr(type_expr),
            AnyExpr::Term(term) => AnyExprRef::Term(term),
        };
        match item {
            AnyExpr::Expr(expr) => {
                expr_variants.insert(expr.variant_str());
            }
            AnyExpr::Pat(pat) => {
                pat_variants.insert(pat.variant_str());
            }
            AnyExpr::TypeExpr(_) => {
                saw_type_expr = true;
                assert!(!PatternIterator::is_leaf(&item_ref));
                continue;
            }
            AnyExpr::Term(_) => {
                saw_term = true;
                assert!(!PatternIterator::is_leaf(&item_ref));
                continue;
            }
        }
        assert_eq!(
            PatternIterator::is_leaf(&item_ref),
            matches!(
                PatternIterator::new_any_expr(&item_ref),
                PatternIterator::Leaf
            ),
            "leaf-ness should agree for {}",
            item_ref.variant_str()
        );
    }
    assert!(saw_type_expr, "fixture should contain a type expression");
    assert!(saw_term, "fixture should contain a term");
    assert_eq_expected!(
        BTreeSet::from([
            "::Var",
            "Expr::Binary",
            "Expr::BinaryOp",
            "Expr::Block",
            "Expr::Call",
            "Expr::CaptureFun",
            "Expr::Case",
            "Expr::Catch",
            "Expr::Closure",
            "Expr::Comprehension",
            "Expr::If",
            "Expr::List",
            "Expr::Literal",
            "Expr::MacroCall",
            "Expr::Map",
            "Expr::MapUpdate",
            "Expr::Match",
            "Expr::Maybe",
            "Expr::Missing",
            "Expr::NativeRecord",
            "Expr::NativeRecordField",
            "Expr::NativeRecordUpdate",
            "Expr::Paren",
            "Expr::Receive",
            "Expr::Record",
            "Expr::RecordField",
            "Expr::RecordIndex",
            "Expr::RecordUpdate",
            "Expr::Try",
            "Expr::Tuple",
            "Expr::UnaryOp",
        ]),
        expr_variants
    );
    assert_eq_expected!(
        BTreeSet::from([
            "::Var",
            "Pat::Binary",
            "Pat::BinaryOp",
            "Pat::List",
            "Pat::Literal",
            "Pat::MacroCall",
            "Pat::Map",
            "Pat::Match",
            "Pat::Missing",
            "Pat::NativeRecord",
            "Pat::Paren",
            "Pat::Record",
            "Pat::RecordIndex",
            "Pat::Tuple",
            "Pat::UnaryOp",
        ]),
        pat_variants
    );
}

#[test]
fn ssr_where_rejects_unbound_placeholders_in_all_operands() {
    for condition in [
        "_@Typo == nonexistent",
        "_@Typo =:= nonexistent",
        "_@Typo /= nonexistent",
        "_@Typo =/= nonexistent",
        "is_atom(_@Typo)",
        "is_var(_@Typo)",
        "is_call(_@Typo)",
        "not is_atom((_@Typo))",
        "not (_@Typo == nonexistent)",
        "_@A == _@Typo",
        "nonexistent == _@Typo",
        "is_atom(_@A); is_integer(_@Typo)",
        "is_atom(_@A), is_integer(_@Typo)",
    ] {
        let query = format!("ssr: audit:emit(_@A, _@B) where {condition}.");
        let error = parse_error_text(&query);
        assert!(
            error.contains("`_@Typo` is not bound by the search pattern"),
            "{query}: {error}"
        );
    }
}

#[test]
fn ssr_where_rejects_replacement_only_and_anonymous_bindings() {
    for query in [
        "ssr: f(_@A) ==>> f(_@Typo) where is_atom(_@Typo).",
        "ssr: f(_@_) where is_atom(_@_).",
        "ssr: f(_@A) where '@Typo' == nonexistent.",
        "ssr: f(_@A) where _@A == '@Typo'.",
        "ssr: f(_@A) where is_atom('@Typo').",
    ] {
        let error = parse_error_text(query);
        assert!(
            error.contains("is not bound by the search pattern"),
            "{query}: {error}"
        );
    }
}

#[test]
fn ssr_where_valid_constraints_still_filter_matches() {
    assert_matches(
        "ssr: audit:emit(_@A, _@B) where _@A == first, is_atom(_@B).",
        "run() -> {audit:emit(first, different), audit:emit(same, same)}.",
        &[(
            "audit:emit(first, different)",
            &[("_@A", &["first"]), ("_@B", &["different"])],
        )],
    );
    assert_matches(
        "ssr: audit:emit(_@A, _@B) where _@A == nonexistent.",
        "run() -> {audit:emit(first, different), audit:emit(same, same)}.",
        &[],
    );
}

#[test]
fn ssr_where_accepts_semantic_atom_bindings_including_record_names() {
    assert_matches(
        "ssr: #'@Record'{'@Field' = _@Value} where '@Record' == foo, is_atom('@Field').",
        "run() -> {#foo{key = one}, #bar{key = two}}.",
        &[(
            "#foo{key = one}",
            &[
                ("@Field", &["key"]),
                ("@Record", &["foo"]),
                ("_@Value", &["one"]),
            ],
        )],
    );
    let error = parse_error_text("ssr: #'@Record'{key = _@Value} where _@Record == foo.");
    assert!(
        error.contains("`_@Record` is not bound by the search pattern"),
        "{error}"
    );
}

#[test]
fn parser_empty_query() {
    assert_eq!(parse_error_text(""), "Parse error: Could not lower rule");
}

#[test]
fn parser_basic_query() {
    parse_good_text(
        "ssr: V ==>> V + 1.",
        expect![[r#"

            SsrBody {
                lhs
                    expr
                        Expr<0>:Expr::Var(V)
                    pat
                        Pat<0>:Pat::Var(V)
                rhs
                    Expr<3>:Expr::BinaryOp {
                        lhs
                            Expr<1>:Expr::Var(V)
                        rhs
                            Expr<2>:Literal(Integer(1))
                        op
                            ArithOp(Add),
                    }
                where
            }
        "#]],
    );
}

#[test]
fn parser_basic_query_with_placeholder() {
    parse_good_text(
        "ssr: _@V ==>> _@V + 1.",
        expect![[r#"

            SsrBody {
                lhs
                    expr
                        Expr<0>:Expr::Var(_@V)
                    pat
                        Pat<0>:Pat::Var(_@V)
                rhs
                    Expr<3>:Expr::BinaryOp {
                        lhs
                            Expr<1>:Expr::Var(_@V)
                        rhs
                            Expr<2>:Literal(Integer(1))
                        op
                            ArithOp(Add),
                    }
                where
            }
        "#]],
    );
}

#[test]
fn parser_basic_query_with_cond() {
    parse_good_text(
        "ssr: V ==>> V + 1
              where V == foo
         .
        ",
        expect![[r#"

            SsrBody {
                lhs
                    expr
                        Expr<0>:Expr::Var(V)
                    pat
                        Pat<0>:Pat::Var(V)
                rhs
                    Expr<3>:Expr::BinaryOp {
                        lhs
                            Expr<1>:Expr::Var(V)
                        rhs
                            Expr<2>:Literal(Integer(1))
                        op
                            ArithOp(Add),
                    }
                where
                    guard
                        Expr<6>:Expr::BinaryOp {
                            lhs
                                Expr<4>:Expr::Var(V)
                            rhs
                                Expr<5>:Literal(Atom('foo'))
                            op
                                CompOp(Eq { strict: false, negated: false }),
                        },
            }
        "#]],
    );
}

// ---------------------------------------------------------------------

/// `code` may optionally contain a cursor marker `~`. If it doesn't,
/// then the position will be the start of the file. If there's a
/// second cursor marker, then we'll return a single range.
pub(crate) fn single_file(code: &str) -> (RootDatabase, FilePosition, Vec<FileRange>) {
    let (db, file_id, range_or_offset) = if code.contains(CURSOR_MARKER) {
        RootDatabase::with_range_or_offset(code)
    } else {
        let (db, file_id) = RootDatabase::with_single_file(code);
        (db, file_id, RangeOrOffset::Offset(0.into()))
    };
    let (position, selections) = match range_or_offset {
        RangeOrOffset::Range(range) => (
            FilePosition {
                file_id,
                offset: range.start(),
            },
            vec![FileRange { file_id, range }],
        ),
        RangeOrOffset::Offset(offset) => (FilePosition { file_id, offset }, vec![]),
    };
    (db, position, selections)
}

fn print_match_debug_info(match_finder: &MatchFinder<'_>, file_id: FileId, snippet: &str) {
    let debug_info = match_finder.debug_where_text_equal(file_id, snippet);
    println!(
        "Match debug info: {} nodes had text exactly equal to \"{}\"",
        debug_info.len(),
        snippet
    );
    for (index, d) in debug_info.iter().enumerate() {
        println!("Node #{index}\n{d:#?}\n");
    }
}

/// Get all placeholder information from a match as a sorted list of (name, matched_texts).
/// The list is sorted alphabetically by placeholder name.
fn get_placeholder_info(sema: &Semantic, m: &Match) -> Vec<(String, Vec<String>)> {
    let mut placeholders: Vec<(String, Vec<String>)> = m
        .placeholders_by_var
        .keys()
        .filter_map(|var| {
            let name = var.as_name().to_string();
            let texts = m.placeholder_texts(sema, &name)?;
            Some((name, texts))
        })
        .chain(m.placeholders_by_atom.keys().filter_map(|atom| {
            let name = atom.as_name().to_string();
            let texts = m.placeholder_texts(sema, &name)?;
            Some((name, texts))
        }))
        .collect();
    placeholders.sort_by(|a, b| a.0.cmp(&b.0));
    placeholders
}

#[track_caller]
fn assert_matches(pattern: &str, code: &str, expected: MatchExpected) {
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        pattern,
        code,
        expected,
    );
}

#[track_caller]
fn assert_matches_with_strategy(
    strategy: Strategy,
    pattern: &str,
    code: &str,
    expected: MatchExpected,
) {
    let (db, position, _selections) = single_file(code);
    if !expected.is_empty() && expected[0].0.is_empty() {
        panic!("empty expected string");
    }
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(sema.db, pattern).unwrap();
    let mut match_finder =
        MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(position.file_id));
    match_finder.debug_print = false;
    match_finder.add_search_pattern(pattern);
    let matches = match_finder.matches().flattened();

    // Build actual results as tuples of (matched_text, placeholder_info)
    let actual: MatchResult = matches
        .matches
        .iter()
        .map(|m| {
            let matched_text = m.matched_text(&db);
            let placeholder_info = get_placeholder_info(&sema, m);
            (matched_text, placeholder_info)
        })
        .collect();

    // Convert expected to owned types for comparison
    let expected_owned: MatchResult = expected
        .iter()
        .map(|(text, placeholders)| {
            (
                text.to_string(),
                placeholders
                    .iter()
                    .map(|(name, texts)| {
                        (
                            name.to_string(),
                            texts.iter().map(|t| t.to_string()).collect(),
                        )
                    })
                    .collect(),
            )
        })
        .collect();

    if actual != expected_owned && !expected.is_empty() {
        print_match_debug_info(&match_finder, position.file_id, expected[0].0);
    }
    assert_eq_expected!(expected_owned, actual);
}

#[track_caller]
fn assert_match_placeholder(
    pattern: &str,
    code: &str,
    expected: &[&str],
    placeholder_name: &str,
    expected_val: Expect,
) {
    let (db, position, _selections) = single_file(code);
    if !expected.is_empty() && expected[0].is_empty() {
        panic!("empty expected string");
    }
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(sema.db, pattern).unwrap();
    let mut match_finder = MatchFinder::in_context(
        &sema,
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        SsrSearchScope::WholeFile(position.file_id),
    );
    match_finder.debug_print = false;
    match_finder.add_search_pattern(pattern);
    let matches = match_finder.matches();
    let match0 = &matches.matches[0];
    let placeholder_val = match0.get_placeholder_matches(placeholder_name);
    let matched_strings: Vec<String> = matches
        .flattened()
        .matches
        .iter()
        .map(|m| m.matched_text(&db))
        .collect();
    if matched_strings != expected && !expected.is_empty() {
        print_match_debug_info(&match_finder, position.file_id, expected[0]);
    }
    assert_eq_expected!(expected, matched_strings);
    expected_val.assert_debug_eq(&placeholder_val);
}

// ---------------------------------------------------------------------

#[test]
fn ssr_let_stmt_in_fn_match_1() {
    assert_matches(
        "ssr: _@A = 10.",
        "foo() -> X = 10, X.",
        &[("X = 10", &[("_@A", &["X"])])],
    );
}

#[test]
fn ssr_let_stmt_in_fn_match_2() {
    assert_matches(
        "ssr: _@A = _@B.",
        "foo() -> X = 10, X.",
        &[("X = 10", &[("_@A", &["X"]), ("_@B", &["10"])])],
    );
}

#[test]
fn ssr_block_expr_match_1() {
    assert_matches(
        "ssr: begin _@A = _@B end.",
        "fon() -> begin X = 10 end.",
        &[("begin X = 10 end", &[("_@A", &["X"]), ("_@B", &["10"])])],
    );
}

#[test]
fn ssr_block_expr_match_2() {
    assert_matches(
        "ssr: begin _@A = _@B, _@C end.",
        "foo() -> begin X = 10, X end.",
        &[(
            "begin X = 10, X end",
            &[("_@A", &["X"]), ("_@B", &["10"]), ("_@C", &["X"])],
        )],
    );
}

#[test]
fn ssr_block_expr_match_multiple_statements() {
    assert_matches(
        "ssr: begin _@A = _@B, _@C, _@D end.",
        "foo() -> begin X = 10, Y = 20, Z = X + Y end.",
        &[(
            "begin X = 10, Y = 20, Z = X + Y end",
            &[
                ("_@A", &["X"]),
                ("_@B", &["10"]),
                ("_@C", &["Y = 20"]),
                ("_@D", &["Z = X + Y"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_match_tuple() {
    assert_matches(
        "ssr: {foo, _@A, _@B, _@C, _@D}.",
        "fn() -> X = {foo, a, b, c, d}, X.",
        &[(
            "{foo, a, b, c, d}",
            &[
                ("_@A", &["a"]),
                ("_@B", &["b"]),
                ("_@C", &["c"]),
                ("_@D", &["d"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_match_tuple_nested() {
    assert_matches(
        "ssr: {foo, {foo, 1}}.",
        "fn() -> X = {foo, {foo, 1}}.",
        &[("{foo, {foo, 1}}", &[])],
    );
    assert_matches(
        "ssr: {foo, _@A}.",
        "fn() -> X = {foo, {foo, 1}}.",
        &[
            ("{foo, {foo, 1}}", &[("_@A", &["{foo, 1}"])]),
            ("{foo, 1}", &[("_@A", &["1"])]),
        ],
    );
}

#[test]
fn ssr_record_expr_match() {
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}, X.",
        &[(
            "#foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}",
            &[
                ("_@A", &["a"]),
                ("_@B", &["<<\"blah\">>"]),
                ("_@C", &["{c, d}"]),
            ],
        )],
    );
}

#[test]
fn ssr_record_expr_match_5() {
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #foo{k2 = a, k3 = <<\"blah\">>, k1 = {c, d}}, X.",
        &[(
            "#foo{k2 = a, k3 = <<\"blah\">>, k1 = {c, d}}",
            &[
                ("_@A", &["{c, d}"]),
                ("_@B", &["a"]),
                ("_@C", &["<<\"blah\">>"]),
            ],
        )],
    );
}

#[test]
fn ssr_record_expr_match_6() {
    assert_matches(
        "ssr: #foo{'@K' = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}, X.",
        &[(
            "#foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}",
            &[
                ("@K", &["k1"]),
                ("_@A", &["a"]),
                ("_@B", &["<<\"blah\">>"]),
                ("_@C", &["{c, d}"]),
            ],
        )],
    );
}

#[test]
fn ssr_atom_placeholder_record_name() {
    // Atom placeholder for record name: '@RecName' matches any record name
    assert_matches(
        "ssr: #'@RecName'{k1 = _@A}.",
        "fn() -> X = #foo{k1 = a}, X.",
        &[("#foo{k1 = a}", &[("@RecName", &["foo"]), ("_@A", &["a"])])],
    );
}

#[test]
fn ssr_atom_placeholder_field_name() {
    // Atom placeholder for field name: '@K' matches any field name
    assert_matches(
        "ssr: #foo{'@K' = _@A, k2 = _@B}.",
        "fn() -> X = #foo{k1 = a, k2 = b}, X.",
        &[(
            "#foo{k1 = a, k2 = b}",
            &[("@K", &["k1"]), ("_@A", &["a"]), ("_@B", &["b"])],
        )],
    );
}

#[test]
fn ssr_atom_placeholder_consistency() {
    // Same atom placeholder must match the same name.
    // Each '@N' occurrence gets its own ExprId, so both matches are reported.
    assert_matches(
        "ssr: #'@N'{k1 = #'@N'{k2 = _@V}}.",
        "fn() -> X = #foo{k1 = #foo{k2 = a}}, X.",
        &[(
            "#foo{k1 = #foo{k2 = a}}",
            &[("@N", &["foo", "foo"]), ("_@V", &["a"])],
        )],
    );
    // Different record names should fail consistency
    assert_matches(
        "ssr: #'@N'{k1 = #'@N'{k2 = _@V}}.",
        "fn() -> X = #foo{k1 = #bar{k2 = a}}, X.",
        &[],
    );
}

#[test]
fn ssr_atom_placeholder_distinct_ranges() {
    // Verify that each occurrence of '@N' reports a distinct range
    // corresponding to the actual source location of each matched atom.
    // The two "foo" occurrences should have different source ranges
    // because each atom in the pattern gets its own ExprId.
    assert_match_placeholder(
        "ssr: #'@N'{k1 = #'@N'{k2 = _@V}}.",
        "fn() -> X = #foo{k1 = #foo{k2 = a}}, X.",
        &["#foo{k1 = #foo{k2 = a}}"],
        "@N",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 13..16,
                        },
                        code_id: AnyExprId(
                            Expr(
                                Idx::<Expr>(1),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 23..26,
                        },
                        code_id: AnyExprId(
                            Expr(
                                Idx::<Expr>(2),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    );
}

#[test]
fn ssr_single_capture_reads_text_from_included_macro_definition() {
    assert_matches(
        "ssr: audit:emit(_@Event, _@Payload).",
        r#"
//- /include/audit.hrl include_path:/include
-define(SEND(Payload), audit:emit(header_event, Payload)).
//- /src/m.erl
-module(m).
-include("audit.hrl").
run() -> ~?SEND(payload).
"#,
        &[(
            "?SEND(payload)",
            &[("_@Event", &["header_event"]), ("_@Payload", &["payload"])],
        )],
    );
}

#[test]
fn ssr_atom_placeholder_from_macro() {
    // A macro expanding to a record name should be matched correctly
    // because the ExprId tracks through the macro expansion.
    // The placeholder text is the source text ("?REC"), not the expanded value.
    assert_matches(
        "ssr: #'@N'{k1 = _@V}.",
        "-define(REC, foo).
         fn() -> X = #?REC{k1 = a}, X.",
        &[("#?REC{k1 = a}", &[("@N", &["?REC"]), ("_@V", &["a"])])],
    );
}

#[test]
fn ssr_match_in_later_clause_of_macro_generated_function() {
    assert_matches(
        "ssr: {second, _@X}.",
        "-define(P, p(a) -> {first, 1}; p(b) -> {second, 2}).
         ?P.",
        &[("{second, 2}", &[("_@X", &["2"])])],
    );
}

#[test]
fn ssr_atom_placeholder_separate_namespaces() {
    // '@X' (atom placeholder) and '_@X' (var placeholder) are separate namespaces
    assert_matches(
        "ssr: #'@X'{'@K' = _@X}.",
        "fn() -> X = #foo{k1 = a}, X.",
        &[(
            "#foo{k1 = a}",
            &[("@K", &["k1"]), ("@X", &["foo"]), ("_@X", &["a"])],
        )],
    );
}

#[test]
fn ssr_atom_placeholder_expr_position() {
    // '@X' matching any atom in expression position within a tuple
    assert_matches(
        "ssr: {'@X', _@Y}.",
        "fn() -> X = {foo, bar}, X.",
        &[("{foo, bar}", &[("@X", &["foo"]), ("_@Y", &["bar"])])],
    );
}

#[test]
fn ssr_atom_placeholder_remote_call() {
    // '@M':'@F'(_@A) matching a remote call
    assert_matches(
        "ssr: '@M':'@F'(_@A).",
        "fn() -> X = mymod:myfun(1), X.",
        &[(
            "mymod:myfun(1)",
            &[("@F", &["myfun"]), ("@M", &["mymod"]), ("_@A", &["1"])],
        )],
    );
}

#[test]
fn ssr_record_expr_match_record() {
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #boo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}, X.",
        &[],
    );
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #foo{ka1 = a, ka2 = <<\"blah\">>, ka3 = {c, d}}, X.",
        &[],
    );
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}, X.",
        &[(
            "#foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}",
            &[
                ("_@A", &["a"]),
                ("_@B", &["<<\"blah\">>"]),
                ("_@C", &["{c, d}"]),
            ],
        )],
    );
}

#[test]
fn ssr_record_expr_match_record_subset() {
    // TODO(T256425463): this test should match the record, but currently fails to.
    // We need to extend the syntax to be able to say there are
    // possibly don't care extra fields.
    // Once fixed, the expected result should be:
    // &[(
    //     "#foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}",
    //     &[("_@A", &["a"]), ("_@B", &["<<\"blah\">>"])],
    // )],
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B}.",
        "fn() -> X = #foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}, X.",
        &[],
    );
}

#[test]
fn ssr_record_expr_match_unordered() {
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #foo{k2 = a, k3 = <<\"blah\">>, k1 = {c, d}}, X.",
        &[(
            "#foo{k2 = a, k3 = <<\"blah\">>, k1 = {c, d}}",
            &[
                ("_@A", &["{c, d}"]),
                ("_@B", &["a"]),
                ("_@C", &["<<\"blah\">>"]),
            ],
        )],
    );
}

#[test]
fn ssr_record_expr_match_rhs() {
    assert_matches(
        "ssr: #foo{k1 = 3, k2 = {_@A, _@B}, k3 = _@C}.",
        "fn() -> X = #foo{k1 = a, k3 = <<\"blah\">>, k2 = {c, d}}, X.",
        &[],
    );
    assert_matches(
        "ssr: #foo{k1 = 3, k2 = {_@A, _@B}, k3 = _@C}.",
        "fn() -> X = #foo{k1 = 3, k3 = <<\"blah\">>, k2 = {c, d}}, X.",
        &[(
            "#foo{k1 = 3, k3 = <<\"blah\">>, k2 = {c, d}}",
            &[("_@A", &["c"]), ("_@B", &["d"]), ("_@C", &["<<\"blah\">>"])],
        )],
    );
}

#[test]
fn ssr_expr_match_list() {
    assert_matches(
        "ssr: [ _@A, _@B | _@C].",
        "fn(Y) -> X = [1, 2 | [Y]].",
        &[(
            "[1, 2 | [Y]]",
            &[("_@A", &["1"]), ("_@B", &["2"]), ("_@C", &["[Y]"])],
        )],
    );
}

#[test]
fn ssr_expr_match_list_match_pipe() {
    assert_matches("ssr: [ _@A, _@B | _@C].", "fn(Y) -> X = [1, 2, [Y]].", &[]);
}

#[test]
fn ssr_expr_match_binary() {
    assert_matches(
        "ssr: << _@A, _@B>>.",
        "fn(Y) -> X=1, <<X,Y>>.",
        &[("<<X,Y>>", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
}

#[test]
fn ssr_expr_match_unary_op() {
    assert_matches(
        "ssr: not _@A.",
        "fn(Y) -> not Y.",
        &[("not Y", &[("_@A", &["Y"])])],
    );
    assert_matches("ssr: bnot _@A.", "fn(Y) -> not Y.", &[]);
    assert_matches(
        "ssr: bnot _@A.",
        "fn(Y) -> bnot Y.",
        &[("bnot Y", &[("_@A", &["Y"])])],
    );
    // Note: it is an AST, not textual match
    assert_matches("ssr: + _@A.", "fn(Y) -> +Y.", &[("+Y", &[("_@A", &["Y"])])]);
    assert_matches("ssr: -_@A.", "fn(Y) -> -Y.", &[("-Y", &[("_@A", &["Y"])])]);
}

#[test]
fn ssr_expr_binary_op() {
    assert_matches(
        "ssr: _@A + _@B.",
        "fn(X) -> Y = {X + 1}, Y.",
        &[("X + 1", &[("_@A", &["X"]), ("_@B", &["1"])])],
    );
    assert_matches("ssr: _@A - _@B.", "fn(X) -> Y = {X + 1}, Y.", &[]);
    assert_matches(
        "ssr: _@A and _@B.",
        "fn(X,Y) -> X and Y .",
        &[("X and Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A andalso _@B.",
        "fn(X,Y) -> X andalso Y .",
        &[("X andalso Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A or _@B.",
        "fn(X,Y) -> X or Y .",
        &[("X or Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A orelse _@B.",
        "fn(X,Y) -> X orelse Y .",
        &[("X orelse Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A ! _@B.",
        "fn(X,Y) -> X ! Y .",
        &[("X ! Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A == _@B.",
        "fn(X,Y) -> X == Y .",
        &[("X == Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A /= _@B.",
        "fn(X,Y) -> X /= Y .",
        &[("X /= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A =< _@B.",
        "fn(X,Y) -> X =< Y .",
        &[("X =< Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A  < _@B.",
        "fn(X,Y) -> X  < Y .",
        &[("X  < Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A >= _@B.",
        "fn(X,Y) -> X >= Y .",
        &[("X >= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A >  _@B.",
        "fn(X,Y) -> X >  Y .",
        &[("X >  Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A =:= _@B.",
        "fn(X,Y) -> X =:= Y .",
        &[("X =:= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A =/= _@B.",
        "fn(X,Y) -> X =/= Y .",
        &[("X =/= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A ++ _@B.",
        "fn(X,Y) -> X ++ Y .",
        &[("X ++ Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A -- _@B.",
        "fn(X,Y) -> X -- Y .",
        &[("X -- Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A + _@B.",
        "fn(X,Y) -> X + Y .",
        &[("X + Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A - _@B.",
        "fn(X,Y) -> X - Y .",
        &[("X - Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bor _@B.",
        "fn(X,Y) -> X bor Y .",
        &[("X bor Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bxor _@B.",
        "fn(X,Y) -> X bxor Y .",
        &[("X bxor Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bsl _@B.",
        "fn(X,Y) -> X bsl Y .",
        &[("X bsl Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bsr _@B.",
        "fn(X,Y) -> X bsr Y .",
        &[("X bsr Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A or _@B.",
        "fn(X,Y) -> X or Y .",
        &[("X or Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A / _@B.",
        "fn(X,Y) -> X / Y .",
        &[("X / Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A * _@B.",
        "fn(X,Y) -> X * Y .",
        &[("X * Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A div _@B.",
        "fn(X,Y) -> X div Y .",
        &[("X div Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A rem _@B.",
        "fn(X,Y) -> X rem Y .",
        &[("X rem Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A band _@B.",
        "fn(X,Y) -> X band Y .",
        &[("X band Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A and _@B.",
        "fn(X,Y) -> X and Y .",
        &[("X and Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
}

#[test]
fn ssr_expr_match_record_update() {
    assert_matches(
        "ssr: _@A#a_record{a_field = _@B}.",
        "bar(List) -> XX = 1, List#record{field = XX}.",
        &[],
    );
    assert_matches(
        "ssr: _@A#a_record{field = _@B}.",
        "bar(List) -> XX = 1, List#a_record{field = XX}.",
        &[(
            "List#a_record{field = XX}",
            &[("_@A", &["List"]), ("_@B", &["XX"])],
        )],
    );
}

#[test]
fn ssr_expr_match_record_index() {
    assert_matches(
        "ssr: #a_record.a_field.",
        "bar(List) -> XX = #record.field, XX.",
        &[],
    );
    assert_matches(
        "ssr: #a_record.a_field.",
        "bar(List) -> XX = #a_record.a_field, XX.",
        &[("#a_record.a_field", &[])],
    );
}

#[test]
fn ssr_expr_match_record_field() {
    assert_matches(
        "ssr: _@A#a_record.a_field.",
        "bar(List) -> XX = List#record.field, XX.",
        &[],
    );
    assert_matches(
        "ssr: _@A#record.field.",
        "bar(List) -> XX = List#record.field, XX.",
        &[("List#record.field", &[("_@A", &["List"])])],
    );
}

#[test]
fn ssr_expr_match_map() {
    // Note that the map operation is always Assoc (`=>`), as per the
    // HIR lowering
    assert_matches(
        "ssr: #{ field => _@A }.",
        "bar() -> XX = 1, #{foo => XX}.",
        &[],
    );
    assert_matches(
        "ssr: #{ field => _@A }.",
        "bar() -> XX = 1, #{field => XX}.",
        &[("#{field => XX}", &[("_@A", &["XX"])])],
    );
    assert_matches(
        "ssr: #{ field => _@A, another => _@B }.",
        "bar() -> XX = 1, #{another => 3, field => XX}.",
        &[(
            "#{another => 3, field => XX}",
            &[("_@A", &["XX"]), ("_@B", &["3"])],
        )],
    );
    assert_matches("ssr: #{ }.", "bar() -> #{}.", &[("#{}", &[])]);
}

#[test]
fn ssr_expr_match_map_update() {
    assert_matches(
        "ssr: _@A#{ foo => _@B }.",
        "bar(List) -> XX = 1, List#{foo := XX}.",
        &[],
    );
    assert_matches(
        "ssr: _@A#{ foo => _@B }.",
        "bar(List) -> XX = 1, List#{foo => XX}.",
        &[("List#{foo => XX}", &[("_@A", &["List"]), ("_@B", &["XX"])])],
    );
    assert_matches(
        "ssr: _@A#{ foo => _@B, zz => _@C }.",
        "bar(List) -> XX = 1, List#{zz => 1, foo => XX}.",
        &[(
            "List#{zz => 1, foo => XX}",
            &[("_@A", &["List"]), ("_@B", &["XX"]), ("_@C", &["1"])],
        )],
    );
    assert_matches(
        "ssr: _@A#{ foo => _@B, zz => {_@C} }.",
        "bar(List) -> XX = 1, List#{zz => 1, foo => XX}.",
        &[],
    );
}

#[test]
fn ssr_expr_match_catch() {
    assert_matches(
        "ssr: catch _@A.",
        "bar() -> XX = 1, catch XX.",
        &[("catch XX", &[("_@A", &["XX"])])],
    );
}

#[test]
fn ssr_expr_match_macro_call() {
    // TODO: fails because we do not have a visible macro call in the
    // template, only Missing
    // And it comes down to having some sort of meaningful fold option
    // that gives the surface call, and the expansion. Maybe try both?
    assert_matches_with_strategy(
        // The default, if not given
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "-define(BAR(X), {X}).
         bar() -> ?BAR(4).",
        &[],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::ExpandButIncludeMacroCall,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "bar() -> ?BAR(4).",
        &[("?BAR(4)", &[("_@AA", &["4"])])],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::ExpandButIncludeMacroCall,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "bar() -> ?NOT_BAR(4).",
        &[],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::DoNotExpand,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "-define(BAR(X), {X}).
         bar() -> ?BAR(4).",
        &[("?BAR(4)", &[("_@AA", &["4"])])],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: {_@AA}.",
        "-define(BAR(X), {X}).
         bar() -> ?BAR(4).",
        &[
            ("{X}", &[("_@AA", &["X"])]),
            ("?BAR(4)", &[("_@AA", &["4"])]),
        ],
    );
}

/// Pins current `MacroStrategy::Expand` behaviour around macro
/// references whose definition ELP cannot resolve. When the wrapping
/// macro is defined inline or in a resolved include, the inner call
/// surfaces through the expansion (1 match). When the include is
/// unresolved, the entire macro-call subtree is silently dropped and
/// the inner call is invisible (0 matches). The unresolved case is a
/// known shortcoming and should ultimately match the resolved cases.
#[test]
fn ssr_expand_unresolved_macro_drops_inner_call() {
    fn count_matches_in_main(fixture: &str, pattern: &str) -> usize {
        let (db, files, _) = RootDatabase::with_many_files(fixture);
        let main = files[0];
        let sema = Semantic::new(&db);
        let pattern = SsrRule::parse_str(sema.db, pattern).unwrap();
        let strategy = Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        };
        let mut mf = MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(main));
        mf.add_search_pattern(pattern);
        mf.matches().flattened().matches.len()
    }

    // Inline define: call surfaces through the expansion.
    let inline = count_matches_in_main(
        r#"
//- /src/main.erl
-define(WRAP(BoolExpr),
    case (BoolExpr) of
        true -> ok;
        _ -> erlang:error(assertion_failed)
    end).
bar() -> ?WRAP(f(1, 2, 3)).
"#,
        "ssr: f(_@A, _@B, _@C).",
    );
    assert_eq_expected!(1, inline);

    // Resolved include: same shape, definition in an `.hrl` on the
    // include path. Still 1.
    let from_hrl_resolved = count_matches_in_main(
        r#"
//- /src/main.erl include_path:/include
-include("wrap.hrl").
bar() -> ?WRAP(f(1, 2, 3)).
//- /include/wrap.hrl
-define(WRAP(BoolExpr),
    case (BoolExpr) of
        true -> ok;
        _ -> erlang:error(assertion_failed)
    end).
"#,
        "ssr: f(_@A, _@B, _@C).",
    );
    assert_eq_expected!(1, from_hrl_resolved);

    // Unresolved include: ELP cannot see the macro definition; the
    // entire `?WRAP(...)` subtree is dropped from the fold and the
    // inner call is invisible. Today 0; once the underlying issue is
    // addressed this should also be 1.
    let from_unresolved = count_matches_in_main(
        r#"
//- /src/main.erl
-include("missing.hrl").
bar() -> ?WRAP(f(1, 2, 3)).
"#,
        "ssr: f(_@A, _@B, _@C).",
    );
    assert_eq_expected!(0, from_unresolved);
}

#[test]
fn ssr_expr_list_comprehension() {
    assert_matches(
        "ssr: [XX || XX <- _@List, _@Cond].",
        "bar() -> XX = 1, [XX || XX <- List, XX >= 5].",
        &[(
            "[XX || XX <- List, XX >= 5]",
            &[("_@Cond", &["XX >= 5"]), ("_@List", &["List"])],
        )],
    );
    assert_matches(
        "ssr: [XX || XX <:- _@List, _@Cond].",
        "bar() -> XX = 1, [XX || XX <:- List, XX >= 5].",
        &[(
            "[XX || XX <:- List, XX >= 5]",
            &[("_@Cond", &["XX >= 5"]), ("_@List", &["List"])],
        )],
    );
}

#[test]
fn ssr_expr_list_comprehension_binary_generator_pattern() {
    assert_matches(
        "ssr: <<XX || XX <= _@List, _@Cond>>.",
        "bar() -> XX = 1, [XX || XX <- List, XX >= 5].",
        &[],
    );
    assert_matches(
        "ssr: <<XX || XX <:= _@List, _@Cond>>.",
        "bar() -> XX = 1, [XX || XX <- List, XX >= 5].",
        &[],
    );
}

#[test]
fn ssr_expr_list_comprehension_binary() {
    assert_matches(
        "ssr: <<XX || XX <= _@List>>.",
        "bar(List) -> XX = 1, <<XX || XX <= List>>.",
        &[("<<XX || XX <= List>>", &[("_@List", &["List"])])],
    );
    assert_matches(
        "ssr: <<XX || XX <:= _@List>>.",
        "bar(List) -> XX = 1, <<XX || XX <:= List>>.",
        &[("<<XX || XX <:= List>>", &[("_@List", &["List"])])],
    );
}

#[test]
fn ssr_expr_comprehension_brackets_must_agree() {
    // Same generator either side, so only the builder tells the two apart.
    assert_matches(
        "ssr: [XX || XX <- _@List].",
        "bar(List) -> << XX || XX <- List >>.",
        &[],
    );
    assert_matches(
        "ssr: << XX || XX <- _@List >>.",
        "bar(List) -> [XX || XX <- List].",
        &[],
    );
}

#[test]
fn ssr_expr_multi_template_list_does_not_match_map_comprehension() {
    // Both builders contribute two sub-ids and both generators are list
    // generators, so the brackets are the only difference.
    assert_matches(
        "ssr: [_@A, _@B || XX <- _@List].",
        "bar(List) -> #{XX => 1 || XX <- List}.",
        &[],
    );
    assert_matches(
        "ssr: #{_@K => _@V || XX <- _@List}.",
        "bar(List) -> [XX, 1 || XX <- List].",
        &[],
    );
}

#[test]
fn ssr_expr_map_comprehension() {
    assert_matches(
        "ssr: #{_@K => _@V || _@K := _@V <- _@Map}.",
        "bar(Map) -> #{ K => V || K := V <- Map}.",
        &[(
            "#{ K => V || K := V <- Map}",
            &[
                ("_@K", &["K", "K"]),
                ("_@Map", &["Map"]),
                ("_@V", &["V", "V"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #{_@K => _@V || _@K := _@V <:- _@Map}.",
        "bar(Map) -> #{ K => V || K := V <:- Map}.",
        &[(
            "#{ K => V || K := V <:- Map}",
            &[
                ("_@K", &["K", "K"]),
                ("_@Map", &["Map"]),
                ("_@V", &["V", "V"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_multi_template_list_comprehension() {
    // Multi-template: [X, Y || X <- Xs]
    assert_matches(
        "ssr: [_@A, _@B || X <- _@List].",
        "bar(Xs) -> [X + 1, X + 2 || X <- Xs].",
        &[(
            "[X + 1, X + 2 || X <- Xs]",
            &[
                ("_@A", &["X + 1"]),
                ("_@B", &["X + 2"]),
                ("_@List", &["Xs"]),
            ],
        )],
    );
    // Single-template pattern should NOT match multi-template code
    assert_matches(
        "ssr: [_@A || X <- _@List].",
        "bar(Xs) -> [X + 1, X + 2 || X <- Xs].",
        &[],
    );
}

#[test]
fn ssr_expr_multi_template_map_comprehension() {
    // Multi-template: #{K1 => V1, K2 => V2 || ...}
    assert_matches(
        "ssr: #{_@K1 => _@V1, _@K2 => _@V2 || K := V <- _@Map}.",
        "bar(L) -> #{K1 => V1, K2 => V2 || K := V <- L}.",
        &[(
            "#{K1 => V1, K2 => V2 || K := V <- L}",
            &[
                ("_@K1", &["K1"]),
                ("_@K2", &["K2"]),
                ("_@Map", &["L"]),
                ("_@V1", &["V1"]),
                ("_@V2", &["V2"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_zip_comprehension() {
    assert_matches(
        "ssr: [_@A || XX <- _@List && YY <- _@B, _@Cond].",
        "bar() -> [{XX,YY} || XX <- List && YY <- ZZ, XX >= 5].",
        &[(
            "[{XX,YY} || XX <- List && YY <- ZZ, XX >= 5]",
            &[
                ("_@A", &["{XX,YY}"]),
                ("_@B", &["ZZ"]),
                ("_@Cond", &["XX >= 5"]),
                ("_@List", &["List"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_if() {
    assert_matches(
        "ssr: if _@Cond -> _@B end .",
        "bar(F) -> if is_atom(F) -> 22 end.",
        &[(
            "if is_atom(F) -> 22 end",
            &[("_@B", &["22"]), ("_@Cond", &["is_atom(F)"])],
        )],
    );
}

#[test]
fn ssr_expr_case() {
    assert_matches(
        "ssr: case _@XX of _@A -> _@B end .",
        "bar(F) -> XX = 1, case F of undefined -> XX end.",
        &[(
            "case F of undefined -> XX end",
            &[("_@A", &["undefined"]), ("_@B", &["XX"]), ("_@XX", &["F"])],
        )],
    );
}

#[test]
fn ssr_underscore_pattern_in_code_and_placeholder_in_ssr_do_not_match_if_atom_literal_pattens_do_no_match()
 {
    assert_matches(
        "ssr: case X of false -> _@BranchA; _@PatA -> _@BranchB end.",
        "foo(X) -> case X of true -> a; _ -> b end.",
        &[],
    );
}

#[test]
fn ssr_expr_receive() {
    assert_matches(
        "ssr: receive _@XX -> 3 end.",
        "bar(F) -> XX = 1, receive F -> 3 end.",
        &[("receive F -> 3 end", &[("_@XX", &["F"])])],
    );
    assert_matches(
        "ssr: receive _@XX -> 3 after _@MS -> ok end.",
        "bar(F) -> XX = 1, receive F -> 3 end.",
        &[],
    );
    assert_matches(
        "ssr: receive _@XX -> 3 after _@MS -> ok end.",
        "bar(F) -> XX = 1, receive F -> 3 after 1000 -> ok end.",
        &[(
            "receive F -> 3 after 1000 -> ok end",
            &[("_@MS", &["1000"]), ("_@XX", &["F"])],
        )],
    );
    assert_matches(
        "ssr: receive _@XX -> true; _@AA -> _@BB after _@MS -> timeout end.",
        "bar() -> receive all_good -> true; X -> false after 1000 -> timeout end.",
        &[(
            "receive all_good -> true; X -> false after 1000 -> timeout end",
            &[
                ("_@AA", &["X"]),
                ("_@BB", &["false"]),
                ("_@MS", &["1000"]),
                ("_@XX", &["all_good"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_try() {
    assert_matches(
        r#"ssr:
             try _@AA of
                 _@XX -> ok
             catch
                 _@YY when true -> ok;
                 error:undef:_@Stack -> _@Stack
             after
                 ok
             end."#,
        r#"bar(F) ->
             try 1 of
                 2 -> ok
             catch
                 YY when true -> ok;
                 error:undef:Stack -> Stack
             after
                 ok
             end."#,
        &[(
            r#"try 1 of
                 2 -> ok
             catch
                 YY when true -> ok;
                 error:undef:Stack -> Stack
             after
                 ok
             end"#,
            &[
                ("_@AA", &["1"]),
                ("_@Stack", &["Stack", "Stack"]),
                ("_@XX", &["2"]),
                ("_@YY", &["YY"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_capture_fun() {
    assert_matches(
        "ssr: fun _@MODU:_@FUN/_@XX.",
        "bar(XX) -> YY = fun modu:fun/XX, YY.",
        &[(
            "fun modu:fun/XX",
            &[
                ("_@FUN", &["fun"]),
                ("_@MODU", &["modu"]),
                ("_@XX", &["XX"]),
            ],
        )],
    );
}

#[test]
fn ssr_expr_closure() {
    assert_matches(
        "ssr: fun (_@XX) -> _@YY end.",
        "bar(XX) -> F = fun (3) -> 7 end, F.",
        &[("fun (3) -> 7 end", &[("_@XX", &["3"]), ("_@YY", &["7"])])],
    );
    assert_matches(
        "ssr: fun _@Name(_@XX) -> _@YY end.",
        "bar(XX) -> F = fun Bar(3) -> 7 end, F.",
        &[(
            "fun Bar(3) -> 7 end",
            &[("_@Name", &["Bar"]), ("_@XX", &["3"]), ("_@YY", &["7"])],
        )],
    );
}

#[test]
fn ssr_expr_maybe() {
    assert_matches(
        "ssr: maybe _@AA ?= _@BB end.",
        "bar() -> maybe {ok, A} ?= ok_a() end.",
        &[(
            "maybe {ok, A} ?= ok_a() end",
            &[("_@AA", &["{ok, A}"]), ("_@BB", &["ok_a()"])],
        )],
    );
}

#[test]
fn ssr_expr_maybe_bare() {
    // Note: we make a full maybe expression, need some way of saying
    // it can have anything before or after.
    // TODO: T151843175, list item
    assert_matches(
        "ssr: _@AA ?= _@BB.",
        "bar() -> maybe {ok, A} ?= ok_a() end.",
        &[(
            "maybe {ok, A} ?= ok_a() end",
            &[("_@AA", &["{ok, A}"]), ("_@BB", &["ok_a()"])],
        )],
    );
}

#[test]
fn ssr_expr_parens() {
    let invisible_parens = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };
    let visible_parens = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::VisibleParens,
    };
    assert_matches_with_strategy(
        visible_parens,
        "ssr: ((_@AA)).",
        "bar(X) -> X = ((3)),X = (4).",
        &[("((3))", &[("_@AA", &["3"])])],
    );
    assert_matches_with_strategy(
        visible_parens,
        "ssr: ((_@AA)).",
        "bar(((X))) -> X = 3,X = (4).",
        &[("((X))", &[("_@AA", &["X"])])],
    );
    // Under InvisibleParens the fold descends through Paren, so a
    // paren-wrapped match is reported at the inner ExprId's range —
    // "3" instead of "((3))", "4" instead of "(4)", "X" instead of
    // "((X))" on the Pat side.
    assert_matches_with_strategy(
        invisible_parens,
        "ssr: ((_@AA)).",
        "bar(X) -> X = ((3)),X = (4).",
        &[
            ("X", &[("_@AA", &["X"])]),
            ("X", &[("_@AA", &["X"])]),
            ("X = ((3))", &[("_@AA", &["X = ((3))"])]),
            ("3", &[("_@AA", &["3"])]),
            ("X = (4)", &[("_@AA", &["X = (4)"])]),
            ("X", &[("_@AA", &["X"])]),
            ("4", &[("_@AA", &["4"])]),
        ],
    );
    assert_matches_with_strategy(
        invisible_parens,
        "ssr: ((_@AA)).",
        "bar(((X))) -> X = 3,X = (4).",
        &[
            ("X", &[("_@AA", &["X"])]),
            ("X = 3", &[("_@AA", &["X = 3"])]),
            ("X", &[("_@AA", &["X"])]),
            ("3", &[("_@AA", &["3"])]),
            ("X = (4)", &[("_@AA", &["X = (4)"])]),
            ("X", &[("_@AA", &["X"])]),
            ("4", &[("_@AA", &["4"])]),
        ],
    );
}

// ---------------------------------------------------------------------

#[test]
fn ssr_pat_match() {
    assert_matches(
        "ssr: _@AA = _@BB.",
        "bar({ok, A} = B) -> A.",
        &[("{ok, A} = B", &[("_@AA", &["{ok, A}"]), ("_@BB", &["B"])])],
    );
}

#[test]
fn ssr_pat_list() {
    assert_matches(
        "ssr: [ _@A, _@B | _@C].",
        "fn(X) -> [1, 2 | [Y]] = X.",
        &[(
            "[1, 2 | [Y]]",
            &[("_@A", &["1"]), ("_@B", &["2"]), ("_@C", &["[Y]"])],
        )],
    );
}

#[test]
fn ssr_pat_binary() {
    assert_matches(
        "ssr: << _@A, _@B>>.",
        "fn(Y) -> <<X,Z>> = Y.",
        &[("<<X,Z>>", &[("_@A", &["X"]), ("_@B", &["Z"])])],
    );
}

#[test]
fn ssr_pat_unary_op() {
    assert_matches(
        "ssr: not _@A.",
        "fn(Y) -> {not {X}} = Y.",
        &[("not {X}", &[("_@A", &["{X}"])])],
    );
    assert_matches("ssr: bnot _@A.", "fn(Y) -> {not {X}} = Y.", &[]);
    assert_matches(
        "ssr: + _@A.",
        "fn(Y) -> {+X} = Y.",
        &[("+X", &[("_@A", &["X"])])],
    );
    assert_matches(
        "ssr: - _@A.",
        "fn(Y) -> {-X} = Y.",
        &[("-X", &[("_@A", &["X"])])],
    );
}

#[test]
fn ssr_pat_binary_op() {
    assert_matches(
        "ssr: _@A + _@B.",
        "fn(Y) -> {X + 1} = Y.",
        &[("X + 1", &[("_@A", &["X"]), ("_@B", &["1"])])],
    );
    assert_matches("ssr: _@A - _@B.", "fn(Y) -> {X + 1} = Y.", &[]);

    assert_matches(
        "ssr: _@A + _@B.",
        "fn(X) -> Y = {X + 1} = Y.",
        &[("X + 1", &[("_@A", &["X"]), ("_@B", &["1"])])],
    );
    assert_matches("ssr: _@A - _@B.", "fn(X) -> Y = {X + 1} =  Y.", &[]);
    assert_matches(
        "ssr: _@A and _@B.",
        "fn(X,Y) -> X and Y = true.",
        &[("X and Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A andalso _@B.",
        "fn(X,Y) -> X andalso Y = true.",
        &[("X andalso Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A or _@B.",
        "fn(X,Y) -> X or Y = true.",
        &[("X or Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A orelse _@B.",
        "fn(X,Y) -> X orelse Y = true.",
        &[("X orelse Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A ! _@B.",
        "fn(X,Y,Z) -> X ! Y = Z .",
        &[("X ! Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A == _@B.",
        "fn(X,Y) -> X == Y = true.",
        &[("X == Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A /= _@B.",
        "fn(X,Y) -> X /= Y = true .",
        &[("X /= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A =< _@B.",
        "fn(X,Y) -> X =< Y = true.",
        &[("X =< Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A  < _@B.",
        "fn(X,Y) -> X  < Y = true.",
        &[("X  < Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A >= _@B.",
        "fn(X,Y) -> X >= Y = true.",
        &[("X >= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A >  _@B.",
        "fn(X,Y) -> X >  Y = true.",
        &[("X >  Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A =:= _@B.",
        "fn(X,Y) -> X =:= Y = true.",
        &[("X =:= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A =/= _@B.",
        "fn(X,Y) -> X =/= Y = true.",
        &[("X =/= Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A ++ _@B.",
        "fn(X,Y) -> X ++ Y = [].",
        &[("X ++ Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A -- _@B.",
        "fn(X,Y) -> X -- Y = [].",
        &[("X -- Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A + _@B.",
        "fn(X,Y) -> X + Y = 5.",
        &[("X + Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A - _@B.",
        "fn(X,Y) -> X - Y = 3.",
        &[("X - Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bor _@B.",
        "fn(X,Y,Z) -> X bor Y = Z.",
        &[("X bor Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bxor _@B.",
        "fn(X,Y,Z) -> X bxor Y = Z.",
        &[("X bxor Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bsl _@B.",
        "fn(X,Y,Z) -> X bsl Y = Z.",
        &[("X bsl Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A bsr _@B.",
        "fn(X,Y,Z) -> X bsr Y = Z.",
        &[("X bsr Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A or _@B.",
        "fn(X,Y) -> X or Y = true.",
        &[("X or Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A / _@B.",
        "fn(X,Y,Z) -> X / Y = Z.",
        &[("X / Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A * _@B.",
        "fn(X,Y) -> X * Y = 10.",
        &[("X * Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A div _@B.",
        "fn(X,Y,A) -> X div Y =Z .",
        &[("X div Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A rem _@B.",
        "fn(X,Y) -> X rem Y = 0.",
        &[("X rem Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A band _@B.",
        "fn(X,Y,Z) -> X band Y =Z .",
        &[("X band Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
    assert_matches(
        "ssr: _@A and _@B.",
        "fn(X,Y) -> X and Y = true.",
        &[("X and Y", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );

    // ---------------------------------

    assert_matches(
        "ssr: _@A + _@B.",
        "fn(Y) -> {X + 1 + 2} = Y.",
        &[
            ("X + 1 + 2", &[("_@A", &["X + 1"]), ("_@B", &["2"])]),
            ("X + 1", &[("_@A", &["X"]), ("_@B", &["1"])]),
        ],
    );
}

#[test]
fn ssr_pat_match_record() {
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn(X) -> #foo{ka1 = a, ka2 = <<\"blah\">>, ka3 = {c, d}} = X.",
        &[],
    );
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn(X) -> #boo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}} = X.",
        &[],
    );
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn(X) -> #foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}} = X.",
        &[(
            "#foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}",
            &[
                ("_@A", &["a"]),
                ("_@B", &["<<\"blah\">>"]),
                ("_@C", &["{c, d}"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = {_@C, _@D}}.",
        "fn(X) -> #foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}} = X.",
        &[(
            "#foo{k1 = a, k2 = <<\"blah\">>, k3 = {c, d}}",
            &[
                ("_@A", &["a"]),
                ("_@B", &["<<\"blah\">>"]),
                ("_@C", &["c"]),
                ("_@D", &["d"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B, k3 = {_@C, _@D}}.",
        "fn(X) -> #foo{k3 = {c, d}, k2 = a, k1 = <<\"blah\">>} = X.",
        &[(
            "#foo{k3 = {c, d}, k2 = a, k1 = <<\"blah\">>}",
            &[
                ("_@A", &["<<\"blah\">>"]),
                ("_@B", &["a"]),
                ("_@C", &["c"]),
                ("_@D", &["d"]),
            ],
        )],
    );
}

#[test]
fn ssr_record_expr_with_wildcard_field_no_match() {
    // A pattern without `_ = ...` must NOT match a record expression
    // that contains a wildcard field.
    assert_matches(
        "ssr: #foo{k1 = _@A}.",
        "fn() -> X = #foo{k1 = a, _ = default}, X.",
        &[],
    );
}

#[test]
fn ssr_pat_record_with_wildcard_field_no_match() {
    // Same for patterns: the wildcard in the target must be explicitly
    // matched by the SSR pattern.
    assert_matches(
        "ssr: #foo{k1 = _@A, k2 = _@B}.",
        "fn(X) -> #foo{k1 = a, k2 = b, _ = _} = X.",
        &[],
    );
}

#[test]
fn ssr_record_expr_wildcard_in_pattern() {
    // The SSR pattern uses a wildcard field `_ = _@A` alongside a named
    // field. Both the wildcard value and the named field are captured.
    assert_matches(
        "ssr: #foo{_ = _@A, x = _@B}.",
        "fn() -> X = #foo{x = hello, _ = default}, X.",
        &[(
            "#foo{x = hello, _ = default}",
            &[("_@A", &["default"]), ("_@B", &["hello"])],
        )],
    );
}

#[test]
fn ssr_pat_record_index() {
    assert_matches(
        "ssr: #a_record.a_field.",
        "bar(XX) -> #record.field = XX.",
        &[],
    );
    assert_matches(
        "ssr: #record.field.",
        "bar(XX) -> #record.field = XX.",
        &[("#record.field", &[])],
    );
}

#[test]
fn ssr_pat_match_map() {
    assert_matches(
        "ssr: #{ foo => _@A }.",
        "bar(YY) -> #{foo := XX} = YY.",
        &[],
    );
    assert_matches(
        "ssr: #{ field := _@A }.",
        "bar(YY) -> #{foo := XX} = YY.",
        &[],
    );
    assert_matches(
        "ssr: #{ foo := _@A }.",
        "bar(YY) -> #{foo := XX} = YY.",
        &[("#{foo := XX}", &[("_@A", &["XX"])])],
    );
    assert_matches(
        "ssr: #{ a := _@A, b := _@B }.",
        "bar(YY) -> #{b := 1, a := XX} = YY.",
        &[("#{b := 1, a := XX}", &[("_@A", &["XX"]), ("_@B", &["1"])])],
    );
}

#[test]
fn ssr_pat_match_macro_call() {
    // TODO: fails because we do not have a visible macro call in the
    // template, only Missing
    // And it comes down to having some sort of meaningful fold option
    // that gives the surface call, and the expansion. Maybe try both?
    assert_matches_with_strategy(
        // The default, if not given
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "-define(BAR(X), {X}).
         bar(?BAR(4)) -> ok.",
        &[],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::ExpandButIncludeMacroCall,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "bar(?BAR(4)) -> ok.",
        &[("?BAR(4)", &[("_@AA", &["4"])])],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::ExpandButIncludeMacroCall,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "bar(?NOT_BAR(4)) -> ok.",
        &[],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::DoNotExpand,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: ?BAR(_@AA).",
        "-define(BAR(X), {X}).
         bar(?BAR(4)) -> ok.",
        &[("?BAR(4)", &[("_@AA", &["4"])])],
    );
    assert_matches_with_strategy(
        Strategy {
            macros: MacroStrategy::Expand,
            parens: ParenStrategy::InvisibleParens,
        },
        "ssr: {_@AA}.",
        "-define(BAR(X), {X}).
         bar(?BAR(4)) -> ok.",
        &[
            ("{X}", &[("_@AA", &["X"])]),
            ("?BAR(4)", &[("_@AA", &["4"])]),
        ],
    );
}

// ---------------------------------------------------------------------
// Types.  Initially ensure we do not blow up on matches

#[test]
fn ssr_spec_no_blowup() {
    assert_matches("ssr: _@X = 1.", "-spec foo() -> ok.", &[]);
}

// ---------------------------------------------------------------------
// Terms.  Initially ensure we do not blow up on matches

#[test]
fn ssr_term_no_blowup() {
    assert_matches("ssr: _@X = 1.", "-wild_attr([any,thing]).", &[]);
}

// ---------------------------------------------------------------------
// Check conditions

#[test]
fn ssr_match_constant_atom_placeholder() {
    assert_matches(
        "ssr: {_@X = _@Y} where _@X == foo.",
        "foo() -> {foo = 3},{bar = 2}.",
        &[("{foo = 3}", &[("_@X", &["foo"]), ("_@Y", &["3"])])],
    );
}

#[test]
fn ssr_match_constant_negated_atom_placeholder() {
    assert_matches(
        "ssr: {_@X = _@Y} where _@X =/= foo.",
        "foo() -> {foo = 3},{bar = 2}.",
        &[("{bar = 2}", &[("_@X", &["bar"]), ("_@Y", &["2"])])],
    );
}

// -----------------------------------------------------------------
// Glob placeholder validation (commit 3: parse-time enforcement only;
// matching support for globs lands in a subsequent commit).
// -----------------------------------------------------------------

#[test]
fn ssr_glob_three_globs_in_tuple_rejected() {
    expect![[r#"
        "Parse error: at most two glob placeholders allowed per sequence (found 3)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: {_@@X, a, _@@Y, b, _@@Z}."));
}

#[test]
fn ssr_glob_three_globs_in_call_args_rejected() {
    expect![[r#"
        "Parse error: at most two glob placeholders allowed per sequence (found 3)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: foo(_@@X, _@@Y, _@@Z)."));
}

#[test]
fn ssr_glob_three_globs_in_list_rejected() {
    expect![[r#"
        "Parse error: at most two glob placeholders allowed per sequence (found 3)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: [_@@X, sep, _@@Y, sep, _@@Z]."));
}

#[test]
fn ssr_glob_in_map_value_without_glob_or_underscore_key_rejected() {
    expect![[r#"
        "Parse error: in a map glob entry, the non-glob side must be bare underscore (`_`) or a glob placeholder (`_@@Name`)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: #{a => _@@X}."));
}

#[test]
fn ssr_glob_in_list_tail_rejected() {
    expect![[r#"
        "Parse error: glob placeholder not allowed in this position; globs are only allowed in tuple/list/block elements, call arguments, map fields, and clause bodies"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: [a | _@@Tail]."));
}

#[test]
fn ssr_glob_as_call_target_rejected() {
    expect![[r#"
        "Parse error: glob placeholder not allowed in this position; globs are only allowed in tuple/list/block elements, call arguments, map fields, and clause bodies"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: _@@F(1, 2)."));
}

#[test]
fn ssr_glob_in_binary_op_rejected() {
    expect![[r#"
        "Parse error: glob placeholder not allowed in this position; globs are only allowed in tuple/list/block elements, call arguments, map fields, and clause bodies"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: _@@X + 1."));
}

#[test]
fn ssr_glob_in_where_clause_rejected() {
    expect![[r#"
        "Parse error: glob placeholder not allowed in `where` clause"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: _@X where is_list(_@@Y)."));
}

#[test]
fn ssr_glob_at_top_level_rejected() {
    expect![[r#"
        "Parse error: glob placeholder must appear inside a sequence (tuple, list, block, or call args), not at the top level"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: _@@X."));
}

#[test]
fn ssr_glob_valid_in_tuple_parses() {
    // A well-formed glob pattern parses; matching support arrives in a
    // later commit, so for now it produces no matches against any code.
    // A non-empty template is included to avoid a tree_print whitespace
    // quirk with empty `rhs` sections — the validation logic does not
    // care whether a template is present.
    parse_good_text(
        "ssr: {a, _@@Rest} ==>> ok.",
        expect![[r#"

            SsrBody {
                lhs
                    expr
                        Expr<2>:Expr::Tuple {
                            Expr<0>:Literal(Atom('a')),
                            Expr<1>:Expr::Var(_@@Rest),
                        }
                    pat
                        Pat<2>:Pat::Tuple {
                            Pat<0>:Literal(Atom('a')),
                            Pat<1>:Pat::Var(_@@Rest),
                        }
                rhs
                    Expr<3>:Literal(Atom('ok'))
                where
            }
        "#]],
    );
}

#[test]
fn ssr_glob_valid_in_call_args_parses() {
    parse_good_text(
        "ssr: foo(_@@Args) ==>> ok.",
        expect![[r#"

            SsrBody {
                lhs
                    expr
                        Expr<2>:Expr::Call {
                            target
                                CallTarget::Local {
                                    Expr<0>:Literal(Atom('foo'))
                                }
                            args
                                Expr<1>:Expr::Var(_@@Args),
                        }
                    pat
                        Pat<2>:Pat::Missing
                rhs
                    Expr<3>:Literal(Atom('ok'))
                where
            }
        "#]],
    );
}

// -----------------------------------------------------------------
// Glob matching (prefix + glob + suffix algorithm against
// ordered-list sequences — tuples, lists, blocks, and call arguments).
// -----------------------------------------------------------------

#[test]
fn ssr_glob_match_tuple_at_end() {
    assert_matches(
        "ssr: {a, b, _@@Rest}.",
        "f() -> {a, b, c, d}.",
        &[("{a, b, c, d}", &[("_@@Rest", &["c", "d"])])],
    );
}

#[test]
fn ssr_glob_match_tuple_at_start() {
    assert_matches(
        "ssr: {_@@Head, c, d}.",
        "f() -> {a, b, c, d}.",
        &[("{a, b, c, d}", &[("_@@Head", &["a", "b"])])],
    );
}

#[test]
fn ssr_glob_match_tuple_in_middle() {
    assert_matches(
        "ssr: {a, _@@Mid, d}.",
        "f() -> {a, b, c, d}.",
        &[("{a, b, c, d}", &[("_@@Mid", &["b", "c"])])],
    );
}

#[test]
fn ssr_glob_match_empty() {
    // Pattern requires `a` and `b` to be adjacent — glob binds to zero
    // elements between them.
    assert_matches(
        "ssr: {a, _@@X, b}.",
        "f() -> {a, b}.",
        &[("{a, b}", &[("_@@X", &[])])],
    );
}

#[test]
fn ssr_glob_match_insufficient_code_elements() {
    // Pattern needs at least 2 elements (a + b); code only has 1.
    assert_matches("ssr: {a, _@@X, b}.", "f() -> {a}.", &[]);
}

#[test]
fn ssr_glob_match_list() {
    // Placeholders are reported in alphabetical order — `_@@Rest`
    // sorts before `_@First` because `@` < `F`.
    assert_matches(
        "ssr: [_@First, _@@Rest].",
        "f() -> [a, b, c].",
        &[(
            "[a, b, c]",
            &[("_@@Rest", &["b", "c"]), ("_@First", &["a"])],
        )],
    );
}

#[test]
fn ssr_glob_match_call_args() {
    assert_matches(
        "ssr: foo(_@@Args).",
        "f() -> foo(1, 2, 3).",
        &[("foo(1, 2, 3)", &[("_@@Args", &["1", "2", "3"])])],
    );
}

#[test]
fn ssr_glob_match_call_args_with_fixed_prefix() {
    assert_matches(
        "ssr: foo(1, _@@Rest).",
        "f() -> foo(1, 2, 3).",
        &[("foo(1, 2, 3)", &[("_@@Rest", &["2", "3"])])],
    );
}

#[test]
fn ssr_glob_match_anonymous_glob() {
    assert_matches(
        "ssr: {_@@_, _@Last}.",
        "f() -> {a, b, c}.",
        &[("{a, b, c}", &[("_@Last", &["c"])])],
    );
}

#[test]
fn ssr_repeated_anonymous_globs_are_independent() {
    assert_matches(
        "ssr: {[_@@_], [_@@_]}.",
        "f() -> {[], [a, b]}.",
        &[("{[], [a, b]}", &[])],
    );
    assert_matches("ssr: {[_@@Xs], [_@@Xs]}.", "f() -> {[], [a, b]}.", &[]);
    assert_matches(
        "ssr: #{_@@_ => _@@_}.",
        "f() -> #{key => value}.",
        &[("#{key => value}", &[])],
    );
}

#[test]
fn ssr_glob_match_only_element() {
    assert_matches(
        "ssr: {_@@All}.",
        "f() -> {a, b, c}.",
        &[("{a, b, c}", &[("_@@All", &["a", "b", "c"])])],
    );
}

#[test]
fn ssr_glob_match_empty_tuple_with_only_glob() {
    assert_matches(
        "ssr: {_@@All}.",
        "f() -> {}.",
        &[("{}", &[("_@@All", &[])])],
    );
}

// -----------------------------------------------------------------
// Two-glob matching (lazy-first semantics).
// -----------------------------------------------------------------

#[test]
fn ssr_glob_two_globs_find_element_in_tuple() {
    assert_matches(
        "ssr: {_@@Pre, x, _@@Post}.",
        "f() -> {a, b, x, c, d}.",
        &[(
            "{a, b, x, c, d}",
            &[("_@@Post", &["c", "d"]), ("_@@Pre", &["a", "b"])],
        )],
    );
}

#[test]
fn ssr_glob_two_globs_element_at_start() {
    assert_matches(
        "ssr: {_@@Pre, x, _@@Post}.",
        "f() -> {x, c, d}.",
        &[("{x, c, d}", &[("_@@Post", &["c", "d"]), ("_@@Pre", &[])])],
    );
}

#[test]
fn ssr_glob_two_globs_element_at_end() {
    assert_matches(
        "ssr: {_@@Pre, x, _@@Post}.",
        "f() -> {a, b, x}.",
        &[("{a, b, x}", &[("_@@Post", &[]), ("_@@Pre", &["a", "b"])])],
    );
}

#[test]
fn ssr_glob_two_globs_element_alone() {
    assert_matches(
        "ssr: {_@@Pre, x, _@@Post}.",
        "f() -> {x}.",
        &[("{x}", &[("_@@Post", &[]), ("_@@Pre", &[])])],
    );
}

#[test]
fn ssr_glob_two_globs_no_match() {
    assert_matches("ssr: {_@@Pre, x, _@@Post}.", "f() -> {a, b, c}.", &[]);
}

#[test]
fn ssr_glob_two_globs_lazy_first() {
    // Lazy-first: finds the first occurrence of x
    assert_matches(
        "ssr: [_@@Pre, x, _@@Post].",
        "f() -> [a, x, b, x, c].",
        &[(
            "[a, x, b, x, c]",
            &[("_@@Post", &["b", "x", "c"]), ("_@@Pre", &["a"])],
        )],
    );
}

#[test]
fn ssr_glob_two_globs_in_call_args() {
    assert_matches(
        "ssr: foo(_@@Pre, ok, _@@Post).",
        "f() -> foo(1, 2, ok, 3).",
        &[(
            "foo(1, 2, ok, 3)",
            &[("_@@Post", &["3"]), ("_@@Pre", &["1", "2"])],
        )],
    );
}

#[test]
fn ssr_glob_two_globs_with_fixed_prefix_and_suffix() {
    assert_matches(
        "ssr: {a, _@@Pre, x, _@@Post, z}.",
        "f() -> {a, b, c, x, d, e, z}.",
        &[(
            "{a, b, c, x, d, e, z}",
            &[("_@@Post", &["d", "e"]), ("_@@Pre", &["b", "c"])],
        )],
    );
}

#[test]
fn ssr_glob_two_globs_adjacent_rejected() {
    expect![[r#"
        "Parse error: two glob placeholders must have at least one fixed element between them"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: {_@@A, _@@B}."));
}

#[test]
fn ssr_glob_two_globs_with_placeholder_between() {
    assert_matches(
        "ssr: [_@@Pre, _@Mid, _@@Post].",
        "f() -> [a, b, c].",
        &[(
            "[a, b, c]",
            &[("_@@Post", &["b", "c"]), ("_@@Pre", &[]), ("_@Mid", &["a"])],
        )],
    );
}

// -----------------------------------------------------------------
// Glob: begin..end block bodies.
// -----------------------------------------------------------------

#[test]
fn ssr_glob_match_block_body() {
    assert_matches(
        "ssr: begin _@@Body end.",
        "f() -> begin a, b, c end.",
        &[("begin a, b, c end", &[("_@@Body", &["a", "b", "c"])])],
    );
}

#[test]
fn ssr_glob_match_block_with_prefix() {
    assert_matches(
        "ssr: begin setup, _@@Rest end.",
        "f() -> begin setup, work, cleanup end.",
        &[(
            "begin setup, work, cleanup end",
            &[("_@@Rest", &["work", "cleanup"])],
        )],
    );
}

#[test]
fn ssr_glob_match_block_single() {
    assert_matches(
        "ssr: begin _@@Body end.",
        "f() -> begin ok end.",
        &[("begin ok end", &[("_@@Body", &["ok"])])],
    );
}

#[test]
fn ssr_glob_match_block_prefix_mismatch() {
    assert_matches(
        "ssr: begin setup, _@@Rest end.",
        "f() -> begin other, work end.",
        &[],
    );
}

// -----------------------------------------------------------------
// Glob: closure / anonymous fun clause bodies.
// -----------------------------------------------------------------

#[test]
fn ssr_glob_match_closure_body() {
    assert_matches(
        "ssr: fun() -> _@@Body end.",
        "f() -> fun() -> a, b, c end.",
        &[("fun() -> a, b, c end", &[("_@@Body", &["a", "b", "c"])])],
    );
}

#[test]
fn ssr_glob_match_closure_body_with_args() {
    assert_matches(
        "ssr: fun(_@A) -> _@@Body end.",
        "f() -> fun(X) -> use(X), done end.",
        &[(
            "fun(X) -> use(X), done end",
            &[("_@@Body", &["use(X)", "done"]), ("_@A", &["X"])],
        )],
    );
}

#[test]
fn ssr_glob_match_closure_body_with_prefix() {
    assert_matches(
        "ssr: fun() -> setup, _@@Rest end.",
        "f() -> fun() -> setup, work, cleanup end.",
        &[(
            "fun() -> setup, work, cleanup end",
            &[("_@@Rest", &["work", "cleanup"])],
        )],
    );
}

#[test]
fn ssr_glob_closure_multi_clause_no_match() {
    assert_matches(
        "ssr: fun(_@A) -> _@@Body end.",
        "f() -> fun(X) -> a; (Y) -> b end.",
        &[],
    );
}

// -----------------------------------------------------------------
// Glob: case / receive / if / try clause bodies.
// -----------------------------------------------------------------

#[test]
fn ssr_glob_match_case_clause_body() {
    assert_matches(
        "ssr: case _@X of _@Y -> _@@Body end.",
        "f(X) -> case X of ok -> a, b, c end.",
        &[(
            "case X of ok -> a, b, c end",
            &[
                ("_@@Body", &["a", "b", "c"]),
                ("_@X", &["X"]),
                ("_@Y", &["ok"]),
            ],
        )],
    );
}

#[test]
fn ssr_glob_match_case_clause_body_with_prefix() {
    assert_matches(
        "ssr: case _@X of _@Y -> setup, _@@Rest end.",
        "f(X) -> case X of ok -> setup, work, cleanup end.",
        &[(
            "case X of ok -> setup, work, cleanup end",
            &[
                ("_@@Rest", &["work", "cleanup"]),
                ("_@X", &["X"]),
                ("_@Y", &["ok"]),
            ],
        )],
    );
}

#[test]
fn ssr_glob_two_globs_in_separate_case_clauses() {
    // Two globs share one `case` parent but live in *different* clause
    // bodies, which are independent sub-sequences. This is valid and
    // each glob absorbs its own clause body. Regression test: keying
    // the two-glob validation by HIR parent (rather than sub-sequence)
    // previously rejected this as "two glob placeholders must have at
    // least one fixed element between them", because both globs sit at
    // index 0 of their respective clause bodies.
    assert_matches(
        "ssr: case foo of ok -> _@@A; error -> _@@B end.",
        "f() -> case foo of ok -> a, b; error -> c, d end.",
        &[(
            "case foo of ok -> a, b; error -> c, d end",
            &[("_@@A", &["a", "b"]), ("_@@B", &["c", "d"])],
        )],
    );
}

#[test]
fn ssr_glob_two_globs_same_clause_body_adjacent_rejected() {
    // Two *adjacent* globs within the same clause body are still
    // rejected — the per-sub-sequence constraint applies here, where
    // both globs genuinely share one sequence.
    expect![[r#"
        "Parse error: two glob placeholders must have at least one fixed element between them"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: case foo of ok -> _@@A, _@@B end."));
}

#[test]
fn ssr_glob_case_multi_clause_no_match() {
    assert_matches(
        "ssr: case _@X of _@Y -> _@@Body end.",
        "f(X) -> case X of ok -> a; err -> b end.",
        &[],
    );
}

#[test]
fn ssr_glob_match_receive_clause_body() {
    assert_matches(
        "ssr: receive _@Msg -> _@@Body end.",
        "f() -> receive ping -> a, b end.",
        &[(
            "receive ping -> a, b end",
            &[("_@@Body", &["a", "b"]), ("_@Msg", &["ping"])],
        )],
    );
}

#[test]
fn ssr_glob_match_receive_after_body() {
    assert_matches(
        "ssr: receive _@Msg -> ok after _@T -> _@@Body end.",
        "f() -> receive ping -> ok after 5000 -> a, b, c end.",
        &[(
            "receive ping -> ok after 5000 -> a, b, c end",
            &[
                ("_@@Body", &["a", "b", "c"]),
                ("_@Msg", &["ping"]),
                ("_@T", &["5000"]),
            ],
        )],
    );
}

#[test]
fn ssr_glob_match_if_clause_body() {
    assert_matches(
        "ssr: if true -> _@@Body end.",
        "f() -> if true -> a, b, c end.",
        &[("if true -> a, b, c end", &[("_@@Body", &["a", "b", "c"])])],
    );
}

#[test]
fn ssr_glob_match_try_body() {
    assert_matches(
        "ssr: try _@@Body catch _@C:_@R -> error end.",
        "f() -> try a, b, c catch _:_ -> error end.",
        &[(
            "try a, b, c catch _:_ -> error end",
            &[
                ("_@@Body", &["a", "b", "c"]),
                ("_@C", &["_"]),
                ("_@R", &["_"]),
            ],
        )],
    );
}

#[test]
fn ssr_glob_match_maybe_else_clause_body() {
    assert_matches(
        "ssr: maybe ok ?= _@X else _@Y -> _@@Body end.",
        "f(X) -> maybe ok ?= X else err -> log, crash end.",
        &[(
            "maybe ok ?= X else err -> log, crash end",
            &[
                ("_@@Body", &["log", "crash"]),
                ("_@X", &["X"]),
                ("_@Y", &["err"]),
            ],
        )],
    );
}

// -----------------------------------------------------------------
// Glob: comprehension guards.
// -----------------------------------------------------------------

#[test]
fn ssr_glob_match_lc_guards() {
    assert_matches(
        "ssr: [_@X || _@X <- _@L, _@@Guards].",
        "f(L) -> [X || X <- L, X > 0, X < 10].",
        &[(
            "[X || X <- L, X > 0, X < 10]",
            &[
                ("_@@Guards", &["X > 0", "X < 10"]),
                ("_@L", &["L"]),
                ("_@X", &["X", "X"]),
            ],
        )],
    );
}

#[test]
fn ssr_glob_match_lc_guards_empty() {
    assert_matches(
        "ssr: [_@X || _@X <- _@L, _@@Guards].",
        "f(L) -> [X || X <- L].",
        &[(
            "[X || X <- L]",
            &[("_@@Guards", &[]), ("_@L", &["L"]), ("_@X", &["X", "X"])],
        )],
    );
}

#[test]
fn ssr_glob_lc_guards_no_cross_generator() {
    assert_matches(
        "ssr: [_@X || _@X <- _@L, _@@Guards].",
        "f(L1, L2) -> [X || X <- L1, Y <- L2].",
        &[],
    );
}

#[test]
fn ssr_glob_lc_guards_interleaved_generators() {
    // Guards and generators interleaved: the glob should not match
    // when there are additional generators after the matched one.
    assert_matches(
        "ssr: [_@X || _@X <- _@L, _@@Guards].",
        "f(L) -> [X || Y =:= 2, X <- L, X > 0, W <- L, W < 10].",
        &[],
    );
}

#[test]
fn ssr_glob_lc_three_globs_rejected() {
    expect![[r#"
        "Parse error: at most two glob placeholders allowed per sequence (found 3)"
    "#]]
    .assert_debug_eq(&parse_error_text(
        "ssr: [_@X || _@@G1, _@X <- _@L, _@@G2, _@@G3].",
    ));
}

// -----------------------------------------------------------------
// Glob: map key-value pairs.
// -----------------------------------------------------------------

#[test]
fn ssr_probe_mixed_origin_map_glob_has_no_aggregate_range() {
    let fixture = r#"
//- /src/main.erl include_path:/include
-module(main).
-include("map.hrl").

% This comment places the caller arguments beyond the end of the short header.
run() -> ?MAKE_MAP(caller_key, caller_value).
//- /include/map.hrl
-define(MAKE_MAP(K, V), #{header_key => V, K => header_value}).
"#;
    let (db, files, _) = RootDatabase::with_many_files(fixture);
    let sema = Semantic::new(&db);
    let mut observations = Vec::new();
    for macros in [
        MacroStrategy::Expand,
        MacroStrategy::ExpandButIncludeMacroCall,
    ] {
        let pattern = SsrRule::parse_str(&db, "ssr: #{_@@Keys => _@@Vals}.").unwrap();
        let mut finder = MatchFinder::in_context(
            &sema,
            Strategy {
                macros,
                parens: ParenStrategy::InvisibleParens,
            },
            SsrSearchScope::FunctionsOnly(files[0]),
        );
        finder.add_search_pattern(pattern);
        let matches = finder.matches().flattened();
        let [matched] = matches.matches.as_slice() else {
            panic!(
                "expected one map match under {macros:?}, got {}",
                matches.matches.len()
            );
        };
        let body = matched.matched_node_body.get_body(&sema).unwrap();
        for (name, expected_files, expected_text) in [
            (
                "_@@Keys",
                [files[1], files[0]],
                ["header_key", "caller_key"],
            ),
            (
                "_@@Vals",
                [files[0], files[1]],
                ["caller_value", "header_value"],
            ),
        ] {
            let binding = matched.get_placeholder_glob_match(name).unwrap();
            let origins: Vec<_> = binding
                .code_ids()
                .unwrap()
                .iter()
                .map(|id| {
                    body.range_for_any(&sema, id.any_expr_id().unwrap())
                        .unwrap()
                })
                .collect();
            let origin_files: Vec<_> = origins.iter().map(|origin| origin.file_id).collect();
            let expected_files = expected_files.to_vec();
            let expected_text = expected_text.map(str::to_owned).to_vec();
            assert_eq_expected!(expected_files, origin_files, "{macros:?} {name}");
            assert_eq_expected!(
                expected_text,
                binding.texts(&sema, &body),
                "{macros:?} {name}"
            );
            observations.push((macros, name, origins, binding.file_range()));
        }
    }
    assert!(
        observations
            .iter()
            .all(|(_, _, _, aggregate)| aggregate.is_none()),
        "caller file {:?}, header file {:?}; mixed-origin aggregates: {observations:#?}",
        files[0],
        files[1],
    );
}

#[test]
fn ssr_glob_match_map_rest_keys_only() {
    assert_matches(
        "ssr: #{tag => error, _@@_ => _}.",
        "f() -> #{tag => error, reason => timeout, code => 42}.",
        &[("#{tag => error, reason => timeout, code => 42}", &[])],
    );
}

#[test]
fn ssr_glob_match_map_rest_keys_only_unordered() {
    // The fixed field `tag => error` is in the middle of the code map,
    // not at the start.  The glob still absorbs the other entries.
    assert_matches(
        "ssr: #{tag => error, _@@_ => _}.",
        "f() -> #{reason => timeout, tag => error, code => 42}.",
        &[("#{reason => timeout, tag => error, code => 42}", &[])],
    );
}

#[test]
fn ssr_glob_match_map_rest_keys_and_values() {
    assert_matches(
        "ssr: #{tag => error, _@@Keys => _@@Vals}.",
        "f() -> #{tag => error, reason => timeout, code => 42}.",
        &[(
            "#{tag => error, reason => timeout, code => 42}",
            &[
                ("_@@Keys", &["reason", "code"]),
                ("_@@Vals", &["timeout", "42"]),
            ],
        )],
    );
}

#[test]
fn ssr_glob_match_map_rest_empty() {
    assert_matches(
        "ssr: #{tag => error, _@@_ => _}.",
        "f() -> #{tag => error}.",
        &[("#{tag => error}", &[])],
    );
}

#[test]
fn ssr_glob_match_map_rest_empty_keys_and_values() {
    assert_matches(
        "ssr: #{tag => error, _@@Keys => _@@Vals}.",
        "f() -> #{tag => error}.",
        &[("#{tag => error}", &[("_@@Keys", &[]), ("_@@Vals", &[])])],
    );
}

#[test]
fn ssr_glob_match_map_only_glob() {
    assert_matches(
        "ssr: #{_@@_ => _}.",
        "f() -> #{a => 1, b => 2}.",
        &[("#{a => 1, b => 2}", &[])],
    );
}

#[test]
fn ssr_glob_match_map_only_glob_keys_and_values() {
    assert_matches(
        "ssr: #{_@@Keys => _@@Vals}.",
        "f() -> #{a => 1, b => 2}.",
        &[(
            "#{a => 1, b => 2}",
            &[("_@@Keys", &["a", "b"]), ("_@@Vals", &["1", "2"])],
        )],
    );
}

#[test]
fn ssr_glob_match_map_values_only() {
    assert_matches(
        "ssr: #{tag => error, _@@_ => _@@Vals}.",
        "f() -> #{tag => error, reason => timeout, code => 42}.",
        &[(
            "#{tag => error, reason => timeout, code => 42}",
            &[("_@@Vals", &["timeout", "42"])],
        )],
    );
}

#[test]
fn ssr_glob_match_map_exact_no_glob() {
    assert_matches(
        "ssr: #{tag => error}.",
        "f() -> #{tag => error, extra => field}.",
        &[],
    );
}

#[test]
fn ssr_glob_match_map_no_match_missing_fixed_key() {
    assert_matches(
        "ssr: #{tag => error, _@@_ => _}.",
        "f() -> #{reason => timeout}.",
        &[],
    );
}

#[test]
fn ssr_map_duplicate_keys_are_distinct_entries() {
    // A repeated key is two entries, not one: each occurrence has its
    // own `ExprId`. A glob on its own absorbs both.
    assert_matches(
        "ssr: #{_@@Keys => _@@Vals}.",
        "f() -> #{a => 1, a => 2}.",
        &[(
            "#{a => 1, a => 2}",
            &[("_@@Keys", &["a", "a"]), ("_@@Vals", &["1", "2"])],
        )],
    );
    // A literal entry takes the occurrence whose value it matches, and
    // the glob absorbs the other.
    assert_matches(
        "ssr: #{a => 1, _@@Keys => _@@Vals}.",
        "f() -> #{a => 1, a => 2}.",
        &[(
            "#{a => 1, a => 2}",
            &[("_@@Keys", &["a"]), ("_@@Vals", &["2"])],
        )],
    );
    // Backtracking picks the occurrence by value, not just by key: the
    // literal skips past `a => 1` to take `a => 2`, leaving the first
    // occurrence to the glob.
    assert_matches(
        "ssr: #{a => 2, _@@Keys => _@@Vals}.",
        "f() -> #{a => 1, a => 2}.",
        &[(
            "#{a => 1, a => 2}",
            &[("_@@Keys", &["a"]), ("_@@Vals", &["1"])],
        )],
    );
    // Without a glob the second entry is unmatched, so the whole map
    // fails.
    assert_matches("ssr: #{a => 1}.", "f() -> #{a => 1, a => 2}.", &[]);
}

#[test]
fn ssr_glob_match_map_bare_underscores_is_literal_match() {
    // `_ => _` has no globs or placeholders — it is a literal key
    // match, not a wildcard.  No validation error; just no match.
    assert_matches("ssr: #{_ => _}.", "f() -> #{a => 1, b => 2}.", &[]);
}

#[test]
fn ssr_glob_match_map_single_placeholder_value_rejected() {
    expect![[r#"
        "Parse error: in a map glob entry, the non-glob side must be bare underscore (`_`) or a glob placeholder (`_@@Name`)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: #{_@@K => _@V}."));
}

#[test]
fn ssr_glob_match_map_non_underscore_key_with_glob_value_rejected() {
    expect![[r#"
        "Parse error: in a map glob entry, the non-glob side must be bare underscore (`_`) or a glob placeholder (`_@@Name`)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: #{a => _@@V}."));
}

#[test]
fn ssr_glob_match_map_bare_underscore_key_with_glob_value() {
    assert_matches(
        "ssr: #{tag => error, _ => _@@Vals}.",
        "f() -> #{tag => error, reason => timeout, code => 42}.",
        &[(
            "#{tag => error, reason => timeout, code => 42}",
            &[("_@@Vals", &["timeout", "42"])],
        )],
    );
}

#[test]
fn ssr_glob_match_map_bare_underscore_key_with_glob_value_named_last() {
    assert_matches(
        "ssr: #{_ => _@@Vals, tag => error}.",
        "f() -> #{tag => error, reason => timeout, code => 42}.",
        &[(
            "#{tag => error, reason => timeout, code => 42}",
            &[("_@@Vals", &["timeout", "42"])],
        )],
    );
}

#[test]
fn ssr_glob_match_map_two_value_only_glob_entries_rejected() {
    expect![[r#"
        "Parse error: at most one glob entry allowed per map (found 2)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: #{_ => _@@V1, _ => _@@V2}."));
}

#[test]
fn ssr_glob_match_map_key_glob_plus_value_only_glob_rejected() {
    expect![[r#"
        "Parse error: at most one glob entry allowed per map (found 2)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: #{_@@K => _, _ => _@@V}."));
}

#[test]
fn ssr_glob_map_cross_occurrence_equivalent_matches() {
    assert_matches(
        "ssr: foo(#{_@@X => _}, {_@@X}).",
        "f() -> foo(#{a => 1}, {a}).",
        &[("foo(#{a => 1}, {a})", &[("_@@X", &["a", "a"])])],
    );
}

#[test]
fn ssr_glob_map_cross_occurrence_non_equivalent_does_not_match() {
    assert_matches(
        "ssr: foo(#{_@@X => _}, {_@@X}).",
        "f() -> foo(#{a => 1}, {b}).",
        &[],
    );
}

/// A placeholder key matches anything, so a guarded key can only be
/// found if the matcher reconsiders its first choice. Each guard below
/// picks out its own entry, and the glob absorbs the other two.
#[test]
fn ssr_glob_map_placeholder_key_with_guard_matches_each_key() {
    let code = "f() -> #{alpha => A, beta => B, gamma => C}.";
    let whole = "#{alpha => A, beta => B, gamma => C}";

    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where _@K == alpha.",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["beta", "gamma"]),
                ("_@@VV", &["B", "C"]),
                ("_@K", &["alpha"]),
                ("_@Val", &["A"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where _@K == beta.",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["alpha", "gamma"]),
                ("_@@VV", &["A", "C"]),
                ("_@K", &["beta"]),
                ("_@Val", &["B"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where _@K == gamma.",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["alpha", "beta"]),
                ("_@@VV", &["A", "B"]),
                ("_@K", &["gamma"]),
                ("_@Val", &["C"]),
            ],
        )],
    );

    // A guard naming a key the map does not have still fails.
    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where _@K == delta.",
        code,
        &[],
    );

    // The literal-key form is unchanged at every position.
    assert_matches(
        "ssr: #{beta => _@Val, _@@KK => _@@VV}.",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["alpha", "gamma"]),
                ("_@@VV", &["A", "C"]),
                ("_@Val", &["B"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #{gamma => _@Val, _@@KK => _@@VV}.",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["alpha", "beta"]),
                ("_@@VV", &["A", "B"]),
                ("_@Val", &["C"]),
            ],
        )],
    );
}

#[test]
fn ssr_map_placeholder_key_backtracks_on_value_mismatch() {
    // The placeholder key fits `alpha` first, but its value doesn't;
    // the matcher has to reconsider and take `beta`.
    assert_matches(
        "ssr: #{_@K => 42, _@@KK => _@@VV}.",
        "f() -> #{alpha => 1, beta => 42}.",
        &[(
            "#{alpha => 1, beta => 42}",
            &[("_@@KK", &["alpha"]), ("_@@VV", &["1"]), ("_@K", &["beta"])],
        )],
    );
    // No entry has the value, so the whole map fails.
    assert_matches(
        "ssr: #{_@K => 42, _@@KK => _@@VV}.",
        "f() -> #{alpha => 1, beta => 2}.",
        &[],
    );
}

#[test]
fn ssr_map_literal_key_backtracks_over_duplicate_keys() {
    // Two entries share a key and only the second has the value the
    // pattern wants, so first-fit on the key alone is not enough.
    assert_matches(
        "ssr: #{a => 1, _@@KK => _@@VV}.",
        "f() -> #{a => 2, a => 1}.",
        &[("#{a => 2, a => 1}", &[("_@@KK", &["a"]), ("_@@VV", &["2"])])],
    );
}

#[test]
fn ssr_map_repeated_placeholder_across_entries() {
    // `_@V` spans two entries, so the placeholder key can only take a
    // field whose value matches what the literal key already bound.
    // Probing an entry on its own cannot see that, so the choice is
    // only rejected once the assignment is replayed for real.
    assert_matches(
        "ssr: #{alpha => _@V, _@K => _@V, _@@KK => _@@VV}.",
        "f() -> #{alpha => 1, beta => 2, gamma => 1}.",
        &[(
            "#{alpha => 1, beta => 2, gamma => 1}",
            &[
                ("_@@KK", &["beta"]),
                ("_@@VV", &["2"]),
                ("_@K", &["gamma"]),
                ("_@V", &["1", "1"]),
            ],
        )],
    );
    // No other field shares the value, so there is nothing to bind.
    assert_matches(
        "ssr: #{alpha => _@V, _@K => _@V, _@@KK => _@@VV}.",
        "f() -> #{alpha => 1, beta => 2, gamma => 3}.",
        &[],
    );
}

#[test]
fn ssr_map_impossible_entry_fails_without_searching() {
    // `_@K3` can match no field, which is discovered while collecting
    // candidates — before any assignment is attempted. Behavioural
    // check only; the point is that it does not walk 100 x 99 x 98
    // combinations to find out.
    let fields: Vec<String> = (0..100).map(|i| format!("f{i} => {i}")).collect();
    let code = format!("f() -> #{{{}}}.", fields.join(", "));
    assert_matches(
        "ssr: #{_@K1 => _@V1, _@K2 => _@V2, _@K3 => 999999, _@@KK => _@@VV}.",
        &code,
        &[],
    );
}

#[test]
fn ssr_map_fields_must_share_a_where_alternative() {
    // The first structural assignment binds (a, c), but those fields
    // are admitted by different alternatives. Both (a, d) and (b, c)
    // are valid; the matcher only needs to return the first of them.
    for extra in [0, 64] {
        let mut alternatives: Vec<_> = (0..extra).map(|i| format!("_@K1 == unused{i}")).collect();
        alternatives.extend(["_@K1 == a, _@K2 == d".into(), "_@K1 == b, _@K2 == c".into()]);
        let pattern = format!(
            "ssr: #{{_@K1 => 1, _@K2 => 2, _@@Keys => _@@Values}} where {}.",
            alternatives.join("; ")
        );
        assert_matches(
            &pattern,
            "f() -> #{a => 1, b => 1, c => 2, d => 2}.",
            &[(
                "#{a => 1, b => 1, c => 2, d => 2}",
                &[
                    ("_@@Keys", &["b", "c"]),
                    ("_@@Values", &["1", "2"]),
                    ("_@K1", &["a"]),
                    ("_@K2", &["d"]),
                ],
            )],
        );
        assert_matches(&pattern, "f() -> #{a => 1, c => 2}.", &[]);
    }
}

#[test]
fn ssr_map_two_guarded_placeholder_keys() {
    // Both placeholder keys are guarded, and the assignment that
    // satisfies both is not the one either would pick on its own.
    assert_matches(
        "ssr: #{_@K1 => _@V1, _@K2 => _@V2, _@@KK => _@@VV} where _@K1 == gamma, _@K2 == alpha.",
        "f() -> #{alpha => A, beta => B, gamma => C}.",
        &[(
            "#{alpha => A, beta => B, gamma => C}",
            &[
                ("_@@KK", &["beta"]),
                ("_@@VV", &["B"]),
                ("_@K1", &["gamma"]),
                ("_@K2", &["alpha"]),
                ("_@V1", &["C"]),
                ("_@V2", &["A"]),
            ],
        )],
    );
}

/// The other form of per-placeholder condition. A kind guard picks out
/// its entry exactly as an equality guard does, and the glob absorbs
/// the rest.
#[test]
fn ssr_map_placeholder_key_with_kind_guard() {
    let code = "f() -> #{alpha => A, 42 => B}.";
    let whole = "#{alpha => A, 42 => B}";

    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where is_integer(_@K).",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["alpha"]),
                ("_@@VV", &["A"]),
                ("_@K", &["42"]),
                ("_@Val", &["B"]),
            ],
        )],
    );
    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where is_atom(_@K).",
        code,
        &[(
            whole,
            &[
                ("_@@KK", &["42"]),
                ("_@@VV", &["B"]),
                ("_@K", &["alpha"]),
                ("_@Val", &["A"]),
            ],
        )],
    );
    // No entry is of the kind asked for.
    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where is_tuple(_@K).",
        code,
        &[],
    );
}

/// Candidate probes cannot evaluate relations. After binding the key and
/// value, the field search can use the relation to try the next field.
#[test]
fn ssr_map_placeholder_key_relational_guard_not_pushed_down() {
    let pattern = "ssr: #{_@K => _@Val, _@@KK => _@@VV} where _@K == _@Val.";
    assert_matches(
        pattern,
        "f() -> #{alpha => 1, beta => beta}.",
        &[(
            "#{alpha => 1, beta => beta}",
            &[
                ("_@@KK", &["alpha"]),
                ("_@@VV", &["1"]),
                ("_@K", &["beta"]),
                ("_@Val", &["beta"]),
            ],
        )],
    );
    assert_matches(pattern, "f() -> #{alpha => 1, beta => 2}.", &[]);
}

#[test]
fn ssr_map_relation_uses_bindings_from_different_fields() {
    assert_matches(
        "ssr: #{_@K => left, _@Other => _@V, _@@Keys => _@@Values} where _@K == _@V.",
        "f() -> #{a => left, b => b, c => a}.",
        &[(
            "#{a => left, b => b, c => a}",
            &[
                ("_@@Keys", &["b"]),
                ("_@@Values", &["b"]),
                ("_@K", &["a"]),
                ("_@Other", &["c"]),
                ("_@V", &["a"]),
            ],
        )],
    );
}

#[test]
fn ssr_map_negated_relation_waits_for_both_bindings() {
    let pattern = "ssr: #{_@K => _@V, _@@Keys => _@@Values} where not (_@K == _@V).";
    assert_matches(
        pattern,
        "f() -> #{a => a, b => 2}.",
        &[(
            "#{a => a, b => 2}",
            &[
                ("_@@Keys", &["a"]),
                ("_@@Values", &["a"]),
                ("_@K", &["b"]),
                ("_@V", &["2"]),
            ],
        )],
    );
    assert_matches(pattern, "f() -> #{a => a, b => b}.", &[]);
}

/// A decidable alternative stays preferred over one awaiting more bindings.
#[test]
fn ssr_map_relational_alternative_beside_a_decidable_one() {
    assert_matches(
        "ssr: #{_@K => _@Val, _@@KK => _@@VV} where _@K == beta ; _@K == _@Val.",
        "f() -> #{alpha => 1, beta => 2}.",
        &[(
            "#{alpha => 1, beta => 2}",
            &[
                ("_@@KK", &["alpha"]),
                ("_@@VV", &["1"]),
                ("_@K", &["beta"]),
                ("_@Val", &["2"]),
            ],
        )],
    );
}

/// Record fields are assigned by the same code as map entries, with
/// `'@K'` — the atom placeholder, since a field name must be an atom —
/// in place of a placeholder key. `'@K'` fits `k1` first, its value
/// does not match, so the search has to reconsider and take `k2`.
#[test]
fn ssr_record_placeholder_field_backtracks_on_value_mismatch() {
    assert_matches(
        "ssr: #foo{'@K' = 42, '@K2' = _@V2}.",
        "fn() -> X = #foo{k1 = 1, k2 = 42}, X.",
        &[(
            "#foo{k1 = 1, k2 = 42}",
            &[("@K", &["k2"]), ("@K2", &["k1"]), ("_@V2", &["1"])],
        )],
    );
    // No field has the value, so the whole record fails either way.
    assert_matches(
        "ssr: #foo{'@K' = 42, '@K2' = _@V2}.",
        "fn() -> X = #foo{k1 = 1, k2 = 2}, X.",
        &[],
    );
}

// -----------------------------------------------------------------
// Glob: map update fields.
// -----------------------------------------------------------------

#[test]
fn ssr_glob_match_map_update_rest() {
    assert_matches(
        "ssr: _@M#{tag := error, _@@_ := _}.",
        "f(M) -> M#{tag := error, reason := timeout}.",
        &[("M#{tag := error, reason := timeout}", &[("_@M", &["M"])])],
    );
}

#[test]
fn ssr_glob_match_map_update_rest_named_last() {
    assert_matches(
        "ssr: _@M#{_@@_ := _, tag := error}.",
        "f(M) -> M#{tag := error, reason := timeout}.",
        &[("M#{tag := error, reason := timeout}", &[("_@M", &["M"])])],
    );
}

#[test]
fn ssr_glob_match_map_update_rest_empty() {
    assert_matches(
        "ssr: _@M#{tag := error, _@@_ := _}.",
        "f(M) -> M#{tag := error}.",
        &[("M#{tag := error}", &[("_@M", &["M"])])],
    );
}

#[test]
fn ssr_glob_match_map_update_two_glob_entries_rejected() {
    expect![[r#"
        "Parse error: at most one glob entry allowed per map (found 2)"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: _@M#{_@@K1 := _, _@@K2 := _}."));
}

#[test]
fn ssr_glob_match_map_update_value_glob() {
    assert_matches(
        "ssr: _@M#{tag := error, _ := _@@V}.",
        "f(M) -> M#{tag := error, reason := timeout}.",
        &[(
            "M#{tag := error, reason := timeout}",
            &[("_@@V", &["timeout"]), ("_@M", &["M"])],
        )],
    );
}

#[test]
fn ssr_glob_match_map_update_value_glob_cross_occurrence() {
    assert_matches(
        "ssr: foo(_@M#{tag := error, _ := _@@V}, {_@@V}).",
        "f(M) -> foo(M#{tag := error, reason := timeout}, {timeout}).",
        &[(
            "foo(M#{tag := error, reason := timeout}, {timeout})",
            &[("_@@V", &["timeout", "timeout"]), ("_@M", &["M"])],
        )],
    );
}

// -----------------------------------------------------------------
// Glob: cross-occurrence equivalence and public retrieval API
// (commit 5).
// -----------------------------------------------------------------

#[test]
fn ssr_glob_repeated_var_equivalent_matches() {
    // Same `_@@X` in two separate sequences (nested tuples within a
    // call) must bind to element-wise-equivalent slices. One glob per
    // sequence is still enforced by commit-3 validation, so the
    // repetition has to live in different parents.
    assert_matches(
        "ssr: foo({_@@X}, {_@@X}).",
        "f() -> foo({a, b}, {a, b}).",
        &[("foo({a, b}, {a, b})", &[("_@@X", &["a", "b", "a", "b"])])],
    );
}

#[test]
fn ssr_glob_repeated_var_non_equivalent_does_not_match() {
    // Second tuple binds [a, c]; not equivalent to [a, b] from the first.
    assert_matches(
        "ssr: foo({_@@X}, {_@@X}).",
        "f() -> foo({a, b}, {a, c}).",
        &[],
    );
}

#[test]
fn ssr_glob_repeated_var_different_lengths_does_not_match() {
    // Length mismatch fails equivalence even when elements would
    // individually compare equal.
    assert_matches("ssr: foo({_@@X}, {_@@X}).", "f() -> foo({a}, {a, b}).", &[]);
    assert_matches("ssr: foo({_@@X}, {_@@X}).", "f() -> foo({a}, {a, a}).", &[]);
}

#[test]
fn ssr_glob_repeated_var_both_empty_matches() {
    // Two empty globs in different sequences are trivially equivalent.
    assert_matches(
        "ssr: foo({a, _@@X, b}, {c, _@@X, d}).",
        "f() -> foo({a, b}, {c, d}).",
        &[("foo({a, b}, {c, d})", &[("_@@X", &[])])],
    );
}

#[test]
fn ssr_glob_placeholder_glob_texts_api() {
    // Verify `placeholder_glob_texts` returns per-element source texts
    // in order.
    let (db, file_id) = RootDatabase::with_single_file("f() -> {a, b, c, d}.");
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(&db, "ssr: {a, _@@Rest}.").unwrap();
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };
    let mut finder = MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(file_id));
    finder.add_search_pattern(pattern);
    let matches = finder.matches().flattened();
    assert_eq_expected!(1, matches.matches.len(), "expected one match");
    let m = &matches.matches[0];
    let expected_texts = Some(vec!["b".to_string(), "c".to_string(), "d".to_string()]);
    assert_eq_expected!(expected_texts, m.placeholder_glob_texts(&sema, "_@@Rest"));
    let ranges = m
        .placeholder_glob_ranges(&sema, "_@@Rest")
        .expect("expected per-element ranges");
    assert_eq_expected!(3, ranges.len());
    // The overall span covers the joined matched slice.
    let overall = m
        .placeholder_glob_range("_@@Rest")
        .expect("expected overall range");
    assert_eq_expected!(ranges[0].start(), overall.start());
    assert_eq_expected!(ranges[2].end(), overall.end());
}

#[test]
fn ssr_glob_placeholder_glob_texts_empty() {
    // For an empty glob match, `placeholder_glob_texts` returns an
    // empty vector and `placeholder_glob_range` returns an empty range.
    let (db, file_id) = RootDatabase::with_single_file("f() -> {a, b}.");
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(&db, "ssr: {a, _@@X, b}.").unwrap();
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };
    let mut finder = MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(file_id));
    finder.add_search_pattern(pattern);
    let matches = finder.matches().flattened();
    assert_eq_expected!(1, matches.matches.len());
    let m = &matches.matches[0];
    let expected_texts: Option<Vec<String>> = Some(Vec::new());
    assert_eq_expected!(expected_texts, m.placeholder_glob_texts(&sema, "_@@X"));
    let range = m.placeholder_glob_range("_@@X").expect("range present");
    assert!(range.is_empty(), "empty glob should have empty range");
}

#[test]
fn ssr_glob_get_placeholder_glob_match_returns_none_for_singles() {
    let (db, file_id) = RootDatabase::with_single_file("f() -> foo(1).");
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(&db, "ssr: foo(_@X).").unwrap();
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };
    let mut finder = MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(file_id));
    finder.add_search_pattern(pattern);
    let matches = finder.matches().flattened();
    let m = &matches.matches[0];
    assert!(m.get_placeholder_glob_match("_@X").is_none());
}

#[test]
#[should_panic(expected = "glob placeholder")]
fn ssr_glob_get_placeholder_match_panics_on_glob() {
    // `get_placeholder_match` is for single placeholders only; calling
    // it on a glob name surfaces a clear panic pointing at the glob API.
    let (db, file_id) = RootDatabase::with_single_file("f() -> {a, b, c}.");
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(&db, "ssr: {a, _@@Rest}.").unwrap();
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };
    let mut finder = MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(file_id));
    finder.add_search_pattern(pattern);
    let matches = finder.matches().flattened();
    let m = &matches.matches[0];
    // This should panic.
    let _ = m.get_placeholder_match("_@@Rest");
}

#[test]
fn ssr_invalid_where_condition_not_literal() {
    expect![[r#"
        "Parse error: Invalid `where` RHS, expecting a literal"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: {_@X = _@Y} where _@X == {Y}."));
}

#[test]
fn ssr_invalid_where_condition_not_compop() {
    expect![[r#"
        "Parse error: Invalid `where` condition"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: {_@X = _@Y} where _@X = foo."));
}

#[test]
fn ssr_invalid_where_guard_erlang_prefix_rejected() {
    // Only the local-call form (`is_atom(_@X)`) is supported. The
    // qualified form `erlang:is_atom(_@X)` is rejected because SSR's
    // match semantics for qualified calls differ from Erlang's.
    expect![[r#"
        "Parse error: Invalid `where` guard `erlang:is_atom/1`: only local-call form is supported, e.g. `is_atom(_@X)`"
    "#]]
    .assert_debug_eq(&parse_error_text(
        "ssr: f(_@A) where erlang:is_atom(_@A).",
    ));
}

#[test]
fn ssr_invalid_where_guard_unsupported_predicate() {
    // `is_float/1` is a legal Erlang guard BIF but not one SSR
    // recognises. Surface an error instead of silently dropping the
    // condition (previously this would compile but match anything).
    expect![[r#"
        "Parse error: Invalid `where` guard `is_float/1`: unsupported predicate"
    "#]]
    .assert_debug_eq(&parse_error_text("ssr: f(_@A) where is_float(_@A)."));
}

#[test]
fn ssr_match_constant_var_placeholder() {
    assert_matches(
        "ssr: _@X where _@X == A.",
        "foo(A) -> 3.",
        &[("A", &[("_@X", &["A"])])],
    );
    assert_matches(
        "ssr: _@X where _@X == _.",
        "foo(_) -> 3.",
        &[("_", &[("_@X", &["_"])])],
    );
}

// ---------------------------------------------------------------------

#[test]
fn ssr_retrieve_match_placeholder() {
    assert_match_placeholder(
        "ssr: {_@X = _@Y} where _@X =/= foo.",
        "foo() -> {foo = 3},{bar = 2}.",
        &["{bar = 2}"],
        "_@X",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 20..23,
                        },
                        code_id: AnyExprId(
                            Pat(
                                Idx::<Pat>(1),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    )
}

#[test]
fn ssr_retrieve_match_placeholder_multiple_matches() {
    assert_match_placeholder(
        "ssr: {_@X,_@X}.",
        "foo() -> {bar, bar}.",
        &["{bar, bar}"],
        "_@X",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 10..13,
                        },
                        code_id: AnyExprId(
                            Expr(
                                Idx::<Expr>(1),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 15..18,
                        },
                        code_id: AnyExprId(
                            Expr(
                                Idx::<Expr>(2),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    )
}

#[test]
fn ssr_repeated_placeholder() {
    assert_matches(
        "ssr: << _@A, _@A>>.",
        "fn(Y) -> X=1, <<X,X>>.",
        &[("<<X,X>>", &[("_@A", &["X", "X"])])],
    );
    assert_matches(
        "ssr: { _@A, _@A}.",
        "fn(Y) -> {[a,b,Y],[a,b,Y]}.",
        &[("{[a,b,Y],[a,b,Y]}", &[("_@A", &["[a,b,Y]", "[a,b,Y]"])])],
    );
    assert_matches("ssr: <<_@A, _@A>>.", "fn(Y) -> X=1, <<X,Y>>.", &[]);
}

#[test]
fn ssr_do_not_match_pattern_missing() {
    assert_matches(
        "ssr: maps:update(_@Key,_@Value,_@Map).",
        r#"
         g() ->
             <<$",$\\,194,181,$A,$">> =
                   """
                   "\\µA"
                   """.
         "#,
        &[],
    );
}

#[test]
fn ssr_complex_match() {
    assert_matches(
        "ssr: lists:foldl(fun({_@Key,_@Value}, _@Acc) -> _@Acc#{_@Key => _@Value} end, #{}, _@List).",
        r#"
         fn(List) -> lists:foldl(fun({K,V}, Acc) -> Acc#{K => V} end, #{}, List).
         "#,
        &[(
            "lists:foldl(fun({K,V}, Acc) -> Acc#{K => V} end, #{}, List)",
            &[
                ("_@Acc", &["Acc", "Acc"]),
                ("_@Key", &["K", "K"]),
                ("_@List", &["List"]),
                ("_@Value", &["V", "V"]),
            ],
        )],
    );
}

#[test]
fn ssr_matches_in_multiple_forms() {
    assert_matches(
        "ssr: {_@A, 3}.",
        r#"
         fn({a, 3}) -> ok;
         fn({b, 3}) -> ok.
         "#,
        &[
            ("{a, 3}", &[("_@A", &["a"])]),
            ("{b, 3}", &[("_@A", &["b"])]),
        ],
    );
}

#[test]
fn ssr_comments_in_match() {
    let pattern = "ssr: << _@A, _@B>>.";
    let code = r#"
                 foo() ->
                    <<{ % preceding comment
                        3},
                        { 3 % following comment
                        }>>.
                "#;
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };

    let (db, position, _selections) = single_file(code);
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(sema.db, pattern).unwrap();
    let mut match_finder =
        MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(position.file_id));
    match_finder.debug_print = false;
    match_finder.add_search_pattern(pattern);
    let matches = match_finder.matches().flattened();
    let match_ = matches.matches[0].clone(); // Its a test, panic is fine.
    expect![[r#"
        Some(
            [
                Comment {
                    syntax: COMMENT@16..35
                      COMMENT@16..35 "% preceding comment"
                    ,
                },
                Comment {
                    syntax: COMMENT@58..77
                      COMMENT@58..77 "% following comment"
                    ,
                },
            ],
        )
    "#]]
    .assert_debug_eq(&match_.comments(&sema));

    let a_match = match_.get_placeholder_match("_@A").unwrap();
    let (_body, body_map) = match_.matched_node_body.get_body_and_map(&sema).unwrap();
    expect![[r#"
        Some(
            [
                Comment {
                    syntax: COMMENT@16..35
                      COMMENT@16..35 "% preceding comment"
                    ,
                },
            ],
        )
    "#]]
    .assert_debug_eq(&a_match.comments(&sema, &body_map));

    let b_match = match_.get_placeholder_match("_@B").unwrap();
    expect![[r#"
        Some(
            [
                Comment {
                    syntax: COMMENT@58..77
                      COMMENT@58..77 "% following comment"
                    ,
                },
            ],
        )
    "#]]
    .assert_debug_eq(&b_match.comments(&sema, &body_map));
}

#[test]
fn ssr_underscore_pattern_in_code_does_not_match_atom_in_ssr_single_branch() {
    assert_matches(
        "ssr: case X of foo -> 1 end.",
        "foo(X) -> case X of _ -> 1 end.",
        &[],
    )
}

#[test]
fn ssr_underscore_pattern_in_code_does_not_match_atom_in_ssr_multi_branch() {
    assert_matches(
        "ssr: case X of true -> a; false -> b end.",
        "foo(X) -> case X of true -> a; _ -> b end.",
        &[],
    );
}

#[test]
fn ssr_patterns_and_branches_correspond() {
    assert_match_placeholder(
        "ssr: case X of a -> _@BranchA; _@PatB -> _@BranchB end.",
        "foo(X) -> case X of a -> branch_a; _ -> branch_b end.",
        &["case X of a -> branch_a; _ -> branch_b end"],
        "_@BranchA",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 25..33,
                        },
                        code_id: AnyExprId(
                            Expr(
                                Idx::<Expr>(2),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    );
    assert_match_placeholder(
        "ssr: case X of a -> _@BranchA; _@PatB -> _@BranchB end.",
        "foo(X) -> case X of a -> branch_a; _ -> branch_b end.",
        &["case X of a -> branch_a; _ -> branch_b end"],
        "_@PatB",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 35..36,
                        },
                        code_id: AnyExprId(
                            Pat(
                                Idx::<Pat>(2),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    );
    assert_match_placeholder(
        "ssr: case X of a -> _@BranchA; _@PatB -> _@BranchB end.",
        "foo(X) -> case X of a -> branch_a; _ -> branch_b end.",
        &["case X of a -> branch_a; _ -> branch_b end"],
        "_@BranchB",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 40..48,
                        },
                        code_id: AnyExprId(
                            Expr(
                                Idx::<Expr>(3),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    );
}

#[test]
fn ssr_placeholder_does_not_match_already_matched_arm() {
    assert_match_placeholder(
        "ssr: case X of foo -> bar; _@Pat -> _@Branch end.",
        "foo(X) -> case X of foo -> bar; pat -> branch end.",
        &["case X of foo -> bar; pat -> branch end"],
        "_@Pat",
        expect![[r#"
            Some(
                [
                    Single {
                        range: FileRange {
                            file_id: FileId(
                                0,
                            ),
                            range: 32..35,
                        },
                        code_id: AnyExprId(
                            Pat(
                                Idx::<Pat>(2),
                            ),
                        ),
                        inner_matches: SsrMatches {
                            matches: [],
                        },
                    },
                ],
            )
        "#]],
    )
}

#[test]
fn ssr_predicates_on_match_expr_pat() {
    let pattern = "ssr: {_@S, _@V, _@A}.";
    let code = r#"
                %-compile({"str", var, atom}).
                %-type foo(V) :: {"str", V, atom}.
                foo({"hello", Var, atom}) -> {"str", Var, aa}.

                "#;
    let strategy = Strategy {
        macros: MacroStrategy::Expand,
        parens: ParenStrategy::InvisibleParens,
    };

    let (db, position, _selections) = single_file(code);
    let sema = Semantic::new(&db);
    let pattern = SsrRule::parse_str(sema.db, pattern).unwrap();
    let mut match_finder =
        MatchFinder::in_context(&sema, strategy, SsrSearchScope::WholeFile(position.file_id));
    match_finder.debug_print = false;
    match_finder.add_search_pattern(pattern);
    let matches = match_finder.matches().flattened();

    let match_pat = matches.matches[0].clone(); // Its a test, panic is fine.
    expect![[r#"
        Some(
            Normal(
                "hello",
            ),
        )
    "#]]
    .assert_debug_eq(&match_pat.placeholder_is_string(&sema, "_@S"));
    assert!(match_pat.placeholder_is_var(&sema, "_@S").is_none());
    assert!(match_pat.placeholder_is_atom(&sema, "_@S").is_none());

    // ------------

    assert!(match_pat.placeholder_is_string(&sema, "_@V").is_none());
    expect![[r#"
        Some(
            Var(
                u!("Var"),
            ),
        )
    "#]]
    .assert_debug_eq(&match_pat.placeholder_is_var(&sema, "_@V"));
    assert!(match_pat.placeholder_is_atom(&sema, "_@V").is_none());

    // ------------

    assert!(match_pat.placeholder_is_string(&sema, "_@A").is_none());
    assert!(match_pat.placeholder_is_var(&sema, "_@A").is_none());
    expect![[r#"
        Some(
            Atom(
                u!("atom"),
            ),
        )
    "#]]
    .assert_debug_eq(&match_pat.placeholder_is_atom(&sema, "_@A"));

    // ----------------------
    let match_expr = matches.matches[1].clone(); // Its a test, panic is fine.
    assert!(match_expr.placeholder_is_string(&sema, "_@V").is_none());
    expect![[r#"
        Some(
            Var(
                u!("Var"),
            ),
        )
    "#]]
    .assert_debug_eq(&match_expr.placeholder_is_var(&sema, "_@V"));
    assert!(match_expr.placeholder_is_atom(&sema, "_@V").is_none());

    // ------------

    assert!(match_expr.placeholder_is_string(&sema, "_@V").is_none());
    expect![[r#"
        Some(
            Var(
                u!("Var"),
            ),
        )
    "#]]
    .assert_debug_eq(&match_expr.placeholder_is_var(&sema, "_@V"));
    assert!(match_expr.placeholder_is_atom(&sema, "_@V").is_none());

    // ------------

    assert!(match_expr.placeholder_is_string(&sema, "_@A").is_none());
    assert!(match_expr.placeholder_is_var(&sema, "_@A").is_none());
    expect![[r#"
        Some(
            Atom(
                u!("aa"),
            ),
        )
    "#]]
    .assert_debug_eq(&match_expr.placeholder_is_atom(&sema, "_@A"));
}

// ---------------------------------------------------------------------
// Native records (EEP 79)

#[test]
fn ssr_native_record_qualified_create() {
    assert_matches(
        "ssr: #mod:name{k1 = _@A, k2 = _@B}.",
        "fn() -> X = #mod:name{k1 = a, k2 = <<\"blah\">>}, X.",
        &[(
            "#mod:name{k1 = a, k2 = <<\"blah\">>}",
            &[("_@A", &["a"]), ("_@B", &["<<\"blah\">>"])],
        )],
    );
}

#[test]
fn ssr_native_record_qualified_create_wrong_name() {
    assert_matches(
        "ssr: #mod:name{k1 = _@A}.",
        "fn() -> X = #mod:other{k1 = a}, X.",
        &[],
    );
    assert_matches(
        "ssr: #mod:name{k1 = _@A}.",
        "fn() -> X = #other:name{k1 = a}, X.",
        &[],
    );
}

#[test]
fn ssr_native_record_qualified_create_unordered() {
    assert_matches(
        "ssr: #mod:name{k1 = _@A, k2 = _@B, k3 = _@C}.",
        "fn() -> X = #mod:name{k2 = a, k3 = <<\"blah\">>, k1 = {c, d}}, X.",
        &[(
            "#mod:name{k2 = a, k3 = <<\"blah\">>, k1 = {c, d}}",
            &[
                ("_@A", &["{c, d}"]),
                ("_@B", &["a"]),
                ("_@C", &["<<\"blah\">>"]),
            ],
        )],
    );
}

#[test]
fn ssr_native_record_anon_create() {
    assert_matches(
        "ssr: #_{k1 = _@A, k2 = _@B}.",
        "fn() -> X = #_{k1 = a, k2 = <<\"blah\">>}, X.",
        &[(
            "#_{k1 = a, k2 = <<\"blah\">>}",
            &[("_@A", &["a"]), ("_@B", &["<<\"blah\">>"])],
        )],
    );
}

#[test]
fn ssr_native_record_anon_does_not_match_qualified() {
    assert_matches(
        "ssr: #_{k1 = _@A}.",
        "fn() -> X = #mod:name{k1 = a}, X.",
        &[],
    );
}

#[test]
fn ssr_native_record_qualified_update() {
    assert_matches(
        "ssr: _@A#mod:name{field = _@B}.",
        "bar(List) -> XX = 1, List#mod:name{field = XX}.",
        &[(
            "List#mod:name{field = XX}",
            &[("_@A", &["List"]), ("_@B", &["XX"])],
        )],
    );
}

#[test]
fn ssr_native_record_qualified_update_wrong_name() {
    assert_matches(
        "ssr: _@A#mod:name{field = _@B}.",
        "bar(List) -> XX = 1, List#mod:other{field = XX}.",
        &[],
    );
}

#[test]
fn ssr_native_record_anon_update() {
    assert_matches(
        "ssr: _@A#_{field = _@B}.",
        "bar(List) -> XX = 1, List#_{field = XX}.",
        &[(
            "List#_{field = XX}",
            &[("_@A", &["List"]), ("_@B", &["XX"])],
        )],
    );
}

#[test]
fn ssr_native_record_qualified_field_access() {
    assert_matches(
        "ssr: _@A#mod:name.field.",
        "bar(List) -> XX = List#mod:name.field, XX.",
        &[("List#mod:name.field", &[("_@A", &["List"])])],
    );
}

#[test]
fn ssr_native_record_qualified_field_access_wrong_name() {
    assert_matches(
        "ssr: _@A#mod:name.field.",
        "bar(List) -> XX = List#mod:other.field, XX.",
        &[],
    );
}

#[test]
fn ssr_native_record_qualified_field_access_wrong_field() {
    assert_matches(
        "ssr: _@A#mod:name.field.",
        "bar(List) -> XX = List#mod:name.other, XX.",
        &[],
    );
}

#[test]
fn ssr_native_record_anon_field_access() {
    assert_matches(
        "ssr: _@A#_.field.",
        "bar(List) -> XX = List#_.field, XX.",
        &[("List#_.field", &[("_@A", &["List"])])],
    );
}

// Native records in pattern position

#[test]
fn ssr_native_record_qualified_create_in_pat() {
    assert_matches(
        "ssr: #mod:name{k1 = _@A, k2 = _@B}.",
        "fn(#mod:name{k1 = X, k2 = Y}) -> {X, Y}.",
        &[(
            "#mod:name{k1 = X, k2 = Y}",
            &[("_@A", &["X"]), ("_@B", &["Y"])],
        )],
    );
}

#[test]
fn ssr_native_record_qualified_create_in_pat_wrong_name() {
    assert_matches(
        "ssr: #mod:name{k1 = _@A}.",
        "fn(#mod:other{k1 = X}) -> X.",
        &[],
    );
    assert_matches(
        "ssr: #mod:name{k1 = _@A}.",
        "fn(#other:name{k1 = X}) -> X.",
        &[],
    );
}

#[test]
fn ssr_native_record_qualified_create_in_pat_unordered() {
    assert_matches(
        "ssr: #mod:name{k1 = _@A, k2 = _@B}.",
        "fn(#mod:name{k2 = Y, k1 = X}) -> {X, Y}.",
        &[(
            "#mod:name{k2 = Y, k1 = X}",
            &[("_@A", &["X"]), ("_@B", &["Y"])],
        )],
    );
}

#[test]
fn ssr_native_record_anon_create_in_pat() {
    assert_matches(
        "ssr: #_{k1 = _@A, k2 = _@B}.",
        "fn(#_{k1 = X, k2 = Y}) -> {X, Y}.",
        &[("#_{k1 = X, k2 = Y}", &[("_@A", &["X"]), ("_@B", &["Y"])])],
    );
}

#[test]
fn ssr_native_record_anon_in_pat_does_not_match_qualified() {
    assert_matches("ssr: #_{k1 = _@A}.", "fn(#mod:name{k1 = X}) -> X.", &[]);
}

// ---------------------------------------------------------------------
// Per-placeholder kind constraints via `where is_<kind>(_@X)`.
//
// Recognised guard predicates: standard Erlang BIFs
// `is_atom/is_integer/is_function/is_list/is_tuple/is_map/is_binary`,
// plus SSR-only `is_var` and `is_call` for AST shapes without a native
// BIF.

#[test]
fn ssr_kind_constraint_atom_accept() {
    assert_matches(
        "ssr: f(_@A) where is_atom(_@A).",
        "fn() -> f(an_atom).",
        &[("f(an_atom)", &[("_@A", &["an_atom"])])],
    );
}

#[test]
fn ssr_kind_constraint_atom_reject_integer() {
    assert_matches("ssr: f(_@A) where is_atom(_@A).", "fn() -> f(42).", &[]);
}

#[test]
fn ssr_kind_constraint_integer_accept() {
    assert_matches(
        "ssr: f(_@A) where is_integer(_@A).",
        "fn() -> f(42).",
        &[("f(42)", &[("_@A", &["42"])])],
    );
}

#[test]
fn ssr_kind_constraint_list_accept() {
    assert_matches(
        "ssr: f(_@A) where is_list(_@A).",
        "fn() -> f([1, 2, 3]).",
        &[("f([1, 2, 3])", &[("_@A", &["[1, 2, 3]"])])],
    );
}

#[test]
fn ssr_kind_constraint_tuple_accept() {
    assert_matches(
        "ssr: f(_@A) where is_tuple(_@A).",
        "fn() -> f({x, y}).",
        &[("f({x, y})", &[("_@A", &["{x, y}"])])],
    );
}

#[test]
fn ssr_kind_constraint_call_accept_ssr_predicate() {
    // `is_call/1` has no Erlang BIF counterpart — it is an SSR-only
    // local predicate that matches any `Expr::Call` AST node.
    assert_matches(
        "ssr: f(_@A) where is_call(_@A).",
        "fn() -> f(g(1)).",
        &[("f(g(1))", &[("_@A", &["g(1)"])])],
    );
}

#[test]
fn ssr_kind_constraint_var_accept_ssr_predicate() {
    // `is_var/1` is also SSR-only — matches any `Expr::Var` /
    // `Pat::Var` AST node, regardless of binding state.
    assert_matches(
        "ssr: f(_@A) where is_var(_@A).",
        "fn(X) -> f(X).",
        &[("f(X)", &[("_@A", &["X"])])],
    );
}

#[test]
fn ssr_kind_constraint_cross_kind_mismatch() {
    assert_matches(
        "ssr: f(_@A) where is_function(_@A).",
        "fn() -> f([1, 2, 3]).",
        &[],
    );
}

/// `is_function/1` covers anonymous funs and `fun M:F/A` / `fun F/A`
/// captures alike — all lower to `Expr::Closure` or `Expr::CaptureFun`.
#[test]
fn ssr_kind_constraint_fun_accepts_anonymous() {
    assert_matches(
        "ssr: f(_@A) where is_function(_@A).",
        "fn() -> f(fun(X) -> X end).",
        &[("f(fun(X) -> X end)", &[("_@A", &["fun(X) -> X end"])])],
    );
}

#[test]
fn ssr_kind_constraint_fun_accepts_local_capture() {
    assert_matches(
        "ssr: f(_@A) where is_function(_@A).",
        "fn() -> f(fun func/1).",
        &[("f(fun func/1)", &[("_@A", &["fun func/1"])])],
    );
}

#[test]
fn ssr_kind_constraint_fun_accepts_remote_capture() {
    assert_matches(
        "ssr: f(_@A) where is_function(_@A).",
        "fn() -> f(fun mod:func/1).",
        &[("f(fun mod:func/1)", &[("_@A", &["fun mod:func/1"])])],
    );
}

/// `is_tuple/1` is position-agnostic: matches a tuple in either
/// expression or pattern position.
#[test]
fn ssr_kind_constraint_tuple_in_pat_position() {
    assert_matches(
        "ssr: _@A = rhs.",
        "fn() -> {x, y} = rhs.",
        &[("{x, y} = rhs", &[("_@A", &["{x, y}"])])],
    );
    assert_matches(
        "ssr: _@A = rhs where is_tuple(_@A).",
        "fn() -> {x, y} = rhs.",
        &[("{x, y} = rhs", &[("_@A", &["{x, y}"])])],
    );
}

/// Multi-placeholder AND across two different placeholders.
#[test]
fn ssr_kind_constraint_multi_placeholder_and() {
    assert_matches(
        "ssr: f(_@A, _@B) where is_tuple(_@A), is_atom(_@B).",
        "fn() -> f({x, y}, an_atom).",
        &[(
            "f({x, y}, an_atom)",
            &[("_@A", &["{x, y}"]), ("_@B", &["an_atom"])],
        )],
    );
    assert_matches(
        "ssr: f(_@A, _@B) where is_tuple(_@A), is_atom(_@B).",
        "fn() -> f({x, y}, [1, 2]).",
        &[],
    );
}

/// `Kind` and `Literal` conditions on different placeholders AND together.
#[test]
fn ssr_kind_constraint_ands_with_where_literal_diff_placeholders() {
    assert_matches(
        "ssr: f(_@A, _@B) where is_tuple(_@A), _@B == foo.",
        "fn() -> f({x}, foo).",
        &[("f({x}, foo)", &[("_@A", &["{x}"]), ("_@B", &["foo"])])],
    );
    assert_matches(
        "ssr: f(_@A, _@B) where is_tuple(_@A), _@B == foo.",
        "fn() -> f({x}, bar).",
        &[],
    );
}

/// `Kind` and `Literal` on the *same* placeholder AND together — both
/// must pass. Regression for a former `insert`-based bug that would
/// drop one of the two conditions.
#[test]
fn ssr_kind_constraint_ands_with_where_literal_same_placeholder() {
    assert_matches(
        "ssr: f(_@A) where is_atom(_@A), _@A == foo.",
        "fn() -> f(foo).",
        &[("f(foo)", &[("_@A", &["foo"])])],
    );
    assert_matches(
        "ssr: f(_@A) where is_atom(_@A), _@A == foo.",
        "fn() -> f(bar).",
        &[],
    );
    assert_matches(
        "ssr: f(_@A) where is_tuple(_@A), _@A == foo.",
        "fn() -> f(foo).",
        &[],
    );
}

/// `not is_<kind>(_@A)` negates the kind check.
#[test]
fn ssr_kind_constraint_negation() {
    assert_matches(
        "ssr: f(_@A) where not is_atom(_@A).",
        "fn() -> f(42).",
        &[("f(42)", &[("_@A", &["42"])])],
    );
    assert_matches(
        "ssr: f(_@A) where not is_atom(_@A).",
        "fn() -> f(an_atom).",
        &[],
    );
}

// ---------------------------------------------------------------------
// `;` disjunction (Erlang guard OR), with Erlang-guard precedence:
// `G1, G2 ; G3, G4` is `(G1 ∧ G2) ∨ (G3 ∧ G4)`.

/// Single-placeholder disjunction across kinds.
#[test]
fn ssr_when_or_single_placeholder_kinds() {
    let pat = "ssr: f(_@A) where is_atom(_@A); is_integer(_@A).";
    assert_matches(
        pat,
        "fn() -> f(an_atom).",
        &[("f(an_atom)", &[("_@A", &["an_atom"])])],
    );
    assert_matches(pat, "fn() -> f(42).", &[("f(42)", &[("_@A", &["42"])])]);
    assert_matches(pat, "fn() -> f([1, 2, 3]).", &[]);
}

/// Disjunction over different placeholders: either A or B is an atom.
#[test]
fn ssr_when_or_different_placeholders() {
    let pat = "ssr: f(_@A, _@B) where is_atom(_@A); is_atom(_@B).";
    assert_matches(
        pat,
        "fn() -> f(an_atom, 1).",
        &[("f(an_atom, 1)", &[("_@A", &["an_atom"]), ("_@B", &["1"])])],
    );
    assert_matches(
        pat,
        "fn() -> f(1, an_atom).",
        &[("f(1, an_atom)", &[("_@A", &["1"]), ("_@B", &["an_atom"])])],
    );
    assert_matches(
        pat,
        "fn() -> f(foo, bar).",
        &[("f(foo, bar)", &[("_@A", &["foo"]), ("_@B", &["bar"])])],
    );
    assert_matches(pat, "fn() -> f(1, 2).", &[]);
}

/// Precedence: `,` binds tighter than `;`, so the parse is
/// `(is_atom(A) ∧ is_integer(B)) ∨ is_tuple(A)`.
#[test]
fn ssr_when_or_precedence_and_binds_tighter() {
    let pat = "ssr: f(_@A, _@B) where is_atom(_@A), is_integer(_@B); is_tuple(_@A).";
    // First conjunction wins.
    assert_matches(
        pat,
        "fn() -> f(an_atom, 42).",
        &[("f(an_atom, 42)", &[("_@A", &["an_atom"]), ("_@B", &["42"])])],
    );
    // Second conjunction wins (B can be anything).
    assert_matches(
        pat,
        "fn() -> f({x, y}, ignored).",
        &[(
            "f({x, y}, ignored)",
            &[("_@A", &["{x, y}"]), ("_@B", &["ignored"])],
        )],
    );
    // Neither: A is atom (first half of conj 1 ok), but B is atom not
    // integer (conj 1 fails). A is not a tuple (conj 2 fails). No match.
    assert_matches(pat, "fn() -> f(foo, foo).", &[]);
}

/// `;` works for plain literal conditions too (no kind constraints).
#[test]
fn ssr_when_or_literal_alternatives() {
    let pat = "ssr: _@X where _@X == foo; _@X == bar.";
    assert_matches(pat, "fn() -> foo.", &[("foo", &[("_@X", &["foo"])])]);
    assert_matches(pat, "fn() -> bar.", &[("bar", &[("_@X", &["bar"])])]);
    assert_matches(pat, "fn() -> baz.", &[]);
}

/// Mixed literal + kind across alternatives.
#[test]
fn ssr_when_or_mixed_literal_and_kind() {
    let pat = "ssr: f(_@A) where _@A == foo; is_integer(_@A).";
    assert_matches(pat, "fn() -> f(foo).", &[("f(foo)", &[("_@A", &["foo"])])]);
    assert_matches(pat, "fn() -> f(42).", &[("f(42)", &[("_@A", &["42"])])]);
    // bar is an atom but not foo, and not an integer.
    assert_matches(pat, "fn() -> f(bar).", &[]);
}

#[track_caller]
fn assert_glob_macro_origins(fixture: &str, expected_texts: &[&str], contiguous: bool) {
    for macros in [
        MacroStrategy::Expand,
        MacroStrategy::ExpandButIncludeMacroCall,
    ] {
        let (db, files, _) = RootDatabase::with_many_files(fixture);
        let sema = Semantic::new(&db);
        let pattern = SsrRule::parse_str(&db, "ssr: audit:emit(_@@Args).").unwrap();
        let strategy = Strategy {
            macros,
            parens: ParenStrategy::InvisibleParens,
        };
        let mut finder =
            MatchFinder::in_context(&sema, strategy, SsrSearchScope::FunctionsOnly(files[0]));
        finder.add_search_pattern(pattern);
        let matches = finder.matches().flattened();
        assert_eq_expected!(1, matches.matches.len(), "strategy: {macros:?}");
        let matched = &matches.matches[0];
        let expected_texts = Some(expected_texts.iter().map(|s| s.to_string()).collect());
        assert_eq_expected!(
            expected_texts,
            matched.placeholder_glob_texts(&sema, "_@@Args")
        );
        let elements = matched.placeholder_glob_subids("_@@Args").unwrap();
        let body = matched.matched_node_body.get_body(&sema).unwrap();
        let origins: Vec<FileRange> = elements
            .iter()
            .map(|id| {
                body.range_for_any(&sema, id.any_expr_id().unwrap())
                    .unwrap()
            })
            .collect();
        let expected_ranges = Some(origins.iter().map(|origin| origin.range).collect());
        assert_eq_expected!(
            expected_ranges,
            matched.placeholder_glob_ranges(&sema, "_@@Args")
        );
        let range = matched.placeholder_glob_range("_@@Args");
        if contiguous {
            let expected_range = Some(TextRange::new(
                origins.first().unwrap().range.start(),
                origins.last().unwrap().range.end(),
            ));
            assert_eq_expected!(expected_range, range);
        } else {
            assert_eq_expected!(None, range, "non-contiguous origins: {origins:?}");
            assert_eq_expected!(None, matched.placeholder_ranges("_@@Args"));
            let binding = matched.get_placeholder_glob_match("_@@Args").unwrap();
            assert_eq_expected!(None, binding.file_range());
        }
    }
}

#[test]
fn ssr_glob_macro_origins_reordered() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl
-module(main).
-define(SWAP(A, B), audit:emit(B, A)).
run() -> ?SWAP(first, second).
"#,
        &["second", "first"],
        false,
    );
}

#[test]
fn ssr_glob_macro_origins_reordered_middle() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl
-module(main).
-define(SWAP(A, B, C, D), audit:emit(A, C, B, D)).
run() -> ?SWAP(first, second, third, fourth).
"#,
        &["first", "third", "second", "fourth"],
        false,
    );
}

#[test]
fn ssr_glob_macro_origins_repeated() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl
-module(main).
-define(REPEAT(A), audit:emit(A, A)).
run() -> ?REPEAT(first).
"#,
        &["first", "first"],
        false,
    );
}

#[test]
fn ssr_glob_macro_origins_cross_file_middle() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl include_path:/include
-module(main).
-include("emit.hrl").
run() -> ?EMIT(first).
//- /include/emit.hrl
-define(EMIT(A), audit:emit(begin_tag, A, end_tag)).
"#,
        &["begin_tag", "first", "end_tag"],
        false,
    );
}

#[test]
fn ssr_glob_macro_origins_mixed_same_file() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl
-module(main).
-define(EMIT(A), audit:emit(begin_tag, A)).
run() -> ?EMIT(first).
"#,
        &["begin_tag", "first"],
        false,
    );
}

#[test]
fn ssr_glob_macro_origins_cross_file_endpoints() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl include_path:/include
-module(main).
-include("emit.hrl").
run() -> ?EMIT(first).
//- /include/emit.hrl
-define(EMIT(A), audit:emit(A, end_tag)).
"#,
        &["first", "end_tag"],
        false,
    );
}

#[test]
fn ssr_glob_macro_origins_ordered_arguments() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl
-module(main).
-define(EMIT(A, B), audit:emit(A, B)).
run() -> ?EMIT(first, second).
"#,
        &["first", "second"],
        true,
    );
}

#[test]
fn ssr_glob_macro_origins_ordinary_arguments() {
    assert_glob_macro_origins(
        r#"
//- /src/main.erl
-module(main).
run() -> audit:emit(first, second).
"#,
        &["first", "second"],
        true,
    );
}
