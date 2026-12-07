---
sidebar_position: 3.6
---

# Searching with ast-grep

`elp search` also understands [ast-grep](https://ast-grep.github.io) patterns
and rules. ast-grep is a structural search and rewrite tool built on
[tree-sitter](https://tree-sitter.github.io). ELP parses Erlang with a
tree-sitter grammar, [tree-sitter-erlang](https://github.com/WhatsApp/tree-sitter-erlang),
and hands that same grammar to ast-grep, so there is nothing to install or
configure.

Compared with [SSR patterns](structural-search.md), ast-grep lets you:

- search the whole file: types, specs and attributes as well as code;
- add conditions on a match and on the code around it, with
  [YAML rules](#rules);
- [rewrite](#rewriting) the matches.

:::tip

An ast-grep pattern is Erlang code with **metavariables**: write the code you
are looking for, and replace the parts that vary with `$NAME` (one node) or
`$$$NAME` (any number of nodes).

:::

## Quick start

The examples on this page run on a small project with two modules, `demo` and
`demo_server`.

Find every `io:format` call, whatever its arguments:

```
$ elp search --ast-grep 'io:format($FMT, $$$ARGS)'
  demo: 1
      19:5-19:33::[WeakWarning] [ad-hoc:ast-grep-match] ast-grep pattern matched: io:format($FMT, $$$ARGS)
  demo_server: 2
      15:5-15:34::[WeakWarning] [ad-hoc:ast-grep-match] ast-grep pattern matched: io:format($FMT, $$$ARGS)
      20:5-20:34::[WeakWarning] [ad-hoc:ast-grep-match] ast-grep pattern matched: io:format($FMT, $$$ARGS)

Matches found in 2 modules
```

Find a variable matched against itself:

```
$ elp search --ast-grep '$X = $X'
```

Find the behaviour each module implements. A pattern that starts with `-` needs
`--` before it, or it is read as an option:

```
$ elp search --ast-grep -- '-behaviour($B).'
```

Show how `lists:append/2` calls would look with `++`, without changing any file:

```
$ elp search --ast-grep 'lists:append($A, $B)' --rewrite '$A ++ $B'
  demo: 1
      7:5-7:23::[WeakWarning] [ad-hoc:ast-grep-match] ast-grep pattern matched: lists:append($A, $B)
@@ -1,10 +1,10 @@
 -module(demo).

 -export([join/2, first/1, same/1, price/0]).

 -spec join([T], [T]) -> [T].
 join(A, B) ->
-    lists:append(A, B).
+    A ++ B.

 -spec first([T]) -> T | undefined.
 first([H | _]) -> H;

Matches found in 1 modules
```

## Metavariables

| Metavariable | Matches |
|---|---|
| `$NAME` | One node: an expression, a pattern, a type, an atom… |
| `$$$NAME` | Zero or more sibling nodes: the arguments of a call, the elements of a list or tuple, the expressions of a clause body… |
| `$_` | One node, without capturing it |
| `$$$` | Zero or more nodes, without capturing them |

A metavariable name has only uppercase letters, digits and `_`, as in ast-grep:
`$Fmt` is rejected with an error. When the same metavariable appears more than
once, every occurrence must match the same code, which is what makes `$X = $X`
work.

### `$` in Erlang

In Erlang, `$` also starts a character literal (`$a`). In a pattern, `$`
followed by an uppercase letter or `_`, and `$$$`, are metavariables; any other
`$` keeps its Erlang meaning, so `$a` and `$\n` are character literals. A `$`
inside a string, a quoted atom or a comment is matched literally:

```
$ elp search --ast-grep 'io:format("Price: $5~n", $_)'
```

A pattern cannot spell the character literal for an uppercase letter, such as
`$A`. Match it with a [rule](#rules) instead:

```yaml
id: compare-with-char-a
language: erlang
message: "comparison with $C"
rule:
  pattern: "$X =:= $C"
constraints:
  C:
    regex: '^\$A$'
```

## How patterns match

- A pattern is a single expression, without a trailing `.`, or a single form,
  ending with `.` (such as `-behaviour($B).`). A pattern that does not parse, or
  that holds several expressions or forms, is rejected.
- Patterns match **the source as written**. Macros are not expanded, and
  parentheses count: `X = (X)` does not match `X = X`. Formatting does not
  matter.
- Patterns match **anywhere in the file**. `ok` also matches the `ok` in
  `-spec price() -> ok.`, and `$M:$F($$$ARGS)` also matches the remote
  type `gen_server:from()` in a spec. Use a [rule](#rules) with `inside` or
  `not` to restrict where a pattern matches.
- In Erlang, `|` is both a type union (`ok | error`) and list cons (`[H | T]`),
  and both are the same kind of node: `$A | $B` matches both.

## Output and options

The output is the same as for [SSR](structural-search.md#output): matches are
grouped by module, the context flags (`--show-source`, `-A`, `-B`, `-C`) work,
and so does `--format json`. Matches of patterns given on the command line are
reported under `ad-hoc:ast-grep-match`. In JSON output, `placeholders` lists what
each metavariable matched, under its name without the `$`:

```
$ elp search --ast-grep --format json --module demo '$X = $X'
{"path":"src/demo.erl","line":15,"char":5,"endLine":15,"endChar":10,"code":"ELP","severity":"disabled","name":"ad-hoc:ast-grep-match (ad-hoc:ast-grep-match)","original":null,"replacement":null,"description":"ast-grep pattern matched: $X = $X","docPath":null,"placeholders":[{"name":"X","text":"X","startLine":15,"startChar":9,"endLine":15,"endChar":10}]}
```

The [scoping options](structural-search.md#scoping-the-search) (`--module`,
`--app`, `--file`, `--include-generated`, `--rebar`) work too. The SSR-only
options `--macros`, `--parens` and `--dump-config` cannot be combined with
ast-grep.

## Rules

An ast-grep [YAML rule](https://ast-grep.github.io/guide/rule-config.html)
combines a pattern with conditions: on the kind of node, on the code around the
match (`inside`, `has`, `precedes`, `follows`), on what a metavariable matched
(`constraints`), and with `all`, `any` and `not`. Pass a rule file with
`--ast-grep-rule`:

```yaml
# rules/callbacks.yml
id: io-format-in-callback
language: erlang
severity: warning
message: "io:format/2 in $F: use logger instead"
rule:
  pattern: io:format($$$ARGS)
  inside:
    kind: function_clause
    stopBy: end
    has:
      field: name
      pattern: $F
constraints:
  F:
    regex: ^handle_(call|cast|info)$
```

```
$ elp search --ast-grep-rule rules/callbacks.yml
  demo_server: 2
      15:5-15:34::[Warning] [ad-hoc:io-format-in-callback] io:format/2 in handle_call: use logger instead
      20:5-20:34::[Warning] [ad-hoc:io-format-in-callback] io:format/2 in handle_cast: use logger instead

Matches found in 1 modules
```

- `language` must be `erlang`.
- Each match is reported under `ad-hoc:<id>`, with the rule's `message`, in
  which metavariables are replaced by what they matched.
- `severity` maps to ELP severities: `hint` is a weak warning, `info` an
  information, `warning` and `error` are themselves, and rules with severity
  `off` are skipped.
- `kind` and `field` names are those of the
  [tree-sitter-erlang](https://github.com/WhatsApp/tree-sitter-erlang) grammar
  (see its `grammar.js`), such as `function_clause`, `call`, `remote`, `spec`,
  `type_alias`, `record_decl` or `pipe` (`|`). `kind` also accepts a
  comma-separated list: `kind: spec, callback`.
- A file can hold several rules, separated by `---`. `--ast-grep-rule` can be
  given several times, and combined with patterns on the command line.
- `files`, `ignores`, `labels`, `note`, `url` and `metadata` are accepted but
  have no effect.

There is no ast-grep counterpart to `--dump-config`: rules run from the command
line only.

## Rewriting

Give the patterns on the command line a rewrite template with `--rewrite`. In
the template,
metavariables stand for what they matched. Rules rewrite with their `fix`
instead, so `--rewrite` needs at least one pattern on the command line.

- Without `--apply`, ELP shows each module's rewrites as a diff and changes
  nothing. In JSON output, a match carries its `original` text and its
  `replacement`.
- With `--apply`, ELP writes the rewrites to the files.

ELP checks the template against the pattern: a template may only use the
metavariables the pattern binds, and of the same kind. Otherwise a metavariable
would be replaced by nothing:

```
$ elp search --ast-grep 'lists:append($A, $B)' --rewrite '$A ++ $C'
invalid rewrite '$A ++ $C': the rewrite uses `$C`, which the pattern does not bind

$ elp search --ast-grep 'io:format($$$ARGS)' --rewrite 'io:fwrite($ARGS)'
invalid rewrite 'io:fwrite($ARGS)': the rewrite uses `$ARGS`, but the pattern binds `$$$ARGS`
```

A few things to keep in mind:

- **Templates are text.** No parentheses are added around what a metavariable
  matched, so a rewrite can change the meaning of an expression. With
  `--rewrite '$A * 2'`, `double(X + 1)` becomes `X + 1 * 2`: write
  `--rewrite '($A) * 2'` instead.
- **Nested matches take several runs.** When two matches overlap, `--apply`
  rewrites the outer one and reports the others as skipped
  (`rewritten, 1 overlapping rewrite skipped`). Run the command again until
  there are no matches left.
- **Review the diff first.** Run without `--apply`, and apply on a clean working
  copy, so the change is easy to inspect and revert.

## Example: duplicate members in a type union

This rule finds a type union that lists the same member more than once, such as
`ok | {error, term()} | ok`, and drops the repeated member:

```yaml
id: duplicate-union-member
language: erlang
message: "$A appears twice in this union"
rule:
  pattern: "$A | $B"
  # Types only: in code, `|` is also list cons, and `[X | X]` must not become `[X]`.
  inside:
    kind: spec, callback, type_alias, opaque, nominal, field_type
    stopBy: end
constraints:
  B:
    # B is A itself, or a union with A among its members: keeping B drops one A.
    any:
      - pattern: "$A"
      - all:
          - kind: pipe
          - has:
              pattern: "$A"
              # Walk down the chain of `|`, not into a member: `x | {x, y}` has no duplicate.
              stopBy:
                not:
                  kind: pipe
fix: "$B"
```

`|` groups to the right: `x | y | z` is `x | (y | z)`. So `$A | $B` matches a
union with `$A` its first member and `$B` the rest, and the constraint keeps the
match only when the rest contains `$A` again. Keeping `$B` then drops the first
copy, and the type is unchanged because the order of union members does not
matter.

```
$ elp search --ast-grep-rule rules/union_dedup.yml
  demo_server: 2
      7:18-7:43::[WeakWarning] [ad-hoc:duplicate-union-member] ok appears twice in this union
      18:39-18:78::[WeakWarning] [ad-hoc:duplicate-union-member] {noreply, state()} appears twice in this union
@@ -1,10 +1,10 @@
 -module(demo_server).
 -behaviour(gen_server).

 -export([init/1, handle_call/3, handle_cast/2]).

 -type state() :: #{count := non_neg_integer()}.
--type reply() :: ok | {error, term()} | ok.
+-type reply() :: {error, term()} | ok.

 -spec init([]) -> {ok, state()}.
 init([]) ->
@@ -15,7 +15,7 @@
     io:format("call ~p~n", [Req]),
     {reply, ok, State}.

--spec handle_cast(term(), state()) -> {noreply, state()} | {noreply, state()}.
+-spec handle_cast(term(), state()) -> {noreply, state()}.
 handle_cast(Msg, State) ->
     io:format("cast ~p~n", [Msg]),
     {noreply, State}.

Matches found in 1 modules
```

Add `--apply` to write the changes. A duplicate inside a parenthesised
sub-union, as in `x | (y | x)`, is not found.

## Comparison with SSR

| | SSR | ast-grep |
|---|---|---|
| One node | `_@Name` | `$NAME` |
| Any number of nodes | `_@@Name` | `$$$NAME` |
| Anything, not captured | `_@_` | `$_` |
| Conditions | `where` clause | [YAML rules](#rules) |
| Searches | code | the whole file: code, types, specs, attributes |
| Macros | expanded by default | matched as written |
| Parentheses | ignored by default | significant |
| Rewriting | not implemented | `--rewrite` and `--apply` |
| Lint config | `--dump-config` | none |

## See also

- [Structural Search (SSR)](structural-search.md), the other pattern language of
  `elp search`.
- The ast-grep [pattern syntax](https://ast-grep.github.io/guide/pattern-syntax.html)
  and [rule reference](https://ast-grep.github.io/reference/yaml.html). ELP uses
  ast-grep 0.40.
- `elp search --help`, always in sync with your installed version.
