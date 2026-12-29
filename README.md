# sml-mlast

> A pure Standard ML lexer, parser, AST and pretty-printer for Standard ML '97.

[![CI](https://github.com/sjqtentacles/sml-mlast/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-mlast/actions)

A pure Standard ML **frontend for Standard ML itself**: a hand-written
`Lexer`, a recursive-descent `Parser` for the SML'97 **Core + Modules** subset,
an `Ast`, and a deterministic `PpAst` pretty-printer. No FFI, no C, no external
tools: it runs identically under [MLton](http://mlton.org/) and
[Poly/ML](https://www.polyml.org/).

This is the keystone of the SML self-tooling cluster — `sml-fmt` (formatter),
`sml-doc` (doc generator) and `sml-lsp` (language server) all build on this
tree.

```sml
val ast  = Parser.parseString "fun fact 0 = 1 | fact n = n * fact (n - 1)"
val text = PpAst.ppProgram ast
(* or, in one step: *)
val text = Mlast.format "val xs=[1,2,3]"     (* => "val xs = [1, 2, 3]" *)

(* the AST is positioned: every exp/pat/dec/spec carries a source span *)
val d :: _ = Mlast.parse "val x = 1"
val sp     = Ast.decSpan d                     (* {lo={line=0,col=0}, hi={line=0,col=9}} *)
```

## Source positions (v2)

The AST now carries **source spans**. A `Pos.pos` is a 0-based `{line, col}`
coordinate (matching the LSP convention) and a `Pos.span` is a half-open
`{lo, hi}` range (`hi` is one past the last character, also LSP-style). The
recursive node types tooling needs — `exp`, `pat`, `dec` and the `spec` items —
are encoded as `<node> * span` (e.g. `type exp = expnode * span`), so a consumer
strips a span in exactly one mechanical place. Use `Ast.expNode`/`Ast.expSpan`
(and the `pat`/`dec`/`spec` equivalents) to project, and `Ast.eraseProgram` for
span-insensitive structural equality.

This is a **breaking** change: `Lexer.tokenize` now returns
`(Token.token * Pos.span) list` and `Parser.parse` consumes that positioned
stream. The pretty-printer **ignores** spans, so the round-trip / idempotence
property below does not depend on layout.

A syntax or lexical error has a position too: `Parser.parseStringResult`
returns `Ok program` or `Error {message, span, lexical}` where `parseString`
raises `Parser.Parse message` or `Lexer.Lex message`
(`Lexer.tokenizeResult` is the lexer's counterpart).

```sml
val Parser.Error {span, ...} = Parser.parseStringResult "val x = )"
(* span = {lo={line=0,col=8}, hi={line=0,col=9}} *)
```

## Install (smlpkg)

```sh
smlpkg add github.com/sjqtentacles/sml-mlast
```

or add it to your package's `sml.pkg`:

```
require {
  github.com/sjqtentacles/sml-mlast
}
```

## Modules

| structure | purpose |
| --------- | ------- |
| `Pos`     | `pos = {line,col}` (0-based) and `span = {lo,hi}` (end-exclusive) |
| `Token`   | lexical token datatype + `toString` |
| `Lexer`   | `tokenize : string -> (Token.token * Pos.span) list` (nested comments, qualified ids, string/char escapes) |
| `Ast`     | positioned surface abstract syntax: `ty`, `pat`, `exp`, `dec`, `strexp`, `sigexp`, `spec`; span accessors + `eraseProgram` |
| `Parser`  | `parse`, `parseString`, `parseExp`; fixity-aware infix resolution; `parseStringResult` returns a failure with its span |
| `PpAst`   | `ppTy/ppPat/ppExp/ppDec/ppProgram` — canonical re-rendering (spans ignored) |
| `Mlast`   | umbrella: `parse`, `pp`, `format`, `idempotent` |

## The round-trip property

The pretty-printer is designed so that **`format` is a fixed point after one
pass**:

```
format (format s) = format s          where format = PpAst.ppProgram o Parser.parse
```

Grouping parentheses are not stored in the AST; the printer re-inserts a
fixed, deterministic set (infix / typed / `andalso` / `orelse` expressions are
fully parenthesised, as are `if`/`case`/`fn`/`raise`/`while`/`handle` operands;
blocks use 2-space indentation) and writes `op` before a name that is infix at
that point, so re-parsing canonical
output always reconstructs the same tree. This idempotence over a fixture
corpus of small `.sml` files is the test-first (RED) vector set.

## Coverage

Core: `val`/`val rec`, `fun` (multiple clauses, mutual recursion, return-type
annotations), `type`, `datatype` (+ `withtype`), `exception`, `open`, `local`,
`infix`/`infixr`/`nonfix`, expressions (literals, tuples, lists, records, `#lab`
selectors, application, fixity-resolved infix, `:` annotations, `andalso`/
`orelse`, `handle`, `raise`, `if`, `while`, `case`, `fn`, `let`), patterns
(wildcards, vars, constructors, infix `::`, tuples, lists, records with `...`
flexibility and punning, `as`, `:`). Modules: `structure`, `signature`,
`functor`, `struct`/`sig`/`end`, ascription (`:` and `:>`), functor
application, `where type`, and `sig` specs (`val`/`type`/`eqtype`/`datatype`/
`exception`/`structure`/`include`).

## Build & test

```sh
make test        # MLton: build + run the idempotence suite
make test-poly   # Poly/ML: run the same suite
make all-tests   # both compilers
make example     # canonicalise a messy sample program
```

Both compilers report `234 passed, 0 failed` with byte-identical output (the
idempotence corpus plus golden renderings, source-position spans and rejected inputs).

Integer literals are preserved verbatim as their source spelling (`LInt of
string`), so they never overflow. A fixity precedence in an `infix`
declaration must be a single digit, as in SML'97; anything else is a `Parse`
error, identically on MLton and Poly/ML. String and character literals denote
single bytes: an escape for a code above 255 is a `Lex` error.

## Example

`make example` parses a deliberately messy program and re-emits the canonical
form:

```
input (messy):
datatype 'a tree=Leaf|Node of 'a tree*'a*'a tree
fun size t=case t of Leaf=>0|Node(l,_,r)=>1+size l+size r
val sample=Node(Node(Leaf,1,Leaf),2,Node(Leaf,3,Leaf))
val total=size sample

canonical (parse -> pretty-print):
datatype 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
fun size t = case t of Leaf => 0 | Node (l, _, r) => ((1 + size l) + size r)
val sample = Node (Node (Leaf, 1, Leaf), 2, Node (Leaf, 3, Leaf))
val total = size sample

idempotent (format (format x) = format x): yes
```

## Layout

Layout A (dependency-free): own sources live under
`lib/github.com/sjqtentacles/sml-mlast/` as `*.sig` / `*.sml` + `sources.mlb`.

## License

MIT — see [LICENSE](LICENSE).
