# sml-earley

[![CI](https://github.com/sjqtentacles/sml-earley/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-earley/actions/workflows/ci.yml)

An [Earley parser](https://en.wikipedia.org/wiki/Earley_parser) in pure
Standard ML, per Jay Earley, ["An Efficient Context-Free Parsing
Algorithm"](https://dl.acm.org/doi/10.1145/362007.362035), Communications
of the ACM 13(2), 1970, with the chart/item-set predictor/scanner/completer
presentation followed here taken from the standard modern restatement in
Jurafsky & Martin, *Speech and Language Processing* (the Earley Algorithm
section).

Unlike Pratt/LL/LR parsers, Earley's algorithm handles **any** context-free
grammar in a single uniform chart-filling pass -- ambiguous, left-recursive,
with epsilon productions -- at the cost of being (in the general case)
O(n<sup>3</sup>) rather than linear.

No dependencies, no FFI, no threads, no clock, no randomness: the same
inputs always produce the same outputs under **MLton** and **Poly/ML**.

## The algorithm, briefly

A grammar is a start nonterminal plus a flat list of productions `lhs ->
rhs` (`rhs` a symbol list; `[]` is a valid epsilon production). An "Earley
item" is a production, a dot position (how much of the rhs is matched so
far), and an origin (where in the input this attempt began). `chart[i]`
holds every item whose dot currently sits at input position `i`.

`chart[0]` seeds with the start symbol's productions (dot 0, origin 0).
Processing `chart[i]` to a fixed point -- new items can add further items to
the SAME set, which is exactly how left recursion resolves without any
special-casing -- applies, per item:

- **Predictor** (dot before a nonterminal B): add `B -> .gamma` at origin
  `i` to `chart[i]` for every production of B. If B can derive the empty
  string, also add the dot-advanced item to `chart[i]` (Aycock & Horspool,
  "Practical Earley Parsing", 2002).
- **Scanner** (dot before a terminal `t`): if input token `i` is `t`, add
  the dot-advanced item to `chart[i+1]`.
- **Completer** (dot at the end of the rhs, "finished" for nonterminal A
  spanning `[origin, i]`): advance every item in `chart[origin]` that was
  waiting on an A.

The input is recognized iff `chart[n]` contains a finished item for the
start symbol with origin 0.

## API

```sml
signature EARLEY =
sig
  datatype symbol = Term of string | NonTerm of string
  type production = { lhs : string, rhs : symbol list }
  type grammar = { start : string, prods : production list }
  datatype tree = Leaf of string | Node of string * tree list

  val recognize : grammar -> string list -> bool
  val parse : grammar -> string list -> tree option
end
```

`parse` extracts *a* valid parse tree via a first-match backtracking search
over the chart -- guaranteed to be the correct, unique tree when the
grammar is unambiguous for that input (the only case this library asserts
an exact tree for); for an ambiguous input it still returns some valid
tree, just not necessarily a canonical one. Full parse-forest enumeration
is out of scope.

## Example

```sml
val leftRec =
  { start = "E",
    prods = [ { lhs = "E", rhs = [Earley.NonTerm "E", Earley.Term "+", Earley.NonTerm "T"] }
            , { lhs = "E", rhs = [Earley.NonTerm "T"] }
            , { lhs = "T", rhs = [Earley.Term "n"] } ] }

val true = Earley.recognize leftRec ["n", "+", "n", "+", "n"]
(* E -> E+T | T is left-recursive: an LL/recursive-descent parser would
   loop forever predicting E. Earley handles it because prediction never
   recurses into parsing -- it only adds dot-at-0 items to the current
   chart column. *)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Ambiguous arithmetic grammar (E -> E+E | E*E | id):
  recognize id = true
  recognize id + id * id = true
  recognize id id = false

Epsilon-production grammar (S -> A B; A -> a A | eps; B -> b):
  parse b = S(A(),B(b))
  parse a a b = S(A(a,A(a,A())),B(b))

Left-recursive grammar (E -> E+T | T; T -> n):
  parse n = E(T(n))
  parse n + n + n = E(E(E(T(n)),+,T(n)),+,T(n))

Toy "time flies like an arrow"-style grammar:
  recognize time flies = true
  recognize time flies like an arrow = true
  recognize like time flies = false
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both, plus the byte-identical gate
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-earley
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-earley/earley.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                      smlpkg manifest
Makefile                                     MLton + Poly/ML targets
.github/workflows/ci.yml                     CI: MLton + Poly/ML (variant A)
lib/github.com/sjqtentacles/sml-earley/
  earley.sig   EARLEY signature: grammar/item/tree types, recognize/parse
  earley.sml   chart builder (predictor/scanner/completer) + tree extraction
  sources.mlb  ordered source list
  earley.mlb   public basis
examples/
  demo.sml     four grammars: ambiguous, epsilon, left-recursive, toy NL
test/
  harness.sml  shared assertion harness
  test.sml     45 checks across these grammars
  entry.sml / main.sml
tools/polybuild Poly/ML build wrapper
```

## Tests

45 deterministic checks, mostly across four classic textbook grammars:

- **Ambiguous arithmetic** (`E -> E+E | E*E | id`), famous as a grammar
  naive recursive-descent/LL parsers cannot handle directly but Earley
  recognizes without difficulty, including the genuinely ambiguous
  `id + id * id` (two valid derivations). Negative cases: dangling
  operator, missing operator, leading operator, empty input.
- **An epsilon production** (`S -> A B; A -> a A | eps; B -> b`), testing
  Earley's ability to handle empty derivations. Exact parse trees checked for `"b"`
  (`A` matches epsilon) and `"a b"`.
- **A grammar referencing an undefined nonterminal**, checked to fail
  gracefully (`recognize`/`parse` return `false`/`NONE`) rather than crash.
- **Nullable and cyclic grammars** (several nullable symbols in one rule,
  `S -> S S | a | eps`, a unit cycle), checked to be recognized and to parse
  in finite time.
- **Left recursion** (`E -> E+T | T; T -> n`), a grammar an LL(k)/
  recursive-descent parser cannot handle directly (it would loop forever
  predicting `E`), which Earley handles because prediction never recurses
  into parsing. Exact parse trees checked for `"n"`, `"n + n"`, and
  `"n + n + n"`, the last confirming the algorithm reconstructs the correct
  *left-associative* structure (`(((n)+n)+n)`) even though the grammar
  itself is left-recursive.
- **A toy natural-language-style grammar** in the spirit of the classic
  "time flies like an arrow" ambiguous-sentence example (an original small
  grammar built for this demo, not a transcription of a particular
  textbook's), recognizing naturalistic multi-word sentences including
  `Det N` noun phrases and prepositional-phrase attachment.

Run `make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
