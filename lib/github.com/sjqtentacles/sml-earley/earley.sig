(* earley.sig

   An Earley parser, per Jay Earley, "An Efficient Context-Free Parsing
   Algorithm", Communications of the ACM 13(2), 1970
   (https://dl.acm.org/doi/10.1145/362007.362035), with the chart/item-set
   predictor/scanner/completer presentation followed here taken from the
   standard modern restatement in Daniel Jurafsky & James H. Martin,
   "Speech and Language Processing", chapter "Constituency Parsing" (the
   Earley Algorithm section; see also the Wikipedia "Earley parser"
   article, "The algorithm" section, for an equivalent presentation).

   Unlike Pratt/LL/LR parsers, Earley's algorithm handles ANY context-free
   grammar -- ambiguous, left-recursive, with epsilon productions -- in a
   single uniform chart-filling pass, at the cost of being (in the general
   case) O(n^3) rather than linear. That generality is the point of this
   library and of its test grammars.

   ---- The algorithm, briefly -------------------------------------

   A grammar is a start symbol plus a flat list of productions `lhs ->
   rhs` (rhs a list of terminal/nonterminal symbols; the empty list is a
   valid rhs, i.e. an epsilon production). An "Earley item" is a
   production together with a "dot" position (how much of the rhs has
   been matched so far) and an "origin" (the input position where this
   attempt to match the production began). `chart[i]` is the set of items
   whose dot currently sits at input position `i`.

   `chart[0]` seeds with the start symbol's productions, dot at 0, origin
   0. Processing `chart[i]` to a fixed point (new items can add further
   items to the SAME set, which is how left-recursion resolves without
   special-casing) applies, for every item in the set:
     - PREDICTOR (dot before a nonterminal B): add `B -> .gamma` at origin
       `i` to `chart[i]` for every production of B. If B can derive the
       empty string, also add the dot-advanced item to `chart[i]` (Aycock
       & Horspool, "Practical Earley Parsing", 2002).
     - SCANNER (dot before a terminal t): if the i-th input token is t,
       add the dot-advanced item to `chart[i+1]`.
     - COMPLETER (dot at the end of the rhs, i.e. the item is "finished"
       for nonterminal A spanning `[origin, i]`): for every item in
       `chart[origin]` whose dot sits before an A, add its dot-advanced
       form to `chart[i]`.
   The input is recognized iff `chart[n]` (n = length of input) contains
   a finished item for the start symbol with origin 0. *)

signature EARLEY =
sig
  (* A grammar symbol: `Term s` matches the literal input token `s`;
     `NonTerm n` refers to the nonterminal named `n`. Terminals and
     nonterminals are always distinguished by this tag, never by string
     convention (e.g. case), so there is no ambiguity about which is
     meant. *)
  datatype symbol = Term of string | NonTerm of string

  (* A single production `lhs -> rhs`. `rhs = []` is a valid epsilon
     production. *)
  type production = { lhs : string, rhs : symbol list }

  (* A grammar: a start nonterminal plus a flat list of productions (no
     grouping by lhs is required; a nonterminal's alternatives are just
     however many `production`s in `prods` share that `lhs`). *)
  type grammar = { start : string, prods : production list }

  (* A parse tree for an unambiguous derivation: `Leaf s` for a matched
     terminal token `s`; `Node (n, children)` for a nonterminal `n`
     matched via some production, `children` being the trees for each
     rhs symbol of that production in order (so `Node (n, [])` is an
     epsilon-production match). *)
  datatype tree = Leaf of string | Node of string * tree list

  (* recognize grammar input: does `input` (a list of terminal token
     strings) belong to the language `grammar` generates from its start
     symbol? Handles ambiguous, left-recursive, and epsilon-production
     grammars uniformly -- no restrictions on the grammar's shape. *)
  val recognize : grammar -> string list -> bool

  (* parse grammar input: NONE if `recognize grammar input` is false.
     Otherwise SOME of *a* valid parse tree, found by a first-match
     backtracking search over the Earley chart built for `input`. This is
     guaranteed to be THE correct (unique) tree when `grammar` is
     unambiguous for `input` (the only case this library's tests assert
     an exact tree for); for an ambiguous input it still returns some
     valid tree, just not necessarily a canonical or "first" one in any
     externally meaningful order. Full parse-forest enumeration (all
     derivations of an ambiguous input) is out of scope. *)
  val parse : grammar -> string list -> tree option
end
