(* Tests for sml-earley.

   Algorithm structure follows Jay Earley, "An Efficient Context-Free
   Parsing Algorithm", CACM 13(2), 1970, via the predictor/scanner/
   completer restatement in Jurafsky & Martin, "Speech and Language
   Processing" (Earley Algorithm section) -- see earley.sig for the full
   citation and chart-filling description.

   Four classic textbook grammars are used as test vectors:
     1. The ambiguous arithmetic grammar E -> E+E | E*E | id, famous as a
        grammar naive recursive-descent/LL parsers cannot handle
        (ambiguous) but Earley parses (recognizes) without difficulty.
     2. A grammar with an epsilon production, to test Earley's
        ability to handle empty derivations.
     3. The left-recursive grammar E -> E+T | T, T -> "n" -- a grammar an
        LL(k)/recursive-descent parser cannot handle directly (it would
        loop forever predicting E), which Earley handles because
        prediction never recurses into parsing; it only adds
        dot-at-position-0 items to the current chart column.
     4. A small toy natural-language-style grammar in the spirit of the
        classic "time flies like an arrow" ambiguous-sentence example
        (informally attributed to various NLP courses/textbooks; this is
        an original small grammar constructed for this demo, not a
        transcription of any particular textbook's grammar). *)

structure Tests =
struct
  open Harness
  structure E = Earley

  fun t s = E.Term s
  fun nt s = E.NonTerm s
  fun prod (lhs, rhs) = { lhs = lhs, rhs = rhs } : E.production
  fun grammar (start, prods) = { start = start, prods = prods } : E.grammar

  fun treeToString tr =
    case tr of
        E.Leaf s => s
      | E.Node (n, cs) => n ^ "(" ^ String.concatWith "," (List.map treeToString cs) ^ ")"

  (* `Harness` only exports `check`/`checkEq`-style boolean checks (no raw
     pass/fail), so fold the expected-vs-actual detail into the check
     name itself, the same way sml-geohash's real-tolerance checks do. *)
  fun checkTree name (expected, actualOpt) =
    let
      val gotStr = case actualOpt of NONE => "NONE" | SOME t => treeToString t
    in
      check (name ^ " (got " ^ gotStr ^ ")")
        (case actualOpt of NONE => false | SOME actual => expected = actual)
    end

  (* ---- Grammar 1: ambiguous arithmetic, E -> E+E | E*E | id -------- *)
  val arith =
    grammar ("E",
      [ prod ("E", [nt "E", t "+", nt "E"])
      , prod ("E", [nt "E", t "*", nt "E"])
      , prod ("E", [t "id"])
      ])

  (* ---- Grammar 2: epsilon production, S -> A B; A -> a A | eps; B -> b *)
  val epsGrammar =
    grammar ("S",
      [ prod ("S", [nt "A", nt "B"])
      , prod ("A", [t "a", nt "A"])
      , prod ("A", [])
      , prod ("B", [t "b"])
      ])

  (* A grammar referencing a nonterminal ("C") with NO productions at
     all -- must fail gracefully (recognize = false), not crash. *)
  val brokenGrammar =
    grammar ("S", [ prod ("S", [nt "A", nt "C"]), prod ("A", [t "a"]) ])

  (* ---- Grammar 3: left-recursive, E -> E+T | T; T -> n -------------- *)
  val leftRec =
    grammar ("E",
      [ prod ("E", [nt "E", t "+", nt "T"])
      , prod ("E", [nt "T"])
      , prod ("T", [t "n"])
      ])

  (* ---- Grammar 4: toy "time flies like an arrow"-style grammar ------ *)
  val timeFlies =
    grammar ("S",
      [ prod ("S", [nt "NP", nt "VP"])
      , prod ("NP", [t "time"])
      , prod ("NP", [t "flies"])
      , prod ("NP", [t "arrow"])
      , prod ("NP", [nt "Det", nt "N"])
      , prod ("VP", [nt "V"])
      , prod ("VP", [nt "V", nt "NP"])
      , prod ("VP", [nt "V", nt "PP"])
      , prod ("PP", [nt "P", nt "NP"])
      , prod ("Det", [t "an"])
      , prod ("N", [t "time"])
      , prod ("N", [t "flies"])
      , prod ("N", [t "arrow"])
      , prod ("V", [t "time"])
      , prod ("V", [t "flies"])
      , prod ("V", [t "like"])
      , prod ("P", [t "like"])
      ])

  fun runAll () =
    let
      val () = section "ambiguous arithmetic grammar: E -> E+E | E*E | id"
      val () = check "\"id\" recognized" (E.recognize arith ["id"])
      val () = check "\"id + id\" recognized" (E.recognize arith ["id", "+", "id"])
      val () = check "\"id + id * id\" recognized (genuinely ambiguous, 2 derivations)"
                 (E.recognize arith ["id", "+", "id", "*", "id"])
      val () = check "\"id * id + id * id\" recognized" (E.recognize arith
                 ["id", "*", "id", "+", "id", "*", "id"])
      val () = check "\"id +\" NOT recognized (dangling operator)"
                 (not (E.recognize arith ["id", "+"]))
      val () = check "\"id id\" NOT recognized (missing operator)"
                 (not (E.recognize arith ["id", "id"]))
      val () = check "\"* id\" NOT recognized (leading operator)"
                 (not (E.recognize arith ["*", "id"]))
      val () = check "[] NOT recognized (no epsilon production for E)"
                 (not (E.recognize arith []))

      val () = section "epsilon production grammar: S -> A B; A -> a A | eps; B -> b"
      val () = check "\"b\" recognized (A matches eps)" (E.recognize epsGrammar ["b"])
      val () = check "\"a b\" recognized" (E.recognize epsGrammar ["a", "b"])
      val () = check "\"a a b\" recognized" (E.recognize epsGrammar ["a", "a", "b"])
      val () = check "\"a a a b\" recognized" (E.recognize epsGrammar ["a", "a", "a", "b"])
      val () = check "\"a a\" NOT recognized (missing b)"
                 (not (E.recognize epsGrammar ["a", "a"]))
      val () = check "[] NOT recognized (B always needs a literal b)"
                 (not (E.recognize epsGrammar []))
      val () = check "\"b b\" NOT recognized (trailing garbage)"
                 (not (E.recognize epsGrammar ["b", "b"]))
      val () = checkTree "parse \"b\" = S(A(),B(b)) (A matches epsilon)"
                 (E.Node ("S", [E.Node ("A", []), E.Node ("B", [E.Leaf "b"])]),
                  E.parse epsGrammar ["b"])
      val () = checkTree "parse \"a b\" = S(A(a,A()),B(b))"
                 (E.Node ("S",
                    [ E.Node ("A", [E.Leaf "a", E.Node ("A", [])])
                    , E.Node ("B", [E.Leaf "b"]) ]),
                  E.parse epsGrammar ["a", "b"])

      val () = section "grammar referencing an undefined nonterminal: fails gracefully"
      val () = check "\"a\" NOT recognized, does not crash"
                 (not (E.recognize brokenGrammar ["a"]))
      val () = check "parse on undefined-nonterminal grammar returns NONE, does not crash"
                 (not (isSome (E.parse brokenGrammar ["a"])))

      val () = section "left-recursive grammar: E -> E+T | T; T -> n"
      val () = check "\"n\" recognized" (E.recognize leftRec ["n"])
      val () = check "\"n + n\" recognized" (E.recognize leftRec ["n", "+", "n"])
      val () = check "\"n + n + n\" recognized" (E.recognize leftRec ["n", "+", "n", "+", "n"])
      val () = check "\"n +\" NOT recognized" (not (E.recognize leftRec ["n", "+"]))
      val () = check "\"+ n\" NOT recognized (leading operator)"
                 (not (E.recognize leftRec ["+", "n"]))
      val () = check "[] NOT recognized" (not (E.recognize leftRec []))
      val () = checkTree "parse \"n\" = E(T(n))"
                 (E.Node ("E", [E.Node ("T", [E.Leaf "n"])]), E.parse leftRec ["n"])
      val () = checkTree "parse \"n + n\" = E(E(T(n)),+,T(n)) (left-assoc structure)"
                 (E.Node ("E",
                    [ E.Node ("E", [E.Node ("T", [E.Leaf "n"])])
                    , E.Leaf "+"
                    , E.Node ("T", [E.Leaf "n"]) ]),
                  E.parse leftRec ["n", "+", "n"])
      val () = checkTree "parse \"n + n + n\" left-associates: (((n)+n)+n)"
                 (E.Node ("E",
                    [ E.Node ("E",
                        [ E.Node ("E", [E.Node ("T", [E.Leaf "n"])])
                        , E.Leaf "+"
                        , E.Node ("T", [E.Leaf "n"]) ])
                    , E.Leaf "+"
                    , E.Node ("T", [E.Leaf "n"]) ]),
                  E.parse leftRec ["n", "+", "n", "+", "n"])

      val () = section "toy \"time flies like an arrow\"-style grammar"
      val () = check "\"time flies\" recognized" (E.recognize timeFlies ["time", "flies"])
      val () = check "\"time flies like an arrow\" recognized"
                 (E.recognize timeFlies ["time", "flies", "like", "an", "arrow"])
      val () = check "\"an arrow flies\" recognized (Det N as NP)"
                 (E.recognize timeFlies ["an", "arrow", "flies"])
      val () = check "\"like time flies\" NOT recognized (\"like\" is not a valid NP start)"
                 (not (E.recognize timeFlies ["like", "time", "flies"]))
      val () = check "[] NOT recognized" (not (E.recognize timeFlies []))
      val () = check "\"an\" alone NOT recognized (Det needs a following N)"
                 (not (E.recognize timeFlies ["an"]))

      val () = section "several nullable symbols in one rule"
      val twoNull = grammar ("S", [prod ("S", [nt "A", nt "A"]), prod ("A", [])])
      val () = check "S -> A A recognizes []" (E.recognize twoNull [])
      val () = checkTree "parse []"
                 (E.Node ("S", [E.Node ("A", []), E.Node ("A", [])]),
                  E.parse twoNull [])
      val () = check "S -> A A rejects \"x\"" (not (E.recognize twoNull ["x"]))
      val nullThenTerm =
        grammar ("S", [prod ("S", [nt "A", nt "A", t "x"]), prod ("A", [])])
      val () = check "S -> A A x recognizes \"x\"" (E.recognize nullThenTerm ["x"])
      val () = check "S -> A A x rejects []" (not (E.recognize nullThenTerm []))
      val indirect =
        grammar ("S", [prod ("S", [nt "A", nt "B"]), prod ("A", []),
                       prod ("B", [nt "A"])])
      val () = checkTree "S -> A B, B -> A parses []"
                 (E.Node ("S", [E.Node ("A", []), E.Node ("B", [E.Node ("A", [])])]),
                  E.parse indirect [])

      val () = section "parse terminates on recursive nullable grammars"
      (* These inputs are ambiguous, so check that the tree is a valid
         derivation of the input rather than which one it is. *)
      fun rootSym (E.Leaf s) = E.Term s
        | rootSym (E.Node (n, _)) = E.NonTerm n
      fun leaves (E.Leaf s) = [s]
        | leaves (E.Node (_, cs)) = List.concat (List.map leaves cs)
      fun follows _ (E.Leaf _) = true
        | follows (g : E.grammar) (E.Node (n, cs)) =
            List.exists (fn p => p = prod (n, List.map rootSym cs)) (#prods g)
            andalso List.all (follows g) cs
      fun checkValid name g input =
        check name
          (case E.parse g input of
               NONE => false
             | SOME tr => rootSym tr = E.NonTerm (#start g)
                          andalso leaves tr = input andalso follows g tr)
      val ss = grammar ("S", [prod ("S", [nt "S", nt "S"]), prod ("S", [t "a"]),
                              prod ("S", [])])
      val () = checkValid "S -> S S | a | eps on []" ss []
      val () = checkValid "S -> S S | a | eps on \"a a\"" ss ["a", "a"]
      val () = check "S -> S S | a | eps rejects \"a b\"" (E.parse ss ["a", "b"] = NONE)
      val aba =
        grammar ("S", [prod ("S", [nt "A", nt "B", nt "A"]),
                       prod ("B", [nt "B", nt "A", nt "A"]),
                       prod ("B", [t "b"]), prod ("B", []), prod ("A", [nt "B"])])
      val () = checkValid "S -> A B A on \"b b\"" aba ["b", "b"]
      val cyclic = grammar ("A", [prod ("A", [nt "B"]), prod ("B", [nt "A"]),
                                  prod ("B", [t "b"])])
      val () = checkValid "unit cycle A -> B, B -> A | b on \"b\"" cyclic ["b"]
    in
      Harness.run ()
    end

  val run = runAll
end
