(* demo.sml - recognizes and parses a handful of sentences under four
   classic textbook grammars: ambiguous arithmetic, an epsilon
   production, left recursion, and a toy natural-language-style grammar.
   Deterministic: identical output on every run and both compilers. *)

structure E = Earley

fun t s = E.Term s
fun nt s = E.NonTerm s
fun prod (lhs, rhs) = { lhs = lhs, rhs = rhs } : E.production
fun grammar (start, prods) = { start = start, prods = prods } : E.grammar

fun treeStr tr =
  case tr of
      E.Leaf s => s
    | E.Node (n, cs) => n ^ "(" ^ String.concatWith "," (List.map treeStr cs) ^ ")"

fun showRecognize g words =
  print ("  recognize " ^ String.concatWith " " words ^ " = "
         ^ Bool.toString (E.recognize g words) ^ "\n")

fun showParse g words =
  print ("  parse " ^ String.concatWith " " words ^ " = "
         ^ (case E.parse g words of NONE => "NONE" | SOME tr => treeStr tr) ^ "\n")

(* Grammar 1: the classic ambiguous arithmetic grammar. *)
val arith =
  grammar ("E",
    [ prod ("E", [nt "E", t "+", nt "E"])
    , prod ("E", [nt "E", t "*", nt "E"])
    , prod ("E", [t "id"])
    ])

val () = print "Ambiguous arithmetic grammar (E -> E+E | E*E | id):\n"
val () = List.app (showRecognize arith)
  [ ["id"], ["id", "+", "id", "*", "id"], ["id", "id"] ]

(* Grammar 2: an epsilon production. *)
val epsGrammar =
  grammar ("S",
    [ prod ("S", [nt "A", nt "B"])
    , prod ("A", [t "a", nt "A"])
    , prod ("A", [])
    , prod ("B", [t "b"])
    ])

val () = print "\nEpsilon-production grammar (S -> A B; A -> a A | eps; B -> b):\n"
val () = List.app (showParse epsGrammar) [["b"], ["a", "a", "b"]]

(* Grammar 3: left recursion, which LL/recursive-descent parsers cannot
   handle directly but Earley parses without difficulty. *)
val leftRec =
  grammar ("E",
    [ prod ("E", [nt "E", t "+", nt "T"])
    , prod ("E", [nt "T"])
    , prod ("T", [t "n"])
    ])

val () = print "\nLeft-recursive grammar (E -> E+T | T; T -> n):\n"
val () = List.app (showParse leftRec) [["n"], ["n", "+", "n", "+", "n"]]

(* Grammar 4: a toy grammar in the spirit of the classic "time flies
   like an arrow" ambiguous-sentence example. *)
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

val () = print "\nToy \"time flies like an arrow\"-style grammar:\n"
val () = List.app (showRecognize timeFlies)
  [ ["time", "flies"]
  , ["time", "flies", "like", "an", "arrow"]
  , ["like", "time", "flies"]
  ]
