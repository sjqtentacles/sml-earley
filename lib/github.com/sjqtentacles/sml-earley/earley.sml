(* earley.sml

   Chart-parsing implementation of Earley's algorithm. See earley.sig for
   the algorithm citation (Earley 1970; Jurafsky & Martin's
   predictor/scanner/completer restatement) and the chart-filling
   description; comments here are implementation notes.

   Not performance-tuned (item-set membership/lookup is done with plain
   list scans, not hash-consed indices) -- clarity and a direct match to
   the textbook algorithm are prioritized, since this library targets
   small demonstration grammars, not production-scale parsing. *)

structure Earley :> EARLEY =
struct
  datatype symbol = Term of string | NonTerm of string

  type production = { lhs : string, rhs : symbol list }
  type grammar = { start : string, prods : production list }

  datatype tree = Leaf of string | Node of string * tree list

  (* An Earley item: the production being matched, how far the dot has
     advanced through its rhs (0 .. length rhs), and the input position
     where this attempt at the production began. *)
  type item = { prod : production, dot : int, origin : int }

  fun nextSym (it : item) : symbol option =
    let val rhs = #rhs (#prod it)
    in if #dot it < length rhs then SOME (List.nth (rhs, #dot it)) else NONE
    end

  fun advanceDot (it : item) : item =
    { prod = #prod it, dot = #dot it + 1, origin = #origin it }

  fun sameItem (a : item, b : item) : bool =
    #dot a = #dot b andalso #origin a = #origin b
    andalso #lhs (#prod a) = #lhs (#prod b) andalso #rhs (#prod a) = #rhs (#prod b)

  (* Build the full Earley chart for `words` under `g`: an (n+1)-element
     array of item lists, chart[k] being the item set at input position
     k (0 = before any input, n = after all of it). *)
  fun buildChart (g : grammar) (words : string list) =
    let
      val n = length words
      val chart : item list ref Array.array = Array.tabulate (n + 1, fn _ => ref [])

      fun addItem k it =
        let val r = Array.sub (chart, k)
        in if List.exists (fn x => sameItem (x, it)) (!r) then () else r := !r @ [it]
        end

      val startProds = List.filter (fn p => #lhs p = #start g) (#prods g)
      val () = List.app (fn p => addItem 0 { prod = p, dot = 0, origin = 0 }) startProds

      (* Process chart[k] to a fixed point: predictor/completer only ever
         add MORE items to chart[k] itself, so re-scanning `!r` as it
         grows (rather than a single pass) is what makes epsilon
         productions and left recursion resolve correctly with no
         special-casing. Scanner adds to chart[k+1], picked up when that
         column is processed in turn. *)
      fun processPos k =
        let
          val r = Array.sub (chart, k)
          fun loop i =
            if i >= length (!r) then ()
            else
              let
                val it = List.nth (!r, i)
                val () =
                  case nextSym it of
                      NONE =>
                        (* COMPLETER: this item is finished for
                           nonterminal (lhs of its production), spanning
                           [origin, k]. Advance every item in chart[origin]
                           that was waiting on that nonterminal. *)
                        let
                          val lhs = #lhs (#prod it)
                          val fromSet = Array.sub (chart, #origin it)
                          val waiting =
                            List.filter
                              (fn w => case nextSym w of
                                           SOME (NonTerm wn) => wn = lhs
                                         | _ => false)
                              (!fromSet)
                        in
                          List.app (fn w => addItem k (advanceDot w)) waiting
                        end
                    | SOME (NonTerm nt) =>
                        (* PREDICTOR: add every production of `nt`, dot
                           at 0, origin here. *)
                        let val preds = List.filter (fn p => #lhs p = nt) (#prods g)
                        in List.app (fn p => addItem k { prod = p, dot = 0, origin = k }) preds
                        end
                    | SOME (Term tstr) =>
                        (* SCANNER: if the k-th input token matches,
                           advance the dot into chart[k+1]. *)
                        if k < n andalso List.nth (words, k) = tstr
                        then addItem (k + 1) (advanceDot it)
                        else ()
              in
                loop (i + 1)
              end
        in
          loop 0
        end

      val () = List.app processPos (List.tabulate (n + 1, fn i => i))
    in
      (chart, n)
    end

  fun recognize g words =
    let
      val (chart, n) = buildChart g words
      val final = !(Array.sub (chart, n))
    in
      List.exists
        (fn it =>
           #lhs (#prod it) = #start g
           andalso #dot it = length (#rhs (#prod it))
           andalso #origin it = 0)
        final
    end

  (* First-match backtracking parse-tree extraction over the chart:
     `deriveSym (sym, i, j)` asks "can `sym` span input positions [i,j),
     and if so what tree witnesses that", `deriveSeq (syms, i, j)` the
     same question for a whole rhs list consuming exactly [i,j). Correct
     (and unique) whenever the grammar is unambiguous for this input;
     for an ambiguous input this returns the first derivation the search
     happens to find. *)
  fun deriveTree (g : grammar) (chart : item list ref Array.array) (n : int) (words : string list) =
    let
      fun completedAt (nt, i, j) =
        List.filter
          (fn it =>
             #lhs (#prod it) = nt
             andalso #dot it = length (#rhs (#prod it))
             andalso #origin it = i)
          (!(Array.sub (chart, j)))

      fun deriveSym (Term tstr, i, j) =
            if j = i + 1 andalso i < n andalso List.nth (words, i) = tstr
            then SOME (Leaf tstr)
            else NONE
        | deriveSym (NonTerm nt, i, j) =
            let
              val candidates = completedAt (nt, i, j)
              fun tryCandidates [] = NONE
                | tryCandidates (it :: rest) =
                    (case deriveSeq (#rhs (#prod it), i, j) of
                         SOME ts => SOME (Node (nt, ts))
                       | NONE => tryCandidates rest)
            in
              tryCandidates candidates
            end

      and deriveSeq ([], i, j) = if i = j then SOME [] else NONE
        | deriveSeq (s :: ss, i, j) =
            let
              fun tryFrom m =
                if m > j then NONE
                else
                  case deriveSym (s, i, m) of
                      NONE => tryFrom (m + 1)
                    | SOME t =>
                        (case deriveSeq (ss, m, j) of
                             SOME ts => SOME (t :: ts)
                           | NONE => tryFrom (m + 1))
            in
              tryFrom i
            end
    in
      deriveSym (NonTerm (#start g), 0, n)
    end

  fun parse g words =
    let val (chart, n) = buildChart g words
    in deriveTree g chart n words
    end
end
