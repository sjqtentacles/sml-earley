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

  (* The nonterminals that derive the empty string: the least set closed
     under "every rhs symbol is a nonterminal already in the set". *)
  fun nullables (g : grammar) : string list =
    let
      fun isIn ns n = List.exists (fn x => x = n) ns
      fun allIn ns rhs =
        List.all (fn NonTerm n => isIn ns n | Term _ => false) rhs
      fun grow ns =
        let
          val ns' =
            List.foldl
              (fn (p : production, acc) =>
                 if not (isIn acc (#lhs p)) andalso allIn acc (#rhs p)
                 then #lhs p :: acc else acc)
              ns (#prods g)
        in
          if length ns' = length ns then ns else grow ns'
        end
    in
      grow []
    end

  (* Build the full Earley chart for `words` under `g`: an (n+1)-element
     array of item lists, chart[k] being the item set at input position
     k (0 = before any input, n = after all of it). *)
  fun buildChart (g : grammar) (words : string list) =
    let
      val n = length words
      val nullable = nullables g
      val chart : item list ref Array.array = Array.tabulate (n + 1, fn _ => ref [])

      fun addItem k it =
        let val r = Array.sub (chart, k)
        in if List.exists (fn x => sameItem (x, it)) (!r) then () else r := !r @ [it]
        end

      val startProds = List.filter (fn p => #lhs p = #start g) (#prods g)
      val () = List.app (fn p => addItem 0 { prod = p, dot = 0, origin = 0 }) startProds

      (* Process chart[k] to a fixed point: predictor/completer only ever
         add MORE items to chart[k] itself, so `!r` is re-scanned as it
         grows (rather than in a single pass), which is what makes left
         recursion resolve. That alone is not enough for epsilon
         productions: a nonterminal can be completed over [k, k) before
         a later item starts waiting on it, so the predictor also steps
         the dot over a nullable nonterminal (Aycock & Horspool 2002).
         Scanner adds to chart[k+1], picked up when that column is
         processed in turn. *)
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
                           at 0, origin here; if `nt` can be empty,
                           also advance past it. *)
                        let val preds = List.filter (fn p => #lhs p = nt) (#prods g)
                        in List.app (fn p => addItem k { prod = p, dot = 0, origin = k }) preds;
                           if List.exists (fn x => x = nt) nullable
                           then addItem k (advanceDot it) else ()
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
     happens to find. `open_` lists the (nonterminal, i, j) goals being
     derived further up; meeting one again fails that branch, which keeps
     nullable and cyclic grammars from recursing forever. Nothing is lost:
     a smallest derivation never contains a goal inside itself. *)
  fun deriveTree (g : grammar) (chart : item list ref Array.array) (n : int) (words : string list) =
    let
      fun completedAt (nt, i, j) =
        List.filter
          (fn it =>
             #lhs (#prod it) = nt
             andalso #dot it = length (#rhs (#prod it))
             andalso #origin it = i)
          (!(Array.sub (chart, j)))

      fun deriveSym _ (Term tstr, i, j) =
            if j = i + 1 andalso i < n andalso List.nth (words, i) = tstr
            then SOME (Leaf tstr)
            else NONE
        | deriveSym open_ (NonTerm nt, i, j) =
            let
              val goal = (nt, i, j)
              val candidates =
                if List.exists (fn x => x = goal) open_ then []
                else completedAt goal
              fun tryCandidates [] = NONE
                | tryCandidates (it :: rest) =
                    (case deriveSeq (goal :: open_) (#rhs (#prod it), i, j) of
                         SOME ts => SOME (Node (nt, ts))
                       | NONE => tryCandidates rest)
            in
              tryCandidates candidates
            end

      and deriveSeq _ ([], i, j) = if i = j then SOME [] else NONE
        | deriveSeq open_ (s :: ss, i, j) =
            let
              fun tryFrom m =
                if m > j then NONE
                else
                  case deriveSym open_ (s, i, m) of
                      NONE => tryFrom (m + 1)
                    | SOME t =>
                        (case deriveSeq open_ (ss, m, j) of
                             SOME ts => SOME (t :: ts)
                           | NONE => tryFrom (m + 1))
            in
              tryFrom i
            end
    in
      deriveSym [] (NonTerm (#start g), 0, n)
    end

  fun parse g words =
    let val (chart, n) = buildChart g words
    in deriveTree g chart n words
    end
end
