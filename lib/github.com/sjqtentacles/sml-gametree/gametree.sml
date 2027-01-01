(* gametree.sml

   Pure Standard ML adversarial game-tree search.
   Functor GameTreeSearch (G : GAME) : GAME_SEARCH

   Algorithms
   ----------
   negamax    — plain minimax (no pruning); correctness oracle
   alphaBeta  — negamax + alpha-beta pruning
   pvs        — principal-variation search (NegaScout)
   idab       — iterative-deepening alpha-beta (uses alphaBeta)
   mateSearch — deepening alpha-beta preferring fast wins and slow losses
   search, searchFull, deepen, idabBudget
              — the same searches reporting the principal variation and
                node counts, with a node budget and aspiration windows

   Also in this file: structure GameHash (hashes that cannot overflow) and
   further functors: GameTreeSearchTT (transposition table),
   GameTreeSearchOrdered (killer/history/PV move ordering),
   GameTreeSearchTurns (extra turns), GameTreeSearchQuiet (quiescence).

   All depth-bounded, deterministic, no FFI/clock/randomness.
   Safe with MLton 32-bit int: INF = 10^6.
*)

functor GameTreeSearch (G : GAME) : GAME_SEARCH =
struct
  type state = G.state
  type move  = G.move

  val INF = 1000000

  (* ------------------------------------------------------------------ *)
  (* Plain negamax — the reference oracle.                               *)
  fun negamax depth state =
    if depth <= 0 orelse G.terminal state
    then (G.eval state, NONE)
    else
      let
        fun score m = ~ (#1 (negamax (depth - 1) (G.apply state m)))
        fun loop [] best bm = (best, bm)
          | loop (m :: ms) best bm =
              let val s = score m
              in  if s > best
                  then loop ms s (SOME m)
                  else loop ms best bm
              end
      in
        (* seed with first move so best move is always SOME when there is one *)
        case G.moves state of
          [] => (G.eval state, NONE)
        | (first :: rest) => loop rest (score first) (SOME first)
      end

  (* ------------------------------------------------------------------ *)
  (* Alpha-beta negamax.                                                  *)
  fun alphaBeta depth alpha beta state =
    if depth <= 0 orelse G.terminal state
    then (G.eval state, NONE)
    else
      let
        fun score a m =
          ~ (#1 (alphaBeta (depth - 1) (~beta) (~a) (G.apply state m)))
        fun loop [] a best bm = (best, bm)
          | loop (m :: ms) a best bm =
              let val s = score a m
              in  if s >= beta
                  then (s, SOME m)       (* beta cutoff *)
                  else
                    let val a' = if s > a then s else a
                        val (best', bm') = if s > best
                                           then (s, SOME m)
                                           else (best, bm)
                    in  loop ms a' best' bm' end
              end
      in
        case G.moves state of
          [] => (G.eval state, NONE)
        | (first :: rest) =>
            let
              val s1 = score alpha first
              val a1 = if s1 > alpha then s1 else alpha
            in
              if s1 >= beta then (s1, SOME first)
              else loop rest a1 s1 (SOME first)
            end
      end

  (* ------------------------------------------------------------------ *)
  (* Principal-variation search (NegaScout).                             *)
  fun pvs depth alpha beta state =
    if depth <= 0 orelse G.terminal state
    then (G.eval state, NONE)
    else
      let
        val ms = G.moves state
        (* score of move m searched with window (lo, hi) *)
        fun score lo hi m =
          ~ (#1 (pvs (depth - 1) (~hi) (~lo) (G.apply state m)))
        fun loop [] a best bm = (best, bm)
          | loop (m :: ms2) a best bm =
              let
                (* zero-window search *)
                val s0 = score a (a + 1) m
                val s =
                  if s0 > a andalso s0 < beta
                  then score s0 beta m   (* re-search with full window *)
                  else s0
                val a' = if s > a then s else a
                val (best', bm') = if s > best
                                   then (s, SOME m)
                                   else (best, bm)
              in
                if s >= beta then (s, SOME m)
                else loop ms2 a' best' bm'
              end
      in
        case ms of
          [] => (G.eval state, NONE)
        | (first :: rest) =>
            let
              val s1 = score alpha beta first
              val a1 = if s1 > alpha then s1 else alpha
              val (best, bm) =
                if s1 >= beta then (s1, SOME first)
                else loop rest a1 s1 (SOME first)
            in
              (best, bm)
            end
      end

  (* ------------------------------------------------------------------ *)
  (* Iterative-deepening alpha-beta.  The window is every int, so no score
     can cut off at the root, whatever the range of G.eval.              *)
  val top =
    case Int.maxInt of
      SOME m => m
    | NONE => INF * INF * INF

  fun idab maxDepth state =
    let
      fun iter d =
        let val result = alphaBeta d (~top) top state
        in if d >= maxDepth then result else iter (d + 1) end
    in
      iter 1
    end

  (* ------------------------------------------------------------------ *)
  (* Search that looks at the distance of a win or loss.                  *)

  (* A score is (v, n): the value v and the ply n, counted from the root, at
     which it was evaluated. Two wins (v >= INF) compare by the smaller n
     first, two losses by the larger n; everything else compares by v. The
     negation of (v, n) is (~v, n), which reverses this order. *)
  fun decided v = v >= INF orelse v <= ~INF

  fun better ((v1, n1), (v2, n2)) =
    if n1 <> n2 andalso v1 >= INF andalso v2 >= INF then n1 < n2
    else if n1 <> n2 andalso v1 <= ~INF andalso v2 <= ~INF then n1 > n2
    else v1 > v2

  fun negate (v, n) = (~v, n)

  (* Fail-soft alpha-beta over such scores; a bound of NONE is no bound. *)
  fun mateAB ply depth alpha beta state =
    let
      fun leaf () = ((G.eval state, ply), NONE)
      fun score a m =
        negate (#1 (mateAB (ply + 1) (depth - 1) (Option.map negate beta)
                           (Option.map negate a) (G.apply state m)))
      fun raises (s, NONE) = true
        | raises (s, SOME a) = better (s, a)
      fun cuts s =
        case beta of
          NONE => false
        | SOME b => not (better (b, s))
      fun loop [] _ best bm = (best, bm)
        | loop (m :: ms) a best bm =
            let
              val s = score a m
              val (best', bm') =
                if better (s, best) then (s, SOME m) else (best, bm)
            in
              if cuts s then (s, SOME m)
              else loop ms (if raises (s, a) then SOME s else a) best' bm'
            end
    in
      if depth <= 0 orelse G.terminal state then leaf ()
      else
        case G.moves state of
          [] => leaf ()
        | (first :: rest) =>
            let val s = score alpha first
            in
              if cuts s then (s, SOME first)
              else loop rest (if raises (s, alpha) then SOME s else alpha)
                        s (SOME first)
            end
    end

  (* Deepen one ply at a time. A win or loss in n plies shows up at depth n and
     no deeper search can change it, so stop there. *)
  fun mateSearch maxDepth state =
    let
      fun iter d =
        let val ((v, n), m) = mateAB 0 d NONE NONE state
        in
          if d >= maxDepth orelse decided v
          then {score = v, plies = if decided v then SOME n else NONE, move = m}
          else iter (d + 1)
        end
    in
      iter 1
    end

  fun bestMove depth state =
    if G.terminal state then NONE
    else #move (mateSearch depth state)

  (* ------------------------------------------------------------------ *)
  (* Instrumented searches: principal variation and counters.            *)

  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  (* Raised inside a search when the node budget is used up; never escapes
     this structure. *)
  exception Budget

  fun firstOf [] = NONE
    | firstOf (m :: _) = SOME m

  (* Count one more node; a negative limit is no limit. *)
  fun tick limit n =
    if limit >= 0 andalso n >= limit then raise Budget else n + 1

  (* negamax, returning (score, line, nodes). The node count n is passed in
     and handed back, so no state is shared between calls. *)
  fun fullPV limit depth state n =
    let
      val n = tick limit n
    in
      if depth <= 0 orelse G.terminal state then (G.eval state, [], n)
      else
        case G.moves state of
          [] => (G.eval state, [], n)
        | first :: rest =>
            let
              fun child m n =
                let val (s, line, n) =
                      fullPV limit (depth - 1) (G.apply state m) n
                in (~s, m :: line, n) end
              fun loop [] best line n = (best, line, n)
                | loop (m :: ms) best line n =
                    let val (s, l, n) = child m n
                    in if s > best then loop ms s l n else loop ms best line n
                    end
              val (s1, l1, n) = child first n
            in
              loop rest s1 l1 n
            end
    end

  (* alphaBeta, returning (score, line, nodes, cutoffs). Visits the same
     states in the same order as alphaBeta above. *)
  fun abPV limit depth alpha beta state (n, c) =
    let
      val n = tick limit n
    in
      if depth <= 0 orelse G.terminal state then (G.eval state, [], n, c)
      else
        case G.moves state of
          [] => (G.eval state, [], n, c)
        | first :: rest =>
            let
              fun child a m (n, c) =
                let val (s, line, n, c) =
                      abPV limit (depth - 1) (~beta) (~a) (G.apply state m)
                           (n, c)
                in (~s, m :: line, n, c) end
              fun loop [] _ best line n c = (best, line, n, c)
                | loop (m :: ms) a best line n c =
                    let val (s, l, n, c) = child a m (n, c)
                    in
                      if s >= beta then (s, l, n, c + 1)
                      else if s > best
                      then loop ms (if s > a then s else a) s l n c
                      else loop ms a best line n c
                    end
              val (s1, l1, n, c) = child alpha first (n, c)
            in
              if s1 >= beta then (s1, l1, n, c + 1)
              else loop rest (if s1 > alpha then s1 else alpha) s1 l1 n c
            end
    end

  fun search {depth, alpha, beta} state : result =
    let val (s, line, n, c) = abPV ~1 depth alpha beta state (0, 0)
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = c}
    end

  fun searchFull depth state : result =
    let val (s, line, n) = fullPV ~1 depth state 0
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = 0}
    end

  (* The root of one iteration of `deepen`: alpha-beta to `depth` >= 1 that
     tries move number `hint` first and returns
     (score, number of the best move or ~1, line, nodes, cutoffs).

     Trying another move first must not change which of several equal moves
     is returned (alphaBeta returns the first in the order of G.moves). So a
     move that comes before the best one so far in that order is searched with
     alpha lowered by one: a score equal to the best so far is then exact
     instead of a bound, and the earlier move takes its place. *)
  fun rootPV limit depth alpha beta hint state (n, c) =
    let
      val n = tick limit n
      fun number _ [] = []
        | number i (m :: ms) = (i, m) :: number (i + 1) ms
    in
      if G.terminal state then (G.eval state, ~1, [], n, c)
      else
        let
          val (front, others) =
            List.partition (fn (i, _) => i = hint) (number 0 (G.moves state))
          fun child a m (n, c) =
            let val (s, line, n, c) =
                  abPV limit (depth - 1) (~beta) (~a) (G.apply state m) (n, c)
            in (~s, m :: line, n, c) end
          fun loop [] best bi line n c = (best, bi, line, n, c)
            | loop ((i, m) :: rest) best bi line n c =
                let
                  val a = if best > alpha then best else alpha
                  val a' = if i < bi andalso a > ~top then a - 1 else a
                  val (s, l, n, c) = child a' m (n, c)
                in
                  if s >= beta then (s, i, l, n, c + 1)
                  else if s > best orelse (s = best andalso i < bi)
                  then loop rest s i l n c
                  else loop rest best bi line n c
                end
        in
          case front @ others of
            [] => (G.eval state, ~1, [], n, c)
          | (i, m) :: rest =>
              let val (s, l, n, c) = child alpha m (n, c)
              in
                if s >= beta then (s, i, l, n, c + 1)
                else loop rest s i l n c
              end
        end
    end

  fun deepen {maxDepth, maxNodes, window} state : result =
    let
      val limit = case maxNodes of
                    NONE => ~1
                  | SOME k => Int.max (k, 0)
      (* Nothing completed: the static value and the first move. *)
      fun unsearched () : result =
        let val line = if G.terminal state then []
                       else case G.moves state of
                              [] => []
                            | m :: _ => [m]
        in {score = G.eval state, best = firstOf line, pv = line, depth = 0,
            nodes = Int.max (limit, 0), cutoffs = 0}
        end
      (* The window for this depth: everything, or +-w around the last score,
         clipped so that both bounds can be negated. *)
      fun around (SOME w, SOME (p : result)) =
            if w < 1 then (~top, top)
            else
              let val s = #score p
              in (if s <= ~top + w then ~top else s - w,
                  if s >= top - w then top else s + w)
              end
        | around _ = (~top, top)
      fun attempt d prev hint nc =
        let
          val (lo, hi) = around (window, prev)
          val r as (s, _, _, n, c) = rootPV limit d lo hi hint state nc
        in
          (* Fail-soft: a score at or below lo is an upper bound on the true
             value, one at or above hi a lower bound, so the second search
             has the value strictly inside its window. *)
          if s <= lo andalso lo > ~top
          then rootPV limit d (~top) (s + 1) hint state (n, c)
          else if s >= hi andalso hi < top
          then rootPV limit d (s - 1) top hint state (n, c)
          else r
        end
      fun iter d prev hint nc =
        case (SOME (attempt d prev hint nc) handle Budget => NONE) of
          NONE =>
            (case prev of
               NONE => unsearched ()
             | SOME (p : result) =>
                 {score = #score p, best = #best p, pv = #pv p,
                  depth = #depth p, nodes = limit, cutoffs = #cutoffs p})
        | SOME (s, i, line, n, c) =>
            (* A root without moves is the same at every depth. *)
            let val r = {score = s, best = firstOf line, pv = line,
                         depth = if i < 0 then Int.max (maxDepth, d) else d,
                         nodes = n, cutoffs = c}
            in
              if d >= maxDepth orelse i < 0 then r
              else iter (d + 1) (SOME r) i (n, c)
            end
    in
      iter 1 NONE ~1 (0, 0)
    end

  fun idabBudget {maxDepth, maxNodes} state =
    deepen {maxDepth = maxDepth, maxNodes = SOME maxNodes, window = NONE} state

end

(* ====================================================================== *)
(* Hashes that cannot overflow.                                            *)

structure GameHash : GAME_HASH =
struct
  val bits = 30
  val empty = 0

  val mask : word = 0wx3FFFFFFF      (* 2^30 - 1 *)

  (* Everything below is done on words and only the low 30 bits of a result
     are kept. The low bits of a sum or product do not depend on the width of
     the word, and right shifts are only applied to values already cut to 30
     bits (or, in `fold`, to the sign-extended word of an int, whose value is
     the same integer at any width), so the result is the same for 32-bit
     and 63-bit words. Word arithmetic wraps and Word.fromInt takes any int,
     so nothing here can raise. The multipliers are arbitrary odd numbers
     below 2^30; multiplying by an odd number and xor-ing with a right shift
     of itself are both one-to-one on 30 bits. *)

  (* All of an int in 30 bits: the low 30 bits mixed with the rest. *)
  fun fold (v : int) : word =
    let val w = Word.fromInt v
    in Word.andb (Word.xorb (w, Word.~>> (w, 0w30) * 0wx2C1B3C6D), mask) end

  fun mix (w : word) : word =
    let
      val w = Word.andb (w * 0wx2545F491, mask)
      val w = Word.xorb (w, Word.>> (w, 0w15))
      val w = Word.andb (w * 0wx1B873593, mask)
    in
      Word.xorb (w, Word.>> (w, 0w13))
    end

  fun combine (h, v) =
    Word.toInt
      (mix (Word.andb (Word.fromInt h * 0w31 + fold v + 0w1, mask)))

  fun ints vs = List.foldl (fn (v, h) => combine (h, v)) empty vs
end

(* ====================================================================== *)
(* Transposition table.                                                    *)

functor GameTreeSearchTT (G : HASHED_GAME) : GAME_SEARCH_TT =
struct
  type state = G.state
  type move  = G.move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF = 1000000

  val top =
    case Int.maxInt of
      SOME m => m
    | NONE => INF * INF * INF

  (* The score of an entry is the negamax value of `state` at `depth` (Exact),
     or a bound on it: Lower means value >= score, Upper value <= score. The
     move is kept with its position in G.moves, so that it can be moved to
     the front of the list without comparing moves. *)
  datatype bound = Exact | Lower | Upper

  type entry = {state : state, depth : int, score : int, bound : bound,
                move : (int * move) option}

  datatype table = T of {deep : entry option array,
                         recent : entry option array}

  (* 2^24. Without a limit of its own the largest table depends on the
     compiler: Array.maxLen differs, and a request of Int.maxInt slots is
     refused by one compiler and attempted by another. *)
  val maxSlots = 16777216

  fun newTable n =
    if n > maxSlots then raise Size
    else
      let val k = Int.max (n, 1)
      in T {deep = Array.array (k, NONE), recent = Array.array (k, NONE)} end

  fun clear (T {deep, recent}) =
    (Array.modify (fn _ => NONE) deep; Array.modify (fn _ => NONE) recent)

  fun slots (T {deep, ...}) = Array.length deep

  fun entries (T {deep, recent}) =
    let
      fun count a =
        Array.foldl (fn (SOME _, k) => k + 1 | (NONE, k) => k) 0 a
    in
      count deep + count recent
    end

  (* The only thing done with a hash. `mod` with a positive divisor gives
     0 .. divisor - 1 for every int, negative ones and Int.minInt included,
     and cannot overflow, so no hash value can upset the table. An exception
     raised by G.hash itself (Overflow from fixed-width arithmetic, say) is
     not handled and leaves the search as it is: turning it into a slot
     number here would hide a hash that works under one compiler and not
     under another, and make the node counts depend on the compiler. *)
  fun slot (T {deep, ...}) s = G.hash s mod Array.length deep

  (* The entry for exactly this state and depth. *)
  fun find (t as T {deep, recent}) s depth : entry option =
    let
      val i = slot t s
      fun ok (SOME (e : entry)) =
            #depth e = depth andalso G.same (#state e, s)
        | ok NONE = false
      val d = Array.sub (deep, i)
      val r = Array.sub (recent, i)
    in
      if ok d then d else if ok r then r else NONE
    end

  (* The position of a move recorded for this state at any depth. *)
  fun hint (t as T {deep, recent}) s =
    let
      val i = slot t s
      fun pos (SOME (e : entry)) =
            if G.same (#state e, s) then Option.map #1 (#move e) else NONE
        | pos NONE = NONE
    in
      case pos (Array.sub (deep, i)) of
        SOME k => SOME k
      | NONE => pos (Array.sub (recent, i))
    end

  (* Two-deep replacement: the first entry of a slot is the deepest seen, the
     second the latest that did not qualify (or the one it pushed out). *)
  fun store (t as T {deep, recent}) (e : entry) =
    let
      val i = slot t (#state e)
    in
      case Array.sub (deep, i) of
        NONE => Array.update (deep, i, SOME e)
      | SOME old =>
          if #depth e = #depth old andalso G.same (#state e, #state old)
          then Array.update (deep, i, SOME e)
          else if #depth e >= #depth old
          then (Array.update (recent, i, SOME old);
                Array.update (deep, i, SOME e))
          else Array.update (recent, i, SOME e)
    end

  fun number _ [] = []
    | number i (m :: ms) = (i, m) :: number (i + 1) ms

  fun moveOf (SOME (_, m)) = SOME m
    | moveOf NONE = NONE

  (* Fail-soft alpha-beta with the table; `scout` turns on the zero-window
     searches of PVS. Returns (score, move, nodes, cutoffs). *)
  fun tt scout t depth alpha beta state (n, c) =
    let
      val n = n + 1
    in
      if depth <= 0 orelse G.terminal state then (G.eval state, NONE, n, c)
      else
        let
          val hit = find t state depth
          (* A bound from the table narrows the window. *)
          val (a0, b0) =
            case hit of
              SOME {score, bound = Lower, ...} =>
                (if score > alpha then score else alpha, beta)
            | SOME {score, bound = Upper, ...} =>
                (alpha, if score < beta then score else beta)
            | _ => (alpha, beta)
        in
          case hit of
            SOME {score, bound = Exact, move, ...} =>
              (score, moveOf move, n, c)
          | SOME {score, move, ...} =>
              if a0 >= b0 then (score, moveOf move, n, c)
              else expand scout t depth alpha beta a0 b0 hit state (n, c)
          | NONE => expand scout t depth alpha beta a0 b0 hit state (n, c)
        end
    end

  (* Search the moves of `state` in the window (a0, b0), which is (alpha, beta)
     narrowed by the table entry `hit`, and record the outcome. *)
  and expand scout t depth alpha beta a0 b0 (hit : entry option) state (n, c) =
    case G.moves state of
      [] => (G.eval state, NONE, n, c)
    | ms =>
        let
          val numbered = number 0 ms
          val ordered =
            case hint t state of
              NONE => numbered
            | SOME k =>
                let val (front, others) =
                      List.partition (fn (i, _) => i = k) numbered
                in front @ others end
          fun child lo hi m (n, c) =
            let val (s, _, n, c) =
                  tt scout t (depth - 1) (~hi) (~lo) (G.apply state m) (n, c)
            in (~s, n, c) end
          (* Moves after the first: with `scout`, a zero-window search and a
             second one only if it lands inside the window. *)
          fun later a m nc =
            if scout
            then
              let val (s0, n, c) = child a (a + 1) m nc
              in
                if s0 > a andalso s0 < b0 then child s0 b0 m (n, c)
                else (s0, n, c)
              end
            else child a b0 m nc
          fun loop [] _ best bm n c = (best, bm, n, c)
            | loop ((im as (_, m)) :: rest) a best bm n c =
                let val (s, n, c) = later a m (n, c)
                in
                  if s >= b0 then (s, SOME im, n, c + 1)
                  else if s > best
                  then loop rest (if s > a then s else a) s (SOME im) n c
                  else loop rest a best bm n c
                end
          val (v, bm, n, c) =
            case ordered of
              [] => (G.eval state, NONE, n, c)     (* not reached *)
            | (im as (_, m)) :: rest =>
                let val (s, n, c) = child a0 b0 m (n, c)
                in
                  if s >= b0 then (s, SOME im, n, c + 1)
                  else loop rest (if s > a0 then s else a0) s (SOME im) n c
                end
          val stored = case hit of
                         SOME e => #move e
                       | NONE => NONE
          (* v <= a0 is an upper bound and v >= b0 a lower bound on the value.
             If the bound that was crossed came from the table, the two bounds
             meet and the value is known exactly: at a stored lower bound the
             stored move achieves it (the moves just searched only gave upper
             bounds), at a stored upper bound the cutoff move does. *)
          val (kind, mv) =
            if v <= a0
            then if a0 > alpha
                 then (Exact, if isSome stored then stored else bm)
                 else (Upper, bm)
            else if v >= b0
            then (if b0 < beta then Exact else Lower, bm)
            else (Exact, bm)
          val () = store t {state = state, depth = depth, score = v,
                            bound = kind, move = mv}
        in
          (v, moveOf mv, n, c)
        end

  fun alphaBeta t depth alpha beta state =
    let val (s, m, _, _) = tt false t depth alpha beta state (0, 0)
    in (s, m) end

  fun pvs t depth alpha beta state =
    let val (s, m, _, _) = tt true t depth alpha beta state (0, 0)
    in (s, m) end

  (* The line of exact entries below a state. *)
  fun follow t state depth =
    if depth <= 0 orelse G.terminal state then []
    else
      case find t state depth of
        SOME {bound = Exact, move = SOME (_, m), ...} =>
          m :: follow t (G.apply state m) (depth - 1)
      | _ => []

  fun line t state depth NONE = []
    | line t state depth (SOME m) =
        m :: follow t (G.apply state m) (depth - 1)

  fun search t {depth, alpha, beta} state : result =
    let val (s, m, n, c) = tt false t depth alpha beta state (0, 0)
    in {score = s, best = m, pv = line t state depth m,
        depth = Int.max (depth, 0), nodes = n, cutoffs = c}
    end

  fun deepen t maxDepth state : result =
    let
      fun iter d (n, c) =
        let val (s, m, n, c) = tt false t d (~top) top state (n, c)
        in
          if d >= maxDepth
          then {score = s, best = m, pv = line t state d m, depth = d,
                nodes = n, cutoffs = c}
          else iter (d + 1) (n, c)
        end
    in
      iter 1 (0, 0)
    end

  fun idab t maxDepth state =
    let val r = deepen t maxDepth state
    in (#score r, #best r) end

end

(* ====================================================================== *)
(* Move ordering: principal variation, killer moves, history.              *)

functor GameTreeSearchOrdered (G : ORDERED_GAME) : GAME_SEARCH_ORDERED =
struct
  type state = G.state
  type move  = G.move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF = 1000000

  val top =
    case Int.maxInt of
      SOME m => m
    | NONE => INF * INF * INF

  val historySize = 1024
  val historyCap  = 1000000000     (* counts stop growing here: no overflow *)

  (* What a cutoff at `depth` (>= 1) adds to a count: depth * depth, but not
     more than historyCap, so that neither the square nor the sum of a count
     below the cap and a bonus leaves a 32-bit int. 31622 is the largest
     depth whose square is below historyCap. *)
  fun bonus depth = if depth > 31622 then historyCap else depth * depth

  (* The working memory of one call. *)
  type memory = {killers : (move option * move option) array,
                 history : int array}

  fun newMemory plies : memory =
    {killers = Array.array (Int.max (plies, 0) + 1, (NONE, NONE)),
     history = Array.array (historySize, 0)}

  fun key m = G.moveIndex m mod historySize

  fun firstOf [] = NONE
    | firstOf (m :: _) = SOME m

  (* Move the moves equal to k (normally one) to the front. *)
  fun pull NONE ms = ms
    | pull (SOME k) ms =
        let val (front, others) =
              List.partition (fn m => G.sameMove (m, k)) ms
        in front @ others end

  (* Highest count first. Stable: of two moves with the same count the
     earlier stays first. A bottom-up merge sort, O(n log n) comparisons for
     the moves that have a count, with no recursion deeper than log n. *)
  fun byHistory history ms =
    let
      (* Both runs are in order and everything in `xs` came before everything
         in `ys`; on a tie the element of `xs` goes first. *)
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (xs as (x : int * move) :: xs', ys as y :: ys', acc) =
            if #1 y > #1 x then merge (xs, ys', y :: acc)
            else merge (xs', ys, x :: acc)
      (* One pass: merge neighbouring runs, keeping the runs in order. *)
      fun pass (a :: b :: rest, acc) = pass (rest, merge (a, b, []) :: acc)
        | pass ([a], acc) = List.rev (a :: acc)
        | pass ([], acc) = List.rev acc
      fun runs [] = []
        | runs [r] = r
        | runs rs = runs (pass (rs, []))
      (* Counts are never negative, so the moves that have none (most of
         them, as a rule) follow the others in the order given and need no
         sorting. *)
      val keyed = List.map (fn m => (Array.sub (history, key m), m)) ms
      val (counted, others) = List.partition (fn (h, _) => h > 0) keyed
    in
      if null counted then ms
      else List.map #2 (runs (List.map (fn x => [x]) counted))
           @ List.map #2 others
    end

  fun arrange ({killers, history} : memory) ply pvMove state ms =
    let
      val (k1, k2) =
        if ply < Array.length killers then Array.sub (killers, ply)
        else (NONE, NONE)
    in
      pull pvMove (pull k1 (pull k2 (byHistory history (G.order state ms))))
    end

  fun reward ({killers, history} : memory) ply depth m =
    let
      val k = key m
      val h = Array.sub (history, k)
      val () = if h < historyCap
               then Array.update (history, k, h + bonus depth)
               else ()
    in
      if ply < Array.length killers
      then
        case Array.sub (killers, ply) of
          (SOME k1, _) =>
            if G.sameMove (k1, m) then ()
            else Array.update (killers, ply, (SOME m, SOME k1))
        | (NONE, _) => Array.update (killers, ply, (SOME m, NONE))
      else ()
    end

  (* `pvLine` is what is left of the previous principal variation at this
     node, [] once the search has left it. *)
  fun go mem ply depth alpha beta pvLine state (n, c) =
    let
      val n = n + 1
    in
      if depth <= 0 orelse G.terminal state then (G.eval state, [], n, c)
      else
        case arrange mem ply (firstOf pvLine) state (G.moves state) of
          [] => (G.eval state, [], n, c)
        | first :: rest =>
            let
              fun below m =
                case pvLine of
                  p :: ps => if G.sameMove (p, m) then ps else []
                | [] => []
              fun child a m (n, c) =
                let val (s, line, n, c) =
                      go mem (ply + 1) (depth - 1) (~beta) (~a) (below m)
                         (G.apply state m) (n, c)
                in (~s, m :: line, n, c) end
              fun cut m = reward mem ply depth m
              fun loop [] _ best line n c = (best, line, n, c)
                | loop (m :: ms) a best line n c =
                    let val (s, l, n, c) = child a m (n, c)
                    in
                      if s >= beta then (cut m; (s, l, n, c + 1))
                      else if s > best
                      then loop ms (if s > a then s else a) s l n c
                      else loop ms a best line n c
                    end
              val (s1, l1, n, c) = child alpha first (n, c)
            in
              if s1 >= beta then (cut first; (s1, l1, n, c + 1))
              else loop rest (if s1 > alpha then s1 else alpha) s1 l1 n c
            end
    end

  fun search {depth, alpha, beta} state : result =
    let val (s, line, n, c) =
          go (newMemory depth) 0 depth alpha beta [] state (0, 0)
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = c}
    end

  fun deepen maxDepth state : result =
    let
      val mem = newMemory maxDepth
      fun iter d pv (n, c) =
        let val (s, line, n, c) = go mem 0 d (~top) top pv state (n, c)
        in
          if d >= maxDepth
          then {score = s, best = firstOf line, pv = line, depth = d,
                nodes = n, cutoffs = c}
          else iter (d + 1) line (n, c)
        end
    in
      iter 1 [] (0, 0)
    end

end

(* ====================================================================== *)
(* Games where the mover does not change on every move.                    *)

functor GameTreeSearchTurns (G : TURN_GAME) : GAME_SEARCH_TURNS =
struct
  type state = G.state
  type move  = G.move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF = 1000000

  val top =
    case Int.maxInt of
      SOME m => m
    | NONE => INF * INF * INF

  fun firstOf [] = NONE
    | firstOf (m :: _) = SOME m

  fun fullPV depth state n =
    let
      val n = n + 1
    in
      if depth <= 0 orelse G.terminal state then (G.eval state, [], n)
      else
        case G.moves state of
          [] => (G.eval state, [], n)
        | first :: rest =>
            let
              fun child m n =
                let
                  val next = G.apply state m
                  val (s, line, n) = fullPV (depth - 1) next n
                in
                  (if G.sameMover (state, next) then s else ~s, m :: line, n)
                end
              fun loop [] best line n = (best, line, n)
                | loop (m :: ms) best line n =
                    let val (s, l, n) = child m n
                    in if s > best then loop ms s l n else loop ms best line n
                    end
              val (s1, l1, n) = child first n
            in
              loop rest s1 l1 n
            end
    end

  fun abPV depth alpha beta state (n, c) =
    let
      val n = n + 1
    in
      if depth <= 0 orelse G.terminal state then (G.eval state, [], n, c)
      else
        case G.moves state of
          [] => (G.eval state, [], n, c)
        | first :: rest =>
            let
              (* The same player moves again: the child maximises the same
                 quantity, so it gets the window as it stands. *)
              fun child a m (n, c) =
                let
                  val next = G.apply state m
                in
                  if G.sameMover (state, next)
                  then
                    let val (s, line, n, c) =
                          abPV (depth - 1) a beta next (n, c)
                    in (s, m :: line, n, c) end
                  else
                    let val (s, line, n, c) =
                          abPV (depth - 1) (~beta) (~a) next (n, c)
                    in (~s, m :: line, n, c) end
                end
              fun loop [] _ best line n c = (best, line, n, c)
                | loop (m :: ms) a best line n c =
                    let val (s, l, n, c) = child a m (n, c)
                    in
                      if s >= beta then (s, l, n, c + 1)
                      else if s > best
                      then loop ms (if s > a then s else a) s l n c
                      else loop ms a best line n c
                    end
              val (s1, l1, n, c) = child alpha first (n, c)
            in
              if s1 >= beta then (s1, l1, n, c + 1)
              else loop rest (if s1 > alpha then s1 else alpha) s1 l1 n c
            end
    end

  fun search {depth, alpha, beta} state : result =
    let val (s, line, n, c) = abPV depth alpha beta state (0, 0)
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = c}
    end

  fun searchFull depth state : result =
    let val (s, line, n) = fullPV depth state 0
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = 0}
    end

  fun negamax depth state =
    let val (s, line, _) = fullPV depth state 0
    in (s, firstOf line) end

  fun alphaBeta depth alpha beta state =
    let val (s, line, _, _) = abPV depth alpha beta state (0, 0)
    in (s, firstOf line) end

  fun idab maxDepth state =
    let
      fun iter d =
        let val r = alphaBeta d (~top) top state
        in if d >= maxDepth then r else iter (d + 1) end
    in
      iter 1
    end

end

(* ====================================================================== *)
(* Quiescence search.                                                      *)

functor GameTreeSearchQuiet (G : NOISY_GAME) : GAME_SEARCH_QUIET =
struct
  type state = G.state
  type move  = G.move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF = 1000000

  fun firstOf [] = NONE
    | firstOf (m :: _) = SOME m

  (* Quiescent value without pruning: the better of standing pat and the
     best noisy move. *)
  fun quietFull plies state n =
    let
      val n = n + 1
      val stand = G.eval state
    in
      if plies <= 0 orelse G.terminal state then (stand, [], n)
      else
        let
          fun loop [] best line n = (best, line, n)
            | loop (m :: ms) best line n =
                let val (s, l, n) =
                      quietFull (plies - 1) (G.apply state m) n
                in
                  if ~s > best then loop ms (~s) (m :: l) n
                  else loop ms best line n
                end
        in
          loop (G.noisy state) stand [] n
        end
    end

  (* The same inside a window: the stand-pat score is a lower bound on the
     value, so it can cut off at once and raises alpha otherwise. *)
  fun quiet plies alpha beta state (n, c) =
    let
      val n = n + 1
      val stand = G.eval state
    in
      if plies <= 0 orelse G.terminal state then (stand, [], n, c)
      else if stand >= beta then (stand, [], n, c + 1)
      else
        let
          fun loop [] _ best line n c = (best, line, n, c)
            | loop (m :: ms) a best line n c =
                let
                  val (s0, l, n, c) =
                    quiet (plies - 1) (~beta) (~a) (G.apply state m) (n, c)
                  val s = ~s0
                in
                  if s >= beta then (s, m :: l, n, c + 1)
                  else if s > best
                  then loop ms (if s > a then s else a) s (m :: l) n c
                  else loop ms a best line n c
                end
        in
          loop (G.noisy state) (if stand > alpha then stand else alpha)
               stand [] n c
        end
    end

  fun fullPV maxPly depth state n =
    if G.terminal state then (G.eval state, [], n + 1)
    else if depth <= 0 then quietFull maxPly state n
    else
      case G.moves state of
        [] => (G.eval state, [], n + 1)
      | first :: rest =>
          let
            fun child m n =
              let val (s, line, n) =
                    fullPV maxPly (depth - 1) (G.apply state m) n
              in (~s, m :: line, n) end
            fun loop [] best line n = (best, line, n)
              | loop (m :: ms) best line n =
                  let val (s, l, n) = child m n
                  in if s > best then loop ms s l n else loop ms best line n
                  end
            val (s1, l1, n) = child first (n + 1)
          in
            loop rest s1 l1 n
          end

  fun abPV maxPly depth alpha beta state (n, c) =
    if G.terminal state then (G.eval state, [], n + 1, c)
    else if depth <= 0 then quiet maxPly alpha beta state (n, c)
    else
      case G.moves state of
        [] => (G.eval state, [], n + 1, c)
      | first :: rest =>
          let
            fun child a m (n, c) =
              let val (s, line, n, c) =
                    abPV maxPly (depth - 1) (~beta) (~a) (G.apply state m)
                         (n, c)
              in (~s, m :: line, n, c) end
            fun loop [] _ best line n c = (best, line, n, c)
              | loop (m :: ms) a best line n c =
                  let val (s, l, n, c) = child a m (n, c)
                  in
                    if s >= beta then (s, l, n, c + 1)
                    else if s > best
                    then loop ms (if s > a then s else a) s l n c
                    else loop ms a best line n c
                  end
            val (s1, l1, n, c) = child alpha first (n + 1, c)
          in
            if s1 >= beta then (s1, l1, n, c + 1)
            else loop rest (if s1 > alpha then s1 else alpha) s1 l1 n c
          end

  fun quiesce {maxPly, alpha, beta} state : result =
    let val (s, line, n, c) = quiet maxPly alpha beta state (0, 0)
    in {score = s, best = firstOf line, pv = line, depth = 0, nodes = n,
        cutoffs = c}
    end

  fun search {depth, maxPly, alpha, beta} state : result =
    let val (s, line, n, c) = abPV maxPly depth alpha beta state (0, 0)
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = c}
    end

  fun searchFull {depth, maxPly} state : result =
    let val (s, line, n) = fullPV maxPly depth state 0
    in {score = s, best = firstOf line, pv = line,
        depth = Int.max (depth, 0), nodes = n, cutoffs = 0}
    end

end
