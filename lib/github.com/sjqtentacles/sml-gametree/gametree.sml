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

end
