(* gametree.sig

   Signatures for the sml-gametree adversarial game-tree search library.
   The implementation (gametree.sml) provides functor GameTreeSearch.

   Usage:
     structure MySearch = GameTreeSearch(MyGame)
     val (score, mv) = MySearch.bestMove 6 initialState

   Algorithms (all depth-bounded, deterministic, no FFI/clock):
     negamax    — plain minimax; the correctness oracle
     alphaBeta  — negamax + alpha-beta pruning (same result, faster)
     pvs        — principal-variation search / NegaScout
     idab       — iterative-deepening alpha-beta
     mateSearch — deepening alpha-beta that prefers fast wins and slow losses
     bestMove   — the move of mateSearch
*)

signature GAME =
sig
  type state
  type move

  val hash     : state -> int
  val moves    : state -> move list
  val apply    : state -> move -> state
  val terminal : state -> bool
  val eval     : state -> int
end

signature GAME_SEARCH =
sig
  type state
  type move

  (* The score to return from `eval` for a decided game: INF for a win of the
     side to move, ~INF for a loss. Heuristic values should stay strictly
     between the two. *)
  val INF       : int

  (* The first argument is the depth in plies; 0 or less just evaluates the
     state (`idab`, `mateSearch` and `bestMove` search at least one ply). A
     state without moves is evaluated even if it is not `terminal`, and has no
     best move.

     `alphaBeta depth alpha beta` and `pvs depth alpha beta` agree with
     `negamax` when the result lies strictly between alpha and beta; otherwise
     the score is only a bound and the move may differ. (~INF, INF) covers every
     result as long as `eval` stays within +-INF. Bounds must be negatable
     (not Int.minInt). `idab` always agrees with `negamax`.

     These four back scores up unchanged: every forced win scores INF whatever
     its length, and among equal moves the first is returned. Use `bestMove` or
     `mateSearch` to play a won game to its end. *)
  val negamax   : int -> state -> int * move option
  val alphaBeta : int -> int -> int -> state -> int * move option
  val pvs       : int -> int -> int -> state -> int * move option
  val idab      : int -> state -> int * move option

  (* Like `idab`, but among wins the one in the fewest plies is best, and among
     losses the one in the most plies. `plies` is the distance of a forced win
     (score >= INF) or loss (score <= ~INF), NONE when there is neither within
     the depth. The score is that of `negamax` as long as only decided states
     evaluate to INF or beyond. *)
  val mateSearch : int -> state
                   -> {score : int, plies : int option, move : move option}

  (* The move of `mateSearch`; NONE if there is none to make. *)
  val bestMove  : int -> state -> move option
end
