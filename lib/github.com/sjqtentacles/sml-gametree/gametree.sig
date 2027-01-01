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
     search     — alpha-beta reporting the principal variation and node counts
     searchFull — negamax reporting the same
     deepen     — iterative deepening with an optional node budget and
                  aspiration windows; idabBudget is its budget-only form

   Further functors, each over GAME plus the one or two functions it needs:
     GameTreeSearchTT (HASHED_GAME)       transposition table
     GameTreeSearchOrdered (ORDERED_GAME) killer / history / PV move ordering
     GameTreeSearchTurns (TURN_GAME)      a player may move twice in a row
     GameTreeSearchQuiet (NOISY_GAME)     quiescence search at the depth cut

   structure GameHash (GAME_HASH): hash values that cannot overflow, for
   writing `hash`.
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

  (* What the instrumented searches below return.
       score    as the plain search of the same kind
       best     the first move of `pv`, NONE when `pv` is empty
       pv       the line of play the score was backed up along. When the score
                is exact (strictly inside the window) it ends in the state
                whose `eval` is the score, negated once per ply; when the
                score is only a bound it is the refutation found, no more.
       depth    the depth searched (for `deepen`, the last one completed)
       nodes    states visited, the root included
       cutoffs  beta cutoffs taken *)
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  (* `search {depth, alpha, beta}` has the score and move of
     `alphaBeta depth alpha beta`; `searchFull depth` those of `negamax depth`
     (no pruning, so `nodes` is the size of the whole tree to that depth). *)
  val search     : {depth : int, alpha : int, beta : int} -> state -> result
  val searchFull : int -> state -> result

  (* Iterative deepening from depth 1 to `maxDepth` (at least 1), each depth
     searched once with the best root move of the previous depth tried first.

     maxNodes = SOME n stops the search before it visits more than n states in
     total and returns the last depth that was completed, with `nodes` = n. If
     not even depth 1 was completed, `depth` is 0, `score` is `eval` of the
     root and `best` is its first move (NONE if it has none or is terminal).

     window = SOME w (w >= 1) searches each depth after the first in the
     aspiration window (previous score - w, previous score + w) and searches
     again with the failed side opened when the score falls outside it.

     A search that completes depth d has the score of `idab d`, whatever the
     window, and also its move as long as no state scores Int.maxInt or
     ~Int.maxInt. With such scores the move can be another one of the same
     score: a window cannot be opened beyond +-Int.maxInt, so a root move
     that reaches the bound ends the iteration before an equal move earlier
     in `moves` is seen. This cannot happen while `eval` stays within +-INF.
     `nodes` and
     `cutoffs` are totals over all depths and re-searches; after a budget stop
     `cutoffs` counts the completed depths only. *)
  val deepen     : {maxDepth : int, maxNodes : int option, window : int option}
                   -> state -> result

  (* `deepen` with a node budget and no aspiration window. *)
  val idabBudget : {maxDepth : int, maxNodes : int} -> state -> result
end

(* ------------------------------------------------------------------------ *)
(* Transposition table.

   `same` must be an equivalence on states that implies equal `hash`, equal
   `moves` (in the same order), `terminal` and `eval`, and that `apply`
   preserves. The table compares states with `same` and uses `hash` only to
   pick a slot (`hash s mod slots`), so results never depend on hash
   collisions. Every int is a usable hash value: negative ones, Int.minInt
   and Int.maxInt included.

   `hash` itself must not raise. The functor calls it and does not handle
   what it raises, so an exception from `hash` comes out of whichever search
   was running. The usual case is Overflow: a hash such as `h * 31 + v` over
   the cells of a board exceeds a 32-bit `int` (MLton's default) after a few
   steps and raises there, while the same code runs under a compiler with a
   wider `int` (Poly/ML). The functor cannot repair that from the inside;
   write such a hash with GameHash below, which cannot overflow and gives
   the same value under every compiler. GameTreeSearch never calls `hash`,
   so this only matters once a game is given to GameTreeSearchTT. *)
signature HASHED_GAME =
sig
  include GAME
  val same : state * state -> bool
end

(* Hash values for `GAME.hash` that cannot overflow.

   `combine (h, v)` adds the int v to the hash h. Both may be any int. The
   result is at least 0 and below 2^bits (bits = 30, so it fits every `int`
   of 31 bits or more), no function here raises, and a result depends only
   on the integers given, not on the compiler or the width of `int`.
   `ints vs` combines a list from `empty`, left to right:

     fun hash board = GameHash.ints (cells board)
     fun hash (board, side) = GameHash.combine (GameHash.ints board, side)

   This is a table hash, not a cryptographic one: different inputs can give
   the same value, which costs a table speed and never correctness. *)
signature GAME_HASH =
sig
  val bits    : int
  val empty   : int
  val combine : int * int -> int
  val ints    : int list -> int
end

signature GAME_SEARCH_TT =
sig
  type state
  type move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF : int

  (* A mutable table with the given number of slots (at least 1), two entries
     per slot: the deepest search seen and the most recent other one (the
     "two-deep" scheme of Breuker, Uiterwijk and van den Herik, "Replacement
     Schemes for Transposition Tables", ICCA Journal 17(4), 1994). An entry
     records a state, the depth it was searched to, the score, whether that is
     exact or a lower or upper bound, and the best move.

     A table may be kept and shared between calls, depths and root states of
     the same game; `clear` empties it. *)
  type table
  val newTable : int -> table
  val clear    : table -> unit
  val slots    : table -> int      (* as given to newTable *)

  (* The largest table, 2^24 = 16777216 slots. `newTable n` raises Size for
     n > maxSlots, under every compiler and before anything is allocated;
     n < 1 gives one slot. A table of maxSlots slots takes two arrays of that
     length, so a smaller request can still run out of memory. *)
  val maxSlots : int
  val entries  : table -> int      (* entries in use, at most 2 * slots *)

  (* As the functions of the same name in GAME_SEARCH: the score agrees with
     `negamax` at the same depth when it lies strictly between alpha and beta,
     and is a bound on the right side otherwise. An entry is only used for a
     search of exactly its own depth, which is what makes this hold whatever
     the table contains; entries of other depths still supply the move to try
     first.

     The move is a best move whenever the score is exact, but among several
     equal moves it need not be the first, and it can depend on what the
     table held. *)
  val alphaBeta : table -> int -> int -> int -> state -> int * move option
  val pvs       : table -> int -> int -> int -> state -> int * move option
  val idab      : table -> int -> state -> int * move option

  (* `alphaBeta` with counters. `nodes` counts states visited, including
     those answered from the table. `pv` is read back from the table and can
     stop short of `depth` plies when entries were overwritten. *)
  val search    : table -> {depth : int, alpha : int, beta : int}
                  -> state -> result

  (* `idab` with counters summed over all depths. *)
  val deepen    : table -> int -> state -> result
end

(* ------------------------------------------------------------------------ *)
(* Move ordering. None of it changes the value of a state, only how much of
   the tree is visited (and, when the score is only a bound because it fell
   outside the window, which bound is reported: see `search` below).

   sameMove   equality of moves
   order      static ordering: `order s (moves s)` must be a permutation of
              its argument, most promising first (the identity will do)
   moveIndex  a small key for the history table, e.g. the target square;
              different moves may share one, and any int is allowed *)
signature ORDERED_GAME =
sig
  include GAME
  val sameMove  : move * move -> bool
  val order     : state -> move list -> move list
  val moveIndex : move -> int
end

signature GAME_SEARCH_ORDERED =
sig
  type state
  type move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF : int

  (* Fail-soft alpha-beta that tries, at each node: the move of the previous
     iteration's principal variation (`deepen` only), then the two killer
     moves of this ply (the last two distinct moves that caused a beta cutoff
     at the same distance from the root), then the remaining moves in `order`,
     stably sorted by their history count (depth * depth added per cutoff,
     at most 10^9 at a time and no more once a count has reached 10^9;
     Schaeffer, "The History Heuristic and Alpha-Beta Search Enhancements in
     Practice", IEEE PAMI 11(11), 1989). Killers and history live for one
     call.

     The score agrees with `negamax` at the same depth, and so with
     GAME_SEARCH.alphaBeta on the same window, when it lies strictly between
     alpha and beta. Otherwise it is a bound on the same side as alphaBeta's
     (at most alpha when the value is, at least beta when the value is), but
     not necessarily the same number: a fail-soft bound is the score of the
     move that happened to cut off, and the moves are tried in another order.
     The move is a best move when the score is exact, not necessarily the
     first of several equal ones.

     Ordering a node costs O(n log n) for its n moves. *)
  val search : {depth : int, alpha : int, beta : int} -> state -> result

  (* Iterative deepening from depth 1 to the given depth (at least 1) on the
     unlimited window, keeping killers and history between depths; counters
     are totals. *)
  val deepen : int -> state -> result
end

(* ------------------------------------------------------------------------ *)
(* Games in which the same player may move twice in a row (extra turns,
   forced passes modelled as a change of mover only, ...).

   `sameMover (s, apply s m)` is true when the player to move after m is the
   player who made it. `eval` is still from the point of view of the side to
   move in the state it is given. *)
signature TURN_GAME =
sig
  include GAME
  val sameMover : state * state -> bool
end

signature GAME_SEARCH_TURNS =
sig
  type state
  type move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF : int

  (* As in GAME_SEARCH, except that a child's score is negated (and its window
     swapped) only when the mover changed. Depth still counts moves, not
     changes of mover. With `sameMover` constantly false these are exactly the
     GAME_SEARCH functions. *)
  val negamax    : int -> state -> int * move option
  val alphaBeta  : int -> int -> int -> state -> int * move option
  val idab       : int -> state -> int * move option
  val search     : {depth : int, alpha : int, beta : int} -> state -> result
  val searchFull : int -> state -> result
end

(* ------------------------------------------------------------------------ *)
(* Quiescence search: at the depth cut, keep searching the `noisy` moves
   (captures and the like; a subset of `moves`) so that `eval` is only trusted
   in quiet states. *)
signature NOISY_GAME =
sig
  include GAME
  val noisy : state -> move list
end

signature GAME_SEARCH_QUIET =
sig
  type state
  type move
  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}

  val INF : int

  (* The quiescent value of a state: the side to move may stand pat on `eval`
     or play any noisy move, whichever is better, and so may the opponent in
     turn, for at most `maxPly` plies (0 or less is plain `eval`). Fail-soft in
     the window, like alphaBeta. `best` is NONE when standing pat is best. *)
  val quiesce    : {maxPly : int, alpha : int, beta : int} -> state -> result

  (* Alpha-beta to `depth` over all moves, then `quiesce` instead of `eval`
     where the depth runs out. Terminal states and states without moves are
     evaluated as always. `pv` runs on into the quiescence moves. *)
  val search     : {depth : int, maxPly : int, alpha : int, beta : int}
                   -> state -> result

  (* The same value without any pruning: the oracle for `search`. *)
  val searchFull : {depth : int, maxPly : int} -> state -> result
end
