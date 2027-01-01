# Profiling Barbarossa

How to measure where the time and the allocation go in the engine, and what was found. First measurement 2026-10,
version 0.9.0 in development (branch `expo`, from `nmlm`). GHC 9.10.3, Ryzen 7 7840HS, single thread.

All numbers: deterministic perf build of SelfPlay, `SelfPlay -P -i tests/data/tests.fen -d 10` (50 positions, a local
file), 9919183 nodes in every build, 16.6 s and 67.07 GB allocated without timers: 1.68 us and 6.76 KB per node.

## Summary

- The module structure does not limit the speed: more unfoldings or fewer exports bring nothing.
- The GHC profiler gives right call counts and wrong times. Use direct timers in the optimized build.
- No large hot spot. Eval 30%, move generation 19%, quiet sort 7%, make move 6%, TT 6%, the search itself about 30%.
- SEE (2%) and the TT (6%) are fine. The eval is called at 96% of the nodes, mostly for the stand pat.
- Allocation: half is in the search itself, a quarter in the move generation. GC is only 2% of the time, but allocation
  still costs: with a large nursery the engine gets slower.
- Proven gain so far: the statistics counters which the search does not read cost 2.2% of the time.

## Method

### Comparing speeds

This PC throttles: the same build ran between 400k and 600k nodes/s in one afternoon. Only runs alternating between two
builds in the same period can be compared; the node count must be identical. Spread about 1% when not throttling.

### Module structure

| Build | Nodes/s | Result |
|---|---|---|
| Current | about 590k | |
| `-fexpose-all-unfoldings -fspecialise-aggressively` | about 590k | no gain |
| Explicit export list of Moves.Core (before: everything) | 559k against 567k | noise |

In the Core of Search.Core no monad dictionaries are left and few calls into other modules (`betaCut`, `doNullMove`,
`qsDelta`, `legalMove`, `moveChecks`, `retrieveEntry`, `writeCache`). To check it: the flag `ddump` (default on) writes
`*.dump-simpl` next to the objects in `.stack-work/dist`. Merging modules was not built; these results give it little
chance. Import lists have no effect on the optimization, only export lists.

### GHC profiler

Late cost centres are inserted after the optimization and are the best the profiler offers:

```
stack build --library-profiling --executable-profiling --flag Barbarossa:-qscollect --flag Barbarossa:reproselfplay \
    --flag Barbarossa:-ddump --ghc-options "-fno-prof-auto -fprof-late" Barbarossa:exe:SelfPlay
```

- The stanza needs `Other-extensions: TemplateHaskell` (only for this build), otherwise: "cannot find object file ...
  while linking an interpreted expression" (Struct.Status).
- `SelfPlay ... +RTS -p -RTS` writes the `.prof`.
- It runs 3 times slower (155k nodes/s). The vector and primitive operations stay as cost centres with hundreds of
  millions of entries, also with `configure-options: $everything: [--profiling-detail=none]` in `stack.yaml`.
- So it overstates what uses vectors: the quiet sort looked like 30%, it is 7%. Use its entry counts, not its times.
- Use a separate worktree: the flags rebuild everything.

### Direct timers

In the normal optimized build (a worktree, not for committing), around the functions of interest:

```haskell
timedIO :: Int -> IO a -> IO a
timedIO i act = do
    a0 <- getAllocationCounter          -- GHC.Conc, counts down
    t0 <- now                           -- foreign import ccall unsafe "QueryPerformanceCounter"
    r <- act
    !_ <- evaluate r
    t1 <- now
    a1 <- getAllocationCounter
    ...                                 -- add t1 - t0, 1 and a0 - a1 to global counters of i

timed :: Int -> a -> a                  -- NOINLINE
timed i x = unsafeDupablePerformIO $ timedIO i (evaluate x)
```

- Rename `f` to `f'` and add `f a = timed n (f' a)`; pure results must be forced first (lists to the end, for the move
  lists with the elements), but what the timed function consumes must be forced before the timer starts.
- Runs agree within 1%, also the node count stays identical.
- Calibrate with an empty `timed`: here 28 ns and 176 bytes are measured per call inside the timer, the whole cost of
  a timed call is 93 ns. Subtract the inner part per call and, for nested timers, the whole cost of the inner calls.
- A timer stops inlining and worker/wrapper across it, so it can move allocation a bit (see `doFromToMove`).
- Timed lists are fully forced, a little more than a lazy search would consume.

The scripts of this measurement (`patch_timing*.py`, `patch_nostats.py`, `speed_ab.sh`) and the raw output are in
`C:\Learn\Data\measurements\search\speed`.

## Results

Shares of 16.6 s and 67.07 GB, corrected as above. The time of `genMoveCaptWL` is without SEE and `theAttacs`, assuming
all `theAttacs` calls are in it.

| Part | Calls | Per call | Time | Bytes per call | Allocation |
|---|---|---|---|---|---|
| `posEval` | 9.57M | 513 ns | 29.5% | 472 | 6.7% |
| **Move generation** | | | **19.0%** | | **24.9%** |
| `genMoveCaptWL`, own | 4.38M | 251 ns | 6.6% | 1610 | 10.5% |
| `genMoveNCapt` | 0.52M | 1107 ns | 3.5% | 7520 | 5.9% |
| `genMoveFCheck` | 0.51M | 733 ns | 2.2% | 3400 | 2.6% |
| `seeMoveValue` | 6.94M | 45 ns | 1.9% | 200 | 2.1% |
| `genMovePromo` | 4.39M | 65 ns | 1.7% | 203 | 1.3% |
| `genMoveNCaptToCheck` | 0.83M | 308 ns | 1.5% | 1416 | 1.8% |
| `theAttacs` | 10.7M | 21 ns | 1.4% | 49 | 0.8% |
| `genMoveCast` | 0.58M | 51 ns | 0.2% | | 0.0% |
| **Quiet sort** | | | **7.0%** | | **8.9%** |
| `dirSort` (depth up to 2) | 0.59M | 1268 ns | 4.5% | 6200 | 5.4% |
| `makeMTS`, selection steps | 3.32M | 123 ns | 2.5% | 694 | 3.4% |
| `doFromToMove` with `updatePos` | 9.66M | 109 ns | 6.3% | at least 439 | at least 6.3% |
| **TT** | | | **6.1%** | | **0.6%** |
| `ttRead` | 9.93M | 93 ns | 5.5% | 37 | 0.5% |
| `ttStore` | 2.03M | 47 ns | 0.6% | | 0.1% |
| `moveChecks` | 12.1M | 28 ns | 2.1% | | 0.0% |
| `legalMove` | 1.12M | 72 ns | 0.5% | | 0.1% |
| **Not timed: search loop, state, repetition, ...** | | 490 ns per node | **about 30%** | 3500 per node | **about 52%** |

Findings:

- **TT.** Fast as expected: 93 ns per read, probably mostly the memory access of the cell (not measured separately).
- **SEE.** 45 ns per call, about 200 bytes: little to gain. The list `acc` could go,
  at most about 2% of time and allocation together.
- **Move generation.** Lists everywhere: `genMoveNCapt` allocates about 250 bytes per move (the pair of squares, the move,
  the list cells over `concatMap`, `map`, `++`). `genMoveCaptWL` builds and sorts lists of `LMove` by `Data.List.sort`,
  1.6 KB per call, called in nearly every QS node. Largest allocation among the timed parts.
- **Eval.** Lazy already (`staticScore`), but needed at 96% of the nodes, mostly as the stand pat. The attack fields of the
  position are lazy (`lazyBits`), so part of their cost is counted in the first function using them, often the eval.
- **Search itself.** Half of the allocation, 3.5 KB per node. The state is copied at every change: `PVState` (`absdp`,
  `maxdp`, `lmrrs`, ...) and with every counter also `SStats` (16 words). Further `NodeState`, `Path` and the closures of
  the two nested CPS state monads (`Search = CState PVState Game`, `Game = CState MyState CtxIO`).

## Experiments on allocation

### Nursery size (`+RTS -A`), 3 alternating runs each

| `-A` | Time | GC |
|---|---|---|
| 256k | 18.6 s | 1.8 s |
| 512k | 17.6 s | 1.2 s |
| 1m | 17.2 s | 0.7 s |
| 4m (default) | 16.8 s | 0.3 s |
| 16m | 18.8 s | 0.2 s |
| 64m | 20.1 s | 0.1 s |

The default is the best of these. From 16m the engine gets slower although the GC time falls: allocating through more
memory than the caches hold costs cache misses. So allocation costs more than the 2% GC time shows; reducing it should
help more than that. Not tested: other sizes near 4m, and the other PC (other caches).

### Statistics counters off

The counters the search does not read (`reTrieve`, `reFail`, `incBeta`, `incRedu`, `incReSe`, `incReBe`, `incReMi`)
as no-ops; `sNodes`, `sNodesQS`, `sRSuc` stay. 4 alternating runs: same nodes, allocation -4.6% (67.07 to 64.00 GB), time
-2.2% (16.73 to 16.37 s). The statistics are needed by `SelfPlay -P` (beta cut rates for search comparisons), so a build
flag would be the way, off for the engine. Done (expo): `-DNO_SEARCH_STATS` in the stanza of the engine, SelfPlay keeps them.

## Generated against consumed quiet moves

Counted in the interior nodes (`patch_gencount.py`; expected node type, not the real one). Of 2.01M move loops 498k (25%)
generate the quiet moves: the staged laziness works, captures, TT move and killers cut before. Once generated, the sort
forces all of them, on average 32.5.

| Loops with generated quiet moves | Generations | Moves | Consumed | Cut after generation |
|---|---|---|---|---|
| No futility, depth up to 2 | 106752 | 3664978 | 36% | 70% |
| No futility, depth over 2 | 67431 | 2299618 | 57% | 46% |
| Futility on | 323894 | 10226873 | 95% | 8% |

- With futility on (65% of the generations, 63% of the moves) nearly all moves are just pruned: 11.9M pruned moves in these
  loops. They are generated and sorted, then rejected one by one; only captures, checks, passers and new queen attacks are
  searched (`canPruneMove`). Filter first, sort only the rest.
- The expected node type does not separate the cases: of the generations in expected all nodes without futility 56% end
  with a cut (expected cut nodes: 69%).
- Without futility at depth up to 2 only 36% of the moves are used, but `dirSort` sorts all: a lazy selection could help.

## Filter before the quiet sort (fsrt)

Zero window nodes with futility pruning: only the moves `canPruneMove` rejects not, plus the best pruned move (so that
the test for no valid moves and the best move of a fail low stay as they were), are sorted. Parameter `epQFilt`.

| Build | Nodes | Time | Nodes/s | Allocation per node |
|---|---|---|---|---|
| expo | 9919183 | 16.56 s | 599k | 6.76 KB |
| fsrt, filter off | 9919183 | 16.99 s | 584k | 6.82 KB |
| fsrt, filter on (same binary) | 10169685 | 16.60 s | 613k | 6.22 KB |
| fsrt, filter hard coded | 10169685 | 16.48 s | 617k | |

- Same binary against itself looks better than it is: +5.3% nodes/s, while the off side is slower than expo (parameter
  read or code layout). Hard coded against expo: +3.0% nodes/s (estimate from the share of moves was 4%).
- 2.5% more nodes: the remaining moves have a smaller move number in the LMR, so they are reduced less. Time to depth
  gains only 0.5%. Whether the extra nodes are worth anything only games can tell.
- Compare builds also against the parent build, not only by a parameter in one binary.

## Move generation without lists of pairs (spdg)

Branch `spdg` from `rel090` (2026-11-17), candidates 2, 4 and 3 below, one commit each, the engine unchanged after every
step: perf build `tests.fen -d 10` 12086912 nodes, 14 endgame positions `-d 14` 3445174 nodes (a local set with promotions
and en passant), perft on the 5 standard positions right.

1. **Moves in one step** (`pieceMoves`, `pieceMovesFilt`, `pawnTargetMoves` in `Moves/Core.hs`): the tag colour + piece
   once per piece type, each move `Move (tag .|. from<<6 .|. to)` directly from the bitboards, the next piece type as the
   tail (no `++`). In `genMoveNCapt`, `genMoveNCaptDirCheck` (the SEE filter now on the squares), `defendAt`, the king
   moves of `genMoveFCheck`, the pawn moves of `pawnBeatAt` / `pawnBlockAt`. Same order: from squares ascending, per from
   square the to squares ascending, pawns one step then two steps.
2. **`genMovePromo`**: first a test whether a pawn on the 7th rank has a free square in front, else `([], [])`.
3. **`genMoveCaptWL`**: the capture keys (`LMove`, the move is part of the key) sorted by insertion into an unboxed
   `STUArray` (`sortLMoves`), lists of 0 or 1 without the buffer, instead of `map f . Data.List.sort`. Same list.

Core before (rel090): the outer `concatMap`, `map` and `++` were already fused, but per piece the destination squares
were built as a list of boxed `I#`, every move element was a lazy thunk with `case c of` (the colour) inside, and the
pawn moves went through a list of `(from, to)` tuples. After: no `I#`, no tuples, the colour case is outside the loops
(one loop per colour); per move remain a cons cell, a `W16#` box and a thunk for the tail (the list is lazy). The
insertion sort compiles to a worker `$wplaceLMove` on the unboxed buffer.

Measured with `scripts/speed_bench.ps1` (perf builds, alternating, the first of a pair alternates). This PC, GHC 9.10.3:

| Step | Bytes per node | Allocation | Nodes/s, median of the pairs | Spread (min, max) |
|---|---|---|---|---|
| rel090 | 6516 | | | |
| 1 one step, against rel090 | 6231 | -4.4% | +3.0% (5 pairs) | +1.8%, +12.0% |
| 2 promo test, against 1 | 6165 | -1.1% | +0.75% (5 pairs) | -9.2%, +1.7% |
| 3 insertion sort, against 2 | 6113 | -0.8% | +3.2% (5 pairs) | +0.8%, +50.6% |
| **spdg (1-3) against rel090** | **6113** | **-6.2%** | **+5.5% (7 pairs)** | **+4.4%, +7.9%** |
| spdg against rel090 on MEMO | | | +4.5% (7 pairs) | +2.9%, +6.0% |

- The step runs fell partly into throttling changes (the extreme pairs: one build at 400k nodes/s, the other at 600k); only
  the total was measured in a quiet period (all 14 runs between 597k and 644k nodes/s). The steps are rough: by
  allocation and the total, step 3 is rather +1.5 to 2% than +3%.
- The total +5.5% is near the allocation saved (-6.2%) and more than the time shares of the changed functions would
  suggest: less allocation also means fewer cache misses (see "Nursery size").
- MEMO (Ryzen 7 8700F, the same two exes and `tests.fen`, 2026-11-17): +4.5% nodes/s (median of 7 pairs, +2.9% to
  +6.0%; ratios 1.049 1.057 1.060 1.045 1.029 1.032 1.031).
- For idea 2 of `SPEED-IDEAS.md` (generation into vectors): after step 1 a generated move still costs a cons, a `W16#`
  and a tail thunk (about 5 words, 40 bytes, against about 250 bytes before), then it is copied into the sort vector.
  Generating into the vector would save these and the copy, but the remaining gain is now smaller than estimated there.

## The new eval terms without the boxed piece result (j5spd)

After the merge of `mcj5c` (2026-12-12: the safe checks term and the 36 `j5` terms, the eval about 18% slower) a code
review (a feature session, no timing) found two exact changes, local branch `j5spd` on rel100 75214bb: `pieceSide`
adds its 15 counts to the running sum with the side's sign instead of returning them in a boxed record, its attack maps
strict (38421ce; the compiled worker allocates nothing); the pins by a table of the squares between two squares, one
lookup instead of two magic lookups per slider on a line through the king or queen (bfe2afd). The `TuneSGD -X` export is
byte-identical on 107,235 rows, perft right. Forks, threats, pawn structure and the safe checks already compile to
allocation-free code: their cost is work, no low-hanging fruit there (no pawn hash in the engine).

Perf builds, `tests.fen` depth 10 (mini, 2026-12-13): the same 8945795 nodes; allocation 57.10 GB -> 54.04 GB, 6383 ->
6041 bytes per node (-5.4%). Expectation for MEMO (`speed_bench.ps1`, 7 pairs, before the run): +3% +- 2% nodes/s
(`spdg`: -6.2% allocation gave +4.5% on MEMO; here part of the saved bytes are short-lived).
Result on MEMO (2026-12-13, 7 pairs, same 8945795 nodes): **-2.7% nodes/s** (median ratio 0.9732, min 0.9693, max
0.9828; all seven pairs slower; `rel100` 510k .. 518k, `j5spd` 501k .. 504k). Expectation +3% +- 2%: wrong, the other
sign. Less allocation (-5.4%) and still slower: the cost is elsewhere. Suspects, to be separated by a bench of 38421ce
alone: the 32 KB table of bfe2afd (as large as the L1 data cache, its lookups can miss and evict the attack tables), or
the larger code of `pieceSide` (the review saw its loops copied 8 times). `j5spd` not adopted as it is.
Separation (prepared 2026-12-13): `j5spd-a` (dd1dbfe = 38421ce alone + identity) as a third perf build, the same 8945795
nodes and the same allocation as `j5spd` (54.04 GB; the table allocates nothing). Two benches on MEMO, 7 pairs each:
`rel100` against `j5spd-a`, `j5spd-a` against `j5spd`. Expectation (before the run): the table carries the loss,
`j5spd-a` / `rel100` 1.00 .. 1.02, `j5spd` / `j5spd-a` 0.96 .. 0.98; if instead `j5spd-a` is the slower one, the larger
code of `pieceSide` costs more than the saved allocation.
Result of the separation (MEMO, 2026-12-13, 7 pairs each, same nodes): `j5spd-a` / `rel100` **0.980** (0.976 .. 0.987),
`j5spd` / `j5spd-a` **0.992** (0.988 .. 0.994); product 0.972, as the first bench (0.973). Expectation (the table
carries the loss) wrong: both commits cost speed, the unboxed `pieceSide` most (-2.0% at -5.4% allocation), the 32 KB
pin table -0.8%. Reading: for these eval terms less allocation did not mean more speed; GHC's boxed result was cheap
(short-lived, in the nursery) and the rewrite made the compiled code larger. Both rejected; `rel100` keeps its form.
Branches `j5spd`, `j5spd-a` stay local (cited here). Lesson for speed work on the eval: a change is judged by the
paired bench on MEMO, not by bytes per node.

## The code size of pieceSide (pcfold)

A second review (feature session, reading the code and the GHC Core, no timing, 2026-12-13) of how the eval groups its
terms: the attack maps per side and piece type are computed once per position (`posLazy`), the term functions take
their inputs unboxed; repeated work left in the eval is small (per-piece attacks of types with 2+ pieces looked up again
in `pieceSide`, king rays in `safeChecks` and the pin x-ray, a few masks, 3 rook walks per side in `evalRookPlc`). No
regrouping removes real work. The larger finding is code size: `$wpieceSide` compiles to about 13,100 machine
instructions (about 50 KB, more than the 32 KB L1 instruction cache), a quarter of `Eval.Core`, because GHC copies its
rook loop 17 times and its bishop loop about 16 times; `$wperPassedPawn` about 6,000 (body copied 36 times).
Local branch `pcfold` (2058a3b, identity f947f77, on rel100 75214bb): the per-piece folds of `pieceSide` as functions of
their own, the same lookups in the same order; `$wpieceSide` 13,100 -> 2,524 instructions, the module 49,641 -> 41,442,
4 more calls per eval. Export byte-identical (107,235 rows), perft right, no warnings.
Perf build, `tests.fen` depth 10 (mini): the same 8945795 nodes, 56.27 GB, 6290 bytes per node (-1.5%).
Expectation for MEMO (`speed_bench.ps1`, `rel100` against `pcfold`, 7 pairs, before the run): +1% nodes/s, range -1% ..
+3% (the `j5spd-a` result says code size costs about as much as it was thought to save there; the extra calls may eat the
gain). Next in line if it gains: the same for `perPassedPawn` (endgames), `evalRookPlc` by set operations.
Result on MEMO (2026-12-13, 7 pairs, both match slots free, same 8945795 nodes): **+1.0% nodes/s** (median ratio
1.0104, min 1.0069, max 1.0121; all seven pairs faster). Expectation +1% (-1 .. +3%): right. Smaller code, the same
work, 4 more calls: faster, the other side of `j5spd-a` (larger code, less allocation: -2.0%). For the eval the
size of the hot functions' machine code counts more than their allocation. `pcfold` a candidate for rel100 (exact:
same nodes, same export); next the same for `perPassedPawn`, then `evalRookPlc`. Merged into rel100 2026-12-13 (the
user; 0cd1463).

## perPassedPawn and evalRookPlc (ppfold), the cost of the pawn terms (pwcost)

Two further steps of the same review (feature session, 2026-12-13, from rel100 14cb845 = `pcfold` merged), each
exact: export byte-identical on 107,235 rows, perf 8945795 nodes, perft right, no warnings. Local branches.
`ppfold`: 72847a5 `perPassedPawn` without branches before its arithmetic (squareDistance, the colour selects, the rook
behind tests and the first guard by masks): `$wperPassedPawn` 6,035 -> 384 instructions (GHC had copied its body 36
times), `Eval.Core` 41,442 -> 35,791; 560af27 `evalRookPlc` by set operations instead of 6 rook loops: 887 -> 261
instructions (now inlined). Only 3 of the 50 `tests.fen` roots have passed pawns: the bench underweights
`perPassedPawn` against games (endgames).
`pwcost` (measurement only, never merged): the eval unchanged, but terms computed a second time by a NOINLINE copy
whose result enters a never-taken branch (seen in the Core and the asm): 1e4da60 the pawn-only terms (`pawnStruct`
with its candidate-passer loop, `isolDiff`, `backDiff`, `advPawns`; 687 instructions); 18bb6bf on top the pawn + king
parts of `kingPlace` (`kingPawnsBonus`, the shelter of `kingMaterBonus`, the 4 open-line counts; 493 instructions).
The slowdown is the cost of those terms (slightly too large: one call and the larger code), the most a pawn hash
(pawn-only, resp. pawn + king key) could save before its table lookup.
Benches on MEMO (`speed_bench.ps1`, 7 pairs each, perf builds; reference `rel100` = 14cb845, `SelfPlay-rel100bp`):
1. `rel100` against 72847a5 (`ppfoldap`); 2. 72847a5 against 560af27 (`ppfoldp`); 3. `rel100` against 1e4da60
(`pwcostap`); 4. 1e4da60 against 18bb6bf (`pwcostp`).
Expectation (before the runs): 1. +0.3% (-0.3 .. +1%); 2. +0.2% (-0.3 .. +0.5%); 3. -1.5% (-0.5 .. -3%); 4. -0.7%
(-0.2 .. -1.5%). Rule for the pawn hash (before the runs): ceiling (3 and 4 together) below 2%: not worth the plumbing
(the lookup in `doMove`, `doQSMove`, `doNullMove`, the result passed into the pure eval, a table per eval state);
4% and more: a feature session builds it; between: the user decides.
First run on MEMO (2026-12-13, 7 pairs each, same nodes): medians 1. 1.0044, 2. 0.9936, 3. 0.9622, 4. 0.9406, but the
pairs spread 5 .. 10% (1. 0.975 .. 1.048, 2. 0.947 .. 1.013, 3. 0.934 .. 1.027; earlier benches about 1%), in two
groups (pairs near 1.00 and pairs near 0.95): MEMO was disturbed, benches 1-3 are not readable, to be repeated. Bench 4
alone is one-sided (all seven pairs 0.914 .. 0.968): the pawn + king copy costs, more than expected (-0.7%); in part
allocation: `pwcostp` allocates 2.4% more (mini, +RTS -s: the second `kingPawnsBonus` builds lists), the others the
same bytes. No reading until the repeat.
Repeat (2026-12-13, nothing else running on MEMO): pair medians 1. 0.9883, 2. 0.9961, 3. 0.9680, 4. 0.9364, again
with single outliers. The run lines of both runs show the cause: single runs of either exe about 4-5% below that exe's
own top speed, scattered (no time window, no exe, not the first runs): MEMO now and then runs a whole 16 s run slower
(core placement or clock; the earlier benches had none). Pair ratios break on such a run; read per exe instead: the
mean of the top quarter of its runs over both runs (max gives the same within 0.1%):
1. `ppfold` 72847a5 (`perPassedPawn` 6,035 -> 384 instructions) against `rel100`: **+0.7%** (1.0071). Expectation
   +0.3% (-0.3 .. +1%): right.
2. 560af27 (`evalRookPlc` by set operations) against 72847a5: **-0.4%** (0.9963). Expectation +0.2% (-0.3 .. +0.5%):
   wrong, just outside, the other sign. It made the function small but inlined it into the 4 eval entry points
   (`normalEval` 3,015 -> 3,281 instructions): rejected.
3. The pawn-only terms a second time: **-3.4%** (0.9664). Expectation -1.5% (-0.5 .. -3%): wrong, more.
4. The pawn + king parts a second time on top: **-6.3%** (0.9366). Expectation -0.7% (-0.2 .. -1.5%): wrong, far more
   (2.4% more allocation: `kingPawnsBonus` builds lists, `++` and two maps per king and side).
Together 0.905: the pawn terms cost about 9.5% of the time (a little less: each copy adds a call and code). By the
rule above (4% and more) a pawn hash is worth building. Before it, the cheap exact step: `kingPawnsBonus` and the
shelter without lists (their cost is in part allocation, which a hash would only hide); then measure again what a hash
could still save. Method: with outlier runs on MEMO, judge a bench by the top quarter of each exe's runs, not by the
median of the pair ratios.
72847a5 merged into rel100 2026-12-13 (the user; ca6bfb1, perf 8945795 unchanged, perft right); 560af27 not.

## kingPawnsBonus and the pawn shelter without lists (kpfold)

The cheap step before a pawn hash (feature session, 2026-12-13), local branch `kpfold` from rel100 2f4aa31 (= ca6bfb1
in code), each commit exact (export byte-identical, perf 8945795 nodes, perft right, no warnings):
6b2e6ff `kingPawnsBonus` by 4 bitboard loops with the branchless distance of `ppfold` instead of lists, thunks and
closures (about 570 -> 375 instructions): 6290 -> 6139 bytes per node, exactly what the second copy of `pwcost` had
added (6290 -> 6441); 27431e8 the shelter (`kingMaterBonus`) computes only the king's own 4 corner distances (Black
mirrored onto White) instead of 8 through a closure, NOINLINE so that `kingPlace` keeps its size (301 -> 265
instructions; bytes unchanged: the shelter runs only against a queen). `Eval.Core` 35,791 -> 35,561.
Benches on MEMO (`kpbench.ps1`, 10 pairs each, read per exe by the top quarter of its runs): 1. `rel100` (2f4aa31,
`SelfPlay-rel100cp`) against 6b2e6ff (`kpfoldap`); 2. 6b2e6ff against 27431e8 (`kpfoldp`).
Expectation (before the runs): 1. +2% (+0.5 .. +4%: the pawn + king copy cost 6.3% and carried this allocation);
2. +0.2% (-0.3 .. +0.8%). After it: what a pawn hash can still save (the session's note: pawn-only terms up to 3.4%
minus a lookup of perhaps 0.3 .. 0.8%; pawn + king parts 1.5 .. 3% left, with a lower hit rate for a key with the king
squares).
Result on MEMO (2026-12-13, 10 pairs each, read per exe by the top quarter of its runs; the slow runs again in both
benches): 1. 6b2e6ff **+1.3%** (548,710 -> 556,050 nodes/s; pair median 1.0086). Expectation +2% (+0.5 .. +4%): right.
2. 27431e8 **+3.0%** (556,050 -> 572,717; pair median 1.0560, 9 of 10 pairs faster). Expectation +0.2% (-0.3 ..
+0.8%): wrong, far more. The shelter runs whenever the enemy has a queen, which is most of the middlegame roots of
`tests.fen`; its 8 corner distances through a heap closure with branches cost more than the allocation counter showed
(the closure was short-lived). Part of the gain may be code layout (GHC binaries move by 1-2% with unrelated changes),
but 9 of 10 pairs agree. Together `kpfold` +4.4% against rel100 2f4aa31, exact: a candidate for rel100.
Merged into rel100 2026-12-13 (the user; 5c2aa99, perf 8945795 unchanged, perft right).

## A pawn hash for the pawn-only terms (pawnh)

The user's request after `kpfold` (feature session, 2026-12-13), local branch `pawnh` 97730b4 (identity c9fe1b0) from
rel100 ee04859. Cached: `pawnStruct`, `isolDiff`, `backDiff`, `advPawns` as one mid/end pair from White's view (negated
for Black to move). Table `Hash/PawnTab.hs`: direct mapped, 2^13 entries of 32 bytes (256 KB), the entry holds both
pawn bitboards (full key: a hit is always exact), a fixed size apart from the UCI hash. One table per eval state
(`makeEvalState`: Barbarossa, SelfPlay and each of its two match players); `initEvalState` none (TuneSGD and the other
pure users compute as before). The probe is inside the lazy eval (NOINLINE `pawnGroup`, a memo of a pure function via
`runRW#`; `unsafeDupablePerformIO` boxed the result, +16 bytes per node): nodes never evaluated pay nothing. No locks:
one search thread per table (true for Barbarossa and SelfPlay; MMTO, not built, would share one across threads and
needs one per thread or none if it is revived). `passed` stays in `updatePos` (16 register operations, needed at
almost every node). Instructions: `Eval.Core` 35,561 -> 35,376, the 4 entry points about 270 smaller each (one call
instead of the inlined terms), `pawnGroup` 198 + 93, `pawnTerms` 1,157. Hit rate on `tests.fen` depth 10: 94.1% (2^11:
91.5%, 2^15: 95.4%), 0 wrong hits (temporary counter build). Checks: perf 8945795 nodes, 6139 bytes per node (= rel100),
export byte-identical, perft right, no warnings; a SelfPlay match with a different pawn weight per side played the
same games as rel100.
Bench on MEMO (`run_benches.ps1`, 10 pairs, read per exe by the top quarter): `rel100` ee04859 (`SelfPlay-rel100dp`)
against 97730b4 (`SelfPlay-pawnhp`). Expectation (before the run): +2% (+0.5 .. +3.5%): the pawn-only terms cost 3.4%
(pwcost, before kpfold), 94% of them saved, minus the probe (a call, the key mix, 2-3 loads in 256 KB).
Result on MEMO (2026-12-13, 10 pairs, log via the transfer share): the top speeds are equal (max 575,070 against
575,811 nodes/s); top quarter **-0.7%** (0.9932), exe medians +1.3%, pair median +2.5%; the estimators disagree within
+-1.5%, the runs of one exe spread by 8% (no order effect within the pairs). No gain measurable: expectation +2% (+0.5 ..
+3.5%) wrong, below its range by the top quarter. Reading: the 3.4% of `pwcost` was a ceiling with a call and code
growth in it; what the hash saves at 94% hits, the probe (a NOINLINE call, the key mix, the table loads) costs about
as much. For the complexity (a new module, a mutable table per eval state, one thread per table) not worth it as it is.
Repeat with 20 pairs (the user, 2026-12-13; the same exes). Rule before the run: the top quarter and the exe medians
both +1% or more: a candidate for rel100; otherwise rejected (the branch stays local). Expectation: +0.5% (-1 .. +1.5%).
Result (2026-12-13, 20 pairs, a quiet run: no slow runs, each exe within 1%): all 20 pairs faster (1.0036 .. 1.0185,
median 1.0085); per exe top quarter **+1.2%** (1.0118), medians **+1.0%** (1.0098, just below the rule's +1%), max +1.3%.
Expectation +0.5% (-1 .. +1.5%): right. The gain is real and about +1%; by the rule as written (both estimators +1% or
more) it misses by 0.02 points: the decision on the complexity is the user's. The first run's spread came from the
disturbed runs, not from the hash.
Merged into rel100 2026-12-13 (the user; adbdf2e, perf 8945795 unchanged, perft right).

## The eval forced only where needed (evalfrc)

A review of the search (2026-12-13, branch `evalfrc`): where is the lazy static eval forced, and could a cheaper
decision end the node first? Counted on the perf build (tests.fen, depth 10): the eval was forced at 97.4% of the node
entries; nodes ending without it are the TT cuts (PV, zero window, QS), the draws, illegal moves and QS mated in check.
The order before the first use (QS stand pat, reverse futility) was already right, with one exception: zero-window nodes
in check forced the eval for the futility flag, which in check is only asked for a prunable evasion; 280k of 391k such
nodes never have one. Commit ee48560 keeps the flag lazy in check and asks it last: 280k evals fewer (3.1% of the
nodes, forced now at 94.3%), the search the same (perf 8945795, perft right), allocation +0.2% (13 bytes per node, the
lazy flag). Not done: the futility flag of PV nodes (at most 0.4% of the evals) and a static eval in the TT (about
6.5% of the evals, the 16-byte entry has no free bits).
Bench on MEMO, 20 pairs against `pawnhp` (the code of rel100 at adbdf2e). Rule before the run: the top quarter and the
exe medians both +0.5% or more: a candidate for rel100 (exact, small change); otherwise rejected. Expectation: +0.7%
(+0.3 .. +1%).
Result (2026-12-14, 20 pairs, a quiet run after the end of a GPU training on MEMO): 18 of 20 pairs faster (pair
median 1.0044, 0.9861 .. 1.0323); per exe top quarter **+0.6%** (1.0062), medians **+0.5%** (1.0049), max +0.6%.
Expectation +0.7% (+0.3 .. +1%): right, at its lower half. By the rule as written the medians miss by 0.01 points; the
gain is real and about +0.5%, the change small (one file, a few lines): the decision is the user's.
Merged into rel100 2026-12-14 (the user; 2a18a06, perf 8945795 unchanged, perft right).

## Candidates, not tested

By expected gain. Except 5 and 6 without changing the search (same node counts), so no games are needed. 2, 3 and 4: done
on `spdg` (above), merged into `rel090` (SEARCH-TUNING S51); +5.5% here, +4.5% on MEMO.

1. Search state: counters and the small fields (`absdp`, `maxdp`, LMR counters) in a mutable unboxed array instead of
   a record copied at every change. Up to several percent of allocation per field group; the statistics alone gave 4.6%.
2. Quiet move generation without pairs and lists of pairs (`srcDests`), e.g. directly from the bitboards to moves.
3. `genMoveCaptWL`: a small insertion sort on an unboxed buffer instead of `Data.List.sort` on lists. It must keep the order
   of the moves (the sort key contains the move, so equal keys do not occur).
4. `genMovePromo`: 65 ns and 203 bytes in nearly every QS node, nearly always empty: a quick test of the pawns first.
5. `dirSort`: heap sort at depth up to 2 with about 30 moves, 6.2 KB per call. It must keep the order for equal history
   values to stay the same engine, otherwise the node counts change and games are needed.

6. Futility on: filter by `canPruneMove` before the sort. Built, see below. Checks and passers directly from the bitboards
   would also save most of the generation there, but that is much more work.

A realistic total is maybe 10-20% speed for considerable work. By the usual rule of thumb (not measured here) that is about
10-15 Elo.

## Exact speed of the j5 terms, second round (j5spd2)

Feature session 2026-12-19, local branch `j5spd2` from rel100 dc44a5b (engine = 1b5b926; identity 5cc7939), each step
exact (export byte-identical on 107,235 rows, perf 8978611, perft right, no warnings): d4ace66 the knight forks of all
knights at once from `myNAttacs` / `yoNAttacs` (`knightForks` gone); 7e3fba1 `threatSide` without branches or popcounts
(277 -> 140 instructions, NOINLINE); d99d6a6 `pieceSide` counts without branches and `-fno-liberate-case` for
`Eval.Core` (the module 35,245 -> 31,140 instructions, `pieceSide` 2,518 -> 1,554, `$wpawnStrSide` 942 -> 481). Costs by
the `pwcost` method (a group computed a second time) for the same bench. MEMO bench `j5spd2` (10 pairs each, top quarter
per exe), expectations before the run: 1. base / forks twice 0.975 (0.96 .. 0.99); 2. threats twice 0.98 (0.965 ..
0.995); 3. pieceTerms twice 0.93 (0.90 .. 0.96); 4. base -> d4ace66 +0.7% (-0.3 .. +1.5%); 5. d4ace66 -> 7e3fba1 +0.5% (0
.. +1.5%); 6. 7e3fba1 -> the flag alone +1% (0 .. +3%); 7. the flag -> d99d6a6 +0.7% (-0.5 .. +2%); 8. base -> d99d6a6
+3% (+1 .. +5%).
Result on MEMO (2026-12-19, 10 pairs each, nothing else running, same 8978611 nodes, pairs tight: spread under 1.5%
except 8.): 1. forks twice **0.981** (0.978 .. 0.984), expectation 0.975 right; 2. threats twice **0.981**, 0.98 right;
3. pieceTerms twice **0.931**, 0.93 right; 4. forks set-wise d4ace66 **+2.1%** (1.0177 .. 1.0247), expectation +0.7%
(-0.3 .. +1.5%) wrong, larger: the rewrite saves about the whole cost of the forks; 5. threats branchless 7e3fba1
**+0.0%** (0.995 .. 1.004), expectation +0.5% (0 .. +1.5%) at its low edge: no gain; 6. `-fno-liberate-case` alone
**-0.7%** (0.987 .. 0.996), expectation +1% wrong, the other sign: 11.7% less code, slower; 7. `pieceSide` branchless on
top of the flag **+1.4%**, expectation +0.7% right; 8. all, d99d6a6 against the base **+2.85%** (median 1.0285, 1.023 ..
1.043; top quarter 607,788 against 591,646 nodes/s, +2.7%), expectation +3% (+1 .. +5%) right. Not measured: the
`pieceSide` rewrite without the flag (the flag alone costs 0.7%). Log in `C:\Learn\Data\results\memo\j5spd2`.
Without the flag (c3e230f = d99d6a6 without `-fno-liberate-case`, exact): liberate-case copies the new loop again
(`$wpcFoldS` 663 -> 1,467, the module 31,179 -> 36,006). MEMO bench `j5spd2q` (10 pairs each), expectations before the
run: (a) d99d6a6 -> c3e230f +0.5% (-0.5 .. +1.5%); (b) base -> c3e230f +3.3% (+2 .. +4.5%).
Result on MEMO (2026-12-19, 10 pairs each, all pairs one-sided): (a) d99d6a6 -> c3e230f **+0.8%** (1.0083, 1.0007 ..
1.0176), expectation +0.5% (-0.5 .. +1.5%) right; (b) base -> c3e230f **+3.4%** (1.0342, 1.0305 .. 1.0423; top quarter
612,750 against 592,746 nodes/s), expectation +3.3% (+2 .. +4.5%) right; consistent with the first bench (2.85 + 0.8).
Reading: the copied loop costs less than the flag; the module-wide flag is dropped. Candidate for rel100: `j5spd2`
c3e230f (forks set-wise, threats and `pieceSide` without branches, no flag), exact, +3.4% nodes/s, adoptable on the bench.
Log in `C:\Learn\Data\results\memo\j5spd2`.

## The ring eval: one table entry per pawn, knight and king, and an eval cache (ringspd)

2026-12-22, local branch `ringspd` from `ringmc3` 8c49157 (identity 62406f6), both steps exact. Before: ring terms about
1,100 ns per call against 690 ns of the HCE terms (`TuneSGD --evalbench`, 8,001 positions), no cache of the static eval.
- 1f04757: the attacks of pawns, knights and kings do not depend on the other pieces, so the sum over their attacked
  squares plus the occupancy weight is one entry per (own king or enemy king, square) in `leapO` and `leapX` (96 KB each,
  built at start): 2 loads per piece instead of 2 per attacked square. These pieces have 44% of the attacked squares.
  Pawn hits on the king rings from the shifted pawn sets. Pass over the pieces 460 -> 237 ns, ring terms 1,100 -> 870 ns.
- c2b51f2: `Hash.EvalTab`, direct mapped, 2^18 entries of 16 bytes (4 MB) per engine, by Zobrist key; it holds the sum
  and the drawishness factor before the 50 moves scaling, which is applied after the lookup. Hit rate 27% (2^16 entries,
  tests.fen, depth 9; a temporary counter), a hit about 30 ns against 980 ns for the eval. The tuning export and the special evals do not
  use it.

Nodes/s on mini, perf builds, tests.fen, the same nodes, mean of alternating rounds:

| Version | 4 copies at once, depth 8, 3 rounds | 8 copies at once, depth 8, 2 rounds |
|---|---|---|
| base 62406f6 | 375k | 309k |
| tables 1f04757 | 419k (+11.8%) | 336k (+8.8%) |
| + cache 2^14 | 436k (+16.1%) | |
| + cache 2^16 | 446k (+18.8%) | 353k (+14.3%) |
| + cache 2^18, c2b51f2 | **451k (+20.2%)** | **358k (+16.0%)** |

Expected before: 3 .. 5% for the tables (wrong, too low: the eval's share of the time is larger than assumed). Not measured on MEMO yet.
Checks: perf nodes 8,636,140 (tests.fen, depth 10) and 8,238,346 (40 endgames with 50 moves counts up to 88, depth 12)
as before; `TuneSGD -X` on 217,316 positions byte identical; perft right on the 5 positions.
The cache does not depend on the ring eval: it could go into `rel100` with the HCE, too (a smaller gain, that eval is cheaper).

## New terms of the ring eval, the cost per part (ringx)

2026-12-22, local branch `ringx` from `ringspd` c2b51f2 (terms: TUNING-HISTORY 87). Method: the new weights set to 0, so
every version searches the same tree (2,538,145 nodes, tests.fen, depth 8) and only the computing time differs; parts added
one by one. mini got hot (the base fell from 451k to 330k nodes/s within hours), so timings one after the other were
useless: 2 copies of the base and 2 of the variant ran **at the same moment**, the ratio per round (single rounds +-2%).

| Parts (added up) | 98592a7, pins by attack lookups (5 rounds) | eb4139f, pins and discovered attacks by a table of the squares between (7 rounds) | be912a2, king lines only (7 rounds) |
|---|---|---|---|
| safe checks | -0.3% (median -1.1%) | -2.0% | -1.2% |
| + pins to the king, discovered check | | | -3.0%, final build -3.9% (median -3.6%) |
| + pins to the queen | -4.6% | | |
| + knight forks | -5.4% | -4.1% (checks + forks) | |
| + all lines to king, queens, rooks | | -7.8% | |
| + x-ray squares | -8.2% | -9.8% | -6.2% (with the king lines only) |

Expected: less than 8% after the rewrite; wrong: the table of the squares between is not cheaper than the lookups, only
fewer targets are. Checks of b720bb7: the parts equal Python on 132000 positions; whole eval against the model at most 1.04 cp
off (rounding); colour flip identical on 33566 positions; perft right on the 5 positions; perf nodes 8756647 (depth 10).
Timed since: `ringx` against `ringspd` +14.4 +- 8.7 (S109): the terms are worth their time; both are in the base `ringb2`,
merged into `rel100` 2026-12-23.

Speed for a match (2026-12-31, S156, S157): measure the match binaries (fast flavour, UCI), not only the deterministic perf build, which hid a loss of 2.6%; a new process for every search, the order of the binaries rotated (the speed
differs from process to process; script `fresh.py`). Code inlined into the large search functions can cost 1 to 3% there without doing more work: a probe with NOINLINE is cheap.
Pin every engine process to its own core (2027-01-01, S163; `cfgspeed.py` for match binaries, `perfcfg.py` for perf runs of several parameter sets inside one binary on the same tree): errors 3 to 5 times smaller; unpinned results of 1 .. 3% contradicted each other.
