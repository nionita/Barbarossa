# Threaded search: audit and design

Merged into `rel100` 2026-12-31 (657c837) as `smpf` (one thread without speed loss, S157, S158); best move rule decided (section 6), tables local to the thread not worth it (S161), the helpers search in skip patterns (S167, S170: +53.1 +- 24.5 with 4 threads; 4 threads against 1 +109.8 +- 19.5, S171); open: LMR level with several threads (register "Threaded search").

Status 2026-12-30: audit of `rel100` (9790f46), runtime measured; safe TT built on `smptt` (step 1, S151), option `Threads` on `smp` (step 2, S152), not merged. Wish of the user: the threads communicate only over the transposition table (TT).
Matches, SelfPlay and tuning stay with one thread; `Threads = 1` must search the same nodes as before.

## 1. What the runtime costs (measured)

Probe `smpp` baad9ad (local): the deterministic perf search n times in one process, each thread with its own tables and state, against n separate processes. 25 positions, depth 9,
Ryzen 7 7840HS (8 cores, 16 threads), 2 runs each. Every thread searched exactly the nodes of a single run.

| n | processes, kn/s | threads, kn/s | threads / processes | time in GC |
|---|---|---|---|---|
| 1 | | 562 | | 1.7% |
| 2 | 1063 | 1006 | 95% | 2.6% |
| 4 | 1837 | 1685 | 92% | 4.0% |
| 6 | 2534 | 2426 | 96% | 5.2% |
| 8 | 3019 | 2943 | 97% | 5.4% |
| 12 | 3334 | 3183 | 95% | 6.0% |
| 16 | 3096 | 3041 | 98% | 4.8% |

- The feared cost, every garbage collection stops all threads, is small: the live data is small, a pause takes about 0.03 ms. No reason for separate processes with a shared table.
- 8 processes give only 5.4 times one: clock and memory of this PC, not Haskell. Above 8 threads next to nothing.
- Settings at 4 and 8 threads (`-qg`, `-A1m`, `-A16m`, `-A64m`, `-qa`, `-I0`): none better than the default at both.
- `forkIO` threads can indeed share a core: they are scheduled on "capabilities". `forkOn i` fixes thread i to capability i, and with `-N n` every capability runs on its own OS thread, so
  n search threads run in parallel. Bound OS threads (`forkOS`) are as fast (+3% at 4, +0.4% at 8, within the noise). Take `forkOn`; `setNumCapabilities` at the option `Threads` (the engine starts with `-N1`).
- Not measured: a machine busy with other programs. A thread which the OS takes off its core delays the GC of all: keep threads x games within the cores.

## 2. State: who owns what

| State | Where | Now | Threaded |
|---|---|---|---|
| Position stack, `PVState` (statistics, LMR level), `NodeState` (killers, moves before) | `MyState`, search monad | immutable values | own by itself, nothing to do |
| Magics, zobrist, PST, eval weights, search parameters | constants, `EvalState` | immutable | shared |
| History, counter moves, continuation history (4 MB) | `hist`, mutable | one | **own per thread** (`newHist`); sorting reads it by `unsafeFreeze`, a second writer would be wrong |
| Eval cache (4 MB), pawn hash (256 KB) | `esEvalTab`, `esPawnTab`, mutable, inside `EvalState` | one | **own per thread**: entries of 2 and 4 words without protection; the copy of `EvalState` alone would share them silently (`addPawnTab` per thread) |
| Correction history (branch `corh`) | `esCorrTab` | one | own per thread at first; sharing it is a later idea |
| TT | `hash`, mutable | one | **shared**, needs the changes of section 3 |
| TT generation | in the `Cache` value, raised by `posNewSearch` | per `go` | raise once per `go`, then copy to the threads (raised per thread it would run apart) |
| `Changing` (token, working, best move so far, times) | `MVar` in `Context` | main, search, watchdog threads | only the main search thread writes it; helpers get a `Context` of their own without output (as the probe) |
| Info lines, currmove, log, data line | writer and logger channels | search thread | only the main thread; node counts: sum over the threads |

About 9 MB per thread, no concern.

## 3. The transposition table

Two problems with a second writer:

1. **The entry is found and read in two steps** (`retrieveEntry` gives the address, `readCache` reads it later). In between another thread can put another position there. Must become: read both words once,
   check, use these values.
2. **Torn entries**: 16 bytes are written as two words. Key and score are in the first, depth, type and move in the second, so a mix of two writes gives a wrong score with a right key.
   The hash move is checked (`legalMove`), score, type and depth are not.

Usual remedy: store the first word XOR the second; a mix then fails the key check. **With our layout this is not enough**: the bits of the first word that carry the score (and the unused ones) are not compared, and
these are the bits over the move and the low node bits of the second word. When two threads store the same position at the same time (the common case here), a wrong score passes. Simulated (200000 torn pairs of the
same position, accepted with a wrong score): without protection 99.8%, plain XOR 1.4% at 16 MB, 3.9% at 64 MB, 13% at 1 GB; with the second word multiplied by an odd constant before the XOR 0 of 200000.
So: first word XOR (second word * constant).

**Built** (`smptt` bc9b3cc, S151): same nodes with one thread; 8 threads on 32 positions in 4 cells, wrong entries returned: old table 1.5% of the hits, plain XOR 3 in 37 million, this form 0 in 47 million. Speed with one
thread -1.1% (95% -1.2 .. -0.3) against `r100h`, but code layout alone moved a build with the same engine code by 6.7%, so the cause is open.

### The entry of the root position (remark of the user)

`checkFailOrPVRoot` stores the best root move so far as **exact** (type 2) although later root moves can still be better. (The other PV nodes store "at least", type 1, a true statement for every thread.) It is read
during the search: 159 reads in 9.2M (`tests.fen` depth 10), 326 in 4.1M (game positions), 176 in 1.5M (endgames), every one a hit and exact; the root comes back over null moves and in the QS, where repetitions are not checked.
With one thread this is right in effect: the value read is the alpha of the running root search, "not better than what we have". Another thread can be at a move with a lower alpha, for it the value is a wrong exact score.
With several threads therefore: "at least" (type 1) while root moves are left, exact only when the root loop is finished and not aborted. With one thread as now, so that the nodes stay the same.

Races left and harmless: two threads replace the same slot, one entry is lost.

`resizeCache` frees the old table: only when no helper lives.

## 4. Start, stop, end of a search

- **One thread must not lose speed or strength** (user): with `Threads = 1` no helper, one capability, same nodes. If the safe TT costs measurable speed, the plain entries stay for one thread and the protected ones are used only with more.
  Judged once for the finished build: speed on MEMO, then SPRT [-5, 0] of `Threads = 1` against the frozen base (this PC is too noisy).
- One main search thread, as now: iterations, time management, info lines, bestmove. n - 1 helpers: the same iterations without time control (`NoAbort`), without output.
- After each finished iteration a helper leaves (depth, score, path) in its own variable. So it can be killed at any time, as `stop` does with the search today; no stop flag in the search needed.
- **The helpers must be ended at every end of a search**, before `bestmove`: `giveBestMove`, `endStopped` (stop, ponderhit answer, watchdog), the exception handler of `startSearchThread`, `quit`. Today each handles the one
  `compThread`; it becomes a list, ended in one common function.
- `go nodes` and SelfPlay's node budgets count one thread; they stay with one thread.
- `Search/Thread.hs` is the start of an old attempt (exports nothing, unused): workers polling every 10 ms, half of them starting at depth 2, all with the shared eval caches. To be replaced.

## 5. Making the threads search different trees

- Already different by itself: the history starts with small random values per thread, and the timing of the TT differs.
- Built as `epSmpAhd` = 1 (off): the odd helpers stay at least one draft ahead of the main thread (only starting deeper is made up within milliseconds). Time to depth against off: +13 +- 13% (2 threads), -1 +- 7% (4), +5 +- 9% (8): open.
- Start depth: half of the helpers start one iteration deeper (the user's proposal; Stockfish had tables of skipped depths, later removed, from memory). To be measured against "all the same".
- Measure: time to depth at 1, 2, 4, 8 threads on a set of positions, and the share of iterations a helper finishes first.

## 6. The best move at the end

**Decided** 2027-01-01 (S169): rule A, the main thread's move. Counted on 1500 game positions; B hardly ever differs, C is rather worse.

| Rule | For | Against |
|---|---|---|
| A. The main thread's move | simplest, fits the info lines and the time management | a deeper finished iteration of a helper is thrown away |
| B. The deepest finished iteration, the main thread's when equal | uses that work | the score of another depth decides alone |
| C. Vote: every thread votes for its move, weighted by depth and score (as Stockfish, from memory) | uses all threads | most complex, needs weights |

They can be compared without matches: log (depth, score, move) of every thread at the end of a search, apply all three rules to the same searches, and compare with the move of a much longer search. A first, then the winner of that
comparison if it is clearly better. With B and C the last info line must be the chosen thread's, so that the GUI shows the score of the move played.

## 7. Steps

1. Done (`smptt`): TT safe for several threads (section 3). Merged only with the rest.
2. Done (`smp` 683c3cf, S152): option `Threads` (default 1, up to 64), helpers, common end, the root entry; rule A. The last result of every helper is logged (level info) for step 5.
   The adaptive LMR with several threads: S153 (ramp restarts per iteration; own nodes to depth are the measure on mini, not time). Checks: `Threads = 1` same nodes; stop, ponderhit, quit, resize under load; no torn entries in a stress test.
3. Time to depth and nodes per second at 2, 4, 8 threads; start depths (section 5).
4. Matches `Threads = 2` and `4` against 1, concurrency so that threads x games fit the cores of the machine.
5. The best move rules (section 6), then sharing the correction history, if it is adopted.
