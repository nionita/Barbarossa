# Search ideas - the register (1.0.0 development)

What is open, what to try next, and one line per closed idea. The interpretation lives here and may change with more
evidence; the numbers and how they were obtained are in the log `SEARCH-TUNING.md` (S1, S2, ...; speed: `PROFILING.md`). Both
live on `rel100`. How to test and how to keep this file: skill `search-idea-test`.

Status: open (not tried), running, promising, adopted, parked, rejected in this form. "Parked" and "rejected" name the form
tested, not the idea. Elo from the candidate's side with 95% error bars. "Adopted" means in the best branch, nothing is merged
into the release collector (`rel100`) yet.

History: the full register of 0.9.0 (forms, evidence tables, predictions, interpretation history of every idea, as of
2026-11-30): `history/SEARCH-IDEAS-090.md`; "0.9.0: <block>" below names its block. Reopening an idea starts there. Older
branches (before 0.8.0, e.g. `lmrfix`, `hlmr`, `slmr`, `ttlmr`, `hiss`, `mpru`) hold earlier tries, not reviewed. The user's
experience: negative history and squared bonuses lost Elo each time.

## Now (2026-12-27)

- GUI games of the engine with singular extensions seen by the user (2026-12-30: "plays very nice"): the stop before new
  search work of 2026-12-26 is over.
- 1.0.0 development since 2026-11-30: `rel100` from `rel090` a8260ad (the released 0.9.0 code). Feature branches fork from
  `rel100` and merge back when adopted; `rel090` stays frozen.
- Engine on `rel100` = the weights of `ringb5` f957148 since 2026-12-26 (all ring weights and the PST refitted, S136, S137; before `ringb3` 7b54f15, the
  moving bonus 78 instead of 156, S121): the **ring eval** instead of the HCE terms (S114, +46.0 +- 12.3 against
  `r100f`; below, "Ring eval"), perf reference **9161607** nodes since 2027-01-01 (9158623 before `corh`; tests.fen, depth 10, deterministic perf build;
  8330789 before the singular extensions, also now with `epSngD=0`; 8394761 before `ringb5`, 8385174 before `mdist`, 8247663 with `ringb2`). Since 2026-12-25 also mate scores with the distance (`mdist`) and the wrong bishop draw with the
  decision tree of the special evals (`kbpk`), S133, and no QS delta cut against a known win (`qskw`, same nodes), S135;
  since 2026-12-26 the draw with rook pawns on one file against the lone king (`rookp`, same nodes), S138. The HCE
  terms are still in the source (`useRing` in `Eval/Core.hs`), but not evaluated: their weights in a config do nothing now.
  Since 2026-12-27 **singular extensions** (`sngl8`, +25.1 +- 13.5 at 60+1, S146, S147; parameters `epSng*`).
  The rest of the search, and the HCE as of `r100f`: the 0.9.0 search (LMR cap 15,
  floor 4, TT replacement fix, PV node type after a fail low, mate bound fixes, depth cap 40, pondering, hash 64 MB) + the UCI and time fixes `tmov`, `tlow`, `currm`, `bmrace` + RFP R
  (`rfptab`, merged 2026-12-08: margins 35, 75 at d1, d2; S89) + `qsdpromo` (no QS delta cut when the mover can promote,
  merged 2026-12-17, S97); eval: the HCE weights with the Stockfish move-choice shift (`mcysf`, merged 2026-12-11, finding
  75 c) + the safe checks term in its one-feature form (`chksm`) and the 36 move-choice terms `j5` (`mcj5c`, merged
  2026-12-12, finding 77 d; eval about 18% slower then). Exact speed work since (`PROFILING.md`): `pcfold` +1.0%, `ppfold`
  +0.7%, `kpfold` +4.4%, `pawnh` +1.0 .. +1.2% (2026-12-13), `evalfrc` +0.5% (2026-12-14), `pawnsw` +1.8% (2026-12-18),
  `j5spd2` +3.4% (2026-12-19: forks set-wise, threats and `pieceSide` without branches; GHC's liberate-case pass copies
  loops, a module-wide `-fno-liberate-case` alone cost 0.7% and was dropped). Perf reference with the HCE 8978611 nodes
  (8945795 before `qsdpromo`, 9248557 before `mcj5c`, 9859234 before `mcysf`, 10251160
  before R).
- **Plan to the 1.0.0 release** (user, 2027-01-01): (1) speed of `corhf` against `r100i` and `r100h` on MEMO (`speed_builds.ps1`, pinned); done: +0.8 +- 0.6%, merged (S165); (2) done: both decisions for several threads (S169, S170) and the frozen base with them, `r100j`; the user played that one in the GUI (2027-01-02: ok), never a build with the moving identity `rel100` (user, 2027-01-01); (3) done: 8 threads against 1 (S168), and 4 against 1 with `r100j` +109.8 +- 19.5 (S171);
  (4) the user has the strength measured first (gauntlet at 60+1, prepared 2027-01-02); then decide whether more goes into this release, and cut 1.0.0 later. No new frozen base without a good motive (2 Elo is none).
- Helper threads search drafts in skip patterns (`smps`, merged 2027-01-01, 6779f60, +53.1 +- 24.5 with 4 threads, S170); the main thread's move is played (S169).
- Since `r100h`: correction history C2 (`corh`, merged 2027-01-01, 4a9fa73, +7.7 +- 5.8 at 10+0.1, +12.7 +- 9.4 at 60+1, S155, S159; **perf reference 9161607**).
- Since `r100h`: UCI option `Threads` (`smpf`, merged 2026-12-31, 657c837; default 1, same nodes with one thread, S151 .. S158).
- Frozen bases: newest `r100j` (rel100 a7fb5b6, 2027-01-01, start form of the helper threads, faster C2); before `r100i` (rel100 cc5e7aa, 2027-01-01, threads and correction history C2); before `r100h` (rel100 9790f46, 2026-12-30, singular extensions); before `r100g` (rel100 1b3c0e8, 2026-12-26, the ring eval of `ringb5`); before `r100f` (rel100 1b5b926 = the
  HCE engine without `j5spd2`) (build table below).
- Strength: 0.9.0 is listed with 2769 +- 17 on CCRL Blitz (2026-12-25; our estimate was 2730, S77); for 1.0.0 the gauntlet `gaunt-r100j-tc60` is prepared (block "Gauntlet of 1.0.0"). The gain since 0.9.0 is not measured: the chain of adopted steps
  (R +6.1, `mcysf` +19.1 and `j5` +22.1 both early H1 stops, `chksm` +2.0, `qsdpromo` +2.2, about +13% nodes/s since `j5`)
  sums to about +60 at 10+0.1; with the early stops and self-play inflation the estimate is +35 .. +50 (2026-12-19), before the
  ring eval (+46.0 +- 12.3 more in self-play, S114).
  A direct match of a new base against `r90e` (10+0.1, 4000 games; 60+1, 1000 games) and a gauntlet at 60+1 before the
  release: proposed, the user: not now (2026-12-19).
- Direction (user, 2026-12-10): search work paused (several pruning and reduction forms that work in other engines lose
  here: `improving` S92 .. S94, king pressure S86, S88, S91); focus on the eval. Since 2026-12-16 the king and threat
  design `Eval/KING-THREAT-DESIGN.md` (families A .. D, yardsticks Y1 .. Y6; block "Eval"):
  - A, king defence (82): A2 passes Y2 small; `kdefa2` 10k +1.1 +- 5.0, not merged (by the S100 lesson too small for a
    timed test).
  - B, attacks with x-rays (83): 10k +20.6 +- 5.1, but -12.8% nodes/s: SPRT H0 -15.7 (S98), 60+1 +2.8 +- 14.0
    inconclusive (S99). Cheaper forms on the local branch `katkx` (x-rays from the targets as the pins, the zone x-rays
    dropped, refit BthinNZ -0.633 / -0.752): still about -9 .. -11% (mini); cost per part B1 4.5, x-rays 3.1, B2 1.4,
    shared 3.8 points; exact rewrites with fewer operations gained nothing, allocation is not the cause. No form under
    about 7% in sight: B as an eval term parked; its signal goes to D.
  - C, multiple threats (84): the full form needs SEE (cost about 15%); the cheap flag Ck-e (4 terms, only new weights
    fitted) 10k +7.8 +- 5.0, SPRT H0 -6.8 +- 7.7 (S100): rejected.
  - Per piece instead of per type (85): mobility of knights and rooks per piece -9.7 at 10k, the new terms alone +1.3
    (the refit of the old weights lost): closed.
  - D, the same signals in pruning: D2 (RFP) is covered by `epRFutT` (+100 when own pieces hang, since 0.9.0) and king
    pressure (closed S86, S88). D1 (no futility pruning of quiet moves that create a threat) and D3 (less LMR for them),
    never tested: local branch `thrmv` (census, `-p` parameters off by default). D3 at 10k: 1 ply -4.9, 2 plies -4.4
    (S101, 2026-12-20); D1 not played (its census: no signal for +18% nodes). Family D closed for the threat signal.
  - Lessons of the week (skill `eval-term-test`): for a costly term the speed is the first number (S98); a 10k gain under
    about +10 does not predict a timed gain (S100: `chksm` +6.6 gave +2.0, `cke` +7.8 gave -6.8); in move-choice fits
    free only the new term's weights (85); a costly term gets cheaper in two directions: less precise, or values kept in
    the position (2026-12-19).
- Ring eval, the main line of the eval work (user's direction since 2026-12-19; block "Ring eval",
  `Eval/RING-EVAL-DESIGN.md`, TUNING-HISTORY 86, 87): rings instead of the HCE terms; PST, specials and scale factors kept.
  Merged into `rel100` on 2026-12-23 (`ringb2`, the user's decision after S114); the branches before it stay local.
  - Current base: **`ringb5`** f957148 (2026-12-26, S136 +11.8 +- 7.8 against `ringb4`, S137) = `ringb4` 498027b (tamed passers, S124) with all ring
    weights and the PST refitted. `ringb3` 7b54f15 (2026-12-25) = `ringb2` with the moving bonus 78 (S121, +2.2 +- 4.2, an exception; perf
    nodes 8385174). `ringb2` 33fd9a1 (2026-12-23) = `ringspd` c2b51f2 (tables and an eval cache, exact, +16 .. +20% nodes/s
    on mini, not measured on MEMO; `PROFILING.md`) + the 7 new terms of `ringx` b720bb7 (safe checks, pins to the king,
    discovered checks) + the ring weights and PST of `ringmp3` a99e3ce + `ringScale` 64. Perf nodes 8247663 (tests.fen,
    depth 10). `ringb1` 4efe9c1 is the same with scale 55, not played.
  - Steps (10+0.1): Texel weights `ring` against `r100f` -86.2 +- 16.7 (S102); move-choice fit of all ring weights
    (Stockfish teacher) lam 0.3 +42.4 (S103), lam 1 +27.5 (S104, both early H1 stops), lam 3 +6.9 +- 7.0 undecided
    (S106): `ringmc3`, level with the HCE, **+1.2 +- 12.5** against `r100f` (S107). A ridge is neutral (S105), keep it in later
    fits. Then against the version before: PST refitted in the same fit **+9.7 +- 6.8** (S108, the PST stays free in later
    fits), the 7 terms **+14.4 +- 8.7** (S109), scale 64 against 55 **+5.9 +- 4.7** (S110), 47 against 55 -10.0 +- 9.0 (S111),
    74 against 64 -12.0 +- 9.7 (S115). Together: `ringb2` against `r100f` **+46.0 +- 12.3** (S114, 2000 games fixed),
    at 60+1 **+35.9 +- 16.2** (S116, 1000 games fixed).
  - Lesson of S108, S109: the held-out move choice ranked both right but promised less than they gave; a new ring term with
    a held-out gain under 1% is worth a match when it costs only a few % nodes/s.
  - The scale is closed: 64 stays (S115). The gain is confirmed at 60+1 (S116). Next (user, 2026-12-24): the search margins,
    which are tuned for the HCE (block "Search margins for the ring eval"; done 2026-12-25, S128). After them, proposed: a gauntlet of `ringb2` and
    `r100f` at 60+1 (how much of the gain remains against other engines).
  - Open, not decided by the user: lam above 3 (less promising after S106); `ringXs` were fitted on `ringmc3`,
    not refitted on `ringmp3`; x-ray squares, knight forks and pins to the queen were left out for their speed (87); the
    eval cache for the HCE. The user's ideas of 2026-12-22, not started: more directions or rings, and zones instead of
    single weights. Later: tiny hidden layers only for king safety, passers and low / high mobility. Declined for now
    (2026-12-19): the fits that add HCE term groups back.
- Running or prepared: lab `RUNS.md`; `sngl-d8-r100g-tc10` ended with H1, +42.0 +- 15.4 (S145), `sngl-d8-r100g-tc60` ended, +25.1 +- 13.5 (S146), `sngl8` merged (S147); `ringb4-ringb3-tc10` ended with H1, +0.6 +- 4.5 (S144); `ringb5-ringb4-tc10` ended with H1, +11.8 +- 7.8 (S136), merged (S137). Boxes m3a, m3b off since 2026-11-21 (lab `AVAILABILITY.md`,
  `RUNS.md`).
- Candidates for 1.0.0 (open): time management changes A, D, B; Syzygy; the trace
  probe for lost games; LMR mate escape and slow-down at mates and draws; speed (mutable search state; before the
  release); the strength measurement against 0.9.0 before the release.
- Hash by time control (user, 2026-11-19): 16 MB at 10+0.1, 64 MB at 60+1, 256 MB at 5m+1s.

## Methods

Readings rest on the method of their time; when a method falls, the readings resting on it are marked. Background: method
review of 2026-11-15 (`history/METHOD-REVIEW.md`) and 0.9.0: "Methods".

- SPRT bounds: an H0 stop of [0, 5] fixes the estimate by the number of games (about 2.5 - 38000 / games): "H0 near -7" says
  "not +5". For "harmless" put 0 at the upper bound ([-5, 0]). Predictions were too optimistic in all 11 cases S28-S40 (a tuned
  search starts near -5). Loser stops at fixed looks are safe, winner stops only by a rule fixed before the start.
- Time controls (user, 2026-11-16): targets 60+1 to 4m+1. Eval changes: 10+0.1 decides. Search changes: 10+0.1 screens, fixed
  matches at 60+1 decide (LOS >= 95% at the planned games, read once at the end; 1000 games show about 15 Elo, 2000 about 10).
  The screening held in sum (S46: +82.5 at 60+1 for about +80 of short SPRTs); exceptions are parameters that act with the size
  of the search (LMR cap, S37, S40). A setting that wins clearly at 60+1 and loses up to about 10 at 10+0.1 is kept. A middle
  step: 30+0.3. Online tournaments give diagnostics, not tuning evidence.
- Depth by budget (2026-12-05): SelfPlay at 10k nodes completes depth 6.6 on average (median 7, 90% of the searches 5 .. 8;
  20 games of rel100, Info log, 479 searches; the node margin of 50% starts a draft only when it is expected to fit). On MEMO
  (fastchess, last reported depth) 10+0.1 about 10.3 (9.8 in the opening, 10.9 at moves 41-60), 60+1 about 13.9 (12.8 ..
  14.7). With a branching factor near 2, 100k nodes are about 10+0.1. Pruning margins up to d6 (RFP, futility): at 10k the
  pruning zone is almost the whole tree and a node at d4 .. d6 is 1 .. 3 plies below the root, at 60+1 it is 8 .. 10 plies
  deep. So 10k screens margins at d1, d2 (near the horizon at every budget; the Elo per 1% nodes shrinks with depth, so a
  10k gain is an upper bound), but overstates the price of risk at d4 .. d6: a margin change there is judged at 10+0.1 or
  more (readings at 10k: S80 F2, S81 H, to be re-run).
  2026-12-06, S85: the direction was wrong for the risk at d3 .. d6: F2 (futility narrower from d3, -0.4 at 10k) lost
  -25.1 +- 13.3 at 10+0.1. A wrong cut deep in the tree costs more with depth: 10k understates the price of risk at d3
  and above. Margins at d3 and above are judged at 10+0.1 or more; narrower ones there are expected to lose.

| Method | For | Status | Ref |
|---|---|---|---|
| Move 4+ cuts at fixed LMR level 11, two position sets, against a placebo floor | ordering | current (floor +-0.03 openings, +-0.065 real) | S20, S21 |
| Cuts under the adaptive LMR | ordering | blurred | S20 |
| Late cuts | ordering | weak (placebo up to +-0.18) | S20 |
| Node totals at fixed depth | search quality | identity check only (placebo spread 3-5%) | S2, S18, S20 |
| Node minimum at fixed depth | pruning parameters | refuted | S10, S13 |
| Overlap of the top 1% roots | anomalies | useful | S13 |
| 10k-node games | large effects, pruning at d1, d2 | limited (completed depth 6.6, the pruning zone is the whole tree; not for margins at d4 .. d6; no speed price; a gain under about +10 does not predict a timed gain) | S3, S5, S8, S98, S100, Methods "Depth by budget" |
| Timed SPRT on MEMO, 10+0.1 | strength | screens search changes, decides eval changes | |
| Fixed matches at 60+1 (MEMO) or 192+3.2 (boxes) | strength, search | decides | S40, S46, S48 |
| GHC profiler | time shares | counts only (3x slower, misleads) | S16, `PROFILING.md` |
| Direct timers in the optimized build | time, allocation | current | `PROFILING.md` |

## Match builds and players

Rule (user, 2026-11-19; lab `MATCHES.md` "Players"): matches never use a moving branch. A player is a frozen build plus `-p`
settings as differences from its compiled values, named `<build>[-<short>]`; when a setting is adopted, the next frozen build has
it compiled in and the table records the equality by the perf node count (tests.fen depth 10, deterministic perf build).
Names `r<version><letters>`: `r100a`, `r100b`, ... for 1.0.0; the newest base is reused while only documents changed on
`rel100` since its commit (skill `match-runs`, "Frozen base").

| Build | From | Identity commit | Contains | Perf nodes |
|---|---|---|---|---|
| `r90e` | `rel090` 9271a47 | 565c94f | the 0.9.0 search: `epLmrMax` 15, `epLmrFlr` 4, `epTTRep` 2, `epPvsNt` 1, `maxSearchDepth` 40 | 10251160 |
| `r100a` | `rel100` 297dd83 | 50fcf56 | `r90e` + `tmov` (UCI parser for negative clocks, clock <= 0, `Move Overhead` 100, plan below 2 s); same search | 10251160 |
| `r100b` | `rel100` 9cf06a0 | d776e97 | `r100a` + `tlow` (low-clock regime 2 s .. 16 increments), `currm` (currmove after 1 s), `bmrace` (no lost bestmove on forced moves); same search and eval | 10251160 |
| `r100c` | `rel100` 325c6f6 | 10c84a8 | `r100b` + RFP R (`epRFut1` 35, `epRFut2` 75; = player `rfptab-lowdR` of S87, S89) | 9859234 |
| `r100d` | `rel100` cf63ee3 | 2ac9172 | `r100c` + the Stockfish move-choice shift (`mcysf`, 75), the safe checks and the 36 j5 terms (`mcj5c`, 77), the speed folds `pcfold`, `ppfold`, `kpfold`, the pawn hash `pawnh`, `evalfrc` (all exact); base of the `simp9` SPRT | 8945795 |
| `r100e` | `rel100` c32456e | 9fff9e8 | `r100d` + `qsdpromo` (no QS delta cut when the side to move can promote, S97); base of the `katkb` SPRT | 8978611 |
| `r100f` | `rel100` 1b5b926 | 70d731e | `r100e` + `pawnsw` (pawn attacks set-wise, exact, +1.8% nodes/s); same search and eval; base of the `cke` SPRT | 8978611 |
| `r100g` | `rel100` 1b3c0e8 | 81c2424 | `r100f` with the ring eval of `ringb5` instead of the HCE, mate distance scores (`mdist`), wrong bishop and rook pawn draws (`kbpk`, `rookp`), `qskw`; same pruning and LMR; base of the `sngl` SPRT | 8330789 |
| `r100h` | `rel100` 9790f46 | 269a573 | `r100g` + singular extensions (`sngl8`: D8, not in check, second move cut; = player `sngl-d8` of S145, S146); base of the `corh` SPRTs | 9158623 |
| `r100i` | `rel100` cc5e7aa | ce189cb | `r100h` + UCI option `Threads` (`smpf`, default 1) + correction history C2 (`epCorr` 2; same search as player `corh-c2` of S155, S159) | 9161607 |
| `r100j` | `rel100` a7fb5b6 | 44eae12 | `r100i` + the faster form of C2 (`corhf`, same nodes) + helper threads in skip patterns (`epSmpAhd` 9; with one thread the same search); the version for the user's GUI games | 9161607 |

Earlier bases `r080`, `r90a` ... `r90d` and the player comparisons of 0.9.0: 0.9.0: "Match builds and players".

## Open and parked

### Time management at long time controls (status: open)
At 4+1 half of the clock is gone by move 20 and the endgame is played on the increment (S41); the cause is the maximum time per
move (15-18% of the clock), and the score-drop paths (`exte`, `timeProlongation`/`reds`) send sinking games to it move after move.
Reviews: `TIME-MANAGEMENT-REVIEW.md` (change A: the extra time from the clock capped at 60 increments, identical at 60+1; change
B: the losing side), `TIME-SCORE-DROP-REVIEW.md` (change D: at most 5 increments over the target for a drop on a clock above
60 increments). Order: A, then D against A, then B. Test: asymmetric self-play at 60+1 (capped moves about zero), 4+1 fixed
games, 5+3; then a gauntlet at 4+1. User: many earlier attempts failed badly; the time management matters much. `r90e` in the
GUI (2026-11-21): much better at 60+1, good at 4m+2, maybe not aggressive enough there. Second lever: stop at a stable mate
score (6% of the time at 4+1). 0.9.0: "Time management at long time controls".

### `improving` (status: closed, all three forms H0: S92, S93, S94; branch kept, worktree removed 2026-12-11)
Not built; `staticScore` two plies back is on `stack`, so cheap. Also the condition for a new try of late move pruning.
2026-12-09, building (the user): branch `improving` (local, worktree `C:\Learn\Tune\improving`, from rel100 4ce15dc),
feature session. Flag: static score above the one two plies back (in check: not improving; two back in check: four back;
none: improving). Levers, default 0 = rel100 (perf nodes 9859234): `epImpRF` RFP margin lower when improving, `epImpNRF`
RFP margin higher when not, `epImpFut` futility margin higher when improving, `epImpLmr` plies less LMR when improving.
Then 10k screens on MEMO (configs for a normal SelfPlay build), prediction before.
2026-12-09, built (feature session; checked here by reading the diff): `improving` 7fe1bf9 identity, f69b39d feature.
Flag `isImproving` (`Moves/Internal/Base.hs`) over the plies from the root (`sply` in NodeState; positions before the
root carry stale static scores, so never looked at); computed once per node after the TT probe in `pvSearch` and
`pvZeroW`, only when a lever is on. Defaults: perf nodes 9859234 (= rel100), perft right, no warnings. Perf nodes at
depth 10: `epImpRF` 20 -6.7%; `epImpNRF` 20 +0.9%; both -7.1%; `epImpFut` 30 +4.9%; `epImpLmr` 1 +15.6%. Improving
share 60.5% of the nodes where it is computed (68% of those not in check).
No 10k screens: every lever acts at d3 .. d6 too (RFP and futility up to d6), and LMR changes grow with depth; by
Methods ("Depth by budget", S85) both are judged at 10+0.1 or more.
2026-12-09, prepared: SPRT `improving-rf20-r100c-tc10` on MEMO slot 2 (next to the `lmrkp` SPRT), [0, 5], 10+0.1, hash 16,
up to 10000 rounds, openings from 62981, `improving` fast (f69b39d) as `improving-rf20` with `-p epImpRF=20,epImpNRF=20`
against `r100c` (the RFP form: margin 20 lower when improving, 20 higher when not; at d1 15 / 55 against R's 35, at d2
55 / 95 against 75). Prediction: +2, H0 more likely (60 : 40). Reasons: -7.1% nodes (the node rule about +6 at this
depth); the narrower part lands where the static score rises, where a cut is safer, the wider part where it falls;
but the narrowing reaches d3 .. d6, where S85 showed risk costs more with depth, and R2 / R3 found no gain from
narrowing d1, d2 further (S84, S90). If H1: a fixed match at 60+1. If H0: the futility form (`epImpFut`) and the LMR
form (`epImpLmr` 1, +15.6% nodes: expensive, needs depth) as the next SPRTs, prediction before each.
Result (S92, 2026-12-09): -9.6 +- 8.9 in 2956 games, H0 (prediction +2, H0 more likely: right for the decision, too
high). The narrower RFP in improving nodes loses, as every narrowing beyond R did (S84, S85, S90). Open: the futility
form (`epImpFut`, prunes less when improving) and the LMR form (`epImpLmr` 1), prediction before each; at the user's
choice.
2026-12-10, prepared (the user): both forms in parallel on MEMO, each an SPRT [0, 5] at 10+0.1, hash 16, up to 10000
rounds, `improving` fast (f69b39d, on MEMO) against `r100c`; smoke on mini 16 games each, all terminations normal.
(1) `improving-fut30-r100c-tc10` (slot 1, openings from 72981), `-p epImpFut=30`: futility margin 30 wider in improving
nodes (fewer quiet moves pruned there), nodes +4.9%. Prediction: -1, H0 (75 : 25). The node rule gives about -4; the
narrower futility forms lost (S80, S83, S85), so the margins sit near the risk edge and a wider one in the nodes where
the static score rises may repair a little, but the improving nodes are the ones where futility prunes rarely anyway
(the static score is high, below alpha less often).
(2) `improving-lmr1-r100c-tc10` (slot 2, openings from 82981), `-p epImpLmr=1`: one ply less reduction in improving
nodes, nodes +15.6% at depth 10. Prediction: -3, H0 (80 : 20). Less reduction in 60% of the nodes is a broad LMR
change; the adaptive level (`moreLMR`) counts the re-searches and may push the level up in the other nodes; the LMR
start and level forms that reduced less lost (S33, S34; PV 1 -6.7). For: in Stockfish the improving term in LMR is a
standard gain, and LMR changes act more with depth (10+0.1 understates).
If either reaches H1: a fixed match at 60+1. If both H0: `improving` closed (branch kept; the flag stays a tool for a
later late move pruning try).
Result LMR form (S93, 2026-12-10): -19.4 +- 11.9 in 1648 games, H0 (prediction -3: right for the decision, far too
high). The futility form still runs (slot 1).
Result futility form (S94, 2026-12-10): -4.1 +- 6.5 in 5362 games, H0 (prediction -1: right for the decision, a bit high).
All three forms H0: `improving` closed; the branch `improving` stays (f69b39d, the flag for a later late move pruning try).

### Check extension without a limit (status: open; form D k=3 rejected in this form)
Every check is extended, no limit; in queen endings this made the explosions of high LMR levels (S42, S44). Form D (extend only
while `ply + d >= draft - k`, `chxd` 0250bfb) with k=3: -7.4 +- 5.6 at 10+0.1, H0 (S75): the extended checks far below the draft
find something. Review when the explosions come back, or for a softer form (k >= 4, only the backstop `epChkExP`, a limit only in
queen endings). Review `history/TIME-MATE-EXTENSION-REVIEW.md`. 0.9.0: "Check extension without a limit".

### Mistakes in lost games: tracing the refutation through the tree (status: open)
Learn from games lost against stronger engines: locate the turning move with a reference engine, classify (search again with one
pruning off at a time, 10 times the nodes; else an eval misjudgement), trace (the core: a probe in SelfPlay that walks a given
line through the real search behind a build flag and logs order index, reduction, pruning, scores at each ply), collect the
positions as a test set. Simple form in use: skill `game-analysis`. First look (2026-11-21, `r90e` against `chilo` 60+1): one
tactical miss at depth 12, one slow eval misjudgement. Next: the probe, then 3 or 4 lost games. 0.9.0: "Mistakes in lost games".
2026-11-30: release 0.9.0 in the 127th Amateur D14 (19 games picked by the user, `C:\Learn\Data\raw\games\amateur-d14-127`,
time control and ponder setting unknown): game 85 against Dumb 2.3, rook against bishop drawn for 20 moves (depth 30-40,
0.00 to +0.40), then 122. Rxd6+?? `0.20/1 1` (depth 1, 1 s) into a lost king and pawn ending. Replayed with the release exe
and the full move list: depth 1 scores Rxd6+ Kxd6 at +0.24, every real search (depth 12, 10 s, 60+1) plays Rd5 at about 0.00.
Not an eval or search error: the search stopped after its first iteration. Four games have such moves (depth 1-4, 1 s, after
a normal long search): 85 (122. Rxd6+), 140 (59. Kxh1), 38 (46...Ke7), 2 (37...Kh3?? into a mate, 38...Kxh2); in three the
move before shows a one-move PV in the GUI comment. Not found in the code yet (`searchTheTree`: no stop after draft 1 except
time or a stop command). Candidates: pondering (ponder miss: stop of the ponder search, then the new search), the time control
of the tournament (clock or moves to go), the state after a search that ended at the depth cap 40. Next: the tournament's time
control and ponder setting from the user; then replay the GUI sequence (ponder hit and miss, the clock) with a logging build.
2026-11-30 (cause found, user: web GUI, 12 min + 3 s, ponder off): the clock. Replays with the release exe, warm (the 15 s
move 121 first, same process), at move 122 with +3 s increment: 1500 to 200 ms left depth 13-22 (Rd5 or a king move, never
Rxd6+); 20 ms depth 8; 5 ms depth 3-7; `wtime` -50 or -500 depth 1 in 1 ms, Rxd6+ in half the runs (b2b3 otherwise). So the
GUI sent a clock at or below 0 at that move (a few ms at the depth 4 moves). `compTime` gives a negative clock a hard limit of
1 ms (`max 1 (min 300 (safeTime tim))`): only `tim == 0` is treated as "increment only". No GC effect seen. Open: why the
clock ran out (the PGN seconds do not fit 12+3 for either engine: both would end hundreds of seconds below 0, so the GUI's
clock or overhead is unknown); the reserve for the communication is a fixed 100 ms (`timeReserved`), no Move Overhead option.
Fix candidates (block "Time management at long time controls"): treat `tim <= 0` as increment only; a UCI option Move
Overhead (reserve per move, default 100 ms); below 2 s of clock plan from the clock instead of a fixed 300 ms.
2026-11-30 (feature session `tmov`, 598ec1f on identity a2b1f6d, from `rel100` 938d82a; correction of the cause above):
the UCI parser, not `compTime`. `parseWithInt` read digits only, so `go wtime -50 ...` gave an empty number and lost the rest
of the line (`btime`, `winc`, `binc`); after draft 1 the search thread died with `Prelude.read: no parse` and the draft 1
move went out (`info string searchTheTree terminated by exception`). Fixed: a sign in `go` values; `setoption` names of
several words (before, one word only: `Move Overhead` could not have been set); clock <= 0 = the increment minus the
overdraft (at least half of it), without increment 1 ms; UCI option `Move Overhead` (spin, default 100, 0-5000, replaces
`timeReserved`; default = old limits); below 2 s plan `min (clock/10 + inc/2) (safeTime clock / 2)` (1500 + 3 s: 700 / 1065 ms
instead of 300 / 585; 400 + 3 s: 150 / 240 instead of 300 / 300). Checks: no warnings, perf tests.fen d10 10251160 (search
unchanged), perft right; replay move 122 (+3 s): clock -500 and -50 depth 23-29 in about 0.65 s instead of depth 1 (checked
here too); 1500 depth 20-24 in about 0.35 s instead of 0.15 s. Not played. Merge into `rel100` on the user's request.
2026-11-30: merged into `rel100` on the user's request (identity reset to `rel100`, build without warnings, UCI `id name
Barbarossa 1.0.0 rel100`, option `Move Overhead` listed). Branch `tmov` kept, worktree removed.
2026-11-30 (game 212, Phoenix 9 - Barbarossa 0.9.0, 1-0 on time after 111...Qf6 in a drawn queen ending, same folder):
not the parser bug. No shallow move (depth >= 20 from move 9, 22-33 in the last 30 moves, 4-20 s each, last move 12 s at
depth 28). The 0.9.0 plan is `inc + clock / 50` near 0.00, so 10-12 s per move means the GUI sent a clock of a few hundred
seconds at moves 100-111. The PGN seconds again do not fit 12+3 (Barbarossa 1604 s, Phoenix 1380 s for 111 moves, budget
1053 s): the GUI's time control and what it sends are unknown. Barbarossa used 16% more than Phoenix. Open: the GUI's real
time control (moves to go?) and its clock at the flag; a Barbarossa log from such a game would show `go` lines.
2026-11-30 (organisers: 12 min + 8 s): the PGN seconds now fit roughly (integer seconds, about +-0.5 s per move, so +-50 s
over 100 moves). Barbarossa ends low in many of the 20 games (140, 176, 191, 212 near or below 0; the opponents mostly keep
100-500 s). Game 212: the clock falls from about 55 s (move 74) to about 10 s (move 87) and stays near 0, while Barbarossa
takes 10-15 s per move on +8 s in a drawn queen ending (scores -0.76 .. 0.00, the drop rule fires often). `compTime` at a
clock of a few increments: plan = inc + clock/50 (never below the increment, no reserve against the GUI's overhead), hard
limit = plan + (0.15 .. 0.5) x the rest: 15 s + 8: plan 8.3 s, limit 11.7 s; 30 s + 8: plan 8.6, limit 14.8. So each
stretched move costs 4-7 s of a clock of 2-4 increments; the overdraft at game 85 (negative `wtime`) comes from the same
drain. Fix candidates: on a clock below some increments, plan below the increment (e.g. 0.8 inc + clock/20) and cap the
hard limit (e.g. inc + clock/8); relation to change A (cap at 60 increments) and D (drops). Test: self-play at a
time control with a large increment (e.g. 12+8 scaled down: 1+0.67, or 2+1.3), time losses and the clock at the end.
2026-11-30 branch `tlow` (5b9cc33, local, from `rel100` a94d537): with an increment, no moves to go and a clock from 2 s
to below 8 increments, plan 0.8 inc + clock/20 (at most half the safe clock, never above the old plan) and hard limit
inc + clock/8 (never above the old); from 8 to 16 increments blended linearly into the old values, from 16 up bit for bit
unchanged (10+0.1 never enters it). Plan / limit at +8 s, old -> new: 15 s 8.30/11.65 -> 7.15/9.88, 30 s 8.60/14.82 ->
7.90/11.75, 60 s 9.20/20.04 -> 9.20/15.50, 120 s 10.40/30.48 -> 10.40/29.55. Perf 10251160 (checked again by the
integration session), perft correct, no warnings. Sanity games against `r100a`-fast, 100 each: 1+0.67 tlow 53.0%,
2+1.3 48.5%, no time losses either side; median clock at the end 5.8 against 2.8 s and 12.7 against 8.2 s, games below
1 s 1 against 8 (1+0.67). The scaled controls start at 1.5 increments (12+8 starts at 90), so they test the regime itself,
not the way into it. Open: in the 8-16 band decided positions (about a pawn and more, moves to go 2-15) still pass
inc + clock/8 through the blend. Status: awaiting merge (user). 2026-12-01: merged into `rel100`.
2026-12-01 MEMO data run `ug-qd-a` (`r100a` data build, `-d`, 20+0.2 against Qapla and Dumb at 10+0.1, hash 16,
two runs of concurrency 4 on MEMO): `r100a` 4 time losses in 2000 games (Dumb 1), overruns 103-112 ms. In all four the
think times add up to about 20 s + 0.2 s per move: the base is spent and Barbarossa lives on the increment; three of
the four in decided positions (-1.6 and worse, mated), where `estimateMovesToGo` gives few moves to go and the plan takes
large parts of the clock. Probe on mini (idle, the same exe with and without `-d`, positions of these games, `go` with a
clock of 60-300 ms + 200): the answer always within the clock (at 60 ms at most 41 ms). So the overrun needs the load
on MEMO (a stall of 100-200 ms); not reproduced without load. Candidates: a larger `Move Overhead` for loaded runs;
keep a reserve of a few increments also in decided positions (the moves to go estimate, change A).
2026-12-01 the repetition rule (user: it may hurt in time trouble, apply it only with more time left): with
`countRepetitions` >= 2 (duplicates among the last 6 positions) `compTime` takes 3 moves to go: plan inc + clock/3, hard
limit up to 55-60% of the clock, at every clock from 2 s up (below 2 s and in the `tlow` regime it has no effect).
Python copy of `compTime` (rel100 e1e8566), plan / limit normal against repetition: 12+8 at 720 s 22/135 against
248/406 s, at 130 s 11/32 against 51/81; 60+1 at 20 s 1.4/4.7 against 7.7/12.2; 10+0.1 at 5 s 0.20/0.99 against
1.77/2.87. `ug-qd-a` (`r100a` 20+0.2, PGN): the rule fired in 373 of 2000 games, 652 moves, think 0.69 s against 0.44
(median 0.49 against 0.30), the largest 1.22 s of a 2.43 s clock (round 25, lost); most at score 0.00. Not involved
in its 4 time losses (no repetition in those games). Proposal: only from 16 increments up (without increment from some
seconds), a moderate extension (e.g. twice the normal plan, hard limit not above the normal one), only when ahead
(the aim is to avoid a draw when better). Test like `tlow`: perf unchanged, the table before and after, self-play at
1+0.67 and 10+0.1 (time losses, clock at the end). Status: open, for later (user: register only).
2026-12-01 branch `currm` (6249650, local, from `rel100` 40d11fc; user: the `info currmove` lines from draft 8 come
within milliseconds, overhead in time trouble): currmove only after 1 s of search (`currMoveAfterMs` 1000 in
`Uci/UciGlue.hs`, an absolute ms threshold per iteration in `PVStRO` `cmfrom`, one time read per root move; 0 in
SelfPlay and tuning: no currmove there, no time read), `depthForCM` gone. Perf 10251160 (checked again by the
integration session), perft correct, no warnings. UCI: `go movetime 300` 37 lines, no currmove (r100a: 149, 112
currmove, the first after 48 ms); at a 5 s + 0.1 clock 37 lines (r100a 183); `movetime 3000` first currmove at 1190 ms.
At 10 s + 0.1 clocks, 5 positions: 190 lines against 797. nps at `movetime 2000` +1.5 .. 1.8% (normal builds, not
deterministic: a hint). 100 games at 10+0.1 against `r100a`-fast (normal build against fast): 45.5%, no time losses.
Status: awaiting merge (user). 2026-12-01: merged into `rel100`.
2026-12-01 time losses on forced moves: a race in `startWorking` (`Main/Barbarossa.hs`). MEMO data run `sp-odds-a`
(`r100a` data build, `-d`, 10+0.1 against itself at 20+0.2, 5000 games, hash 16, next to `ug-mbgp-a`): timeouts `r100a`
45, `r100a-t2` 6, overruns 89-123 ms. 49 of the 51 on a forced move (exactly one legal move; `ug-qd-a`: 4 of the 5
Barbarossa ones, this supersedes its reading "a stall under load"), 40 of the 45 mated soon (M2-M6), clocks up to 12 s
left. Otherwise forced moves take at most 11-14 ms (20379 of `r100a`). The join (`uci_data.py`) finds exactly 45 and 6
data lines without a played move: the data line was written, `bestmove` never sent. Cause: with one legal move the
search stops at draft 4 within milliseconds; when the search thread reaches `finishSearch` (working = False) before the
main thread's `attachSearchThread`, the attach fails and `startWorking` kills the search thread, which is then between
the data line (`-d`, file write and flush) and `answer` in `reportBestMove`: no `bestmove`, fastchess forfeits after its
margin. Reproduced on mini: 20 engines in parallel, 60000 `go` on these positions, 3 without `bestmove` (idle, 10000:
0). Without `-d` the window is shorter but there (the kill can also hit before the answer). Fix: the search thread must
not be killed after it finished itself, e.g. it waits for its attachment (an MVar) before it searches, the kill stays
for a stop that came before the attach. Status: open, a fix branch next (user's decision).
2026-12-01 branch `bmrace` (e8e4937, local, from `rel100` 2f563ae): the search thread waits at a gate (an MVar) until
the main thread attached it, then opens it; a failed attach kills only a thread still at the gate (stop, quit and go
are interpreted by the main thread, so none comes in between). Every other kill (stop, quit, ponderhit, ponder watch)
follows its own take-out of work (working True -> False), which a search that finished itself has done already:
exactly one bestmove per go. Perf 10251160 (checked again by the integration session), perft correct, no warnings.
Race probe (20 engines in parallel on mini, `go` on the 45 forced positions, `-d`): `r100a` 9 without bestmove in
360000, `bmrace` 0 in 720000. UCI by hand: one bestmove each for movetime, clock, stop at once and after 50 ms, ponder
with ponderhit and stop, forced positions, `go depth 1`. No games played. Status: awaiting merge (user). 2026-12-01: merged into `rel100`.
2026-12-01 MEMO `ug-mbgp-a` (`r100a`, without the fix, against 4 engines at 10+0.1, 4000 games): 11 `r100a` time
losses, 9 on a forced move (the race again), 2 not forced (27 and 5 legal moves, overruns 112 / 105 ms; `sp-odds-a` had
2 such in 51): watch the `r100b` runs (`sp-odds-b`, `ug-cjec-a`) for time losses that are not forced.
2026-12-02 MEMO `ug-cjec-a` (`r100b`, with the fix, 4000 games at 10+0.1 against 4 engines): 1 time loss, not
forced: game 1276 against CT800 1.46, 37 legal moves, about 1.7 s left (11.4 s used in 31 moves), the last search
used all of it plus 121 ms. No forced-move loss any more (the race is fixed in games). Open: a rare overrun in
normal positions near the low clock (3 in about 8000 games of `r100a` / `r100b`, overruns 105-121 ms), no log to
see whether the search ignored its hard limit or stalled; reproduce only if it grows.
2026-12-02 MEMO `sp-odds-b` (`r100b` against `r100b-t2`, 5000 games at 10+0.1 / 20+0.2): no time loss at all
(`sp-odds-a` with `r100a`: 51), also no overrun in a normal position.

### Score grain 1 cp (`grain1`; status: closed, H0: S96; branch kept)
2026-12-15 (the user: no rounding of the eval score, a second match next to `simp9`). Now the static eval is rounded to
4 cp (`granCoarse` in `Eval/Core.hs`) and the search moves by the same grain (`scoreGrain` in `Search/Core.hs`): the
zero windows (a, a + 4) and (b - 4, b), the QS window test, and the null move margins, counted in grain units (trigger
-15, margin 1, improved margin 2, i.e. -60, 4 and 8 cp). Form: eval and search grain 1; the null move margins keep
their values in cp (-60, 4, 8 as plain cp constants), so only the grain changes; everything else is already in cp
(futility, RFP, delta margins, `nearmate` above `evalMax` 19744, which needs no multiple of the grain). Base: frozen
`r100d` (the same rel100 code). Expectation (before the build): the eval loses no information (finding 50: the coarse
weights cost little, but this is the final score); the search has fewer ties at a bound, fewer TT bound hits, more
re-searches: perf nodes +3 .. +10% at depth 10, about -2 .. -5 Elo of speed against +0 .. +5 of precision; net 0 +- 5.
Rule: SPRT [0, 5] at 10+0.1 on MEMO against `r100d`: H1 adopted (later at 60+1 by the protocol for search changes),
H0 rejected (the grain stays 4; a grain 2 only if the run ends near 0 with a positive trend).
Build (branch `grain1`, cc9e77c on rel100 cf63ee3): the null move window must stay one grain wide (fail hard: its
result reaches `nmb` only when `nmb - nma` is the window), so `nulMargin` stays 1 grain; trigger -60 and improved margin 8
in cp. Perf nodes 9439687 (+5.5% against 8945795: in the expected +3 .. +10%), perft right, no warnings, smoke clean.
Prediction (before the SPRT `grain1-r100d-tc10`, [0, 5], 10+0.1, hash 16, MEMO): +1 Elo, H0 with about 65%.
Result: H0 after 4852 games, -5.1 +- 7.0 (S96): the grain stays 4.

### QS delta cut at a possible promotion (`qsdpromo`; status: merged 2026-12-17)
2026-12-16, from the move-choice review (QS leaves with an unpromoted free pawn on the 7th): the delta cut of the QS
(`qsDelta`) cut before move generation when the mover is more than a bishop behind alpha and no enemy queen is
attacked, also when the mover can promote (the TODO there). Form P1 (branch `qsdpromo`, a326907 on rel100 c86d6be,
`epQsdPro` = 1 by default, 0 = the old rule): no cut in the middle branch (deficit bishop .. queen) when the mover has
a pawn on its 7th with the square ahead free or a pawn capture onto the 8th; deficits over a queen still cut.
Checks: perft right; perf nodes 8978611 (+0.37% against 8945795; with `epQsdPro = 0` 8945795); census at depth 10:
1809 of 357067 old cuts blocked (0.51%); speed per node about +0.1% (noise).
Prediction (before the 10k match): +1 +- 8.5, not measurable; rule: below -10 rejected in this form, otherwise a
non-regression SPRT [-5, 0] at 10+0.1 against the parent. Result at 10k nodes (mini, normal flavour, vs `epQsdPro = 0`,
2 x 2000 games, openings 0-1999): +0.7 +- 12.7 and +0.0 +- 12.6, together +0.3 +- 9: as predicted.
Prediction (before the SPRT `qsdpromo-r100d-tc10`, [-5, 0], 10+0.1, hash 16, MEMO; `r100d` is the same engine with
the old rule): +0.5 Elo, H1 with about 85%. Rule: H1 adopted (merge into rel100, compiled default 1; a bug fix, no 60+1
run); H0 look at the cost (extra QS nodes in promotion endings) before another form.
Before the merge (the user, 2026-12-17, after the SPRT): the rare case must cost more than one decision only when it
occurs: `canPromote` first, `epQsdPro` removed (no state read on the delta cut's middle branch), one colour split in
`canPromote`; checks: perf nodes 8978611 unchanged, paired speed.
Result (2026-12-17, S97): SPRT H1 after 7256 games, +2.2 +- 5.5; prediction right. Cheaper form committed (787c3c9: `canPromote`
first, one colour split, `epQsdPro` removed; perf nodes 8978611, MEMO bench +0.14% nodes/s against a326907). Merged into rel100 2026-12-17 (0af9199, perf 8978611).
Review when: the delta margins change, or the QS gets quiet checks or pushes to the 7th.

### Syzygy tablebase probes (status: open)
Design `Search/TB-SYZYGY.md`: WDL in the tree, DTZ at the root; Fathom (C, MIT) by FFI (2-4 days); off without `SyzygyPath`.
A match needs the tables on every match machine.

### Gauntlet of 1.0.0 at 60+1 against other engines (status: prepared)
Now (2027-01-02, the user: prepare it): the strength measurement before the release, as for 0.9.0 (S77), with the frozen base `r100j` 44eae12 and one thread.
**CCRL has 0.9.0 now: 2769 +- 17** (Blitz list of 2026-12-25, 990 games); our estimate in S77 was 2730 (Fatalii counted as 2700, it is listed with 2758).
Pool, CCRL Blitz of 2026-12-25: from S77 GreKo 2021.12 (2759), Javelin 3.0.0 (2773), CT800 1.46 (2707), Fatalii 0.10.1 (2758 +- 34); new and stronger Cadence 0.6.0 (2817), byte-knight 4.0.0 (2862), GreKo 2026.11 (2896), MagicTree 3.5 (2923); mean 2812.
Not again: Donna (82 time losses), Supernova (plays on past a threefold repetition), Zevra 2.5 (2645, too weak now). All engines one thread (checked with uci; Fatalii 2026-11-22).
Run `gaunt-r100j-tc60`, MEMO, whole machine: 60+1, 64 MB, 100 rounds = 200 games per opponent, 1600 games, concurrency 8, adjudication as in S77, openings 21881-21980: the same as in S77, so the four common opponents compare `r100j` with `r90e` on the same openings.
With the CCRL values of today the four common opponents put `r90e` of S77 at about 2761, close to its own 2769: the scale holds.
Prediction (2027-01-02, before any game at this setting on MEMO): 51% to 63%, most likely 57%, i.e. about +50 to the pool, 2865 on the CCRL scale, about +95 over 0.9.0 (0.8 of the self-play steps at 60+1, about +120). The four common opponents together about 65% (`r90e`: 51.7%), the four new ones about 49%.
Below 51%: the self-play gains (ring eval, singular extensions, correction history) reach other engines only in part.

### Threaded search (status: UCI option `Threads` built, one thread passed as `smpf` and merged into `rel100`, 2026-12-31; design in `THREADED-SEARCH.md`)
First games (expectation written before): `smp` 683c3cf, 3+0.03, hash 64, 100 games each on mini, concurrency 2: 4 threads against 1 thread +60 Elo with the adaptive LMR, +80 with `epLmrFix=11` on the 4 threads side
(the fixed level reaches a depth 1.4 times sooner with 4 threads, the adaptive one not at all). About +-55 each: only whether threads help clearly.
**Result** (S152): +66.8 +- 51.2 and +111.4 +- 53.7: threads help clearly; the difference of the two forms (45 +- 74) is open, and the second one contains the effect of the fixed level itself.
**LMR level traced** (S153): the level is lower with threads mainly because its ramp restarts every iteration and gets fewer own nodes, not because reductions are refuted more often; a shorter ramp gains little. 4 threads need x1.56 fewer own nodes to a depth;
this PC loses that gain by slower cores under load. Open: fixed against adaptive level with threads on both sides, on MEMO.
**Prepared for MEMO** (2026-12-30, predictions before the start), `smp` 683c3cf:
- `smp-r100h-tc10`: one thread (option not set) against `r100h`, 10+0.1, hash 16, SPRT [-5, 0], concurrency 4. Same nodes, so only the speed counts (-3% on mini, not separated from code layout). Prediction -2 +- 4, H1 more likely than not. H1: the thread support may go into `rel100` (user);
  H0: find the speed loss first (safe TT, S151).
- `smp-t4lv11-smp-t4-tc10`: `epLmrFix=11` against the adaptive level, 4 threads on both sides, 10+0.1, hash 64 (four times the nodes of the 16 MB runs), SPRT [0, 10], concurrency 2 on the whole machine (8 threads). Prediction +4 +- 12: the fixed level lost -8.6 with one thread (`lmfx`),
  and with 4 threads it saves x1.86 instead of x1.56 own nodes (S153). H1: a level rule for several threads, checked again at 60+1, where the adaptive level reaches its cap sooner in relation. H0: the adaptive level stays for all threads.
Threads in one process reach 92 .. 98% of the speed of separate processes (probe `smpp` baad9ad), so the Haskell runtime is no obstacle. Must change: TT entries (read once,
mixed XOR), own history and eval tables per thread, one common end of the search. The root's TT entry must not be "exact" before the end (user). Open: the best move rule. Older note:
After the lower fruits (user). Per-thread state arrays would fit.
**Speed of one thread** (2026-12-31, S156; interim of `smp-r100h-tc10` -10.3 +- 7.6 at 3998 games, near H0): the match binary is 2.6 +- 0.4% slower than `r100h`: safe TT 1.9%, abort check with the helpers' case 0.7% (a probe repairs the second).
Next: the abort check into `smp`, a cheaper TT read and write, measured with `fresh.py` on match binaries; then a new non-regression match. `smp` as it is does not get merged after an H0.
**Repaired** (2026-12-31, S157): `smpf` a89d252, one thread +0.6 +- 0.4% against `r100h` on mini. Next: `smpf-r100h-tc10` on MEMO, 10+0.1, hash 16, SPRT [-5, 0].
Expected (before the run): 0 +- 4, H1 more likely (75 : 25); a true 0 passes [-5, 0] nearly always, a true -3 in about half of the cases or less.
Started 2026-12-31; `smp-r100h-tc10` was stopped by hand without a decision (last interim -10.3 +- 7.6 at 3998 games, LLR -2.64), `smp` is replaced by `smpf`.
If `smpf` loses clearly too, speed was not the cause and something in the play with one thread differs: then compare depth and time per move in the games.
**Result** (2026-12-31, S158, `smpf-r100h-tc10`): H1 after 1814 games, +15.9 +- 10.9. One thread does not lose; the value itself is mostly chance (same tree, +0.6% speed), not a gain to count on.
**Merged** into `rel100` (657c837, 2026-12-31, the user), default 1 thread: perf nodes 9158623 unchanged, perft right, UCI stress 411 searches with 1 to 8 threads without a fault.
**Plan for MEMO** (2027-01-01, agreed with the user; 60+1 with 4 threads would need about 60 h for 2000 games, so thread changes are decided at 10+0.1 and only effects of about 10 Elo or more are played for). All with `smpf` a89d252 on both sides, hash 64, openings random order:
1. `smpf-t2-smpf-t1-tc10`: 2 threads against 1, 1000 games fixed, concurrency 2, next to `corh-c2-r100h-tc60` (4 + 4 threads). Expected (before the run): +30 +- 20; the user expects about 0. Clearly above 0: 2 threads are of use; near 0: look for the cause (speed per thread, tables) before the LMR match.
2. Nodes/s with 1, 2, 4, 8 threads against as many separate processes, machine otherwise idle: decides whether tables local to the thread are worth building.
3. `smpf-t4-smpf-t1-tc10`: 4 threads against 1, 500 games fixed, concurrency 2. Expected: +80 +- 30.
   Changed before the run (2027-01-01, after step 1): +150 +- 30.
4. `smpf-t4lv11-smpf-t4-tc10`: replaces `smp-t4lv11-smp-t4-tc10` (same conditions, bounds and prediction), when 1 and 3 show that threads gain.
Step 1 runs while the other slot plays, steps 2 .. 4 need the whole machine. The result of 10+0.1 need not hold in long games (the LMR ramp depends on the time control).
**Result of step 1** (2027-01-01, S160): +92.8 +- 15.3, far more than expected by both of us: 2 threads are of great use. Time to depth on mini misled.
**Result of step 2** (2027-01-01, S161): threads in one process reach 0.96 .. 0.98 of separate processes: tables local to the thread are not worth building now. Step 3 (4 threads against 1) started 2027-01-01.
   **Result** (2027-01-01, S164): +73.3 +- 19.7, no better than 2 threads (+92.8 +- 15.3). Cause (S166): mainly repeated work of the helpers (4 threads save only 16% more nodes than 2), and the lower speed per thread takes most of that back. Step 4 waits.
   First decision, how every thread starts (S167): spread helpers need 6 .. 8% (2 threads), 10 .. 14% (4) and 11 .. 26% (8) fewer nodes per thread; form 9 (skip patterns) is best with 8 threads and never worse. It replaces the planned match with `epSmpAhd=1`.
   Match: `smps-t4s9-smps-t4-tc10`, `smps` c23452f with `epSmpAhd=9` against 0, 4 threads on both sides, 10+0.1, hash 64, SPRT [0, 10], concurrency 2, whole machine. Expected (before the run): +15 +- 12. H1: form 9 for several threads (one thread unchanged); H0: nodes to depth is no guide for threads either. Started 2027-01-01.
   **Result** (2027-01-01, S170): H1 after 356 games, +53.1 +- 24.5. **Form 9 merged** into `rel100` (6779f60, the user) as the compiled value.
   Next: 4 threads against 1 with `r100j` (`r100j-t4-r100j-t1-tc10`, as step 3, 500 games). Expected (before the run): +115 +- 30 (+73 with the old form and a part of the +53).
   **Result** (2027-01-02, S171): +109.8 +- 19.5, as expected; the gain of the new start form holds against one thread. Both decisions for several threads are done.
   Second decision, the final move (S169, 2027-01-01): **the main thread's move stays** (rule A). The deepest thread's move differs in only 1 .. 2% of the positions, a vote in 9 .. 13% and is then rather worse (-1.3 +- 1.2 points of 100).
3b. `smpf-t8-smpf-t1-tc10` (user, 2027-01-01): 8 threads against 1, 200 games fixed, concurrency 1, hash 64, a check that the gain goes on as expected, not a measurement. Expected (before the run, with step 3 still open): +190 +- 40; an error of about +-35. Below about +120 something is wrong with many threads.
   Changed before the run, after step 3 (2027-01-01): +80 +- 40, about as 2 and 4 threads.
   **Result** (2027-01-01, S168): +101.8 +- 29.4, as expected after step 3: from 2 to 8 threads no clear gain with the old start form.
Not for MEMO: the best move rules; first count here how often they choose different moves.
**User's points for several threads** (2026-12-31): memory allocated by another thread may be slow, 2 threads may gain nothing; read-only tables which are used much could be made local to the thread, if not too big.
Now: the histories, eval caches and pawn hashes of the helpers are own tables, but created by the main thread; read-only tables are shared. Expected: little on one processor (every core has its own copy of read-only lines in L1 and L2; more copies would fill the
shared L3); a real danger are cache lines written by one thread and used by another. Test: tables allocated in the helper itself, copies of the read-only ones; nodes/s with 2 and 4 threads against now, on MEMO; 2 threads against 1 in games.

### Speed (status: open)
Open candidates: search state in mutable arrays by depth (half of the allocation is in the search), lazy selection in `dirSort`,
per-colour constant records, move generation into vectors, information from earlier plies (`SPEED-IDEAS.md`, `PROFILING.md`).
Search unchanged: node counts identical, no games needed. A 1-2% speed cost of parameters is accepted while exploring; speed
work before a release.

### Eval (status: open, the eval phase)
Reviews from reading the code (2026-11-14): `Eval/EVAL-REVIEW-EXISTING.md` (king attack, passed pawns),
`Eval/EVAL-REVIEW-MISSING.md` (safe checks, pawn shelter and storm), `Eval/FORK-TERMS.md`, `Eval/TUNING-REVIEW.md`. Threat
features in the HCE (S14). NNUE: not on the list (user).
2026-12-16, design before implementation (user): king defence, attacks with x-rays, multiple threats, and the same
signals in pruning, from the move-choice review against Stockfish's static eval of the leaves:
`Eval/KING-THREAT-DESIGN.md` (families A .. D with several forms each, yardsticks Y1 .. Y6, a family closed only when
all its forms failed on all yardsticks including a match). Status: family A screened (TUNING-HISTORY 82): A2 passes
Y2, small, in the engine (`kdefa2`), 10k match +1.1 +- 5.0; family B screened (83):
Ball passes Y2 large, thinned to 30 terms (`katkb`), 10k match +20.6 +- 5.1, speed -12.8% (MEMO, ee3976b), SPRT against `r100e` H0, -15.7 +- 10.9 (S98, speed); family C (`cthr`) Call -0.21 / -0.24, passes Y2, thinned TN (14 columns, needs SEE) -0.20 / -0.23 (84), in the engine on local branch `cthr` (from rel100 11cf07c, feature session, speed first).
State (2026-12-19): B parked as an eval term (S98, S99, `katkx` about -9%), C's flag Ck-e rejected (S100), per-piece
mobility closed (85), A2 too small for a timed test; D1 / D3 in the feature session `thrmv` ("Now"); 2026-12-20: D3
-4.9 / -4.4 at 10k (S101), family D closed for the threat signal.
D1 / D3 (2026-12-19, local branch `thrmv` 934ec68: `threatMove` in `Moves/Internal/Base.hs`, a quiet move whose piece
attacks from its target an undefended enemy piece or one worth more, tested before the move; parameters `epFutThr` (1 =
threat moves not futility pruned) and `epLmrThr` (k plies less LMR), both 0 = off: perf 8978611, perft right, speed of
the off build about 1.00). Census (depth 10, tests.fen / 200 chilo positions): threat moves 18 .. 20% of the quiet
moves at the futility decision, pruned 95 .. 96% (all quiet 97%); 11 .. 13% of the LMR-reduced searches, re-search fail
high 2.0 .. 2.3x the others', confirmed by the full re-search 3.8 .. 4.3x (paired by move index 1.2 .. 2.25x); a D1
rescued move fails high in 0.17%. Perf nodes: D1 +18.4%, D3 1 ply +7.0%, 2 plies +12.2%, D1 + D3 +29.6%. Not rare (as
S88) but broad: costly in nodes. Session's expectations at 10k: D3 1 ply 0 +- 5, D3 2 plies -2 +- 5, D1 -8 +- 6; none
expected to reach +5. Next: the 10k screens on MEMO (predictions here before the start), on the user's go.
10k screens (the user's go 2026-12-19; D1 not played: its rescued moves buy almost no cuts for +18% nodes):
SelfPlay `thrmv` 934ec68 (normal build) with `thrmv-d31.cfg` (`epLmrThr` 1) and `thrmv-d32.cfg` (2), each against
`thrmv-off.cfg` (= rel100's search), 4 shards x 1600 pairs = 12800 games at 10k nodes, openings 0-6399, MEMO slots 1 and 2.
**Prediction** (before the start): D3 1 ply -1 +- 5, D3 2 plies -3 +- 5. Basis: the re-search confirms threat moves 4x
as often, but at 10k nodes +7% (+12%) nodes per depth cost about as much as the better ordering of the reductions
gives; the earlier LMR forms here lost (`improving` LMR -19.4 at 10+0.1, S93; `lmrkp` -6.6, S91), the adaptive LMR
takes their share. Rule: above +5 an SPRT [0, 5] at 10+0.1; +2 .. +5 a narrower form first (threats on more valuable
pieces only); below +2 D3 closed, and with D1's census family D's threat signal in pruning.
**Result** (2026-12-20, S101): D3 1 ply **-4.9 +- 5.0**, 2 plies **-4.4 +- 5.0**; predictions -1 and -3 right. D3 closed,
D1 not played (census); family D closed for the threat signal (D2 covered by `epRFutT`, S86, S88).
Family A, king defence (`kdef`, the user's go 2026-12-16; BarbarossaTuning `pstmc`, `hv_feat.py --set kdef`, checked:
the kingSafe column recomputed on 132,000 rows, 0 differences). Forms as columns: A1 attacked zone squares defended by
the defender's pieces / by nothing (also only while the attacker has a queen); A2 the kingSafe value split by the
number of defending pieces 0 .. 3+ (`ewKingSafe` at 0); A3 the same by defenders + pieces that reach the zone in one
move, and their count; A4 own minors touching the own king zone (`ewKingProtB/N` at 0); A5 the kingSafe table for an
attacker without queen. Screen as `ksmc` (79): one form free from 0 at a time, the rest of the eval fixed, Texel + lam
x move choice (Stockfish teacher), lam 1 (0.3 control), old 151k roots; Y3 new: on the far-down roots of
`mcy_sfleaf.py`, the mean |Barbarossa's leaf gap - Stockfish's static leaf gap| (clipped at 600) with the fitted form
against the compiled eval, on the 1,438 roots where Stockfish's static eval prefers the teacher's leaf, its 301 of the
same material, and the 2,996 control roots. Expectation (before the fits; held out bsw t1 / t3 against the compiled
eval, %): A1 -0.02 .. -0.08; A2 -0.03 .. -0.12, the bucket weights falling with the defenders (3+ at most 0.6 of 0);
A3 as A2 or a little better, the reach count against the attack; A4 -0.01 .. -0.05, weights positive; A5 0 .. -0.05;
the Texel test within +-0.1. Y3: A2, A3 shrink the error on the 301 by 5 .. 15%, the control within +-2%, the others
under 5%. A form passing Y2 at all: about 25% (45 and 79 found nothing at the king); Y3 for A2 or A3 about 40%. Rule: a
form passes Y2 with t1 and t3 each -0.05 or better (Texel test not worse than +0.3%), Y3 with the 301 error 10% or more
smaller and the control not worse than +2%; a pass on either goes on (604k roots, then Haskell with a switch, 10k
match); no pass leaves family A open for Y4 (the pruning census) and the judgement forms, not closed.
Result (2026-12-17, TUNING-HISTORY 82): A2 passes Y2 on 151k and 604k roots (t1 / t3 -0.06 / -0.07, Texel test
0.00; the split alone against `ewKingSafe` refitted at the same 1/16 scale -0.04 / -0.05), buckets 1.34, 1.36, 1.17,
0.99 mid, end -0.22 .. -0.34; A1, A3, A4, A5 fail Y2 (A4 worse, +0.3); every form fails Y3 (under 1% on the 301).
Expectation for A2 right, Y3 wrong. Next by the rule: A2 in Haskell with a switch and a 10k match; small for one
(the weakest set of 77 was twice as large), decision with the user: implement A2 now (user, 2026-12-17; branch
`kdefa2`, feature session), 10k match when it is checked.
A2 in the engine (`kdefa2` 3439790, 2026-12-17): `ewKingSafe` replaced by `ewKdKs0` .. `ewKdKs3` in sixteenths (mid 21,
22, 19, 16; end -3, -5, -5, -4), the eval summed in 1/128 cp; checks: the buckets at 16 / 0 give rel100's perf nodes
8945795, compiled 8742449, -1.6% nodes/s, export linear and equal to the Python columns (47,492 rows), perft and
colour symmetry right. Match `kdefa2-s1-10k` on MEMO: SelfPlay `kdefa2` with `kdefa2-s1.cfg` (= compiled) against
`kdefa2-off.cfg` (the buckets at 16 / 0 = rel100's eval), 4 shards x 1600 pairs = 12800 games at 10k nodes, openings
16000-22399 (as `chks-s1-10k`, `j5-s1-10k`). Prediction **+1 +- 5** (held out -0.06 / -0.07, the earlier wins gave
10 .. 40 Elo per 1% of t1 / t3). Rule: above +5 an SPRT at 10+0.1 [0, 5]; otherwise A2 waits as a part of the next
combined eval candidate (with family B), not closed.
Result (2026-12-17, MEMO): **+1.1 +- 5.0** (12800 games, 50.2%, shards -5 .. +5), TUNING-HISTORY 82. Prediction right.
By the rule no SPRT: A2 waits as a part of the next combined eval candidate, not closed (Y4 and the judgement forms open).
Family B, attacks and x-rays (`katk`, the user's go 2026-12-17; `hv_feat.py --set katk`, 52 columns, checked by hand
on constructed positions). Columns per attacking side, mover's attacks and the other's apart (B4): B1p (attacker,
target) pairs by target type; B1v the attacked values by attacker type; B1s B1v as mover minus other (B4's control);
B2 enemy king zone squares attacked by 1, 2, 3+ own pieces; B3 x-rays of bishops, rooks, queens through one blocker,
own (discovered) or enemy (pin, skewer), pawns only own pawns that can push on a diagonal or rank, to the king zone,
the king, and pieces worth more than the slider; B3a the same through any blocker. Screen as family A (82): one form
free from 0, the rest fixed, lam 1 (0.3 control), old 151k roots, Y2 and Y3; Ball = B1p + B1v + B2 + B3 together.
Expectation (held out t1 / t3, %, before the fits): B1p -0.02 .. -0.10, B1v -0.03 .. -0.12, B1s 0.02 or more
weaker than B1v, B2 0 .. -0.06 (`katt` failed in 77), B3 -0.02 .. -0.10, B3a not better than B3, Ball -0.05 ..
-0.20; Texel test within +-0.1; overlap with j5 (threats, pins, forks) keeps them small. Y3 under 3% for every form.
A single form passing Y2: about 45%; Y3: about 10%. Rule as family A: Y2 pass t1 and t3 each -0.05 or better (Texel
test not worse than +0.3%), Y3 the 301 error 10%+ smaller (control within +2%); a pass goes to the 604k roots, then
decision with the user; no pass leaves B open for Y4.
Result (2026-12-17, TUNING-HISTORY 83): Ball -0.67 / -0.83 on t1 / t3 (604k roots, Texel test +0.14), B1p -0.30 /
-0.39, B3 -0.21 / -0.26, B1v, B1s, B3a pass smaller, B2 fails; Y3 fails for all. Sizes far above the expectation
(Ball predicted -0.05 .. -0.20); the discovered checks and attacks of the side to move carry B3. Next: thin Ball
(drop-one, nested), then Haskell and a 10k match, decision with the user.
Thinning (the user's go 2026-12-17): drop-one fits of Ball on the 604k roots, lam 1, each a refit without one group:
the parts B1p, B1v, B2, B3, and inside them bxZ, bxK, bxH (x-ray targets), bxE (enemy blockers: pins, skewers),
baPQ (attacks on queens, the suspected overlap with j5), baVK (king attacks by value). Expectation (loss of t1 / t3
against Ball, %): B3 +0.15 .. +0.30, B1p +0.05 .. +0.15, B1v and B2 under +0.03 each (B1v overlaps B1p), bxK the
largest inside B3, bxE and baPQ under +0.03. Rule: a group whose drop costs under +0.03 on both t1 and t3 goes; the
thinned set is refitted and must stay within +0.05 of Ball on t1 and t3, else the cheapest drops come back one by one.
Result (2026-12-17, TUNING-HISTORY 83): bxE, baPQ, baVK cost nothing and go; the thinned set (30 columns) -0.66 /
-0.80 (Ball -0.67 / -0.83), passes. B1v and B2 cost more than expected (+0.05 .. +0.16), bxH more than bxK. Next:
the thinned set in Haskell, 10k match, decision with the user.
In the engine (2026-12-17): local branch `katkb` (identity 54df1b3, term 76c799f, faster exact form 9614968), 30 terms
`ewBa*`, `ewBz*`, `ewBx*` with the Bthin values. Checks: export equals the Python columns on 47,492 rows (0
differences, linear), colour flip identical, perft right; perf nodes with the new weights 0 8,945,795 (= rel100),
compiled 9,092,886. Speed -15 .. -17% nodes/s (x-rays about 5 points, target counts 3.5, the rest attack loops and
zone counts); not optimised (exploring). Match: SelfPlay `katkb` with `katkb-s1.cfg` (compiled) against
`katkb-off.cfg` (the 30 weights 0 = rel100's eval), 12,800 games at 10k nodes, openings 16000-22399, MEMO.
**Prediction** +25 +- 12 (j5's -0.86 / -1.32 gave +50.8; Bthin has about 60% of it, with a larger share of the
mover's next-move signal). Rule: above +15 the term is worth its speed: optimise (target under -8%), then an SPRT at
10+0.1 [0, 5]; +5 .. +15 the speed decides against it until a cheaper form (drop the x-rays or counts); under +5
family B as an eval term fails the match (it stays open for Y4, pruning); decision with the user.
Result (2026-12-18, MEMO): **+20.6 +- 5.1** (12800 games, 53.0%, shards +16 .. +26), TUNING-HISTORY 83. Prediction
+25 +- 12 right. By the rule: above +15, the term is worth its speed; next the speed (target under -8% nodes/s, the
exact eval kept), then an SPRT at 10+0.1 [0, 5]; decision with the user.
Speed (2026-12-17): katkb 48b4e90, faster exact form (weights read last, no loop for up to two pieces of a type, x-ray
lookups only beyond a blocker); export, perf nodes, colour flip and perft unchanged. Speed bench on MEMO, 10 pairs
each, against rel100 ee48560, katkb with the neutral config (same tree, 8,945,795 nodes), median nodes/s: 48b4e90
**-15.2%** (0.848, min 0.824, max 0.893), 9614968 -17.8%, 48b4e90 without x-rays -11.1% (not exact, a reduced
form only). The target -8% is not reached; the cost is the term's own computation (summing it off costs 1.5%).
Rough estimate: -15% nodes/s about -14 Elo at 10+0.1, so +20.6 at 10k nodes nets about +5 timed. Left exact:
per piece type attacked-once / attacked-twice sets beside the position's attack maps (`posLazy`), estimated -11%;
decision with the user.
Attack slices (2026-12-17): katkb ee3976b, `posLazy` keeps per side and piece type the squares attacked twice, katk
reads its counts from them (loops only with 3+ pieces of a type); export identical to 48b4e90, perf nodes, colour
flip, perft unchanged; with katk summed off the build searches rel100's tree (8,945,795). MEMO bench, 10 pairs each
against rel100 ee48560: ee3976b **-12.8%** (0.872, min 0.852, max 0.957), 48b4e90 again -14.9%, slices without
katk +1.3% (no cost). Estimate: about -12 Elo at 10+0.1, so the 10k gain +20.6 nets about +8 timed.
SPRT `katkb-r100e-tc10` (prepared 2026-12-17, the user: the SPRT of ee3976b): `katkb` fast (ee3976b with rel100
c32456e merged in, a013918; the 30 Bthin values compiled) against the new base `r100e` (rel100 c32456e = r100d + qsdpromo; perf
8978611, katkb neutral 8978611, compiled 9102538, perft right), 10+0.1, hash 16, SPRT [0, 5], up to 10000 rounds, MEMO. **Prediction** (2026-12-17, before the run): +6 +- 7, H1 about
50%. Basis: the timed gain of the earlier move-choice terms was 0.3 .. 0.45 of their 10k gain, speed cost included
(`j5` +50.8 at 10k with -18% gave +22.1 timed, an early stop; `chksm` +6.6 gave +2.0); here +20.6 at 10k with -12.8%.
Then: H1, family B adopted as an eval term; H0, it stays open only in pruning (Y4).
**Result** (2026-12-18, S98): H0 after 1966 games, **-15.7 +- 10.9**, LOS 0.2%. Prediction +6 +- 7 wrong by 22 Elo:
the speed cost (-12.8%) was larger in play than the 10k gain carried over. Family B as an eval term rejected in this form
(open: Y4 pruning, or a form at a few % cost). Lesson for C and D: speed first, a term at more than a few % cost needs
a timed test before more fitting.
Longer time control (prepared 2026-12-18, MEMO idle during the per-piece screening): `katkb` fast a013918 against
`r100e`, the same builds as S98, at 60+1, hash 64, 500 rounds (1000 games, read once at the end), openings
172981-173480. Question: does B's eval gain grow with depth faster than its speed cost (S98 reading)? **Prediction**
(before the run): -6 +- 15 (the speed cost about -8 at 60+1, the eval gain a little larger than at 10+0.1); above +5
would say B is worth a cheaper form at longer time controls, below -10 closes B as an eval term.
**Result** (2026-12-19, S99): **+2.8 +- 14.0**, LOS 65%, 1000 games. Prediction -6 +- 15 right; between the two marks:
inconclusive. 18 Elo above 10+0.1, about one standard error: a hint of a gain growing with depth, not a finding. S98's
rejection stands; B open only in a much cheaper form or in pruning (Y4).
Cheaper forms (2026-12-19, the user): the x-rays from the target, not from each slider (the j5 pin form `pinsR` /
`pinsB`: an empty-board line test, attacks from the target, first own blockers removed, attacks again), bxK and bxH
exact as before, bxZ dropped (no cheap target form; smallest drop-one cost, +0.02 / +0.05). Local branch `katkx` from
`katkb` a013918 with rel100 1b5b926 merged (feature session); the fit without bxZ (`BthinNZ`) runs here.
Expectation: the x-ray part from about 4-5 points to under 1, katkx about -8 .. -10% nodes/s against rel100; BthinNZ
t1 / t3 within +0.05 of Bthin (-0.66 / -0.80). Then the cost per part (B1p, B1v, B2) for the next cut.
Fit (2026-12-19): BthinNZ (28 columns) Texel test +0.135, t1 / t3 -0.633 / -0.752 (Bthin +0.151, -0.656 /
-0.802): +0.023 / +0.050, at the edge of the expectation (right on t1, at the limit on t3); passes Y2. Weights within a
few cp of Bthin (bxKOM 505 / 282, was 466 / 296); `C:\Learn\Tune\mcy-data\pst\katk\BthinNZ`.
In the engine (2026-12-19, feature session): `katkx` 0d78888 (identity 08d8fb4, merge of rel100 1b5b926 e631222,
x-rays from the targets f3b5d17 via `pinsR` / `pinsB`, BthinNZ compiled 0d78888). Checks: export 47,492 rows, the 120
shared columns identical to katkb's (bxZ at 0), linear; colour flip identical; perft right; perf 8,978,611 neutral
(= r100f), 9,017,631 compiled. Speed on mini (perf builds, pinned, 5 rounds, median time ratio): katkx / rel100
1.128 (about -11% nodes/s, rounds 1.07 .. 1.17), katkb merged / rel100 1.173, katkx / katkb 0.963: the x-rays down
by about 3.7 points (expectation 4-5 right), the total -11% (expectation -8 .. -10 a little wrong). The rest, about
10 points, is B1p, B1v and B2: the next cut needs their cost per part. Configs `katkx-s1.cfg`, `katkx-off.cfg`.
Cost per part (2026-12-19, mini, perf builds with one part's work switched off, neutral 8,978,611 each, 3 rounds,
median time against full katkx; rough, +-2 .. 3 points per round): all of B 12.8% of katkx's time (-11.4% nodes/s
against rel100), B1 4.5 (B1p alone 1.9, B1v alone about 0: shared popcounts), x-rays 3.1, B2 1.4; sum 9.0, the other
3.8 shared (slices from the `posLazy` maps, pawn shifts and blocker sets, 28 multiply-adds per side, the two
`katkSide` calls); the `posLazy` slices with B off cost nothing (0.99). Ways found (exact): B1 counts per square summed
over the attacker types once (about 12-16 popcounts instead of about 40, the king's call gone); x-rays by a
between-squares table (the sliders on the target's lines, exactly one own blocker between: no magic lookups); kept in
the position: the ray lookups per king shared with `ewPinKing`. Less precise: pairs without multiplicity, N and B
targets merged; dropping B2 saves 1.4 for +0.07 / +0.05 of loss.
Exact speed-ups (2026-12-19): df78f5c B1 from one count per square summed over all attacker types (B1p and B2 read
from it, B1v 8 popcounts per type, `katkCount` and `katkZone` gone), 6a2448b x-rays by a between table (32 KB, no magic
lookups); exact (export identical, perf 9,017,631 / 8,978,611, colour flip, perft). Speed on mini: 6a2448b / 0d78888
1.016 (0.969 .. 1.029), df78f5c / 0d78888 0.997: no gain (expectation -6 .. -7% against rel100 wrong; katkx about -9%,
0d78888 measured 1.102 to rel100 in the same rounds, 1.128 before: mini's noise). Reading: what a switched-off part
saves is not its popcounts or lookups; fewer operations for the same counts do not get the time back.
6a2448b reverted (72b64f0, code = df78f5c). Allocation (`+RTS -s`, perf d10): katkx 6,165 bytes per node, B off
6,126 (+0.6%), GC about 1% in every build; `LazyBits` is strict and computed at every node anyway (B only reads the
`*Twice` fields). B's cost is plain compute time in the eval (MUT 18.2 s against 16.4 s with B off, unpinned), not
allocation or forced maps.
Attack maps on demand (`lzatt`, the user's idea 2026-12-18, feature session from rel100 2942648): `posLazy` builds
all 14 attack maps in one strict record and the legality test after a move (`checkOk`, `check`) forces them, so every
visited position pays for all of them. Instead: legality and check from the king square (attackers of the king by
type), the maps only on demand, per piece where the eval looks them up anyway. Pure refactor: perf nodes 8978611,
export identical. Per-type unions where per piece is right (mobility, king safety): a list only, eval changes need a
fit. **Expectation** (before any number): the eval needs the maps at about 96% of the nodes, so the lazy maps save only
on illegal or early-cut positions: +1 .. +4% nodes/s for check test and lazy maps together, the per-piece step 0 .. +3%;
the whole +2 .. +6%. It also makes costly attack terms (family B's slices, C's SEE) cheaper where they are not reached.
Result (2026-12-18, mini; MEMO bench open): branch `lzatt` e4ce252 (identity e9a921c; check from the king square d7671a1,
`incheck` field 4d5f6c2, pawn attacks set-wise 6320083, the first two rooks' attacks kept in `LazyBits` for `pieceSide`
e4ce252), exact: perf 8978611, export byte-identical (133k rows), perft right. 95.8% of the positions need their maps
(eval 93.1%, illegal 0.7%): laziness saves about 0.2%. Pinned medians of 8 rounds, time against rel100: check test 1.004,
+ pawns 0.989, + rooks 0.981: about +2% nodes/s, from the cheaper maps, not from laziness. Expectation +2 .. +6% right at
its low end; the laziness part wrong (0, expected +1 .. +4). Per-type unions found (proposals, each needs a fit): king
safety `ksSide` (one attacker per type), mobility `mobDiff` (per piece at no cost), centre control; the "attacked twice"
map for about 10 bit operations from `pieceSide`.
MEMO bench (2026-12-18, `lzcspd`, 10 pairs each, tests.fen d10, all 8978611 nodes): the whole branch rk / base 1.007;
steps: check from the king square with the `incheck` field (chk2 / base) **0.984**, pawn attacks set-wise (pw / chk2)
**1.023**, rooks per piece (rk / pw) 0.999. The mini's order was wrong: the check test costs 1.6%, the pawn step
gains 2.3%, the rook step nothing. Next: the pawn step alone on rel100 (about +2.3%).
The pawn step alone: local branch `pawnsw` 790fcbc (identity 0686e67, from rel100 18d4007; 6320083 cherry-picked),
perf 8978611, export byte-identical, perft right, no warnings. MEMO bench `pawnspd` (2026-12-18, 10 pairs) against the
rel100 engine: **+1.8%** nodes/s (median 1.018, min 1.012, max 1.022, all 10 pairs faster). Expected about +2.3%: right
within the noise. Exact, so adoptable by the bench; merge on the user's request.
Merged into rel100 2026-12-18 (46bb28b, identity 0f072a3; perf 8978611, perft right, no warnings).
Per piece instead of per type (the lzatt review's phase 2; the user's go 2026-12-18; BarbarossaTuning `pstmc`,
`hv_feat.py --set ppms`, checked: the union forms equal `ewKingSafe` and `ewMobility*` on 44,000 rows). Columns, mover
minus other: `ppmN/B/R/Q` the per-piece mobility sum minus the union's (non-zero in 3% / 0% / 26% / 0.5% of the rows);
`ksP1` kingSafe with knights, bishops, rooks, queens counted per piece (differs from the union in 0.3% of the rows),
`ksP2` the same with the c * q part halved (a shape change as well), `ksX` the extra attackers. Move-choice fits as
84 (604k roots, lam 1), the old weights free in every fit: B0 (`ewMobility*`, `ewKingSafe` alone: the refit's own
share), M (+ ppm), K1 (+ ksP1, ksX), K2 (+ ksP2), All. **Expectation** (before the fits): against B0, M -0.02 .. -0.05
on t1 / t3 (rooks), K1 0 .. -0.01 (too rare), K2 0 .. -0.02 (the king attack constants were at their optimum, 47);
All under the Y2 bar or just at it. Pass: Haskell in the mobility loops (no speed cost); fail: per piece closed on Y2.
**Result** (2026-12-18, finding 85; t1 / t3, %): B0 -0.030 / -0.065, M -0.057 / -0.097, MNR (knights and rooks
per piece) -0.056 / -0.093, MN -0.045 / -0.081, K1 -0.026 / -0.069, K2 +0.384 / +0.267, All -0.053 / -0.100.
Expectation for M right in size (-0.03 against B0) but knights carry it, not rooks (ppmN 43 / 30, ppmR 10 mid);
K1 right, K2 wrong (hurts). MNR passes Y2: knights and rooks per piece go to the engine (speed first); king safety
per piece closed on Y2.
In the engine: local branch `ppmnr` (feature session; identity 989a3e2, from rel100 29462ff). `posLazy` keeps the
squares attacked twice by the knights and by the rooks of each side (one AND and OR per piece); with 3+ pieces sum minus
union. Weights `ewMobKnightPP`, `ewMobRookPP`; candidate 9c6e43e compiles MNR's values (ppm N 43 / 30, R 10 / -8; mobility
N 85 / 32, B 51 / 20, R 59 / 36, Q 44 / 7). Checks: neutral 8978611 (verified here), compiled 9059262; export equal to
Python's ppmN / ppmR (0 differences, 47,492 rows), colour flip identical, perft right, no warnings. Speed (mini, perf,
6 paired rounds) 0.998. Match `ppmnr-s1-10k` on MEMO: SelfPlay `ppmnr` with `ppmnr-s1.cfg` (= compiled) against
`ppmnr-off.cfg` (rel100's eval), 12800 games at 10k nodes, openings 16000-22399. **Prediction** +3 +- 8 (a Y2 signal
the size of kdefa2's, which gave +1.1; the refitted queen mobility 29 -> 44 / 26 -> 7 is the larger change).
MEMO `ppmnr-s1-10k` (2026-12-18, 12800 games at 10k nodes): **-9.7 +- 5.0** (48.6%; shards -4, -15, -12, -8, all negative).
Prediction +3 +- 8 wrong (worse). The candidate bundles the per-piece terms with the refit of the old mobility weights
(queen end 26 -> 7, in every fit of 85, B0 too); which part loses is not separated. ppmnr rejected as fitted; the Y2 pass
of a -0.03 signal did not carry to play (as `evcomb`, 70).
Separation `ppmnrpp-10k` (MEMO, the user's go 2026-12-18): the same SelfPlay `ppmnr` with `ppmnr-pp.cfg` (only the
per-piece weights, N 43 / 30, R 10 / -8; the old mobility weights as rel100) against `ppmnr-off.cfg`, 12800 games at
10k nodes, openings 16000-22399 (as `ppmnr-s1-10k`). **Prediction** -2 +- 6: the per-piece terms alone near 0, so most
of the -9.7 from the refit of the old weights (queen end 26 -> 7). Under -5: the per-piece terms lose themselves.
**Result**: MEMO `ppmnrpp-10k` (2026-12-18, 12800 games at 10k nodes): +1.3 +- 5.0 (50.2%; shards +9, -5, +4, -3).
Prediction -2 +- 6 right. The per-piece terms alone are neutral; the refit of the old mobility weights cost about -11
(+- 7) of the -9.7. Per piece mobility closed (no gain, no reason for the code). Lesson for move-choice fits: freeing
compiled weights next to a new term lets the fit move them (queen mobility end 26 -> 7) in ways that lose in play;
judge new terms with the old weights fixed, or play the refit separately.
Family C, the cheap form again (the user's go 2026-12-18): Ce frees cE2 / cE3, which count as j5's compiled
`ewThr*Two` (a refit of compiled weights in another form, finding 85's lesson). Clean forms, only new columns free:
Ck-e (cCe, cCeV: a piece threatened by the engine's definition while the enemy has a safe check square, flag and
value) and Ck-e1 (the flag alone). **Expectation**: Ck-e -0.05 .. -0.08 on t1 / t3 (C3 with SEE gave -0.10), Ck-e1
-0.04 .. -0.06; passing Y2: the engine form (the safe check squares exist from `chks`), speed first, then 10k nodes.
**Result** (2026-12-18): Ck-e (flag and value, 4 columns) -0.076 / -0.075, Ck-e1 (the flag alone) -0.036 / -0.044; Ce with cE free was
-0.081 / -0.081, so cE adds nothing. Weights Ck-e (mid / end): cCeM -135 / -76, cCeO +125 / -90, cCeVM end +30, cCeVO
-20 / +73. Expectation: Ck-e right, Ck-e1 just under its range (fails Y2 on t1).
Ck-e passes Y2: the engine form next (speed first, then 10k nodes with only these weights changed).
In the engine: local branch `cke` (identity 657c7bb, term 9309aef, from rel100 1b5b926): four weights `ewCeM`, `ewCeO`,
`ewCeVM`, `ewCeVO` inside `threats` (the value is `threatSide`'s top value times the flag; a safe check test with
captures, only when the side has a threatened piece). Checks: neutral 8978611 and compiled 9034206 (both verified here),
export equal to Python's (0 differences, 47,492 rows), colour flip identical, perft right, no warnings. Speed (mini,
perf, 32 pairs) median 0.988, mean 0.994. Match `cke-s1-10k` on MEMO: SelfPlay `cke` with `cke-s1.cfg` (= compiled)
against `cke-off.cfg` (rel100's eval), 12800 games at 10k nodes, openings 16000-22399; then the MEMO bench `ckespd` of
the two perf builds. **Prediction** +4 +- 6 at 10k nodes (a -0.075 signal with no compiled weight moved; ppmnrpp's
-0.03 gave +1.3); bench 0.985 .. 0.995. Worth an SPRT if the 10k gain is +5 or more.
**Result**: MEMO `cke-s1-10k` (2026-12-19, 12800 games at 10k nodes): +7.8 +- 5.0 (51.1%; shards +8, +4, +10, +9). Prediction +4 +- 6
right (at its upper side). Above +5: an SPRT at 10+0.1 against a new frozen base with `pawnsw` (r100e lacks it: +1.8%
speed would go to the candidate).
SPRT `cke-r100f-tc10` (prepared 2026-12-19, the user's go): `cke` fast (9309aef, contains rel100 1b5b926) against the
new base `r100f` (rel100 1b5b926, identity 70d731e, perf 8978611 checked), [0, 5] at 10+0.1, hash 16, openings from 173481.
Smoke on mini: 16 games, no time losses, both commits in the manifest. **Prediction** +5 +- 6 (10k +7.8 less about 1.5 for
the speed cost of about 1%); H1 likely but not sure: about 60%.
MEMO bench `ckespd` (2026-12-19, 10 pairs, perf builds with the 4 weights 0, next to the running matches): cke / rel100
1b5b926 median **0.987** (min 0.968, max 1.004); expected 0.985 .. 0.995, right. The SPRT started 2026-12-19 in MEMO slot 2.
**Result** (2026-12-19, S100): H0 after 3752 games, **-6.8 +- 7.7**, LOS 4.3%. Prediction +5 +- 6 wrong by 12 Elo: the
10k gain (+7.8) did not carry to 10+0.1 although the speed cost is small. Ck-e rejected; branch `cke` stays local.
Lesson: a 10k gain under about +10 is no basis for an SPRT prediction above 0 (j5 +50.8 and katkb +20.6 were large,
chksm +6.6 gave +2.0 and cke +7.8 gave -6.8).
Family C, multiple threats (`cthr`, the user's go 2026-12-17; BarbarossaTuning `pstmc` 9a1cb23, `hv_feat.py --set cthr`).
Columns per threatened side, M (the side to move's pieces) and O (the other's), as `ewThrMover*` / `ewThrOther*`:
C1 `cS1`, `cS2` the largest and second largest exchange loss (SEE: least valuable attacker, x-rays behind the
capturers, pins ignored) and `cSs` the sum beyond the largest; C2 `cN2`, `cN3` exactly 2 / 3+ pieces losing by SEE,
`cE2`, `cE3` exactly 2 / 3+ threatened by the engine's definition; C3 `cCk` a piece losing by SEE while the enemy has
a safe check square, `cCkV` its loss then. Checked: SEE on 8 hand positions; `cE2 + cE3` equals the engine's
`ewThrMoverTwo` / `ewThrOtherTwo` (and `threat_features`) on 3,000 benchmark rows. Fits as family B's final ones
(Texel + move choice, Stockfish's move, all 604k roots, lam 1, the rest of the eval fixed, j5's threat columns in
it): C1, C2, C3, Call, and Call with the six `ewThr*` weights at 0 (C replacing j5's threats). **Expectation**
(before the fits): C refines terms j5 already has, so less than B: Call t1 / t3 -0.10 .. -0.25% (Ball -0.67 /
-0.83), passing Y2 at about 60%; C1 the largest part, C2 and C3 small (under -0.05); Call without `ewThr*` within
+0.05 of Call (C covers j5's threats). Then: Call passes, drop-one fits and the engine; fails, C closed on Y2 (Y3,
Y4 still open).
Result (2026-12-17, TUNING-HISTORY 84): Call **-0.21 / -0.24** (Texel test +0.03), C1 -0.09 / -0.12, C2 -0.06 /
-0.07, C3 -0.10 / -0.10, Call without j5's threat weights -0.21 / -0.23. Expectation right in size, wrong in the
parts (C3 as large as C1). All pass Y2. Next: drop-one thinning and a form without SEE, decision with the user.
Thinning and a cheap form (2026-12-17, the user's go; plan before the fits): drop-one refits of Call (604k roots,
lam 1), groups cS1, cS2, cSs, cN (2, 3+ by SEE), cE (2, 3+ by the engine's rule), cCk, cCkV; rule as 83: a group goes
if dropping it costs under +0.03 on both t1 and t3, the thinned set must stay within +0.05 of Call. The form without
SEE, Ce (8 columns): cE2, cE3 and C3 with the engine's threat rule (`cCe` flag, `cCeV` the value of the most valuable
threatened piece, when the enemy has a safe check square; equal to j5's top value then on 3,000 rows); and Call with
C3 replaced by that form. **Expectation**: cN or cE goes (the two counts overlap), cSs and cCkV go, cS1, cS2 and cCk
stay (+0.03 .. +0.08 each); Ce -0.10 .. -0.16 (most of C3's and C2's gain, none of C1's); the C3 replacement within
+0.03 of Call (the flag carries C3, not SEE).
Result (2026-12-18, TUNING-HISTORY 84): drop-one costs t1 / t3 cS1 +0.04 / +0.07, cS2 and cSs 0.00, cN +0.02 /
+0.02, cE +0.02 / +0.02, cCk +0.08 / +0.09, cCkV +0.04 / +0.03. Without cS2, cSs, cN -0.15 / -0.18 (fails, +0.06
from Call); TN (cS1, cN, cE, cCk, cCkV, 14 columns) **-0.20 / -0.23**, passes. Ce -0.08 / -0.08, Call with C3 as cCe
-0.18 / -0.21. Expectation partly right: cSs goes, cS1 and cCk stay; wrong: cS2 goes, cCkV stays, cN and cE are both
needed (a contrast: the SEE count replaces j5's engine-rule count), Ce smaller. Next: TN in the engine (a SEE per
attacked piece; speed), decision with the user.
In the engine (2026-12-18, feature session): local branch `cthr` bcbf838 (term d88a038, weights `ewC*` from the TN fit,
own swap SEE in pawn units `seeWin`, four exact faster forms), exact: 0 differences in 14 columns on 47,492 rows,
neutral perf 8978611, compiled 8639139, export linear, perft right, colour flip identical but one row (the reference's
tie-break between equal attackers by square, kept). Speed on mini (pinned, +- 2-3%): **-15 .. -18%** nodes/s, the SEE
losses (`cS1`, `cN`) -11 .. -13%, `cE` -1 .. -5%, `cCk` -1 .. -2%; both sides have attacked pieces in 95% of the
evals. Target 3 .. 4% missed. After S98 (B at -12.8% lost -15.7 timed with a larger held-out gain) TN in this form is
not worth an SPRT.
MEMO bench (2026-12-18, `lzcspd`): full / term off with the neutral config **0.846** (min 0.841, max 0.851): -15.5%,
as on mini. Family C as TN rejected for speed; open: the cheap form without SEE (-0.08 held out), or a pruning use (Y4).
2026-12-03, detune test of the loss as a guide to play (TUNING-HISTORY 46, 47; 48 when the result is in). The
tangent steps of the passed pawn and king attack constants gain only -0.02 .. -0.04% loss (real, 2.5 .. 4 standard
errors); the question (user): does the loss underrate these terms near its optimum? Test the other way round: the
constants moved against the fitted step, `det2` (2 x, loss +0.32% selection / +0.36% test) and `det4` (4 x, +0.75 /
+0.77%), SelfPlay `kspar` with the config against `kspar` compiled (= rel100 eval), 10k games each at 10k and at 1000
nodes on MEMO. **Prediction** if the loss is a fair guide (finding 29: 15 .. 20 Elo per 1% at 1000 nodes, more at
10k nodes, sp-both x4.5): 1000 nodes `det2` -6 (-3 .. -10), `det4` -13 (-8 .. -20); 10k nodes `det2` -12 .. -25,
`det4` -25 .. -55; Elo roughly proportional to the loss (`det4` / `det2` about 2.2). The user's hypothesis instead:
`det2` costs clearly more than its share (worse than -10 at 1000 nodes, near `det4`): then the loss underrates the
constants and a tuning in play (SPSA on `epKs*`, `epPass*`) is worth a try.
**Result** (2026-12-03, TUNING-HISTORY 48, +- 6 Elo at 95%): 1000 nodes `det2` -5.1, `det4` -5.9; 10k nodes
`det2` -2.6, `det4` -7.4. At 1000 nodes as predicted (`det4` a little less), at 10k nodes far below the
prediction: no amplification with depth for these terms. The hypothesis does not hold (`det2` not worse than
-10); the loss is a fair or even generous guide here. No SPSA in play on these constants (status: closed).
2026-12-03: branch `ksopt` (local, from `kspar`, commit `c5e54b5`): both fitted steps compiled in (passed pawns
BlockO 15, Min 37, MyCtrl 5, YoCtrl 9; king attack `ks1.cfg`: Fine 1, P 5, N 12, B 15, R 22, Q 26, K 0, Cnt 5,
Free 6, Shift 16, Cubic 103). Yardstick of both together: selection -0.018%, test -0.047% (about the sum of 46
and 47). Export `eval` identical to `kspar` with both configs (0 of 547931 rows differ). Fast build for the
user's GUI games against 0.9.0 (practical look, no measurement).
2026-12-03, more eval terms on the data, all below the bar (TUNING-HISTORY 49-52): piece combinations and piece
values by pawns -0.14%, coarse weights at a finer scale -0.07%, pawn storm and shelter nothing, threatened
pieces of both sides (the threat features of S14) nothing. The threat idea stays open in the search: threats
in the pruning of interior nodes ("RFP: cut more when an opponent piece hangs").
2026-12-03, headroom test (TUNING-HISTORY 53): a boosted model on the residuals gains -1.9% test, -1.8% of it as a
scale of the eval by material and phase; additive terms about -0.25%, below the bar. Open: a scale table by
material signature (rook endings 0.77, bishops 0.41, knight against bishop 0.79) and phase; expected few Elo
(37: -2.0% gave +4).
2026-12-03, scale table (TUNING-HISTORY 54): signature, phase, pawns of the stronger side and pawn difference
give -0.62% test additive, -0.85% with phase x pawns cells; the bound of any scale by piece counts is -0.80%.
At the lower edge of the bar, about +2 Elo by 37. Open: a compact form (refit drawScale, pawn difference,
phase, about 20 signatures) and a 10k-node match, only if wanted.
2026-12-03, branch `sctab` (local, 6b3c13e, from rel100 e469faf): the compact table (140 factors: pawns of the
stronger side, pawn difference, one wing, number of pieces, phase x pawns cells, 20 signatures) in `drawScale`,
switch `epScTab` (0 = old eval exactly). Data: -0.80% test / -0.79% selection, integer form -0.87% +- 0.31
(self-play -1.5%, engines -0.35%). Checks: export = model (0 rows outside 4 cp + 1%), `epScTab = 0` identical
export and perf nodes 10251160, symmetry, perft; perf nodes with the table 10272642; speed: the table costs
about 1.9%, nps 2.4 .. 4% lower with the changed tree. Prediction before the match (SelfPlay 10k nodes, 8000
games, sctab against itself with `epScTab = 0`): by 37 (-2.0% gave +10.6 at 10k nodes) about +4 +- 6.5, so
likely not significant; a result below -3 would mean the table hurts in play. Timed (MEMO 10+0.1) only if the
10k result is positive; there the speed cost takes about 2 Elo back.
2026-12-03, result (TUNING-HISTORY 56): 8004 games at 10k nodes, the table off +15.6 +- 6.4 (52.2%): the table
loses about 16 Elo, prediction (+4) wrong. Rejected as a whole; `sctab` stays local. Open: which part hurts
(a switch per part and a match each), only if wanted.
2026-12-03, per part (user's choice): `epScTab` is a bit mask on `sctab` (f912fd6; 1 pawns, 2 pawn difference, 4
wing, 8 number of pieces, 16 phase x pawns, 32 signature; 63 = all = 6b3c13e's export, 0 = rel100's export, both
identical). Data gain of each part alone (factors of the joint fit, test loss, 95%): pawns + pawn difference + wing
(7) -0.43 +- 0.14%, number of pieces (8) -0.29 +- 0.12%, phase x pawns (16) -0.05 +- 0.19%, signatures (32)
-0.11 +- 0.15%. Matches on MEMO, each part against the table off (`-Base sctab-off.cfg`), 8000 games at 10k
nodes. Prediction (hypothesis: the steps of a factor at a trade mislead the search; every trade changes the
number of pieces): pieces (8) -8, signatures (32) -4, pawns (7) -3, phase x pawns (16) 0, each +- 6.5; the sum
near the whole table's -15.6.
2026-12-03, first part (MEMO, 8000 games at 10k nodes): pawns + pawn difference + wing (7) **-7.9 +- 6.3** (W/D/L
2667 / 2483 / 2850, 48.9%); predicted -3 +- 6.5: worse than predicted, inside the interval; with a data gain of
-0.43% the clearest loss per loss gain so far. Next: 8, 16, 32.
2026-12-03, all parts (TUNING-HISTORY 56): number of pieces (8) -6.2, phase x pawns (16) -6.9, signatures (32)
-4.3, each +- 6.3; predicted -8, 0, -4. Every part loses about 4-8 (mean -6.3 +- 3.2), the sum (-25) exceeds the
whole table (-15.6): a common cost of any such scale, not a bad part; the trade-step ranking was wrong. Closed: no
part kept, `sctab` stays local.
Blind-spot weights `bsw` (TUNING-HISTORY 58, 59): the HCE weights refitted with the blind set against Stockfish
16 as a source x5 (`bsw-bs5-w.cfg`, weights only: mobility, king threat, king safety up; benchmark loss +0.10%
against compiled, blind loss -19%). Test as a gauntlet against stronger engines (user's choice: the gain is meant
against them): `r100b` data build compiled against `r100b` with the config, both against MagicTree, GreKo 2026,
Pluto, Cadence (r100a/b 28-39% against them), 10+0.1, hash 16, same openings for both, 2 versions per run plus
their head-to-head games; on MEMO, two runs (one per slot) of 4500 games, about 4500 per version together.
Smoke on mini 2026-12-03 (18 games): names, both data folders, no time losses. Prediction: bs5 against compiled
+5 +- 14 (95%, the difference of two versions in the pool); the head-to-head games too few to read alone. A gain
above about +10 goes to an SPRT [0, 5] at 10+0.1; the benchmark-only refit (`bsw-fit1.cfg`) is the next
comparison if bs5 gains.
2026-12-04, result (MEMO `bsw-g1`, `bsw-g2`, 9000 games; TUNING-HISTORY 67): against the opponents compiled 32.4%
(-128.1 +- 9.4), bs5 30.8% (-140.5 +- 9.6); bs5 - compiled -12.5 +- 12.8 on 4000 paired games, head-to-head bs5
-16.7 +- 16.6; bs5 better only against Pluto. Prediction wrong: the blind loss does not turn into Elo. Closed: no
SPRT, `bsw-fit1` not played, the blind-spot terms (60, 62) stay closed.

2026-12-07, two ideas of the user for the eval phase (open, for later):
(1) Targets with traces (TD(lambda)). The result as target labels every position of a lost game alike, the early
nearly equal ones as the late guilty ones. Sound (the logistic fit estimates the expected result; over many games
the early positions' labels average to about 0.5: the Monte Carlo return, lambda = 1, unbiased) but the noisiest
choice: the early positions carry almost no information and cost data. And the result measures the value under
Barbarossa's own later play: systematic misplay of a kind of position teaches the eval to avoid it (the eval then
compensates a search weakness). TD(lambda) / TDLeaf(lambda) (KnightCap, Giraffe): the target of the position at move
t is the lambda-return, (1 - lambda) sum_n lambda^(n-1) sigmoid(score(t+n)) + lambda^(N-t) result, from the game's own
later search scores: less variance, some bias from the current evaluator; the early positions get mostly the scores
shortly after them, the late ones the result. The q-mix tried before (score of the same position, one weight for all
positions) did worse (high q with a wrong k lost 20 .. 50 Elo; Stockfish labels no gain); a decay by the distance
to the game end was not tried. Test without new games: the data files hold the root score of every move; lambda
targets for the benchmark of 40, fits at a few lambda (1 = today), judged on result-labelled test games, then in play
(a loss gain alone has not carried to Elo lately: `sctab`, `bsw`). The quickest possible win: the same fit from
fewer games.
(2) What the eval cannot see. The eval sees a position only through its feature columns (40 weights, mid and end,
the PST 6 x 64, the phase; plus the non-linear parts: king attack index, scale); positions with the same columns are
the same position for it. Group the training positions by equal (or nearly equal) feature vectors and look at the
groups whose positions differ in value: what tells them apart is what the eval misses. Notes: with the PST in the
vector, exact matches are mostly the same position (transpositions); groups by the 40 HCE columns and the phase,
with the PST part of the eval as a covariate, or nearest neighbours in the feature space, give real groups. The
value must be per position, not the game result (far too noisy for pairs): Stockfish scores at fixed nodes
(BarbarossaTuning `rescore_sf.py`) or a stronger engine's search. Rank the groups by the spread of the reference
score beyond the spread of the eval, and show the top pairs as boards side by side for a look by hand. The headroom
test (53) found by a boosted model on the residuals -1.9%, mostly a scale; this looks for single missing features
in the positions themselves. Sequential, but it may give hints that no feature proposal from reading the code gives.
2026-12-10, `evcomb` (TUNING-HISTORY 69; user: features known from other engines or human judgement are judged in play
and by an on-policy round, not by the loss alone): 12 features of 69 as HCE weights on branch `evcomb` from rel100 5039e61
(86e883b, feature session): pieces with 0 / 1 safe squares (N 0, N 1, B 0, R 0, R 1), candidate passers rank 4, 5+, pawn
behind its own passer, piece count, knights x pawns, queen against rook, the exchange. Compiled 0 (engine identical:
eval column, perf nodes 9859234); fit with all HCE weights, PST fixed (BarbarossaTuning `evcomb` f38b501): test /
selection -0.30% +- 0.21 / -0.39% against the compiled eval; checks: new columns = Python (0 differences), symmetry,
perft; speed +6.0% at equal nodes (not a factor at fixed nodes; before any timed test). Smoke 80 games at 10k nodes
on mini, normal.
Run `evcomb-10k` (MEMO slot 1): SelfPlay `evcomb` 86e883b, `evcomb-cand.cfg` (104 values: fitted HCE + the 12) against
`evcomb-off.cfg` (compiled), 12800 games at 10k nodes, openings 0-6399.
Prediction (2026-12-10, before the run): +3 +- 5. Basis: `r2-both` -0.39% gave +6.8 at 10k (34), the yardstick offset
(29) says less; the user's case (rare, large errors underrated by the loss) shows as clearly more, above +6.
Then: above +6, an on-policy round (data with the candidate compiled, refit: do the new weights move on) and an
SPRT at 10+0.1 with the speed cost; 0 .. +6, the on-policy round decides whether to continue; below -3, closed.
Result (2026-12-10, MEMO slot 1): **-6.0 +- 5.0** (12800 games, 49.1%, all 4 shards negative; finding 70). Prediction
wrong (below its interval). Closed by the rule, no on-policy round; `evcomb` stays local. The -0.30% of the loss
bought nothing: the third such case after `sctab` (56) and `bsw` (67).

### Ring eval (status: adopted, `ringb2` merged 2026-12-23; main line, S102 .. S111, S114 .. S116; TUNING-HISTORY 86, 87, `Eval/RING-EVAL-DESIGN.md`)
The user's idea (2026-12-19): the HCE terms replaced by pieces and attacks on distance rings around the kings, the
centre and by rank, plus passers, pawn cells, king products, bishop pair, threats and safe mobility (PST, specials and
scales kept). Texel test loss of the pure ring eval against the compiled eval +1.26% (92% of the HCE's part). Branch
`ring` f05fc86 (pushed, contains rel100 1b5b926 = `r100f`'s base; code differs from `r100f` in the ring eval,
TuneSGD's bench and, corrected 2026-12-22, in `j5spd2`: forked from `rel100` 3fc7c6e, after that merge), ring terms about 1.4 us against 0.8 .. 1.2 us of the HCE terms, nodes/s on mini -12% in the middle
game (another tree, so partly not eval time).
Match `ring-r100f-tc10` (prepared 2026-12-20, the user's go): `ring` fast f05fc86 against `r100f` 70d731e, 10+0.1, hash
16, 500 rounds (1000 games, fixed: the question is the distance, not a gain; an SPRT would stop at H0 with a rough
Elo), openings 183481-183980. Smoke on mini: 16 games, no time losses, both commits in the manifest (2 - 10 - 4, no
reading). **Prediction** -70 +- 35. Basis: +1.26% loss is -10 .. -19 at equal nodes (48); -10% nodes/s about -8; the HCE
weights carry the move-choice fits that the Texel loss does not see (`mcysf` +19, `j5` +22 at 10+0.1, 75 c, 77 d), the
ring weights are Texel only; the ring scale (55/64) is a guess. Above -30: the ring eval is near enough to go on with
on-policy data and the move-choice yardstick; below -100: something is wrong in the engine form (scale, a sign).
**Result** (2026-12-20, S102, MEMO slot 1): **-86.2 +- 16.7** (nElo -115.7 +- 21.5), 1000 games, W/D/L 204 / 349 / 447,
draws 35%, pentanomial [93, 152, 176, 63, 16]. Prediction -70 +- 35 right (in the band, 16 below its centre). Between
-30 and -100: the ring eval is behind but not broken; at -12% nodes/s about -10 of it is speed, the rest the eval
(Texel-only weights off-policy, no move-choice fit, the guessed scale, search margins tuned for the HCE). Next
(user, 2026-12-20): on-policy self-play data of the ring engine, `ring1-a` (MEMO slot 2) and `ring1-b` (slot 1),
12,800 games at 50k nodes each, then a refit of the ring weights on them.
Refit on them (2026-12-21, TUNING-HISTORY 86): no gain (-16.17% against -16.11% of the current weights; HCE -13.70% on
these games): the gap lies outside the Texel loss. Move-choice yardstick of the ring eval (2026-12-21, user's go;
`C:\Learn\Tune\mcy-data`, `cands-ring.csv`: `ring` f05fc86 against the HCE of `r100f`, same leaves, CE per teacher).
**Prediction** (before the export): ring worse on all three teachers, CE +2 .. +5% on SF and T3 (the HCE carries the
move-choice fits, `mcysf` -0.65%, `j5`, and was the search that chose the leaves), more on captures (+5 .. +10%);
agreement 1 .. 3 points lower. Reading: a gap of this size points to a move-choice fit of the ring weights (as
`mcysf`); below +1% the move choice does not explain the -86 and the scale and the search margins come first.
**Result** (2026-12-21, `report-ring.txt`): CE of ring against `r100f`, % (95% by games): SF **+2.82** [+2.69, +2.95],
T1 +5.13, T3 **+3.10** [+2.89, +3.32]; captures SF +7.9, T3 +8.3, quiet SF +2.2, T3 +2.5; more with pieces on the board
(SF npm >= 40 +3.8, < 40 +2.1). Agreement SF 29.3 / 31.0%, T1 34.6 / 38.0%, T3 30.1 / 32.0% (ring / HCE); T 51 / 55.
Prediction right in all parts (T1 above SF and T3: its home bias). Scale: `mcysf` gained +19 timed for SF -0.57%;
the ring eval is about 5 times that far behind, the captures most (trades, threats). Next by the reading: a
move-choice fit of the ring weights (SF teacher, Texel on the ring games beside it), only the ring weights free.
Move-choice fit of the ring weights (2026-12-21, `C:\Learn\Tune\ringdata\mcyR`, `mcy_fit.py` from f05fc86's weights, all
ring weights free; Texel half of the `ring1-a`+`b` training files, move choice SF on half of the `bsw` games, held out:
the other half, T1, T3, bsw Texel; changes against the PST-only base): start SF -4.80, T1 -6.22, T3 -6.45, Texel test
-15.52, bsw Texel -11.26; lam 0 (Texel only) SF -3.97, T1 -4.67, T3 -5.13, test -15.53; lam 0.3 SF **-5.70**, T1 **-6.95**,
T3 **-7.15**, test -15.75, bsw Texel -10.31 (about a third of the gap to the HCE on SF); lam 1 SF -6.99, T1 -8.30, T3
-8.92, test -15.48, bsw Texel -10.43; lam 3 SF -7.92, T1 -9.16, T3 -10.12, test -14.24, bsw Texel -10.02. The held-out
teachers follow SF all the way to lam 3 (T3 gains more than SF), the Texel cost grows only at lam 3 (+1.3 points test).
Each lam becomes its own branch and fast build (user, 2026-12-21: play them regardless of the losses): `ringmc03`
09f42a9 (lam 0.3; `ring` f05fc86 + `Eval/RingWeights.hs` from `mcy-lam0.3.cfg`, generator checked: f05fc86's cfg gives
its file byte for byte), `ringmc1` e8ba0a2 (lam 1), `ringmc3` 8c49157 (lam 3).
Match `ringmc03-ring-tc10` (prepared 2026-12-21, the user's go; timed instead of 10k: the ring tables are compiled, not
configurable, and the UCI engine ignores `go nodes`; same code, same speed, so 10+0.1 measures the weights alone):
`ringmc03` fast 09f42a9 against `ring` fast f05fc86, 10+0.1, hash 16, SPRT [0, 5], openings from 183981.
**Prediction** +15 +- 15. Basis: SF CE about -0.9% relative to `ring` and T1, T3 better by the same order held out;
`mcysf` gave +19 timed for SF -0.57%; less here because all ring weights were free (finding 85: drift of freed weights
cost about 11 Elo unseen by the move choice) and bsw Texel got worse by 1 point. Reading: H1 = the move-choice fit
works for the ring eval too, then lam 1 and 3 by the same match; H0 = the yardstick does not carry over to a fully free
refit, then only the free weights of new features (finding 85 rule) or a smaller lam.
**Result** (2026-12-21, S103, MEMO slot 1): H1 after 1178 games, **+42.4 +- 15.9** (nElo +53.6 +- 19.8), LOS 100%,
W/D/L 443 / 435 / 300, pentanomial [41, 106, 193, 167, 82], 2.7 h. Prediction +15 +- 15 wrong, by 12 above its band
(an early H1 stop overstates; the true gain is likely lower but well above +15). Reading: the move-choice fit works for
the ring eval, even with all weights free and the extremes of the unridged fit (half of S102's -86 back from one fit);
the finding 85 rule (free only new weights) does not hold for a fit of a whole table set from a Texel-only start.
Next by the reading: lam 1 and 3, and the ridge versions (`ringmr*`) against `ringmc03`.
Two matches against `ringmc03` (prepared 2026-12-21, the user's go for both; MEMO slots 1 and 2, 10+0.1, hash 16):
- `ringmr03-ringmc03-tc10`: `ringmr03` fast 0116a7c (ridge, lam 0.3) against `ringmc03` fast 09f42a9, SPRT [-3, 2]
  (the question is whether the ridge costs, not a gain), openings from 193981. **Prediction** +3 +- 12. Basis: the
  same losses on all yardsticks (SF -5.75 / -5.70, T3 -7.27 / -7.15), the extremes act on few positions (pair swings
  over 100 cp in 0.5% of the rows), a slight plus for the saner king tables. Reading: H1 = the ridge is the
  form to go on with (the `ringmr` line for lam 1, 3); H0 = the extremes carry play the yardsticks do not see.
  **Result** (2026-12-22, S105, MEMO slot 1): stopped by the user after 7200 games without a decision, LLR -0.48,
  **-1.4 +- 5.9** (nElo -1.9 +- 8.0), LOS 33%, W/D/L 2041 / 3090 / 2069, pentanomial [259, 906, 1287, 900, 248].
  Prediction +3 +- 12: inside its band. Reading: no difference seen, as the equal losses said; a cost of the ridge over
  about 7 Elo is unlikely, a small one stays open. The extremes of the free fit neither help nor hurt visibly.
- `ringmc1-ringmc03-tc10`: `ringmc1` fast e8ba0a2 (free, lam 1) against `ringmc03`, SPRT [0, 5], openings from
  203981. **Prediction** +8 +- 15. Basis: SF -1.3, T1 -1.4, T3 -1.8 points more than lam 0.3, Texel test and bsw Texel
  equal; S103 gave about +40 for SF -0.9 against `ring` (overstated by the early stop), with diminishing returns and
  the larger extremes of the free lam 1. Reading: H1 = more move choice keeps paying, lam 3 next; H0 = lam 0.3 is
  near the best mix.
  **Result** (2026-12-21, S104, MEMO slot 2): H1 after 1570 games, **+27.5 +- 12.6** (nElo +37.6 +- 17.2), LOS 100%,
  W/D/L 513 / 668 / 389, pentanomial [45, 161, 275, 233, 71], 3.5 h. Prediction +8 +- 15 wrong, 4.5 above its band
  (early H1 stop: overstated). Reading: more move choice keeps paying (SF -1.3 points gave about as much as S103's
  -0.9 against `ring`), returns not yet diminishing; lam 3 next, against `ringmc1`.
- `ringmc3-ringmc1-tc10` (prepared 2026-12-21, the user's go; MEMO slot 2): `ringmc3` fast 8c49157 (free, lam 3)
  against `ringmc1` fast e8ba0a2, 10+0.1, hash 16, SPRT [0, 5], openings from 213981. **Prediction** +5 +- 15. Basis:
  SF -0.9, T1 -0.9, T3 -1.2 points more than lam 1 (as much as lam 0.3 -> 1 on SF, less on T1, T3), but Texel test
  +1.2 points and bsw Texel +0.4 worse (lam 1 was equal to lam 0.3 there); S103, S104 gave +42, +28 (overstated).
  Reading: H1 = the move choice still dominates, a lam above 3 or a PST in the fit next; H0 = lam 1 is near the best
  mix, the Texel cost of lam 3 eats its move-choice gain.
  **Result** (2026-12-22, S106, MEMO): stopped by the user for `ringmc3-r100f-tc10` without a decision, last finished
  game 5465; the last summary, at 5398 games: LLR 1.70, **+6.9 +- 7.0** (nElo +9.1 +- 9.3), LOS 97.3%, W/D/L 1662 / 2181
  / 1555, pentanomial [216, 603, 989, 640, 251]. Prediction +5 +- 15 right. Reading: lam 3 is probably a little better
  than lam 1, but the step pays much less than the earlier ones (S103, S104): diminishing returns, as the Texel cost
  grows; `ringmc3` stays the base of the further steps, a lam above 3 promises little.
Extreme weights in all lam > 0 (2026-12-21, `ringstats.py`, `pairchk.py`): `mcy_fit.py` had no ridge. Collinear pawn
cells (`r3OAdj1_3` / `r3OSup1_3`, corr 0.94 .. 0.96) split into about -2500 / +2400 (the 2-pawn pair -+5200): the pair
alone moves the eval by up to 800 .. 1200 cp (`ring`: under 60); rare cells jump (`r3OFw2_3` mid 1165 -> 33060 on 21
rows); group RMS king attackers 87 / 62 cp (`ring` 21). Samples: 956k Texel rows, 76k move-choice roots, 815
features: median 62k rows and 16k varying roots, 25 never seen, 49 under 1000 rows. Speed (`TuneSGD --evalbench`):
a weight near 0 still costs its lookup in the one-pass eval, only whole parts save time; the cheapest weak part is the
zone buckets (39 ns of 1056 for 6 cp RMS).
Ridge refit (2026-12-21, `mcy_fit.py --htau 2`, BarbarossaTuning `mcy` 5b1e6bc: the `hv_fit` ridge, prior std 2 cp of
each weight's contribution RMS around f05fc86's): lam 0.3 SF -5.75, T1 -7.02, T3 -7.27, Texel test -15.85, bsw Texel
-10.36; lam 1 -7.00 / -8.32 / -8.95 / -15.55 / -10.49; lam 3 -7.91 / -9.16 / -10.12 / -14.31 / -10.07: the losses of
the free fit, without its extremes: the collinear pairs move the eval as in `ring` (max 30 .. 85 cp), group RMS
near `ring` (king attackers 28 / 31 .. 35), weights |w| >= 1000: 52 .. 62 (free 66 .. 82, `ring` 40). Left: passers
by material (`r3Pm` group RMS 28 .. 31 against 18) and the rare `r3OFw2_3` (about 24000, 21 rows). Branches with
their own identity: `ringmr03` 0116a7c, `ringmr1` 730842b, `ringmr3` 3663d20 (f05fc86 + `RingWeights.hs` from
`fit2/mcy-lam*.cfg`). Reading against `ringmc03-ring-tc10`: if the free fit wins, the ridge versions are the next
candidates against it; if it loses, the extremes are the first suspect.
2026-12-25 (S123): the extremes are still in `ringb3` (= `rel100`): with only pawns left for the opponent, a passer's step from the
5th to the 6th rank costs 160 .. 360 cp (`ringPm`, no pieces, mid part). Tamed the same day on branch
`ringb4` 498027b (local, S124): one value for all ranks; safe pushes 5th -> 6th with a rook or queen +52 cp instead of -210, held-out
move choice level or better, Texel worse only for one minor piece against pawns. Match
`ringb4-ringb3-tc10` (prepared 2026-12-25 on the user's go; MEMO, after the `nqpar` screens): `ringb4` fast 498027b against `ringb3`
fast 7b54f15 (`rel100`'s engine), 10+0.1, hash 16, SPRT [-5, 0] (non-regression: acts only in won endings, hardly a measurable gain),
openings random order. **Prediction** (before the start): +1 +- 4, H1 likely. Basis: about 4% of the self-play positions change, nearly
all of them won; the safe pushes speak for it, the minor piece against pawns case against it.
Rule: H1 = adopted (merged on the user's request); H0 = rejected, the old weights stay; no decision at 20000 games = the user decides.
2026-12-26: `ringb5`, which contains this change, is merged (S137). H0 here now means: look at the passer weights again on top of `ringb5`.
PST refit in the move-choice fit (2026-12-22, `mcy_fit.py --pst-tau`, numbers in finding 86): from `ringmc1` (lam 1) and
from `ringmc3` (lam 3) small gains, tau 5 cp enough. Branch `ringmp3` a99e3ce (from `ringmc3` 8c49157: `fit4` lam 3,
tau 5, ring weights and PST corrections): SF -0.28, T1 -0.14, T3 -0.46 points against `ringmc3`, Texel test +0.08.
Checks: eval change against the predicted one residual 0.43 cp mean, 98.5% within 2 cp (19936 rows), colour flip 0
differences in 20000, perft right on the 5 positions.
- `ringmp3-ringmc3-tc10` (started 2026-12-22, MEMO slot 2): `ringmp3` fast a99e3ce against
  `ringmc3` fast 8c49157, 10+0.1, hash 16, SPRT [0, 5], openings from 223981. **Prediction** +3 +- 12. Basis: SF -0.28,
  T1 -0.14, T3 -0.46 points of held-out move choice, about a sixth of the lam 1 -> 3 step on T1; Texel test +0.08
  worse, bsw Texel -0.06; same speed (tables of the same size). Written before the final of `ringmc3-ringmc1-tc10`
  (interim seen: +21.1 +- 11.5 after 2000 games). Reading: H1 = the PST stays free in later move-choice fits; H0 =
  the HCE PST is good enough for the ring eval, closed until new data.
  **Result** (2026-12-22, S108, MEMO): H1 after 5542 games (12.4 h), LLR 2.98, **+9.7 +- 6.8** (nElo +13.0 +- 9.2), LOS
  99.7%, W/D/L 1682 / 2332 / 1528, pentanomial [196, 640, 973, 738, 224]. Prediction right, in the upper half; an SPRT
  stopped by H1 overstates the size a little. Reading: the PST stays free in later move-choice fits, `ringmp3` gives the
  weights of the next ring base. The held-out move choice (-0.14 .. -0.46 points) ranked it right but promised less than
  it gave. One time loss of `ringmp3` in 5542 games (not looked at; the known rate is 0 .. 2 per match). The running
  matches (`ringmc3s64`, `ringx`) are played on `ringmc3`'s weights: the plan is to take their results over without a repeat.
- `ringmc3-r100f-tc10` (started 2026-12-22, the user's go; MEMO, in the slot of `ringmc3-ringmc1-tc10`, which the user
  stops for it): `ringmc3` fast 8c49157 against `r100f` fast 70d731e, 10+0.1, hash 16, 1000 rounds (2000 games, fixed:
  the question is the distance to the HCE, as in S102), openings start 233981. Smoke on mini: 16 games, no time losses,
  both commits in the manifest (no reading). **Prediction** -20 +- 20. Basis: the chain S102 -86.2, S103 +42.4, S104
  +27.5, `ringmc3` against `ringmc1` +6.9 +- 7.0 (interim, 5398 games) sums to -9 +- 27; S103 and S104 are early H1
  stops (with 70 .. 80% of them real: -30 .. -23), and gains of ring against ring need not carry over to the HCE.
  Reading: above about -10 the ring eval becomes the main line, `ringScale` and the search margins next; below about
  -30 first the question what the rings still miss; between: open, with the user.
  **Result** (2026-12-22, S107, MEMO, 2000 games): **+1.2 +- 12.5** (nElo +1.5 +- 15.2), LOS 57.6%, W/D/L 678 / 651 / 671,
  pentanomial [111, 223, 325, 230, 111]. Prediction -20 +- 20 (-40 .. 0) too low, by a little. Reading: above -10, so by
  the rule the ring eval becomes the main line, `ringScale` and the search margins next. It shows level, not ahead: the
  95% range is about -11 .. +14. `r100f` does not have `j5spd2` (+3.4% nodes/s of the HCE), so the HCE of `rel100`
  is a little stronger than this opponent. One time loss of `ringmc3` in 2000 games (round 177): lost queen ending,
  living on the increment since long, 150 ms over on the move after a mated score; the HCE builds have the same now
  and then (0 .. 2 per match, `cke`, `r100c`, `simp9`), so nothing of the ring eval.
Ring scale (2026-12-22): `ringmc3s47` 875617d and `ringmc3s64` b1a4e26 (local) = `ringmc3` 8c49157 with `ringScale` 47 and
64 instead of 55 (/64): the same step (x0.86) to both sides, 64 = the fitted weights unscaled. The scale moves the eval
against the search margins only. Size measured with `TuneSGD -X` against the HCE (`TuneSGD-rel100`), on 137k positions of HCE
self-play (so10, sob10) and 80k of ring self-play (r1ab validation):

| scale | sigmoid k / k of the HCE (HCE games, ring games) | slope on the HCE eval, below 300 cp | RMS ratio at 0-100, 100-300, 300-1000 cp |
|---|---|---|---|
| 47 | 0.89, 0.76 | 0.76, 0.73 | 1.02, 0.78, 0.72 (HCE games) |
| 55 | 1.04, 0.89 | 0.89, 0.85 | 1.18, 0.91, 0.85 |
| 64 | 1.21, 1.04 | 1.03, 0.99 | 1.37, 1.06, 0.98 |

At 55 the ring eval is larger than the HCE on quiet positions and about 10 .. 15% smaller on decided ones; by k the match
is between 53 and 61, by the slope 62 .. 64. Checks: exact rescaling of `ringmc3`'s eval within the rounding (max 4 cp).
- `ringmc3s64-ringmc3-tc10` (started 2026-12-22, the user's go; MEMO): `ringmc3s64` fast b1a4e26 against `ringmc3`
  fast 8c49157, 10+0.1, hash 16, SPRT [0, 5], openings random order. **Prediction** +2 +- 10. Basis: the slope and the k on ring games
  say 64 is nearer to the scale the margins were tuned for, the k on HCE games says 55 is; a mixed
  signal, so a small step. Reading: H1 = 64 is the new base, a larger scale next; H0 = 55 stays unless 47 wins.
  **Result** (2026-12-23, S110, MEMO): H1 after 10906 games (24.1 h), LLR 2.95, **+5.9 +- 4.7** (nElo +8.2 +- 6.5), LOS
  99.3%, W/D/L 3149 / 4793 / 2964, pentanomial [350, 1279, 2071, 1342, 411]. Prediction right. 64 is the new value.
- `ringmc3s47-ringmc3-tc10` (played 2026-12-23, prepared 2026-12-22, the user's go; MEMO, the next free slot, after `ringx-ringspd-tc10` started first): `ringmc3s47` fast 875617d against
  `ringmc3` fast 8c49157, the same conditions. **Prediction** -6 +- 10 (all measures say it is too small). Reading: H1 = the
  margins want to be wider for the ring eval, the margins next; H0 with H0 for 64 = 55 is near the best scale, closed.
  **Result** (2026-12-23, S111, MEMO): H0 after 3072 games (6.7 h), LLR -2.95, **-10.0 +- 9.0** (nElo -13.6 +- 12.3), LOS
  1.5%, W/D/L 794 / 1396 / 882, pentanomial [124, 402, 543, 372, 95]. Prediction right.
  Both together: a parabola in log(scale) through -10.0, 0, +5.9 has its top near 74, only about 2 Elo above 64, and its
  place is very uncertain. By the rule of `ringmc3s64` one step more (74) is the next scale test, on `ringb2`.
- `ringx-ringspd-tc10` (started 2026-12-22 by the user; MEMO, before `ringmc3s47`): `ringx` fast b720bb7 (7 new terms:
  safe checks, pins to the king, discovered checks; TUNING-HISTORY 87) against `ringspd` fast c2b51f2 (`ringmc3` with the
  tables and the eval cache, the same eval), 10+0.1, hash 16, SPRT [0, 5], openings random order. **Prediction** +4 +- 10.
  Basis: held-out move choice -0.75% (about 10 Elo per 1%) less about 3.5% nodes/s (about 1 Elo per 1%); `chksm`, the same
  idea on the HCE, gave +2.0 timed. Reading: H1 = the terms go into the next ring base; H0 = they do not, and terms of this
  size (held-out gain under 1%) are not tried again at such a cost.
  **Result** (2026-12-23, S109, MEMO): H1 after 3174 games (7.1 h), LLR 2.98, **+14.4 +- 8.7** (nElo +19.9 +- 12.1), LOS
  99.9%, W/D/L 970 / 1365 / 839, pentanomial [99, 345, 589, 434, 120]; the summary names no time losses. At the upper edge of
  the prediction (-6 .. +14); an early H1 stop overstates the size. Reading: the 7 terms go into the next ring base. As in
  S108 the held-out move choice promised less than the match gave: on the ring eval "10 Elo per 1%" looks too low, so a
  held-out gain under 1% is worth a match when the cost is a few % nodes/s. Not played together with `ringmp3`'s PST yet.
Ring base `ringb1` 4efe9c1 (2026-12-23, the user's go): `ringx` b720bb7 merged with `ringmp3` a99e3ce, `ringXs` unchanged
(fitted on `ringmc3`, not refitted on `ringmp3`), scale 55. Checks: on 33124 positions with the same end game scale its
eval is `ringmp3` + (`ringx` - `ringmc3`) within 1 cp (the other 442: within 13 cp), colour flip 0 differences in 33566,
perft right on the 5 positions, perf nodes 8623248.
- `ringb1-r100f-tc10` (prepared 2026-12-23, the user's go; not played, replaced by `ringb2-r100f-tc10` after S110): `ringb1` fast 4efe9c1 against `r100f`
  fast 70d731e, 10+0.1, hash 16, 1000 rounds (2000 games, fixed: the question is the distance to the HCE, as in S107),
  openings random order. **Prediction** +25 +- 18. Basis: S107 +1.2 +- 12.5, S108 +9.7 and S109 +14.4 (early H1 stops, about 7
  and 10 of them counted), `ringspd` +16 .. +20% nodes/s on mini (about 1 Elo per 1%, about 12 counted: not measured on
  MEMO), less a little because gains rarely add up fully. `r100f` has neither an eval cache nor `j5spd2` (+3.4%): part
  of the gain is speed work the HCE could also get. Reading: above about +15 the ring eval is clearly ahead, the merge
  into `rel100` is put to the user; +5 .. +15: ahead by the speed alone perhaps, the scale and the margins first; below +5:
  the gains of ring against ring do not carry over to the HCE, look why before the next fit.
Ring base `ringb2` 33fd9a1 (2026-12-23): `ringb1` with `ringScale` 64, one constant changed. Checks: eval = `ringb1`'s
rescaled by 64/55 within the rounding (max 4.1 cp, 33566 positions), colour flip 0 differences in 33566, perft right on the 5
positions, perf nodes 8247663.
- `ringb2-r100f-tc10` (started 2026-12-23; MEMO, in place of `ringb1-r100f-tc10`): `ringb2` fast 33fd9a1 against `r100f` fast
  70d731e, the same conditions (2000 games, fixed, 10+0.1, hash 16, random order). **Prediction** +29 +- 18: that of
  `ringb1` plus about 4 of S110's +5.9. The same reading.
  **Result** (2026-12-23, S114, MEMO): 2000 games (4.7 h), **+46.0 +- 12.3** (nElo +57.8 +- 15.2), LOS 100%, W/D/L 814 / 635
  / 551, pentanomial [67, 171, 350, 256, 156]; the summary names no time losses. At the upper edge of the prediction
  (+11 .. +47). Against S107 (`ringmc3`, the same opponent and conditions) +44.8 +- 17.5, where the single steps S108 .. S110
  sum to +30 and the speed was expected to give about 12: so no sign of the usual loss when gains are added. How much is
  speed and how much is eval is not separated. Reading by the rule: clearly ahead, the merge is put to the user.
  Merged into `rel100` 2026-12-23 (the user's decision): only the identity and the comment at `ringScale` differ from `ringb2`;
  perf nodes 8247663 as `ringb2`, perft right on the 5 positions, no compiler warnings.
- `ringb2s74-ringb2-tc10` (started 2026-12-23, the user's go; MEMO, the second slot): `ringb2s74` fast 268189e (`ringb2` with
  `ringScale` 74, the same step x1.16 as 55 -> 64) against `ringb2` fast 33fd9a1, 10+0.1, hash 16, SPRT [0, 5], openings
  random order. **Prediction** +1 +- 8, undecided or H0 more likely than H1. Basis: the parabola of S110 and S111 gives
  about +2; the slope on the HCE eval (0.99 .. 1.03 at 64) says 64 already fits the margins. Reading: H1 = 74 is the new
  value, one step more; H0 = 64 stays, the scale is closed, the search margins next; near 0 after about 10000 games = as H0.
  Checks: eval = `ringb2`'s rescaled by 74/64 within the rounding (max 4.1 cp, 33566 positions), colour flip 0 differences,
  perft right on the 5 positions, perf nodes 7256299.
  **Result** (2026-12-23, S115, MEMO): H0 after 2294 games (5.1 h), LLR -2.98, **-12.0 +- 9.7** (nElo -17.6 +- 14.2), LOS
  0.8%, W/D/L 555 / 1105 / 634, pentanomial [80, 283, 468, 268, 48]; no time losses named. Below the prediction's range, but
  an early H0 stop overstates the loss; H0 was the expected side. Reading by the rule: 64 stays, the scale is closed; the
  optimum is between 55 and 74, a finer step would not show in a match.
- `ringb2-r100f-tc60` (2026-12-23, the user's go; MEMO, both slots): `ringb2` fast 33fd9a1 against `r100f` fast 70d731e, 60+1,
  hash 64, 500 rounds (1000 games, fixed, read once at the end), concurrency 8, openings random order. Question: does the
  gain of S114 hold at the target time control? **Prediction** +32 +- 18. Basis: +46.0 +- 12.3 at 10+0.1 (S114); the speed
  part should weigh less with longer time and more draws compress the scale; the eval part should hold. Error of the match
  about +-14. Reading: lower bound above 0 = the ring eval is confirmed at 60+1; not clear of 0 = the gain shrinks a lot
  with time, the gauntlet decides; below 0 = look for what goes wrong at depth before more ring work.
  **Result** (2026-12-24, S116, MEMO): **+35.9 +- 16.2** (nElo +48.3 +- 21.5), LOS 100%, 55.15%, W/D/L 331 / 441 / 228,
  pentanomial [27, 100, 169, 151, 53], 8.5 h; no time losses named. Prediction right. Reading by the rule: the ring eval
  is confirmed at 60+1. Against S114 (+46.0 +- 12.3) the difference is -10 +- 20: no shrinking shown, none excluded.

### Next ring fit: data, limits, checks (status: 1, 2 and 4 done, `ringb5` adopted and merged, S130 .. S132, S136, S137; the three checks done, S125)
Why: the fit left weights that were plainly wrong (passers against pawns only, two pawn cells), found by chance. Two different causes:
- Too few rows: `r3OFw2_3` 21 rows, `r3OPh2_3` 35. More data helps.
- The form: `r3Pm3_0` had 9299 rows and 14292 leaves. One mid weight, linear in the phase, had to fit one minor piece (owner scores 0.83) and
  rooks or queens (0.99 .. 1.00), and results near 1 say nothing about the size. More of the same data gives the same weight.
Support of the 815 features in the fit's data (956502 Texel rows, 2203555 move-choice leaves; `rare.py`): 25 never occur, 49 have under
1000 Texel rows. By a reading of the definitions the 25 are nearly all impossible, never evaluated (in check, e.g. the king attacks a
queen) or reference cells; a real case is `r3OAh2_2` (a pawn on the 5th, two own ones ahead on its file). Of the 49, 26 are
attacks on pieces (`r4T*`: e.g. mover's queen on an undefended queen 20 rows, knight on queen 52): the training positions are quiet, but the search asks
the static eval at such nodes, too (futility, RFP, null move). More self-play data of the same kind will not bring them.

Ideas, in the expected order of use:
1. Move-choice roots from won endings (Stockfish's move as the teacher): it still teaches where the result is always 1.
   Today about 1% of the roots have an |eval| over 400 (S129). In won positions many moves are equally good: weigh the moves by
   Stockfish's scores (MultiPV) instead of one best move, or keep only roots with a clear best move.
2. A limit for rare weights: `--htau` bounds the RMS of a weight's contribution over all rows, so a rare weight is almost free. Bound
   its effect in the rows where it occurs (prior sd in cp per active row, tighter with fewer rows).
3. Composed positions for the rare weights (the user's question): possible, by changing real positions rather than inventing them: move, add
   or swap one piece until the feature is active; keep legal positions, not in check, |Stockfish score| under about 400. Label: Stockfish's
   score and its move, or results of short play-outs from there; not the result of the game the position came from. Limits:
   - only features the search can meet; for impossible ones fix the weight at 0 and leave the feature out of the fit
   - vary everything else (many source games, both colours, phases), or the weight learns the common background of the composed set
   - a small share, as a source of its own (own offset), with its own held-out part; the natural positions still set the common weights
   - for the attacks on pieces: positions after a capture or threat from real searches are natural and may be enough (sample the nodes
     where RFP, futility and null move ask the eval, instead of quiet leaves)
4. More positions: `ring1-a`, `ring1-b` have 2.6M, the fit used 0.96M.
   Mirrored positions (left/right) are no substitute: only the PST sees the side, and a symmetric PST is worse (S129); at most a soft
   penalty on its left/right part as a rider in the next fit.
5. The form: tiny hidden layers for passers and king safety (the user's idea of 2026-12-21) can hold "one minor piece" as a case
   of its own; there more data pays most.
Check after every fit. The user: checks for single patterns (as the safe push of S124) get too specific, nobody can invent one for
everything that can go wrong. So general ones, which name the suspects themselves:
- Support against effect: for every weight the rows behind it and its largest effect (cp) on real positions; few rows and a large effect =
  suspect. No chess knowledge needed; it finds both pawn cells, but not `r3Pm3_0` (enough rows).
- Disagreement: new eval against references (the eval before, the HCE, Stockfish) on some 100k varied positions, endings
  included; sort by difference, and look which features are over-represented at the top. This is how S123 found the passers.
- Moves: for the legal moves of real positions the change of the static eval against Stockfish's change; group the worst by the feature that
  moved most. It would have found the 5th -> 6th push without anyone thinking of it.
A found case can then become a fixed test (as the push test), so that it does not come back.
The three checks run on `ringb4` (2026-12-25, S125): no second gross fault. Small tendencies confirmed on other positions: king attack too
strong and mobility too weak with 3 pieces on the board, pawn cells about 20% too large with 5 .. 11 pieces. How to use the checks: the
support check per position, not per weight (features are sums of others); evals compared only with their own best multiplier; a
tendency counts when Stockfish and the results agree and it holds on the other half. Attacks of and on queens are the
least determined part after a move: supports idea 3 (positions from real search nodes).
Done 2026-12-25 (S130): 1 (60k ending roots, all moves scored by Stockfish) and 2 (ridge per active row), with a fit that takes minutes. Held out against
`ringb4`: results -0.10%, move choice -0.17 .. -0.36%, endings -0.68%; about 1 .. 3 Elo, no match of its own. 3 is less urgent: the
rare attack weights are right as they are (shrunk, the choice among quiet moves gets 3% worse).
4 done (S131): all 1.90M rows; with the move choice at weight 2.2 instead of 3 every held-out measure gains: results -0.66%, move choice -0.09 .. -0.29%,
endings -0.72% against `ringb4`; a rough guess +3 .. +10 Elo. Between 1.5 and 3 the choice is about flat by the old matches.
Built on the user's go: `ringb5` f957148 (from `ringb4`, local, S132). Match `ringb5-ringb4-tc10` (started 2026-12-25, MEMO):
`ringb5` fast f957148 against `ringb4` fast 498027b, 10+0.1, hash 16, SPRT [0, 5], openings random order.
**Prediction** (before the start): +6 +- 8, H1 more likely than not. Basis: results -0.66%, move choice -0.2% (mean) held out, by the rates of
S131 about +10, less for the several settings compared on the same data.
Rule: H1 = adopted (merged on the user's request; it contains `ringb4`'s weights change, so if `ringb4` loses to `ringb3`, first a look at both
together); H0 = rejected. Refit (minutes) if `rimb` changes the base.
**Result** (2026-12-26, S136): H1 after 4102 games, +11.8 +- 7.8, LOS 99.85%; prediction right. Adopted by the rule, merged into
`rel100` the same day (S137). `ringb4-ringb3-tc10` ended the same day: H1, +0.6 +- 4.5 (S144), closed.
Scripts so far: `C:\Learn\Tune\ringdata\tame` (`rare.py`, `push.py`, `cmp.py`), `C:\Learn\Data\measurements\search\ringmax` (`real.py`).

### Pawn structure and pieces on top of the ring eval (status: screened, nothing for a match; a closedness factor as a rider, S148)
The user (2026-12-30): what does the ring eval miss of bad bishop, open / closed positions, backward pawns, pawn chains? Reading of the code: the pawn cells
hold most of the pawn structure (backward, defended, blocked by a pawn, contact), but as a sum; the relation of pawns and pieces is missing: nothing knows the
colour of the pawns next to a bishop, nor how closed the position is. The HCE had bad bishop, backward on an open file and own piece before a pawn; each
alone was worth nothing in the fits, but nine small terms with these three gone cost -10.9 +- 8.2 at 10k (finding 81).
Screen: 28 features in 5 groups (`C:\Learn\Tune\ringdata\pstruc`, `pf.py`), only their weights free, from 0, on top of `ringb5`, data and mix of S131
(results 1.90M rows, move choice x 2.2 with endings), judged on the held-out sets.
Expected (before the fit; mean of T1 and T3 / results): bad bishop -0.10 / -0.05%, closedness -0.10 / -0.10%, own or enemy piece before a pawn -0.08 / -0.03%, backward or
isolated on a half-open file and space -0.10 / -0.05%, chains (base, head, direction) -0.04 / -0.02%, all -0.35 / -0.20%.
Rule: a group stays with at least -0.05% on the mean of T1 and T3 and results not worse than +0.05%; all kept groups together at least -0.20%: a branch and a
match at 10+0.1 on the user's go (for scale: 7 terms with -0.75% gave +14.4 at 3.5% fewer nodes/s, S109). Less: the user decides, as finding 81
shows that the fits can miss such terms.
**Result** (2026-12-30, S148): no group passes. All 28 features: results -0.16%, mean of T1 and T3 +0.03% (expected -0.20, -0.35: too optimistic). The best
group, a piece before a pawn, -0.04 / -0.02%. Control: the 7 known terms of `ringx` fitted back the same way give -1.0% on the move choice, so the method sees
what is worth something. Side finding: the eval is too large in closed positions, best multiplier 0.93, 0.88, 0.83 with 2, 3, 4+ locked pawn pairs.
Next: no branch for the terms. The factor by locked pairs only as a rider of the next eval candidate (2+ pairs in 13% of the positions, under 1 Elo expected; a
scale has lost in play before, finding 56, so with its own switch).
Review when: training data with many closed positions, or a nonlinear eval part (hidden layer) which can hold such pairs by itself.

### Correction terms for the linear ring eval (status: 1 + 2 rejected in this form, 10k -4.6 +- 5.0, S126, S127, S134)
The user's idea: a linear form is too simple for most terms; correct it with terms which act only in the most distorted regions.
Reading: at the level of the groups the distortion is mostly in the material, not in the single terms. Ranking:
1. Exchange values: one value (mid = end) for each true exchange (queen v rook, queen v minor, queen v two rooks, queen v rook + minor, rook v
   minor, rook v two minors), a table lookup by the piece differences. Results -0.38%, move choice level.
2. Queens off: material and PST x 1.05 without queens. Results -0.11%, move choice -0.06%. Together with 1: -0.30% / -0.11 .. -0.14%.
3. Rook endings: passers and pawn cells a little more; a cap on safe checks and pins. Small, only as riders.
Not: a scale per material class (move choice +1.5% and more).
Expected for 1 + 2: +1 .. +4 Elo (about 10 Elo per 1% move choice, 8 .. 15 per 1% results, both rough), nearly no time.
Built 2026-12-25 on the user's go: `rimb` 25d3e0c (local, S127), parameters `epNoQ`, `epX..`, piece values not refitted (worse).
10k screen `rimb-10k` (prepared 2026-12-25, MEMO): `rimb-on.cfg` against `rimb-off.cfg` (= `rel100`), SelfPlay `rimb`, 12800 games at 10k nodes,
openings 0-6399. **Prediction** (before the start): +2 +- 5. Rule as always: above +5 SPRT [0, 5] at 10+0.1, +2 .. +5 the user decides, below +2 closed.
Result (2026-12-25, S134): -4.6 +- 5.0, closed. Better results with level move choice did not become Elo.
Review when: a correction term gains clearly in move choice, not only in results. Open: the same screen inside the groups (single weights; king
attack by the attacker's queen).

### Search margins for the ring eval (status: done, moving bonus 78 adopted, all others closed at the compiled values, S113, S117 .. S122, S128)
Now (2026-12-24, the user's choice as the next work): the margins compared with the static eval were tuned for the HCE. Their
common level is settled: the ring scale matches (47, 55, 64, 74: S110, S111, S115) rescale the whole eval, which is the same as all
margins together (except piece values in SEE and QS delta). Open is each margin against the others.
Measured: futility tail as with the HCE (S113); RFP at d1 clearly riskier, 19.8% wrong against 9.1% (S117); d2 .. d4 about equal.
Forms (configs, no code; base `ringb2` 33fd9a1 = `rel100`'s engine then, perf nodes 8247663):
- R50: `epRFut1` 50 (now 35), the HCE's risk at d1; nodes +3.7%.
- F16: `epFutil1` 16, `epFutil2` 32 (now 24, 48); nodes -3.2%. Under the HCE +3.0 +- 5.0 at 10k (S82), nothing on top of RFP R (S83).
10k screens `rmarg-R50-10k`, `rmarg-F16-10k` (prepared 2026-12-24, MEMO slots 1 and 2): SelfPlay `ringb2` 33fd9a1 (normal build),
`rmarg-R50.cfg` and `rmarg-F16.cfg` each against `rmarg-off.cfg` (`epRFut1` 35, the compiled value), 4 shards x 1600 pairs = 12800
games each at 10k nodes, openings 0-6399 as S82 .. S90.
**Predictions** (before the start): R50 -1 +- 5, F16 +2 +- 5. Basis: at d1, d2 the margins acted by their nodes under the HCE
(narrower gained, wider lost: L -13.2 for +10.8% nodes, S81), which gives R50 about -4; the doubled risk speaks for it, about +3.
F16: its nodes give about +3, S83 says less beside the narrow RFP.
Rule: above +5 an SPRT [0, 5] at 10+0.1 against `ringb2`; +2 .. +5 the user decides; below +2 closed. If R50 loses clearly (below
-5), the direction is the other one: `epRFut1` 25 next.
**Result** (2026-12-24, S118): R50 **-0.3 +- 5.0**, F16 **-2.3 +- 5.0**; predictions right. Both closed, the compiled values stay.
Open, needs code (constants today): null move trigger (-60 cp), QS delta margin (100 cp); measured in S122. By config: the
moving bonus (`epMovingMid`, `epMovingEnd`, 156), the cause of the d1 effect (S119;
an eval change; the move-choice yardstick cannot see it, it is the same for all moves of a position, so no fit of the ring
weights has touched it: only games or the Texel loss judge it).
10k screens `tempo-T78-10k`, `tempo-T234-10k` (prepared 2026-12-24, the user's go; MEMO slots 1 and 2): both bonuses at 78 and at
234 (`tempo-T78.cfg`, `tempo-T234.cfg`) against `tempo-off.cfg` (156, the compiled value), SelfPlay `ringb2` 33fd9a1, 4 shards x
1600 pairs = 12800 games each at 10k nodes, openings 0-6399.
**Predictions** (before the start): T78 +3 +- 5, T234 -6 +- 5. Basis: nodes -3.4% and +7.5%, and the odd / even swing smaller and
larger (S119); against T78: S118 says the d1 risk itself costs little.
Rule: T78 above +5 an SPRT [0, 5] at 10+0.1 against `ringb2`; +2 .. +5 the user decides (104, with the fewest nodes, is the
other candidate); below +2 closed, unless T234 is above +5: then the same rule for it. The parabola through the three points
gives the value to play next.
**Result** (2026-12-24, S120): T78 **+7.5 +- 5.0**, T234 **-23.7 +- 5.1**; T78 as predicted, T234 worse. Top of the parabola at 81
(95% 19 .. 108), so 78 is the value to play.
SPRT `ringb2-t78-ringb2-tc10` (prepared 2026-12-24, MEMO): `ringb2` fast 33fd9a1 with `-p epMovingMid=78,epMovingEnd=78` (player
`ringb2-t78`) against `ringb2`, same binary, 10+0.1, hash 16, [0, 5], openings random order.
**Prediction** (before the start): +3 +- 8. Basis: +7.5 at 10k, less when timed (S98, S100: 10k gains under +10 were lost at
10+0.1); for it, no speed price and fewer nodes; the odd / even swing it damps matters less at depth 10 than at 6.6.
Rule: H1 = adopted (an eval change, 10+0.1 decides): compiled in on a branch with its own identity, then merged on the user's
request. H0 = the bonus stays 156, closed.
**Result** (2026-12-25, S121): given up at 13800 games without a decision, **+2.2 +- 4.2** (LOS 85%); prediction right. Adopted by
the user as an exception to the rule: probably about +2, not proven, no price in speed or code. Branch `ringb3` 7b54f15 (78
compiled in, perf nodes 8385174), merged into `rel100` on 2026-12-25; the base of the next margin screens.
Null move trigger and QS delta margin (2026-12-25, S122; branch `nqpar` c39e2d7, `epNulTrig` -60, `epQsDelta` 100, both without
games): not the ring eval's problem, but the trigger -60 only wastes null moves (below beta they fail high in 0% at d2 .. d4, 1 ..
3% at d5, d6). `epNulTrig` 0: nodes -2.2%. `epQsDelta` 50: nodes -1.9% (not significant), risk a little over the HCE's.
10k screens `nqpar-N0-10k` (`nqpar-N0.cfg`, `epNulTrig` 0) and `nqpar-Q50-10k` (`nqpar-Q50.cfg`, `epQsDelta` 50), prepared
2026-12-25 on the user's go, MEMO slots 1 and 2, each against `nqpar-off.cfg` (compiled values), SelfPlay `nqpar` c39e2d7 (normal
build), 4 shards x 1600 pairs = 12800 games each at 10k nodes, openings 0-6399.
**Predictions** (before the start): N0 +3 +- 5, Q50 0 +- 5. Basis: N0 saves 2.2% nodes and gives up almost no cuts; against it the
lost threat killer of the failed null moves. Q50: about 2% fewer nodes against a wrong cut in 7.1 instead of 4.7%.
Rule, as for the other screens: above +5 an SPRT [0, 5] at 10+0.1; +2 .. +5 the user decides; below +2 closed.
**Result** (2026-12-25, S128): N0 **-0.7 +- 5.0**, Q50 **+0.2 +- 5.0**; predictions right. Both closed, the compiled values stay.
With them the block is done. Review when: the eval changes its scale or its error near the horizon clearly.
The aspiration window falls away: it is off in the code
(`useAspirWin`, S60, block "Aspiration windows" of 0.9.0).

### Move-choice yardstick (status: open, the yardstick of the eval work; 72; SF shift merged 75 c; `chks` +11.6 76; `chksm` +2.0 at 10+0.1, 76 c; `j5` merged 77 d)
2026-12-10 (user's choice among the proposals of the method review of the same day: the eval seems at a local minimum
while many HCE engines are hundreds of Elo stronger). Why: the Texel test loss gates changes it cannot resolve. Elo per
1% of loss varies by more than 10 x (`r2-both` -0.39% gave +6.8 at 10k, 34; `sctab` -0.87% gave -15.6, 56; detuned
+0.76% gave -7.4, 48), every feature test of 41 .. 69 landed between -0.01 and -0.5% with a noise floor of about
+-0.15% (55), and the loss rewards absolute prediction (scales: 53, 54, 56) where play needs the order of sibling moves.
An older attempt at move choice: `Main/MMTO.hs` (2015, disabled in the cabal; reference moves, 1-ply + QS per move, an
ASA optimizer), outcome not recorded; this time a yardstick first, a fit only if it ranks like play.
Yardstick (MCY): for a root and a teacher move, the leaves of all legal moves (SelfPlay `--move-leaves`, branch `mcy`
587c90f, local: per move the root search restricted to it, depth 1, the leaf where the PV's static eval was taken, as
in the Origin line; search untouched, perf nodes 9859234), each candidate's eval of these leaves (`TuneSGD -X -c`,
the exact eval, the engine's own rounds to 4 cp), value of a move = its leaf eval from the root mover's side; loss =
cross entropy of the teacher's move under a softmax of the values / T, T fitted per candidate; also the top-1
agreement. Teachers in the `bsw` gauntlet (67, the compiled `r100b` side, 4000 games, never in a fit): T3 the
opponents' moves (MagicTree, GreKo, Pluto, Cadence, about +130 Elo above `r100b`), independent of our eval, the
primary; T1 `r100b`'s own moves, secondary: it favours evals close to `r100b`, so every candidate built on it (sctab,
det, bs5, evcomb) tends to look worse on T1. Roots: every 4th search / opponent move, not in check, 2+ legal
moves, |score| <= 400 (T1 own root score, T3 the opponent's), deduplicated: T1 56.8k, T3 38.7k, about 30 moves each.
Texel on the same games for the comparison: the joined leaves `uw1`, `uw2` (227k), offset and scale per opponent run,
fitted on one half of the games and measured on the other, both ways. Paired changes against the base in % of the base
loss, 95% by a bootstrap over games. Tools BarbarossaTuning branch `mcy` (`mcy_roots.py`, `mcy_leaves.py`,
`mcy_texel.py`, `mcy_eval.py`); work folder `C:\Learn\Tune\mcy-data` (roots, leaves, exports, `cands.csv`,
`pairs.csv`).
Validation set: 33 candidate evals in 35 pairs with Elo measured in play (TUNING-HISTORY 25 .. 67): 1000 nodes with
the search of `nopr` (7: pst40, pst40-pos, self-pst, self-both, sp-tuned, sp-pst, sp-both), 1000 nodes (5: pstf, clin,
cpow, det2, det4), 10k nodes (17: pstf, clin, cpow, K20, K40, r4, w5, w15, esimp, det2, det4, sctab and its 4 parts),
timed (4: pstf, clin, w5, bs5), w5 - r4 (derived) and `evcomb` (running, 70). Every pair on one build (its base
config checked: identical evals on 3.9k leaves). Left out: `r2-both` (34; the deployed `fold` build matches neither its
base nor it), `scale-pow` and `scale-cap-lin` (their tables were build defaults of that time).
Smoke (500 T1 roots, before this entry): agreement 36.7%, T 46 cp; the sctab table +0.97% (+0.07 .. +1.76) on T1, the
sign of play, but on T1.
Prediction (2026-12-10, before the full run): agreement T1 35 .. 40%, T3 30 .. 35%; changes of 0.1 .. 1% for the 10k
pairs, 1 .. 3% for pstf and self-both. 10k regime: Spearman of the T3 change with the Elo about -0.5, Texel on the same
games about -0.3. Named pairs right on T3 (a worse loss where play lost): sctab 0.6, bs5 0.6, w5 better than r4 0.65.
Rule met: 0.3.
Rule: MCY on T3 becomes the screen of eval candidates before play (the Texel loss stays for fitting and for catching
damage) if (a) 80%+ of the signs on the clear pairs (|Elo| > error) are right, over all regimes; (b) its Spearman in the
10k regime is more negative than Texel's on the same games; (c) at least 2 of sctab, bs5, w5 - r4 are right. Only (b):
a second look next to the Texel loss. Otherwise closed. The `evcomb` change was meant to be read before its match
ended; the match ended first (-6.0, 70), so `evcomb` is one more played pair, not a blind prediction.
Then, if adopted: the features of 69 screened by MCY; a fit on the move choice (the export is linear in the weights, so
the gradient of the cross entropy comes from the feature columns; MCY + Texel jointly); a deeper own search as a third
teacher (T2).
Result (2026-12-10, finding 72): agreement T1 37.1%, T3 30.2%. 10k regime Spearman / Pearson: T3 -0.57 / -0.68, T1
-0.64 / -0.78, Texel on the same games -0.54 / -0.20. Signs on the 20 clear pairs: T3 15, T1 16, Texel 14. Named: sctab
+0.93% (Texel -0.21%), bs5 +0.86% (Texel -1.03%), w5 - r4 -0.31%: 3 of 3 right. Misses of T3: the new scaling (clin,
r4 +10.6 at 10k, MCY +0.17 / +0.32%), evcomb (-6.0, MCY -0.32%), pst40-pos, sp-tuned. Prediction: agreement right,
Spearman of T3 right, Texel's -0.3 wrong (-0.54), named pairs right, rule met 0.3: not met. Rule: (a) 75%, missed by one
pair; (b) met within noise; (c) met. So: a second look next to the Texel loss, not the screen. Post hoc, to check on the
next candidates: "Texel better and T3 not worse" passes w5, w15, esimp, sp-both and evcomb, rejects sctab (all parts),
bs5, det, cpow and also clin, r4. The capture moves show the trade errors (sctab +2.9%, bs5 +4.1% on T3). Next, if
pursued: T2 (deep own search on the opponents' positions) as a teacher without either home bias; the MCY gradient in
the fit. The `mcy` branches (SelfPlay `--move-leaves`, the tools) stay local until the user decides.
Fit on move choice + Texel (2026-12-10, the user's choice after 72; written before the fit). Objective L = Ltex / Ltex0
+ lam Lmcy / Lmcy0, both relative to the compiled eval: Ltex the plain weight refit of 40 (benchmark, offset and k per
source, PST fixed), Lmcy the cross entropy of `r100b`'s own move (its search in the benchmark games at 10+0.1 and 20+0.2,
about depth 10) under softmax(leaf eval / T) on 153k roots of the same games (every 12th search, about 4.6M leaves),
T free. All 80 HCE weights free, lam path 0 (= F0 of 71), 0.1, 0.3, 1, 3, 10. Judged on games not in the fit: the
benchmark test half (Texel), the `bsw` games (Texel on their leaves, MCY with T1 and T3). Expectation: lam 0 gives F0
(test -0.08%); with lam > 0 the training cross entropy falls 1 .. 3%, bsw T1 -0.5 .. -2%, T3 less (-0.2 .. -1%); the
Texel test costs grow with lam, about +0.1 .. +0.3% at lam 1. Candidate: the largest lam with bsw T1 and T3 better and
the benchmark Texel test no worse than +0.15% (the joint screen of 72); then a prediction and a match at 10k nodes.
Fit result (2026-12-10, `C:\Learn\Tune\mcy-data\fit1`): lam 0 = F0 (test -0.083%). For lam 0.1 / 0.3 / 1 / 3 / 10:
benchmark Texel test -0.08 / -0.05 / +0.22 / +0.91 / +1.94%; move choice training -0.04 / -0.35 / -0.90 / -1.35 / -1.57%;
bsw T1 -0.11 / -0.36 / -0.68 / -1.09 / -1.35%, T3 -0.33 / -0.54 / -0.82 / -1.14 / -1.33%, bsw Texel -0.75 / -0.70 / -0.73
/ -0.40 / +0.20%. The agreement hardly moves (T1 36.8 .. 37.1%, T3 30.2 .. 30.6%): the gain is in the order of the other
moves more than in the top choice. Against the expectation: the training cross entropy fell less (-0.9% at lam 1), bsw
T1 and the Texel cost as expected, T3 more. Candidate by the rule: lam 0.3 (`hvar\cand\mcyfit-l03.cfg`; lam 1 costs
+0.22% on the Texel test). Its main changes against the compiled weights (F0 in brackets): ewKingThreat mid -170 -> -236
(-331), ewRookConn mid 13 -> 47 (20), ewRookHOpen mid 82 -> 101 (80), ewRookKingRank end 154 -> 104 (121), mobility mid
N 76 -> 86, R 40 -> 52, Q 19 -> 35 (31), ewMobilityQueen end 40 -> 14 (21), ewIsolPawns mid -59 -> -91 (-82),
ewBishopPair mid 227 -> 307 (300), ewAdvPawn6 mid -414 -> -314 (-369), ewPawnBlockP end -151 -> -239 (-250). Engine
check: the config through `TuneSGD -X` gives the fit's numbers (bsw T1 -0.361, T3 -0.544%); against F0 the move-choice
part is T1 -0.45, T3 -0.38% for +0.08% Texel on the bsw games.
Run `mcyfit-l03-10k` (MEMO slot 1): SelfPlay `mcy` 587c90f (rel100 d575502 + the leaf mode; play unchanged),
`mcyfit-l03.cfg` against `mcyfit-off.cfg` (the compiled weights), 12800 games at 10k nodes, openings 0-6399, with data.
Smoke 80 games on mini: normal.
Prediction (2026-12-10, before the run): +4 +- 6. Basis: it passes the joint screen of 72 (Texel -0.05% benchmark,
-0.70% bsw; both teachers better), which at 10k passed four candidates that won and one that lost (evcomb); but it is
fitted to both yardsticks, so their record overstates it, and pairs with both teachers better include pst40-pos (-11.7
at 1000 nodes). Then: above +5, an SPRT at 10+0.1 [0, 5] against `r100c` with the config, and lam 0.3 against lam 0 at
10k nodes (the move choice or the refit); 0 .. +5, lam 1 at 10k nodes (a larger step the same way) decides; below 0,
the move-choice fit on these roots is closed (a deeper teacher or more roots before another try).
Learning curve (2026-12-10, while the run plays; the prediction stays): the fit on 1/4 (38k roots, 9.4k games), 1/2
and all of the roots, subsets by game, two disjoint ones each. The held-out numbers are the same within the noise of
the subsets: lam 0.3 bsw T1 -0.29 / -0.35% (quarters), -0.33 / -0.36% (halves), -0.36% (all), T3 -0.43 .. -0.58%,
benchmark Texel test -0.04 .. -0.05%; lam 1 the same. Weight noise (RMS difference of the weight changes between
disjoint subsets): quarters 6.4, halves 3.8 units at lam 0.3 (the move-choice part of the change 15.9, correlation
between halves 0.98), so about 1.9 units for all roots; noisiest ewKingThreat mid / end (trade off against each
other). The roots are not the limit for these 80 weights: more roots would not change the candidate; if the fit wins,
the next steps are a deeper teacher or more freedom (PST, new terms; about 10x more values per root, the curve to be
repeated then). BarbarossaTuning `mcy` 884ba35 (`mcy_fit.py --mcy-games`, `mcy_lc_compare.py`).
Stockfish as the teacher (the user's proposal, 2026-12-10; written before the results). Only its move, not its
score (unlike findings 16-19: SF scores as Texel labels lost -22 Elo through the en-prise group); the leaves stay
Barbarossa's. Stockfish 18 at 100k nodes, one thread, fresh hash per root (median depth 15). Probe on 1198 training
roots: the move at 100k = the move at 1M nodes in 74% (30k 67%, 300k 83%), = Barbarossa's own move in 46% at every
limit from 100k. Scored: the 153k training roots and the 95k bsw roots (`mcy_sf_teacher.py`, kind `sf`). Steps and
expectations: (1) yardstick: the CE of Stockfish's move on the bsw roots against the 35 played pairs (as 72):
Spearman at 10k about -0.6 (T1 -0.64, T3 -0.57); clearly better than both (-0.75 or lower) would make it the
yardstick's teacher. Agreement of the compiled eval with Stockfish's move about 31% (T1 37%, T3 30%). (2) Fit as
`mcyfit` with Stockfish's move on the training roots, lam path 0 .. 10: at lam 1 the training CE -0.7 .. -1.2%, bsw sf
-0.5 .. -1%, t3 as with the own teacher (-0.5 .. -0.8%), t1 less (-0.2 .. -0.5%: the home bias is gone); Texel costs
as before. Watch the en-prise and Wep weights (the group of the SF-score loss): large moves there are a warning.
Candidate: the largest lam with sf, t1 and t3 better on bsw and the Texel test no worse than +0.15%; its match at
10k nodes waits for `mcyfit-l03-10k` (MEMO slot 1), then the two are compared directly.
Result `mcyfit-l03-10k` (2026-12-11): -4.8 +- 5.1 (finding 73; prediction +4 +- 6 wrong). By the rule the fit with the
own teacher is closed. Consequences for the Stockfish teacher: its yardstick numbers on bsw cannot screen a candidate
fitted to them; the result does not separate the plain refit F0 from the move-choice shift, and both fits share F0.
Stockfish teacher, results (2026-12-11; scored 248k roots in 1.7 h on mini, 6 processes). (1) Yardstick: Stockfish's
move = the bsw teachers' in 48.5% (T1 47.0%, T3 50.6%); the compiled eval agrees with it in 29.4% (expected 31%); 10k
Spearman / Pearson -0.65 / -0.63 (T1 -0.64 / -0.78, T3 -0.57 / -0.68), clear signs 14 of 20 (T1 16): as expected,
not better than T1, so it does not become the yardstick's teacher. (2) Fit (`C:\Learn\Tune\mcy-data\fit-sf`): lam
0.1 / 0.3 / 1 / 3: benchmark Texel test -0.07 / -0.03 / +0.22 / +1.00%, bsw sf -0.23 / -0.35 / -0.64 / -1.00%, t1
-0.07 / -0.19 / -0.51 / -0.84%, t3 -0.32 / -0.46 / -0.79 / -1.24%; candidate by the rule lam 0.3. Its move-choice shift
(lam minus lam 0) points as the own teacher's: correlation +0.96 (lam 0.3 and 1), RMS 9.9 against 15.9 at lam 0.3; the
en-prise / Wep group moves little (lam 1: ewEnpEnPrise mid -19, ewWepTotal mid -19). So the shift is a property of
what the leaves need, not of the teacher, and the Stockfish candidate (F0 + 0.6 x the lost shift) would replay
`mcyfit-l03` (held out it is nearly the same: Texel test +0.006 / +0.000%, t3 -0.46 / -0.54%). Not played.
Held-out numbers of the parts (weights rounded, offsets and k refitted; % against compiled; Texel sel / test, bsw
Texel, sf, t1, t3): F0 -0.19 / -0.05, -0.78, -0.10, +0.09, -0.17; own shift 0.3 alone +0.10 / +0.08, +0.04, -0.23,
-0.36, -0.30; Stockfish shift 1 alone (RMS 25) +0.32 / +0.31, -0.03, -0.57, -0.63, -0.67. The open question is which
part lost: F0 (the refit shared with `evcomb`) or the move-choice shift; a match of one part alone answers it.
Tools: BarbarossaTuning `mcy` 74a2f07 (`mcy_sf_teacher.py`, `mcy_judge_sets.py`, index options of `mcy_fit.py` and
`mcy_eval.py`); Stockfish's moves, the root files and the reports backed up in `C:\Learn\Data\results\fits\mcy`.
Run `mcysf-s1-10k` (the user's go, 2026-12-11; MEMO slot 1): the compiled weights + the Stockfish shift at lam 1
(`hvar\cand\mcysf-s1.cfg`: 67 of 80 weights changed, RMS 25; largest ewKingThreat mid -170 -> -24 (the fits at high
lam go there too: own lam 10 -7; the noisiest weight), ewAdvPawn6 mid -414 -> -318, ewKingThreat end 268 -> 199,
ewRookConn mid 13 -> 52, ewRookHOpen mid 82 -> 119, ewRookKingRank end 154 -> 117, ewAdvPawn5 mid -177 -> -140),
against `mcyfit-off.cfg` (compiled), SelfPlay `mcy` 587c90f, 12800 games at 10k nodes, openings 0-6399 (as `evcomb`
and `mcyfit`), with data. Engine check: the config through `TuneSGD -X` gives the numbers above (bsw sf -0.570, t1
-0.636, t3 -0.669%, Texel -0.027%). Smoke 80 games on mini: normal.
Prediction (2026-12-11, before the run): -2 +- 6. Basis: the shift is real (the same from both teachers, 0.96, and
from disjoint halves of the roots, 0.98) and the move choice ranks unfitted candidates about like Texel (72); but
a fitted candidate's yardstick says little (73), the step is large (RMS 25, a king safety weight nearly removed),
and fitted weight changes of this size lost in 56, 67, 70 and 73. Then: above +3, the shift is the candidate (an
SPRT at 10+0.1 [0, 5] against `r100c` with the config; the loss of 73 was F0's); -3 .. +3, F0 alone at 10k nodes
(does the benchmark refit lose, for every later fit); below -3, the move-choice direction is closed as a fit target
for any teacher, the move choice stays a second look (72).
Why the two teachers give the same shift (2026-12-11, while `mcysf-s1-10k` plays; the user's question whether the
leaves and the 80 weights are too coarse to see what Stockfish knows). Test on the 81k training roots (52.8%) where
Stockfish's move differs from Barbarossa's, fit as above at lam 1 with either teacher, plus a uniformly random legal
move as a control (`mcy_disagree.py`, BarbarossaTuning `mcy`; `C:\Learn\Tune\mcy-data\dis`). Shifts (lam 1 minus
lam 0): own RMS 28.9 (T 43), Stockfish 12.3 (T 81), random 0 (T runs away: a random teacher pulls nothing, so the
common direction is no artifact of the teacher-free part of the gradient). Disjoint halves: own 0.97, Stockfish 0.85,
so the ceiling for own against Stockfish is 0.95; observed 0.72 (corrected 0.76, 57% shared). So the coarseness
explanation is half right: the weights do see a different direction where the teachers disagree (Stockfish against
Barbarossa: ewRookKingFile mid +20 / -35 and end -16 / +35, ewPawnBlockP mid -16 / +31, ewWepTotal mid -13 / +17,
ewEnpEnPrise mid -18 / +2, ewBishopPair mid +27 / +8, ewKingPawn end -1 / +37), but Stockfish's choices are much less
explainable from the depth-1 leaves (T 81 against 43), so its pull is less than half as strong, and on all roots the
47% shared choices dominate (overall 0.96). On these roots the own teacher partly pulls the eval toward its search's
own choices where Stockfish disagrees. Fit on the disagreement roots with Stockfish's move, lam 1: benchmark Texel
test +0.07%, bsw Texel -0.93% (F0 -0.78%), sf -0.48, t1 -0.27, t3 -0.63%: a possible later candidate (Stockfish's
direction without the shared part), depending on `mcysf-s1-10k`.
Roots with a quiet PV (the user's idea, 2026-12-11, while `mcysf-s1-10k` plays: leave out the roots where the
teacher's choice rests on tactics, which no eval of a depth-1 leaf follows). Barbarossa's search lines keep the PV
leaf (after quiescence): the same piece count as the root = no capture on the PV (`mcy_quiet.py`). 37.6k of 141.9k
training roots (26.5%; 11.4k without a leaf left out) are quiet, most of them with little material (35% of the roots
with npm < 40, 13% with more). On them the teachers agree less (33% against 52% with a capture on the PV: tactics
force the same move) and the eval explains Stockfish even worse (agreement 20% against 30%, T 65 against 55). Fits at
lam 1 (`C:\Learn\Tune\mcy-data\quiet`): own RMS 24, Stockfish 14; halves 0.89 / 0.88, ceiling 0.94; own against
Stockfish 0.86 (corrected 0.91: 83% shared, more than on the disagreement roots); against the all-roots shifts 0.71
(own) and 0.68 (Stockfish): the quiet roots teach a different direction. The large changes of the all-roots fits
come from the roots with captures on the PV: ewKingThreat mid +22 quiet against +146 on all roots (Stockfish), ewAdvPawn6
mid +38 against +96. Held out, each shift alone on the compiled weights (Texel sel / test, bsw Texel, sf, t1, t3):
Stockfish quiet +0.05 / +0.06, -0.14, -0.31, -0.40, -0.37 (RMS 14); own quiet +0.63 / +0.39, +0.67, -0.26, -0.66,
-0.24; Stockfish on the disagreement roots +0.06 / +0.08, -0.17, -0.40, -0.41, -0.49 (RMS 12); Stockfish all roots
+0.32 / +0.31, -0.03, -0.57, -0.63, -0.67. So the Stockfish shifts without Barbarossa's own choices (quiet or
disagreement) also improve the Texel loss on the held-out bsw games and nearly keep the benchmark's, while the own
teacher's quiet shift works against the game results (+0.67% on bsw): the move choice and the results agree only
with the better teacher. Candidate for the next run (prepared after `mcysf-s1-10k`): the compiled weights + the quiet
Stockfish shift at lam 1 (`mcyq-s1`), whatever `mcysf-s1-10k` gives (a different direction, 0.68, without the large
ewKingThreat change); its prediction before its run.
Run `mcyq-s1-10k` (the user's go, 2026-12-11; first free MEMO slot): `hvar\cand\mcyq-s1.cfg` = the compiled weights +
the quiet Stockfish shift at lam 1 (65 of 80 weights changed, RMS 14; largest ewKingThreat end 268 -> 200,
ewRookKingRank end 154 -> 105, ewAdvPawn6 mid -414 -> -376, ewRookKingRank mid -91 -> -55, ewBishopPair mid 227 -> 258,
ewKingThreat mid -170 -> -148), against `mcyfit-off.cfg` (compiled), SelfPlay `mcy` 587c90f, 12800 games at 10k
nodes, openings 0-6399, with data. Engine check: bsw sf -0.306, t1 -0.397, t3 -0.376%, bsw Texel -0.141% (as the
fit). Smoke 80 games on mini: normal.
Prediction (2026-12-11, before the run): +1 +- 5. Basis: a smaller step than `mcysf-s1` (RMS 14 against 25), the
first move-choice direction that the game results on held-out games support (bsw Texel -0.14%, benchmark +0.06%);
against it: a fitted candidate's yardstick says little (73), and 0.14% on the Texel loss is below what ranked
candidates before. Then: above +3, an SPRT at 10+0.1 [0, 5] against `r100c` with the config; -3 .. +3, no gain at
10k nodes (with `mcysf-s1-10k` read together: which direction, if any, is worth a larger step); below -3, the move
choice as a fit target is closed in all its variants (own, Stockfish, quiet).
Result `mcyq-s1-10k` (2026-12-11): **-2.0 +- 5.0** (49.7%, W/D/L 4404 / 3918 / 4478; shards -2.5, +0.8, -3.4, -2.9;
finding 75 b). Prediction +1 +- 5 right (inside the range, sign wrong). By the rule: no gain at 10k nodes; read with
`mcysf-s1-10k` (+8.2), the all-roots Stockfish shift is the direction (difference 10 +- 7): its gain is learned on the
roots with a capture on the PV (ewKingThreat mid -170 -> -24 there, -148 here), not on the quiet ones. The bsw Texel
loss ranked the two wrong (-0.14% here, -0.03% there), the cross-teacher move choice right (t1 / t3 -0.40 / -0.37
here, -0.63 / -0.67 there). The quiet form is not pursued; a larger step in the all-roots direction (lam 3 shift, or
the lam 1 shift x 1.5) is the option after the SPRT, not before (the SPRT decides whether the step at lam 1 holds
timed).
Capture roots alone (2026-12-11, the user's question whether a mix of quiet and non-quiet roots is needed; finding
75 b): the shift from the 104k roots with a capture on the PV correlates +0.986 with the all-roots shift (halves
+0.961), RMS 32 against 25; held out alone sf -0.60, t1 -0.64, t3 -0.69 against -0.57, -0.63, -0.67 (inside the
halves' spread), Texel test +0.42 against +0.31; the all-roots shift = 0.68 capture + 0.32 quiet. The quiet roots
neither help nor hurt the move choice: no selection, all roots. For the larger step after the SPRT, the capture
shift is one form of it (same direction, 30% longer, no more move choice held out).
Where the eval misses what the teachers see (finding 74, 2026-12-11, the user's questions while `mcysf-s1-10k` plays):
a bonus per move class next to the eval gains 3 .. 6% of the move-choice loss (all 80 weights 0.7 .. 1.4%): castling
+40 .. +60 cp (no castling rights term), king moves in the middle game -25 .. -34, rook to open / half-open files +40
.. +60 in the middle game, end game king toward the pawns +19 .. +49, pawn moves +19 .. +55, both teachers in the same
direction. The 63 candidate features of 69 free in the fit with Stockfish's move (`C:\Learn\Tune\mcy-data\evs`): at
lam 0.3 held out bsw sf -1.58%, t1 -1.41, t3 -1.89, Texel test -0.42 (weights only -0.35, -0.19, -0.46, -0.03); one
set at a time: the safe checks (`chks`) -0.55 / -0.65 / -0.61 at Texel test +0.03, pawn structure, pins, forks about
-0.15 each, the material sets only on the Texel loss. No match from this alone: `evcomb` looked better on the held-out
games too and lost (70). Plan: if `mcysf-s1-10k` or `mcyq-s1-10k` gains (held-out move-choice gains of a fit to
Stockfish turn into Elo), the safe checks become a term on a feature branch (skill `eval-term-test` 5), fitted with
the move choice, at 10k nodes with a prediction here; castling rights and end game king activity are screened the
same way first (new `hv_feat.py` sets). If both lose, the yardstick does not carry over to Elo for any fit target,
and the term ranking of 74 stays a list of hints.
The class gaps as terms (74 c, the user's go): castling rights, king activity and rook activity (`hv_feat.py` sets
`cast`, `kact`, `ract`), one at a time at lam 0.3: bsw sf -0.02, -0.08, -0.04% (expected -0.03 .. -0.10, -0.10 ..
-0.25, -0.10 .. -0.30), together -0.11, Texel test -0.13; the class gaps stay after the fit (castling +51, rook to
an open file +56, end game king toward the pawns +27 cp). Not implemented. Idea (not tested): the class bonuses as a
prior of the search (less reduction for castling, rook moves to open files, end game king moves toward the pawns,
end game pawn pushes; more for middle game king moves and shelter pushes), judged by the beta-cut rates first.
Result `mcysf-s1-10k` (2026-12-11): **+8.2 +- 5.0** (51.2%, W/D/L 4637 / 3829 / 4334; shards +13.8, +7.6, +8.9, +2.6;
finding 75). Prediction -2 +- 6 wrong: better. By the rule (above +3) the shift is the candidate and the loss of 73
was F0's: the Texel refit of the benchmark loses (also in `evcomb`), the move-choice correction wins, and the move
choice of the teachers a change was not fitted to judged it right where the Texel loss did not (+0.31%). Next: the
SPRT below; `mcyq-s1-10k` (MEMO slot 1, queued) reads which direction is better; the safe checks become a term (74 b,
the plan above). The 10k set shares 5074 of its 6400 openings with the data games of the fit; shard 1 (mostly openings
never used for data) gave the highest +13.8: no sign of a gain from seen openings.
SPRT `mcysf-r100c-tc10` (prepared 2026-12-11, started the same day on MEMO slot 2): `mcysf` fast (local branch,
42d23c6: `r100c`'s engine code, rel100
325c6f6, + the `mcysf-s1` weights compiled in by `scripts/config_to_weights.py`; all 80 values = the config, `TuneSGD
-X` of the build = the config's eval on 22,775 rows, perft d5 4865609, `id name Barbarossa 1.0.0 mcysf`) against
`r100c`, [0, 5] at 10+0.1, hash 16, up to 10000 rounds, openings from 102981; smoke 16 games on mini: normal.
Prediction (2026-12-11, before the run): +6 +- 6, H1 (about 60%). Basis: +8.2 +- 5.0 at 10k nodes, all shards
positive; node-limited gains carried over to 10+0.1 before (R: +6.2 at 10k, +6.1 in its SPRT, S82, S87; `w5` +22.7 at
10k, +27.3 timed); only weights change, the speed is the same. Against it: the best of a series is high by selection,
and an eval change can count less at the deeper search of 10+0.1. Then: H1, an adoption candidate (eval changes are
decided at 10+0.1): merge into rel100 on the user's request, new base; H0, the gain does not carry to timed play, the
move choice stays a research line (read with `mcyq-s1-10k`).
Result (2026-12-11): **H1 after 2318 games** (5.2 h), +19.1 +- 10.4 (52.7%, W/D/L 698 / 1049 / 571, pentanomial 72,
246, 422, 321, 98; finding 75 c). Prediction H1 right; the size of an early H1 stop is set by the stop (about 2.5 +
38000 / games = 18.9, the mirror of the H0 rule in Methods), so +8.2 at 10k nodes stays the estimate of the size.
By the rule an adoption candidate: merge into rel100 on the user's request, then a new frozen base; the safe checks
(`chksm`) are played against it.
Merged into rel100 on 2026-12-11 (the user's go; merge 956b8b5, identity b098421; engine code = `mcysf`, perf
nodes 9248557). No new frozen base yet (the user): one base after the safe checks' results, with both if `chksm`
passes; until then the SPRT of `chksm` plays against `mcysf` itself (the same engine). Neutral configs for SelfPlay
matches on rel100 builds are now `mcysf-s1.cfg`, not `mcyfit-off.cfg`.
Safe checks as a term (2026-12-11, the plan of 74 b after the `mcysf-s1` gain): local branch `chks` (a996e6e, from
rel100 6c97c2f; a feature session): 11 weights `ewChkN .. ewSChkMover` in `Eval/Core.hs` (`safeChecks`; the features
of `hv_feat.py` set `chks`: check squares and safe check squares per piece type, queen contact checks, types with a
safe check, mover minus other; the mover's own safe check squares), at 0 the engine is rel100 (perf 9859234, perft,
`TuneSGD -X` columns = Python on 52,983 rows, colour symmetric); speed -5% (perf build, 7 pairs), to cut before a
timed run. Fit (`mcy_fit.py --start mcysf-s1.cfg --free <the 11>`, Stockfish teacher, the 80 weights fixed at
`mcysf-s1`): held out beyond `mcysf-s1` at lam 0 / 0.3 / 1 / 3: bsw sf -0.12 / -0.47 / -0.73 / -0.86%, t1 -0.11 /
-0.58 / -0.89 / -0.99, t3 -0.10 / -0.47 / -0.68 / -0.73, bsw Texel -0.15 / -0.14 / -0.05 / +0.07, benchmark Texel
test -0.11 / -0.07 / +0.09 / +0.30 (against the start row with the compiled offsets). The cross-teacher gain of the
term alone at lam 1 (t1 -0.89, t3 -0.68) is larger than that of the `mcysf-s1` shift (-0.63, -0.67, +8.2 at 10k).
Candidate `chks-s1.cfg` = `mcysf-s1` + the 22 values at lam 1 (chosen before the fit, as `mcysf-s1`; mid: safe
contact checks of the queen +207, safe knight checks +122, the mover's safe check squares +162, types +117; end
mostly negative on the differences and +131 on the mover's own). Its eval (`TuneSGD -X` of the `chks` build) = the
linear model within rounding on 22,695 of 22,775 rows; the rest are sign changes of the eval (the scale by material
depends on which side is ahead).
Match `chks-s1-10k` (started 2026-12-11 on MEMO slot 1): SelfPlay `chks` (`SelfPlay-chks.exe`) with `chks-s1.cfg`
against `mcysf-s1.cfg` (safe checks at 0), 4 shards x 1600 pairs = 12800 games at 10k nodes, openings
16000-22399 (no data game of the fit started there: the user's question about the 10k set). Prediction (2026-12-11,
before the run): +4 +- 6. Basis: a held-out cross-teacher gain larger than that of `mcysf-s1` (+8.2), no speed cost at
10k nodes. Against it: one data point
for the step from move choice to Elo; new features with large opposite weights (safe checks against check squares,
mid against end) fit the leaves of a depth-1 search, where a term that rewards checks may change the search more
than the leaves show; the Texel loss slightly worse. Then: above +3, the features without a clear weight are dropped,
the term is made faster and played as a build at 10+0.1 (SPRT [0, 5] against the base `mcysf` becomes, if its SPRT
passes); -3 .. +3, no gain at 10k nodes, the move choice ranks a new term less well than a shift of the weights;
below -3, the term is closed in this form.
Result `chks-s1-10k` (2026-12-11): **+11.6 +- 5.0** (51.7%, W/D/L 4686 / 3857 / 4257; shards +17.4, +5.2, +16.7,
+7.3; finding 76). Prediction +4 +- 6 wrong: better, all shards positive. By the rule (above +3): the features
without a clear weight are dropped (two fits on halves by game), the term is made faster (-5% now), its values are
compiled in on top of the `mcysf` weights and played in an SPRT [0, 5] at 10+0.1 against `mcysf` if its SPRT
passes; if it fails, the term is refitted on the compiled weights and played against `r100c`. The yardstick: the
cross-teacher move choice (t1, t3) has ranked the three Stockfish-taught candidates in the order of their Elo
(`chks-s1` +11.6 on top of `mcysf-s1`, `mcysf-s1` +8.2, `mcyq-s1` -2.0), the Texel loss none (here bsw Texel
-0.05%, test +0.09%). Not in the 10k number: the speed cost and the deeper search of timed play.
Which features carry it (2026-12-11, finding 76, BarbarossaTuning `results/mcy/chks-reduce.txt`): the halves agree
on every feature, so none lacks a clear weight; but they are redundant: dropping any one of the ten differences costs
at most 0.03% of the held-out move choice, the four plain check square counts together 0.025. The mover's own safe
check squares (`ewSChkMover`) carry the term: alone (mid 205, end 95) 89 / 93 / 90% of the move-choice gain (bsw
Texel +0.12% against -0.05), without them 44 / 38 / 51%. The fast form is this one feature: one side's check
squares instead of both, no contact checks, no plain counts.
Match `chksm-s1-10k` (started 2026-12-11 on MEMO slot 1, the user's go for the one-feature form): SelfPlay `chks` with
`chksm-s1.cfg` (`mcysf-s1` + `ewSChkMover` mid 205, end 95, the other ten at 0; its eval = the linear model on 22,714
of 22,775 rows, the rest sign changes as before; smoke 80 games on mini: normal) against `mcysf-s1.cfg`, 4 shards x
1600 pairs = 12800 games at 10k nodes, openings 16000-22399 (those of `chks-s1-10k`: the two compare game by game).
Prediction (2026-12-11, before the run): +9 +- 6. Basis: 89 .. 93% of the held-out move-choice gain of the full term
(+11.6), and the cross-teacher move choice ranked the last three candidates right. Against it: the bsw Texel loss is
worse (+0.12% against -0.05), and a one-sided term (the mover's checks only) may change the search more than the
leaves show. Then: above +5, the fast form (this one feature, computed for the side to move only; local branch
`chksm` from `mcysf`, built by the feature session meanwhile) plays the SPRT [0, 5] at 10+0.1 against `mcysf` if
its SPRT passes; +5 or below, the safe check differences come back first (the six `sc` features: 96 .. 99% of the
gain, both sides computed).
Result `chksm-s1-10k` (2026-12-12): **+6.6 +- 5.0** (51.0%, W/D/L 4556 / 3932 / 4312; shards +8.8, +4.6, +7.2, +6.0;
finding 76 b). Prediction +9 +- 6 right (inside its range), all shards positive. On the same openings the full term
had +11.6: the one feature keeps about 57% of its gain at 10k nodes, against 89 .. 93% of its held-out move-choice
gain; the difference, 5.0 +- 7.1 with the two errors taken as independent (the shared openings make it smaller), is
not significant. By the rule (above +5) the SPRT `chksm-mcysf-tc10` goes on; the six `sc` differences stay the
fallback if it fails. Not in the 10k number: the speed (`chksm` -0.7%), which the SPRT counts.
SPRT `chksm-mcysf-tc10` (prepared 2026-12-11, started the same day on MEMO slot 2, openings 112981-122980): `chksm` fast
(local branch, 77cafca = `mcysf` + `ewSChkMover` (205, 95), the mover's safe check squares only; at weight 0 the perf
nodes of `mcysf` (9248557), with it 9147717; perft right; its export = the `chks` build with `chksm-s1.cfg` on 52,983
rows, colour symmetric; speed -0.7% against `mcysf`, 7 pairs, unthrottled; the -5% of `chks` was measured while mini
throttled) against `mcysf` (= rel100's engine since the merge), [0, 5] at 10+0.1, hash 16, up to 10000 rounds, openings
from 112981; smoke 16 games on mini: normal. Prediction (2026-12-11, before the run and before `chksm-s1-10k` ends): +5
+- 6, H1 (about 55%). Basis: the full term +11.6 at 10k nodes, this form keeps about 90% of its held-out move-choice
gain, the speed cost is small, and both eval changes of the series carried from 10k to 10+0.1 (`mcysf` H1). Against it:
the one-feature form is not measured yet, a term about checks may act differently in deeper search, and the best form of
a series is high by selection. Then: H1, an adoption candidate (merge on the user's request, then the new frozen base
with both); H0, the step from 10k to timed play fails for this term. If the SPRT starts before `chksm-s1-10k` ends and
that ends at +5 or below, the SPRT is stopped and recorded as stopped, without a reading.
Result `chksm-mcysf-tc10` (2026-12-13, MEMO slot 2; interrupted at about 8200 games for a reboot, resumed): stopped by
hand at 10000 games, undecided, **+2.0 +- 4.9** (50.3%, W/D/L 2728 / 4600 / 2672, pentanomial 319 / 1236 / 1853 / 1254 /
338, LOS 78%, LLR -0.45; finding 76 c). Prediction +5 +- 6: the size right, no decision. Stopped because the answer
changed no decision: `chksm` is in rel100 with `mcj5c` (its SPRT played on top of `chksm`, H1). The +6.6 at 10k nodes
shrinks to about +2 at 10+0.1 (upper bound +6.8); not worse than without (LOS 78%), it stays.
Match `mcysf3-s1-10k` (prepared and started 2026-12-12 on MEMO slot 1, the user's go for the larger step of the options
in "Now"): SelfPlay `mcy` (587c90f) with `mcysf3-s1.cfg` (the compiled HCE weights + the Stockfish move-choice shift at
lam 3, lam 3 minus lam 0 of the fit of 75, rounded as `mcysf-s1`; 72 of 80 weights changed, RMS 46 against 25 at lam 1,
the same direction: correlation of the two shifts 0.985; ewKingThreat mid -170 -> +68 (lam 1: -24; enemy pieces next to
the own king that no pawn defends, not king safety), ewAdvPawn6 mid -414 -> -209 (-318), ewRookHOpen mid 82 -> 164
(119), ewRookConn mid 13 -> 87 (52)) against `mcysf-s1.cfg` (= rel100's compiled weights), 4 shards x 1600 pairs = 12800
games at 10k nodes, openings 16000-22399 (no data game of the fit started there). Its eval in the engine (`TuneSGD -X
-c`, 22,775 bsw leaves) = the linear model within 1 cp on 22,658 rows; 100 of the rest are sign changes of the eval, 17
small evals of drawn end games (up to 28 cp; the scale by material). Held out, each shift alone on the compiled weights
(Texel sel / test, bsw Texel, sf, t1, t3): lam 1 +0.32 / +0.31, -0.03, -0.57, -0.63, -0.67; lam 3 +1.05 / +0.99, +0.02,
-0.92, -0.94, -1.09; lam 10 +3.75 / +3.56, +0.74, -1.19, -0.95, -1.39 (the move choice flattens, the held-out Texel
breaks). Beyond lam 1, lam 3 adds t1 -0.31, t3 -0.42 at a benchmark Texel test +0.69. Smoke 80 games on mini: normal.
Prediction (2026-12-12, before the run): +2 +- 6. Basis: the cross-teacher gain beyond lam 1 is about half of
`mcysf-s1`'s (t1 -0.63, t3 -0.67: +8.2) and about that of the quiet shift (t1 -0.40, t3 -0.37: -2.0); the bsw Texel
loss stays flat. Against it: a step twice as long moves weights far from the values the search margins were tuned
with (ewKingThreat mid changes sign), the benchmark Texel loss rises by 0.7% more, and lam 10 shows the move choice
flattening. Then: above +4, the longer step is the direction (lam 3 compiled in, with the safe checks refitted on top
if `chksm` is merged, then 10+0.1); -3 .. +4, no gain from the longer step, lam 1 stays; below -3, lam 3 overshoots.
Result `mcysf3-s1-10k` (2026-12-12): **-2.5 +- 5.0** (49.6%, W/D/L 4398 / 3912 / 4490; shards -6.9, +4.9, +3.5, -11.4).
Prediction +2 +- 6: right. By the rule (-3 .. +4) the longer step gains nothing, lam 1 stays (finding 75 d). Second
candidate after the quiet shift (-2.0) whose cross-teacher gain of about -0.3 .. -0.4% showed no Elo, while the three of
-0.6% and more won; the benchmark Texel loss rose by +0.7% here on top. For `j5` (-0.86 / -1.32 beyond `chksm-s1`) the
range that won so far.
Screen of the Texel-only sets (2026-12-11/12, the user's go; finding 77; expectations and rule written before the fits:
BarbarossaTuning `results/mcy/scr.txt`): nine feature sets of `hv_feat.py`, each fitted alone (Texel + 1 x move choice,
Stockfish teacher, only its columns free) on top of `chksm-s1`; held out beyond it at lam 1 (t1 / t3): `pind` -0.18 /
-0.31, `zmob` -0.19 / -0.32, `pstr` -0.17 / -0.26, `fork` -0.14 / -0.11, `pass` -0.12 / -0.17, `threat` -0.12 / -0.20
pass the rule; `katt`, `ptan`, `kstan` fail. The six jointly: -1.10 / -1.65 (expected -0.4 .. -0.8), Texel test +0.03;
by the rule (each -0.40 or better) drop-one fits, then a 10k candidate. Reduced: the queen's low mobility features go
without loss; every set carries a part (drop-one +0.17 .. +0.29 t1); without `pass` (44 features, a third of its weights
unclear) `j5` = `pstr` + `pind` + `zmob` (no queen) + `threat` + `fork`, 36 features, keeps -0.86 / -1.32 (sf -1.06),
Texel test +0.06, bsw Texel -0.81: as much as the safe checks term beyond `mcysf-s1` (-0.89 / -0.68, +11.6 at 10k).
Next: `j5` in Haskell on a branch from `chksm` (identity at weight 0, `TuneSGD -X` columns = Python, speed), its values
at lam 1 on top of `chksm-s1` (`C:\Learn\Tune\mcy-data\scr\j5-lam1.cfg`), a prediction, 10k nodes against `chksm-s1`. If
the `chksm` SPRT fails, `j5` is refitted on `mcysf-s1` first.
Match `j5-s1-10k` (prepared 2026-12-12, the rule of 77): SelfPlay `mcj5` (ec099af: the 36 `j5` terms on `chksm`, a
feature session; perf nodes at weight 0 = `chksm`, perft, columns = Python on 655,166 rows, colour symmetric; speed
-18%, cost by group: piece terms 7%, forks 5%, threats 3.5%, pawn structure 3%) with `j5-s1.cfg` (`chksm-s1` + the 72
values at lam 1) against `chksm-s1-mcj5.cfg` (`chksm-s1` in mcj5 names), 4 x 1600 pairs = 12800 games at 10k nodes,
openings 16000-22399; eval in the engine = the linear model within 1 cp on 22,611 of 22,775 bsw leaves (155 sign
changes, max 18 cp otherwise); smoke 80 games: normal. Held out beyond `chksm-s1`: sf -1.06, t1 -0.86, t3 -1.32, Texel
test +0.06, bsw Texel -0.81. Prediction (2026-12-12, before the run): +7 +- 7. Basis: the largest cross-teacher gain so
far, in the range that won three times (+6.6 .. +11.6), bsw Texel better too. Against: 72 new weights (some large:
minors without a safe square -271 .. -348 mid), a quarter of the terms' gain is fitted interplay, and node-limited play
hides the -18% speed. Then: above +5, the terms made faster and reduced, then an SPRT at 10+0.1; 0 .. +5, not worth
their speed as they are; below 0, the move-choice gain does not carry here.
Result `j5-s1-10k` (2026-12-12, MEMO): **+50.8 +- 5.1** (57.3%, W/D/L 5481 / 3695 / 3624; shards +44 .. +57).
Prediction +7 +- 7: wrong, far too low. The base checked after the result (eval in the engine = the linear model with
the `chksm-s1` values within 1 cp on 22,664 of 22,775 leaves; the configs differ only in the 72 `j5` values). By the
rule (above +5): the terms made faster (-18%: about -15 .. -20 Elo at 10+0.1) and reduced, then an SPRT at 10+0.1 on
top of `chksm` (finding 77 c). The held-out cross-teacher gain ranked it first but does not scale linearly to Elo.
SPRT `mcj5c-chksm-tc10` (prepared 2026-12-12, the user: the SPRT of the unreduced form first, the speed work after;
MEMO, openings 122981-132980): `mcj5c` fast (3cefb10: `mcj5` with the `j5-s1` values compiled in; `TuneSGD -X` of the
compiled build = `mcj5` with `j5-s1.cfg` on all 22,775 c1 rows, every column; perft right) against `chksm` fast
(77cafca, compiled `chksm-s1`), 10+0.1, hash 16, SPRT [0, 5], up to 10000 rounds. Prediction (2026-12-12, before the
run): +20 +- 12, H1 about 90%. Basis: +50.8 at 10k nodes; the speed -18% costs about -20 at 10+0.1 (about 70 .. 80
Elo per doubling); eval gains measured at 10k usually shrink at the deeper searches of 10+0.1. Against: the 10k gain
was predicted six error widths too low, so the transfer to time is unknown in both directions. Then: H1, an adoption
candidate (a faster, reduced form can only add); H0, the speed work and the reduction first, then again.
Result `mcj5c-chksm-tc10` (2026-12-12, MEMO slot 1): **H1 after 1986 games**, +22.1 +- 11.2 (53.2%, W/D/L 643 / 826 /
517, pentanomial 60 / 205 / 367 / 271 / 90, LOS 99.99%). Prediction +20 +- 12, H1 about 90%: right (the size an early
stop sets is too large, the direction is firm). With the 18% slower eval, the 36 `j5` terms win at 10+0.1 on top of
`chksm` (finding 77 d). Merged into rel100 2026-12-12 (the user; with `chksm`, perf 8945795), next to `chksm-mcysf-tc10` (stopped
undecided at 10000 games, +2.0 +- 4.9, 76 c; `mcj5c` contains `chksm`). The user's tournament engine of 2026-12-12.
Next: speed work and the reduced form on `mcj5`, each against `mcj5c`.
Idea: split or replace `ewKingThreat` (the user, 2026-12-12; tested, no gain: 77 b). The name misleads: in `kingPlace`
it counts the enemy non-pawn pieces next to the own king that no enemy pawn defends, mover minus other; it is not king
safety (`kingSafe`: the non-linear attack table, weight 1 / 0). Two cases share one weight: a piece without any defender
(the king can take it; for the mover's own pieces next to the enemy king the en-prise term's hanging counts them too,
its attack maps include the king) and a piece defended by another piece (the king cannot take it; in the middle game an
attacker sitting next to the king). In the end game few pieces are left and the first case dominates; in the middle game
the second. Removing the term lost Elo once (the user), its Texel drop cost only +0.02% (the en-prise and hanging terms
take it over), and the move choice moved it more than any other weight (mid -170 -> -24 at lam 1, +68 at lam 3, learned
on the roots with a capture on the PV, 75 b). On 60k benchmark leaves (phase >= 160 / 64 .. 159 / < 64, per 1000 rows):
enemy pieces next to the mover's king, undefended 0.2 / 2.1 / 5.8, defended by a piece 3.0 / 18.0 / 14.3; the mover's
pieces next to the other king, undefended 1.9 / 19.5 / 36.0, defended by a piece 5.7 / 24.2 / 17.3; never a queen (it
would give check, the leaves are not in check), rooks only diagonally. Test in Python before Haskell: a set `kthr` per
king (mover's, other's) and case (undefended, defended by a piece, defended by a pawn: the pawn-supported piece next to
the king, which the term leaves out, is the classic attacker), optionally per piece type; fitted with the move choice on
top of `chksm-s1` twice, next to `ewKingThreat` and in its place, judged by t1 / t3 as in 77. Result (2026-12-12,
finding 77 b; expectations before the fits): no variant gains, at lam 1 t1 / t3 between -0.003 and +0.014 (the four
cases, the six, the 18 by piece type, the term alone refitted); the term only set to 0 moves them by +0.004 / +0.022:
too rare at the leaves for these losses to see it. By the rule `ewKingThreat` stays; the split's shape (defended
attackers next to the king in the middle game, targets in the end game) is in 77 b.
PST with the move choice (`pstmc`; the user's go 2026-12-14). Every fit since 40 kept the PST fixed, while the class
fit of 74 a found gaps that are pure piece-square knowledge: development +23 cp, centralization +6 .. +8, pawn advance
+19 .. +27, the end game king toward the centre +20 .. +30. The move choice compares the leaves of one root, so a quiet
move shows the PST difference of its two squares directly; the Texel part anchors the piece values (the move choice
sees them only through captures). A PST change costs no speed. Plan: (1) roots: every 3rd search of the benchmark
games of 73 instead of every 12th (about 600k), Stockfish 18 at 100k nodes as in 75, leaves by `--move-leaves` of a
build of the current eval (`mcy` 587c90f on rel100); (2) the piece-square columns of the leaves in `mcy_fit.py`, the
PST free next to fixed HCE weights (the compiled eval of rel100 = `mcj5c`), a ridge prior toward the compiled PST
chosen on held-out data, lam 0.3 and 1; (3) learning curve on the existing 153k roots and on all, disjoint halves by
game; (4) a candidate config (`pst.mid.Ne4 = ...`, the engine reads it) checked through the engine's export.
Expectation (before the fits): held out at lam 1 beyond the compiled eval, bsw t1 / t3 -0.5 .. -1.5%, sf about the same;
the benchmark Texel test 0 .. +0.3% (worse: the PST overfit the Texel loss in 40); the shift largest on the knights,
bishops and pawns of the first ranks and the end game king; halves agree on the frequent squares (correlation of the
shift 0.7 or more, weighted by how often the squares occur), the rare squares stay near the compiled values. Rule for a
10k-node match against the compiled eval: t1 and t3 each -0.40 or better, the Texel test not worse than +0.3%, the
halves agree as above; a prediction before the match. Otherwise closed for the PST, the 600k roots stay for the next
move-choice fits.
Result (2026-12-14, finding 78; feature session, BarbarossaTuning `pstmc` fe5f903): fails the rule. All 604k roots,
lam 1, the best prior: t1 / t3 +0.05 / +0.03%, sf 0.00, Texel test -0.18%; a weaker prior is worse at every lam (the
held-out optimum is the compiled PST); converged; even at lam 100 the PST gains only -0.58% of the training move
choice. Halves agree (0.96), the old 151k roots give the same. Expectation: wrong (no gain), the Texel test better
than expected, the halves right. PST line closed, no match; the 604k roots stay in `mcy-data\pst`.
King-side sets with the move choice (`ksmc`; the user's go 2026-12-14, fast form first). The four sets of 51, 60 .. 63
that the Texel loss closed (signal only on the Stockfish games, the blind set): `storm` (pawn storm and shelter on
the king's files), `shelq` (shelter while the other side has a queen), `kcq` (shape of the castle term), `wmob`
(mobility in the enemy king's wing), and `kshw` (`shelq` + `wmob`). Screen as in 77, on the leaves of the current eval
(`mcy-data\pst`): one set free from 0 at a time, the HCE weights and the PST fixed at the compiled values, Texel +
lam x move choice (Stockfish teacher), lam 1 (lam 0.3 as a control), first on the old 151k roots; a set that passes
is confirmed on all 604k roots. Expectation (before the fits), held out bsw t1 / t3 beyond the compiled eval at lam 1:
`shelq` and `wmob` each -0.03 .. -0.15%, sf a little more (the teacher is Stockfish, whose games showed the signal);
`storm` and `kcq` -0.05 .. 0 (61 found the shapes indistinguishable); `kshw` -0.10 .. -0.25; the Texel test within
+-0.05%. Rule as in 77: a set alone passes with t1 and t3 each -0.05 or better; a 10k-node candidate needs -0.40 or
better on each (alone or together with other passing sets), the Texel test not worse than +0.3%, then a prediction
before the match. Expected: no candidate (the king attack sets `katt`, `kstan` failed in 77; the safe checks carry
what the move choice sees at the king).
Result (2026-12-14, finding 79; BarbarossaTuning `pstmc` c24e1d0, `results/mcy/ksmc.txt`): no set passes, t1 worse
than the compiled eval in every fit. Lam 1, old 151k roots (Texel test, bsw sf / t1 / t3, %): `storm` +0.12, -0.07 /
+0.07 / -0.09; `shelq` +0.04, +0.01 / +0.10 / -0.03; `kcq` -0.05, +0.01 / +0.06 / +0.01; `wmob` -0.01, -0.02 / +0.04 /
0.00; `kshw` +0.04, -0.02 / +0.10 / -0.04. The training move choice moves by -0.06 .. +0.03 only, while the bsw Texel
leaves (the Stockfish games) gain -0.13 .. -0.52 as in 51, 60 .. 63. Expectations: the sizes wrong (no gain at all),
no candidate right. No refit on 604k, no match; the king-side sets stay closed.
Drop sweep with the move choice (`dropmc`; the user's go 2026-12-14). Finding 68 dropped each HCE term with the Texel
loss: none held the weights in a worse optimum, every term carried something. The move choice may judge differently
(it moved `ewKingThreat` most, 75; it is blind to material-like terms). Two stages on the leaves of the current eval
(`mcy-data\pst`, old 151k roots, Stockfish teacher): (1) no refit: each term of the current eval (the HCE terms, mid
and end together; the `j5` sets and the safe checks as groups) set to 0, the held-out losses of the changed eval, as
a ranking; (2) refit: the reference R = all HCE weights free at lam 1 (PST, `j5` and safe checks fixed), and for the
terms that stage 1 shows cheapest (about 10, plus `ewSpace`, `ewKingPlaceCent`, `ewAdvPawn5/6`, `ewKingThreat`) R with
that term fixed at 0; a drop's cost = its held-out losses minus R's. Expectation (before the fits): stage 1 ranks the
material-like terms cheapest for the move choice and the king, check and pawn terms dearest; after the refit no drop
improves t1 and t3 by 0.05 or more (no term works against the move choice), 2 .. 5 terms cost less than +0.02 on
each (removable without loss: speed candidates), most cost +0.05 .. +0.5; the Texel test of R about +0.2% (as the
Stockfish shift at lam 1, 75). Rule: a term whose drop is better than R by 0.05 or more on t1 and t3 works against the
move choice (a candidate: drop and refit, 10k match against R's config); a term whose drop costs less than +0.02 on
both and less than +0.05% on the Texel test is a simplification candidate (speed; a match before any removal, as 68
said). R itself is no candidate (the refit of the weights lost twice at 10k, 70, 73).
Result (2026-12-14, finding 80; BarbarossaTuning `pstmc` eab8c2c, `results/mcy/dropmc.txt`). Stage 1 (47 groups at 0,
no refit; t1 / t3): dearest `ewPassPawnLev` +3.5 / +3.3, `j5` +1.2 / +1.7, safe checks +1.1 / +0.9, knight and rook
mobility, `ewKingPlaceCent`, `ewCenterBAtts` +0.5 .. +0.9; cheapest (within +-0.02) `ewRookKingRank`, `ewAdvPawn6`,
`ewKingThreat`, `ewBackPOpen`, `ewEnpAttacked`, `ewPawnBlockP`, and `ewAdvPawn5` (t3 -0.15, Texel test +0.38). R (80
weights free, lam 1): Texel test -0.05, sf -0.04, t1 +0.12, t3 -0.09. Drops refitted, minus R (Texel test, sf, t1,
t3): `ewAdvPawn5` +0.18, -0.10, -0.06, -0.18 (works against the move choice by the rule, at the edge: on the halves t1
-0.035 / -0.038, below the bar; the Texel test +0.18); removable without loss (8): `ewAdvPawn6`, `ewEnpAttacked`,
`ewRookKingRank`, `ewPawnBlockP`, `ewKingThreat`, `ewBackPOpen`, `ewBishopPawns`, `ewWeakSq` (each within +0.02 on t1,
t3 and +0.04 on the Texel test; all eight together cost bsw Texel +0.21, sf +0.05: the small costs add up, as in 68);
`ewSpace` +0.22 on t1, `ewKingPlaceCent` +0.31 / +0.27 cost. Expectations: mostly wrong (more removable terms than
expected, the material terms not cheapest, `ewAdvPawn5` at the edge, R's Texel test -0.05 not +0.2). Decision open
(the user): a match for `ewAdvPawn5` (a weak signal, the Texel side against it) and any simplification (little speed:
the pawn terms are in the pawn hash).
Simplification (`simp9`; the user's decision 2026-12-14 after 80: the small terms are at best negligible but cost speed
for sure). Remove `ewAdvPawn5`, `ewAdvPawn6`, `ewEnpAttacked`, `ewRookKingRank`, `ewPawnBlockP`, `ewKingThreat`,
`ewBackPOpen`, `ewBishopPawns`, `ewWeakSq` and the code only they need; refit the rest. Steps: (1) fits on the 604k
roots (Stockfish teacher), against the compiled eval: the nine at 0 without a refit, and with the other HCE weights
refitted at lam 1 and 0.3 (PST, `j5`, safe checks fixed); the version for the engine is the one nearest the compiled
eval on t1 / t3 and the Texel test (R alone was worse than compiled on t1, +0.12); (2) a branch from rel100 without the
nine terms: first exact against rel100 with the nine weights at 0 (export, perft), then the chosen weights compiled;
(3) a paired speed bench on MEMO; (4) a frozen base of the current rel100 and an SPRT at 10+0.1 against it.
Expectation (before the fits and the build): the nine at 0 with the best refit cost t1 / t3 0 .. +0.15% and the Texel
test +0.1 .. +0.3% against the compiled eval (about -1 .. -4 Elo at fixed nodes); speed +2 .. +4% nodes/s (the
non-pawn terms `ewKingThreat`, `ewWeakSq`, `ewEnpAttacked`, `ewBishopPawns`, `ewRookKingRank` and the maps they need;
the pawn terms are in the pawn hash), about +2 .. +4 Elo at 10+0.1; net 0 +- 4. Rule: the speed bench must show +1.5%
or more (top quarter and medians), otherwise stop (the quality loss without the speed); then a non-regression SPRT
[-3, 2] at 10+0.1: H1 adopted (simpler and not weaker), H0 rejected.
Fits (604k roots, against the compiled eval; Texel test, bsw Texel, sf, t1, t3): the nine at 0 without a refit +0.38,
-0.13, -0.03, +0.04, -0.16; refitted at lam 1 (chosen) +0.09, -0.71, -0.02, +0.05, -0.18; at lam 0.3 -0.15, -0.73, +0.21,
+0.34, +0.15. Branch `simp9`: 34b22e7 removes the nine and the code only they need (77 weights to 68; exact against
rel100 with the nine at 0, export and perft), b51cfa3 compiles the lam 1 weights; perf 8925040 nodes. Speed bench
(MEMO 2026-12-14, 20 pairs, nodes/s against rel100's code): top quarter +3.2%, medians +3.3%, all 20 pairs faster:
the rule passed. Expectations: the fit right (t1 +0.05; t3 and the Texel test better than the range), speed right (+3.2%
in +2 .. +4). Next: frozen base `r100d` and the SPRT [-3, 2] at 10+0.1 on MEMO.
Prediction (before the SPRT `simp9-r100d-tc10`, [-3, 2], 10+0.1, hash 16, MEMO): +1 Elo (quality about -2 at fixed
nodes, speed +3.2% about +3); H1 with about 60%, a long run likely (the true value near the middle of the bounds).
Result (MEMO 2026-12-16): H0 after 2894 games, -14.1 +- 9.4 Elo, LOS 0.2%: prediction wrong by 15 Elo. Rejected (finding
81); the removal and the refit not separated (a fixed-node match of 34b22e7 with the old weights would).
Split (2026-12-16, the user's go): which part lost? SelfPlay of the `r100d` code at 10k nodes on mini (speed out),
against the compiled weights: R0 = the nine at 0 (`zero9.cfg`, equal to 34b22e7 with the old weights by the export)
and R1 = the refit with the nine at 0 (`simp9-with-zeros.cfg`, equal to b51cfa3); 4800 games each (2 shards x 1200
pairs, openings 0-2399, the same for both). Expected from the SPRT: R1 about -17. Prediction: R0 -8 +- 6, R1 -17 +- 6
(the removal and the refit share the loss). Reading: R0 within -4 and R1 clearly below: the refit lost (a removal
without a refit could be tried for speed); R0 near R1: the terms themselves are worth it, simplification closed.
Result (mini, 2026-12-16): R0 -10.9 +- 8.2, R1 -14.1 +- 8.3: prediction right; R0 near R1: the terms carry about 11 Elo
together, simplification closed (finding 81).

### Off-policy positions with own search labels (status: closed 2026-12-10, finding 71: no gain)
2026-12-10 (user: off-policy learning in RL terms, how does it apply here). Importance sampling is not usable
(deterministic engines: the ratios pi/b are 0 or infinite, no MultiPV); the bootstrap form is: positions from any
source, labelled by Barbarossa's own search, independent of who reached them. Tried so far: off-policy positions and
labels (chilo, 1-26: failed), own positions with Stockfish labels (16-18: no gain), own positions with own scores (q
mixes, 65 roots): the combination off-policy positions + own search labels is untried. Why it might help: coverage
(positions the engine never reaches cannot be learned on-policy: K+P endings, 69, have 0 rows in the benchmark; the
blind set, 58) and less noisy labels than a game result. Risks: function approximation + bootstrapping + off-policy
data ("deadly triad", instability); the eval fits its own fixed point: blend with the result (q 0.3 .. 0.5, kq about
105 from 66).
Test: 300k .. 1M positions sampled from chilo (`chilo-g4`, fen,score,result; result -1/0/1) and later the opponents'
moves of the engine games (`ug-*` PGNs), deduplicated against the benchmark; labelled by a frozen base (`r100c`) at a
fixed depth; export (TuneSGD -X, the label in the score column), `hv_fit.py -q <q> --kq 105`, PST fixed, judged on
the on-policy benchmark test half (result labels), then a 10k-node match; compare with the same fit on the
benchmark alone.
Prerequisites (checked 2026-12-10): there: positions, export, the blended fit, the benchmark, the 10k match. Missing:
(a) the labeller: `rescore_sf.py` drives only Stockfish: no engine arguments (Barbarossa needs `-l 5`), its info
regex expects `info depth .. score`, Barbarossa writes `info score cp .. depth ..`; (b) Barbarossa ignores `go nodes`
(UCI: a `go nodes 10000` searched 1.6M nodes until stopped, r100c), so labels by depth, or a node limit in the UCI
`go` (a fix of its own; also matters for any node-limited fastchess match); (c) a sampler: chilo rows to sampled
*-filt.csv (result mapped to 0/1/2, every k-th position, dedup), opponent positions from the PGNs. Cost: r100c at
about 590k nps; at about 20k nodes per position 300k positions take about 45 min with 4 workers on mini, 1M or deeper
labels go to MEMO (one slot, 4 workers).
2026-12-10, tools built (feature session, BarbarossaTuning branch `offpol` 71e2175, local): `uci_label.py` (any UCI
engine, `--engine-args "-l 5"`, labels by depth, a fresh hash per position), `uci_label_cal.py`, `chilo_sample.py`
(every k-th row, game-disjoint shards by source file, drops duplicates, benchmark positions, no legal move, in check;
keeps captures like the benchmark, 62% with a capture). chilo: 198M rows in 72 files, result from the side to move
(score sign agrees in 98-100% of decisive rows); K+P endings 1.0% (benchmark 0%); phases close to the benchmark,
more late end games (phase 200+: 18.5% against 12.9%). Calibration (r100c, 2000 positions, 4 workers on mini): depth
6 / 7 / 8 / 9 / 10 mean 10k / 21k / 42k / 78k / 134k nodes; depth 7 chosen, 47.6 positions/s (about 270k nps per
process under load, not 590k): 300k positions 1.75 h, 1M 5.8 h with 4 workers on mini. Smoke: 20,823 positions
sampled, labelled at depth 7 (438 s), exported (`TuneSGD-rel100 -X`, label in the score column, 0 skipped), a small
`hv_fit -q 0.5 --kq 105` ran (pipeline only). 7.7% of the labels beyond +-2000 (dropped by the fit).
Found in Barbarossa's UCI on the way (not fixed): the hash survives `ucinewgame` (a second search of the same
position took 3k instead of 10k nodes; the labeller resizes the hash twice per position); no `bestmove` in a
position without legal moves (`info string empty pv` only; a GUI would wait); labels repeat only to about 10% of
the positions (node counts differ 1-10% between fresh processes; mean 2.6 cp, 6 in 2000 by more than 100 cp);
cp scores beyond the mate range (`cp 18288`, clamped to +-3000).
2026-12-10, discussed with the user: (1) the hash over `ucinewgame` is no problem for the labels (a reused entry is
a correct one for the engine; the labels are not repeatable anyway): label with `--keep-hash`. (2) No `bestmove`
without legal moves: the labeller labels those positions itself before the engine (python-chess), with a safety net
on `info string empty pv`; the sampler drops them. (3) The labels differ by the random history init: taken as they
come. (4) The large cp scores are no bug: they are the known wins against a lone king (`Eval/Core.hs`: lkBase 10000
+ material + progress, at most 19650 < evalMax 19744 < mateScore 20000; a mate is printed as `score mate n` only at
exactly +-20000). In the 20k smoke 1447 labels (7%) reach +-3000: found mates (`mate n`) and 228 lone-king wins;
`hv_fit` drops |score| > 2000 anyway. Correction of the line above: not beyond the mate range.
2026-12-10, run (mini): 298,609 chilo positions sampled (every 660th row, 24 game-disjoint shards; dropped 1,274
duplicates, 49 benchmark positions, 189 without legal moves), labelled by `r100c` at depth 7 with `--keep-hash`, 4
workers (`c300-r100c-d7`). Fits (the off-policy rows with the blend q 0.5, kq 105, the benchmark rows with q 0; PST
fixed; judged on the benchmark halves with q 0, game results only; needs `hv_fit` options per-source q and
validation q, in work on `offpol`): F1 off-policy rows alone, F2 benchmark + off-policy rows, against the plain
refit F0 (-0.083% test against the compiled eval, finding 40).
Prediction (2026-12-10, before the fits): F1 worse than the compiled eval on the benchmark test (+0.2 .. +0.5%: other
positions, a self-referential label); F2 about the plain refit (0 +- 0.1% against F0), below the bar. If F2 gains
more than -0.2% against F0, a 10k-node match; the late end games (phase 200+, 18.7% in chilo against 12.9%) are where
a gain would show first (test loss by phase).
Judging: `hv_fit` uses its `-q` for the validation too; the candidate must be judged on the benchmark test half with
q = 0 (game results only), as a config through `hv_cand_eval.py` or a second evaluation without the blend.
2026-12-10, result (finding 71 in `history/TUNING-HISTORY.md`): labelling 5518 s (54 positions/s, 21k nodes each).
Test against the compiled eval, game results only: F0 -0.083%, F2 -0.069% (against F0 +0.014% +- 0.029%), F1 +0.78%
at the same k. Prediction: F2 right, F1 worse than the +0.2 .. +0.5% predicted. By phase no gain beyond noise, the late
end games (200+) -0.13% against F0's -0.07% (+-0.35%). No 10k match (bar -0.2% against F0). Closed: off-policy
positions with own depth-7 labels add nothing to the on-policy benchmark; more rows or deeper labels not worth MEMO
hours without a hint in the phase split.

### Root best move deprioritized deeper (status: closed, H0: S95; branch `hrootw` kept, worktree removed 2026-12-11)
The root overflow of the history (see the table) flips the root best move's entry between worst and best; hypothesis: a
stability bias. Form `epHRoot=3`, a perf diagnostic first, then SPRT [0, 5]. 0.9.0: "Root best move deprioritized deeper".
2026-12-10, built: branch `hrootw` from rel100 1214aff (feature session), ee18930 identity, 2972d03 `epHRoot` (compiled 0 =
as before, overflow included; 3 = the two root history updates, a new best move and a fail high in the aspiration window,
set the entry to `maxBound`, sorted last among the quiet moves, without halving the table; later cuts below the root
subtract from it, no overflow). Perf nodes (tests.fen, depth 10): off 9859234 (= rel100), 3: 9969268 (+1.1%); perft
start position d5 4865609. The diagnostic of B's reads below the root was not made (the perf nodes say little, S20).
Smoke at 10+0.1 against `r100c`: 16 games, all normal terminations.
Prediction (2026-12-10, before the run): about +1, H0 (65:35). Basis: S29, both fixes of the overflow about -4 against the
bug (about 1.5 sigma together); form 3 keeps the bug's "worst" half every iteration and drops the "best" half and the
halving, so if the stability bias is real it gains a little, of the size of that noise. Run: `hrootw-h3-r100c-tc10`, SPRT
[0, 5] at 10+0.1, hash 16, `hrootw` fast 2972d03 as `hrootw-h3` (`-p epHRoot=3`) against `r100c`, MEMO slot 2.
If H0: the idea is closed, the overflow stays (S29). If H1: a fixed match at 60+1.
Result (2026-12-11): -0.3 +- 4.3 (12582 games), H0 after 27.6 h (S95). Prediction right. Closed: the root overflow
stays (S29); a stability bias at the root, if real, is below what an SPRT at 10+0.1 sees.

### Correction history (status: C2 adopted at 60+1 and merged, 2027-01-01; C1 rejected)
Proposed 2026-12-30 (standard in strong engines, from memory): tables learn during the search how far results lie from the static eval, by a key of the
position (pawn structure, minor pieces, the other pieces of a side, the last move), and correct the static eval where the search uses it (null move, RFP, futility, QS).
Link to S148: an eval too large in closed positions is such an error by pawn structure.
First step, a count without a change of the search (branch `corhc`, local): the tables are filled as they would be (nodes not in check, best move no
capture, the bound contradicts the static score, weight by depth), read at the start of a node and not used. The search is fail-hard, a zero window node only says
"at least b" or "below b": so the measure is how well static score - b predicts that, log loss of a logistic model, held-out positions, without and with each
correction. Controls: one constant correction by side to move; the same tables with zero updates where static score and result agree.
Expected (before the run): constant 0.3%, pawn key 2%, all keys 4% less log loss. Rule: the pawn key or all keys together at least 1% beyond the constant: build it, SPRT [0, 5] at
10+0.1 after the check of nodes and speed; less: closed for this search.
**Result** (2026-12-30, S149, 120 stretches of 12 moves from real games, tables kept): all keys -2.15 +- 0.39% beyond the constant (-6.0 +- 1.1% against the
static score alone): passes. The pawn key alone does not (-0.24 +- 0.21% beyond the constant): the expectation "pawns carry it" was wrong, the constant and the keys
together much stronger than expected. Best small set: pawns + the pieces of each side + last move (-2.11%); zero updates belong in, the faster rate is better.
Next: the engine form on a branch, that set, behind a parameter (0 = off, identical), the correction added to the static score for null move, RFP and
futility; then nodes, speed, SPRT [0, 5] at 10+0.1, 60+1 as for every search change. A second form, the constant alone (two numbers, no cost), as the cheap control.
**Built** (2026-12-30, branch `corh` 837103f, `Hash/CorrTab.hs`, off = identical, 9158623): correction = sum of the entries * `epCorrM` / 64, at most `epCorrL` = 60 cp, added to the
static score for null move, RFP and futility (not QS). Not in check. Tables live over the moves of a game, cleared at `ucinewgame`.
Forms: C1 `epCorr=1,epCorrM=192` (constant by side to move, weight 3 from the count's fit), C2 `epCorr=2,epCorrM=64` (constant, pawns, pieces of each side, last move, weight 1).
Cost (same tree, weight 0): C1 -2.0 +- 0.9%, C2 -2.6 +- 1.1% nodes/s; nodes at depth 9 over 120 game stretches +1.1 +- 0.9% and +1.5 +- 0.9%: no change worth a word.
Expected (before any game): at 10k nodes (1000 games each here, +-17, only to catch a large loss) C1 +3, C2 +6; a form at -20 or worse is not sent. 10+0.1 on MEMO, SPRT [0, 5]: C1 +2, C2 +8.
10k nodes (S150): C1 -2.4, C2 +3.1, each +-17: no large loss, nothing more. Prepared for MEMO: `corh-c1-r100h-tc10` and `corh-c2-r100h-tc10` (`corh` 837103f with the
parameters of C1 / C2 against `r100h`, hash 16, SPRT [0, 5]). A form with H1 goes to 60+1 (1000 games); with both H1 the better one, C1 when they are within the error (simpler).
**Result C1** (2026-12-31, S154, `corh-c1-r100h-tc10`): H0 after 3160 games, -8.6 +- 8.5. Expected +2: too high. The constant alone is rejected with weight 3. Its large gain in the count (-3.9% log loss, S149) did not become strength; about 2% speed cost is a part of
the loss only. C2 still plays; it holds the same constant with weight 1. If C2 fails too, the count is no guide for this idea. If C2 passes, a C2 without the constant is a candidate.
**Result C2** (2026-12-31, S155, `corh-c2-r100h-tc10`): H1 after 6618 games, +7.7 +- 5.8 (LOS 99.5%). Expected +8: right, but a stopped SPRT with H1 overstates the gain, the true one is probably nearer +5.
C1 and C2 differ by the position keys and by the weight of the constant (3 against 1): the gain comes with the keys, or the constant only hurts at weight 3; not separated.
Next: 60+1, `corh-c2-r100h-tc60`, same builds and parameters, hash 64, fixed games read once at the end, adopted at LOS >= 95% (the rule for search changes).
Expected (before the run): +5 +- 8 as the true value. Power: 1000 games have an error of about +-13.5 and need about +11 to pass, so a true +5 passes in only about 1 of 5 cases; 2000 games (+-9.5, needs +8) in about 1 of 4.
A result between 0 and the bar is therefore inconclusive, not a refutation.
**Rule for this match** (user, 2026-12-31, before the start; replaces LOS >= 95% here only): 2000 games fixed, read once at the end, C2 is adopted if the result is above 0, otherwise not.
Reason: the SPRT at 10+0.1 has shown the gain, 60+1 only has to show that it does not vanish in longer games. A true +5 passes in about 85% of the cases, a true 0 in 50% (accepted).
**Result at 60+1** (2027-01-01, S159, `corh-c2-r100h-tc60`): +12.7 +- 9.4 after 2000 games (LOS 99.6%): **C2 adopted** by the rule (and by the usual one). Next: merge `corh` with `epCorr` 2 compiled in (on the user's word); every helper thread needs its own table.
**Merged** into `rel100` (4a9fa73, 2027-01-01, the user) with `epCorr` 2 compiled in: perf nodes **9161607**, the same as the match player `corh-c2`; with `epCorr=0` 9158623 as before; perft right; UCI stress 820 searches with 1 to 8 threads without a fault.
Every helper thread has its own table; all are cleared at `ucinewgame`. Speed of the merged code (S162, `r100i`): as `corh-c2` (+0.4 +- 0.3%), 3.6% below `r100h`: C2 costs about 4% nodes/s.
**Cheaper form** (2027-01-01, S163): `corhf` 059b128, the same nodes, +1.8 +- 0.3% nodes/s against `r100i` on match binaries (MEMO +0.8 +- 0.6%, S165); merged into `rel100` (cd5252f, 2027-01-01, the user). Smaller tables (0.6% cache misses) would change the nodes and need a match: not worth it alone.
Later candidate: C2 without the constant, on its own branch or parameter value, after the decision at 60+1.

### LMR: mate escape (status: open)
Less or no LMR where alpha is a being-mated score. Measure on a mate-escape test set, then SPRT [-3, 2]. 0.9.0: "LMR: mate escape".

### LMR: slow down at mates and draws that change the score (status: open, after the eval work)
The user (2026-12-17): the adaptive LMR lowers its level only on wrong reductions (a reduced move failing high); a mate,
a stalemate or a draw by repetition that changes the score is a second kind of surprise, often coming through
unreduced moves or as a fail low, which the counter never sees: it also says the search should be more careful.
Noise is the risk: terminals are common deep in the tree (repetitions in every shuffle line), so only those that matter
count: the terminal value raises alpha or makes the cut where it is found, and differs clearly from the expectation
(a draw where the eval is far from 0, any mate), weighted by depth like the re-search penalty (base^d). Forms, coarse to
fine: (1) at the root, between drafts: the root score becomes or changes through a mate or a draw, the next draft
starts at a lower level (overlaps "Score swings" below); (2) into the global counter like a wrong reduction (the
proposal as stated; acts on the whole rest of the draft after one local event); (3) locally, less LMR in the subtree
where alpha or beta is a mate or draw score (generalises "mate escape" above). Compare 2 against 1 and 3, not alone.
Measure: the rate of each signal per 1000 nodes (must be rare), the mate-escape test set (time to solution), late-cut
rates paired against the base; then SPRT at 10+0.1, decided at 60+1 on MEMO. Prediction before the first match.

### Score swings: more time and a broader next draft (status: open, for later)
The user (2026-12-07): when the root score drops, the time management gives the next drafts more time in the hope of
a rescue; the next draft could also start with a lower LMR level, so the search is broader where a rescue is looked
for. State of the code (rel100): the time factor `reds = timeProlongation osc sc` (`Main/Barbarossa.hs`) compares the
draft's score with the score of the engine's previous move (`lmvScore`), not of the previous draft: factor 1 down to a
drop of 8, then 1 + ln(drop / 8). The LMR level restarts at `epLmrIni` (8) in every draft (`Search/Core.hs`, `lv0`) and
adapts inside the draft (`moreLMR`). Form: a parameter k, the draft after a draft whose `reds` > 1 (or a drop above a
margin) starts at `epLmrIni - k` (perhaps with a higher `lmrhi`, so that the level climbs back more slowly); the drop
must reach the search's draft parameters (the root call that sets `lv0`). Comments: the adaptation raises the level
again after `epLmrLim` expected fail-lows, so the broader search lands mostly in the first part of the draft, which
is the best move's subtree (searched first); it acts only in the moves with a drop, and costs time where time is
already extended; deterministic perf nodes cannot show it (the drop comes from the previous move), so the test is in
play: an SPRT at 10+0.1, then the long time control, where the rescue time matters more. Independent of `lmrkp`
(king pressure); test after it. Before a build, the logs of timed games could show how often a draft after a drop
changes the best move (time_log.py: long moves with `reds` > 1).
The user (2026-12-07, extension): the score's swings between drafts as a signal of a complicated position, for more
time and for a broader next draft (lower LMR start level), beside the two signals in use now: the best move changes
(`ch`, `totch`) and the drop against the previous move (`reds`). State of the code: `exte` (`Main/Barbarossa.hs`,
`extendScoreMargin` 24) already reacts to a drop of more than 24 against the previous draft's score (`lsc`) or the
previous move's: then `stopByChance` does not stop early (the draft may run up to the hard limit). Not used: rises,
and the size of the swings over several drafts (e.g. the mean |score(d) - score(d-1)| of the last 3 drafts, or
fail-high / fail-low re-searches of the aspiration window). Form: a volatility measure v; time factor 1 + c v and
LMR start level `epLmrIni` - k when v is above a margin. Before a build: from Info logs of timed games
(`Draft .. Score ..` lines), the distribution of v and whether a high v at a move predicts a later best move change
or a score drop of the next moves (then it signals what the time is for).

### RFP: cut more when an opponent piece hangs (status: open)
Wrong rate 0.3x (S13).
2026-12-03, root data (TUNING-HISTORY 57): at 288k roots of 1.0.0 games the static eval is too high by more than
100 in 13.0% of the positions with a capturable opponent piece, 9.5% of the quiet ones: no support for cutting more
there. The +100 with own pieces hanging fits the data. New lever: the error depends on the phase (P(err < -100)
3.8% with full material, 13.1% in end games): a phase-dependent RFP margin, e.g. `epRFutM` scaled by phase
(mid 40, end 60), screened at 10k nodes, then SPRT [0, 5]. Not started.
2026-12-03, branch `rfpph` (local, 219c08d from rel100 f51a89c): new `epRFutME` (end game margin per depth, default
50), the margin per depth m = (`epRFutM` * gph + `epRFutME` * (256 - gph)) >> 8 with the eval's game phase (254 full
material, 0 kings and pawns). Checks: defaults 10251160 perf nodes (= rel100), perft right, no warnings, no
measurable speed cost; perf nodes a (40/60) 9549747 (-6.8%), b (35/70) 9620128 (-6.2%). Matches on MEMO, SelfPlay
10k nodes, 12800 games each (1600 pairs per shard, raised from 8000 before the start to fill the night), against
`rfpph-off.cfg` (50/50), openings 0-6399. Prediction: a +3 +- 5.1, b +1 +- 5.1
(the middle game cuts fewer nodes for the same depth; at fixed nodes that is a little more depth; the end game
margin above 60 costs as much as it saves). Above +5: an SPRT [0, 5] at 10+0.1 on MEMO.
2026-12-04, result (S78): a +2.4 +- 5.0, b +3.3 +- 5.0 (12800 games each, 10k nodes). Prediction right for a,
b within its interval. Below the +5 set for an SPRT: a small gain at fixed nodes, about +3, not enough to spend an
SPRT slot on by the rule. Open: `b` (35 / 70) as the form to take if a slot is free, or together with another
small change in one SPRT.

### RFP margins from a model of the eval error by depth (status: closed, R adopted S89; R2 no step S90)
2026-12-04, design `Search/RFP-MARGIN-MODEL.md` (side chat after TUNING-HISTORY 65, 66; script
`C:\Learn\Tune\roots\margins.py`). A margin is a quantile of eval - v_d: at the current 50 d the share of roots
(|score| <= 300) where a cut can be wrong falls from about 19% at d1 to 0.4% at d6, far from a constant risk (too
tight at small depths, generous at large ones). The root-fitted eval (66, kq 60) is no safer at the engine's
margins: no second eval. User's model: the error spread grows with depth like a saturating curve sigma0 +
(sigmaInf - sigma0) (1 - e^(-k d)) (alternative sqrt(d)); the roots give only one smeared deep point. Next: fixed
depth values v_0 .. v_6 of about 50k test roots (perf build), quantiles by depth and phase, curve fit, margin table
at constant risk, then a candidate against `rfpph` b (S78). Normal futility: same data, its own discussion later.
2026-12-04: experiment 1 done: v0 .. v10 of 50k test roots (`roots\depth\values.csv`), v0 by `SelfPlay
--perf-qs` (branch `pscqs`, local, a2d6311). Design additions: stand pat makes two tails (RFP from d1,
futility from d0), parity, in check. Next: the curve fits (experiment 2), prediction first.
2026-12-04, experiment 2 (curve fits, RFP-MARGIN-MODEL.md): the RFP tail (98% of stat - v_d, pruning zone) grows
like sqrt(d): d1 60, d6 116, d10 144; no parity effect; the risk of 50 d falls from 2.7% at d1 to 0.13% at d6.
Constant risk margins d1 .. d6: 120, 148, 168, 180, 184, 194 (about 70 + 50 sqrt(d)); middle game +10%, end
game -10% (against `rfpph` b, which raises the end game margin). The root-fitted eval is worse at small depths:
compiled stays. Futility needs the best quiet move (`--perf-quiet`), not v_d. Next: a candidate, the existing
`epRFutA` / `epRFutM` give a linear approximation without code (e.g. 100 + 15 d), a sqrt table needs a branch.
2026-12-04, matches `rfpsq` (no branch: configs for `SelfPlay-rfpph.exe`, 219c08d, already on MEMO; `epRFutME`
= `epRFutM`, so no phase): `rfpsq-a.cfg` 100 + 15 d (risk 0.55 .. 0.69% at d1 .. d6, about constant),
`rfpsq-b.cfg` 60 + 25 d (risk 1.0% at d1 falling to 0.39% at d6: more risk near the horizon), against
`rfpph-off.cfg` (0 + 50 d = rel100). Perf nodes against rel100 (10251160): a +10.0%, b +5.1% (fewer cuts at d1,
d2, where most RFP nodes are). Smoke 20 games each on mini, clean. MEMO, SelfPlay 10k nodes, 4 shards x 1600
pairs (12800 games), openings 0-6399 of `cxig/open/open-moves-uniq.fen` (as S78). Prediction: a -2 +- 5.0, b +1
+- 5.0 (the safer cuts at small depths pay for part of the nodes, not all; a fixed node budget favours more
pruning, as S78 showed). Above +5: an SPRT [0, 5] at 10+0.1; between 0 and +5: the shape is right, the scale
is the next question (one SPRT with `rfpph` b's phase split added).
Result (S79): a -10.5 +- 5.0, b -4.0 +- 5.0: wider margins at d1, d2 lose at fixed nodes, about -1 Elo per +1%
perf nodes together with S78. Constant risk is not the target; RFP only narrower than 50 d (from d4), with the
phase split of S78.
2026-12-05, user's reading of S79: not the lower risk at small depths loses, but the higher risk at large depths
(a, b take 0.6 .. 0.7% at d4 .. d6 against 0.13 .. 0.32% of 50 d; an error near the root goes more directly into
the root score). S79 cannot tell the two apart: a is both wider at d1, d2 and narrower at d5, d6 than b. Tests
that can: `futfl-2` for futility (the d1, d2 margins unchanged, only more risk at d3 .. d6: under the user's reading
it loses, under the node reading it gains; prediction +3 stays as committed), and for RFP a margin table (one value
per depth, a branch) with two forms that change one end only: L wider at d1, d2 (115, 130, then 50 d), H narrower
at d4 .. d6 (50 d up to d3, then 160, 175, 190).
2026-12-05, matches `rfptab` (local branch, 69d8bd4: `epRFut1 .. 6`, the margin per depth, 0 = linear; defaults
and a 50 d table give rel100's perf nodes 10251160 exactly): `rfptab-L.cfg` (115, 130 at d1, d2), `rfptab-H.cfg`
(160, 175, 190 at d4 .. d6) against `rfptab-off.cfg` (50 d), SelfPlay `SelfPlay-rfptab.exe` (normal build). Perf
nodes: L 11356034 (+10.8%, about all of `rfpsq` a's +10.0%), H 10293539 (+0.4%). Smoke 20 games each on mini,
clean. MEMO after `futfl`, 10k nodes, 4 shards x 1600 pairs, openings 0-6399 of `cxig/open/open-moves-uniq.fen`.
Prediction (the node reading, about -1 Elo per +1% nodes): L -8 +- 5.0, H -1 +- 5.0. The user's reading predicts
H clearly negative (more risk at d4 .. d6 at almost the same nodes). H below -5: the risk at large depths costs,
the RFP margins stay at least 50 d there; L near rfpsq a: the d1, d2 nodes explain S79.
Result `futfl` (S80): F1 -13.0 +- 5.0, F2 -0.4 +- 5.0. The wider futility margins at d1, d2 alone (F1 - F2) cost
about 12.6 at +2.3% nodes: cuts at small depths are worth more than their nodes, a risky cut there is cheap. More
risk at d3 .. d6 (F2) gains its 5.6% nodes back only to 0: the risk at larger depths costs about as much as it saves.
The flat (constant risk) futility margins are rejected; futility stays 24 << (d-1).
2026-12-05, the price of a wrong cut by depth (user's idea; RFP-MARGIN-MODEL.md experiment 6): error injection on
the local branch `errinj` (937fbcc, perf build only), forced RFP or futility cuts at one depth, root best move and
score against the clean search on 2,000 roots at depth 10. Prediction: the root change per forced cut rises from d1
to d6 by a factor 5 .. 30, RFP type above futility type, log price about linear in d.
Result: a few forced cuts per root are absorbed (root move swaps, no loss). At a high dose (12.5% of the nodes of one
depth) the loss of the root move stays below 1 cp per root at depth 10 (futility d6 1.2 cp, the only clear one), and
the forced cuts raise the node count by 3 .. 14%. The price of a wrong cut at fixed depth does not explain S79, S80:
the margins act through nodes and search dynamics; they are decided by matches at fixed nodes. Closed.
Result `rfptab` (S81): L -13.2 +- 5.0, H -2.0 +- 5.0. L alone repeats `rfpsq` a (the wider d1, d2 margins explain
S79); H (more risk at d4 .. d6, the same nodes) is not clearly negative, the user's reading is not confirmed, and it
gains nothing: RFP stays 50 d. Left in this block: more cuts at d1, d2 (finding 35's D for futility, 16 / 32; a
narrower RFP at d1, d2), not started.
2026-12-05, matches `lowd` (no branch: configs for `SelfPlay-rfptab.exe`, 69d8bd4, on MEMO since `rfptab`): more cuts
at d1, d2 only, the rest as rel100. `lowd-R.cfg` RFP 35, 75 at d1, d2 (now 50, 100), `lowd-F.cfg` futility 16, 32 at
d1, d2 (now 24, 48; finding 35's D), each against `rfptab-off.cfg` (= rel100). Perf nodes against rel100 (10251160,
`rfptab` perf build, `roots\lowd`): R 9859234 (-3.8%), F 9928958 (-3.1%); not played: R2 25, 60 (-4.5%), F2 12, 24
(-5.0%). Smoke 20 games each on mini, clean. MEMO, 10k nodes, 4 shards x 1600 pairs, openings 0-6399 of
`cxig/open/open-moves-uniq.fen`. Prediction: R +3 +- 5.0, F +2 +- 5.0 (the node rule gives +3.8, +3.1; S80, S81 say
the cuts at d1, d2 are worth at least their nodes, finding 35 that narrower futility margins lost at 50k nodes, D
-23.5 +- 26.7 on 400 games: the risk grows as the margin shrinks, so a little below the node rule). Above +5: an SPRT
[0, 5] at 10+0.1 and the next step (R2, F2); between 0 and +5: R and F together; below 0: the d1, d2 margins are at
their optimum, the block closes.
2026-12-05, depth at 10k nodes measured (Methods, "Depth by budget"): completed depth 6.6, so at 10k a d4 .. d6 node
lies 1 .. 3 plies below the root, and the readings on the risk at large depths (S80 F2, S81 H) rest on a budget that
overstates its price. To re-run when MEMO has free slots, at 10+0.1 (depth about 10): `rfptab` H (RFP 160, 175, 190 at d4
.. d6) and F2 (futility 24/48/76/80/80/80), each against rel100 (fast UCI build of `rfptab`, `-p` settings), prediction
before. The user (2026-12-05): the gain potential of the margins looks small, at least at these depths; the re-runs
check the large-depth readings, they are not expected to bring much.
Result `lowd` (S82): R +6.2 +- 5.0, F +3.0 +- 5.0 (prediction +3, +2: right, both within). Both gain about their nodes
(-3.8%, -3.1%); R the first margin change above +5 since S78. Next (committed rule): R to an SPRT [0, 5] at 10+0.1 (fast
UCI build of `rfptab`, `-p epRFut1=35,epRFut2=75` against rel100), R2 (25, 60) and R+F at 10k; prediction before each.
2026-12-05, prepared: (1) SPRT `rfptab-lowdR-r100b-tc10` on MEMO, `rfptab` fast build (69d8bd4) as `rfptab-lowdR`
with `-p epRFut1=35,epRFut2=75` against `r100b` (frozen 9cf06a0, the base of `rfptab`; the rfptab defaults equal it),
10+0.1, hash 16, [0, 5], up to 10000 rounds, openings from 21981. Smokes on mini, 16 games each at 10+0.1: defaults
against `r100b` 9.5 / 16, R 9.0 / 16 (a first R smoke 0.5 / 8, broken off: noise), all terminations normal. (2) 10k
nodes as S82 against `rfptab-off.cfg`: R2 (`lowd-R2.cfg`, RFP 25, 60 at d1, d2; perf nodes -4.5%) and R+F (`lowd-RF.cfg`,
RFP 35, 75 and futility 16, 32; -5.6%, less than the -6.9% of the sum: the two prune partly the same nodes); smoke 20
games each on mini, clean.
Prediction: (1) +1.5 at 10+0.1 (depth about 10: the Elo per 1% nodes is smaller than at 10k, and all earlier SPRT
predictions were too optimistic, Methods), H0 more likely than H1 (60 : 40); (2) R2 +5 +- 5.0 (more nodes saved than R,
the risk at d1 rises: no more than R), R+F +7 +- 5.0 (below the sum +9.2 of S82, as the nodes). If the SPRT accepts H1:
a fixed match at 60+1 decides (Methods); if R2 or R+F beat R by more than 3 at 10k, they replace R in the next timed test.
Result R2 (S83, 2026-12-06): +8.0 +- 5.0 (prediction +5: right, within). More than its nodes (-4.5%), as R; only +1.8
above R, below the rule's 3: R stays the timed candidate. The d1, d2 RFP margins still gain at 10k when narrowed;
an upper bound (depth 6.6).
Result R+F (S83): +6.1 +- 5.0 (prediction +7: right, within). As R alone, less than its nodes (-5.6%): the narrower
futility adds nothing on top of the narrower RFP. Futility stays as rel100; the line goes on with RFP at d1, d2 only.
2026-12-06, prepared: R3 at 10k nodes as S83 (`lowd-R3.cfg`, RFP 15, 45 at d1, d2, the rest as rel100), against
`rfptab-off.cfg`, MEMO slot 2, 12800 games, openings 0-6399; to find where narrowing turns. Perf nodes -11.5% (9067546
against 10251160; R2 -4.5%): the step 25 -> 15 at d1 cuts far more than 35 -> 25, a margin of 15 lies inside the bulk of
the static eval's error at d1 (futility at d1 is 24). Smoke 20 games on mini, clean.
Prediction: +5 +- 5.0, below R2 (+8.0) and far below the node rule (+11.5): the risk at d1 rises fast below 25 (the
harmful share of futility at d1 was 9.2% already at 24, experiment 5). If R3 beats R2 by more than 3, it replaces R2
as the narrow option; if it falls below R (+6.2), 25, 60 is about the turn.
Result R3 (S84, 2026-12-06): +7.4 +- 5.0 (prediction +5: right, within). A plateau at 10k: R +6.2, R2 +8.0, R3 +7.4
for -3.8%, -4.5%, -11.5% nodes; the turn is about at R2, narrower is not tested further. R stays the timed candidate
(SPRT running), R2 next.
2026-12-06, prepared: the re-runs at 10+0.1 of the large-depth margins (Methods, "Depth by budget"), MEMO slot 2, one
after the other, each an SPRT [0, 5], hash 16, up to 10000 rounds, `rfptab` fast build (69d8bd4) with `-p` against
`r100b`: (1) `rfptab-F2-r100b-tc10`, futility 24/48/76/80/80/80 (`epFutil3=76,epFutil4=80,epFutil5=80,epFutil6=80`;
S80 at 10k -0.4), openings 31981-41980; (2) `rfptab-H-r100b-tc10`, RFP 160, 175, 190 at d4 .. d6
(`epRFut4=160,epRFut5=175,epRFut6=190`; S81 at 10k -2.0), openings 41981-51980. Perf nodes at depth 10 (`rfptab` perf
build, against 10251160): F2 9679396 (-5.6%), H 10293539 (+0.4%: the narrower RFP at d4 .. d6 saves no nodes at depth
10, the cuts it adds are made a little later by other prunings). Smokes on mini, 16 games each at 10+0.1, hash 16:
F2 6.5 / 16, H 7.0 / 16, no time losses, the parameters in the manifest.
Prediction: F2 +1.5 (nodes -5.6% at a depth where 1% is worth less than at 10k; the risk at d3 .. d6 is small,
experiment 5, but at 10k it ate the nodes), H0 more likely than H1 (60 : 40). H -1 (no nodes saved, only risk), H0
(90 : 10); H checks only whether 10k overstated its price (-2.0); it may be skipped when MEMO is wanted for else.
If F2 accepts H1: a fixed match at 60+1 decides (Methods), together with R if that passes.
Result F2 (S85, 2026-12-06): -25.1 +- 13.3 in 1246 games, H0 (prediction +1.5: wrong). The risk at d3 .. d6 costs more
with depth, not less (Methods, "Depth by budget", corrected). H is expected to lose too (no nodes saved at depth 10, risk
deeper in the tree); it stays queued only as the check of that reading, at the user's choice.
2026-12-06: H not played (the user): S85 is reading enough; margins at d3 and above stay as rel100.
Result R (S87, 2026-12-07): SPRT at 10+0.1 +6.1 +- 4.9 in 10026 games, H1 accepted (prediction +1.5, H0 more likely:
wrong, too low). The d1, d2 margins gain at depth 10 as at 10k (+6.2): risk at the horizon stays cheap with depth (the
mirror of S85). Next (committed rule): a fixed match at 60+1 decides R (Methods); R2 the next timed form.
2026-12-07, prepared: R at 60+1, fixed games, two pooled batches on MEMO in parallel (slots 1 and 2, lab `MATCHES.md`
"Pooled batches"; planned before the first: 2 batches, no batch read before the pooling): `rfptab-lowdR-r100b-tc60-b1`
(openings 51981-52480) and `-b2` (52481-52980), each 500 rounds (1000 games, about 17 h), hash 64, `rfptab` fast
(69d8bd4) as `rfptab-lowdR` with `-p epRFut1=35,epRFut2=75` against `r100b`. Pooled: 2000 games, about +- 10. Smoke on
mini, 16 games at 10+0.1, hash 64: 6.0 / 16, all terminations normal, the parameters in the manifest.
Prediction: +4 +- 10 pooled (the gain at the horizon held from 10k to 10+0.1, S87; at depth 14 the d1, d2 nodes are a
smaller part of the work, so a little less), LOS >= 95% less likely than not (35 : 65). Decision (Methods): LOS >= 95%
adopts R (merge of the defaults 35, 75 into rel100 on the user's request); below, with a non-negative result, R is not
adopted yet and the user chooses between more batches and R2 at 10+0.1; a negative result rejects R for the long time
controls.
Result R at 60+1 (S89, 2026-12-08): pooled +12.3 +- 9.4 in 2000 games, LOS 99.49% (b1 +0.7, b2 +24.0; a 2.4 sigma
spread between the batches, noted). Prediction +4 +- 10, LOS >= 95% less likely: wrong, too low. By the committed rule R
is adopted: the defaults `epRFut1` 35, `epRFut2` 75 into rel100 on the user's request (a new frozen base after the merge,
perf nodes 9859234 expected). Next: R2 (25, 60) at 10+0.1 against that base, prediction before.
2026-12-08, merged (the user): `rfptab` 9c8a23e (defaults `epRFut1` 35, `epRFut2` 75) into rel100 (656e9ad, identity
325c6f6); perf nodes 9859234 (= R of S82). Frozen base `r100c` (10c84a8) from 325c6f6.
2026-12-09, prepared: R2 against R directly at 10k nodes, `lowd-R2-R-10k` on MEMO (slot 2, next to the `lmrkp` SPRT):
`lowd-R2.cfg` (RFP 25, 60 at d1, d2) against `lowd-R.cfg` (35, 75 = the new rel100), SelfPlay `SelfPlay-rfptab.exe`
(69d8bd4, both configs on MEMO), 4 shards x 1600 pairs (12800 games), openings 0-6399 as S82 .. S84. Why: R2 and R
were only measured against the old rel100 (+8.0, +6.2, each +- 5.0); their difference is noise, and an SPRT of R2
against `r100c` at 10+0.1 would test a step of 1 .. 2 Elo, most likely long and H0. The direct 10k match screens the
step cheaply (about 4 h). Prediction: +1.0 +- 5.0 (the step of S83, the plateau of S84). Decision: above +5 an SPRT
[0, 5] at 10+0.1 of R2 against `r100c` (`-p epRFut1=25,epRFut2=60`), prediction before; below +5 R stays the form,
the d1, d2 margins close.
Result R2 against R (S90, 2026-12-09): +1.8 +- 5.0 (prediction +1.0: right). Below +5: R stays, no timed R2. The
block is closed (status line): R adopted, d3 and above as rel100 (S85), futility as rel100 (S80, S83), king pressure
closed (S86, S88). Left in it for later only the large-depth re-runs that were set aside by the user (2026-12-06).
2026-12-04, experiment 5 (normal futility, RFP-MARGIN-MODEL.md): finding 35 repeated on the 50k roots with
`--perf-quiet -d 6`, in check apart. Prediction: harmful at the current margins d1 13 .. 18% falling to d6 0.2 ..
0.4%, the transition needs the largest margins, in check at least 20% less harmful at d1 .. d3.
Result: harmful at the current margins d1 9.2%, d2 3.3%, d3 1.0%, d4 0.17%, d5, d6 about 0 (below the prediction
and below 35); the tail is nearly flat in d (margins at 2% risk 56, 64, 76, 76, 80, 80 against 24 .. 768): the
doubling prunes riskily at d1, d2 and almost nothing from d4. In check less harmful at d1, d2 (-52%, -35%).
Candidates as configs (`epFutil1 .. 6`): F1 56/64/76/80/80/80, F2 24/48/76/80/80/80; 10k nodes on MEMO after
`rfpsq`, prediction before.
2026-12-04, matches `futfl` (no branch: configs for `SelfPlay-rfpph.exe`, 219c08d, on MEMO): `futfl-1.cfg` F1,
`futfl-2.cfg` F2, each with `rfpph-off.cfg`'s RFP (= rel100) against `rfpph-off.cfg`. Perf nodes against rel100
(10251160): F1 9900634 (-3.4%), F2 9679396 (-5.6%). Smoke 20 games each on mini, clean. MEMO after `rfpsq`,
SelfPlay 10k nodes, 4 shards x 1600 pairs (12800 games), openings 0-6399 of `cxig/open/open-moves-uniq.fen` (as
S78, `rfpsq`). Prediction: F1 +1 +- 5.0, F2 +3 +- 5.0 (the risk moves from d1, d2 to d3 .. d6, where the current
margins prune nothing; at a fixed node budget more pruning pays, S78; 35's small tests point the other way).
Above +5: an SPRT [0, 5] at 10+0.1; F2 above F1: the d1, d2 margins stay, the flat rest is the gain.

### King pressure and futility: what the loss test of king terms misses (status: closed, S86, S88, king-attack set)
The user (2026-12-06): king safety terms (mobility in the king zone, on the king files) were rejected by an almost zero
loss gain (findings 44, 45). The loss weighs all positions alike against the result; it does not see the effect of a
term on futility. Futility is decided per node (`isPruneFutil`: static + margin <= alpha, then all prunable quiet moves
skipped); with a king pressure term the attacker's static score rises where its pieces press the king, fewer such
nodes prune, the quiet moves that build the attack are searched, and one ply later the defender's static score shows
the threat (RFP, stand pat). Already in the engine: `canPruneMove` never prunes checks, passed pawn moves and a quiet
queen move that starts an attack on the king zone when there is pressure (`newQueenAttack`).
Test (2026-12-06, no engine change): on the roots of experiment 5 (`Search/RFP-MARGIN-MODEL.md`, 50k roots,
`roots\depth\quiet-*.csv`, harmful cut at d: Q_d > max(R_d, static + 24 << (d-1))), king zone features per root from
the FEN (the mover's attacks on the opponent king zone, its attacking pieces, quiet moves that add attacks on the zone,
open files at the king, the opponent's shelter; the same against the mover's own king), against a control set (phase,
queens, total mobility of both sides). Measures per d1 .. d3: harmful share by feature group, the margins at 2% risk
by group (as the phase groups of experiment 5), and the gain in AUC of a logistic model with the king features over
the control set (5-fold).
Prediction (before the features are computed): the king pressure of the mover raises the harmful share, at d1 the top
fifth against roots without attacks on the zone 1.5 .. 2x, at d2, d3 more (2 .. 3x); the margin at 2% risk 20 .. 30%
above the low group; the strongest feature the number of quiet moves that add attacks on the zone; the AUC gain over
the controls small, +0.01 .. +0.03 (the total mobility carries part of it); pressure against the mover's own king
raises the harm less (1.2 .. 1.5x). Decision: a ratio of 2x or more at d1, d2 with an AUC gain of +0.02 or more makes a
king pressure margin for futility (and for RFP of the defender) a candidate at 10k nodes, a cheaper form than an eval
term; below, the rejected king terms lose nothing through futility either.
Result (2026-12-06, `roots\depth\kpfut.py`, `kpfut.txt`; 39,008 roots not in check): weak for futility. Harmful at
d1 (all 9.2%): by the quiet moves that add attacks on the zone 8.1 .. 8.5% in the lower four groups, 12.2% in the top
quarter (5 .. 22 moves; 1.5x), but by the mover's mobility alone 6.3% .. 11.0% (1.7x), the same gradient; by attacked
zone squares or attacking pieces flat (8.3 .. 10.9%), open files 10.2 against 9.0%. At d2, d3 no group above 1.4x
(but 250 roots with 3+ attackers at d3: 2.4%, 6 cuts). Margins at 2% risk by group 52 .. 68 at d1 (all 56), +14% at
most. AUC over the controls: d1 +0.019, d2 +0.000, d3 +0.017; the defence features add nothing. Prediction: the d1
ratio at its low end, the strongest feature right, the AUC gain right; d2, d3 (2 .. 3x) and the margins (+20 .. 30%)
wrong, too high.
Added after the prediction (`kprfp.py`, `kprfp.txt`), the second half of the user's mechanism, RFP of the side whose
king is pressed (experiment 2's error stat - v_d > 50 d on the same rows): with 3+ opponent pieces attacking its king
zone (365 roots, 0.9%) the error is 4.9 / 3.6 / 1.6% at d1 / d2 / d3 against 2.8 / 0.9 / 0.5% without attackers
(1.8x, 3.9x, 3.2x), the 98% quantile 112 .. 124 against 56 .. 92; with 2 attackers 1.2 .. 1.9x. The side to move's own
attacks raise its RFP error too (3+ attacked zone squares 1.5 .. 1.9x: the static overrates the attacker). AUC over
the controls +0.005 .. +0.010.
Reading: futility does not lose much by the missing king terms: the quiet moves that build an attack are pruned about
as often wrongly as any quiet move in a position with many moves, and `canPruneMove` already keeps checks and the
queen's approach. The loss readings of 44, 45 stand for futility. RFP has a concentrated signal: with 3 or more
attackers on the king zone a static score over beta is twice to four times as often wrong, but in under 1% of the
nodes; a form (no RFP, or the margin +50, when 3+ opponent pieces attack the king zone; the attack bitboards are at
hand) costs few nodes and could gain only a little; a 10k screen is the test, low priority (expected within +- 3).
2026-12-06, built: branch `rfpka` (local; identity 518d42a, feature 16ce020, from rel100 17a73d0, a feature
session), `epRFutK` (cp, 0 = off) extra RFP margin when at least `epRFutKN` (3) enemy pieces attack the own king zone
(`Search.Core.kingPressed`, tested only when the plain RFP would cut). Perf build, tests.fen d10: defaults 10251160
(= rel100), K 50 10208195 (-0.42%), K 1000 (no RFP there) 10251756 (+0.01%); touched 0.42% of the RFP cut
candidates (the roots gave 0.9% of nodes), counts checked against python-chess; perft right.
Prepared: 10k nodes on MEMO slot 2, one after the other, SelfPlay `SelfPlay-rfpka.exe` (normal flavour) against
`rfpka-off.cfg` (= rel100), 12800 games each, openings 0-6399: `rfpka-K1000-10k` (no RFP when pressed), then
`rfpka-K50-10k`. Smoke 20 games each on mini.
Prediction: K1000 +1 +- 5.0, K50 +0.5 +- 5.0: the cuts touched are 0.4% and about 3% of them wrong (98% quantile of
the error twice the margin), so the gain is well under 1 Elo by the size of the effect; both results inside +- 5,
undecided. 10k understates the price of risk deeper in the tree (S85), so a timed SPRT is the only test that could
show it, and a [0, 5] SPRT cannot resolve below 1 Elo either. If K1000 shows +5 or more, an SPRT at 10+0.1 follows;
otherwise the form is recorded as harmless and too small to measure, and not merged.
Result K1000 (S86, 2026-12-07): -0.2 +- 5.0 in 12800 games (prediction +1 +- 5: right). Below +5: no SPRT, not
merged; K50 runs as prepared.
Result K50 (S88, 2026-12-07): -1.4 +- 5.0 (prediction +0.5 +- 5: right). Closed: the signal is real but in under 1% of
the nodes, too rare to show in play; `rfpka` not merged (the branch stays, its commits are cited here).
2026-12-07, the user: self-play cannot show this (both sides share the blind spot); against stronger engines a missed
attack may cost a game now and then (one loss instead of a draw in 6 games would be about -60 Elo; S86/S88 exclude
that size in self-play), and the window may be short (Barbarossa sees the threat one move later, the drop may be
small). Look at the games against other engines (`C:\Learn\Data\kingatt`, DATA.md): per move of Barbarossa its
score drop from its previous move, the opponent's score of the move before (gap = own + opponent's score: how much
more optimistic Barbarossa is about almost the same position) and the enemy N, B, R, Q on its king zone.
Result, the `bsw` gauntlet (4000 games of `r100b` against Cadence, GreKo, MagicTree, Pluto at 10+0.1; 142k moves with
|score| < 3, more than 10 pieces): drops of 0.5 or more per move with 0 / 1 / 2 / 3+ attackers 4.9 / 7.2 / 10.2 /
14.3% (by material and by the own attack the same order); the opponents in the same games under pressure on their
king 3.1 / 4.1 / 6.3 / 10.3%: the same relative rise, so drops under pressure are a property of sharp positions, not
Barbarossa's alone. The difference is the gap: Barbarossa's optimism over the opponent rises with the pressure on its
own king, +0.94 / +1.14 / +1.50 / +1.81, while the opponents' rises hardly with the pressure on theirs, +0.66 / +0.69 /
+0.70 / +0.75. Short window: no; drops right after the pressure rose are as frequent as while it stays (6.8 against
7.2% at 1, 11.4 against 10.2% at 2), the misjudgement lasts over several moves. The 41 tournament games (12m+8, 0.9.0,
picked, mostly losses) show the same pattern.
Reading: the signal points at the eval, not at the pruning: Barbarossa rates the danger to its own king lower than
the stronger engines do (by about 0.2 .. 0.9 pawns, growing with the attackers), over several moves; when it attacks,
it agrees with them. A per-node pruning change cannot fix that (S86, S88). Caveats: the engines' score scales differ
(the base gap +0.94 includes them), the opponents may overrate attacks, and correlation is not a missed move. Next
(proposal): a set of these positions (2+ attackers on Barbarossa's king, gap >= 1; thousands in the gauntlet) as a
targeted test for king terms: which features explain the gap (pawn storm, open files, safe checks, attacker
weights), fitted against the stronger engine's score or the game result on that set, then checked in play against
the stronger engines (the `bsw` lesson: a gain on a selected set must still show there).
2026-12-07, the set built (BarbarossaTuning `kingatt_set.py`, `kingatt_fit.py`, `kingatt_bias.py`; data
`C:\Learn\Tune\kingatt`): from the `bsw` gauntlet (`r100b` against the 4 engines, 4000 games), the quiet leaves of
Barbarossa's searches with |root score| <= 3, group press (2+ attackers on its king zone at the root, 25.5k
positions, 2965 games) and ctrl (no attacker, every 4th such move, 18k positions), labelled with the game result;
TuneSGD -X export (`rfpph` build, eval = rel100), candidate sets `katt`, `storm`, `shelq` (hv_feat.py).
Result 1, the question itself (Barbarossa's view, a calibration of eval to result fitted on ctrl): Barbarossa scores
below its eval's prediction in both groups, by the opponents' strength: ctrl -0.138, press -0.112 (s.e. 0.002;
eval bins and opponents alike). Under pressure it does not do worse than its eval says; if anything a little better
(the press bias equals ctrl's with its eval shifted by +18 cp, i.e. slightly too pessimistic). Its eval there is
already lower (mean -41 cp against -1 on ctrl): it sees the pressure.
Result 2, the features (leaf's view, train shards 1-3, test 4, loss gain over the eval alone): `katt` (attackers per
piece type, weighted, zone, checks) -0.82% on press, +0.13% on ctrl; one model on both -0.67% / +0.51%. `storm`
-0.47% / -0.07% (joint -0.30 / +0.08), `shelq` and the compiled king columns about 0. The attacker counts make
sharp positions more decisive for either side; they are no blind spot of one side and do not carry to ctrl.
Reading: the earlier reading (the eval underrates the danger to its own king) is withdrawn: the growing gap to the
opponents' scores is theirs (their scale, or their optimism when attacking), not a misjudgement that costs results.
King terms in the eval: no evidence here for more weight; the `katt` gain is below the bar and does not generalize.
The idea is closed for the eval as well (status line updated); the set stays for later king terms.
2026-12-07, LMR under king pressure (the user: quiet moves that change the king safety may sit late in the move list
and be reduced; less LMR in nodes with king attackers, either side). Diagnostic before any lever: branch `lmrka`
(local, 25d3a23, from `rfpka`; census build only, search unchanged: tests.fen d10 10251160 nodes) splits the LMR
census (`lmrcensus`) by the node's king pressure (2+ enemy N, B, R, Q on a king zone): none, the mover's king, the
other king (the mover attacks), both. Deterministic perf build at depth 10 on 1500 roots of each group of the
king-attack set (`C:\Learn\Tune\roots\lmrka`, 485M nodes, 45.7M reduced searches; BarbarossaTuning `kingatt_lmr.py`).
Result, per reduced search: fail high (re-searched) / confirmed by the full depth re-search (the reduction hid a
cut), standardized to the cells (level, d1, w) of the nodes without pressure:
none 0.46% / 0.22%; the mover's king pressed 0.53% / 0.29% (1.3x); the other king pressed 0.63% / 0.42% (1.9x);
both 0.72% / 0.47% (2.1x). Same order in every d1 and w class (e.g. d1 4-6: 0.14, 0.18, 0.32, 0.36% confirmed).
Nodes with pressure hold 35% of the reduced searches (the other king or both: 18%).
Reading: the user's mechanism is there, mainly for the attacker: in nodes where the side to move presses the other
king, its reduced quiet moves turn out to cut about twice as often; the defender's own moves only 1.3x. The census
sees only the wrong reductions the re-search repairs (at the cost of the re-search); those that fail low wrongly
stay invisible and are assumed to scale alike. Absolute rates stay small (under 0.5% of the reduced searches), so a
gain needs a cheap form. Lever (proposal): one reduction step less (or the LMR level -k) in nodes where the mover
has 2+ pieces on the other king's zone (`kingPressedYo`), first form attacker only, second form both; perf nodes
first, then an SPRT [0, 5] at 10+0.1 (LMR effects grow with depth: no 10k screen), prediction before.
2026-12-07, built (the user chose the level offset): branch `lmrkp` (local; identity 5ca20e9, feature 8aa4270, from
rel100 7182bff; a feature session). `epLmrKA` (levels, 0 = off), `epLmrKAN` (attackers, 2), `epLmrKAS` (0: only when
the mover presses the other king, `kingPressedYo`; 1: also its own king pressed, `kingPressed`); in a pressed node the
two `reduceLmr` lookups use max 0 (lmrlv - k), `lmrlv` and `moreLMR` unchanged; the offset is a lazy field of the node
state, tested at most once per node, not at all when off. Perf build, tests.fen d10: defaults 10251160 (= rel100, same
time); KA 2 10484928 (+2.3%), KA 4 10603019 (+3.4%), KA 2 S 1 10646185 (+3.9%), KA 4 S 1 10843462 (+5.8%); time
+2 .. +7% alike. Perft right, no warnings.
2026-12-07, a look in games (the user; not counted): mini, 12 games at 60+1, hash 64, 2 parallel, `lmrkp` fast
(8aa4270) with `epLmrKA=2` against `r100b`, from 6 balanced positions of the king-attack set (3 attackers on the side
to move's king, both engines' scores within +- 0.6, 20-25 pieces; `C:\Learn\Tune\kingatt\open-kingatt-6.epd`),
colours reversed (`hvar\fast\lmrkp-k2-r100b-tc60-ka6`). lmrkp +1 =9 -2; depth 17.2 against 18.1. The defender of
the start position won all 3 decisive games (lmrkp twice as attacker lost, once as defender won); at the turning
points 0 .. 2 attackers on the loser's king and 8 .. 18 pieces: the attacks dissolved into exchanges, and the losses
came later (a slow drift in game 2, the opponent's eval ahead at every drop; a king walk in an endgame in game 5).
No game turned on a king attack in which the lever acts; 12 games show nothing about it either way.
2026-12-07, 200 games on mini at 10+0.1, hash 16, 2 parallel, the same players, from 100 balanced positions of the
king-attack set (88 with 3 attackers on the side to move's king, 8 with 2, 4 with 4; one position drawn 3 times;
`C:\Learn\Tune\kingatt\open-kingatt-100.epd`), colours reversed, sequential (`hvar\fast\lmrkp-k2-r100b-tc10-ka100`):
lmrkp 52.5% (+42 =126 -32; about +17 +- 24, LOS 91%), as attacker of the start position 51.0%, as defender 54.0%; no
time losses. Of the 74 decisive games the start attacker lost 40, the defender 34; the loser's king had at most 2.7
attackers on average during the game (3+: 49 games): the games are about king attacks. A weak positive hint, not
specific to the attacker side, as the census suggested; not significant. Targeted positions concentrate the effect:
in normal games the lever acts in fewer nodes. The SPRT at 10+0.1 from normal openings decides.
2026-12-07, prepared: SPRT `lmrkp-k2-r100b-tc10` on MEMO, queued after the R batches at 60+1 (one slot), [0, 5],
10+0.1, hash 16, up to 10000 rounds, openings from 52981 (`open-moves-uniq-fm1.fen`), `lmrkp` fast (8aa4270) as
`lmrkp-k2` with `-p epLmrKA=2` (attacker only, 2 attackers) against `r100b`. The 200 games from king-attack positions
(10+0.1, hash 16, the exact players; no time losses) serve as the smoke. Zip `lmrkp-fast` (SHA-256 37BE3429AED8).
Prediction: +1.5, H0 more likely than H1 (65 : 35). Reasons: the wrong reductions it repairs are under 0.5% of the
reduced searches in 18% of them; the nodes cost +2.3% (about -2 Elo at this depth by the node rule); the targeted
games gave +17 +- 24 where every game is about a king attack, in normal games a fraction of that; LMR changes act
more with depth, so 10+0.1 understates rather than overstates. If H1: a fixed match at 60+1 (Methods); then the forms
k 4 and S 1 at 10+0.1. If H0 near 0: k 4 is not tried (more nodes for the same repairs); the idea is recorded as
measured.
Result (S91, 2026-12-09): -6.6 +- 7.7 in 4124 games, H0 (prediction +1.5, H0 more likely: right for the decision, too
high). The repairs are too rare for their +2.3% nodes. k 4 and S 1 not tried, `lmrkp` not merged: king pressure as a
search condition is closed for RFP, futility and LMR (S86, S88, S91).

### Brainstorming: smooth reductions, self-measuring pruning (status: idea, for later)
User's ideas, 2026-12-03, not yet designed:
- Probabilistic LMR. The reduction jumps by a whole ply from one quiet move to the next of the same node, so the
  reduction as a function of the move number w is a staircase. Take a continuous target reduction r(w) (and depth)
  and reduce by floor(r) or floor(r) + 1 with probability frac(r): every search still has an integer reduction,
  but the average follows the formula. The random bit must be cheap and reproducible: a hash of the Zobrist key,
  the ply and w (no global generator), so the perf build stays deterministic and a position gets the same
  reduction when searched again (TT consistency). Test: perf nodes and cut rates first, then 10k nodes, SPRT
  [0, 5].
- Pruning that measures itself (futility, RFP, perhaps null move): when the condition to prune holds, now and
  then (e.g. 1 in 64, chosen by the same kind of hash) search the move or node anyway and record whether the
  pruning would have been wrong (the move raised alpha / the node did not fail high). The counts per depth (and
  phase, finding 57) give the error rate of each margin at no great cost, and the margins can be adjusted from
  them: offline as a measurement for retuning, or online within a game. Online adaptation makes the search
  depend on its history (not deterministic across positions); the measurement alone is the first step and
  answers how wrong the current margins are where the engine really prunes.

### Two evals: a cheap one everywhere, the full one near the limit (status: idea, for later; design only)
The user (2026-12-26): expensive eval terms bring strength but cost too much time; use two evals in the search, the cheap one at every
node, the expensive one (including the first) where a position needs more thought; criteria to choose; maybe mark the TT entries.
Design (2026-12-26, nothing measured or built):
- Known relatives (from memory, not looked up): lazy evaluation; Stockfish's small and big network, chosen by the size of the score,
  the big one also when the small one's result is close.
- Criterion: the distance to the limit. The search asks the static eval mostly for a comparison (QS stand pat and delta cut, RFP,
  futility, null move trigger). Cheap eval E1; if it is farther from the limit than a margin M, decide with E1, else compute the full
  E2. Where |E2 - E1| <= M holds, every decision is that of E2 everywhere: the same search, faster; so no mark in the TT. The search
  is fail-hard: outside the window the exact value is dropped. The eval cache (`Hash.EvalTab`) needs a flag "E1 only / full".
  To check: places which use the value itself (QS score inside the window, the futility and RFP margins with E1).
- Other criteria, weaker: remaining depth (almost free, but higher in the tree the eval only steers pruning, and a pruning eval of the
  same terms cut no safer, TUNING-HISTORY 65; new terms untested, Y4); kind of position (the score jumps when the kind changes).
- E1 is fitted to predict E2, not E2 with terms left out: a small, unbiased rest makes M small.
Uses, expected:
- The attack terms of family B: not rescued. -12.8% nodes/s and -15.7 +- 10.9 at 10+0.1 (S98), the speed read as about 12 Elo: even
  free about -4 +- 11.
- Today's ring eval as E2, material + PST (incremental) as E1: a pure speed gain. The full eval takes about 1 us (PROFILING.md, ringspd),
  perhaps a quarter of the node time; 30% skipped would be about +7% nodes/s (the 30% is a guess).
- A hidden layer on the ring sums (later eval work): the best use, the expensive part may then cost much more.
Risk: M. If the rest can move the score by several pawns, few nodes skip the full eval.
First step (a count, search unchanged): the distribution of E2 - E1 (after a fit of E1) and, per use, the distance of E1 to the limit; from
both the share of evals saved against the share of wrong decisions. Below about 20% saved: dropped for today's eval; 40% or more:
build it, first as a speed gain.

### A learned search policy (status: idea, long term)
The user (2026-12-17): NNUE unified the eval (learned from a loss over many positions), the search is still hand-made
(reductions, extensions, pruning shaped by hand and tuned ad hoc). A small net could choose the action at a node or
move (search at full depth, reduce by r, prune, cut), from the static eval, ply, remaining depth, move number, alpha
and beta, trained by reinforcement in games against the previous search with the same eval. Comments (2026-12-17):
- Inputs relative, not absolute: eval - alpha, beta - alpha, PV / non-PV, in check, depth; and per move, since
  reductions and pruning are decisions per move: its index, capture, check, history and killer status.
- Game results are far too sparse a signal for millions of decisions per game. Better supervised labels from the
  search itself: would the full search of this move have changed the result (the reduced move that fails high, the
  pruned move that would have raised alpha)? "Pruning that measures itself" (above) and the LMR re-searches give these
  labels; the net learns P(the decision is wrong | features), a hand-set or matched mapping turns it into reductions
  and margins. Games and SPRTs judge the mapping, not each decision.
- The tree shifts with the policy: train in rounds on the new tree (on-policy, as the eval rounds of 0.8.0).
- Cost: called at every node or move, it must be much cheaper than the eval; a tiny MLP or a lookup-friendly form.
- First step: one table replaced (the LMR reduction as a learned function of more inputs, the adaptive level kept on
  top), then the futility and RFP margins. The radical end point (all actions from one net) is what policy-guided
  search (MCTS with a policy net) already is; the alpha-beta form stays the open part.

### Parked forms with a reopening condition
| Idea | Form, result | Reopen when | 0.9.0 block |
|---|---|---|---|
| Less LMR in PV nodes | PV 1 -6.7 H0 (S34) | user: a second chance at 60+1, PV reductions out of the level credit | Lower LMR start level, less LMR in PV nodes |
| LMR cap, ramp | cap 15 decided (S72); cap 11, Lim at long time controls not played | the LMR changes | LMR cap depending on the size of the search |
| Aspiration windows | no node gain with `epPvsNt=1` (S60) | game test of w 50/75 with growth 4, low priority | Aspiration windows |
| RFP passer on rank 6/7 | P100 -0.4 +- 7.9 (S69) | RFP margins retuned, endgame losses to passers | RFP: no cut with an opponent passer on rank 6/7 |
| Mate bound guards | `mbnd` -5.5 H0 (S54); fixes without guards merged (`mbsp`) | mate distance scores (since 2026-12-25 in `rel100`, S133: can be tried again), or guards only in PV nodes | Null move and QS delta cut at a mate bound |
| Late move pruning | -7.6 on `chcm` (S28), loses with depth | `improving` and history in the LMR are in | Late move pruning |
| History malus | at the floor (S21) | another bonus scale, continuation history | History malus |
| History bonus by depth | no effect (S18, S20) | timed games at depth cheap | History bonus by remaining depth |
| Root overflow fixes | -4.1, -3.4 (S29): keep the bug | the bonus changes | Overflow of the history bonus at the root |
| History in the LMR | G24 B1 -3.6, G24 -9.9 (S32) | the LMR changes; rank in the node not tried | History and depth in the LMR |

## Closed

| Idea | Status | Result, reading | S |
|---|---|---|---|
| Singular extensions (D8, margin 2 cp per depth, not in check, second move cut; `sngl8`) | adopted (merged 2026-12-27) | +42.0 +- 15.4 at 10+0.1, **+25.1 +- 13.5 at 60+1**; +21 to 28% nodes per depth. Not played: other depths, margins, double extension | S142, S143, S145 .. S147 |
| No hash move from a fail low (`ttfl`, `epTTLow` 1-3) | closed, no effect | cuts at move 4+ within +-0.021 at fixed LMR, control +0.10 to +0.13; the stored move is the first of our ordering anyway | S141 |
| Futility: exempt a quiet hash move | closed, nothing to gain | such a move with a score >= beta in 78 of 3.66M futility nodes: with growing margins it is pruned at the smaller depth too | S140 |
| PST by the own king's zone (mid only, blended or hard) | rejected in this form | Python: held-out results +0.02 .. +0.16%, move choice level; at most about 0.1% with endless data, the rings have it already | S139 |
| Threatened pieces first | adopted | +10.8 +- 7.3; the control for ordering measurements | S5, S20 |
| History prior from piece order and PST | adopted | +5.8 with the threat sort | S4, S7 |
| Counter moves | adopted | real cut gain, Elo small alone; kept for continuation history | S19, S26 |
| Continuation history | adopted | +10.5 +- 7.2 on counter moves | S23, S25 |
| History gravity | rejected | clearly worse alone | S21 |
| Reverse futility pruning D6 / M50 | adopted | +17.6 +- 9.9 | S8 |
| RFP margin +100 when own pieces hang | adopted | +4.8 +- 4.6 (no decision); skipping RFP there -12.5 | S12, S22 |
| RFP margins 35, 75 at d1, d2 (R) | adopted (merged 2026-12-08) | +6.1 +- 4.9 at 10+0.1, +12.3 +- 9.4 at 60+1 | S82, S87, S89 |
| LMR without the near-mate guard | adopted | +13.0 +- 8.2; worst roots 344x cheaper | S13 |
| Fixed LMR level | rejected | 14 -36.4, 11 -8.6 against adaptive | S13 |
| LMR level carried over between iterations | rejected | -25.0: the restart at level 8 is worth about 25 | S33 |
| LMR start level 6, slower ramp (Lim 17000) | rejected | -8.1, -6.7; start 8 a local optimum | S34 |
| LMR constants (Grw 110, Lim 6000, Pen) | parked | about 0 | S35, S36 |
| LMR cap 15 with depth floor 4 | adopted | floor +16.7 at 60+1; cap 13 -3.0 +- 10.8, cap 17 -23.5, cap 19 about -74 | S40, S48, S53, S72 |
| Small findings of the search review | done | 5, 8 fixed; 6 kept; 4, 7 in `mbsp` | S47 |
| TT replacement | adopted | review finding 3, merged | S59, S63, S64 |
| Hash option of the engine | done | old table freed, merged | S49, S50 |
| PV node type after a fail low | adopted | merged | S62, S67 |
| UCI pondering | adopted | +82.3 +- 22.7 against no ponder at 60+1 | S76 |
| Search depth cap 40 | adopted | 0.0 +- 20.6 against 25 | S73 |
| Standard FEN from `posToFen` | done | | |
| Gauntlet at 60+1 | done | 53.0%, about 2730 CCRL; next pool without Donna 4.1 and Supernova 2.4, check thread defaults | S77 |
| Fewer modules, smaller interfaces | rejected | no speed effect | S16 |
| Statistics counters off | adopted | -2.2% time | `PROFILING.md` |
| Filter before the quiet sort | adopted | +3.0% nodes/s, [-5, 0] passed | S22 |
| Move generation speed (`spdg`) | adopted | +5.5% nodes/s | S51 |
| `pawnEndGame` distance bug | adopted | fixed in `pegk` | S57 |
| KPK bitbase | adopted | in `pegk` | S57 |
| Lone king endings above the eval clamp | adopted | in `pegk` | S57 |
| Root best move deprioritized deeper (`hrootw`, form 3) | rejected in this form | -0.3 +- 4.3 at 10+0.1, H0; the root overflow stays | S29, S95 |
