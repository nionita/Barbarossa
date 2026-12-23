# Tuning history - what was tried and what it gave

The record of the tuning experiments on Barbarossa's HCE (2026-02 .. 2026-10). The current state, the general
lessons and the open ideas are in `TUNING.md`; findings are cited there by their number here.
Strength is judged by node-limited SelfPlay matches (1000 nodes per move unless noted) against the compiled
weights; 42k games give +-3.1 Elo (95%), 20k +-4.5, 6000 +-8.
Data paths in the findings are the original ones; the raw data, openings, configs and results are now in
`C:\Learn\Data` (catalog: `C:\Learn\Data\DATA.md`).

## Summary

| Findings | Tried | Result | Verdict |
|---|---|---|---|
| 1-4 | TuneSGD full tune (92 values) on chilo mid-game data, k 220-400, q 0 / 0.65 | loss -0.7 .. -16%, Elo -20 .. -49 | failed |
| 5-9 | Structure of the eval (fixed shapes, untuned terms, mid/end trade-off) | | knowledge |
| 10-11 | Sweep x0.5 / x1.5 of 8 weights | only material and passed pawn level sensitive; loss decreases do not buy strength | knowledge |
| 12-13 | All-phase data, matching k (190) | full tune -6 instead of -22 | better, still negative |
| 14 | Scores of the chilo data | static evals of another engine at its PV leaves | knowledge |
| 15 | Loss variants (q, L1-L4) offline against 35 measured candidates | none predicts gains | failed |
| 16-18 | Stockfish relabelling, score targets (q > 0) | en-prise group -22 Elo | failed |
| 19 | Dedup against natural distribution | same optimum | neutral |
| 20 | Random controls (+-1, 10%) | -10 / -16 Elo: the compiled point is not flat | knowledge |
| 21 | Search without eval margins (`nopr`) | full step still -7.9 | margins not the cause |
| 22-23 | Synthetic data without hidden variables | the method recovers a correct model; 2 rounds do not converge | knowledge |
| 24 | Export, linear fit, PST headroom on chilo data | -3.7% loss (62% of the HCE -> gen3 gap) | knowledge |
| 25 | chilo-fitted PST in play | -2.2 / -11.7 Elo | failed (off-policy) |
| 26 | Own games with LogScan-adjudicated results | -6 / -46 Elo | failed |
| 27-29 | On-policy data (`SelfPlay --data`, real results), joint HCE + PST fit, yardstick | `sp-both` +27.9 (1000 nodes), +86 (10k) | worked |
| 30-32 | `sp-both` with the play search, compiled incremental PST, timed games | +47.8 (1000 nodes), +90 timed vs old, +78.6 vs `boas` | worked, compiled |
| 33 | Pure piece-square terms folded into the PST | identical eval and search, 3 weights less | done |
| 34 | Round 2 of the on-policy iteration (10k nodes) | -0.39% loss, +0.3 (1000 nodes) / +6.8 (10k) | compiled (small) |
| 35 | Futility margins: harmful cut rates, 5 direction tests at 50k nodes | all directions -14 .. -45 | defaults are a local optimum |
| 36 | Round 3 (50k nodes data), joint fit with round 2 data | -0.2% loss | fixed point, not compiled |
| 37 | Hidden variables: drawishness scale (bias tables, fitted scale factors, 50 moves scale) | -2.0% loss; +10.6 at 10k nodes, timed +3.7 +- 5.7 (8000 games); strong 50 moves scale -4 | worked, small (about +4 Elo) |
| 38 | Engine games (off-policy positions, on-policy labels) weighted in the refit under the new scaling | x1: 0, x5: +22.7 at 10k nodes, timed +27.3 +- 6.0; x15: +9.9 | worked (x5, branch w5) |
| 39 | Eval simplification: centre attacks of pawns, knights, king into the PST (branch esimp) | +0.006% loss, +6.6 +- 6.4 Elo at 10k nodes against w5; ewKingPlaceCent +0.073% (kept) | done (40 weights) |
| 40 | Refit on timed games of `r100b` (1.0.0 dev, 2026-12): self-play with time odds, 0.8.0, 16 engines | weights -0.08% test loss, PST +0.11% (overfit) | fixed point, no candidate |
| 41 | Passed pawns as 44 additive features (review `Eval/EVAL-REVIEW-EXISTING.md` 2), tested in Python | added -0.18% test (-0.09% beyond the weight refit), replacing the term -0.08% | no gain, not implemented |
| 42 | Bias tables of the 1.0.0 games by source group (self-play, stronger, even, ahead) | self-play: drawishness again (50 moves, pawnless) 1.7%; all groups: queen against rook (+ minor) overrated 70-94 cp, 0.2-0.6% | candidates: imbalance term; scale known (37) |
| 43 | Material imbalance features (queen against rook etc., from 42), tested in Python | -0.23% test beyond the weight refit (selection -0.12%); queen against rook -77 cp | below the bar, not implemented |
| 44 | King safety descriptors in the bias tables (shelter, open files, attackers, safe checks, queens) | self-play nothing beyond drawishness; against engines the attack on the enemy king underrated (+25 cp for 2 against 0 attackers), +0.13 .. +0.26% | small; candidate: king attack features |
| 45 | King attack as 14 additive features (review `Eval/EVAL-REVIEW-EXISTING.md` 1, 44), tested in Python | added -0.03% test beyond the weight refit; replacing `kingSafe` +0.22% (worse than the compiled term) | no gain, not implemented |
| 46 | Tangent export of the passed pawn constants (`epPassKingProx, BlockO, BlockA, Min, MyCtrl, YoCtrl`; `TUNING-REVIEW.md` 1) | linear step: BlockO 11 -> 15, Min 30 -> 37, MyCtrl 6 -> 5, YoCtrl 7 -> 9, predicted -0.018%; real eval (yardstick) selection -0.019%, test -0.009% | constants at their optimum, no change |
| 47 | King attack constants as eval parameters (branch `kspar`, `epKs*`), tangent export of 10 of them | refactor identical (export, perf nodes); linear step predicted -0.032%, real eval -0.01 .. -0.04% | constants at their optimum, no change; `kspar` stays local |
| 48 | Detune test: passed pawn and king attack constants moved 2 x and 4 x against the fitted step (loss +0.34% / +0.76%), SelfPlay 10k games each at 1000 and 10k nodes (MEMO) | 1000 nodes `det2` -5.1, `det4` -5.9; 10k nodes `det2` -2.6, `det4` -7.4 (+- 6, 95%) | the loss does not underrate the constants near the optimum; no tuning in play |
| 49 | Piece combinations and piece values by pawns (`hv_feat.py --set comb`: queen + knight / bishop, number of pieces, knights, bishops, rooks times pawns; user's idea) | features over the weights alone: test -0.14%, selection -0.03%; Q + N no better than Q + B; knight +11 cp per own pawn over 5 (end) | below the bar, not implemented |
| 50 | Coarse weights at a finer scale (user's idea: `ewKingSafe` 1 / 0, `ewSpace` 1 / 0, `ewPassPawnLev` -1 / 8, `ewKingOpen`, `ewKingPlaceCent`, `ewKingPlacePwns`): only these free, continuous | all six test -0.068%, selection -0.22%; `ewKingSafe` alone 1 -> 1.4 test -0.05% | below the bar: the granularity costs little |
| 51 | Pawn storm and shelter on the king's files (`hv_feat.py --set storm`, `Eval/EVAL-REVIEW-MISSING.md` 2; user: the storm as a forecast before the pawn reaches the king zone) | features over the weights alone: selection -0.12%, test +0.09% (worse); weights unstable | no gain, not implemented |
| 52 | Threatened pieces of both sides (`hv_feat.py --set threat`, S14; user: `enPrise` counts only the mover's pieces) | features over the weights alone: selection +0.004%, test 0.000%; double threat about -1 cp per pawn unit | no eval error; the search route stays open |
| 53 | Headroom on the residuals of the compiled eval (`hv_headroom.py`, gradient boosting, `TUNING.md` 3 c) | free correction -1.9% test (without the 50 moves counter), a scale of the eval alone -1.8%; beyond the scale additive -0.24% (tabular inputs), the full board nothing | additive terms have no headroom above the bar on this data; the lever left is a scale by material (drawishness) |
| 54 | Scale table by material signature, phase and pawns on top of the compiled eval (`hv_scale_table.py`) | log factors, additive (158) -0.62% test / -0.58% sel; with phase x pawns cells (173) -0.85% / -0.77%; bound of any scale by piece counts and phase -0.80%, with pawn files -1.04%, with the eval -1.37% | at the lower edge of the bar; a compact form (refit drawScale, pawn difference, phase, ~20 signatures) would give about +2 Elo by 37 |
| 55 | Loss weight of the engine games in the refit (as 38's x5), on the data of 40 | weights refitted with the engine sources x0.3 .. x4: test per group (95%) self-play +0.17 .. +0.82%, engines -0.15 .. -0.38%, all -0.05 .. +0.17%, each +-0.15 .. 0.4 | no weighting better than x1; the noise floor of one candidate on this test half is about +-0.15% |
| 56 | Scale table of 54 in the engine (branch `sctab`, 140 factors in `drawScale`, switch `epScTab`) | data -0.87% +- 0.31 test loss; 10k nodes, 8004 games: the table **-15.6 +- 6.4** (table off scores 52.2%) | rejected: a better loss of a scale table does not carry into play, it loses clearly; each part alone loses too (pawns -7.9, pieces -6.2, phase x pawns -6.9, signatures -4.3, each +- 6.3, MEMO 10k nodes): no part to keep |
| 57 | Static eval against the root score at 287,912 roots of the 1.0.0 games (every 8th search, `root_positions.py`) | err = root score - eval: median -6, sd 224; P(err < -100) quiet 9.5%, own piece threatened 16.1%, opponent's piece capturable 13.0%; quiet by phase 3.8% (full material) .. 13.1% (end games); threat features explain 26% of the variance, nearly all of it the capture | RFP's +100 with own pieces hanging fits; no case for cutting more when an opponent piece hangs; the error grows 3x from the middle game to the end game: a phase-dependent RFP margin is the open lever |
| 58 | Blind spots against Stockfish 16 (`ug-sf-a`, 2400 games at 10+0.1, `r100b` 0.4%): 1,556 windows, 11,671 positions where Barbarossa sees about equal and Stockfish already +150 | matched on phase and Barbarossa's score: exposed kings (shelter, open files: TV 0.24-0.25), passed pawns (0.17) and imbalances (0.16) on either side; Barbarossa's own king safety, mobility, advanced attacks and space lower; the disagreement with Stockfish explained 2.7% by score and phase, 10.7% with the eval columns, king safety and mobility first | sharp, unbalanced positions; at equal score the eval underrates a deficit in king safety and mobility against a strong opponent (self-play shows no such bias, 44); a hint, not a measure: next a fit with the blind set as a source |
| 59 | Refit of the HCE weights on the benchmark of 40 plus the blind set of 58 as a source of its own (x1, x5, x20), PST fixed | blind test (held-out games) against the compiled eval: benchmark-only refit -8.1%, x1 -10.1%, x5 -19.1%, x20 -24.7%; benchmark test against its own refit: x1 +0.01%, x5 +0.18%, x20 +1.0%; mobility, king threat and king safety weights grow with the blind weight | the refit of 40 already points the way the blind spots want, the blind set extends it; x5 buys -19% on blind positions for +0.18% elsewhere; no Elo scale for the blind loss: a screen decides (`bsw-fit1`, `bsw-bs5`) |
| 60 | Shelter while the enemy has a queen (`hv_feat.py --set shelq`, 6 features: half-open and open files at the king, king file without shelter pawn, shelter pawn on rank 3 / 4+, king off its back ranks), on the benchmark plus the blind set of 59 (x1, x5), also replacing `ewKingPlaceCent` | benchmark test against the blind refit of 59: x1 +0.07%, x5 +0.14% (selection -0.10% both); blind test a further -3.0 (x1) / -4.2 (x5) points of the compiled loss; without `ewKingPlaceCent` the same losses | the gated shelter is a blind-spot term: nothing on the benchmark, a clear part of the blind loss; it can replace the castle term at equal loss; weights unstable between phases; waits for the `bsw` gauntlet (does blind loss turn into Elo) |
| 61 | Shape of the castle term (`ewKingPlaceCent`): per corner M * P * (c0 + c1 S + c2 S^2) in place of the linear M * P * S, S = 2 * shelter pawns on rank 2 + rank 3 (`hv_feat.py --set kcq`, exact recompute) | benchmark test / selection against the linear refit: quadratic -0.01% / +0.02%, with the constant -0.00% / +0.01%; blind test -0.5% with the constant, the rest nothing; c2 < 0 in the middle game (the first shelter pawns count more than the last) | the data does not tell the shapes apart: the linear form is as good; nothing to change |
| 62 | Mobility in the enemy king's wing (`hv_feat.py --set wmob`: safe squares of N, B, R, Q on the three files around the enemy king, whole files and the king's half), on the benchmark plus the blind set as 59 (x1, x5) | benchmark test / selection against 59: x1 +0.05% / -0.03%, x5 +0.07% / -0.02%; blind test a further -1.3 / -1.5 points; rook and queen weights positive, a rook square in the king's half about 2.8x a normal one | a small blind-spot signal, half of the shelter's (60), nothing elsewhere; not implemented |
| 63 | Shelter (60) and wing mobility (62) together, trained without the blind set, test loss per source group (`hv_fit.py --groups`): six middle game weights replacing `ewKingPlaceCent`, and all 14 free | strong opponents (`um*`, 29k test rows) against the plain refit: six -0.24% / -0.03% (selection / test), all 14 -0.09% / +0.12%; self-play and the other groups within +-0.1%; the plain refit itself: strong -1.40% / -0.48%, self-play -0.07% / +0.24% against compiled | in unselected games against strong engines the features add nothing: the blind gains of 60 and 62 come from the selection of the blind set; not implemented |
| 64 | Full refit of the HCE weights on the roots of the benchmark's searches instead of their leaves (`uci_data.py --root`, the same 2.30M searches, 1.60M training rows), PST fixed | root test: refit -1.29% against compiled; leaf test: the root weights +3.45% (scale refitted), the leaf weights on root test -0.03%; the root weights move far (king threat mid -170 -> +306, rook on the king's rank -91 -> -735, knight mobility mid 76 -> -9, bishop pair mid 227 -> -54) | the weights absorb the pending tactics of the roots; they do not transfer to the quiet leaves the engine evaluates; no candidate |
| 65 | A pruning eval (user: one eval for interior nodes, one for leaves): the HCE weights fitted on the roots of 64 with the root score as the target (`hv_fit -q 1`), PST fixed | spread of root score - calibrated eval on root test: compiled 184 cp, root score fit 174 (-6%); in the pruning zone (|score| <= 300) 131 -> 123, but the tail that makes a reverse futility cut wrong (eval too high) gets worse: P(< -100) 7.9 -> 8.5%, P(< -200) 1.2 -> 1.4% | the gain is in the other tail (captures the static eval misses); no pruning eval |
| 66 | kq of the score target of 65 (user: the 200 was never tuned): calibrated on the roots (sigmoid(score / kq) against the result) kq 105; score fits at kq 60, 105, 200, 400 judged by the spread of 65 | pruning zone (|score| <= 300) sd / P(r < -100): compiled 130.5 / 7.9%, kq 60 126.9 / 7.5%, 105 124.7 / 7.9%, 200 122.7 / 8.5%, 400 119.8 / 9.5% | a larger kq lowers the sd and raises the tail that makes a cut wrong; the best tail (kq 60) is -5%, far from the bar (-15%); no pruning eval at any kq |
| 67 | The blind-spot weights of 59 (x5, `bsw-bs5-w.cfg`) in play: gauntlet of `r100b` compiled and `r100b` with the config against MagicTree, GreKo 2026, Pluto, Cadence at 10+0.1 (MEMO, `bsw-g1`, `bsw-g2`, 9000 games, the same openings for both versions) | against the opponents compiled 32.4% (-128.1 +- 9.4), bs5 30.8% (-140.5 +- 9.6); bs5 - compiled -12.5 +- 12.8 on 4000 paired games; head-to-head bs5 47.6% (-16.7 +- 16.6); bs5 better only against Pluto | the blind loss (-19%) does not turn into Elo, it costs about 12-17; the blind spots against Stockfish are no lever against engines of this level; the blind-spot terms (60, 62) stay closed |
| 68 | Drop sweep of the 40 HCE weights (user: local optima?), each dropped and the others refitted on the benchmark of 40, PST refits for space and the 13 cheapest | no drop gains on both halves; costs `ewPassPawnLev` +4.6% test, king place pawns, rook and knight mobility, king safety +0.7 .. +0.9%, space +0.18% (with the PST +0.02%), the 13 cheapest together +0.20% | no local optimum in the weights; every term carries something; the on-policy fixed point needs new data to test |
| 69 | New eval feature candidates by a score test (user's and a GM's ideas, 2026-12-10, `evscan`): unopposed and candidate pawns, passer distance, low mobility, quiet and safe checks, pins and defence, forks, K+P king distance; plus `comb` (49) and `imb` (43) | each new set -0.01 .. -0.07% test beyond the weight refit; best combination with `comb` + `imb` -0.42% +- 0.22 test / -0.19% sel (new sets add -0.10%); K+P: 0 rows in the benchmark | below the bar, not implemented; the score test (`hv_score.py`) predicts the real fits and is the screen for later candidates |
| 70 | Twelve features of 69 in the engine (`evcomb`: pieces with 0 / 1 safe squares, candidate passers, pawn behind its passer, piece count, knights x pawns, queen against rook, the exchange), all HCE weights refitted with them, PST fixed | test -0.30% +- 0.21 / selection -0.39% against compiled; 10k nodes against compiled (MEMO, 12800 games) **-6.0 +- 5.0**, all 4 shards negative; prediction +3 +- 5 wrong | a loss gain near the noise floor turns into a loss in play again (56, 67); closed by the rule of the register (below -3), no on-policy round |
| 71 | Off-policy positions with own search labels: 299k chilo positions labelled by `r100c` at depth 7, blended with the result (q 0.5, kq 105), fitted alone (F1) and with the benchmark (F2), PST fixed, judged on the benchmark with game results | F2 +0.014% +- 0.029 against the plain refit F0 (-0.083% against compiled); F1 +0.78% worse than compiled at the same k; no phase gains, late end games neither | the off-policy rows add nothing to the on-policy benchmark; no match; closed |
| 72 | Move-choice yardstick (MCY): the eval of the leaves of all legal moves against the teacher's move (softmax cross entropy), 95.5k roots of the `bsw` games (T3 the opponents' moves, T1 `r100b`'s own), 33 candidate evals in 35 pairs with Elo measured in play, Texel on the same games beside it | 10k nodes (17 pairs) Spearman / Pearson: T3 -0.57 / -0.68, T1 -0.64 / -0.78, Texel -0.54 / -0.20; signs on the 20 clear pairs T3 15, T1 16, Texel 14; sctab (and parts) and bs5 right where Texel was wrong, the new scaling and evcomb wrong | the registered rule (80% signs) is missed by one pair: MCY becomes a second look next to the Texel loss, not the screen; it sees the trade errors (capture moves) that Texel rewards |
| 73 | HCE weights fitted on Texel + move choice (`mcyfit`): teacher `r100b`'s own move in the benchmark games of 40 (153k roots), objective Ltex/Ltex0 + lam Lmcy/Lmcy0, all 80 weights, PST fixed, candidate lam 0.3 by the registered rule | held out: bsw T1 -0.36%, T3 -0.54%, bsw Texel -0.70%, benchmark test -0.05%; learning curve: 1/4 of the roots gives the same; 10k nodes **-4.8 +- 5.1** (prediction +4 +- 6) | closed for the own teacher: a yardstick cannot screen a candidate fitted to it; the refit of the 40 weights came with both losses (70, 73) and was never played alone |
| 74 | Where the eval misses what the teachers see: 34 move classes (a bonus per class next to the eval, own and Stockfish teacher) and the 63 candidate features of 69 free in the move-choice fit (Stockfish teacher) | class bonuses gain 3 .. 6% of the move-choice loss (all 80 weights 0.7 .. 1.4%): castling +40 .. +60 cp (no term), rook to open files +40 .. +60 mg, end game king toward the pawns +20 .. +49; candidates at lam 0.3: bsw sf -1.58% (weights only -0.35), t1 -1.41 (-0.19), Texel test -0.42 (-0.03); per set the safe checks carry the move choice (sf -0.55), the material terms the Texel loss | most of the teachers' knowledge is missing from the terms; first term to write: safe checks, if `mcysf-s1` / `mcyq-s1` show that held-out move-choice gains turn into Elo (`evcomb` looked better too); castling rights, king activity and rook activity as terms (c): -0.11% together, the class gaps stay: move knowledge beyond the leaf |
| 75 | Move choice with Stockfish's move as the teacher (Stockfish 18, 100k nodes, 248k roots): yardstick, fit, disagreement and quiet roots; the move-choice shift alone (lam 1 minus lam 0) on the compiled weights at 10k nodes | yardstick not better than T1 (Spearman -0.65); the shift = the own teacher's (0.96); held out sf -0.57, t1 -0.63, t3 -0.67%, Texel test +0.31% worse; 10k nodes **+8.2 +- 5.0** (prediction -2 +- 6 wrong) | the first fitted weight change of 1.0.0 that wins: the move choice ranked it right, the Texel loss wrong; the loss of 73 was most likely the plain refit F0's; SPRT against `r100c` as `mcysf`; (b) the quiet shift -2.0 +- 5.0: the gain is learned on the roots with captures on the PV; (c) compiled (`mcysf`), SPRT against `r100c` at 10+0.1: H1 after 2318 games (+19.1 +- 10.4, the size set by the stop); (d) the same shift at lam 3 against lam 1 at 10k: -2.5 +- 5.0, the longer step gains nothing |
| 76 | Safe checks as a term (`chks`, 11 weights: check squares and safe check squares per piece type, queen contact checks, types with a safe check, the mover's own safe check squares) fitted alone with Texel + 1 x move choice (Stockfish's move) on top of `mcysf-s1` | held out beyond `mcysf-s1`: sf -0.73, t1 -0.89, t3 -0.68%, bsw Texel -0.05%, Texel test +0.09%; speed -5%; 10k nodes against `mcysf-s1` **+11.6 +- 5.0** (prediction +4 +- 6 wrong); the feature that carries it alone (`chksm`, the mover's safe check squares) +6.6 +- 5.0 (b) | the first new eval term of 1.0.0 that wins at 10k nodes; the cross-teacher move choice ranked it right again, the Texel loss not; `chksm` at 10+0.1 against `mcysf` +2.0 +- 4.9 after 10000 games, stopped undecided (c) |
| 77 | Move-choice screen of the feature sets the Texel loss called too small (69, 74 c): nine sets of `hv_feat.py`, each fitted alone with Texel + 1 x move choice (Stockfish's move) on top of `chksm-s1`, then the passing six jointly, drop-one and nested fits | held out beyond `chksm-s1`, t1 / t3: `pind` -0.18 / -0.31, `zmob` -0.19 / -0.32, `pstr` -0.17 / -0.26, `fork` -0.14 / -0.11, `pass` -0.12 / -0.17, `threat` -0.12 / -0.20; `katt`, `ptan`, `kstan` fail; the six jointly -1.10 / -1.65 (Texel test +0.03); `j5` (five sets without `pass`, 36 features) -0.86 / -1.32 | the move choice finds signal where the Texel loss found none; `j5` the candidate for the engine (Haskell, then 10k nodes); (b) a split of `ewKingThreat`: no gain, it stays |
| 78 | The PST fitted with the move choice (604k roots, `mcy_pst.py`) | held out t1 / t3 +0.05 / +0.03 at lam 1 | no gain, closed |
| 79 | King-side feature sets (`ksmc`) with the move choice | none passes Y2 | no gain, closed |
| 80 | Drop sweep of the HCE weights with the move choice | `ewAdvPawn5` the only term against it (edge); 8 small terms removable singly | led to 81 |
| 81 | `simp9`: nine small terms removed + lam-1 refit, +3.2% nodes/s | yardsticks within 0.2%; SPRT [-3, 2] H0 -14.1 against `r100d`; at 10k removal -10.9, refit -14.1 | rejected: the nine carry about 11 Elo |
| 82 | King defence (family A of `Eval/KING-THREAT-DESIGN.md`), forms A1 .. A5 | A2 (kingSafe by defenders) t1 / t3 -0.06 / -0.07, the others fail Y2, all fail Y3; `kdefa2` 10k +1.1 +- 5.0 | too small for a timed test (S100); not merged |
| 83 | Attacks on pieces and the king zone with x-rays (family B) | Ball -0.67 / -0.83, thinned to 30 terms -0.66 / -0.80; `katkb` 10k +20.6 +- 5.1, -12.8% nodes/s, SPRT H0 -15.7 (S98), 60+1 +2.8 +- 14.0 (S99); `katkx` (x-rays from the targets, no zone x-rays, -0.633 / -0.752) still about -9% | the speed eats the gain; B parked as an eval term, its signal for pruning (D) |
| 84 | Multiple threats (family C) | Call -0.21 / -0.24, TN needs SEE (cost about 15%); the cheap flag Ck-e (only new weights free) -0.076 / -0.075, 10k +7.8 +- 5.0, SPRT H0 -6.8 +- 7.7 (S100) | rejected; a 10k gain under about +10 does not predict a timed gain |
| 85 | Mobility and king safety per piece instead of per type (`ppms`) | knights + rooks mobility per piece -0.056 / -0.093; `ppmnr` 10k -9.7 +- 5.0, the new terms alone +1.3 +- 5.0 | closed; free only the new term's weights in move-choice fits |
| 86 | Pieces and attacks on distance rings around the kings, the centre and by rank (`ring`), on top of and instead of the HCE terms | on top: C -0.12 / -0.85 (test / selection; refit alone -0.08 / -0.28); instead of the 46 HCE weights (PST kept): PST alone +16.1%, C +6.8% (58% of the HCE's part), + passers on rings +4.6% (71%), + king attack products +4.4% (73%); ridge and PST refit nothing; + pawn cells and passer extensions (`ring3`) +2.7% (83%); + bishop pair, threats, safe mobility (`ring4`) +1.3% (92%) | on top below the bar; pure rings open (Eval/RING-EVAL-DESIGN.md): +1.3% left; timed -86 against `r100f` (S102), move-choice fits of the ring weights +42, +28 (S103, S104), PST refit in the fit +9.7 (S108) |
| 87 | New terms on top of `ringmc3` (safe checks, pins and forks, x-rays, attacks on squares covered by enemy pawns), only their weights free | held-out move choice -1.17% (bsw t1 / t3 -1.26 / -1.09); 15 of 51 features keep -1.06%; Texel test +0.32% | passes the move-choice bar; 7 terms (-0.75%, -3.5% nodes/s) built on `ringx`: +14.4 +- 8.7 timed (S109) |

Old plan items (2026-10-13) and what became of them: a loss that ranks the measured configs (replaced by the
on-policy yardstick, 29); q = 0.2 on the all-phase data (obsolete: on-policy data is fitted on the result only);
relabelling with a strong engine (negative, 16-18); natural / on-policy data (done, 19, 27); decoupling search
and eval (done, 21: not the cause); reparametrising mid/end pairs (obsolete: the joint L-BFGS fit has no
valleys problem); piece value constants with variant builds (done differently: material folded into the PST,
33); confirm `sp-both`, incremental PST, timed tests, redundant terms, iteration (done, 30-34, 36).

## Setup of the TuneSGD phase (findings 1-23)

- Data: chilo-g4 (198M lines): PV leaf positions with the game result and the static score of the playing
  engine at the leaf (gen3 net). Preprocessed by `prep_data.py`: hash sample, dedup on the position key,
  result + 1 (0/1/2 = loss/draw/win, side to move), 2M records in 10 files.
  `data\` has game phase >= 120 (mid game only), `data-all\` has all phases except pure pawn endings
  (`--phase-min 1`); `data-all-600k\` is the first 3 files of it.
  Openings for the matches: `open\open-moves-uniq.fen` (23,535 unique, shuffled) and
  `open\open-chilo-eq.fen` (23,000 others, for validation).
- Loss (`-L 5`): `(q * sigmoid(score / k) + (1 - q) * result / 2 - sigmoid(eval / k))^2`.
  `-q` is the weight of the SCORE (q = 0: game result only = Texel), `-k` is the sigmoid scale in cp.
  With `-q 0` this is the Texel error. Differences: targets with |score| > 2000 are dropped, `posExactEval`
  has no special evaluations. Best k (compiled weights, parabola): all-phase data q = 0: 190, q = 0.2: 205,
  q = 0.4: 235; mid-game data q = 0: 200-225. The earlier 400 and the default 595 are wrong for this data.
- TuneSGD `-O` is a cyclic coordinate search with steps +-1, 2, 4, 8, 16 per dimension (not random).
  New on this branch: `-p` parameter subset (bare name = mid and end), `-c` start values from a config,
  interleaved mid/end order, `old -> new` report after each improvement.
- Tools: `run_tune.ps1` (one tuning, defaults `-K 220 -Q 0`; use `-K 190 -Data ...\data-all` for the best
  setting), `run_group.ps1` (one candidate vs compiled, `-Skip`), `run_sharded.ps1` (3 parallel
  shards + merge), `merge_groups.ps1`, `run_sweep.ps1` (weight sweep with loss variants),
  `loss_vs_strength.py` (loss variants against the measured candidates), `prep_data.py`
  (`--phase-min`, `--prefix`).

## Findings

1. Tuning all 92 values with the loss gave worse engines: run1 (k=400, q=0.65) -49 Elo, run2 (k=220, q=0.65)
   -20, run3 (k=220, q=0) -25 (SPRT, +-12..17). The loss improved in every run (-0.7% result-only,
   -5% at q=0.65, up to -16% score-only). k explained about 29 Elo, q nothing (run2 = run3).
2. The three runs move the weights almost identically (correlation 0.8-0.9); about 65 of 90 weights end exactly
   at the step cap of 16. The signal is consistent but did not translate to strength on the mid-game data.
3. Group tests (6000 games, +-8 Elo; run3 values vs compiled): king +3.9, rook -11.9, material (x1.25) -3.7,
   mobility -15.9, center -4.7, pawns -4.0, misc -5.9. Queen mobility alone +5.5. Extreme groups regress to
   the mean; do not over-read them.
4. Large tests on the mid-game data (42k games, +-3.1): the 12 untuned values (see 6) at the run3 step +4.2;
   the same 12 converged by tuning +2.0.
5. The eval is a stack of terms with fixed shapes: material is a global multiplier (`ewMaterialDiff`, 8 = x1)
   over constants in `Moves/Core.hs` (`matPiece1`), the passed pawn curve comes from `ep*` params that
   TuneSGD cannot reach, several weights are small integers (step +-1 is a large relative change).
6. Untuned terms (commit df90eec 2026-02-12, values unchanged since): `ewKingProtB/N`, `ewRookHOpen` (average
   of old open / half-open), `ewRookKingFile` ("SF inspired"), `ewRookKingRank` ("guessed"),
   `ewCenterBAtts`. Converged: `ewRookKingRank` goes to 0 / 0 at no cost; the rest moved far without
   measurable strength change. The old `ewRook7th` was replaced by `ewRookKingRank` in that commit.
7. One-dimensional recovery: `mid.ewRookHOpen` from 247 and from 119 both converge to 75 (compiled 183) with
   a loss gain of only 0.058%; on HCE self-play data it goes even lower. A match at 75 gives +3.8 +- 8.1.
   The loss is very flat there and its minimum is far from the compiled value without strength changing.
8. Mid and end values of one weight trade off (U-shaped paths in the logs). The phase filter was only part
   of the reason (finding 12): the end material weight is still pulled about 50% above the compiled value
   with all phases. Every converged value is conditional on the other weights being at their compiled
   values.
9. Many compiled values carry a "texel2" / CLOP / DSPSA heritage and are probably close to the strength
   optimum (some are old: the code changed since).
10. Screening sweep (8 weights at x0.5 and x1.5 of the compiled value, 6000 games each, +-8 Elo; loss at
    k=220, q=0). Only `ewMaterialDiff` (x0.5: -95, x1.5: -36 Elo) and `ewPassPawnLev` (-24 / -12) are
    sensitive; the others stay within +-9 even at +-50%. Over the 14 non-material points the strength
    follows the loss: about -44 Elo per +1% loss (r = -0.82; with material -33, r = -0.93). The loss minimum
    and the strength peak coincide where strength is sensitive: material 1.23 against 1.11, passed pawn
    1.05 against 1.09 (parabola fits, +-0.1).
11. On the mid-game data the relation is one-sided. A loss increase costs strength, but a loss decrease does
    not buy it: the slope predicts +23 (all-h), +37 (run3) and +9 (untuned-conv), observed -2, -22 and +2.
    Model that fits: the strength optimum is at about the compiled values, the loss optimum is displaced in
    the weakly determined directions, and the Elo cost of moving there is about 25-45 Elo per 1% of loss
    gained.
12. Zero-start experiment: ewMaterialDiff and ewPassPawnLev (mid and end) started at 0, the other weights
    at their compiled values, 4 dimensions, `-Q 0 -K 220`. On the mid-game data it lands at mid/end material
    8 / 14 and passed pawn 3 / 6; match -6.2 +- 3.1 (42k games). On data of all phases it lands at 9 / 12
    and 1 / 9; match +0.7 +- 3.1. Both landings have the same loss gain on the mid-game data (-0.28%, which
    predicted -6 to -12 Elo), but the all-phase loss ranks them correctly (-0.82% against -1.15%). So the
    phase filter was part of the problem and the all-phase data is the better yardstick.
13. Full tune of all 92 values on the all-phase data (`run4-all`: `-Q 0 -K 190 -Fix -1 -Optim 184`, 2 rounds,
    80 minutes; loss -1.36% on the all-phase data, -1.04% on the mid-game data). Match -6.1 +- 3.1
    (shards -4.4 / -6.8 / -7.2). The damage dropped from about -22 (run3) to -6. The price of a loss gain is
    now about 5 Elo per 1% loss, against 25-44 on the mid-game data.
14. The scores of the data are the static evals of the playing engine at the PV leaf (`Origin` log lines,
    `Tune/LogScan.hs`): gen3 net for chilo, older HCE versions for trainself. So q > 0 means imitating
    that engine's static eval, not matching a search score. Both data sets are leaf positions.
15. Offline check of loss variants against the 35 measured candidates (`loss_vs_strength.py`, 600k all-phase
    positions): the loss change predicts Elo only through the few large deviations (material x0.5, passed
    pawn x0.5/1.5); r = -0.74 for L5 q=0 k=190, -0.67 q=0.2, -0.58 q=0.4, -0.63 q=1, -0.55 ... -0.66 for
    L1-L3, -0.11 for L4 (k=190). Without the 4 material / passed pawn sweep points all variants fall to
    |r| < 0.2, and on the 7 big tests (42k games) none correlates. Loss decreases do not predict gains for
    any variant. No variant is better than q=0; the test has little power for small differences.
16. Re-scoring with Stockfish 18 (`rescore_sf.py`, `analyze_labels.py`; 20k all-phase positions, Texel error of
    the label against the result, best k): gen3 static 0.0836 (k 200), SF depth 1 0.0986 (210), depth 6 0.0910
    (210), depth 10 0.0915 (220). The playing engine's own eval predicts its games' results best (on-policy);
    SF d6 is far better than d1, d10 adds nothing. A mix 0.7 gen3 + 0.3 SF6 gives 0.0816 (-2.4%), so SF
    carries independent information. Cost: depth 6 about 770 pos/s on 4 workers (2M = 45 minutes).
17. Tuning on 600k all-phase positions (`-Optim 184`): A SF6 labels q=0.3 k=240 (loss -2.4%), B gen3 q=0.3
    k=220 (-3.4%), C gen3 q=0 k=190 (-1.3%, same as run4-all on 2M), D SF6 score only (q=1, k=190, -9.3%).
    Weight deltas correlate 0.85-0.98 among A, B, C and run4-all, but D differs (0.68-0.77): mainly
    ewEnpAttacked (+30 mid, others -3..-8), ewEnpHanging, ewWepAttacked, ewPawnBlockO, ewBackPawns, ewKingPawn.
    Match of only D's en-prise group (ewEnpHanging/EnPrise/Attacked, ewWepTotal/Attacked) against compiled,
    6000 games: **-22.1 +- 8.2 Elo** (three shards -23.0, -20.9, -22.4). The largest loss gain was a strength loss:
    labels that already contain the capture outcomes of a search double-count with our own search.
18. k for large q: the loss has a minimum in k only through the result term. In the linear regime
    L(u) = (1-q)^2 E[r'^2] + 2(1-q) B u + A u^2 with u = 1/(4k), so k* grows like 1/(1-q). Measured on SF6
    labels (600k): q=0 about 190, q=0.3 245, q=0.5 about 400, q=0.7 none up to 700, q=0.9 none up to 4000,
    q=0.95 about 10000-20000. For q >= 0.7 k is a weighting choice (small k = win probability scale), not
    something the loss decides.
19. Distribution of the data: of the 198M lines about 133M positions are distinct (mean multiplicity 1.49);
    44.6% of the records are in positions that occur more than once, 12.3% in positions that occur more than
    10 times. The phase mix of records and of distinct positions differs by less than 1.5 points (opening
    phases 11.0% against 9.8%). `prep_data.py --natural` makes a uniform sample of the lines without dedup
    (`data-nat`, 2M, all phases except pawn endings; opening share +2 points against `data-all`). Runs on the
    second machine (Ryzen 7 8700F): `run7-nat` (data-nat, q=0, k=200), `run7-natq2` (data-nat, q=0.2, k=205),
    `run7-allq2` (data-all, q=0.2, k=205), compared with `run4-all`. Result: loss gains -1.32% (nat q=0),
    -2.19% (nat q=0.2), -2.38% (dedup q=0.2), -1.36% (run4-all); weight deltas correlate 0.94-0.98 with
    run4-all, mean difference to run4-all 3-4 units. Cross evaluation (q=0, k=200): every tuned config
    gains -1.42 .. -1.47% on data-all and -1.20 .. -1.32% on data-nat, differences <= 0.1%. The dedup /
    natural distribution does not change the optimum at this level.
20. Matches of the run7 candidates at the full step and of random controls (second machine, 5 shards x 2000
    pairs = 20k games, +-4.5 Elo, 1000 nodes, against the compiled weights; groups `r7-*`, `rnd-*`):
    run7-nat -3.9, run7-natq2 0.0 (run4-all -6.1 at 42k); random +-1 on all 92 values (`rand-pm1.cfg`,
    mean change 1.0) **-10.1**; 10% of the value with random sign, weights <= 5 untouched (`rand-rel10.cfg`,
    67 values, mean change 5.9) **-15.8**. Consequence: the compiled weights are NOT in a flat region: small
    random changes cost 10-16 Elo (sensitivity is per weight, not per size: +-1 on the tiny weights and 10%
    on the big ones cost a lot). Each random control is a single draw.
    Loss change of the same configs (data-all, L5 q=0 k=200 / q=0.2 k=205) against the Elo: rand-pm1
    +1.39% / +1.85% (-10.1), rand-rel10 +1.02% / +1.60% (-15.8), run7-nat full step -1.46% / -2.35%
    (-3.9 +- 4.5); run7-natq2 full step (loss -2.35% at q=0.2) 0.0 +- 4.5. The loss sees the damage of the
    +-1 and 10% moves.
21. The search without eval margins (branch `nopr`: futility, null move and QS delta cut off, LMR on; in the
    old SelfPlay futility and LMR were already off through the tuning flag, null move and delta cut were on).
    run7-natq2 against the compiled weights, 12k games (+-5.8, second machine, 4 shards x 1500 pairs): full
    step **-7.9** (shards -1/-5/-15/-10). Old search at 20k games: 0.0. The full step is not better without
    the margins (within noise), so the search margins are not what limits it (plan item 5 rejected). Open:
    hidden variables of the feature set (proxy terms), data type (PV leaves of another engine), compiled
    point already close to the strength optimum of this feature set. Proposed test: relabel the positions
    with the compiled eval (no hidden variables by construction), start from the measured random configs
    (rand-rel10 -15.8, rand-pm1 -10.1), tune, match; strength back to 0 means the method works for a correct
    model and the problem is the feature set.
22. Synthetic control without hidden variables (`TuneSGD -E SEED`: results drawn from the static eval of the
    compiled weights, win p^2, draw 2p(1-p), loss (1-p)^2 with p = sigmoid(eval / 200), same 600k positions,
    `data-syn-600k`; no search involved). The compiled weights are the loss minimum (k = 200: 52106, every
    other config higher: rand-pm1 +2.07%, run4-all +1.04%, run7-natq2 +1.35%, rand-rel10 +0.32%). Tunings
    (q = 0, k = 200, -Optim 184, run on the second machine) and matches in `nopr`, 12k games (+-5.8) against
    the compiled weights:
    A (start compiled): loss -0.008%, mean change per weight 2.2, strength +1.4 at full step (old search
    20k games: +0.9): the noise floor of the method is 0; the real data moves 17.3 per weight (48 values at
    the cap) and gives -7.9 at full step, so the real movement is signal about a displaced optimum, not
    noise.
    B (start rand-rel10, -11.9): loss back to the compiled level (+0.0006%), mean distance 5.6, strength -3.5.
    C (start rand-pm1, -7.1): loss +0.12% above compiled, mean distance 6.9 (tiny weights moved by 5.4,
    large ones by 11), strength -5.2. Partial recovery at best, not distinguishable from full recovery (B)
    at +-8 for the differences.
23. Convergence: 184 steps (2 rounds) do not settle. In round 2 of the real runs 77-82 of 92 steps still
    improve and round 2 gives 23-30% of the loss gain; the largest weight change is 32 (2 x the cap of 16).
    The synthetic runs also still improve (syn-b 50 steps, 17% of the gain in round 2). So the "full step"
    measured so far is the point after two sweeps, not the loss minimum; B and C are intermediate states.
    Continuations with 4 more rounds (-Optim 368, `-Config` from the previous tuned.cfg): `run6-gq0-x`
    (real, 600k), `syn-a2`, `syn-b2`, `syn-c2`.
24. Export and headroom (branch `hvar`, folder `C:\Learn\Tune\hvar`). `TuneSGD -X` writes for every position
    the HCE eval, the 46 feature values and pseudo derivatives: the eval is exactly linear in the weights
    before phase, scale factor and 50 moves (reconstruction <= 1.1 cp). `hv_fit.py` (BarbarossaTuning) fits on
    top of it, k and offset refitted per model, the ridge prior of the PST chosen on held-out data. Chilo
    all-phase data, 4M training, 2 x 500k validation from 9 held-out source files (game and position
    disjoint), test loss against the HCE: PST (antisymmetric, own piece +1 / opponent -1, 2 x 384) -2.74%
    (46% of the HCE -> gen3 gap), full refit of the 92 weights -2.01%, both -3.69% (62%). Of the PST gain the
    placement is -1.80%, the material part (per piece means) -0.69%, only jointly, as a rescaling (k 191 ->
    219); pawns and rooks carry most of the placement (7th rank and kingside pawns, rooks on the opponent's
    kingside).
25. The chilo PST in play (1000 nodes, 20k games, search of `nopr`): `pst40` (full PST) -2.2 +- 4.5,
    `pst40-pos` (placement only) -11.7 +- 4.5. On HCE self-play positions (`data-self`) the same PST makes the
    loss worse (+1.34% / +2.21%), in the order of the matches: fitted on gen3 games it describes gen3's play
    (a proxy), not what the squares are worth to this engine.
26. The `data-self` labels are not game results: LogScan adjudicates from Barbarossa's own last 5 search scores
    (all |s| <= 100 draw, all >= 450 win or loss, otherwise the game is dropped). Fits on it improved its own
    validation loss (-0.60% / -1.43%) and lost in play: `self-pst` -6.4 +- 4.5, `self-both` -46.2 +- 4.6.
27. On-policy data with real results: `SelfPlay --data` writes the evaluated leaf of every move (as in the
    Origin log lines) with the real game result, plus a .meta file (game, ply, root score). The compiled
    engine against itself, 10k nodes, 40k games, 4.2M positions (two runs on `open-moves-uniq.fen`).
    Yardstick: loss of a candidate's eval (exported with `-c`) on held-out games of this kind, c and k fitted
    on one half, loss on the other, 95% interval by a bootstrap over games (positions of a game share the
    result). It ranked the four candidates of 25 and 26 like the matches (r about -0.8) and predicted 26
    correctly, where the LogScan labels predicted the opposite.
28. Fit on these positions (`sp10k`: 3.5M training, validation shard `gen10k-b-s4`) and matches (1000 nodes,
    20k games each against the compiled weights): `sp-tuned` (92 weights refitted) **+6.7 +- 4.5** (all 4
    shards positive), `sp-pst` (compiled HCE + PST) +1.7 +- 4.5, `sp-both` (HCE and PST fitted jointly, tau 5)
    **+27.9 +- 4.5** (shards +25 .. +33). The same kind of full refit that lost on chilo data (13: -6.1) gains
    on on-policy data with real results, so the earlier failures came from the data (another engine's
    games, adjudicated labels), not from the loss or the search method. The PST helps only when fitted
    jointly with the HCE weights: alone on the fixed HCE it takes over material values (end game queen +208,
    rook +92 cp) and is neutral; jointly the per piece means stay within +-9 cp and the HCE adapts (end game
    material x1.19, bishop pair 386 -> 275 mid).
29. Independent yardstick: 40k on-policy games on `open-chilo-eq.fen`, never used in a fit (test half 20k
    games, +-0.2%). Loss against the compiled weights: `pst40` -1.00, `pst40-pos` +0.01, `self-pst` +0.71,
    `self-both` +1.47, `sp-pst` -1.55, `sp-tuned` -1.44, `sp-both` -1.85, `hce-tuned` (chilo fit) -0.24 (%).
    It ranks well but has an offset (`pst40` at -1.0% played -2.2): the positions are those of the compiled
    engine, so a candidate that changes the play is measured partly off-policy; the Elo scale is rough (the
    line through the played points predicted about +15 for `sp-both`). Confirmation of `sp-both`: on
    `open-chilo-eq.fen` (20k games, 1000 nodes) **+19.1 +- 4.5** (shards +12 .. +25), at 10k nodes per move
    (the regime of the data, 4k games) **+86.2 +- 10.0** (shards +75 .. +100). All matches of 24-29 ran with
    the search of `nopr` (no futility, null move, QS delta cut) on both sides.

30. `sp-both` with the play search (branch `pstf`: futility, null move, QS delta cut on again; candidate with
    the config PST against the compiled weights): 1000 nodes **+47.8 +- 4.5** (20k games, shards +44 .. +51),
    10k nodes **+74.9 +- 9.6** (4k games). The eval-margin cuts, set for the old eval, do not eat the gain.
    Speed (`pstf`, depth 10 on `tests/data/tests.fen`, deterministic perf build): old engine 636k nodes/s,
    `sp-both` with the config PST (all pieces at every eval) 566k (-10.9%), with the compiled incremental
    PST (Struct.Pst, sums in MyPos like mater) 620k (-2.5%); the rest is the bookkeeping in the move
    execution (the old eval on the new build: 614k). `sp-both` is compiled into `pstf` (Struct.Weights,
    Struct.Pst); the old engine is the same build with `results/hvar/old-compiled.cfg` (BarbarossaTuning:
    old weights and `pst.off = 1`). Not yet tested: timed games.
31. Timed games (fastchess on MEMO, 10+0.1 s, 2000 games, `open-moves-uniq.fen` with full move 1, both
    engines the same `pstf` binary, `-l 5`): `sp-both` compiled (new) against the old weights with
    `pst.off = 1` (old): **+90.0 +- 12.5 Elo** (62.7%, W/L/D 960 / 453 / 587, pentanomial 49 / 109 / 338 /
    294 / 210). Same binary: this is the eval at equal speed, the cost of the PST bookkeeping (2-3% nodes/s
    against the hvar binary) is not in it. A first attempt was invalid: the UCI parser read the FEN full
    move number as one character, fastchess sent 32768 for the openings with full move 0, the moves after
    the FEN were dropped and the engines played illegal moves (fixed in `pstf`, b6e9621; openings now with
    full move 1).
32. Against the best previous version `boas` (own binary, everything included: eval, PST cost, search
    changes since then), same conditions (10+0.1, 2000 games): **+78.6 +- 12.7 Elo** (61.1%, W/L/D 946 / 501 /
    553, pentanomial 56 / 129 / 337 / 270 / 208). With 31: `old` (pstf code, old eval) and `boas` are about
    equal (difference about 11 +- 18), the gain is the new eval.
33. Branch `fold`: the pure piece-square terms are folded into the compiled PST: material (`ewMaterialDiff`
    times `matPiece1` on every square of each piece type), `ewRookPawn` (pawns on the a and h files),
    `ewCenterNOcc` (knights on c3-f6); the terms and their 3 weights are removed (43 weights), and the `mater`
    field of the position (its last users, two special evaluations, compute it from the bitboards). The
    eval is identical (505k positions) and the deterministic search too (same node counts on tests.fen and
    10 special endgame positions). Not pure PST and kept: `ewAdvPawn5/6` (non passed pawns only) and
    `ewKingPlaceCent` (opponent material, queens, pawn shelter).
34. Round 2 of the on-policy iteration: data of the new engine (`pstf`, `sp-both` compiled), 80k games at 10k
    nodes (8.1M positions), validation 2 shards (10k games, both opening files), export of `fold`. The fit
    gains much less: `hce-tuned` -0.20 +- 0.12%, `hce-tuned+pst` (`r2-both`) -0.39 +- 0.19%, the ridge prior
    hardly matters (tau 1.25 .. 20 equal on the selection half): near the fixed point of the iteration.
    `r2-both` against the compiled `fold` (SelfPlay): 1000 nodes +0.3 +- 4.4 (20k games), 10k nodes +6.8 +- 6.5
    (8k games): a small gain that shows only at depth. Learning curve of round 1 (joint fit on 25 / 50 / 100% of
    its data, independent yardstick): -1.16 / -1.53 / -1.85%, about 0.33% per doubling, no saturation then.
35. Futility margins (`fold`, `24 << (d-1)`: 24 .. 768 cp for d = 1 .. 6), measured on 5k quiet positions of the
    round 2 games with `SelfPlay -P --perf-quiet` (per depth the best value of the prunable quiet moves and of
    the other moves, each child searched to d - 1, QS for d = 1) and `hv_margins.py` (BarbarossaTuning). A cut
    is harmful when the best skipped quiet move beats both static + margin (the smallest alpha that prunes,
    worst case) and the best searched move. Harmful at the current margins (old eval / new eval): d1 12.3 /
    14.4%, d2 8.1 / 8.9%, d3 4.7 / 5.0%, d4 2.4 / 2.4%, d5 1.0 / 1.1%, d6 0.20 / 0.25%. Margins for 2% harmful
    cuts (new): 72, 144, 192, 220, 244, 292; for 1%: 84, 248, 332, 356, 404, 424. So the doubling schedule takes
    very different risks per depth (aggressive at d1-2, nearly no pruning at d5-6), and the new eval needs
    slightly larger margins than the old one (5-10% more cp for the same risk; the broad measure with all
    moves agrees), not smaller. Equal risk is not necessarily best (shallow errors are cheap, shallow nodes
    many); candidates for node-limited matches at 50k nodes: A 72/144/192/224/248/296, B 24/48/96/192/256/320,
    C 48/96/144/192/384/768.
    The margins are now eval parameters `epFutil1 .. epFutil6` (config); futility prunes in PV nodes up to depth
    5, in non-PV nodes up to 6 (guard `d >= maxFutilDepth && pv`). Direction tests at 50k nodes against the
    defaults, 100 games each (+-55): A -45, B -17, C -38 (all negative, none significant alone); D
    16/32/96/192/384/768 (more pruning at d1-2) 400 games: -23.5 +- 26.7 (W/D/L 109/155/136); E 24/48/96/192/
    30000/30000 (no futility at d5-6: symmetric up to 4 in PV and non-PV nodes) 400 games: -13.9 +- 26.6
    (114/156/130). All five directions negative (weighted mean about -18 Elo over 1400 games): the default margins are
    a local optimum of this search, although their measured risks per depth differ strongly; equal risk per depth
    does not predict strength (as in the chilo BO experiments). Futility at d5-6 probably helps a little (E, not significant).
    Per game phase (5% harmful cuts, old / new, d1 .. d6): middle game (phase > 150) 56/80/100/112/136/140 and
    60/72/92/104/124/132; transition (80 .. 150) 52/92/124/152/176/188 and 56/104/124/152/164/204; end game (< 80)
    40/64/80/108/124/132 and 48/72/96/116/128/140. The transition needs the largest margins (+30-40% from
    depth 3), the end game not more than the middle game; the new eval moved the end game up (its scale).
    Scale: the margins are in cp of the eval; when tuning changes the scale (new eval: pawn 89 cp in the
    middle game, 130 in the end game, against 100 / 100), the risk of fixed cp margins changes. Ideas for later
    (after the next training round, user decision: no futility tuning now): margins in units of the eval
    (e.g. pawn value of the phase), phase dependent margins, a fixed k for all fits. Data, binaries and commands
    to repeat: C:\Learn\Tune\hvar\margins (README.txt), `hv_margins.py --quiet-rest [--by-phase]`.
36. Round 3 of the on-policy iteration: data of `fold` with `r2-both` compiled, 25k games at 50k nodes
    (gen3 a/b on MEMO, c here; 2.6M positions), validation 2 shards (5k games, both opening files), training
    2.0M positions. Fit (tau 0.6 .. 10, best 0.6): `hce-tuned` -0.22%, `hce-tuned+pst` -0.25% (test); the PST
    adds almost nothing, the selection half prefers the HCE refit alone. Yardstick (va-02, k and c refitted):
    `r3-tuned` -0.17 +- 0.20%, `r3-both` -0.22 +- 0.19%, half step -0.11 +- 0.08%. Joint fit with the round 2
    data (8.9M positions, re-exported with the current build, best tau 2.5): `r3j-tuned` -0.07 +- 0.04%,
    `r3j-both` -0.17 +- 0.15%, not better. All far below the yardstick offset (-0.8 .. -1%; `r2-both` at -0.39%
    was +0.3 Elo at 1000 nodes, +6.8 +- 6.5 at 10k): the HCE with PST is at the fixed point of the iteration
    for this engine, more data or deeper data of its own games does not move it. The deeper data is more
    predictable: k 148 (50k nodes) against 163 (10k nodes) for the same eval. Not matched, not compiled in.
37. Hidden variables at the fixed point (branch `scale`). Bias tables (`hv_bias.py`) on the round 3 positions: per
    group of a descriptor an own offset and k, fitted on training and measured on held-out games. The joint model
    of all descriptors gains 3.0% of the loss, almost all as scale (k), not offset; forward selection: pawn count
    2.0%, material signature +0.5, halfmove clock +0.3, opposite bishops +0.13, pawn wings +0.07, the rest nothing.
    The missing variable is drawishness: with few pawns, opposite bishops, pawns on one wing, rook or queen
    endings and a high 50 moves counter the eval is far too confident. The linear fit cannot express it (a
    factor on the eval), the hand made `scaleFactor` rules were never tuned.
    Export: `TuneSGD -X` writes eflat / eend (eval before the scale factor), special, sknow (knowledge part of
    the scale factor). `hv_scale.py` fits eval' = (eflat + eend * s0) * s(position) * g(m50), s = product of table
    factors (pawns of the stronger side 0 .. 8+, opposite bishops only / with pieces, stronger pawns on one wing,
    R v R, Q v Q), g = (1 - m50 / 100) ^ p (p = 2.2 fits as well as a free quadratic or a table; the old linear
    (128 - m50) / 128 gives 0.4% less). Engine: eval parameters epScaleNew (switch, default 0 = old), epScP0 ..
    epScP8, epScOcbOnly, epScOcbPcs, epScOneWing, epScRookEnd, epScQueenEnd, epSc50Pow (< 0: old linear);
    with the switch off the eval is identical (504k positions), with it on it agrees with the Python model
    (mean 0.5 cp).
    Matches against the compiled engine (same binary), 1000 nodes 10k games / 10k nodes 8k games:
    `scale-pow` (free fit, normalized to the old k: middle game eval x 1.27 by mistake) -12.8 / -;
    `scale-cap-lin` (pawn factors capped at 1, linear 50 moves) -3.2 / -; `scale-c-lin` (constrained fit:
    factors <= 1, pawn factors monotone, no normalization, linear 50 moves: 22/36/52/59/63 for 0 .. 4 pawns, 64
    from 5, opposite bishops only 23, with pieces 53, one wing 55, R v R 59, Q v Q 50) -1.1 / **+10.6 +- 6.3**;
    `scale-c-pow` (the same with (1 - m50 / 100) ^ 2.2) -3.9 / -4.0. Yardsticks (self-play / engine games):
    scale-c-lin -1.98 / -1.44%, scale-c-pow -2.43 / -1.92%.
    Lessons: (1) an eval change must keep the cp scale of the middle game (margins and other cp constants), so
    factors are 1 in normal positions and no normalization to the old k; (2) the constraint (<= 1, monotone)
    costs no loss: the free fit's factors above 1 came from a small reference group (8+ pawns: 1.2%);
    (3) the strong 50 moves scale predicts the result (high counter = game already drawn) but as an eval term it
    costs about 15 Elo against the linear one: a predictor is not necessarily a good lever for move choice;
    (4) the gain shows only at depth (as all eval gains before).
    Further tests: 50 moves scale with two segments (old slope to 20 / 40 halfmoves, then to 0 at 100): the loss
    prefers a steep start again (best knee 30 at 0.37, like the power form), K20 +4.2, K40 0.0 at 10k nodes, so
    the old linear scale stays; the three variants with the same tables give about +5 +- 4 together. Timed
    (10+0.1, fastchess, same binary, config against old scaling): 2000 games -1.6 +- 11.3 with the first,
    allocating `drawScale` (about 3% slower), 8000 games **+3.7 +- 5.7** (LOS 90%) with the optimized one (as
    fast as `fold`). Gauntlet against 6 engines: ug-b (new) 54.8% against ug-a (old) 54.5%, +2 +- 13. Refit of
    weights and PST under the new scaling with own and engine data (fit4, 14 sources, `scale-r4`): yardsticks
    -2.20% (self-play), -2.12 / -1.95% (engine games) against -1.98 / -1.44 / -1.16% for scale-c-lin, but at
    10k nodes in self-play +10.6 +- 6.4, the same as scale-c-lin: its gain, if any, is against other engines
    (two-version gauntlet ug-c: both versions against 6 engines with the same openings, 2400 games each: r4
    48.4%, clin 48.3%, paired r4 - clin +0.6 +- 16.5 Elo, head-to-head 50.4% for r4 in 400 games: no difference,
    r4 not compiled in). Verdict: the drawishness scale is worth about +4 Elo; compiled in (scale-c-lin, 52f0194).
38. Engine games as training data (fastchess gauntlets, Barbarossa writes its search leaves with -d, joined with
    the PGN results by `uci_data.py`): ug-a (old scaling, 4800 games against ECE-X2, Admete, Odonata, Tantabus,
    Luna, Weiawaga), ug-b (new scaling, the same opponents), ug-c (two versions clin / r4 against ECE-X2,
    Odonata, Tantabus, Weiawaga, Supernova, GreKo: Luna made an illegal move, Admete was the weakest). About 620k
    training positions from 11k games, one source per opponent and run (offset and k each: k 105 .. 185, our eval
    predicts the results against ECE-X2 worst). Refit of weights and PST under the new scaling together with
    the own rounds 2 and 3 (9M positions), engine data weighted in the loss (`hv_fit.py --weight`, training only):
    x1 (6% of the loss, `scale-r4`), x5 (26%, `scale-w5`), x15 (51%, `scale-w15`). Yardsticks (self-play /
    ug-a / ug-b / ug-c held-out games, loss against the old eval): scale-c-lin -1.98 / -1.44 / -1.16 / -0.87%,
    r4 -2.20 / -2.12 / -1.95 / -1.69%, w5 -2.24 / -2.77 / -2.13 / -2.29%, w15 -1.79 / -3.00 / -1.98 / -2.74%.
    At 10k nodes against the compiled scale-c-lin engine (8000 games each): r4 about 0 (r4 and clin both +10.6
    against the old engine; in the two-version gauntlet r4 - clin +0.6 +- 16.5), **w5 +22.7 +- 6.5**, w15
    +9.9 +- 6.5. The engine games hold information the own games do not have, but the linear HCE + PST has
    little capacity: too much weight on them costs the common knowledge (w15 worse in self-play). Weaker
    opponents probably give worse labels (their errors decide the results) and fewer positions under pressure;
    the stronger ones expose our blind spots. w5 compiled into branch `w5` (bf7a30e, identical eval to scale
    with -c scale-w5.cfg). Timed (10+0.1, 8000 games, w5 against scale, both compiled): **+27.3 +- 6.0**
    (LOS 100%), the largest gain since round 1. Against other engines (two-version gauntlet ug-d: w5 and scale
    against GreKo, Zevra, Supernova, Tantabus, ECE-X2, Weiawaga with the same openings, 2400 games each): w5
    48.2%, scale 44.5%, better against every one of the 6 opponents; paired w5 - scale +25.5 +- 16.4 Elo,
    head-to-head 55.6% for w5 (400 games): the gain transfers to games against other engines.
39. Eval simplification (branch `esimp` from `w5`): terms whose value depends only on the squares of the pieces
    go into the PST. Drop tests (`hv_fit.py --drop`: the feature's contribution with its compiled weights is
    removed from the eval, then weights and PST are refitted; data of 38 exported with the w5 build, engine
    games x5, tau 40), test loss against the full refit: `ewCenterKAtts` (king attacks on c3-f6, exactly PST)
    +0.000%, with `ewCenterNAtts` +0.008%, with `ewCenterPAtts` too +0.006% (knight and pawn attacks: PST up to
    the overlaps of attacked squares); `ewKingPlaceCent` alone +0.073% (king near the corner x shelter pawns x
    opponent material: an interaction, kept; a simpler shelter feature plus PST is an idea for later). The three
    centre terms are removed (40 weights), the weights and PST of the refit without them compiled in; eval
    identical to w5 with -c esimp-knp.cfg (504k positions), perft passes. At 10k nodes against w5: +6.6 +- 6.4
    (8000 games). Speed (perf builds with the same eval, same tree, MEMO): the build without the terms was 2.2%
    slower than the one with them at weight 0, a code generation / layout effect of GHC, not a cost of the terms.

40. Refit on timed games of `r100b` (2026-12-03; eval = 0.9.0 = 0.8.0 plus endgame specials, search of 0.9.0
    and 1.0.0). Data: MEMO runs with the data build (`-d`, joined by `uci_data.py` / `finish_data_run.py`; list in
    `C:\Learn\Data\DATA.md`): self-play with time odds 10+0.1 against 20+0.2 (`sp-odds-a` with `r100a`, `sp-odds-b`,
    both sides), against 0.8.0 (`w5`) at double time (`sp-v080-a`, both sides), and 16 engines at equal time or
    with Barbarossa at double time (`ug-qd-a`, `ug-mbgp-a`, `ug-cjec-a`, `ug-gzs-a`, `ug-cjo-a`; Barbarossa 27-67%
    per opponent): about 2.3M positions, 22 sources. Prep per source (`hv_prep_sp.py`, shard s4 held out, game
    disjoint), export with the rel100 build (linear, reconstruction 0.5 cp mean), `hv_fit.py` with an offset and k
    per source, all sources x1 (engine games are 45% of the training positions here): training 1.60M, selection
    270k, test 278k. Test loss against the compiled eval: weights refitted -0.083% (selection -0.28%), weights +
    PST +0.109% (best tau 80 at the edge, selection -0.20%, test - train +1.0%: overfit; the PST takes a material
    shift by phase, about +50 cp mid / -35 cp end for the minor pieces). Far below the -0.8 .. -1% the yardstick
    needs before a gain in play (29), no candidate built, no match. Reading: the eval is still at the fixed point
    of rounds 2-3 (36) for the positions of the 1.0.0 search and of games against other engines; more games of
    the same kind will not move it (the PST needs far more games: 25k training games here against 80k+ in
    rounds 2-3, and those gave little too). Gains must come from new terms (hidden variables, 37) or from the
    search. Work folder `C:\Learn\Tune\r100fit` (prep, export, `fit1`, `fit1.log`; regenerable).

41. Passed pawns refined as additive features (first term of skill `eval-term-test`; review
    `Eval/EVAL-REVIEW-EXISTING.md` 2). Harness `hv_feat.py --set pass` (BarbarossaTuning): features from the FEN of
    every row of the finding 40 export, mover minus other: per rank class (2-3, 4, 5, 6, 7) passed, stop square
    empty, stop square safe, free path (5-7), weak (attacked, undefended, owner not to move: the `epPassMin` case),
    connected or protected; own and enemy king distance 1..7 to the stop square times r - 1; own and enemy rook or
    queen behind with line of sight; 44 features, 88 weights. Check: the harness recomputes the compiled term
    (`perPassedPawn` with the compiled `epPass*`) exactly, 132k rows, 0 differences (engine leaf FENs may end the
    board with "/": stripped). Fit (weights only, PST fixed, offset and k per source; split of 40), test / selection
    loss against the compiled eval: weights refitted -0.083% / -0.28% (40), with the features added -0.175% /
    -0.39%, with the features replacing the term (`--drop ewPassPawnLev`) -0.084% / -0.24%. The replacement takes
    the 9% loss of the dropped term back completely and its weights are sensible (end game: passed pawn on the 7th
    +246 cp, own king far -20 cp, enemy king far +20 cp, rook behind +12 / enemy -24 cp, weak pawn on the 7th -169
    cp; units 1/8 cp in the fit), but it predicts no better than the hand-set product; added on top it gains
    0.09%, a tenth of the bar (-0.8 .. -1%). Not implemented. Reading: the passed pawn shape is not where the eval
    loses; the defects of the review (blockers, line of sight, connected passers) cost little loss on these games.
    Work files `C:\Learn\Tune\r100fit` (`exp-pass-*`, `fit-pass-add`, `fit-pass-drop` and their logs).

42. Bias tables (`hv_bias.py`, 37) on the export of 40, per source group so that the k of the opponents does not
    pose as a bias: self-play (`so*`, `sob*`, `sv*`, 293k validation rows), stronger opponents (`uq*`, `um*`, 89k),
    about even (`uj*`, `uz*`, 115k), Barbarossa ahead (`uo*`, 51k); gain = validation loss saved by an own offset
    and k per group (an upper bound for a feature separating the groups). Groups below about 100k validation rows
    are noisy: "side to move" gives -1.35% in the stronger group (overfitting of the group constants).
    Self-play: joint model 1.98%, almost all as scale (1.89%); forward selection 50 moves counter 1.23%, pawn count
    +0.49, imbalance +0.19, the rest nothing. Pawnless positions are 13% of the self-play rows (long drawn endings
    of the same engine) with k 159 against 87, counter >= 20 with k 2-3x: the drawishness of 37 again, which is
    known and was not a good lever (the strong 50 moves scale cost Elo; the compiled scale gives about +4).
    Against other engines the pawn count and counter give 0.1-0.6% only.
    New and in every group: the queen against rook (+ minor) is overrated for the side with the queen. Imbalance
    groups (offset for the side to move, cp): self-play Q+1 R-1 -68, Q-1 R+1 +69; stronger Q-1 R+1 m+1 +94, Q+1 R-1
    m-1 -88; ahead Q-1 R+1 +93; each group 0.4-1% of the rows, together 0.2% (self-play) to 0.6% (stronger) of the
    loss. Also bishop against pawns (- v B p-1, +163 cp for the side without the bishop: a lone bishop does not win)
    and one pawn up in rook endings (R v R p+-1, -25 cp: overrated). Candidates: an additive imbalance term
    (queen against rook, queen against rook and minor; linear, cheap), to be tested with `hv_feat.py`.
    Files `C:\Learn\Tune\r100fit\bias` (`bias-<group>.txt`, `joint-self.txt`, `joint-strong.txt`).

43. Material imbalance features (from 42; `hv_feat.py --set imb`): +1 / -1 when the side to move has / faces the
    pattern of queen, rook and minor differences: Q+1 R-1 (queen against rook), Q+1 R-1 m-1, Q+1 R-2, Q+1 m-3, R+1 m-1
    (the exchange), R+1 m-2, Q+1 R-1 m-2. Fit as 41 (weights and the 7 features, PST fixed): test / selection loss
    against the compiled eval -0.316% / -0.40%, against -0.083% / -0.28% for the weights alone: the features gain
    -0.23% / -0.12%. Mid and end weights are nearly collinear (each pattern lives in a narrow phase range: +3910 /
    -2903 for Q v R); the value where the pattern occurs (training rows, median and p10 .. p90, cp for the side
    with the queen or rook): queen against rook -77 (-159 .. -23, 19k rows, median phase 59), against three minors
    -107 (461 rows), against rook and minor -8, against two rooks +10, the exchange -3, rook against two minors -3.
    So the error of 42 is the plain queen against rook (in end games with pawns: the queen side is overrated by
    about 75 cp), the other patterns are priced right by the PST material. The gain is a quarter of the bar
    (-0.8 .. -1%, 29) because the pattern is rare (1.2% of the rows); not implemented. If ever: one value (mid =
    end, about -75 cp) for Q v R, a constant in the material part, nearly free in speed.
    Work files `C:\Learn\Tune\r100fit` (`exp-imb-*`, `fit-imb`, `fit-imb.log`).

44. King safety in the bias tables (`hv_bias.py --king`, python-chess; pairs own / opponent from the side to move):
    shelter pawns in front of the king (0..3, x = king not on its first two ranks), files of the king and beside
    it without an own pawn, enemy pieces (not pawns) attacking the king zone (0..3+), squares from which an enemy
    piece can give a safe check now (0..2+), queens. Per source group as 42. Self-play: open files +0.45%, shelter
    +0.37% alone, but in the joint model with the 50 moves counter, pawn count and imbalance all king descriptors
    together add +0.01%: they stand in for the drawishness (both kings open = end game, k 133 against 78). Against
    other engines the attackers on the king zone show an offset, independent of imbalance and counter (forward
    selection: stronger +0.26% after imbalance, even +0.13%): the side attacking the enemy king with more pieces
    does better than its eval says, attackers own / opponent (offset for the side to move, cp): stronger 0/2 +25,
    2/0 -25, 1/3 +47, 3/1 -50; even 0/2 +25, 2/0 -18, 1/3 +55. Not in self-play (both sides share the blind spot)
    and not in the Barbarossa-ahead group (51k rows, noise). Shelter, open files and safe checks give nothing
    against other engines. Reading: the king attack is underrated by about 12 cp per attacking piece against
    other engines; as a bound 0.1-0.3% of the loss in those groups, below the bar. Files `C:\Learn\Tune\r100fit\bias`
    (`king-<group>.txt`, `joint-king-*.txt`).

45. King attack as additive features (`hv_feat.py --set katt`; review `Eval/EVAL-REVIEW-EXISTING.md` 1, signal of
    44): attack of the side to move on the enemy king minus the other's, zone = the 8 squares next to the king:
    attacking pieces counted per piece (knights, bishops, rooks, queens touching the zone; indicators 1, 2, 3, 4+),
    the same only with the attacker's queen on the board, a weighted sum (N 2, B 2, R 3, Q 5), zone squares
    attacked, attacked and undefended by the defender's pieces (king excluded), safe flight squares of the king,
    safe checks (N, B, R, Q) and safe queen checks; 14 features. Fit as 41: test / selection loss against the
    compiled eval: weights refitted -0.083% / -0.28%, features added -0.115% / -0.35% (the features gain 0.03% /
    0.07%), `--drop ewKingSafe` and the features replacing it +0.218% / -0.12%: dropping the compiled king attack
    costs 0.94% (its baseline), the 14 linear features take back 0.72% of it, not all. The compiled `kingSafe`
    (cubic `attCoef` over attacker types and zone squares, the queen gate) carries more than these features,
    despite the defects the review names; added on top they find almost nothing left. The signal of 44 (about
    12 cp per attacker against other engines) is too small and too local to show in the loss. Not implemented.
    Reading over 41-45: the refinements proposed by reading the code (passed pawns, king attack) predict no
    better than the compiled terms; the bias tables find drawishness (known, not a good lever) and small blind
    spots (queen against rook 0.23%, king attack 0.1-0.3%), each a quarter of the bar or less. The HCE is at the
    limit of what this data and this loss can show; the next gains are more likely in the search.
    Work files `C:\Learn\Tune\r100fit` (`exp-katt-*`, `fit-katt-add`, `fit-katt-drop` and logs).

46. Tangent export of the hidden passed pawn constants (`Eval/TUNING-REVIEW.md` 1): the constants of
    `perPassedPawn` as parameters of the fit. `hv_feat.py --set ptan` recomputes the term exactly (`--check
    ewPassPawnLev`: 0 differences) and writes per row the central difference t_P = (column at P + 1 - column at
    P - 1) / 2, side to move minus other, for P = KingProx, BlockO, BlockA, Min, MyCtrl, YoCtrl. `epPassA, B, C`
    stay: the polynomial is linear in them, but together with the weight `ewPassPawnLev` they are scale
    degenerate (and the user preferred to keep them). `hv_fit.py --free 't_.*[.]end'`: only the end weights of
    the tangents free, all compiled weights fixed; the step of P = fitted weight / 8 (the compiled end weight of
    `ewPassPawnLev`; the mid weight -1 is left out, 1/8 of the effect). Step: KingProx +0.35, BlockO +4.0,
    BlockA -0.3, Min +6.6, MyCtrl -1.4, YoCtrl +2.3; the linear model predicts -0.018% test loss. Yardstick with
    the real eval (`TuneSGD -X -c` with `epPassBlockO = 15, epPassMin = 37, epPassMyCtrl = 5, epPassYoCtrl = 9`
    on the validation export, c and k fitted): selection -0.019%, test -0.009% against the compiled values; the
    changed `eval` column agrees with the Python term within 1 cp. A second round is not worth it: the constants
    are at their optimum within noise, the integer shifts cost nothing measurable. Method note: `TuneSGD -X -c`
    applies config eval parameters to the `eval` column but not to the feature columns (the unit weight probes
    use the compiled parameters; reconstruction error then up to 19 cp): yardstick on `eval` only. Work files
    `C:\Learn\Tune\r100fit` (`exp-ptan-*`, `fit-ptan`, `ptan1.cfg`, `exp-ptan1-val`, `yard-base`, `yard-ptan1`).

47. King attack constants as eval parameters and their tangents (`TUNING-REVIEW.md` 1, after 46). Branch `kspar`
    (local, commits `b655367` identity, `955f12a`): `kingSafe` takes its constants from `epKs*`: the piece weights
    in 1/4 (`epKsP, N, B, R, Q, K` = 4, 12, 12, 20, 28, 12), the weights of the attacker count and of the free
    zone squares in the index in 1/4 (`epKsCnt`, `epKsFree` = 4, 4), the index shift (`epKsShift` 13), the root
    of the cubic of the attack table (`epKsCubic` 96, the table built in `EvalState`: identical to the old
    coefficients), `epKsFine` (0 = the old rounding c * (q / 16), 1 = (c * q) / 16); the index is clamped to
    the table. Not parameters: `zeros` (only shift - zeros matters), `maxks` (a scale like `ewKingSafe`), the
    doubling per zone square, the cap 63, the queen gate. Identity: `TuneSGD -X` export byte identical to rel100
    (44 files), perf 10251160 nodes, no warnings. `hv_feat.py --set kstan` recomputes `kingSafe` exactly
    (`--check ewKingSafe` 0 of 88000 differ) and writes central differences (steps 2 for the weights, 1 for the
    shift, 4 for the cubic). Yardstick on the validation export (real eval, c and k fitted), against compiled:
    `epKsFine = 1` alone selection -0.003%, test -0.016% (the tangent point); linear step at it (`--free
    't_Ks.*[.]mid'`, ewKingSafe is a middle game weight 1): P +0.5, N +0.3, B +2.8, R +1.9, Q -1.9, K -19.8
    (clamped to 0), Cnt +1.0, Free +1.8, Shift +3.3, Cubic +6.9, predicted -0.032%; full step selection -0.009%,
    test -0.043%; half step -0.023% / -0.023%. The king attack constants are at their optimum within noise, as
    the passed pawn constants (46): the hand-set shapes of the HCE terms are not where the loss is. Not merged
    (no gain; the parameters would cost a little speed for nothing). Work files `C:\Learn\Tune\r100fit`
    (`exp-ksfine-*`, `exp-kstan-*`, `fit-kstan`, `ksfine.cfg`, `ks1.cfg`, `ks1h.cfg`, `yard-*`).

48. Detune test of the loss as a guide to play (user's question after 46, 47: does a small loss gain near the
    optimum count more in play than the 0.8.0 rule of thumb says?). The passed pawn and king attack constants moved
    against the fitted tangent step, `det2` (2 x: loss +0.32% selection / +0.36% test) and `det4` (4 x: +0.75 /
    +0.77%), configs `hvar\cand\det2.cfg`, `det4.cfg` (`epKsFine = 1`), SelfPlay `kspar` with the config against
    `kspar` compiled (= rel100 eval), 4 shards x 1250 pairs, openings 0-4999 of the SelfPlay opening file, MEMO,
    2026-12-03 (about 2.5 h per slot at 10k nodes). Elo of the detuned side (95%, game level):

    | nodes | `det2` | `det4` | predicted `det2` | predicted `det4` |
    |---|---|---|---|---|
    | 1000 | -5.1 +- 6.2 | -5.9 +- 6.3 | -6 (-3 .. -10) | -13 (-8 .. -20) |
    | 10k | -2.6 +- 5.7 | -7.4 +- 5.7 | -12 .. -25 | -25 .. -55 |

    Reading: the detuned constants cost little in play, at most what the loss predicts and at 10k nodes far less
    (no amplification with depth as in finding 29: the search makes up for the eval errors of these terms). In Elo
    per 1% loss: about 8 .. 15 at 1000 nodes, 8 .. 10 at 10k nodes (the low end of the calibration of finding 29).
    The user's hypothesis (`det2` worse than -10 at 1000 nodes, near `det4`) does not hold: `det2` -5; that `det2`
    and `det4` are close at 1000 nodes is within the noise (+- 6). So the -0.02 .. -0.04% gains of 46, 47 are
    worth well below 1 Elo, and a tuning of `epKs*`, `epPass*` in play (SPSA) would need far more games than such
    a gain can repay: not done. The constants stay compiled as they are; `kspar` stays local. Results
    `C:\Learn\Data\results\memo\det*`, groups on MEMO in `C:\Learn\Tune\hvar\groups`.

49. Piece combinations and piece values by the number of pawns (user's idea: the material of the eval is linear;
    queen and knight are a good team, more pieces against fewer bigger ones, knights lose and bishops gain with
    fewer pawns). `hv_feat.py --set comb` (side to move minus other): `cQN`, `cQB` (queen with at least one
    knight / bishop), `cPcs` (pieces N + B + R + Q), `cNP`, `cBP`, `cRP` (knights, bishops, rooks times own pawns
    - 5), `cNPa`, `cBPa` (knights, bishops times all pawns - 10). Fit as 41 and 43 (weights and features, PST
    fixed, offset and k per source). Prediction: -0.05 .. -0.2% together, below the bar. Result against the
    weights alone (`fit1`): test -0.144%, selection -0.035% (imbalances 43: -0.23% / -0.12%); the halves differ
    as much as the gain, so it is mostly noise. Fitted values (cp per unit, mid / end): `cQN` -5 / +23, `cQB`
    +1 / +22 (any queen with a minor gets about +22 cp in end games, a knight no more than a bishop: the queen and
    knight team is not seen), `cPcs` +47 / -25 (more pieces good in the middle game, fewer in the end game; it
    trades with the piece values and the pawn products), `cNP` -2 / +11 and `cNPa` +2 / -1 (a knight gains about
    10 cp per own pawn over 5 in the end game: the Kaufman direction), `cBP` +4 / -4 and `cBPa` +1 / +4 (bishop
    nearly flat), `cRP` +3 / -3 (rook a little better with fewer own pawns). Below the bar (-0.8 .. -1%), not
    implemented; with finding 48 the gain would be worth about 1 Elo at most. If ever: `cNP` end alone (one
    weight, the old commented NRCorrection of `Eval/Core.hs` in another form). Work files `C:\Learn\Tune\r100fit`
    (`exp-comb-*`, `fit-comb`, `fit-comb.log`).

50. Coarse weights at a finer scale (user's idea: terms with small integer weights cannot be tuned finely; a
    rescaling would move the scale from the feature into the weight, e.g. the king attack table divided by 16 and
    `ewKingSafe` 16, where the maximum 4500 of the table is the same scale as the weight). The most a finer scale
    can give is the continuous fit of these weights alone (`hv_fit.py --free`, offset and k per source, on the
    export of 40, PST and all other weights fixed). Against compiled (selection / test):
    all six (`ewKingSafe` 1 / 0 -> 1.4 / -0.2, `ewKingOpen` 3 / 1 -> 3.1 / 0.0, `ewKingPlaceCent` 4 / 1 -> 2.6 / 3.4,
    `ewKingPlacePwns` -4 / 7 -> -3.9 / 6.7, `ewSpace` 1 / 0 -> 1.2 / 0.0, `ewPassPawnLev` -1 / 8 -> -0.9 / 7.6)
    -0.22% / -0.068%; alone: `ewKingSafe` -0.03 / -0.05% (king safety 40% stronger in the middle game),
    `ewSpace` -0.09 / +0.01%, `ewPassPawnLev` -0.02 / -0.04%, `ewKingPlaceCent` (not coarse, a control) -0.06 /
    -0.01%. Below the bar (-0.8 .. -1%); by 48 about 1 Elo at most. The coarse weights are not where the loss is;
    no rescaling. If ever: the king attack scale (table maximum 4500 -> about 6300) is the one with a consistent
    sign on both halves. Work files `C:\Learn\Tune\r100fit` (`fit-coarse*`, `fit-c-*`).

51. Pawn storm and shelter on the king's files (`Eval/EVAL-REVIEW-MISSING.md` 2; user's idea: the storm pawn as a
    forecast before it attacks the king zone, where `kingSafe` counts it). `hv_feat.py --set storm`, per king the
    three files around it (king file clipped to b..g), ranks relative to the king's back rank, counts of files
    (side to move minus other): nearest enemy pawn on rank <= 3, 4, 5, >= 6 (`sS3` .. `sS6`), the same with a
    queen of the storming side (`sSQ3` .. `sSQ6`), the storm pawn blocked by the shelter pawn (`sBlk`); shelter
    pawn missing, on rank 3, >= 4 (`hMiss`, `hR3`, `hR4`), missing on an edge file (`hEdge`), open file (`hOpen`).
    Fit as 49. Prediction: close storm negative in the middle game, together -0.05 .. -0.2%. Result against the
    weights alone: selection -0.12%, test +0.09% (the test half gets worse); the weights are unstable (`sS3` mid
    -601 against `sSQ3` +735, the far classes a few cp with changing signs), no consistent storm signal. Shelter
    as in 44: nothing. Reading: the storm before contact is not where the loss is; what matters of it is
    already seen when the pawn attacks the zone (`kingSafe`) or opens a file (`ewKingOpen`). Not implemented.
    Work files `C:\Learn\Tune\r100fit` (`exp-storm-*`, `fit-storm`, `fit-storm.log`).

52. Threatened pieces of both sides (S14 of 0.9.0; user: `enPrise` counts only the mover's pieces, right in QS
    leaves but imprecise in interior nodes, where the static eval decides RFP and futility). `hv_feat.py --set
    threat`: a piece is threatened when attacked and not defended or attacked by a cheaper piece (values 1, 3, 3,
    5, 9); mover and other apart (not differences): value of the most valuable and second most valuable
    threatened piece and "two or more" (`tM1`, `tM2`, `tM2n` mover; `tO1`, `tO2`, `tO2n` other, capturable by the
    mover). Check: the hanging part recomputes `ewEnpHanging` exactly (0 of 88000 rows differ). Frequencies
    (validation rows): mover threatened 27.5%, two or more 3.4%; other side 8.2%, two or more 0.7%. Prediction:
    `tM2` clearly negative in the middle game, the other side rare and unstable, together -0.05 .. -0.3%. Result
    against the weights alone: selection +0.004%, test 0.000%: nothing. Weights (cp per unit of value, mid /
    end): `tM1` -2 / +1, `tM2` -1 / -1, `tM2n` +1 / +3 (the double threat against the mover is not an error of
    the eval in these positions), `tO2` / `tO2n` large and opposite (0.7% of the rows, noise). The training rows
    are the leaves of searched lines in games: where the search let a double threat stand, it was not costly.
    So the eval needs no threat term for its leaves; the user's point stays: in interior nodes the static eval
    is used for pruning, and the threat bitboards could steer RFP and futility (register: "RFP: cut more when an
    opponent piece hangs", S13, S12/S22 adopted for own hanging pieces). That is a search test (cut rates, games),
    not a loss test. Work files `C:\Learn\Tune\r100fit` (`exp-threat-*`, `fit-threat`, `fit-threat.log`).

53. Headroom of the eval on its residuals (`TUNING.md` 3 c; user's choice after 49-52). `hv_headroom.py`
    (BarbarossaTuning): a gradient boosted correction (sklearn HistGradientBoostingRegressor, Gauss-Newton steps,
    early stopping on the selection half) on top of the compiled eval with offset and scale per source, on the
    export of 40 (1.6M training rows, selection 270k, test 278k). Inputs "tab": the export's columns (eval, phase,
    scale, special, all feature columns) and from the FEN piece counts, king squares, pawns per file (side to
    move = own); "board": tab + the 768 piece-square indicators. Test / selection loss against compiled:
    - free correction, tab with the 50 moves counter -2.19% / -2.35%; without it -1.88% / -2.32%;
    - only a scale of the eval (z0 * (1 + g(x)), tab without the counter): -1.78% / -1.81%;
    - scale first, then an additive correction on top: tab -2.01% / -2.22% (additive part -0.24% test), board
      -1.78% / -2.33% (nothing on test: the 768 indicators overfit).
    Where (free model): end games (phase < 64) about two thirds; rook against rook -0.45%, a lone minor against
    pawns -0.4%, bishop against bishop -0.1%; about half in self-play, the other half spread over the engines.
    Median scale factors (test rows): rook against rook 0.77, bishop against bishop 0.41 (mostly opposite
    colours), knight against bishop 0.79, queen against queen 0.84; middle games with many pieces 1.1 .. 1.25
    (one k per source is a compromise between phases). Reading: (a) no additive term, and no set of terms the
    tabular inputs or the board can express, has headroom above the bar (-0.8 .. -1%) on this data: the
    additive part is about -0.25%, which explains why 41-52 found little; (b) the headroom is a scale of the
    eval by material and phase, the drawishness of 37 in a finer form (37: -2.0% loss, +4 Elo timed). A scale
    changes the move choice only where it differs between the positions compared (trades into or out of an
    ending), so its Elo per 1% is low. If the eval is to improve on this data, it is a scale table by material
    signature (opposite bishops, rook endings, minor against pawns) and a phase dependent confidence, then
    matches; new additive terms are not worth it. Work files `C:\Learn\Tune\r100fit` (`head-*`, logs).

54. Scale table on top of the compiled eval (user's choice after 53). `hv_scale_table.py` (BarbarossaTuning):
    eval' = eval * exp(sum of log factors of descriptors), offset and k per source fitted jointly, ridge; the
    compiled scaling (drawScale, knowledge rule, 50 moves) stays in the eval. Stronger side by the sign of the
    eval (as drawScale). Same data as 53. Test / selection against compiled:
    - phase alone (8 buckets) -0.13% / -0.17%; |eval| buckets alone (shape of the sigmoid) -0.02% / -0.10%;
      pawns of the stronger side alone -0.28% / -0.21% (the compiled epScP* fitted on older self-play, 37);
    - material signature (stronger v weaker without pawns, opposite bishops apart) + phase: -0.31% / -0.50%;
    - phase, pawns of the stronger side, pawn difference, one wing: -0.52% / -0.47%;
    - all of these (signatures with 10k training rows of their own, 158 factors): -0.62% / -0.58%;
    - plus phase x pawns x pawn difference cells (173 factors): -0.85% / -0.77%; signature x pawns and phase x
      pawns cells (346): -0.88% / -0.85% (ridge 1e-4: -0.74%).
    Bounds by boosted scale models (`hv_headroom.py --steps scale,scale`, `--exclude`): piece counts and phase
    -0.80%, plus pawns per file -1.04%, plus the eval itself -1.37%, plus king safety and passed pawn columns
    -1.68% (53: all columns -1.78%). So a table by material and pawn counts reaches what any function of them can;
    the rest of 53's scale lies in the pawn structure and the size of the eval (sigmoid shape by material).
    Factors (additive table, relative): the stronger side with 0 / 1 pawn 0.83 / 0.90 (on top of the compiled
    22 / 36 of 64), one pawn up 0.96, pawns down -1 / -2 1.07 / 1.24 (the stronger side by eval is behind in
    pawns: more decisive than scaled), end game phase 0.93; lone minor against pawns 0.74 (B v), queen
    against rook 0.71, rook against bishop 0.82 (worse on test), opposite bishops 0.80 more, with rooks 0.87.
    Reading: at the lower edge of the bar (-0.8 .. -1%); by 37's ratio (-2.0% for +4 Elo) worth about +2 Elo, not
    measurable by an SPRT in reasonable time. A compact form for the engine: refit the drawScale factors on this
    data, add the pawn difference, a phase factor and about 20 signature factors (minor against pawns, Q v R, R v
    B, opposite bishops with rooks). Work files `C:\Learn\Tune\r100fit` (`st-*`, `head-scale-*`, logs).

55. Loss weight of the engine games (user's question: do we follow 0.8.0's procedure?). Offset and k per source:
    yes since 40. The weight: 40 used x1 because the engine games are 45% of its training positions (38: x5 = 26%
    of the loss won +27 Elo, x15 = 51% lost self-play). Weights refitted (`hv_fit.py --models hce,hce-tuned
    --weight '^u=<w>'`), validation exported with each config (`TuneSGD -X -c`, exact eval), c and k per source
    fitted on the selection half, loss on the test half per group against the compiled eval, 95% by game blocks:
    | weight | engine share | self-play | engines | all |
    | x0.3 | 23% | +0.25 +- 0.22% | -0.15 +- 0.19% | +0.03 +- 0.14% |
    | x0.5 | 29% | +0.24 +- 0.23% | -0.21 +- 0.21% | -0.00 +- 0.15% |
    | x1 | 45% | +0.17 +- 0.27% | -0.23 +- 0.20% | -0.05 +- 0.16% |
    | x2 | 62% | +0.55 +- 0.36% | -0.38 +- 0.31% | +0.04 +- 0.23% |
    | x4 | 77% | +0.82 +- 0.40% | -0.37 +- 0.35% | +0.17 +- 0.27% |
    Reading: every refit trades self-play against engine games; none gains on both, and x1 is as good as any.
    The compiled eval (0.8.0's w5) is at the fixed point for both groups. The noise of one candidate's test loss
    on this half is about +-0.15% (all) and +-0.2 .. 0.4% per group: a term worth -0.1 .. -0.2% cannot be shown
    on this data alone (more games of the same kind would sharpen the measurement, not move the eval).
    Work files `C:\Learn\Tune\r100fit` (`fit-w*`, `exp-w*-val`).

56. The compact scale table of 54 in the engine (branch `sctab`, local, 6b3c13e from rel100 e469faf; built in a
    feature session). `drawScale` multiplies after its old factors the table factors (1/1024): pawns of the
    stronger side, pawn difference, one wing, number of pieces, phase x pawns cells, 20 signatures; `epScTab = 0`
    is the old eval exactly. Checks: the export equals the Python model (546k rows, 0 outside 4 cp + 1%),
    `epScTab = 0` gives the identical export and the perf nodes of rel100 (10251160), colour symmetric, perft;
    perf nodes with the table 10272642; speed: the table costs about 1.9%. Data (54): -0.80% test / -0.79%
    selection, integer form -0.87% +- 0.31 (self-play -1.5%, engines -0.35%). Prediction: about +4 +- 6.5 at
    10k nodes (by 37). Match: SelfPlay `sctab` at 10k nodes, 8004 games (3 shards, mini), the table off
    (`hvar\cand\sctab-off.cfg`) against the compiled table: table off **+15.6 +- 6.4** (52.2%, W/D/L 3007 /
    2348 / 2649), so the table loses about 16 Elo. Reading: the largest loss gain of the eval since 38 turns
    into a clear loss in play. The scale is the one kind of change the loss rewards without bounds on its
    side effects: factors that jump between material classes (signatures, number of pieces, pawn difference,
    phase cells) make trades look better or worse than they are, and the search follows these steps (finding
    13's overshoot in another form); 37's scale was smoother (few factors, all below 1 in end games) and gained.
    The loss alone cannot judge a scale; a scale needs a match per part. Open, not done: which part hurts (the
    refit of the old drawScale factors, the pawn difference, the signatures, the middle game factors above 1).
    Results `C:\Learn\Tune\hvar\groups\sctab-off-10k`.
    Per part (2026-12-03, `epScTab` as a bit mask, f912fd6; each part alone against the table off, `-Base
    sctab-off.cfg`, 8000 games at 10k nodes on MEMO, openings 0-3999): pawns + pawn difference + wing (7) -7.9,
    number of pieces (8) -6.2, phase x pawns (16) -6.9, signatures (32) -4.3, each +- 6.3 (data gains -0.43,
    -0.29, -0.05, -0.11%). Predicted -3, -8, 0, -4: the ranking by the hypothesis of the trade steps (pieces
    worst) is wrong, and the part with no data gain (16) loses as much as the others. Every part loses about 4-8
    (mean -6.3 +- 3.2), the sum -25 is more than the whole table's -15.6: not additive, a common cost of any of
    these scales rather than a bad part. A scale by material class keeps the order of the moves that do not
    change the class, so it acts only through trades and through the margins of the search (futility, RFP,
    delta pruning, in cp of the old scale). Decision: the scale table is closed, no part kept; `sctab` stays
    local. The smooth scale of 37 (+4 timed) remains the only scale that gained. Results
    `C:\Learn\Data\results\memo\sctab-p<m>-10k`.
57. Static eval at the roots of real games (user's idea: root positions are not quiet and stand for the interior
    nodes, where the eval drives the pruning). Data: the `-d` files of the 1.0.0 games (r100 runs), every 8th
    search, |score| <= 2000: 289,649 roots (`root_positions.py`, `C:\Learn\Tune\roots`), exported with the rel100
    TuneSGD, threat features of 52 added (`exp-threat`); 287,912 without special eval. err = root score - static
    eval (cp, mover's view): mean +16.5, median -6, sd 224, percentiles 1/5/25/75/95/99 -620 / -212 / -46 / 39 /
    386 / 963. By the threat situation, P(err < -50 / -100 / -200 / -300) (the static eval too high: the error a
    reverse futility cut makes):
    quiet (no piece threatened by a cheaper one, 60%) 21.6 / 9.5 / 4.1 / 2.5%;
    own piece threatened (tM1 > 0) 27.7 / 16.1 / 7.6 / 4.6%;
    opponent's piece capturable (tO1 > 0) 20.9 / 13.0 / 6.7 / 4.3%; err there is mostly positive (median by
    the value of the piece 3 / 5 / 9: +282 / +394 / +1064), but a static eval raised by the median gain would be
    too high in 18% of these positions by 200 (the capture is often not free).
    Quiet positions by phase (P(err < -100), sd): full material 3.8%, 66; then 8.2%, 107; 10.2%, 123; end games
    (phase < 64) 13.1%, 160. A boosted model of err (clipped +-600) on the threat features and phase explains
    26% of its variance (sd 175 -> 151), almost all of it the capture of a hanging piece.
    Reading for the search: RFP (cut when eval - 50 * depth >= beta, +100 when own pieces hang) is in line with
    the data: with own pieces hanging P(err < -150) 10.6% is near quiet P(err < -100) 9.5%. Cutting more when an
    opponent piece hangs (register, S13) finds no support: the raw tail is not smaller than quiet and the
    corrected one is larger. The error of the eval grows about 3x from full material to the end game at the
    same margin: a phase-dependent RFP margin (smaller with full material, larger in end games) is the lever
    the data shows. Caveats: the root score is a deep search, the pruning compares with depth 1-6, so these
    tails are upper bounds of the error of a cut; roots are positions of play, not all interior nodes.
    For training: on roots the threat features add nothing linear (52); the quiet roots are what the QS
    leaves already give, so root positions as training data for the weights promise little beyond them.
58. Blind spots against Stockfish 16 (user's idea: positions Barbarossa still thinks equal while a much stronger
    engine already sees it losing). Data: `ug-sf-a`, `r100b` data build against Stockfish 16 (1 thread, hash 16),
    10+0.1, 2400 games, 0 wins, 18 draws; joined 95,275 positions (source ufStockfish16). `blind_spots.py` (signal
    mode: Stockfish >= +150 at every move from the start, Barbarossa >= -50 at the start and > -150 throughout, at
    least 3 moves): 1,556 windows in 2,400 games, 11,671 positions (`C:\Learn\Tune\blind\bs-sf-a`); lengths
    3-5: 578, 6-10: 692, 11+: 286 windows. Diagnosis (`C:\Learn\Tune\blind\diag`, `diag_an2.py`, rel100 export of
    all Barbarossa moves, in its view): window positions against control positions of the same games with
    |B| <= 150 and Stockfish < +100, ply >= 16, reweighted to the same phase and Barbarossa score (7,819 against
    8,005; B -37 / -31, phase 141 / 141, ply 33 / 29).
    Descriptors (total variation distance, blind against control): king shelter 0.24 and open files at the king
    0.25 (both kings: shelter m0 o1 3.0 / 0.6%, both shelters intact 5.5 / 19.8%), passed pawns 0.17 (+-2 4.7 /
    1.2% and 4.5 / 2.0%), material imbalances 0.16 (balanced 75 / 91%; exchange for two minors 2.2 / 0.4%),
    opposite bishops 11.4 / 6.5%; pawns, pawn wings, queens, safe checks hardly differ (<= 0.09). The differences
    are symmetric (own and opponent's): the blind spots are sharp, unbalanced positions, not one side's feature.
    Eval columns in Barbarossa's view (standardized difference): advanced attacks -0.37, space -0.29, bishop
    mobility -0.20, king safety -0.20 (-65 against -10), rook and queen mobility -0.13: Barbarossa's eval sees
    these deficits but other terms make up for them. The disagreement O + B (Stockfish's view of the opponent
    plus Barbarossa's score, clipped +-800, sd 117) on all moves from ply 16 with |B| <= 150, ridge, CV by game:
    B and phase explain 2.7%, with the eval columns 10.7%; at the same score it rises when Barbarossa's king
    safety (-19 cp per sd), rook, knight and bishop mobility (-11 .. -12), king pawn distance (-9) are worse.
    Reading: at equal score, a deficit in king safety and mobility is worse than the eval says, against a strong
    opponent; self-play shows no such bias (44, 45: king safety at its optimum, attack features no gain), so it is
    a blind spot in the sense of `eval-term-test`. Caveats: Stockfish's centipawns are not Barbarossa's scale
    (B in the model takes the linear part), its eval is a deep search (tactics are in it), 10.7% is a small part
    of the variance, and all windows end in losses (no label signal beyond the evals). Next: the blind set as a
    source of its own in a fit (offset and k per source) on top of `sp50x-a`/`-b` (and `-c`), to see whether king
    safety and mobility weights move and the yardstick on the other sources holds.
    Note 2026-12-04 (user's question: `kingSafe` counts an attack only while the attacker has a queen, the
    gate in `ksSide`): queens in the blind positions, Barbarossa's view (`diag\diag_queens.py`, `diag_queens.txt`):
    all 11,671 window positions both 63.4%, none 33.9%, opponent only 1.8%, Barbarossa only 0.9%; matched as above,
    blind against control: both 59.5 / 59.8%, none 37.7 / 39.0%, opponent only 1.8 / 0.8%, Barbarossa only 1.0 /
    0.5%. In about 36% of the blind positions the opponent has no queen, so the attack on Barbarossa's king counts
    0 there, but no more often than in control positions of the same phase and score: the gate is not where the
    blind spots gather (the matching on phase takes most queen differences out; unmatched control has 52% none).
    Split by the opponent's queen, each part matched again (`diag_queens2.py`, `diag_queens2.txt`): with its queen
    (4,654 blind, phase 181) the king signal of 58 is all there: shelter and open files TV 0.25 on both kings
    (Barbarossa's king 1+ open files 47 / 21%), attackers 0.06, safe checks 0.05; eval columns king safety -0.23,
    advanced attacks -0.37, space -0.31, rook mobility -0.29; ridge of O + B R2 0.002 -> 0.119, king safety the
    largest coefficient (-23.5 cp per sd). Without its queen (3,048 blind, phase 82, nearly all without any queen)
    king exposure differs little (shelter 0.09-0.10, open files 0.12, attackers 0.06-0.08, safe checks 0.01-0.02);
    the blind spots there are piece activity in the end game: bishop mobility -0.34, advanced attacks -0.35, centre
    bishop attacks -0.32, bishop distance to the own king -0.27, space -0.26; ridge R2 0.048 -> 0.090 (knight
    mobility, king pawn distance, advanced attacks, passed pawn levers). Reading: the queen gate hides no king
    attack blind spot; a gate-free `kingSafe` has no support here. The queenless blind spots are about activity,
    which the refit of 59 (mobility weights up) already addresses.
59. Blind set of 58 in a refit (user's go-ahead after 58). Data: the benchmark of 40 (`C:\Learn\Tune\r100fit`,
    1.6M training rows, its selection and test halves) plus the blind windows as a source `bs` with its own offset
    and k: shards 1-3 for training (8,848 rows), shard 4 split by game into selection (1,371) and test (1,452)
    (`C:\Learn\Tune\bsfit`). `hv_fit.py --models hce,hce-tuned --sources ... --source-k`, PST fixed, the blind
    source weighted x1, x5, x20 (`--weight '^bs=5'`). Benchmark test loss (without blind rows) of hce-tuned:
    x1 0.078600, x5 0.078733, x20 0.079379, against 0.078590 of the refit without the blind set (40's fit1) and
    0.078655 compiled. Blind test loss with c and k fitted on the blind training rows, each config exported
    (`ctrl\`): compiled 0.1518, fit1 0.1395 (-8.1%), x1 0.1364 (-10.1%), x5 0.1228 (-19.1%), x20 0.1143
    (-24.7%); selection half alike. Weights moving with the blind weight (fit1 -> x1 / x5 / x20, compiled first):
    rook mobility mid 40: 46 -> 50 / 62 / 85, knight mobility end 30: 34 -> 36 / 43 / 60, queen mobility mid 19:
    31 -> 32 / 36 / 43, king threat mid -170: -332 -> -340 / -377 / -472, king safety mid 1: 1.3 -> 1.4 / 1.6 /
    2.0, king pawn distance mid -47: -4 -> 7 / 43 / 106, advanced attacks end 5: 3 -> 4 / 8 / 18.
    Reading: the refit of 40 (-0.08% on the benchmark, below the bar, never played) already removes 8% of the
    blind loss: the benchmark holds the same signal, rare enough to count little in its loss. The blind set pushes
    further along the same weights (mobility, king threat, king safety), as 58's diagnosis said, at a small cost on
    the other data up to x5. Caveats: every blind label is a loss (the fit can only lower the eval where these
    features say so; the benchmark keeps it honest), the blind test is 1,452 rows of about 150 games, and a blind
    loss has no known Elo scale. Configs for a screen: `hvar\cand\bsw-fit1.cfg` (fit1 weights) and `bsw-bs5.cfg`
    (x5), both with `epScTab = 0` for SelfPlay `sctab`; a screen at 10k nodes against `sctab-off.cfg`, and since
    the gain is meant against stronger engines, a gauntlet against strong opponents rather than self-play
    decides.
    Note 2026-12-04: `ewKingThreat` ("king threat" above) is the king attacking enemy pieces no pawn defends
    (`kingPlace`), not a threat to the king.
60. Shelter while the enemy has a queen (user's question after 58: the open files at the king are in the blind
    spots, the eval has king openness and a castle term but nothing that looks at the shelter pawns per file; 58's
    split showed the signal only with the attacker's queen on; 51 tested shelter without that gate: nothing).
    `hv_feat.py --set shelq` (BarbarossaTuning d015297): per king, counted only when the other side has a queen,
    the three files around it (king file clipped to b..g), ranks relative to the king's back rank, mover minus
    other: `qHalf` (no own shelter pawn, enemy pawn on the file), `qOpen` (no pawn), `qKMiss` (king file without
    own shelter pawn), `qR3`, `qR4` (shelter pawn on rank 3, >= 4), `qUp` (king on rank >= 3). Non-zero in the
    blind training rows / self-play (so10): qHalf 29 / 15%, qOpen 9 / 10%, qKMiss 16 / 12%, qR3 35 / 18%, qR4
    32 / 15%, qUp 2 / 6%. Code facts behind the question (`Eval/Core.hs`): `ewKingOpen` counts the lines from the
    king blocked by any pawn (a half-open file with an enemy pawn counts as closed), weighted by the enemy rooks
    and queens; `ewKingPlaceCent` (`kingMaterBonus`) counts own pawns in a fixed block a-c or f-h (rank 2 double,
    rank 3 single) times the king's nearness to the castled corner and the enemy material, only with the enemy
    queen; `ewKingPlacePwns` is the king near passed pawns, `ewKingPawn` the pawns the king attacks.
    Data and fit as 59 (`C:\Learn\Tune\bsfit`, `exp-shelq-*`; `bq-*` scored on the benchmark without blind rows,
    `vq-*` on the blind rows, `fit-q*` on both). Prediction (TUNING.md, before the fit): benchmark test -0.02 ..
    -0.1%, blind test a further 1 .. 4 points below 59 at the same blind weight.
    Benchmark test / selection (compiled 0.078655 / 0.078341): 59 x1 0.078600 / 0.078129, shelq x1 0.078657 /
    0.078048; 59 x5 0.078733 / 0.078293, shelq x5 0.078843 / 0.078216; shelq x1 without `ewKingPlaceCent`
    0.078654 / 0.078039. Blind test / selection (c and k of the fit; compiled 0.151760 / 0.164536): 59 x1
    0.133371 (-12.1%) / 0.146563, shelq x1 0.128859 (-15.1%) / 0.143344, without `ewKingPlaceCent` 0.129394
    (-14.7%); 59 x5 0.123902 (-18.4%) / 0.138669, shelq x5 0.117496 (-22.6%) / 0.134130. (In hv_fit's own c and k
    59's blind losses are a little lower than with the export refit of 59: -12.1 against -10.1% at x1; compare
    within one method.) Weights x1, mid / end (cp per file): qOpen -164 / +204, qKMiss -45 / +95, qHalf -13 / -61,
    qR3 +25 / -102, qR4 +81 / -79, qUp +59 / +20; x5 the same signs, larger (qOpen mid -280); without
    `ewKingPlaceCent` qHalf mid -167, qOpen -338, qR3 -73, qR4 -78: the castle term held the shelter part.
    Prediction wrong for the benchmark (no gain at all on the test half, -0.10% on the selection half: noise),
    right for the blind set (3.0 and 4.2 points, both halves). Reading: the gated shelter is a blind-spot term:
    nothing in self-play and against equal or weaker engines, a clear part of the loss in positions a strong
    opponent wins. A file next to the king without pawns while the enemy has a queen costs about 1.5 pawns in the
    middle game. It can replace `ewKingPlaceCent` at equal loss (cleaner: per file, any king file), but the end
    weights flip sign (with queens on in the end game, the open king is an active king) and the shelter pawn
    classes trade with the castle term, as 51's storm weights did. No Elo scale for the blind loss: the `bsw`
    gauntlet (59's weights x5) tells first whether a lower blind loss gains against strong engines; only then is
    the shelter worth a branch (a middle game term, end weights at 0 or a phase gate), tested the same way.
61. Shape of the castle term (user's idea: the shelter part of `kingMaterBonus` is linear in the pawns on rank 2
    and 3, a full shelter may be worth more than its pawns, perhaps minus a constant). `hv_feat.py --set kcq`
    (BarbarossaTuning): per king, only while the other side has a queen, per corner block (a-c, f-h) S = 2 * own
    pawns on relative rank 2 + own pawns on rank 3, P = the king's nearness to the corner (proxyBonus of the
    distance to b1 / g1, a quarter of it to a1 / h1), M = the other side's material factor; columns `kcP` = M * P,
    `kcS` = M * S * P (the compiled column before its shift), `kcS2` = M * S^2 * P / 6, mover minus other, / 32.
    `--check ewKingPlaceCent`: 0 of 134,823 rows differ. Fits as 59 x1 (`C:\Learn\Tune\bsfit`, `exp-kcq-*`,
    `kq-<form>-bench` / `-bs`), `--drop ewKingPlaceCent` and the shape columns in its place: linear (`kcS` only),
    quadratic (`kcS`, `kcS2`), free (all three). Prediction (TUNING.md, before the fit): c2 > 0 in the middle game,
    benchmark test -0.01 .. -0.05% against 59 x1.
    Benchmark test / selection: linear 0.078600 / 0.078129 (= 59 x1, the check of the setup), quadratic 0.078592 /
    0.078143, free 0.078598 / 0.078134. Blind test / selection: linear 0.133342 / 0.146581, quadratic 0.133490 /
    0.146490, free 0.132626 / 0.145766. Weights (mid / end): linear `kcS` 2.4 / 2.7; quadratic `kcS` 3.8 / 2.1,
    `kcS2` -1.5 / 0.6; free `kcP` 18.4 / -62.6, `kcS` -3.5 / 26.8, `kcS2` 3.3 / -15.9. Value per unit of M * P in the
    middle game at S = 0, 3, 6 (6 = full shelter on rank 2): linear 0, 7.2, 14.4; quadratic 0, 9.2, 13.8 (concave);
    free 18.4, 13.9, 17.2 (a U, ill-determined: near a corner the king nearly always has pawns, constant and slope
    trade).
    Prediction wrong: c2 is negative in the middle game, the first shelter pawns are worth more than the last, and
    no shape gains (-0.01% at most, the selection half the other way; blind -0.5% with the constant, noise at 1,452
    rows). Reading: the data does not tell the shapes apart; the linear form of the compiled term is as good as any.
    With 60 (the per-file shelter replaces the term at equal loss) the castle term carries what the data shows of
    the shelter; a better shape is not where a gain is. Not implemented.
62. Mobility in the enemy king's wing (user's idea: the room the opponent's pieces have to bring an attack, before
    they touch the king zone, e.g. a queen that can go safely to the f, g, h files of a castled king).
    `hv_feat.py --set wmob` (BarbarossaTuning): wing = the three files around the enemy king (king file clipped to
    b..g); per piece type the wing squares a piece attacks that are not occupied by its own pieces and not attacked
    by any defending piece, pawn or king, summed over the pieces: `wmN`, `wmB`, `wmR`, `wmQ` on the whole files,
    `whN` .. `whQ` only in the defender's half (its ranks 1-4); the side to move's attack minus the other's; checked
    by hand on a position. Fits as 59 (`C:\Learn\Tune\bsfit`, `exp-wmob-*`, `wm-*`, `wm5-*`), added to the weights,
    PST fixed. Prediction (TUNING.md, before the fit): rook and queen weights positive, benchmark test -0.02 ..
    -0.1% against 59 x1, blind test 1 .. 3 points lower.
    Benchmark test / selection: x1 0.078636 / 0.078104 against 59's 0.078600 / 0.078129 (+0.05% / -0.03%), x5
    0.078792 / 0.078281 against 0.078733 / 0.078293 (+0.07% / -0.02%). Blind test / selection (compiled 0.151760 /
    0.164536): x1 0.131406 (-13.4%) / 0.144930 against 59's 0.133371 (-12.1%) / 0.146563; x5 0.121638 (-19.9%) /
    0.136771 against 0.123902 (-18.4%) / 0.138669. Weights x1, mid / end (cp units of the mobility weights, which
    the fit set to N 80, B 45, R 45, Q 30 in the middle game): `wmN` -5 / -10, `wmB` +1 / -2, `wmR` +22 / -5, `wmQ`
    +21 / 0, `whN` +63 / -24, `whB` -5 / +18, `whR` +59 / +10, `whQ` -6 / -5; x5 alike, larger (`whR` +100). A safe
    rook square in the enemy king's half counts about 45 + 22 + 59 = 126 in the middle game, 2.8x a rook square
    elsewhere; a knight square there 80 - 5 + 63 = 138, 1.7x; the queen's wing squares +21 on 30 wherever they are.
    Prediction right for the signs of rook and queen and for the blind set (1.3, 1.5 points), wrong for the
    benchmark (nothing: the halves go opposite ways). Reading: as 60, a signal only in the positions a strong
    opponent wins; half the size of the shelter's (3.0, 4.2 points) and not tested together with it. In self-play
    and against equal or weaker engines the eval's mobility and `kingSafe` already carry what the wing mobility
    adds. Not implemented; like 60 it waits for the `bsw` gauntlet (whether a lower blind loss gains Elo against
    strong engines). If it does: the rook and knight squares in the king's half as an input of the `kingSafe`
    attack index (the user's "in conjunction with king safety") rather than as linear terms.
63. Shelter and wing mobility together, judged per source group (user's question after 62: why do features that
    predict the Stockfish games much better do nothing on the general fit). Reading before the fit: the benchmark
    labels come from games where nobody punishes the blind spot (self-play shares it, 44), and the blind set is
    selected (Stockfish already winning, every label a loss), so any feature that marks sharp positions gains
    there; the honest test is unselected games against strong engines. `hv_fit.py --groups 'NAME=REGEX;...'`
    (BarbarossaTuning) reports selection and test loss per group of sources; `hv_feat.py --set kshw` = shelq +
    wmob. Training: the benchmark of 40 without the blind set (`C:\Learn\Tune\bsfit`, `exp-kshw-*`); groups
    self-play (`so*`, 136k test rows), 0.8.0 (`sv*`, 12k), strong opponents (`um*`: ByteKnight, GreKo 2026,
    MagicTree, Pluto, against which `r100a/b` scored 28-39%; 27k selection, 29k test rows), others (`uj`, `uo`,
    `uq`, `uz`). Fits: plain refit (`j-base`), six middle game weights (open, half-open, king file without shelter
    pawn; knight and rook squares in the king's half, queen squares on the wing files) replacing
    `ewKingPlaceCent`, end weights fixed at 0 (`j-six`), all 14 free with `ewKingPlaceCent` (`j-all`). Prediction
    (TUNING.md, before the fit): strong test -0.1 .. -0.3% against the refit, the other groups within +-0.05%.
    Group losses of hce-tuned, selection / test: plain refit self 0.065626 / 0.066463, 0.8.0 0.067647 / 0.074616,
    strong 0.094009 / 0.086082, others 0.091957 / 0.093342; six: 0.065565 / 0.066499, 0.068019 / 0.075292,
    0.093787 / 0.086057, 0.091855 / 0.093422; all 14: 0.065511 / 0.066483, 0.067713 / 0.075365, 0.093924 /
    0.086185, 0.091862 / 0.093385. Against the plain refit: six strong -0.24% / -0.03%, self -0.09% / +0.05%,
    others -0.11% / +0.09%, 0.8.0 +0.55% / +0.91% (12k rows); all 14 strong -0.09% / +0.12%, self -0.18% /
    +0.03%, others -0.10% / +0.05%, 0.8.0 +0.10% / +1.01%. Weights of six (mid): half-open -88, open -82, king
    file +13, queen wing squares +15, knight squares in the king's half +30, rook +82. The plain refit itself
    against compiled: strong -1.40% / -0.48%, others -0.20% / -0.32%, self -0.07% / +0.24%.
    Prediction wrong: on unselected games against strong engines the features gain nothing (test -0.03% and
    +0.12%, inside the noise of the halves). Reading: the gains of 60 and 62 on the blind set are a selection
    effect (or a signal too small to show in 29k rows of games against these engines), not a missing eval
    knowledge that costs points against them in general. Shelter and wing mobility are closed for now. Side
    result: the plain refit of 40 (never played) helps most against the strong opponents (-0.48% test) and costs
    in self-play (+0.24%): `bsw-fit1.cfg` is that refit; the `bsw` gauntlet plays its blind x5 variant.
64. Full refit on the roots instead of the leaves (user's idea, "radical": all root positions of the training
    data, the eval features as they are). `uci_data.py --root` (BarbarossaTuning) writes the root fen, root score
    and the result from the mover's side for every search that has a leaf (the same searches as the leaf join);
    `finish_data_run.py --root` runs it on a stored run without touching the run folder. The 8 runs of the
    benchmark of 40 with their prefixes: 2,301,882 roots, per source exactly as many as leaves; prep as 40 (per
    source, shard s4 held out, `hv_prep_sp.py`): 1,597,965 training rows (leaves 1,597,762), 270k selection, 278k
    test; export with the rel100 TuneSGD (linear, reconstruction 0.5 cp). `C:\Learn\Tune\roots` (`ugdata`,
    `prep`, `exp-*`, `r-on-r` .. `lw-on-r`; regenerable). Fits with an offset and k per source and the groups of
    63. Roots are always Barbarossa to move: the offset per source takes its score level (so10 at 10+0.1 against
    20+0.2: c -86, 32% score), k 150 against 93 on the leaves; the static eval correlates 0.77 with the root score
    (sd of the difference 199 cp). Prediction (TUNING.md, before the fit): the root loss well above the leaf loss,
    the root refit -1 .. -3% on root test, mostly by the en prise and threat weights, its weights +0.3 .. +1%
    worse on the leaf test than the leaf refit.
    Root test: compiled 0.097401, root refit 0.096147 (-1.29%; self-play -1.58%, 0.8.0 +0.47%, strong -0.58%,
    others -1.36%), the leaf refit's weights (scale and offsets refitted on the roots) 0.097370 (-0.03%). Leaf
    test: compiled 0.078655, leaf refit 0.078590 (-0.08%), the root refit's weights (scale refitted, k 128)
    0.081368 (+3.45%; self-play +5.1%, strong +1.6%). The cross tests use the configs of hv_fit (weights rounded
    to integers). Root weights against the leaf refit's (mid / end, compiled first): king threat -170 / 268 ->
    +306 / 122 (leaves -332 / 264), rook on the king's rank -91 / 154 -> -735 / 310, rook connected 13 / 143 ->
    65 / 317, knight mobility 76 / 30 -> -9 / 121, bishop pair 227 / 472 -> -54 / 789, weak squares A 91 -> -20,
    advanced pawns 5 -177 -> -5, en prise mid -40 -> +5, end -15 -> -88, hanging end -59 -> -1, pawn blocked by own
    piece mid -20 -> -207.
    Prediction right for the root gain (-1.29%), wrong for its source (the en prise and threat weights move little;
    nearly all weights move, many far) and for the size of the transfer (+3.45%, not +0.3 .. +1%). Reading: at a
    root a tactic is often pending (a piece hangs, a recapture is due); the result follows the tactic, and the
    linear weights take it up through whatever correlates with it (a rook on the enemy king's rank, a king near
    enemy pieces, knights out of play). These weights are wrong for quiet positions, where the engine uses the
    eval (QS leaves): the leaf fit stays the right one for the weights, and the leaf weights lose nothing on the
    roots (-0.03%). The root gain is the tactics the search already resolves. As 57 said: roots as training data
    for the weights promise nothing; their use is in the margins of the pruning (57: RFP by phase, now S78).
65. A pruning eval (user's question after 64: two evals, one for the interior nodes and one for the leaves). At
    interior nodes the eval only feeds the pruning (reverse futility, futility, the null move condition), compared
    with beta, a search score: the target is the search value, not the game result. Data: the roots of 64; the HCE
    weights fitted with the root score as the target (`hv_fit.py -q 1`, kq 200, one c and k, PST fixed;
    `C:\Learn\Tune\roots\q1-roots`): loss -7.9% on root test against compiled (sigmoid of the score, k 257).
    The spread (`roots\spread.py`, `spread.txt`): per weight set a calibration score ~ a * eval + b on the training
    roots (scores clipped +-1000), residual r = root score - calibrated eval on the root test (278k). Prediction
    (TUNING.md, before the fit): the sd drops from about 199 cp to 180 .. 190; below 170 a pruning eval is worth a
    branch.
    sd / MAD / P(r < -100) / P(r < -200), all roots: compiled 184.2 / 41.5 / 14.0% / 6.0% (percentiles 1, 5, 95,
    99: -502, -227, 313, 716), leaf refit of 40 184.6 / 42.0 / 14.0% / 5.9%, root score fit 173.5 / 44.0 / 13.9% /
    5.5% (-474, -215, 272, 684). In the pruning zone (|root score| <= 300, 232k): compiled 130.5 / 31.9 / 7.9% /
    1.2% (-213, -122, 198, 557), root score fit 122.7 / 34.9 / 8.5% / 1.4% (-220, -126, 172, 522). sd by phase
    (>= 192, 128-191, 64-127, < 64): compiled 121, 225, 202, 181; root score fit 108, 216, 193, 168. Its weights
    move as those of 64 (king threat mid +521, rook on the king's rank -851, knight mobility mid -32, bishop pair
    mid -262 / end +758).
    Prediction a little too cautious (sd 174, below the range) but under the bar of 170. Reading: the spread falls
    by 6%, but in the upper tail (the eval too low: captures and threats it does not see, p95 313 -> 272); the lower
    tail, where a reverse futility cut is wrong (the eval too high), does not shrink, in the pruning zone it grows
    (P(r < -100) 7.9 -> 8.5%) and the MAD grows. A pruning eval with these weights would cut no safer; what the
    pruning needs is the error by phase (the full material roots have the smallest spread, 121 cp, the
    transition to the middle game the largest, 225), as 57 found and S78 tests. No branch. Caveat: roots are
    positions of play; interior nodes include positions after bad moves.
66. kq of the score target (user after 65: the 200 in sigmoid(score / 200) acts like k and should be tuned). It
    is the default of `hv_fit.py --kq`, never fitted. kq cannot be chosen by the loss (it changes the target; the
    loss falls as kq grows), so two ways: calibrate it, and scan it with a yardstick independent of kq, the spread of
    65. Calibration (`C:\Learn\Tune\roots\kq_calib.py`, `kq_calib.txt`): sigmoid(root score / kq) against result
    / 2 on the 1.6M training roots: kq 105.1 (mse 0.07948; at 200 0.08541, +7%), with an offset per source 108, by
    phase (>= 192, 128-191, 64-127, < 64) 95, 94, 103, 124. The search score is about twice as steep as the
    200 assumed. Scan (`kq_scan.sh`, `q1-k<kq>`, `xk<kq>-*`, `spread-kq.txt`): the score fit of 65 at kq 60, 105,
    400 (200 is 65), PST fixed, exported linear. Prediction (TUNING.md, before the fits): kq 105 in the pruning zone
    sd 120 .. 124, P(r < -100) 7.5 .. 8.2%, kq 400 the opposite; none reaches the bar (pruning zone sd <= 115 and
    P(r < -100) <= 6.7%).
    Test loss against compiled (each in its own target, not comparable across kq): kq 60 -3.89%, 105 -5.13%, 200
    -7.88%, 400 -10.81%. Spread, all roots sd / MAD / P(r < -100) / P(r < -200): compiled 184.2 / 41.5 / 14.0% /
    6.0%, kq 60 179.2 / 40.1 / 13.4% / 5.6%, 105 176.4 / 41.4 / 13.6% / 5.6%, 200 173.5 / 44.0 / 13.9% / 5.5%, 400
    170.0 / 47.5 / 14.6% / 5.7%. Pruning zone (232k): compiled 130.5 / 31.9 / 7.9% / 1.2%, kq 60 126.9 / 30.9 /
    7.5% / 1.2%, 105 124.7 / 32.2 / 7.9% / 1.2%, 200 122.7 / 34.9 / 8.5% / 1.4%, 400 119.8 / 38.3 / 9.5% / 1.6%.
    Weights (mid king threat / mid rook on the king's rank / mid bishop pair; compiled -170 / -91 / 227): kq 60 25 /
    -353 / 115, 105 386 / -578 / -75, 200 521 / -851 / -262, 400 573 / -1017 / -339.
    Prediction right (kq 105: sd 124.7, just above the range, P 7.9% inside; 400 the opposite; no form at the bar).
    Reading: kq moves the fit along one line. A large kq makes the target nearly linear in the score, so the fit
    approaches least squares on the score, which is what the sd measures: the sd falls, but by chasing the big
    tactical scores (extreme weights) and at the cost of the typical position (MAD) and of the tail where the eval
    is too high. A small kq stays near the compiled weights and improves the tail a little (kq 60: -5%), far less
    than the bar of -15%. The calibrated kq (105) is neutral on the tail. At no kq do the weights give a safer
    pruning eval; 65 holds, the lever stays the margins by phase (S78). Side fact: kq for the score target in later
    fits is 105, not 200 (`--kq 105`).
    Follow-up: the margins themselves as quantiles of the eval error by depth, design
    `Search/RFP-MARGIN-MODEL.md` (register: "RFP margins from a model of the eval error by depth").
67. The blind-spot weights in play (the test 59 waited for; the user's choice: a gauntlet against stronger engines,
    where the gain is meant). `r100b` data build compiled and the same build with `hvar\cand\bsw-bs5-w.cfg` (59 x5,
    weights only: mobility, king threat, king safety up; benchmark loss +0.10%, blind loss -19%) against MagicTree,
    GreKo 2026, Pluto, Cadence, 10+0.1, hash 16, MEMO, two runs (`bsw-g1`, `bsw-g2`, 4500 games each, openings
    10626-11125 of `open-moves-uniq-fm1`, both versions the same openings), data with `-d` for both versions.
    Prediction (register, before the runs): bs5 - compiled +5 +- 14.
    Result (`pgn_versions.ps1`, 9000 games): against the opponents compiled 4000 games 32.4% (-128.1 +- 9.4), bs5
    30.8% (-140.5 +- 9.6); per opponent (bs5 - compiled) Cadence -20, GreKo -21, MagicTree -26, Pluto +19;
    bs5 - compiled -12.5 +- 12.8 on 4000 paired games (unpaired -12.5 +- 13.4); head-to-head 1000 games, bs5 47.6%
    (-16.7 +- 16.6). Both readings point the same way: together about -14 +- 10.
    Prediction wrong (the sign; the result lies outside the interval of the prediction, -9 .. +19).
    Reading: a lower loss on the blind set does not buy Elo; the weights it moves (mobility, king threat and king
    safety up) cost in play, also against the engines the blind spots were meant for. The blind set is selected on
    positions where Stockfish 16 wins and Barbarossa sees equal: what is wrong there is the depth, not the
    weights, or it is specific to how Stockfish wins (63 showed the same: the blind gains of 60 and 62 vanish on
    the games of the strong opponents). The blind-spot terms (shelter with the queen on, 60; wing mobility, 62)
    stay closed; `bsw-fit1` (the benchmark-only refit) is not played: its gain on the strong opponents (-0.48% test
    in 63) is below the bar. The data of both versions is joined (sources `uw1`, `uw2` compiled, `uv1`, `uv2` bs5,
    per opponent; DATA.md).

68. Drop sweep of the HCE weights (2026-12-05; user's idea: some terms may hold the eval in a local optimum, space
    the most obscure). On the benchmark of 40 (`r100fit`, offset and k per source), `hv_fit.py --drop <term>`
    (the compiled contribution of the term out of the eval) for each of the 40 weights, the others refitted with the
    PST fixed (`hce-tuned`), against the refit without a drop (selection 0.078120, test 0.078590; the compiled eval
    is +0.28% / +0.08% above it). Then the PST refit (`hce-tuned+pst`, tau 10 .. 80) for space, for a group of
    the 13 cheapest drops together, and without a drop.
    Prediction (`TUNING.md`, before the fits): no drop below the noise (-0.03%); most drops below +0.05%, `ewSpace`
    about +0.02%; the largest costs from king threat, king safety, mobility, passed pawns.
    Result, single drops after the refit (selection / test): `ewPassPawnLev` +5.0 / +4.6% (the advanced pawn
    terms take over part), `ewKingPlacePwns` +0.99 / +0.93%, `ewMobilityRook` +0.96 / +0.80%, `ewKingSafe` +1.05 /
    +0.78%, `ewMobilityKnight` +0.71 / +0.72%, `ewCenterBAtts` +0.36 / +0.67%, `ewWepAttacked` +0.46 / +0.59%,
    `ewKingOpen` +0.32 / +0.49%, `ewIsolPassed` +0.39 / +0.40%, `ewBishopPair` +0.61 / +0.30%, 13 more between
    +0.1 and +0.3% test, `ewSpace` +0.42 / +0.18%. Below +0.07 / +0.05%: `ewKingPlaceCent`, `ewRookKingRank`,
    `ewPawnBlockO`, `ewRookConn`, `ewWeakSq`, `ewKingThreat` (+0.00 / +0.02%: the en-prise and hanging terms
    take it over), `ewEnpAttacked`, `ewRookKingFile`, `ewCenterRAtts`, `ewAdvAtts`, `ewBackPOpen`, `ewPawnBlockP`,
    `ewAdvPawn6`. Best single drops `ewAdvPawn6` +0.04 / -0.05%, `ewBishopPawns` +0.24 / -0.01%: no drop gains on
    both halves. With the PST refitted (against the PST refit without a drop, selection 0.078181, test 0.078741;
    the PST overfits as in 40, +0.11% test over the compiled eval): `ewSpace` +0.10 / +0.02% (the PST takes over
    about three quarters, pawn advancement), the group of 13 +0.35 / +0.18% (weights only +0.41 / +0.20%: the
    small costs add up, the PST takes over little).
    Prediction: no gain right; the costs wrong, larger than predicted (27 of 40 above +0.05%; space +0.18% test,
    king threat only +0.02%).
    Reading: no term holds the weights in a worse optimum on this data; every term carries something, the cheap
    ones together +0.2% test (a speed candidate only if they cost more than a few percent of the eval time, not
    measured). Space is real but partly a pawn placement the PST can take. The user's idea in its strong form,
    the on-policy fixed point (the data comes from games played with the term), is not tested by a refit on the
    same data: that needs self-play data without the term, then a refit and a match. Work files
    `C:\Learn\Tune\r100fit\drop` (`drop_sum.py`, `drop_sum.txt`, one folder and log per drop, `pst-*`;
    regenerable, about 30 min for the sweep and 1 h for the PST fits on mini).

69. New eval feature candidates, ranked by a score test (2026-12-10; the user's ideas: safe checks, forks, king
    proximity to weak pawns in K+P endings, zero mobility (the old `zemo` try); a GM's ideas for Stockfish's HCE:
    unopposed and candidate pawns, passer distance, a pawn behind a passer, pins, defended pieces, double attacked
    squares, open directions). Done in a feature session on BarbarossaTuning branch `evscan` (75b37db, local): new
    `hv_feat.py` sets `pstr` (9 features), `zmob` (14), `chks` (11), `kpe` (3), `pind` (5), `fork` (6), all with
    `comb` (49) and `imb` (43) in one export (`evscan`, 63 features); `--check` against the engine columns (passed
    set, mobility area, weak pawns): 0 differences in 44,000 rows; unit tests on hand-checked FENs. New
    `hv_score.py`: the score test (`Eval/TUNING-REVIEW.md` 6), expected gain -g'S^-1 g / 2 with the Schur complement
    on train, and the Newton step applied on the held-out halves; it reproduces the real fits within 0.003% (pstr,
    chks, zmob) and the earlier `comb` (-0.143% against 49's -0.144%) and `imb` (-0.223% against -0.23%); 75 s for 63
    features. Benchmark of 40 (`r100fit`), PST fixed, offset and k per source.
    Expectation (integration session, before the run; not a written prediction): small gains, the pawn structure,
    low mobility and safe checks the best chances, pins and defence little (52).
    Result, against the plain weight refit (selection / test): pstr +0.013 / -0.008%, chks -0.049 / -0.029%, zmob
    -0.013 / -0.065%; pind, fork expected below 0.05% (score test sel / test -0.048 / -0.023%, -0.025 / -0.039%);
    `comb` + `imb` -0.134 / -0.312% +- 0.197; pstr + chks + zmob + comb + imb -0.189 / -0.415% +- 0.215 (95% by game
    blocks; the new sets add -0.055 / -0.103% +- 0.087 on top of comb + imb); all 63 -0.264 / -0.477% +- 0.217.
    Against the compiled eval the best combination is -0.47 / -0.50% +- 0.29. `kpe`: 0 of 1.6M training rows are
    K+P endings: the data path drops them before the export (`prep\*\data-train`); untestable here (the engine
    scores many of them by `pawnEndGame` / KPK anyway).
    Fitted weights (cp, mid / end) and the share of rows: candidate passer rank 4 +12 / +1 (12.6%), rank 5+ +19 /
    +14 (6.1%); pawn behind its own passer 0 / -25 (1.1%); knight with 0 safe squares +5 / -71 (0.12%), rook with 0
    -2 / -50 (0.11%), knight with 1 -23 / -12 (1.0%); quiet rook check squares +14 / -4 (35%), safe checks a few cp;
    pawn push fork 0.24% of the rows, knight fork 1.4%: too rare at the leaves.
    Reading: no new set passes the bar (-0.8 .. -1% test); the combination with the earlier below-bar sets is half
    of it, by 48 about 2-4 Elo at most, not worth an implementation now. It agrees with the headroom of 53 (about
    -0.25% left for additive terms). The trapped piece and the doubled passer are real but rare. The score test is
    now the first screen for any new term: one pass, before any fit. Open: K+P endings need a data run that keeps
    them. Report `EVSCAN-REPORT.md` in BarbarossaTuning (main); files in `C:\Learn\Tune\r100fit` (`exp-evscan-*`,
    `score-evscan`, `fit-ev-*`; regenerable, export 4 min with 4 workers).
70. Twelve features of 69 in the engine (2026-12-10; the user: features known from other engines or human judgement
    are judged in play and by an on-policy round, not by the loss alone). Branch `evcomb` (local, 86e883b from rel100
    5039e61, feature session): pieces with 0 / 1 safe squares (knight 0 and 1, bishop 0, rook 0 and 1), candidate
    passers on rank 4 and 5+, pawn behind its own passer, piece count, knights x pawns, queen against rook, the
    exchange, as HCE weights compiled at 0 (engine identical: eval column, perf nodes 9859234). Fit of all HCE weights
    with the 12 on the benchmark of 40, PST fixed (BarbarossaTuning `evcomb` f38b501): test / selection -0.30% +- 0.21 /
    -0.39% against the compiled eval. Checks: new columns = Python (0 differences), symmetry, perft; the build is 6.0%
    slower at equal nodes (not in a fixed-node match).
    Match: SelfPlay `evcomb` at 10k nodes, `evcomb-cand.cfg` (fitted HCE + the 12) against `evcomb-off.cfg`
    (compiled), 12800 games, openings 0-6399, 4 shards, MEMO slot 1, 2026-12-10, with data of both players:
    **-6.0 +- 5.0** (49.1%, W/D/L 4390 / 3798 / 4612; shards -6.6, -3.9, -12.2, -1.4).
    Prediction (register, before the run): +3 +- 5; wrong, the result lies below its interval.
    Reading: the candidate's loss gain (-0.30%, the size of the noise floor of 55) turns into a loss in play, as the
    scale table (56: -0.87%, -15.6) and the blind-spot weights (67: benchmark +0.10%, -12.5) did; together with 34
    (`r2-both` -0.39%, +6.8) the Texel test loss does not rank candidates of this size, not even by sign. The
    match does not separate the features from the refit of the 40 weights that came with them. In timed play the
    6% speed cost would come on top. By the rule of the register (below -3) closed, no on-policy round; `evcomb`
    stays local. Results `C:\Learn\Data\results\memo\evcomb-10k`.
71. Off-policy positions with own search labels (2026-12-10; the user's question how off-policy learning of RL applies
    here; design and prerequisites in the register block of the same name). 298,609 chilo positions (`chilo-g4`,
    every 660th row, 24 game-disjoint shards, deduplicated, benchmark positions dropped; tools on BarbarossaTuning
    branch `offpol` 71e2175, 2ac92b5, merged into main), labelled by `r100c` at depth 7 (21k nodes per position, 5518 s with 4
    workers on mini, 54 positions/s), exported with `TuneSGD-rel100 -X` (all rows linear). Fits on the benchmark of
    40, PST fixed, judged on the benchmark halves with game results only (`--val-q 0`): F0 the plain weight refit;
    F1 the off-policy rows alone (`-q 0.5 --kq 105`, one offset and k: a validation source must have its own offset
    from the training); F2 benchmark + off-policy rows (`--q-src '^c300=0.5'`, offset and k per source).
    Prediction (register, before the fits): F1 +0.2 .. +0.5% worse than compiled, F2 0 +- 0.1% against F0.
    Result (test, against the compiled eval): F0 -0.083% (as 40); F2 -0.069%, against F0 +0.014% +- 0.029% (95% by
    game blocks); F1 +0.78% against the compiled eval at the same k (k 135 of the off-policy target; the compiled
    eval at that k is already +1.6% against its benchmark k 92.5). The off-policy source gets k 135 and offset 9.6
    in F2 (the benchmark sources 90 .. 165, offsets -2 .. 3). By phase (test, against compiled; F0 / F2; 95% about
    +-0.2 .. +-0.4%): 0-49 -0.06 / +0.06%, 50-99 -0.21 / -0.19%, 100-149 +0.09 / +0.07%, 150-199 -0.17 / -0.11%,
    200+ (late end games) -0.07 / -0.13%: no phase gains beyond noise, the end games not either.
    Reading: F2 as predicted, F1 worse than predicted. Search labels on positions the engine does not reach teach
    weights that fit those positions (and the search's view of them) and not the engine's own games; added to the
    benchmark they are absorbed by their own offset and k and change nothing. No 10k match (the bar for it was -0.2%
    against F0). The coverage argument (K+P endings, late end games) shows no effect at 300k rows; more rows or
    deeper labels would cost hours of MEMO for a gain the phase split does not hint at. Files in
    `C:\Learn\Tune\offpol-data` (`c300-r100c-d7`, `exp-c300-train`, `fit-F0`, `fit-F1`, `fit-F2`; the labels are not
    regenerable exactly: the UCI search is not deterministic).
72. Move-choice yardstick (MCY) against the played candidates (2026-12-10; the user's choice after the method review of
    the same day; design, prediction and rule in the register block "Move-choice yardstick", written before the run).
    Roots from the `bsw` games (67, the compiled `r100b` side, 4000 games): T3 38,747 with the opponents' moves
    (MagicTree, GreKo, Pluto, Cadence), T1 56,767 with `r100b`'s own; 2.88M moves, 2.85M leaves (SelfPlay
    `--move-leaves`, branch `mcy` 587c90f, depth 1; 4 processes, 5 min on mini; 0.9% of the moves without a leaf,
    mostly into a mate). 33 candidate evals exported with their own builds (`TuneSGD -X -c`, about 30 s each); loss =
    cross entropy of the teacher's move under softmax(value / T), T fitted per candidate (44 .. 62 cp); Texel on the
    joined leaves of the same games (227k; offset and scale per opponent run, cross-fitted halves by games). Tools on
    BarbarossaTuning branch `mcy` 6e07455 (`mcy_roots.py`, `mcy_leaves.py`, `mcy_texel.py`, `mcy_eval.py`); work files
    `C:\Learn\Tune\mcy-data` (`pairs.csv`, `report-1.txt`). Agreement of the compiled eval with the teacher: T1 37.1%,
    T3 30.2%. The paired changes are precise (95% by games about +-0.05 .. 0.15%): the misses below are systematic.

    | yardstick | 10k Spearman / Pearson (17 pairs) | signs right on the clear pairs (20, all regimes) | Spearman pooled (34) |
    |---|---|---|---|
    | MCY T3 | -0.57 / -0.68 | 15 | -0.58 |
    | MCY T1 | -0.64 / -0.78 | 16 | -0.67 |
    | Texel, same games | -0.54 / -0.20 | 14 | -0.30 |

    Pairs (T3 / Texel, change of the loss; Elo in play): sctab table +0.93 / -0.21% (-15.6: MCY right, Texel wrong),
    its 4 parts +0.12 .. +0.48 / -0.02 .. -0.06% (all lost: MCY right), bs5 +0.86 / -1.03% (-12.5: MCY right), w5 - r4
    -0.31 / -0.88% (both right), det2, det4 +0.06, +0.10 / +0.25, +0.51% (both right), evcomb -0.32 / -0.99% (-6.0:
    both wrong), the new scaling against the old (clin, K20, K40, r4) +0.17 .. +0.32 / -0.81 .. -1.77% (clin and r4
    +10.6 at 10k: MCY wrong, Texel right; timed clin +3.7), sp-both against the old eval -0.52 / -0.18% (+75 at 10k:
    both right, Texel within noise). Misses of T3 on clear pairs: pst40-pos and sp-tuned (1000 nodes, search of
    `nopr`), clin, r4, evcomb.
    What it sees that Texel does not: the teacher moves that capture or promote (17.6%): sctab +2.9%, bs5 +4.1% on T3.
    Scales by material class and weights that misjudge trades show there (the trade steps of 56).
    Prediction: agreement T1 35 .. 40%, T3 30 .. 35%: right; Spearman of T3 at 10k about -0.5: right (-0.57); Texel
    about -0.3: wrong (-0.54, it ranks better on these games than expected, but its Pearson is low); the named pairs
    (sctab 0.6, bs5 0.6, w5 - r4 0.65) 3 of 3 right; rule met 0.3: not met.
    Rule: (a) 80% of the signs: 75%, missed by one pair (some clear pairs lie near their error, so noise in the Elo
    alone costs a perfect yardstick a pair or two); (b) T3 more negative than Texel at 10k: -0.57 against -0.54, met
    within noise; (c) 3 of 3. So MCY does not replace the Texel loss as the screen; it is a second look next to it.
    Post hoc (not registered; to check on the next candidates): the joint screen "Texel better and T3 not worse"
    passes at 10k w5, w15, esimp, sp-both (all won) and evcomb (lost), and rejects sctab with its parts, bs5, det2,
    det4, cpow (all lost or 0), but also clin and r4 (won). Each teacher has a bias: T1 toward `r100b`'s eval, T3
    perhaps toward the opponents' (evcomb's features come from other engines; T3 likes them at 40+ non pawn material,
    -0.64%, T1 does not, +0.12%).
    Reading: by rank the move choice is about as good as the Texel loss, by size clearly better (Pearson), and it
    catches the two failures of the last weeks that Texel rewarded (the scale table, the blind-spot weights); it
    misses evcomb as Texel did and dislikes the new scaling, which played well. Neither yardstick separates candidates
    of a few Elo alone; together they would have saved the `sctab` and `bsw` matches. Open: a teacher without either
    bias (T2: a deep own search on the opponents' positions), the MCY gradient in the fit.
73. HCE weights fitted on Texel + move choice (`mcyfit`, 2026-12-10/11; the user's choice after 72; design, expectation,
    candidate rule and prediction in the register block "Move-choice yardstick", each written before its step).
    Teacher: `r100b`'s own move in the benchmark games of 40 (self-play with time odds and the gauntlets at 10+0.1 and
    20+0.2, about depth 10): 153,325 roots (every 12th search, 37,733 games), 4.46M moves, 4.42M leaves (SelfPlay
    `--move-leaves` of `mcy` 587c90f). Objective Ltex / Ltex0 + lam Lmcy / Lmcy0: Ltex the plain refit of 40 (offset
    and k per source), Lmcy the cross entropy of the teacher's move under softmax(leaf eval / T), T free; all 80 HCE
    weights, PST fixed; the eval is linear in the weights, so the fit needs one feature export of the leaves
    (BarbarossaTuning `mcy` 2ebacb2, `mcy_fit.py`; `C:\Learn\Tune\mcy-data\fit1`; gradient checked numerically).
    Held out (change of the loss in % of the compiled eval's; bsw = the games of 72, not in the fit):

    | lam | benchmark Texel test | bsw Texel | bsw T1 | bsw T3 | training move choice |
    |---|---|---|---|---|---|
    | 0 (= F0) | -0.08 | -0.78 | +0.09 | -0.17 | +0.18 |
    | 0.3 | -0.05 | -0.70 | -0.36 | -0.54 | -0.35 |
    | 1 | +0.22 | -0.73 | -0.68 | -0.82 | -0.90 |
    | 10 | +1.94 | +0.20 | -1.35 | -1.33 | -1.57 |

    The agreement with the teachers hardly moves (T1 36.8 .. 37.1%, T3 30.2 .. 30.6%); the gain is largest on the
    teacher moves that capture (lam 0.3: T1 -1.0%, T3 -1.3%). Candidate by the rule: lam 0.3 (`mcyfit-l03.cfg`);
    against compiled ewKingThreat mid -170 -> -236, ewRookConn mid 13 -> 47, mobility mid N +10, R +12, Q +16,
    ewMobilityQueen end 40 -> 14, ewIsolPawns mid -59 -> -91, ewBishopPair mid 227 -> 307, ewAdvPawn6 mid -414 -> -314,
    ewPawnBlockP end -151 -> -239. The config through the engine's export gives the fit's numbers.
    Learning curve (the fit on 1/4, 1/2 and all roots, disjoint subsets by game): the held-out numbers are equal
    within the subsets' noise; the weight noise of the full fit is about 2 units RMS (disjoint halves 3.8, quarters
    6.4; the move-choice part of the change 15.9, its correlation between halves 0.98). The roots are not the limit.
    Match: SelfPlay `mcy` at 10k nodes, `mcyfit-l03.cfg` against `mcyfit-off.cfg` (compiled), 12800 games, openings
    0-6399, 4 shards, MEMO slot 1, 2026-12-10/11, with data: **-4.8 +- 5.1** (49.3%, W/D/L 4433 / 3759 / 4608;
    shards -2.4, -16.8, -2.7, +2.9).
    Prediction (register, before the run): +4 +- 6; wrong (the result lies at its lower edge, the sign is wrong).
    Reading: the candidate passed the joint screen of 72 by construction: its yardsticks were the fit's own losses on
    other games. A held-out game set guards against noise, not against the loss being the wrong target; so a
    yardstick says nothing about a candidate fitted to it (the fourth loss gain that turned into a loss, after 56, 67
    and 70). The match does not separate the two parts of the change: the plain refit F0 (lam 0; never played, 40
    "fixed point, no candidate") and the move-choice shift (lam 0.3 minus lam 0, RMS 15.9 of 25.7 units). Common to
    the last two losses (`evcomb` -6.0, `mcyfit` -4.8): the refit of all 40 weights on the benchmark. By the rule of
    the register (below 0) the fit with the own teacher on these roots is closed; more roots would not help. Open
    (register): Stockfish's move as the teacher; a match that separates F0 from the move-choice shift. Results
    `C:\Learn\Data\results\memo\mcyfit-l03-10k` (with both configs).

74. Where the eval misses what the teachers see (2026-12-11; the user's questions while `mcysf-s1-10k` plays: are the
    roots enough, and can the move choice show which eval classes lack terms and re-test the terms rejected by 69).
    Roots: 153,325 training roots from 37,733 games (4.1 per game), the quiet ones 37,626 from 18,964 games (2.0 per
    game); fits on disjoint halves by game: quiet Stockfish shift mid / end RMS 12.3 / 15.6 against a noise of the
    full fit of about 3.5 (halves correlate 0.84 / 0.90); enough for the 80 weights, also for terms that occur often,
    not for rare ones (K+P features below: 0.4% of the leaves).
    a) Move classes (BarbarossaTuning `mcy`, `mcy_classes.py`): every legal move of a training root gets 34 classes
    from the root (piece, capture, check, castling, forward / backward / sideways, toward or away from the enemy king,
    centralizing, development, rook to an open or half-open file or the 7th, passed or shelter or storm pawn push,
    king toward the centre or the pawns in the end game, evasion of a threatened piece, new threat, into attack). A
    conditional logit fits one bonus per class next to the eval's leaf values (T fixed), per teacher, phase (npm 40)
    and root set; the bonus is in cp at the leaf, how much the eval undervalues the class. The class bonuses gain
    3.0 .. 6.3% of the training move-choice loss, the positional classes alone (no captures, checks, threats, evasions)
    1.5 .. 2.9%; all 80 weights gain 0.7% at lam 1 and 1.4% at lam 10 (where the Texel loss breaks). Bonus in cp, all
    roots (own mg / own eg / Stockfish mg / Stockfish eg; z mostly 5 .. 40, checks up to 80):

    | class | own mg | own eg | sf mg | sf eg | in the eval |
    |---|---|---|---|---|---|
    | rook to an open / half-open file | +42 / +40 | +10 / +24 | +61 / +44 | +13 / +28 | ewRookHOpen only |
    | castling | +40 | +58 | +46 | +60 | no term (castling rights) |
    | king move in the middle game (not castling) | -25 | | -34 | | none |
    | shelter pawn push | -23 | -25 | -22 | -16 | weak |
    | development (N, B off the back rank) | +23 | | +24 | | PST only |
    | king toward the centre / the pawns, end game | | +20 / +19 | | +22 / +30 | PST; king near passers |
    | pawn moves | +21 | +19 | +24 | +27 | PST, ewAdvPawn5/6 |
    | centralizing / decentralizing | +6 / -7 | +8 / -10 | +8 / -6 | +8 / -7 | PST only |
    | check | +11 | +58 | +21 | +67 | search (repetition, extensions) |
    | new threat / evasion | +14 / +32 | +18 / +28 | +23 / +41 | +26 / +28 | partly ewEnp*, partly search |

    The two teachers agree on the direction in nearly every class; Stockfish asks for more (end game king toward the
    pawns +30, quiet roots +49 against own +28; pawn moves on quiet end game roots +55 against +18). The missing classes
    are castling rights and king safety in the middle game (no term), king activity in the end game (toward all pawns,
    not only passers), rook activity (Texel holds ewRookHOpen back), and the PST classes (development, centralization,
    pawn advance), which every fit since 40 kept fixed.
    b) The 63 candidate features of 69 (`hv_feat.py --set evscan`) on the 7.5M leaves (`mcy_leaves.py features
    --feat-set evscan`, 11 min) and the benchmark export of 69, free from 0 in the fit of 73 with Stockfish's move as
    the teacher (`mcy_fit.py --feat feat-evscan`, `C:\Learn\Tune\mcy-data\evs`). Held out, % of the compiled eval's
    loss (Texel test of the benchmark, bsw Texel, bsw move choice by teacher):

    | fit | Texel test | bsw Texel | bsw sf | bsw t1 | bsw t3 |
    |---|---|---|---|---|---|
    | lam 0, weights only (F0) | -0.08 | -0.78 | -0.10 | +0.09 | -0.17 |
    | lam 0, + 63 candidates | -0.56 | -1.49 | -0.69 | -0.38 | -0.91 |
    | lam 0.3, weights only | -0.03 | -0.82 | -0.35 | -0.19 | -0.46 |
    | lam 0.3, + 63 candidates | -0.42 | -1.57 | -1.58 | -1.41 | -1.89 |
    | lam 1, weights only | +0.22 | -0.83 | -0.64 | -0.51 | -0.79 |
    | lam 1, + 63 candidates | +0.17 | -1.38 | -2.51 | -2.38 | -2.83 |
    | lam 1 quiet roots, weights only | +0.06 | -0.97 | -0.42 | -0.33 | -0.59 |
    | lam 1 quiet roots, + 63 candidates | +0.12 | -1.57 | -2.12 | -2.00 | -2.37 |

    One set free at a time, lam 0.3, change against the weights-only fit (Texel test, bsw sf, t1, t3): `chks` +0.03,
    -0.55, -0.65, -0.61; `pstr` -0.01, -0.16, -0.14, -0.18; `pind` -0.01, -0.16, -0.14, -0.18; `fork` -0.02, -0.15,
    -0.16, -0.18; `zmob` -0.06, -0.11, -0.09, -0.14; `comb` -0.12, -0.04, -0.01, -0.06; `imb` -0.24, -0.01, 0, -0.02;
    `kpe` 0 (0.4% of the leaves). The sets add up (sum -1.18 on sf, all together -1.23). The two losses see
    different terms: the Texel loss the material terms (`imb`, `comb`: they hardly differ between the leaves of one
    root, so the move choice is blind to them), the move choice the safe checks (the mover's safe checks `scM`, the
    types with a safe check `scT`, the check squares of knight and rook), then pawn structure, pins and pawn push
    forks, each about a quarter of that. With lam the checks grow (spread of their eval contribution 4.5, 8.0, 14.3 cp
    at lam 0, 0.3, 1), the material terms shrink (comb 28, 21, 16 cp).
    Reading: the move choice confirms the user's suspicion: most of what the teachers see is not in the 40 terms;
    candidate terms gain about 4 times the move-choice loss of the whole weight refit, with the Texel test loss
    better too. Not yet a strength claim: `evcomb` (70; candidate passers, low mobility, piece count, imbalances, no
    checks) also looked better on the held-out games (bsw sf -0.23%, bsw Texel -0.99%) and lost -6.0 +- 5.0; whether
    held-out move-choice gains of a fit to Stockfish's moves turn into Elo shows `mcysf-s1-10k` (bsw t1 -0.64%, sf
    -0.57%), then `mcyq-s1-10k`. If they do, the first term to write in Haskell is the safe checks (`chks`, 11
    features; 44 and 69 had found no signal in the Texel loss), then castling rights and end game king activity
    from a), screened the same way first. Results `results/mcy/classes.txt` and `evscan-mcy.txt` of BarbarossaTuning
    `mcy` (copy in `C:\Learn\Data\results\fits\mcy`).
    c) The classes of a) as terms (the user's go, 2026-12-11; expectations written before the export,
    `C:\Learn\Tune\mcy-data\evs\expect-mcyb.txt`): `hv_feat.py` sets `cast` (castling rights K / Q, castled king
    without rights, king on files d-f of ranks 1-2 without rights), `kact` (king to the centre, to the nearest pawn,
    enemy pawn and enemy weak pawn, pawns within 2 squares), `ract` (rook on a file without pawns on top of
    ewRookHOpen, on the 7th, doubled on a file without own pawns, beyond the own half); unit tests with colour symmetry.
    Castling rights are in 4.5% of the leaves but 0.7% of the benchmark rows. One set free at a time, lam 0.3, change
    against the weights-only fit (Texel test, bsw Texel, sf, t1, t3; expected sf in brackets): `cast` -0.01, +0.03,
    -0.02, -0.01, -0.03 (-0.03 .. -0.10); `kact` -0.10, -0.21, -0.08, 0.00, -0.17 (-0.10 .. -0.25); `ract` -0.03,
    -0.04, -0.04, -0.03, -0.05 (-0.10 .. -0.30); all three -0.13, -0.11, -0.11, -0.03, -0.16. All at or below the
    lower edge of the expectations, a fifth of the safe checks. The class gaps of a) stay after every fit (the class
    fit again from the fitted weights, `mcy_classes.py logit --dw`; Stockfish, all roots, lam 0.3): castling mg
    +46 compiled, +51 weights only, +51 with the three sets, +53 with the 63 candidates; rook to an open file mg +61,
    +60, +56, +62; end game king toward the pawns +30, +30, +27, +29; checks eg +67, +65, +64, +58. The new weights
    hardly move with lam (Texel sets them at lam 0 already: crQ mid -157, castled mid -95, kStuck mid -139) and trade
    against old ones (kaNear / kaOpp end +64 / +88 against ewKingPawn end 139 -> 83: about the same proximity).
    Reading: the moves of these classes are few (castling and middle game king moves in 1 .. 2% of the roots), so
    their gaps weigh little in the move-choice loss, while the Texel loss sets the same weights on all rows; and a
    static term of the leaf does not express what the teacher sees in these moves (the king march that wins a pawn
    later, the rook that invades later). The gaps are move knowledge beyond the depth-1 leaf, a prior of the search
    (ordering, reductions) rather than of the eval; the safe checks stay the only candidate term with a clear
    move-choice signal, `kact` the only new set the Texel loss supports too. Results `results/mcy/mcyb.txt`.

75. Move choice with Stockfish's move as the teacher; the shift alone wins at 10k nodes (2026-12-10/11; the user's
    proposal after 73; design, expectations, rules and predictions in the register block "Move-choice yardstick",
    each written before its step). Teacher: Stockfish 18 at 100k nodes, one thread, fresh hash per root (median depth
    15), only its move (not its score: 16-19); leaves and fit as 73. Probe on 1198 roots: the move at 100k = the move
    at 1M nodes in 74%, = Barbarossa's own in 46%. Scored the 153k training and 95k bsw roots in 1.7 h on mini
    (BarbarossaTuning `mcy` 74a2f07, `mcy_sf_teacher.py`). Yardstick on bsw: Stockfish's move = the bsw teachers' in
    48.5%, the compiled eval agrees with it in 29.4%, 10k Spearman / Pearson -0.65 / -0.63 (T1 -0.64 / -0.78): not a
    better teacher for the yardstick. Fit (`C:\Learn\Tune\mcy-data\fit-sf`), lam 0.1 / 0.3 / 1 / 3: benchmark Texel
    test -0.07 / -0.03 / +0.22 / +1.00%, bsw sf -0.23 / -0.35 / -0.64 / -1.00, t1 -0.07 / -0.19 / -0.51 / -0.84, t3
    -0.32 / -0.46 / -0.79 / -1.24. Its move-choice shift (lam minus lam 0) points as the own teacher's (+0.96).
    Where the teachers disagree (81k roots, 52.8%), fits at lam 1: own RMS 28.9 (T 43), Stockfish 12.3 (T 81), a random
    teacher 0; disjoint halves 0.97 / 0.85, ceiling 0.95, observed 0.72: the weights see a different direction there,
    but Stockfish's choices are much less expressible in them. Roots with a quiet PV (37.6k, 26.5%; the user's idea):
    a different, smaller Stockfish shift (RMS 14, 0.68 with the all-roots shift) that keeps the Texel loss (`mcyq-s1`).
    Held out, the parts alone on the compiled weights (Texel sel / test, bsw Texel, sf, t1, t3): F0 (the plain refit of
    40) -0.19 / -0.05, -0.78, -0.10, +0.09, -0.17; the Stockfish shift at lam 1 +0.32 / +0.31, -0.03, -0.57, -0.63,
    -0.67. Match: SelfPlay `mcy` 587c90f, `mcysf-s1.cfg` (compiled + the Stockfish shift at lam 1; 67 of 80 weights
    changed, RMS 25; ewKingThreat mid -170 -> -24, ewAdvPawn6 mid -414 -> -318, ewKingThreat end 268 -> 199, ewRookConn
    mid 13 -> 52, ewRookHOpen mid 82 -> 119, ewRookKingRank end 154 -> 117, ewAdvPawn5 mid -177 -> -140) against
    `mcyfit-off.cfg` (compiled), 12800 games at 10k nodes, openings 0-6399, MEMO slot 1, 2026-12-11: **+8.2 +- 5.0**
    (51.2%, W/D/L 4637 / 3829 / 4334; shards +13.8, +7.6, +8.9, +2.6). Openings (the user's question): the 10k set
    (0-6399 of the opening file every 10k run uses) shares 5074 openings with the data games the fit learned from
    (1326-11125 of the same file in the same order); shard 1 (0-1599, 1326 of them never used for data) gave the
    highest +13.8, so no sign that the gain comes from openings the fit saw (80 weights over 153k roots, mostly far
    from the opening). The SPRT draws its openings at random from the whole file.
    Prediction (register, before the run): -2 +- 6; wrong (the result lies above its range).
    Reading: the first fitted weight change of 1.0.0 that wins (56, 67, 70, 73 lost), and the Texel loss had it wrong
    (benchmark test +0.31% worse, bsw Texel -0.03%), while the move choice of the two teachers it was not fitted to had
    it right (t1 -0.63%, t3 -0.67%). With 73: the own teacher's shift points the same way (0.96), so the loss of
    `mcyfit-l03` was most likely F0's, the plain Texel refit of the benchmark, which `evcomb` (70) also carried: the
    Texel refit loses, the move-choice correction wins. So the move choice of other teachers is the better judge of a
    weight change than the Texel loss, at least for this one; one result, to be confirmed by the SPRT and `mcyq-s1`.
    Next (register): the compiled branch `mcysf` (= `r100c` + these weights) in an SPRT at 10+0.1 [0, 5] against
    `r100c`; `mcyq-s1-10k` (the quiet shift) at 10k nodes; the safe checks as a term fitted with the move choice (74).
    Results `C:\Learn\Data\results\memo\mcysf-s1-10k` (with both configs).
    b) The quiet Stockfish shift alone (2026-12-11): `mcyq-s1.cfg` = the compiled weights + the Stockfish shift at lam 1
    fitted on the roots with a quiet PV only (65 of 80 weights changed, RMS 14; without the large ewKingThreat mid
    change: -170 -> -148), against `mcyfit-off.cfg`, SelfPlay `mcy` 587c90f, 12800 games at 10k nodes, openings 0-6399,
    MEMO slot 1: **-2.0 +- 5.0** (49.7%, W/D/L 4404 / 3918 / 4478; shards -2.5, +0.8, -3.4, -2.9). Prediction +1 +- 5:
    right (inside its range), the sign wrong. Held out it had bsw sf -0.31, t1 -0.40, t3 -0.37%, bsw Texel -0.14%,
    benchmark Texel +0.06% (the all-roots shift: -0.57, -0.63, -0.67, -0.03, +0.31). Reading: no gain at 10k nodes; the
    all-roots shift is the better direction (+8.2 against -2.0, a difference of 10 +- 7). What the quiet shift lacks
    is learned on the roots with a capture on the PV (ewKingThreat mid -170 -> -24, ewAdvPawn6 mid -414 -> -318): the
    gain of `mcysf-s1` is in the tactical roots, not in the quiet ones the user's idea isolated. The Texel loss on the
    held-out games (-0.14% here, -0.03% there) ranked the two wrong again; the cross-teacher move choice (t1, t3)
    ranked them right. Two candidates are two points, not a calibration.
    Then (the user's question: do we need a mix of quiet and non-quiet roots?) the shift fitted on the 104k roots with
    a capture on the PV alone (BarbarossaTuning `results/mcy/capture.txt`; the reading fixed before the numbers):
    correlation with the all-roots shift +0.986 (two halves by game +0.961 with each other), RMS 32 against 25; held
    out alone on the compiled weights sf -0.60, t1 -0.64, t3 -0.69% against -0.57, -0.63, -0.67 for all roots, inside
    the spread of the halves (0.02 / 0.03); Texel test +0.42 against +0.31. The all-roots shift is the root-weighted
    average of the two directions (0.68 capture + 0.32 quiet, residual 1.7 of 25). So the quiet roots neither help nor
    hurt the move choice; they shorten the step and cost less Texel loss. No selection of roots is needed: all roots.
    Results `C:\Learn\Data\results\memo\mcyq-s1-10k` (with both configs).
    c) SPRT of the compiled shift (2026-12-11): `mcysf` fast (local branch, 42d23c6 = `r100c`'s engine code + the
    `mcysf-s1` weights compiled in) against `r100c`, [0, 5] at 10+0.1, hash 16, openings from 102981 in random order,
    MEMO slot 2: **H1 after 2318 games** (5.2 h), +19.1 +- 10.4 (52.7%, W/D/L 698 / 1049 / 571, pentanomial 72, 246,
    422, 321, 98; LOS 99.99%); no time losses in the summary. Prediction (register, before the run): +6 +- 6, H1
    (about 60%): H1 right; the size above the range, but the size of an early H1 stop is the stop rule's (about 2.5 +
    38000 / games = 18.9 for [0, 5], the mirror of the H0 rule in the register's Methods), not a measurement; the 10k
    result (+8.2 +- 5.0) is the better estimate of the size. Reading: the move-choice shift holds in timed play; the
    first eval change of 1.0.0 that passes, an adoption candidate (eval changes are decided at 10+0.1; merge into
    rel100 on the user's request, then a new frozen base). Results `C:\Learn\Data\results\memo\mcysf-r100c-tc10`.
    Merged into rel100 on 2026-12-11 (the user's go; merge 956b8b5, identity b098421; perf nodes 9248557); the new
    frozen base waits for the safe checks' results (the user).
    d) The longer step (2026-12-12; the user's go for the larger step in the Stockfish direction): `mcysf3-s1.cfg` = the
    compiled weights + the Stockfish shift at lam 3 (lam 3 minus lam 0 of the fit above, rounded as `mcysf-s1`; 72 of 80
    weights changed, RMS 46 against 25 at lam 1, the two shifts correlate 0.985; ewKingThreat mid -170 -> +68, lam 1:
    -24; the term counts enemy pieces next to the own king that no pawn defends, `kingPlace`, not king safety: see the
    note under 59). Held out, each shift alone on the compiled weights (Texel test, bsw Texel, sf, t1, t3): lam 1 +0.31,
    -0.03, -0.57, -0.63, -0.67; lam 3 +0.99, +0.02, -0.92, -0.94, -1.09; lam 10 +3.56, +0.74, -1.19, -0.95, -1.39;
    beyond lam 1, lam 3 adds t1 -0.31, t3 -0.42 at a benchmark Texel test +0.69 (BarbarossaTuning
    `results/mcy/shift3.txt`). Its eval in the engine = the linear model within 1 cp on 22,658 of 22,775 bsw leaves (100
    sign changes, 17 small evals of drawn end games up to 28 cp). Match: SelfPlay `mcy` with `mcysf3-s1.cfg` against
    `mcysf-s1.cfg` (= rel100's compiled weights), 12800 games at 10k nodes, openings 16000-22399, MEMO slot 1,
    2026-12-12: **-2.5 +- 5.0** (49.6%, W/D/L 4398 / 3912 / 4490; shards -6.9, +4.9, +3.5, -11.4). Prediction (register,
    before the run): +2 +- 6; right (within the range, below its centre). Reading: by the rule (-3 .. +4) the longer
    step gains nothing, lam 1 stays. With the quiet shift (b: t1 -0.40, t3 -0.37, -2.0) it is the second candidate whose
    cross-teacher gain of about -0.3 .. -0.4% gave no Elo at 10k nodes, while the three of -0.6% and more won
    (`mcysf-s1` +8.2, `chks-s1` +11.6, `chksm-s1` +6.6); here the benchmark Texel loss rose by +0.7% on top. The move
    choice ranks large gains, not differences of a few tenths. Results `C:\Learn\Data\results\memo\mcysf3-s1-10k` (with
    both configs).
76. Safe checks as an eval term, fitted with the move choice on top of `mcysf-s1` (2026-12-11; the plan of 74 b after
    the gain of 75; design, prediction and rule in the register block "Move-choice yardstick", each before its step).
    Term: local branch `chks` (a996e6e, from rel100 6c97c2f; a feature session), `safeChecks` in `Eval/Core.hs` with 11
    weights `ewChkN .. ewSChkMover`: check squares and safe check squares (not attacked by the defender) per piece type
    N, B, R, Q, safe queen contact checks, the number of types with a safe check, all mover minus other (the features
    of `hv_feat.py` set `chks`), and the mover's own safe check squares (it can give them now). At weight 0 the engine
    is rel100 (perf nodes 9859234, perft, `TuneSGD -X` columns = Python on 52,983 rows, colour symmetric); speed -5%
    (deterministic perf build, 7 pairs). Fit (BarbarossaTuning `mcy` e7bf7d4, `mcy_fit.py --start mcysf-s1.cfg --free
    <the 11>`: Stockfish teacher, the 80 weights fixed at `mcysf-s1`; `C:\Learn\Tune\mcy-data\chks-sf`): held out
    beyond `mcysf-s1` at lam 0 / 0.3 / 1 / 3: bsw sf -0.12 / -0.47 / -0.73 / -0.86%, t1 -0.11 / -0.58 / -0.89 / -0.99,
    t3 -0.10 / -0.47 / -0.68 / -0.73, bsw Texel -0.15 / -0.14 / -0.05 / +0.07, benchmark Texel test -0.11 / -0.07 /
    +0.09 / +0.30. Candidate `chks-s1.cfg` = `mcysf-s1` + the 22 values at lam 1 (chosen before the fit; mid: safe queen
    contact checks +207, the mover's safe check squares +162, safe knight checks +122, types +117, safe bishop checks
    -94; end: the differences mostly negative, the mover's own +131); its eval in the `chks` build = the linear model
    within rounding on 22,695 of 22,775 rows (the rest: sign changes of the eval, where the scale by material
    switches). Match: SelfPlay `chks` with `chks-s1.cfg` against `mcysf-s1.cfg` (safe checks at 0), 12800 games at 10k
    nodes, openings 16000-22399 (none of them used by a data game of the fit), MEMO slot 1, 2026-12-11: **+11.6 +-
    5.0** (51.7%, W/D/L 4686 / 3857 / 4257; shards +17.4, +5.2, +16.7, +7.3).
    Prediction (register, before the run): +4 +- 6; wrong (the result lies above its range).
    Reading: the first new eval term of 1.0.0 that wins at 10k nodes (`evcomb` lost, 70), on top of the first weight
    change that did (75); the two were not played together against the compiled eval. The Texel loss called the term
    neutral to worse (bsw Texel -0.05%, benchmark test +0.09%), the move choice of the two teachers it was not fitted
    to called it better (t1 -0.89%, t3 -0.68%, more than the `mcysf-s1` shift's -0.63 / -0.67). With 75 and 75 b the
    cross-teacher move choice has ranked three Stockfish-taught candidates in the order of their Elo (`chks-s1` on
    top, `mcysf-s1`, `mcyq-s1`), the Texel loss none of them. Not in the number: the -5% speed of the term (node-limited
    games do not count it) and the deeper search of timed play, where a term that rewards checks may act differently.
    Next (the registered rule, above +3): the features without a clear weight dropped, the term made faster, its
    values compiled in on top of the `mcysf` weights, SPRT at 10+0.1 [0, 5] against `mcysf` if its SPRT passes.
    Results `C:\Learn\Data\results\memo\chks-s1-10k` (with both configs).
    Which features carry it (2026-12-11, the rule's step "the features without a clear weight are dropped";
    BarbarossaTuning `results/mcy/chks-reduce.txt`, fits as above at lam 1): two halves by game agree (every feature
    has a stable value in at least one phase), so by the rule's wording none is dropped. But the features are
    redundant: without any one of the ten differences the held-out move choice loses at most 0.03%, without the four
    plain check square counts 0.025. The mover's own safe check squares (`ewSChkMover`) carry the term: without them
    the gain beyond `mcysf-s1` falls to sf -0.32, t1 -0.34, t3 -0.35%; alone (mid 205, end 95) they keep 89 / 93 / 90%
    of it (sf -0.65, t1 -0.83, t3 -0.61), at a worse bsw Texel (+0.12% against -0.05). They need only the side to
    move's check squares and the defender's attack map, so a fast form of the term computes one side instead of two
    and drops the contact checks and the plain counts.
    b) The one-feature form at 10k nodes (2026-12-11/12): SelfPlay `chks` with `chksm-s1.cfg` (`mcysf-s1` +
    `ewSChkMover` mid 205, end 95, the other ten at 0) against `mcysf-s1.cfg`, 12800 games, openings 16000-22399 (those
    of `chks-s1-10k`), MEMO slot 1: **+6.6 +- 5.0** (51.0%, W/D/L 4556 / 3932 / 4312; shards +8.8, +4.6, +7.2, +6.0).
    Prediction (register, before the run): +9 +- 6; right.
    Reading: the one feature keeps about 57% of the full term's 10k gain (+11.6 on the same openings), against 89 .. 93%
    of its held-out move-choice gain; the difference (5.0 +- 7.1, the errors taken as independent) is not significant.
    By the rule (above +5) its fast build plays the SPRT against `mcysf` (`chksm-mcysf-tc10`, c); the six safe
    check differences (96 .. 99% of the move-choice gain) are the fallback. Results
    `C:\Learn\Data\results\memo\chksm-s1-10k` (with both configs).
    c) The SPRT at 10+0.1 (2026-12-11 .. 13, MEMO slot 2, `chksm-mcysf-tc10`): `chksm` fast (77cafca) against
    `mcysf`, [0, 5], hash 16, openings 112981-122980; interrupted at about 8200 games for a reboot and resumed,
    stopped by hand at 10000 games, undecided: **+2.0 +- 4.9** (50.3%, W/D/L 2728 / 4600 / 2672, pentanomial 319 /
    1236 / 1853 / 1254 / 338, LOS 78%, LLR -0.45).
    Prediction (register, before the run): +5 +- 6, H1 about 55%; the size right (inside its range), no decision.
    Stopped because its answer changed no decision any more: `chksm` came into rel100 with `mcj5c` (77 d, whose SPRT
    was played on top of `chksm`). Reading: the one feature's +6.6 at 10k nodes shrinks to about +2 at 10+0.1 (upper
    95% bound +6.8), at -0.7% speed; not worse than without it (LOS 78%), it stays. Results
    `C:\Learn\Data\results\memo\chksm-mcysf-tc10`.
77. Move-choice screen of the feature sets the Texel loss called too small (2026-12-11/12; the user's question which
    terms the move choice has not judged yet, the Texel loss having rejected almost all as too small or too noisy, 69
    and 74 c; expectations and rule written before the fits; BarbarossaTuning `mcy` 1212122, `results/mcy/scr.txt`, fits
    in `C:\Learn\Tune\mcy-data\scr`). Fits: `mcy_fit.py` with the Stockfish teacher, Texel + lam x move choice at lam 0
    / 0.3 / 1, start `chksm-s1` (`mcysf-s1` + `ewSChkMover`), only the set's columns free from 0 (the 80 HCE weights and
    the safe check weight fixed); the leaf features of the `hv_feat.py` sets (new: set `scr`, the leaves of `katt`,
    `pass`, `ptan`, `kstan`, `threat` in one pass). Held out at lam 1 beyond the start (bsw sf / t1 / t3; benchmark
    Texel test beyond the start with refitted offsets): pins and defence `pind` (own pieces pinned to the king, to the
    queen; squares of the enemy half attacked twice; defended pieces; pieces defended by a pawn; 5 features, mover minus
    other) -0.25 / -0.18 / -0.31, Texel -0.05; low mobility `zmob` (pieces per type with 0 or 1 safe square, the open
    directions of the sliders, sliders with at most one; 14) -0.23 / -0.19 / -0.32, -0.05; pawn structure `pstr`
    (unopposed pawns by rank, unopposed neighbours, candidate passers by rank, pawns behind an own passer, the distance
    of the outer passers; 9) -0.22 / -0.17 / -0.26, +0.06; forks `fork` (safe pawn pushes that fork, pieces a safe pawn
    push attacks, knight fork squares, each side; 6) -0.16 / -0.14 / -0.11, +0.05; passed pawns `pass` (the features of
    41; 44) -0.15 / -0.12 / -0.17, -0.12; threats `threat` (the largest and the second largest threatened piece of each
    side, two threats; 6) -0.11 / -0.12 / -0.20, +0.02. They fail the rule (t1 and t3 each -0.05 or better): king attack
    `katt` (45) -0.11 / +0.03 / -0.09, the passed pawn constants `ptan` (46) -0.03 / -0.04 / 0.00, the king safety
    constants `kstan` (47) -0.02 / -0.01 / -0.04. All within or at the edge of the expected ranges (`zmob` a little
    larger). `katt` at lam 0 is the opposite of the safe checks: Texel better (test -0.14, bsw Texel -0.46), the move
    choice worse (t1 +0.42). The six jointly (`j6`, 168 weights) at lam 0 / 0.3 / 1: sf -0.40 / -0.83 / -1.31, t1 -0.21
    / -0.66 / -1.10, t3 -0.49 / -1.05 / -1.65, Texel test -0.35 / -0.28 / +0.03, bsw Texel -0.83 / -0.94 / -1.01; more
    than the expected -0.4 .. -0.8 and more than the sum of the single gains (t1 -0.92, t3 -1.37): the sets complement
    each other. By the rule (t1 and t3 each -0.40 or better) drop-one fits, then a candidate for 10k nodes. Reduction
    (lam 1): the queen's low mobility features (`z0Q`, `z1Q`, `dirQ`, `dlQ`; wild weights, `z0Q` -3013 / +8580) go
    without loss (t1 -1.07, t3 -1.62); two halves by game give the same gain, the weights correlate 0.95 between them,
    `pass` has 29 of its 87 weights unclear (the other sets 1 .. 6). Without one set (t1 / t3 lost): `pstr` +0.29 /
    +0.40, `pind` +0.23 / +0.42, `zmob` +0.23 / +0.38, `pass` +0.21 / +0.29, `threat` +0.17 / +0.29, `fork` +0.18 /
    +0.19. Nested without `pass`: `pstr` + `pind` + `zmob` (24 features) -0.54 / -0.88; + `threat` (30) -0.68 / -1.14; +
    `fork` (`j5`, 36 features, 72 weights) -0.86 / -1.32 (sf -1.06), Texel test +0.06, bsw Texel -0.81; the passed pawn
    base values, weak and connected passers of `pass` add to `j5` only -0.06 / -0.10, its gain is spread over its 44
    features. The largest values of `j5` (mid / end): pinned to the queen -288 / +25, to the king -132 / -324, minors
    and rooks without a safe square -271 .. -348 mid (knight -324 end), own knight fork squares +143 / +226, own pawn
    push forks +159 / -45, the other's -150 / -27, pawns behind an own passer +42 / -176, unopposed pawns on rank 5+
    +130 / +67. Reading: the move choice finds signal in sets the Texel loss called too small (69: each -0.01 ..
    -0.07%): five of them together move the cross-teacher move choice beyond `chksm-s1` at least as much as the safe
    checks term did beyond `mcysf-s1` (t1 -0.89, t3 -0.68; +11.6 at 10k, 76), at a Texel test about unchanged. Part of
    it the Texel loss sees too when the sets are fitted together (lam 0: Texel test -0.35, bsw Texel -0.83 for the six).
    Not in the numbers: the speed of five new terms (pins, double attacks, threatened pieces, fork squares, low mobility
    per piece) and that all of it was fitted on `chksm-s1`, whose SPRT runs. Next (the rule): `j5` in Haskell on a
    branch from `chksm` (`TuneSGD -X` columns = Python, weight 0 = `chksm`), its values at lam 1 on top of `chksm-s1`, a
    prediction, then 10k nodes against `chksm-s1`; `pass` stays a later refinement of the passed pawn term.
    b) A split of `ewKingThreat` (2026-12-12; the user: the name misleads, the term counts the enemy non-pawn pieces
    next to the own king that no pawn defends, `kingPlace`, not king safety; removing it lost Elo once; expectations and
    rule written before the fits, BarbarossaTuning `results/mcy/kthr.txt`, fits in `C:\Learn\Tune\mcy-data\kthr`). Set
    `kthr` of `hv_feat.py`: per king (the mover's, the other's) the enemy non-pawn pieces next to it by case (no
    defender, defended only by pieces, defended by a pawn), as 6 sums and 18 columns by piece type; the sums rebuild the
    engine's column on 132,000 benchmark rows without a difference. Fits as in 77 on top of `chksm-s1`: `ewKingThreat`
    alone refitted (control), and in its place (at 0) the four cases without the pawn-defended pieces (`r4`), the six
    (`r6`), the 18 by type (`r18`). At lam 1 beyond `chksm-s1` (t1 / t3): control +0.011 / +0.012, `r4` +0.010 / +0.005,
    `r6` +0.014 / 0.000, `r18` -0.003 / -0.003, Texel test -0.01 .. -0.02; the term only set to 0 (no refit) +0.004 /
    +0.022, Texel test +0.03. The split has a clear shape (`r6`, mid / end): an enemy piece next to the own king is
    worse when defended (by a piece -209 / +216 for the mover's king, by a pawn -262, undefended -59 / +405), the own
    piece next to the enemy king is good in the middle game when defended (+305, by a pawn +195) and a target in the end
    game (-192 defended, -169 undefended). Reading: no variant passes the rule (each -0.05 or better); `ewKingThreat`
    stays. All its cases together occur on about 1 .. 4% of the leaves: too rare for the held-out losses to see the term
    at all, its removal included. The Elo lost when it was removed once is not explained here: the term may act in the
    search (interior nodes, pruning margins) rather than at the leaves, or that loss was noise; a rename (the king next
    to undefended enemy pieces) is a separate engine change.
    c) `j5` at 10k nodes (2026-12-12, MEMO, `j5-s1-10k`): SelfPlay `mcj5` (ec099af, the 36 `j5` terms on `chksm`) with
    `j5-s1.cfg` (`chksm-s1` + the 72 values at lam 1) against `chksm-s1-mcj5.cfg` (`chksm-s1` in mcj5 names), 12800
    games, openings 16000-22399: **+50.8 +- 5.1** (57.3%, W/D/L 5481 / 3695 / 3624; shards +44 .. +57, all four alike).
    Prediction +7 +- 7: wrong, six times its error too low. The base checked after the result: its eval in the engine =
    the linear model with the `chksm-s1` values within 1 cp on 22,664 of 22,775 bsw leaves (111 off, 101 of them sign
    changes; the candidate 22,611 before the run), the two configs differ only in the 72 `j5` values: the base is
    `chksm-s1`. Reading: by far the largest eval gain of 1.0.0 at fixed nodes (the move-choice shift +8.2, the safe
    checks +11.6), from terms the Texel loss had called too small one by one (69). The held-out cross-teacher gain
    ranked it first (-0.86 / -1.32) but does not scale linearly to Elo: three candidates between -0.6 and -0.9 gave +6.6
    .. +11.6, this one +51. Which sets carry it is open (the drop-one fits say all five carry a part of the move choice);
    the speed (-18%) is hidden at fixed nodes, about -15 .. -20 Elo at 10+0.1 if it stays. Next (the rule, above +5):
    the terms faster and reduced, then an SPRT at 10+0.1 on top of `chksm`.
    d) `j5` at 10+0.1 (2026-12-12, MEMO, SPRT `mcj5c-chksm-tc10`, [0, 5], hash 16, openings 122981 on): `mcj5c` fast
    (3cefb10: the `j5-s1` values compiled into `mcj5`; its export = `mcj5` with `j5-s1.cfg`, every column) against
    `chksm` fast (77cafca): **H1 after 1986 games**, +22.1 +- 11.2 (W/D/L 643 / 826 / 517, LOS 99.99%). Prediction
    +20 +- 12, H1 about 90%: right. The gain of 77 c carries to timed games despite the speed (-18%): an eval term set
    the Texel loss had rejected piece by piece, found by the held-out move choice, is the largest eval gain of 1.0.0.
    `mcj5c` played the user's online tournament the same day. Merged into rel100 the same day (the user; with `chksm`,
    whose SPRT against `mcysf` was interrupted at about 8200 games, +4.1 +- 5.4); next speed work and the reduction.
78. The PST fitted with the move choice (`pstmc`, 2026-12-14; the user's go after the question which ideas the move
    choice has not judged; plan, expectation and rule in the register, block "Move-choice yardstick", before the fits;
    BarbarossaTuning branch `pstmc` 386d9cb, fe5f903: `mcy_pst.py`, `results/mcy/pst.txt`; data
    `C:\Learn\Tune\mcy-data\pst`). Roots: every 3rd search of the benchmark games of 73, 603,790 (151k of the old
    153k among them), Stockfish 18 at 100k nodes as in 75, 17.4M leaves by `--move-leaves` of a build of the current
    eval (`pstmc`: rel100 + `mcy`'s leaf mode); the piece-square columns of the leaves reproduce the compiled PST part of
    the export exactly. Fit: Texel + lam x move choice, the PST free (corrections, ridge tau toward the compiled PST,
    chosen on the bsw Stockfish moves), the HCE weights fixed at the compiled values. Held out beyond the compiled eval
    (Texel test, bsw sf / t1 / t3, %): lam 0 (Texel only) -0.08, +0.84 / +0.98 / +1.13 (the PST overfit of 40 seen by
    the move choice); lam 0.3 -0.16, +0.40 / +0.48 / +0.55; lam 1 on the old roots -0.13, 0.00 / +0.05 / +0.04, on all
    604k -0.18, 0.00 / +0.05 / +0.03; a weaker prior is worse at every lam (the held-out optimum is the compiled PST).
    Converged (a run with a higher cap stops itself, the gradient checked by finite differences); capacity: even at
    lam 100 the PST gains only -0.58% of the training move choice (the 80 weights -0.90% at lam 1, the class bonuses of
    74 a 3 .. 6%). Halves by game agree (0.96), four times the roots change nothing. The shifts are small (RMS 5 cp, at
    most 23: end game king b1, knights f5 / d6), partly material moving into the PST (end game pawns -5.4 cp mean).
    Expectation (t1 / t3 -0.5 .. -1.5% at lam 1): wrong; the rule (each -0.40 or better) fails, no match.
    Reading: the class gaps of 74 a that look piece-square (development, centralization, pawn advance, the end game
    king) are not static values of the leaf squares: a PST cannot express them, as 74 c found for castling, king and
    rook activity. Together with 74 c they are move knowledge beyond the depth-1 leaf (a search prior), not eval. The
    PST stays as compiled; the move choice is useful for terms with new information (safe checks, `j5`), not for
    re-weighting the squares. The 604k roots with Stockfish moves and leaves of the current eval stay for the next
    move-choice fits. Engine branch `pstmc` (56c9a30, identity only + the leaf mode) local.
79. The king-side sets of 51, 60 .. 63 with the move choice (`ksmc`, 2026-12-14; the user's go after 78, the fast form
    first; plan, expectation and rule in the register before the fits; BarbarossaTuning `pstmc` c24e1d0, `hv_feat.py`
    set `ksmc` = `storm`, `shelq`, `kcq`, `wmob` in one pass, `results/mcy/ksmc.txt`; fits in
    `C:\Learn\Tune\mcy-data\pst\ksmc`). Screen as in 77 on the leaves of the current eval (78), one set free from 0,
    HCE and PST fixed, Stockfish teacher, the old 151k roots, lam 0.3 and 1. Held out at lam 1 (Texel test, bsw Texel,
    sf / t1 / t3, %): `storm` +0.12, -0.50, -0.07 / +0.07 / -0.09; `shelq` +0.04, -0.43, +0.01 / +0.10 / -0.03; `kcq`
    -0.05, -0.13, +0.01 / +0.06 / +0.01; `wmob` -0.01, -0.19, -0.02 / +0.04 / 0.00; `kshw` (shelq + wmob) +0.04,
    -0.52, -0.02 / +0.10 / -0.04; lam 0.3 no better. The training move choice moves by -0.06 .. +0.03%. The larger
    weights flip sign between middle and end game (storm on rank 3 without / with the queen -497 / +561 mid, shelter
    open file with a queen -78 / +216): a phase shift more than a king safety value. Expectation (shelq, wmob -0.03 ..
    -0.15 each, kshw -0.10 .. -0.25): wrong, no gain at all; no candidate: right. Reading: the Texel side gains on the
    Stockfish games again (bsw Texel -0.13 .. -0.52, as 51, 60 .. 63 found on the blind set), the move choice of every
    teacher sees nothing: what these sets fit is the outcome of the Stockfish games, not a better choice among the
    moves. Together with 77 (`katt`, `kstan`) only the safe checks carry what the move choice sees at the king. The
    king-side sets stay closed; no refit on the 604k roots, no match.
80. The drop sweep of 68 with the move choice (`dropmc`, 2026-12-14; the user's go after 79; plan, expectation and rule
    in the register before the fits; BarbarossaTuning `pstmc` eab8c2c, `mcy_fit.py --zero`, `--zero-scan`,
    `results/mcy/dropmc.txt`; fits in `C:\Learn\Tune\mcy-data\pst\dropmc`). On the leaves of the current eval (78),
    old 151k roots, Stockfish teacher. Stage 1, each of 47 groups at 0 without a refit (t1 / t3 beyond the compiled
    eval, %): dearest `ewPassPawnLev` +3.5 / +3.3, `j5` (72 weights) +1.2 / +1.7, the safe checks +1.1 / +0.9, knight
    and rook mobility +0.95 / +0.51, +0.72 / +0.86, `ewKingPlaceCent` +0.69 / +0.58, `ewCenterBAtts` +0.68 / +0.67,
    `ewBishopPair` +0.24 / +0.29; within +-0.02: `ewRookKingRank`, `ewAdvPawn6`, `ewKingThreat`, `ewBackPOpen`,
    `ewEnpAttacked`, `ewPawnBlockP`; `ewAdvPawn5` t1 0.00, t3 -0.15, Texel test +0.38. Stage 2: R = the 80 HCE weights
    refitted at lam 1 (PST, `j5`, safe checks fixed): Texel test -0.05, bsw Texel -0.70, sf -0.04, t1 +0.12, t3 -0.09;
    R with one of 14 terms at 0, minus R (Texel test, sf, t1, t3): `ewAdvPawn5` +0.18, -0.10, -0.06, -0.18 (better than
    R by the rule; halves by game t1 -0.035 / -0.038, t3 -0.12 / -0.17: t1 below the bar); within +0.02 on t1 and t3
    and +0.04 on the Texel test: `ewAdvPawn6`, `ewEnpAttacked`, `ewRookKingRank`, `ewPawnBlockP`, `ewKingThreat`,
    `ewBackPOpen`, `ewBishopPawns`, `ewWeakSq`; all eight at 0 together cost bsw Texel +0.21, sf +0.05; costs:
    `ewWepTotal` (Texel test +0.13), `ewPawnBlockO`, `ewRookKingFile`, `ewSpace` (t1 +0.22), `ewKingPlaceCent` (+0.31 /
    +0.27). Expectation: no term against the move choice (wrong, `ewAdvPawn5` at the edge), 2 .. 5 removable (wrong, 8),
    material terms cheapest (wrong: the passed pawn level, `j5`, the safe checks and mobility are the dearest, the
    small pawn and king-place corrections the cheapest), R's Texel test +0.2 (wrong, -0.05). Reading: the move choice
    agrees with 68 that most terms carry something; `ewAdvPawn5` (the bonus of a non-passed pawn on the 5th rank) is
    the one term the move choice and the Texel loss pull apart (the teacher wants the pawn advance that the results
    penalize, as the Stockfish shift of 75 did); its signal is small (about a tenth of what won at 10k). The eight
    cheap terms can be dropped one at a time, not together; little speed to gain (the pawn terms are in the pawn hash).
81. Simplification `simp9` (2026-12-14 .. 16; the user's decision after 80: remove the nine small terms for speed;
    plan, expectation and rule in the register before the fits). `ewAdvPawn5`, `ewAdvPawn6`, `ewEnpAttacked`,
    `ewRookKingRank`, `ewPawnBlockP`, `ewKingThreat`, `ewBackPOpen`, `ewBishopPawns`, `ewWeakSq` and the code only they
    need removed (branch `simp9` 34b22e7, 77 weights to 68, exact against rel100 with the nine at 0), the other HCE
    weights refitted at lam 1 on the 604k roots (b51cfa3; against the compiled eval Texel test +0.09, bsw Texel -0.71,
    sf -0.02, t1 +0.05, t3 -0.18; the nine at 0 without a refit +0.38, -0.13, -0.03, +0.04, -0.16). Speed on MEMO +3.2%
    nodes/s (top quarter; medians +3.3%, 20 of 20 pairs). SPRT [-3, 2] at 10+0.1 against the frozen base `r100d` (same
    rel100 code with the nine terms): H0 after 2894 games, -14.1 +- 9.4 Elo (nElo -19.0), LOS 0.2%. Expectation: fit
    and speed right, net 0 +- 4 wrong by about 15 Elo, prediction +1 wrong. Reading: with +3 Elo of speed the eval lost
    about 17 Elo at 10+0.1, while every yardstick of the fit (t1, t3, sf, both Texel losses) said within 0.2%: the
    held-out losses do not see what the nine terms (or the refit's large shift of the other weights, bsw Texel -0.71)
    do in play; one at a time each was within the noise (80), together they are not. Not separated: removal against
    refit (a fixed-node match of 34b22e7 with the old weights would split them). Lessons: a drop is judged by a match,
    not by the fit's yardsticks; small held-out differences of a refit over many weights do not bound the Elo. Rejected;
    branch `simp9` kept (cited here).
    Split (2026-12-16, SelfPlay of the `r100d` code at 10k nodes on mini, 4800 games each, openings 0-2399, against the
    compiled weights): R0 the nine at 0 with the old weights (= 34b22e7) **-10.9 +- 8.2**, R1 the refit (= b51cfa3)
    **-14.1 +- 8.3** (as the SPRT with its speed: the speed bought little). Prediction R0 -8 +- 6, R1 -17 +- 6: both
    right. Reading: the removal itself costs about 11 Elo, the refit adds at most a few (R1 - R0 -3, within the noise):
    the nine terms together are worth it, although each alone was within the noise of the fit and the drop sweep (80).
    Simplification closed; any later removal only one term at a time, each with its own match.

82. Family A of `Eval/KING-THREAT-DESIGN.md`, king defence (`kdef`, 2026-12-16 .. 17; the user's go after the design;
    plan, expectation and rule in the register before the fits; BarbarossaTuning `pstmc` 82db56a, `hv_feat.py --set
    kdef`, the kingSafe column recomputed on 132,000 rows with 0 differences; `results/mcy/kdef.txt`, fits in
    `C:\Learn\Tune\mcy-data\pst\kdef`). Screen as 79: one form free from 0, HCE and PST fixed, Texel + lam x move
    choice (Stockfish's move), the old 151k roots, lam 1 (0.3 control). Forms: A1 attacked zone squares defended by
    pieces / by nothing (with and without the attacker's queen); A2 the kingSafe value split by the defending pieces 0,
    1, 2, 3+ (`ewKingSafe` at 0); A3 the same by defenders + pieces in reach, and the reach count; A4 own minors on the
    own king zone (`ewKingProtB/N` at 0; A4add beside them); A5 the kingSafe table for an attacker without a queen. The
    forms on the kingSafe scale (compiled weight 1) first stayed at the compiled value: the fit judged held out with
    weights rounded to whole units; `mcy_fit.py --fine` rounds them to 1/16 (an engine form `(w * kingSafe) / 16`), and
    A0, `ewKingSafe` alone at that scale, is the baseline of A2 / A3. Held out at lam 1 (Texel test, t1 / t3, %): A1
    -0.04, +0.00 / -0.06; A2 +0.00, -0.07 / -0.08; A3 +0.00, -0.02 / -0.05; A4 +0.29, +0.40 / +0.30 (the distance sum
    is better than the zone defence); A4add 0.00, 0.00 / -0.02; A5 -0.01, -0.01 / -0.02; A0 +0.01, -0.05 / -0.05. On all
    604k roots: A2 +0.00, -0.06 / -0.07, A0 +0.01, -0.02 / -0.02. A2's weights (mid / end, 604k): 0 defenders 1.34 /
    -0.22, 1: 1.36 / -0.34, 2: 1.17 / -0.30, 3+: 0.99 / -0.25 (151k the same within 0.04): the attack counts about a
    quarter less with 2 or 3+ defenders, and kingSafe gets a negative end game weight (A0 alone 1.04 / -0.15, compiled
    1 / 0). Y3 (new, `mcy_y3.py`: mean |Barbarossa's leaf gap - Stockfish's static leaf gap| on the far-down roots of
    the Stockfish split): compiled 376.7 cp on the 301 roots of the same material, every form within -0.9% (A3 -0.9, A2
    -0.8, A0 -0.4), the 1,438 within -0.3%, the control within +-0.4%. Expectation: A2 -0.03 .. -0.12 right (-0.07 /
    -0.08), its buckets falling with the defenders right in direction, 3+ at most 0.6 of 0 wrong (0.74); A1 and A5 in
    range, A4 wrong (worse); Y3 5 .. 15% for A2, A3 wrong (under 1%). By the rule A2 passes Y2 (t1, t3 each -0.05 or
    better, on 151k and on 604k roots), all forms fail Y3. Reading: A2 is a real but small signal, about half of it
    the split by defenders (A2 against A0: -0.04 / -0.05), the smallest pass of the move-choice screens (77's sets
    -0.11 .. -0.32, `chks` -0.89 for +11.6 Elo at 10k); the 377 cp the static eval misses on the same-material roots is
    not king defence. Family A stays open (A2 the candidate; Y4 and the judgement forms not done).
    Match (2026-12-17): A2 in the engine (local branch `kdefa2` 3439790, `ewKingSafe` replaced by four buckets in
    sixteenths, -1.6% nodes/s) with its fitted values against the buckets at rel100's value, 12,800 games at 10k nodes
    on MEMO: +1.1 +- 5.0 (prediction +1 +- 5 right). As the small Y2 pass said: no measurable gain alone; A2 waits as a
    part of the next combined eval candidate.

83. Family B of `Eval/KING-THREAT-DESIGN.md`, attacks on pieces and on the king zone with x-rays (`katk`,
    2026-12-17; the user's go after 82; plan, expectation and rule in the register before the fits; BarbarossaTuning
    `pstmc` 41dcff9, `hv_feat.py --set katk`, 52 columns, checked by hand on constructed positions;
    `results/mcy/katk.txt`, fits in `C:\Learn\Tune\mcy-data\pst\katk`). Columns per attacking side, the mover's
    attacks (M) and the other's (O) apart: B1p (attacker, target) pairs by target type; B1v the attacked values by
    attacker type; B1s B1v as mover minus other; B2 enemy king zone squares attacked by 1, 2, 3+ own pieces; B3 x-rays of
    bishops, rooks and queens through one blocker, own (discovered attack) or enemy (pin, skewer), pawn blockers only
    own pawns that can push on a diagonal or rank, to the king zone, the king and pieces worth more than the slider; B3a
    the same through any blocker. Screen as 82 (one form free from 0, HCE and PST fixed, Texel + lam x move choice of
    Stockfish's move, old 151k roots). Held out at lam 1 (Texel test, t1 / t3, %): B1p +0.04, -0.30 / -0.39; B1v
    +0.01, -0.11 / -0.21; B1s -0.01, -0.08 / -0.19; B2 +0.06, -0.04 / +0.01; B3 +0.09, -0.21 / -0.26; B3a +0.08, -0.12 /
    -0.12; Ball (B1p + B1v + B2 + B3, 40 columns) +0.16, -0.67 / -0.82; lam 0.3 about half. On all 604k roots: Ball
    +0.14, -0.67 / -0.83; B1p +0.03, -0.30 / -0.39; B3 +0.08, -0.21 / -0.26 (weights within a few cp of the 151k fits).
    Largest weights (Ball, 604k, mid / end cp): the mover's slider aimed through its own piece at the enemy king
    (`bxKOM`, a discovered check) +454 / +286, at a higher piece (`bxHOM`) +278 / +64, the other's -221 / -164 and
    -177 / +136; king zone squares attacked 3+ times by the mover +219 / -17, by the other -268 / +64; pairs on enemy
    queens by the mover -255 / -9 (against the sign one would expect: overlap with the threat terms of j5). Y3 (as 82):
    every form within -0.8% on the 301 roots of the same material, Ball -2.4% on the 1,438, the control -2.0%.
    Expectation: B1p, B1v, B3 sizes wrong (twice the top of the ranges), Ball -0.05 .. -0.20 wrong (-0.67 / -0.82,
    near j5's -0.86 / -1.32 in 77), B1s weaker than B1v right on t1 only, B2 right, B3a not better than B3 right (the
    pawn rule matters: B3 gains twice as much), Y3 under 3% right. By the rule B1p, B1v, B1s, B3, B3a and Ball pass Y2,
    all fail Y3. Reading: the largest move-choice signal since j5; what the leaf eval misses most is the next move of
    the side to move, discovered checks and attacks above all, and the count of attacked pieces. Next: drop-one and
    nested fits to thin Ball before Haskell (as 77), then a 10k match.
    Thinning (2026-12-17, the user's go; plan and rule in the register before the fits): drop-one refits of Ball on
    the 604k roots, lam 1, the cost of a dropped group as t1 / t3 against Ball (%): B1p +0.32 / +0.36, B3 +0.20 /
    +0.24, B1v +0.08 / +0.16, B2 +0.07 / +0.05; inside them bxH +0.10 / +0.11, bxK +0.08 / +0.07, bxZ +0.02 / +0.05,
    bxE (pins, skewers) +0.00 / +0.01, baPQ (pairs on queens) -0.00 / -0.01, baVK +0.00 / +0.00. By the rule bxE, baPQ
    and baVK go (10 columns; baPQM's -255 was a collinear artefact). The thinned set (30 columns: B1p without queen
    targets, B1v without king attackers, B2, B3 through own blockers only) refitted: Texel test +0.15, t1 / t3 -0.66 /
    -0.80, within +0.01 / +0.02 of Ball: passes. Largest weights unchanged (bxKOM +466 / +296, bxHOM +279 / +64, bz3
    +235 / -278 mid); the pair weights grow (baPNM +124, baPBM +160, baPRM +148, the other's -105 .. -183): B1p and B1v
    share their signal. Expectation: B3 and B1p as the largest right (but B1p above B3), B1v and B2 under +0.03 wrong
    (+0.05 .. +0.16), bxK the largest inside B3 wrong (bxH), bxE and baPQ right. Next: the thinned set in Haskell, a
    10k match, decision with the user.
    Match (2026-12-18): the thinned set in the engine (local branch `katkb` 9614968, 30 terms `ewBa*`, `ewBz*`,
    `ewBx*`, exact against the Python columns, -15 .. -17% nodes/s) with its fitted values against the 30 weights at 0
    (rel100's eval), 12,800 games at 10k nodes on MEMO: +20.6 +- 5.1 (shards +16 .. +26; prediction +25 +- 12 right).
    About 40% of j5's +50.8 for 60 .. 77% of its held-out gain: the yardstick orders them right, not in proportion. Next: a faster
    form (the speed cost would eat much of the gain at a time control), then an SPRT at 10+0.1.
    SPRT (2026-12-18, S98): the faster form with attack slices (ee3976b, -12.8% nodes/s) against `r100e` at 10+0.1:
    H0 after 1966 games, -15.7 +- 10.9 (prediction +6 +- 7 wrong). The 10k gain does not survive the speed cost at a
    time control; family B as an eval term rejected in this form.
    60+1 (2026-12-19, S99): the same builds, 1000 games: +2.8 +- 14.0 (prediction -6 +- 15 right), inconclusive;
    18 Elo above 10+0.1, about one standard error. The rejection stands; open in a much cheaper form or in pruning.

84. Family C of `Eval/KING-THREAT-DESIGN.md`, multiple threats (`cthr`, 2026-12-17; the user's go; plan and
    expectation in the register before the fits; BarbarossaTuning `pstmc` 9a1cb23, `hv_feat.py --set cthr`, 18 columns;
    `results/mcy/cthr.txt`, fits in `C:\Learn\Tune\mcy-data\pst\cthr`). Columns per threatened side, the side to
    move's pieces (M) and the other's (O), as j5's `ewThrMover*` / `ewThrOther*`: C1 the largest and second largest
    exchange loss (SEE with x-rays behind the capturers, pins ignored) and the sum beyond the largest; C2 exactly 2 / 3+
    pieces losing by SEE and exactly 2 / 3+ threatened by the engine's definition; C3 a piece losing by SEE while the
    enemy has a safe check square, as a flag and as the loss. Checked: SEE on 8 constructed positions, the engine-rule
    counts equal `ewThrMoverTwo` / `ewThrOtherTwo` on 3,000 benchmark rows. Fits as 83's final ones (one form free from
    0, the rest of the eval fixed with j5's threat terms in it, Texel + 1 x move choice of Stockfish's move, all 604k
    roots). Held out (Texel test, t1 / t3, %): C1 +0.03, -0.09 / -0.12; C2 +0.01, -0.06 / -0.07; C3 +0.01, -0.10 /
    -0.10; Call (18 columns) +0.03, -0.21 / -0.24; Call with j5's six threat weights at 0 +0.02, -0.21 / -0.23 (C
    replaces j5's threats at no loss). Largest weights (Call, mid / end cp): the side to move with a piece losing by
    SEE while the enemy has a safe check -150 / -102, the other side in that state +148 / -60 (the check gains the
    tempo); 3+ pieces losing for the side to move -102 / -197; C2's two counts work against each other (`cN2M` -96 /
    -92, `cE2M` +94 / +112: nearly the same feature). Expectation: Call -0.10 .. -0.25 right (-0.21 / -0.24, a third of
    B's Bthin), Y2 pass right, C1 the largest part wrong (C3 as large on t1, C1 on t3), C2 and C3 under -0.05 wrong
    (-0.06 .. -0.10), Call without j5's threats within +0.05 right. By the rule every form passes Y2 (C2 barely).
    Reading: the sizes add almost linearly (sum of the parts -0.25 / -0.29); the tempo of a safe check is a new
    signal, SEE refines j5's values a little. Next (decision with the user): drop-one fits to thin Call, and a form
    without SEE (the engine's threat definition only: cheaper in the engine).
    Thinning (2026-12-18; plan and expectation in the register; `pstmc` 6433a61 adds `cCe`, `cCeV`, results bcbf514).
    Drop-one costs against Call (t1 / t3): cS1 +0.04 / +0.07, cS2 and cSs 0.00, cN +0.02 / +0.02, cE +0.02 / +0.02, cCk
    +0.08 / +0.09, cCkV +0.04 / +0.03. By the rule cS2, cSs, cN and cE could each go, but not together: without cS2,
    cSs and cN (10 columns) -0.15 / -0.18, +0.06 from Call, over the +0.05 limit; with cN back (TN, 14 columns: cS1,
    cN2, cN3, cE2, cE3, cCk, cCkV) -0.20 / -0.23, within +0.01 of Call. cN and cE work as a contrast (TN: cN2M -106 /
    -108, cE2M +90 / +113, cN3O end +359, cE3O end -305): cE is j5's count, already in the eval, so the fit replaces
    the engine's threat count by the count of pieces really lost by SEE. The form without SEE: Ce (cE2, cE3, cCe,
    cCeV) -0.08 / -0.08; Call with C3 as cCe -0.18 / -0.21 (+0.03 from Call); the 10 columns with cCe -0.12 / -0.15.
    Expectation: cS2 stays wrong (it goes), cSs goes right, one of cN / cE goes wrong (both needed together), cCkV goes
    wrong (it stays), cS1 and cCk stay right; Ce -0.10 .. -0.16 wrong (-0.08); C3 by the cheap flag within +0.03
    right (at the edge). Reading: SEE carries about two thirds of C; the form for the engine is TN, 14 columns, with a
    SEE per attacked piece.
    The cheap form with only new columns free (2026-12-18, after finding 85's lesson: Ce frees cE2 / cE3, which count
    as j5's compiled `ewThr*Two`): Ck-e (flag and value, 4 columns) -0.076 / -0.075, Ck-e1 (the flag alone) -0.036 / -0.044; Ce with cE free was
    -0.081 / -0.081, so cE adds nothing. Weights Ck-e (mid / end): cCeM -135 / -76, cCeO +125 / -90, cCeVM end +30, cCeVO
    -20 / +73. Expectation Ck-e
    -0.05 .. -0.08 right, Ck-e1 -0.04 .. -0.06 just missed. Reading: the tempo of a safe check next to a threatened
    piece is the cheap part of C that passes Y2 (Ck-e, 4 columns, no SEE).
    In the engine (local branch `cke`, 9309aef): exact (export, colour flip, perft), speed 0.988 on mini (32 pairs),
    compiled perf nodes 9034206. MEMO `cke-s1-10k` (2026-12-19, 12800 games at 10k nodes): +7.8 +- 5.0 (51.1%; shards +8, +4, +10, +9);
    prediction +4 +- 6 right. With only new weights free, the Y2 signal of -0.075 carried to play (against ppmnrpp's
    -0.03, +1.3).
    SPRT (2026-12-19, S100): against `r100f` at 10+0.1: H0 after 3752 games, -6.8 +- 7.7 (prediction +5 +- 6 wrong);
    the speed cost is 1.3%, so the 10k gain itself did not reach the time control. Ck-e rejected as an eval term.
85. Mobility and king safety per piece instead of per type (`ppms`, 2026-12-18; the lzatt review's phase 2, the
    user's go; plan and expectation in the register before the fits; BarbarossaTuning `pstmc` 664a47b, `hv_feat.py
    --set ppms`, `results/mcy/ppms.txt`). The engine counts the mobility of all pieces of a type as one union and the
    king attack of a type once; per piece counts a square reached by two knights twice. Columns, mover minus other:
    `ppmN/B/R/Q` the per-piece sum minus the union (non-zero in 3% / 0% / 26% / 0.5% of the rows), `ksP1` kingSafe
    with the pieces counted per piece, `ksP2` the same with a halved c * q part, `ksX` the extra attackers. Checked:
    the union forms equal `ewKingSafe` and `ewMobility*` on 44,000 rows. Move-choice fits as 84, the old mobility and
    king safety weights free in every fit (t1 / t3, %): B0 (old weights alone) -0.03 / -0.07; M (+ ppm) -0.06 / -0.10;
    MNR (knights and rooks only) -0.06 / -0.09; MN (knights only) -0.05 / -0.08; K1 -0.03 / -0.07; K2 +0.38 / +0.27;
    All -0.05 / -0.10. Weights (MNR, mid / end): ppmN 43 / 30, ppmR 10. Expectation: M -0.02 .. -0.05 against B0
    right (-0.03 / -0.03), rooks the carrier wrong (knights carry most, rooks -0.01), K1 0 .. -0.01 right, K2 0 ..
    -0.02 wrong (it hurts: the shape change moves the king attack constants off their optimum, 47), All at the bar
    right. Reading: per-piece mobility of knights and rooks passes Y2 (MNR), a small signal (as kdefa2, 82); king
    safety per piece is closed on Y2. Next: knights and rooks per piece in the engine's mobility loops (the speed
    cost of a per-piece popcount is the first number, S98), then 10k nodes.
    In the engine (local branch `ppmnr`, candidate 9c6e43e): `posLazy` keeps the squares attacked twice by knights and
    by rooks; exact (0 differences to Python, colour flip, perft), speed 0.998 on mini, compiled perf nodes 9059262.
    MEMO `ppmnr-s1-10k` (2026-12-18, 12800 games at 10k nodes): -9.7 +- 5.0 (48.6%; shards -4, -15, -12, -8, all negative);
    prediction +3 +- 8 wrong. The candidate also carries the refit of the old mobility weights (queen mid 29 -> 44, end
    26 -> 7, the same in B0), so the loss is not pinned on the per-piece terms. Reading: a Y2 gain of -0.03 against the
    refit of the same weights is below what carries to play; per piece mobility rejected as fitted.
    Separation: MEMO `ppmnrpp-10k` (2026-12-18, 12800 games at 10k nodes): +1.3 +- 5.0 (50.2%; shards +9, -5, +4, -3), the per-piece
    weights alone with the old ones as rel100; prediction -2 +- 6 right. So the per-piece terms are neutral and the
    refit of the old mobility weights (queen end 26 -> 7) lost about 11 Elo. Per piece mobility closed. Lesson: in a
    move-choice fit the freed compiled weights can drift where the held-out move choice does not object but play does;
    screen new terms with the old weights fixed, and play a refit of compiled weights on its own.
86. Relative placement on distance rings (`ring`, 2026-12-19; the user's idea of an eval from the relative positions
    of the pieces and their attacks, NNUE-like but without the exact square; BarbarossaTuning main 198a9cc,
    `hv_feat.py --set ring`). Points: the own king, the enemy king (Chebyshev rings), the centre (ring 0 = d4 e4 d5
    e5) and the relative rank; per side, mover minus other; attacks counted per piece (python-chess masks); a
    reference cell is left out wherever the cells add up to a count. Rank and centre attacks (64 columns) in every
    variant; occupancy of rank and centre left out (a function of the square: the PST holds it). A: pieces and
    attacks on plain king rings (136 columns); B: the same on ring groups 1..4, 5+ times sector (front / side /
    behind of the king's owner, 304); C: B + one-hot king zone buckets (attacking pieces, the same with a queen,
    safe ring-1 squares, 13). Colour flip: 0 differences on 3000 rows; 100 us per position in Python. Benchmark of
    40, PST fixed, offset and k per source, all HCE weights free, test / selection loss against the compiled eval.
    On top of the eval: weights refitted alone -0.083 / -0.28; rank + centre -0.076 / -0.38; A -0.071 / -0.61;
    B -0.095 / -0.84; C -0.122 / -0.85 (training -1.30; 2300 iterations). The test half sees nothing, the selection
    half the expected order A < B < C, its gap to the test half larger than the usual 0.1-0.2%; the weights cancel
    each other (mid: queen attacks next to the enemy king negative, 4+ zone attackers -508): a large collinear
    block without ridge. Below the bar.
    Replacing the eval (the user's intent: rings instead of the HCE terms, the PST and the endgame knowledge kept;
    `--drop` of all 46 weights): PST alone +16.1 / +17.6 against the compiled eval; with rank + centre attacks
    +9.0 / +9.9; A +7.3 / +8.3; C +6.8 / +7.6. Of the loss the 46 HCE terms give, rank + centre take back 44%, A
    55%, C 58% (both halves alike); k stays at the PST-only fit (108.5), the PST is not refitted. Reading: the rings
    are a fast general placement block that takes back more than half of the HCE, the sectors and zone buckets add
    3%; the rest is what the rings cannot see (pawn structure, passed pawns, hanging pieces, bishop pair, the
    nonlinear king safety). On top of the full eval they find nothing new. Work files `C:\Learn\Tune\r100fit`
    (`exp-ring-*`, `fit-ring-*`, `fit-ringx-*`, logs).
    Pure rings, step 2 (the user: no HCE terms back, first see how far the rings get and how fast; design
    `Eval/RING-EVAL-DESIGN.md`). Set `ring2` (BarbarossaTuning, appended to the ring export): passers (engine
    definition) by relative rank and by the distance of each king to the stop square (0..4, 5+), 66 columns; the 55
    products of the attack counts by type on the enemy king's rings 1 and 2 and the 25 products of those attacks
    with the defender's pieces there. `hv_fit.py --htau`: a ridge of the free weights (prior sd in cp RMS of the
    contribution), chosen on the selection half. All 46 weights dropped, against the compiled eval (test /
    selection): C + passers +4.62 / +5.28 (71% / 70% of the HCE's part); + king products +4.41 / +4.79 (73% / 73%);
    ridge path 0.5, 1, 2, 4 cp, none: test 0.082297, 0.082132, 0.082112, 0.082115, 0.082122 (the selection half
    chooses none; overfit small, test - train +0.46%); the PST refitted on top (tau 5, 10, 20) nothing (+4.44 test).
    Reading: the passers are the big step (+13 points of the HCE's part), the quadratic king attack a small one
    (+1.3 / +2.8); neither ridge nor PST change it. Left: +4.4% test, at 8 .. 15 Elo per 1% (48) 35 .. 65 Elo at
    equal nodes, more than a fast eval can pay for (design, "Where the bar is"). Work files `exp-ring2-*`,
    `fit-ring2-full`, `fit-ring2-pas` (logs).
    In play (the user, GUI and MEMO, branch `ring` 1123a07, the ridge fit at 2 cp `fit-ring2-h2`): about 350k nodes/s
    with all pieces on MEMO, so no speed gain; no notion of doubled or isolated pawns; passers want a nonlinear part.
    Step 3, set `ring3` (2026-12-20, 150 columns, appended to the ring2 export): pawn structure as cells around every
    pawn (own pawns ahead / behind on the file, enemy pawns ahead and on the stop square, own pawns on the adjacent
    files one rank behind / same rank / ahead / anywhere / not ahead, enemy pawns ahead on and one rank ahead of the
    adjacent files; one-hot 1 or 2+, 0 the reference, by rank class 2-3, 4, 5, 6-7) and a backward flag; passers: the
    products of their numbers by rank class, connected and far apart, by the opponent's pieces, stop square and path
    occupied or attacked, free path, the square rule with the side to move (also with no enemy pieces). Pure rings,
    ridge 2 cp (test / selection against the compiled eval): before +4.39 / +4.85 (73% / 73% of the HCE's part); with
    the pawn cells +3.01 / +3.12 (81% / 82%); with all of ring3 +2.68 / +2.77 (83% / 84%). Weights (mid / end, cp):
    own pawn ahead on the file (doubled, class 4) -15 / -17, a neighbour on the adjacent files (not isolated) +12 /
    +15, backward -8 / -6. Reading: the pawn cells are the second big step (+8.6 points), the passer extensions +2;
    left +2.7%, at 8 .. 15 Elo per 1% (48) 20 .. 40 Elo at equal nodes. Work files `exp-ring3-*`, `fit-ring3-all`,
    `fit-ring3-pawn` (logs).
    Step 4, set `ring4` (2026-12-20, the user's proposals after play; 138 columns on top of ring3): bishop pair (and
    times the pawns on the board), attacks on pieces by attacker type (unions per type) and victim type, defended or
    not, the mover's and the other's with their own weights; safe mobility of N B R Q (no own pieces, no squares
    attacked by enemy pawns) and the pieces with 0, 1, 2 safe squares. Pure rings, ridge 2 cp (test / selection
    against the compiled eval): ring3 +2.68 / +2.77; with ring4 +1.26 / +1.07 (92% / 94% of the HCE's part). Drop one
    group: without the pair +1.41 / +1.32, without mobility +1.70 / +1.54, without the threats +2.08 / +2.00: threats
    0.8 points, mobility 0.4, pair 0.15. Weights (mid / end, cp): pair +49 / +55, -1.6 / -0.8 per pawn on the board;
    safe square N +5.6 / +4.4, B +5.0 / +4.1, R +2.4 / +8.1, Q +3.3 / +3.0; knight with no safe square end -76;
    the other's threats: pawn on an undefended knight -22 / -46, on an undefended bishop -14 / -59, bishop on an
    undefended rook -68 / -39, rook on a defended queen -46 / -44. The mover's threats are rare in this data (PV
    leaves after the quiescence search). Left: +1.3%, 10 .. 19 Elo at equal nodes by (48). Work files `exp-ring4-*`,
    `fit-ring4-{all,noBp,noT,noM}` (logs).
    Timed match (2026-12-20, register S102): `ring` f05fc86 (pure rings with ring4, compiled Texel weights, scale
    55/64) against `r100f`, 10+0.1, 1000 games: **-86.2 +- 16.7** (prediction -70 +- 35). Next: on-policy self-play
    data of the ring engine (`ring1-a`, `ring1-b`, 50k nodes) and a refit of the ring weights.
    On-policy refit (2026-12-21): `ring1-a` + `ring1-b` (25,600 games of `ring` f05fc86 at 50k nodes, 2.5M positions;
    shard 4 of each = validation, 634k), exported with the rel100 TuneSGD, all 77 HCE weights dropped (the current
    export has 77, the 40 of the `r100fit` export plus the newer terms: a drop list of 40 leaves 37 HCE terms in the
    base; first fit on `ring1-a` lost that way), ring sets from zero, ridge 2 cp. Test loss against the PST alone,
    k and offset fitted per weight set (BarbarossaTuning-free helper `ringdata\tools\evalw.py`): compiled HCE
    -13.70%, current ring weights (Texel fit of step 4) -16.11%, refitted -16.17%. Reading: on its own games the ring
    eval predicts better than the HCE (each eval is better on its own games: on the HCE's games rings were +1.3%
    behind), and the refit gains nothing (0.06 points, below the noise): the ring weights are not off-policy in the
    sense of the loss. The -86 of S102 lies outside the Texel loss: speed (-12% nodes/s), the move choice the HCE
    weights carry from the SF fits (`mcysf`, `j5`), the scale, search margins tuned for the HCE. Only the k moved:
    the old weights need k 113.5 against 122 of the refit and of the PST alone (the ring part about 7% too small
    against the PST in the fit's units, before `ringScale`). Work folder `C:\Learn\Tune\ringdata\r1ab`
    (`fit-all77`).
    Move-choice yardstick (2026-12-21, register "Ring eval"): ring against the HCE of `r100f` on the `bsw` leaves, CE
    SF +2.82%, T1 +5.13%, T3 +3.10%, captures +8%; agreement 1.7 .. 3.4 points lower. The move choice, not the Texel
    loss, is where the ring eval is behind (`mcysf`: SF -0.57% for +19 timed).
    Move-choice fit (2026-12-21, `mcy_fit.py`, `C:\Learn\Tune\ringdata\mcyR`): all 1630 ring weights free from
    f05fc86's, Texel on half of the `ring1-a`+`b` training files plus lam x SF move choice on half of the `bsw` roots
    (76k roots, 2.2M leaves); held out: the other half (96k roots), T1, T3, bsw Texel. Changes against the PST alone:
    start SF -4.80, T1 -6.22, T3 -6.45, Texel test -15.52; lam 0 -3.97 / -4.67 / -5.13 / -15.53 (Texel alone loses move
    choice); lam 0.3 -5.70 / -6.95 / -7.15 / -15.75; lam 1 -6.99 / -8.30 / -8.92 / -15.48; lam 3 -7.92 / -9.16 / -10.12 /
    -14.24. The held-out teachers follow SF up to lam 3, Texel pays only at lam 3. Each lam its own branch
    (`ringmc03`, `ringmc1`, `ringmc3`, user: play them regardless of the losses); matches in the register.
    Without a ridge the free fit drove collinear features into opposite extremes (pawn cells Adj / Sup -2500 / +2400,
    pair swings up to 1200 cp) and rare cells far out. With the `hv_fit` ridge (`--htau 2` cp around f05fc86's):
    the same losses (lam 0.3 -5.75 / -7.02 / -7.27 / -15.85; lam 1 -7.00 / -8.32 / -8.95 / -15.55; lam 3 -7.91 /
    -9.16 / -10.12 / -14.31), pair swings and group RMS as in `ring`: the extremes bought no loss. Branches `ringmr03`,
    `ringmr1`, `ringmr3`.
    `ringmc03` (lam 0.3, free fit) against `ring` at 10+0.1 (S103): H1, +42.4 +- 15.9 in 1178 games: the move-choice
    fit closes about half of the -86 of S102.
    `ringmc1` (lam 1) against `ringmc03` (S104): H1, +27.5 +- 12.6 in 1570 games: a larger lam keeps paying.
    `ringmr03` (ridge) against `ringmc03` (S105): -1.4 +- 5.9 in 7200 games, stopped undecided: the ridge costs
    nothing visible, the extremes bring nothing visible.
    `ringmc3` (lam 3) against `ringmc1` (S106): +6.9 +- 7.0 in 5398 games, stopped undecided: a small step at most,
    the returns of a larger lam diminish.
    `ringmc3` against the HCE, `r100f` (S107): +1.2 +- 12.5 in 2000 games: level, the -86 of S102 made up by the
    move-choice fits alone.
    PST refit in the move-choice fit (2026-12-22, `mcy_fit.py --pst-tau`, BarbarossaTuning f6274bc, `mcyR\fit3`): from
    `ringmc1`, lam 1, ring weights under `--htau 2`, PST corrections free with a ridge tau 5 / 10 / 20 cp. Changes
    against the PST alone (start -6.99 / -8.30 / -8.92 / -15.36, bsw Texel -10.43): tau 5 -7.19 / -8.43 / -9.20 /
    -15.36 / -10.46 (PST change RMS 6.5 cp, max 30); tau 10 -7.20 / -8.42 / -9.22 / -15.27 (RMS 10.5, max 40); tau 20
    -7.20 / -8.40 / -9.21 / -15.21 (RMS 15.2, max 57). 0.1 .. 0.3 points on the held-out teachers, about a fifth of
    the lam 0.3 -> 1 step (S104); more freedom does not help, mean shifts per piece under 1.5 cp: the HCE PST is
    near its optimum for the ring eval. Not compiled or played (user).
    The same from `ringmc3` (lam 3, `mcyR\fit4`; start -7.92 / -9.16 / -10.12 / -14.19, bsw Texel -10.02): tau 5
    -8.20 / -9.30 / -10.59 / -14.11 / -10.09 (PST change RMS 9.2 cp, max 44); tau 7 -8.21 / -9.30 / -10.61 / -14.05 /
    -10.07 (RMS 11.5, max 52): a little more than at lam 1, mostly T3. Tau 5 compiled as branch `ringmp3` (user).
    Timed against `ringmc3`: H1, +9.7 +- 6.8 after 5542 games (S108); the PST stays free in later move-choice fits.

87. New terms on top of the ring eval (2026-12-22, user's go for all four groups; `C:\Learn\Tune\ringdata`:
    `tools\ringx.py`, `tools\ringx_judge.py`, fits in `ringx`). Base = `ringmc3` folded into the eval of all rows, 51 new
    features (mid and end), only their weights free, `mcy_fit.py` lam 3, `--htau 2`, same data as 86. Changes against
    `ringmc3` in %, 95% interval by a bootstrap over the 4488 bsw games; expectation (mean of t1 and t3) written before
    the fits, bar -0.4% with both teachers better:
    | group | features | expected | mean t1, t3 | bsw t1 | bsw t3 | bsw sf | Texel test |
    |---|---|---|---|---|---|---|---|
    | safe checks (`chks`) | 11 | -0.8 | -0.63 (-0.71 .. -0.54) | -0.71 | -0.54 | -0.61 | +0.19 |
    | pins, forks | 12 | -0.3 | -0.25 (-0.31 .. -0.19) | -0.25 | -0.26 | -0.38 | +0.09 |
    | x-rays through one own piece | 12 | -0.2 | -0.26 (-0.31 .. -0.21) | -0.28 | -0.23 | -0.25 | +0.02 |
    | attacks on squares covered by enemy pawns | 16 | -0.2 | -0.05 (-0.07 .. -0.03) | -0.07 | -0.03 | -0.07 | +0.11 |
    | all | 51 | -1.3 | **-1.17 (-1.30 .. -1.05)** | -1.26 | -1.09 | -1.28 | +0.33 |
    | reduced (`smallnp`) | 15 | | **-1.06 (-1.17 .. -0.94)** | -1.14 | -0.98 | -1.08 | +0.32 |
    Only the safe checks pass alone; together they add up. On top of `all` the pawn-covered squares give -0.04: dropped (mostly in
    the mobility weights already). Also dropped, each under 0.03: checks and safe check squares per piece type, x-rays on
    the king rings, queen contact checks, pawn forks, targets of a safe pawn push (sf -0.10). Left: number of piece types
    with a safe check, the mover's safe check squares; pins to the king per type, minors and rooks pinned to the
    queen; knight fork, mover and other; x-ray squares per type; king, queen, rook behind the own blocker (discovered
    attack). Weights of a 20 feature set fitted on two halves of the training games agree in sign and mostly in size, each
    half -1.10 against -1.11 of the full fit. Largest (cp mid / end): discovered check +94 / +38, knight fork mover +26 / +42,
    other -24 / -10, pinned knight -29 / -43, pinned to the queen -34 / -34, a type with a safe check +26 / -5, each safe
    check square of the mover +17 / +20.
    Caveats: the features were chosen on the same bsw games they are judged on (the drops are small, so is the bias). The Texel
    loss is 0.3% worse, as for the move-choice winners 75 and 76 (+0.31, +0.09). A gain here is not Elo, and the x-rays and safe
    checks cost speed (family B: S98): measure the speed per part before any match.
    In Haskell (2026-12-22, branch `ringx`; `PROFILING.md` "ringx"): all 15 exact against Python on 40000 positions, but
    8 .. 10% fewer nodes/s. Gain on top of the safe checks against cost: safe checks -0.61% for 2%; pins to the king and discovered
    check -0.14% for 1.5%; x-ray squares -0.18% for 3%; knight fork -0.07% for 1 .. 2%; lines to queens and rooks -0.05% for
    about 2%. Kept the first two (about 1 Elo per 1% nodes/s, 10 per 1% move-choice loss): 7 terms, refitted alone (`fit-s-AK`),
    -0.75% (-0.84 .. -0.66), t1 -0.80, t3 -0.71. Timed: H1, +14.4 +- 8.7 against `ringspd` (S109), in the base `ringb2`.

How to repeat: the commands are in `README.md` of BarbarossaTuning, section "On-policy tuning of the HCE".
Engine changes on `hvar`: `TuneSGD -X` (export), optional PST read from the config (`pst.mid.Ne4 = 37`, 1/8 cp,
computed from all pieces at every eval: slow), `SelfPlay --data`.

## Problems seen up to round 1

- The full tuning step overshoots (finding 13): the loss minimum is not the strength optimum in the weakly
  determined directions. Its remaining source is not known (data, loss form, search/eval coupling).
- Around the compiled values the strength is flat: differences of a few Elo cannot be seen with +-3, so no
  proxy can be shown to correlate there. The loss gains we see (0.2-1.4%) are in the same range.
- The loss is a static predictor while the engine uses the eval as a leaf function of a search with fixed
  margins (futility `futMinVal`, null move, LMR constants), and also at interior nodes (pruning), which are
  not quiet and are not in the data.
- The eval does not see forks or one-move tactics (pawn push forks, check and capture). The en-prise terms
  are mover-only and linear in piece values.
- 42k games take about 50 minutes on this machine (3 shards, about 4.6 games/s each at 1000 nodes).
- The PST of `hvar` is computed from all pieces at every eval; node-limited matches do not see its cost. Before
  timed tests it must become incremental (with the moves, replacing the material term).
