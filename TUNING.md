# Tuning the HCE evaluation - state of 2026-10-17

What was tried and its results: `history/TUNING-HISTORY.md` (summary table and findings 1-39, cited here by number).
The data (raw self-play data, engine games, openings, configs, results) and what it is: `C:\Learn\Data\DATA.md`
(the backup set; derived data in `C:\Learn\Tune\hvar` can be regenerated from it).
The procedure of a tuning round: skill `.claude/skills/on-policy-tuning`; commands and scripts:
BarbarossaTuning (`README.md`, section "On-policy tuning of the HCE").

## Where we stand

State (2026-12-19): the list below is the state of 0.8.0 (branches `scale`, `w5`). The eval of 1.0.0 (move-choice
fits 72 .. 77, the king and threat design 82 .. 85) and its state: the register `SEARCH-IDEAS.md` ("Now", block "Eval")
and `history/TUNING-HISTORY.md`.

- Engine (branch `scale`): HCE with 43 weights (`Struct/Weights.hs`) plus an antisymmetric piece square table
  (`Struct/Pst.hs`, incremental, packed mid/end sums in the position), both from on-policy fits; material and
  the other pure piece-square terms are in the PST (33). Compiled: round 2 (`r2-both`, 34) and the drawishness
  scale `scale-c-lin` (37, about +4 Elo; `epScaleNew = 0` gives the old scaling, neutral config
  `compiled-scale.cfg`).
- Candidate (branch `w5`): weights and PST refitted under the new scaling with the own games and the engine
  games weighted x5 (38): +22.7 +- 6.5 at 10k nodes and +27.3 +- 6.0 timed (8000 games) against `scale`;
  against 6 other engines +25.5 +- 16.4 (paired, gauntlet ug-d), better against each of them.
- Gain of the on-policy tuning: +90 Elo timed against the old eval, +78.6 against `boas` (10+0.1, 31, 32);
  round 2 added little (+7 at 10k nodes), round 3 nothing (36).
- The self-play iteration has converged: rounds 1, 2, 3 gave -1.85%, -0.39%, -0.22% loss on the yardstick
  (36). New information came from a missing variable (drawishness, 37) and from games against other engines (38).
- 2026-12-03, 1.0.0 dev: a refit on 2.3M positions of timed `r100b` games (self-play with time odds, against
  0.8.0 and 16 engines) gives -0.08% test loss for the weights, the PST overfits (40): the eval is still at its
  fixed point. More data of the same kind will not help; new terms or the search must bring the gains.
- 2026-12-03: passed pawns as 44 additive features (review, 41): no better than the compiled term (-0.09% beyond
  the weight refit). Not implemented.
- 2026-12-03: bias tables by source group (42): drawishness again in self-play (known, 37); queen against rook
  overrated by about 75 cp in all groups, as a feature -0.23% test loss (43): below the bar, not implemented.
- 2026-12-03: king safety in the bias tables (44): nothing in self-play beyond drawishness; against other engines
  the attack on the enemy king is underrated (about 12 cp per attacker), 0.1-0.3% at most. No single large
  blind spot left that these descriptors can see.
- 2026-12-03: the king attack as 14 additive features (45): -0.03% added, worse than the compiled `kingSafe` as
  a replacement. Over 41-45: no refinement or new term passes the bar; the next gains are more likely in the
  search.
- 2026-12-03: tangent export of the passed pawn constants (46): the best linear step gains -0.01 .. -0.02%
  with the real eval; the constants are at their optimum. The method works (exact recomputation, `--free`).
- 2026-12-03: the king attack constants as eval parameters (branch `kspar`, identical) and their tangents (47):
  -0.01 .. -0.04%, at their optimum too. Over 41-47 the HCE terms, their shapes and constants are where the data
  wants them; the eval has no lever left that this data and this loss can see.
- 2026-12-03: detune test (48): the passed pawn and king attack constants moved 4 x against their tangent step
  (+0.76% loss) cost -6 Elo at 1000 nodes and -7 at 10k nodes, 2 x costs -5 / -3: the loss does not
  underrate them near the optimum, and the play is even flatter than the loss at 10k nodes. No tuning in play.
- 2026-12-03: piece combinations and piece values by pawns (49, user's idea): -0.14% test / -0.03% selection
  over the weights alone, below the bar; queen + knight no better than queen + bishop, a knight gains about
  10 cp per own pawn over 5 in end games. Not implemented.
- 2026-12-03: coarse weights (king safety, space, passed pawn level) fitted continuously (50): -0.07% test /
  -0.22% selection for all six, below the bar; a finer scale would not bring much.
- 2026-12-03: pawn storm and shelter on the king's files (51): no gain (test +0.09%, selection -0.12%).
- 2026-12-03: threatened pieces of both sides (52, S14): no gain (test 0.000%); the threat idea goes to the
  search (pruning in interior nodes), not to the eval.
- 2026-12-03: headroom test (53): a general model on the residuals gains -1.9% test, but -1.8% of it is a scale of
  the eval by material and phase (drawishness: rook endings, opposite bishops, minor against pawns); additive
  terms have only about -0.25% left. The eval lever on this data is a scale table, not new terms.
- 2026-12-03: scale table (54): material signature, phase and pawn counts reach -0.62% test (additive) to
  -0.85% (phase x pawns cells), as much as any function of the counts (-0.80%); at the lower edge of the bar,
  about +2 Elo. The rest of the scale headroom is pawn structure and the size of the eval.
- 2026-12-03: weight of the engine games (55): x0.3 .. x4 trade self-play against engine games, none better
  than x1; the noise of one candidate on the test half is about +-0.15%.
- 2026-12-03: the scale table in the engine (56, branch `sctab`): -0.87% loss, but -15.6 +- 6.4 Elo at 10k
  nodes. A scale with steps between material classes misleads the search; the loss cannot judge a scale.
  Each part alone loses 4-8 (pawns, pieces, phase x pawns, signatures): no part kept, the table is closed.
- 2026-12-03: eval error at 288k roots of real games (57): no case for more RFP cuts when an opponent
  piece hangs; the +100 with own pieces hanging fits; the error grows 3x from full material to end games.
- 2026-12-03: blind spots against Stockfish 16 (58): 11.7k positions where Barbarossa sees equal and Stockfish
  wins are sharp and unbalanced (exposed kings, passed pawns, imbalances); at equal score a deficit in king
  safety and mobility is worse than the eval says. Next: a fit with the blind set as its own source.
- 2026-12-03: the blind set in a refit (59): the benchmark refit of 40 already cuts the blind loss 8%, with
  the blind set x5 19% for +0.18% on the benchmark (mobility, king threat, king safety up). Configs
  `bsw-fit1`, `bsw-bs5` wait for a screen.
- 2026-12-04: shelter while the enemy has a queen (60, `hv_feat.py --set shelq`; after 58: broken shelters
  in the blind spots only with the attacker's queen on; 51 tested shelter without the gate). Prediction
  before the fit: benchmark test -0.02 .. -0.1% (below the bar), blind test a further 1 .. 4 points below
  the blind refit of 59 at the same blind weight.
  Result: benchmark nothing (test +0.07%, selection -0.10% against 59), blind test -3.0 / -4.2 points
  (x1 / x5); it can replace `ewKingPlaceCent` at equal loss. A blind-spot term: waits for the `bsw`
  gauntlet.
- 2026-12-04: the castle term in shapes (61, `hv_feat.py --set kcq`, user's idea: quadratic in the shelter
  pawns): per corner M * P * (c0 + c1 S + c2 S^2) in place of the linear M * P * S. Prediction before the
  fit: c2 > 0 in the middle game (a full shelter worth more than its pawns), benchmark test -0.01 .. -0.05%
  against 59 x1, below the bar.
  Result: no shape gains (quadratic -0.01%, with a constant -0.00%); c2 < 0 in the middle game (the first
  shelter pawns count more). The linear term stays.
- 2026-12-04: mobility in the enemy king's wing (62, `hv_feat.py --set wmob`, user's idea: safe squares of
  N, B, R, Q on the three files around the enemy king, whole files and the king's half). Prediction before
  the fit: rook and queen weights positive, benchmark test -0.02 .. -0.1% against 59 x1 (below the bar),
  blind test 1 .. 3 points below 59 x1.
  Result: benchmark nothing (+0.05% / -0.03%), blind -1.3 / -1.5 points (x1 / x5); rook and knight
  squares in the king's half count 2-3x. A small blind-spot term, waits for the `bsw` gauntlet as 60.
- 2026-12-04: shelter and wing mobility together, per source group (63; `hv_fit.py --groups`), trained
  without the blind set: 6 middle game weights (open, half-open, king file without shelter pawn; rook and
  knight squares in the king's half, queen squares on the wing) replacing `ewKingPlaceCent`, and all 14
  free. Prediction before the fit: strong opponents (`um*`) test -0.1 .. -0.3% against the refit, self-play
  and the other groups within +-0.05%.
  Result: nothing on the strong opponents (test -0.03% six, +0.12% all 14): the blind gains of 60 and 62
  are a selection effect. Shelter and wing mobility closed for now. The plain refit of 40 helps most
  against strong opponents (-0.48% test) and costs in self-play (+0.24%).
- 2026-12-04: full refit on the roots instead of the leaves (64, user's idea; `uci_data.py --root`, the same
  2.30M searches of the benchmark). Prediction before the fit: the root loss well above the leaf loss (not
  quiet), the refit on roots -1 .. -3% on root test against compiled, mostly by the en prise and threat
  weights; its weights +0.3 .. +1% worse on the leaf test than the leaf refit.
  Result: root test -1.29%, but the root weights are +3.45% worse on the leaves (they absorb the pending
  tactics: king threat, rook on the king's rank, knight mobility flip); the leaf weights lose nothing on
  the roots. Roots are not training data for the weights.
- 2026-12-04: a pruning eval (65, user's idea: one eval for interior nodes, one for leaves): the weights
  fitted on the roots with the root score as the target (`hv_fit -q 1`). Prediction before the fit: the
  spread of root score - eval on root test drops from about 199 cp (compiled) to 180 .. 190 cp; below
  170 a pruning eval would be worth a branch.
  Result: sd 184 -> 174 cp (-6%), but only in the tail of missed captures; the tail that makes a cut
  wrong grows in the pruning zone (P(r < -100) 7.9 -> 8.5%). No pruning eval.
- 2026-12-04: kq of the score target (66, user: the 200 of 65 was never tuned). Calibrated on the training
  roots (sigmoid(score / kq) against the result): kq 105 (offset per source 108; by phase 95 .. 124). Scan of
  the score fit at kq 60, 105, 400, judged by the spread of 65 (independent of kq). Prediction before the fits:
  a smaller kq moves the gain into the pruning zone a little (kq 105: sd there 120 .. 124, P(r < -100) 7.5 ..
  8.2%), kq 400 the opposite; none reaches the bar for a pruning eval branch: in the pruning zone sd <= 115 and
  P(r < -100) <= 6.7% (-15% against compiled 7.9%).
  Result: a larger kq lowers the sd and raises the wrong-cut tail (pruning zone P(r < -100): kq 60 7.5%,
  105 7.9%, 200 8.5%, 400 9.5%); the best (kq 60) is -5%, far from the bar. No pruning eval at any kq.
  Score targets in later fits: `--kq 105` (calibrated).
- 2026-12-04: the blind-spot weights in play (67, `bsw` gauntlet on MEMO, 9000 games against MagicTree, GreKo
  2026, Pluto, Cadence at 10+0.1). Prediction before the runs: bs5 - compiled +5 +- 14.
  Result: -12.5 +- 12.8 paired, head-to-head -16.7 +- 16.6: the blind loss does not turn into Elo. The
  blind-spot terms (60, 62) stay closed, `bsw-fit1` is not played.
- 2026-12-05: drop sweep (68, user's idea: some terms may hold the eval in a local optimum). Each of the 40 HCE
  weights in turn dropped (`hv_fit.py --drop`, its compiled contribution out of the eval), the other weights
  refitted (PST fixed), on the benchmark of 40, against the refit without a drop (test 0.078590). Then the PST
  refit for the most suspicious drops. Prediction (before the fits): no drop lowers the test loss beyond the noise
  (-0.03%); the weights are a smooth fit on fixed features, a drop can only win by less overfitting. Most drops
  cost less than +0.05% (redundant with mobility, PST, other terms), `ewSpace` about +0.02%; the largest costs
  (+0.2% and more) from king threat, king safety, mobility and the passed pawn terms. Gains in play would only
  come from a term whose drop costs nothing (speed) or through new self-play data without the term (the
  on-policy fixed point), not from this sweep.
  Result: no drop gains on both halves (best `ewAdvPawn6` +0.04 / -0.05%); the costs are larger than predicted:
  passed pawn level +4.6% test, king place pawns, rook and knight mobility, king safety +0.7 .. +0.9%, space
  +0.18% (+0.02% with the PST refitted: mostly pawn placement), king threat only +0.02%; the 13 cheapest terms
  together +0.20%. No term holds the weights in a worse optimum; the fixed point of the data needs new data.
- 2026-12-10: new feature candidates by a score test (69, `hv_score.py`: expected gain of a refit without one, it
  matches the real fits). The user's and a GM's ideas (unopposed and candidate pawns, passer distance, low mobility,
  quiet and safe checks, pins, defence, forks, K+P king distance): each set -0.01 .. -0.07% test, the best combination
  with `comb` and `imb` -0.42% +- 0.22, below the bar. K+P endings: 0 rows in the benchmark (dropped on the data path).
  Method (user): ideas known from other engines or human judgement are implemented, fitted and played, then judged
  after an on-policy round, not on the loss alone; so 12 of them (`evcomb`, -0.30% test) played at 10k nodes on
  MEMO: -6.0 +- 5.0 (70; prediction +3 +- 5), closed. With 56 and 67 the third candidate whose loss gain turned into a
  loss in play: the Texel loss does not rank candidates of this size; a move-choice yardstick is under test (register
  block "Move-choice yardstick"). The PST did not overfit in the 0.8.0 fits with 3.5M
  rows of one engine (28): a PST refit needs data of that size.
- 2026-12-10: off-policy positions with own search labels (71): 299k chilo positions labelled by `r100c` at depth 7,
  blended with the result, added to the benchmark: +0.014% +- 0.029 against the plain refit, alone +0.78% worse; no
  phase gains. Closed; the tools (`uci_label.py`, `chilo_sample.py`, `hv_fit --q-src`, `--val-q`) are on
  BarbarossaTuning main.
- 2026-12-10: move-choice yardstick (72): a candidate's eval of the leaves of all legal moves of a root, judged by the
  cross entropy of the teacher's move (the opponents' moves in the `bsw` games, or `r100b`'s own). Against 35 pairs with
  Elo from play it ranks about as well as the Texel loss on the same games (10k Spearman -0.57 / -0.54), better by size
  (Pearson -0.68 / -0.20), and gets the scale table and the blind-spot weights right where Texel was wrong; it misses
  the new scaling and `evcomb`. A second look next to the Texel loss: a candidate that the loss likes and the move
  choice dislikes is suspect (the trade errors show in the capture moves).
- 2026-12-11: HCE weights fitted on Texel + move choice with the own teacher (73): better on both yardsticks of 72 on
  held-out games, but -4.8 +- 5.1 at 10k nodes (prediction +4 +- 6), closed. A yardstick cannot screen a candidate
  fitted to it. The refit of the 40 weights on the benchmark came with both recent losses (70, 73) and was never
  played alone. Stockfish's move as the teacher is in work (register).
- 2026-12-11: where the eval misses what the teachers see (74): a bonus per move class next to the eval gains 3 .. 6%
  of the move-choice loss, 2 .. 4 times what all 80 weights gain; the classes the eval lacks are castling rights and
  king safety in the middle game, king activity toward all pawns in the end game, rook activity, and the PST classes
  (development, centralization, pawn advance). The 63 candidate features of 69 in the move-choice fit (Stockfish
  teacher): held out -1.6% on the move choice and -0.4% on the Texel test at lam 0.3 (weights only -0.35 / -0.03);
  the safe checks carry the move choice, the material terms the Texel loss. A term is written in Haskell only if
  `mcysf-s1` / `mcyq-s1` show that held-out move-choice gains turn into Elo. Castling rights, king activity and rook
  activity as terms (74 c) gain -0.11% together and close none of the class gaps: what the teachers prefer in these
  moves lies beyond the depth-1 leaf (a search prior, not an eval term).
- 2026-12-11: the move-choice shift with Stockfish's move as the teacher, alone on the compiled weights: +8.2 +- 5.0 at
  10k nodes (75; prediction -2 +- 6), the first fitted weight change of 1.0.0 that wins. The Texel test loss called it
  worse (+0.31%), the move choice of the teachers it was not fitted to called it right. The loss of 73 was most likely
  the plain benchmark refit F0's (also in `evcomb`, 70). The shift from the quiet roots alone: -2.0 +- 5.0 (75 b): the
  gain is learned on the roots with captures on the PV. Next: SPRT of the compiled branch `mcysf` against `r100c`,
  the safe checks as a term fitted with the move choice on top of it (`chks-s1-10k`).
- 2026-12-11: the safe checks as a term (11 weights, branch `chks`), fitted with the move choice on top of the
  Stockfish shift: +11.6 +- 5.0 at 10k nodes against `mcysf-s1` (76; prediction +4 +- 6), the first new eval term
  of 1.0.0 that wins. The held-out move choice of the teachers a candidate was not fitted to has now ranked three
  candidates in the order of their Elo, the Texel loss none. Next: the features with a clear weight only, a faster
  term (-5% now), then an SPRT on top of `mcysf`.
- 2026-12-11: the Stockfish shift compiled (`mcysf`) passed its SPRT against `r100c` at 10+0.1: H1 after 2318
  games (75 c; +19.1 +- 10.4 is the size the early stop sets, +8.2 at 10k nodes the better estimate). The
  first eval change of 1.0.0 that passes; merged into rel100 the same day (956b8b5, b098421). The compiled eval is
  now `mcysf-s1`: a neutral config for SelfPlay matches on rel100 builds is `mcysf-s1.cfg`, and the benchmark export
  of 40 (`r100fit`) still holds the `r100c` weights (a fit on it starts from `mcysf-s1.cfg`, `mcy_fit.py --start`,
  or the export is made again with a rel100 build).
- 2026-12-12: the one-feature safe checks term (`chksm`, the mover's own safe check squares) +6.6 +- 5.0 at 10k nodes
  against `mcysf-s1` (76 b); at 10+0.1 against `mcysf` +2.0 +- 4.9 after 10000 games, stopped undecided (76 c, it stays in rel100); a longer step in the Stockfish direction (lam 3) -2.5 +- 5.0
  against lam 1 (75 d): no gain, lam 1 stays. A held-out cross-teacher gain of -0.6% and more won three times, -0.3 ..
  -0.4% twice nothing. The feature sets the Texel loss called too small, screened by the move choice on top of
  `chksm-s1` (77): six of nine pass, five jointly (`j5`: pawn structure, pins and defence, low mobility without the
  queen, threats, forks; 36 features) t1 -0.86, t3 -1.32, as much as the safe checks term; written in Haskell on the
  local branch `mcj5` (speed -18%), 10k match prepared (register). `ewKingThreat` (the enemy pieces next to the own king
  that no enemy pawn defends, not king safety) split by case and piece type: no gain (77 b), the term stays.
- 2026-12-12: `j5` at 10k nodes against `chksm-s1`: **+50.8 +- 5.1** (77 c; prediction +7 +- 7, far too low; the
  base checked = `chksm-s1`), the largest eval gain of 1.0.0 at fixed nodes, from terms the Texel loss called too
  small one by one. At 10+0.1 (compiled, `mcj5c`, -18% speed) against `chksm`: H1 after 1986 games, +22.1 +- 11.2
  (77 d; prediction +20 +- 12 right). Merged into rel100 2026-12-12 (with `chksm`); next speed work and the reduction.
- 2026-12-14: the PST fitted with the move choice (78; 604k roots, Stockfish teacher, HCE fixed): no held-out gain at
  any lam (t1 / t3 +0.05 / +0.03 at lam 1, expected -0.5 .. -1.5), converged, halves agree; even almost pure move
  choice gains little. The PST-like class gaps of 74 a are move knowledge beyond the leaf, not square values. Closed.
- 2026-12-14: the king-side sets of 51, 60 .. 63 (`storm`, `shelq`, `kcq`, `wmob`, together `kshw`) with the move choice
  (79): no set gains held out (t1 +0.04 .. +0.10 at lam 1), only the Texel loss on the Stockfish games again. Closed.
- 2026-12-14: the drop sweep with the move choice (80): `ewAdvPawn5` the only term the move choice would drop (t3 -0.18,
  t1 -0.06 at the edge, Texel test +0.18); eight small terms removable one at a time, not together. No match yet.
- 2026-12-16: `simp9` (81), the nine small terms removed and the rest refitted: +3.2% nodes/s, yardsticks within
  0.2%, but -14.1 +- 9.4 Elo at 10+0.1 (H0, [-3, 2]): the fit's held-out losses do not bound the Elo of a drop. Rejected. Split at 10k nodes: the removal alone -10.9,
  with the refit -14.1: the nine terms together carry about 11 Elo. Simplification closed.
- Search: the futility margins (`epFutil1 .. 6`, 24 << (d-1)) are a local optimum, all 5 tested directions
  lose (35).

## Method that works: on-policy tuning

1. The compiled engine plays itself (`SelfPlay --data`, neutral config, 10k-50k nodes per move) and other
   engines (fastchess gauntlet, `run_uci_games.ps1`, Barbarossa with `-d`, joined by `uci_data.py`); every
   evaluated leaf of a move is stored with the real game result.
2. `TuneSGD -X` exports the eval decomposition (exactly linear in the weights, the compiled PST in `const`);
   `hv_fit.py` fits the HCE weights and PST corrections jointly (Texel loss, q = 0, k fixed at the baseline,
   ridge prior on the PST chosen on held-out games); every data source (self-play round, opponent) gets its own
   offset and k (`--sources`, `--source-k`), engine games a higher weight (`--weight`).
3. Yardstick: loss of each candidate's real eval on held-out games (self-play and engine games); then
   node-limited matches (1000 and 10k nodes), timed games and gauntlets; compile in with identity checks.

## General knowledge

- The labels must be our own results: positions of our games (own search, own leaves) with the real results.
  Every source with foreign labels improved the loss and lost in play: another engine's PV leaves (13, 25),
  Stockfish labels (16, 17), adjudicated results of own games (26). Positions from games against other engines
  are fine (our leaves, real results): they hold information the self-play games do not have (38).
- The loss form hardly matters: q = 0 (result only) is best (15, 18). With free HCE weights the eval scale and
  k are degenerate: fix k at the baseline. Sources of different strength or predictability need their own
  offset and k, else the fit bends the eval to explain the opponents (38: k 105 .. 185 between opponents).
- Loss and strength: the yardstick ranks candidates well but has an offset: about -0.8 .. -1% of loss is
  needed before a candidate gains in play (29, 34, 36). Loss decreases in weakly determined directions do not
  buy strength (11); loss increases do cost it (10, 20). The engine-game yardsticks predicted a gain for a
  refit that did not play better (r4, 38): the matches decide.
- A loss gain is not always a strength gain, even beyond the yardstick offset: a feature can predict the result
  without being a good lever for move choice (the strong 50 moves scale, 37).
- Keep the cp scale of the middle game unchanged with every eval change (factors 1 in normal positions): the
  margins and other cp constants of the search depend on it (normalization error: -12.8 Elo, 37).
- Drawishness (pawns of the stronger side, opposite bishops, one wing, R v R, Q v Q) is a hidden variable of the
  linear HCE: a fitted scale of the whole eval gains 2% loss, +10.6 Elo at 10k nodes, +3.7 timed (37).
- Capacity: the linear HCE + PST (about 820 parameters) can only learn an average; weighting the engine games
  x5 (26% of the loss) gave +22.7 (timed +27.3), x15 (51%) only +9.9, x1 (6%) nothing (38). Richer knowledge needs new terms.
- Weaker opponents give less informative data (their errors decide the results, few positions under
  pressure); stronger ones expose our blind spots (38).
- The compiled weights are not in a flat region: random changes of +-1 or 10% cost 10-16 Elo (20). Sensitive
  are material and passed pawns (10).
- The PST helps only when fitted jointly with the HCE weights; alone it takes over the material values (28).
- Gains grow with search depth: test candidates at 10k nodes and more, not only at 1000 (29, 30, 34, 37).
- Deeper games are more predictable: k 148 on 50k-node data against 163 on 10k-node data, same eval (36).
- Data volume: round 1 gained about 0.33% loss per doubling of the data (34); at the fixed point more own data
  gives nothing (36).
- Eval scale and search: the margins are in cp, tuning changes the eval scale (pawn 89 cp middle game, 130
  end game against 100 / 100), so the risk of fixed margins moves with every eval change. Equal risk per depth
  does not predict strength; the transition phase needs the largest margins (35).
- Speed: an eval change must be measured in nodes/s (idle PC, alternating order, several rounds); a list
  based `drawScale` cost 3% and showed in timed games (37).
- Costs: 1000 nodes 20k games +-4.5 Elo; 10k nodes 8000 games +-6.3 (about 3 hours on this PC with 2 shards,
  35 minutes on MEMO with 4); 50k nodes 400 games +-27 (MEMO, 55 minutes); timed 10+0.1 2000 games +-12.5, 8000
  games +-5.7 (MEMO, 12 hours); gauntlet 4800 games against 6 engines about 7 hours (MEMO, 6 in parallel).

## Problems

- The eval does not see forks or one-move tactics (pawn push forks, check and capture). The en-prise terms
  are mover-only and linear in piece values.
- The loss is a static predictor while the engine uses the eval as a leaf function of a search with fixed
  margins (futility, null move, LMR) and at interior nodes (pruning), which are not quiet and not in the data.
- Self-play shares its blind spots: positions where a misjudgment of the eval could be exploited are not
  reached when both sides misjudge them the same way (games against other engines help, 38).
- Small differences (a few Elo) need tens of thousands of games, at depth very expensive.
- Some engines are unusable as opponents: Luna (an illegal move, illegal PVs), Zurichess (illegal promotions with
  upper case pieces); fastchess warns about many harmless PVs after repetitions (Tantabus, Supernova, Weiawaga).

## Ideas to try

1. Eval simplification (branch `esimp`, 39): the centre attacks of pawns, knights and king are in the PST
   (40 weights, +6.6 at 10k nodes against w5); `ewKingPlaceCent` could become a simpler shelter feature plus
   PST. Then the next refit with the engine data of ug-d (w5 and scale against the stronger opponents).
2. More and better engine data: gauntlets against stronger opponents, a weight per opponent by strength in the
   fit (`hv_fit.py --weight 'GreKo|Supernova=10;...'`), enough games of each strong opponent before giving it
   a high weight.
   2026-11-30 (user: data on MEMO while new eval features are developed, then train and play): first source self
   play with time odds (`Eval/TUNING-REVIEW.md` 5), run `sp-odds-a` on MEMO: `r100a` 10+0.1 against `r100a` 20+0.2,
   5000 games, both sides write data (`-d`, normal build: the fast flavour writes no leaf), joined per side by
   `uci_data.py` (names `r100a`, `r100a-t2`), each its own source (offset, k). `run_uci_games.ps1 -SelfOnly -Tc2`
   (BarbarossaTuning 1b12e25). Smoke on mini (32 games): the weaker side 25-34%, depth 9.5 against 11.4, 0.22 against
   0.44 s per move, about 57 rows per game and side, all games matched, no time losses. Expected: the weaker side
   25-35%. Next sources: strong engines (2800-2900), first smoke tests here for illegal moves and time losses.
   2026-11-30 smoke on mini, `r100a` 10+0.1 hash 16, 16 games each, openings 6001-6008, no adjudication: all seven
   engines of 2026-11-23 clean (UCI, no illegal move, no time loss, no disconnect; only harmless PV warnings after
   repetition or the 50 moves rule: MagicTree, Dumb, Pluto). Opponent's score: Qapla 0.4.0 87.5%, Dumb 2.3 84.4%,
   MagicTree 3.5 68.8%, byte-knight 4.0.0 68.8%, GreKo 2026.11 62.5%, Pluto 1.0.1 62.5%, Cadence 0.6.0 37.5% (+-150
   Elo each). For data (Barbarossa 20-40%): MagicTree, byte-knight, GreKo, Pluto at equal time; Qapla and Dumb with
   time odds for Barbarossa; Cadence too weak alone. Options: Threads=1 where present, Hash 16 (Pluto default 255).
3. New eval terms (the capacity of the linear HCE is the limit, 38):
   a) bias tables (`hv_bias.py`) on the engine games, separately for strong and weak opponents: descriptors
      with a bias against the strong ones but not in self-play are our blind spots;
   b) score test of candidate features (gradient of the loss at weight 0, no refit), computed in Python:
      doubled pawns, connected / protected passers, king distance to passers and the square rule, pawn
      majorities, knight outposts, rook on the 7th, trapped pieces, bishop vs knight by pawn count, threats
      against the side not to move, simplified en-prise (number of own attacked pieces), fork patterns,
      nonlinear king attack; remaining drawish endings of the material signature (rook vs minor, Q v R, 37);
   c) headroom of a general model on the residuals (gradient boosting, small network on piece-square
      inputs): an upper bound of what new features can give, and where;
   d) before fitting new terms, a symmetry test of the eval implementation: eval(p) = eval(colour flip of p)
      for all positions of a data set (flipped FENs exported with `TuneSGD -X`, eval columns compared); every
      new term must pass it;
   e) data augmentation by the file mirror (a <-> h), exact only without castling rights: it adds no new results,
      only the prior "the position is worth the same mirrored"; it may help rare PST squares and rare patterns
      of new terms (validation unmirrored; worth it only if the yardsticks improve). The colour flip adds
      nothing (the eval is colour symmetric by construction).
   Implement only the winners in Haskell (each costs speed), fit, match.
4. Off-policy positions, lower priority: middle game positions of other engines' games (chilo-g4) as start
   positions of our self-play; TD(lambda) / TDLeaf targets from the .meta root scores.
5. Search after the next eval change: repeat the margin measurement (`hv_margins.py --quiet-rest
   --by-phase`), margins in eval units (pawn value of the phase), phase dependent margins; always confirmed
   by matches at depth.
6. Remaining terms that are partly piece-square: `ewAdvPawn5/6` (non passed pawns), `ewKingPlaceCent`
   (opponent material, queens, pawn shelter).
7. A longer time control test (60+1) of the current engine against `boas`.
8. Root positions as a source of their own (user, 2026-12-03). Earlier Texel attempts with root positions, also
   quiet ones, failed for Barbarossa, which is why the QS leaves became the data (as in most engines). Finding 57 says
   the same on the 1.0.0 roots: the threat features add nothing linear, the quiet roots give what the leaves give.
   Still worth one try: the roots (or only the quiet ones) mixed in as their own source (offset, k), with the game
   result joined, or the root score as target, so the eval may learn to look a little forward (the score comes from
   a search). Data: `root_positions.py` (the result is a placeholder 1 until joined), `C:\Learn\Tune\roots`.
   Yardstick and bar as always: the test loss on the leaves of the other sources must not get worse.
9. A ring eval (user, 2026-12-19, finding 86): pieces and their attacks counted on distance rings around both kings,
   the centre and by rank, instead of hand-shaped terms; easy to compute, general. As a replacement of the 46 HCE
   weights (PST kept) it takes back 58% of their part, on top of the full eval nothing. Open: which HCE groups the
   rings replace (partial replacement fits), the missing blocks (pawn structure, passers on rings, hanging pieces),
   products of king terms for the nonlinear king safety, a ridge for the block, the PST refitted with it.
   Design of a one-pass implementation: `Eval/RING-EVAL-DESIGN.md`. Pure rings with passers and king products:
   +4.4% test loss against the compiled eval (73% of the HCE's part); with pawn cells and passer extensions
   (`ring3`) +2.7% (83%); with bishop pair, threats and safe mobility (`ring4`) +1.3% (92%).
   Built and timed since (2026-12-20 .. 22): -86 against `r100f`, then move-choice fits of all ring weights +42 and +28
   (S102 .. S104): state in the register `SEARCH-IDEAS.md`, "Now".
