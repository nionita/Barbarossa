---
name: eval-term-test
description: How to refine an existing term of Barbarossa's HCE or add a new one - choosing the term (eval reviews, bias tables, score test), testing it in Python on the exported positions before any Haskell, fitting it on top of the compiled eval, the bar a loss gain must pass, implementing the winner, the checks (identity, symmetry, perft, speed), the matches (10k nodes, SPRT on MEMO) and where results are recorded. Use it whenever an eval term is proposed, refined, screened, fitted, implemented or judged - passed pawns, king attack, safe checks, pawn shelter, forks, the tangent export of hidden eval constants - even if the user only says "let's improve the eval" or names a term.
---

# Testing an eval term (Barbarossa)

Why this order: the self-play refits converged (`history/TUNING-HISTORY.md` 34, 36) and a refit on 2.3M positions of
timed 1.0.0 games moved the loss by -0.08% (40): the eval is at the fixed point of its features. Gains must come from
features the fit cannot reach yet. Each term costs speed and a match costs hours, so a term is tested on data first
and only the winners are written in Haskell. The general method of the fits: skill `on-policy-tuning`, `TUNING.md`.

## 1. Choose 1-2 terms

- Proposals from reading the code (2026-11-14), on rel100: `Eval/EVAL-REVIEW-EXISTING.md` (refine: passed pawns,
  king attack), `Eval/EVAL-REVIEW-MISSING.md` (new: safe checks, pawn shelter and storm), `Eval/FORK-TERMS.md` (pawn
  push forks), `Eval/TUNING-REVIEW.md` (1: tangent export of the hidden constants; 6: screening). Older list:
  `TUNING.md` "Ideas to try" 3.
- Refine before adding: a refined term replaces a hand-set shape by features the fit can weigh.
- Done: passed pawns (41, no gain); bias tables by source group (42); imbalances (43, -0.23%, below the bar);
  king safety bias tables (44); king attack features (45, no gain, worse than `kingSafe` as replacement).
  Tangent export of the passed pawn constants (46, at their optimum): `hv_feat.py --set ptan` writes
  d(column)/d(constant), `hv_fit.py --free 't_.*[.]end'` fits only those, step = weight / compiled
  weight; yardstick on the `eval` column of `TuneSGD -X -c` (its feature columns ignore config eval
  parameters). Finding 69 (score test): pawn structure (unopposed, candidate passers), low mobility,
  checks, pins, forks: each -0.01 .. -0.07%, with `comb` and `imb` -0.42% test; K+P endings are missing in the data.
  Left from the reviews: forks (the safe checks: 76, below; pawn shelter: 51).
  King attack constants: eval parameters on the local branch `kspar`, tangents (`--set
  kstan`, 47): at their optimum. A hidden constant becomes a parameter on a branch first (identity:
  export byte identical, perf nodes), then the tangent fit, then the yardstick on the `eval` column.
  Detune test (48): the loss is a fair guide in play near the optimum (8 .. 15 Elo per 1%). Piece
  combinations and piece values by pawns (`--set comb`, 49): -0.14%, below the bar. Coarse weights at a
  finer scale (50): -0.07%. Pawn storm and shelter (`--set storm`, 51): no gain. Threatened pieces of
  both sides (`--set threat`, 52): no gain; threats belong to the search (pruning), not the eval.
  Headroom (`hv_headroom.py`, 53): additive terms have about -0.25% left on this data, below the bar;
  the -1.8% scale (drawishness by material) is the lever. Run it again on new data before new terms.
  Move choice (72 .. 76): the HCE weights fitted to Stockfish's move won (75, merged), the safe checks as a
  term fitted the same way won at 10k nodes (76; one of its 11 features, the mover's own safe check squares,
  carries it: drop-one fits). Castling rights, king and rook activity as terms: -0.11% together (74 c).
  The sets Texel called too small, judged by the move choice (77): pins, low mobility, pawn structure, threats,
  forks pass jointly (`j5`, as large as the safe checks), passed pawns too but spread over 44 features; king
  attack and the tangents of the hidden constants fail.
- Bias tables: run `hv_bias.py` per group of sources (self-play, stronger, even, ahead; hard links of the
  export files per group), otherwise the k of the opponents poses as a bias; below about 100k validation rows
  a group's gains of +-1% are noise. Its descriptors cover material and pawn structure; `--king` adds king
  safety (shelter, open files, attackers, safe checks, queens; finding 44). Judge a descriptor in the joint
  model (`--joint`): alone it may stand in for drawishness.
- Let the data rank them: bias tables (`hv_bias.py`) by a descriptor of the term, split by source (an error against
  strong opponents but not in self-play is a blind spot), and the score test (section 3).
- Say before testing which term, which features, and what loss gain you expect.

## 2. Data and prior

- Benchmark: the export of the 1.0.0 games, `C:\Learn\Tune\r100fit` (`prep\` per source with shard s4 held out,
  `exp-train`, `exp-val`; val files `a_*` = selection, `b_*` = test, because `hv_fit.py` splits the sorted val files
  in halves). Sources in `C:\Learn\Tune\hvar\ugdata`, list in `C:\Learn\Data\DATA.md`; finding 40 has the commands.
- The compiled eval is the prior: the export holds it, the fit learns corrections (weights free from their compiled
  values, PST ridge centred on them, new features from 0). After a term is compiled in, export again with the new
  build: the next test starts from the new prior.
- Fit with an offset and k per source: `--sources '^(?:[ab]_)?(.+?)-(?:tr|va)-' --source-k`.

## 3. Test in Python, no Haskell

- The feature harness `hv_feat.py` (BarbarossaTuning) computes candidate features from the FEN of every exported
  row (python-chess, the engine's passed pawn and attack definitions), mover minus other like the eval's columns,
  and writes the exports with the new columns and `weights.csv` extended at 0; `hv_fit.py` fits them from 0, mid
  and end. A new term is a new set in it (`SETS`). First check that it sees positions as the engine does:
  `hv_feat.py --set <set> --src exp-val --check <compiled column> --limit 3000` (passed pawns: 0 differences).
  Then `hv_feat.py --set <set> --src exp-train --out exp-<set>-train` (and val), and
  `hv_fit.py --train exp-<set>-train --val exp-<set>-val --out fit-<set> --models hce,hce-tuned` with the
  source options of section 2: once added, once with `--drop <old weight>` (finding 41).
- Refining an existing term: `hv_fit.py --drop <weight>` takes its compiled contribution out of the eval; the refined
  features go in as new columns (finding 39 used `--drop` this way).
- Score test (`hv_score.py`, finding 69; first screen for any new term, about 75 s for 60 features): the gradient
  of the loss at weight 0 ranks many candidates in one pass, without a refit. A feature
  that is nearly a combination of existing ones (or of the PST) looks big and gains nothing: rank by the expected
  gain after a refit, `g' S^-1 g / 2` with the Schur complement `S` (`TUNING-REVIEW.md` 6).
- Shapes (thresholds, distances, tables) are scanned as a few variants, chosen on the selection loss. Values of
  linear features are not guessed: the fit gives them.
- Fit weights and new features with the PST fixed (`--models hce,hce-tuned`); the PST overfits on this data (40:
  1.6M training rows of 22 mixed sources, best ridge at the edge of the grid). The 0.8.0 joint fit did not (28: 3.5M
  rows of one engine's self-play; 36: 2.0M, no overfit but no gain). A PST refit in the next loop needs about 3.5M+
  rows, or a stronger ridge than the grid of 40 (user, 2026-12-10).

## 4. The bar

- Report the test loss against the compiled eval with the selection loss beside it; the two halves differ by
  0.1-0.2% from noise alone (40). Interval by game blocks: `hv_cand_eval.py`.
- A gain in play needs about -0.8 .. -1% test loss (yardstick offset, finding 29): the drawishness scale gave -2.0%
  and +4 Elo timed (37), the engine games x5 -2.2 .. -2.8% and +27 (38). Below the bar: record, do not implement.
- Below the bar is enough to reject an exotic idea with no or a weak signal. An idea that works in other engines or
  comes from human judgement may still be implemented, fitted and played (user, 2026-12-10): the loss is measured
  on PV leaves of an engine without the term (rare, large errors average away; the term changes which positions
  the search reaches), so judge it by a match and by an on-policy round (data with the term compiled, refit: do
  the new weights move further in the same direction, does the gain grow), before rejecting it (first: `evcomb`,
  finding 69's features).
- Move choice of other teachers (2026-12-11, findings 75, 76; register "Move-choice yardstick"): candidates
  fitted on Texel + the move choice of Stockfish's move (BarbarossaTuning branch `mcy`, `mcy_fit.py`, `--start
  <compiled cfg> --free <term>`) won at 10k nodes and timed although the Texel test loss called them worse
  (+0.31% and +0.09%). For them the bar is not the Texel loss but the held-out move choice of the teachers they
  were not fitted to (bsw t1, t3), which ranked all three such candidates right; screen a term there, then drop
  features by drop-one fits before writing it in Haskell.
  Free only the new term's weights in such a fit, the compiled ones fixed (finding 85, 2026-12-18): per-piece
  mobility fitted with the old mobility weights free passed Y2 but lost -9.7 at 10k nodes; the new weights alone
  played +1.3, the drift of the freed old weights (queen mobility end 26 -> 7) cost about 11 Elo, unseen by the
  held-out move choice. A refit of compiled weights is a candidate of its own and is played on its own.
  Exception: a whole table set that had only Texel weights (the ring eval) gains from a move-choice fit with all its
  weights free (S103 +42, S104 +28, 2026-12-21); give such a fit a ridge (`--htau 2`), neutral in play (S105).
  On the ring eval the held-out move choice promises too little: -0.14 .. -0.46 points gave +9.7 (S108), 7 new terms with
  -0.75% at -3.5% nodes/s gave +14.4 timed (S109). There a cheap term with a held-out gain under 1% is worth a match.
- The Texel bar is necessary, not sufficient, for Texel fits: a scale table by material (54, -0.87%) lost -15.6 +-
  6.4 at 10k nodes (56). A multiplicative scale with steps between material classes misleads the search; judge a
  scale only by matches, part by part (a switch per part). The weight of the engine games: x1 (55); a candidate's
  noise about +-0.15%.

## 5. Implement the winner

- On a feature branch from rel100 (identity = branch name, `AGENTS.md`); weights in `Struct/Weights.hs` with the
  fitted values (`scripts/config_to_weights.py`), the term in `Eval/Core.hs`, linear in its weight (the export must
  stay linear: `TuneSGD -X` reports "Term sum not linear").
- Checks: `TuneSGD -X` of the new build gives the Python model's eval on the benchmark positions; symmetry
  eval(p) = eval(colour flip of p) on a data set (`TUNING.md` 3 d); perft (`AGENTS.md`); speed with the
  deterministic perf build (`PROFILING.md`; 1-2% accepted while exploring, optimised before a release).
- A term that wins at 10k nodes but costs more than a few % nodes/s loses at a time control (family B: +20.6 at 10k,
  -12.8% speed, -15.7 at 10+0.1, S98). Measure the speed per part first (a switch per part), then make the costly parts
  cheaper in one of two directions (the user, 2026-12-19): less precise but faster (drop a part whose loss per % of
  speed is poor, count from bitboards instead of per piece, compute from the few targets instead of the many
  attackers: family B's x-rays as `pinsR` / `pinsB`), or keep values in the position that change less often than the
  eval is called (`posLazy` attack slices; per-move incremental state), so the eval only reads them. Each form is its
  own branch, checked and benched on its own.

## 6. Matches and records

- Prediction before every match, in the register (`SEARCH-IDEAS.md` on rel100, skill `search-idea-test`).
- First SelfPlay at 10k nodes against the compiled engine (`on-policy-tuning` 4: gains show more at depth), then an
  SPRT on MEMO at 10+0.1 (eval changes; skill `match-runs`), gain bounds [0, 5].
  The 10k match does not price speed and overstates small gains: a 10k gain under about +10 is no reason for an SPRT
  (`chksm` +6.6 gave +2.0, `cke` +7.8 gave -6.8, S100); a costly term needs its speed measured first (S98).
- Records: a finding in `history/TUNING-HISTORY.md` (data, features, fit numbers, matches; a summary row), the state
  and the idea list in `TUNING.md`, the match in the register; a term below the bar is a finding too (what was tried).

The source of this skill is `.claude/skills/eval-term-test` on rel100; the copy in `~/.claude/skills/eval-term-test` makes
it available on all branches. Change both.
