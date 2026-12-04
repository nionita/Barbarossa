# RFP margins from a model of the eval error by depth

State (2026-12-04): discussion after TUNING-HISTORY 65 and 66 (side chat of the integration session), no experiment
yet. Normal futility pruning is a separate topic, later.

## Starting point

- Reverse futility (`Search.Core.isRevFutil`): a zero window node of remaining depth d <= `epRFutD` (6) fails high
  when `staticScore - epRFutA - epRFutM * d >= beta` (0 + 50 d), plus `epRFutT` (100) when own pieces hang; not in
  tactical or zugzwang positions.
- A cut is wrong only when two things meet: the static eval is too high against the value a depth-d search would
  find, by more than the margin, and beta lies in that gap. The share of positions with error > margin is the
  upper bound of wrong cuts; beta is free and only scales how often the bound is reached, it does not change the
  ranking of margins or evals.
- A margin is therefore a quantile of the error eval - v_d: choosing the risk p (share of nodes where a wrong cut
  is possible) gives the margin m(d) = quantile_(1-p)(eval - v_d). The data can give the shape (by depth, phase,
  eval); the risk p itself is a speed / error trade-off that only a match decides (one overall scale by SPRT).

## Measured on the roots (finding 66 data, `roots\margins.py`)

Test roots with |root score| <= 300 (232k), root score taken as the true value, share with eval - score > 50 d
(RFP) and score - eval > futility margin (normal futility, for later):

| eval | RFP d1 (50) | d2 (100) | d3 (150) | d4 (200) | d5 (250) | d6 (300) |
|---|---|---|---|---|---|---|
| compiled, raw | 18.7% | 6.1% | 2.5% | 1.2% | 0.62% | 0.36% |
| kq 60, raw | 19.7% | 6.4% | 2.6% | 1.2% | 0.65% | 0.38% |
| compiled, calibrated | 25.0% | 7.9% | 2.9% | 1.22% | 0.58% | 0.31% |
| kq 60, calibrated | 24.0% | 7.5% | 2.8% | 1.19% | 0.59% | 0.30% |

Futility (raw), compiled / kq 60: d1 (24) 26.4 / 26.0%, d3 (96) 9.9 / 9.6%, d5 (384) 3.2 / 2.8%, d6 (768) 0.76 /
0.74%.

Readings:
- The root-fitted eval (kq 60, the best of 66) does not make the existing pruning safer: with the margins as they
  are slightly more wrong RFP cuts (its raw eval is steeper), with rescaled margins 1-9% fewer. Not worth a second
  eval. Larger kq: up to twice the wrong RFP cuts at d2 (raw).
- The error depends far more on the depth than on the eval method: at 50 d the risk falls from about 19% at d1 to
  0.4% at d6. A linear margin is far from a constant risk: too tight at small depths, generous at large ones.
- Limits: the root score is the value of the full search (about 10-20 plies, timed games; the `-d` data has no
  depth), not of a depth-d search at an interior node; the tactical and hanging conditions of RFP are not modelled.

## Model of the divergence (user's idea)

The static eval misses tactics (captures, checks, forks, mates). With depth the search finds more of them: fast at
first (a pawn push forking two pieces shows within a ply or two), then slower, because the tactics are limited
(captures, checks, finally material and won / lost). So the error spread grows like a saturating curve:

    sigma(d) = sigma0 + (sigmaInf - sigma0) * (1 - exp(-k d))

- sigma(d): spread, better a tail quantile (2%, 5%) of eval - v_d, per phase and per eval; the tail matters for
  pruning and may saturate faster than the sd (a hanging piece shows at d1, long combinations are rare).
- sigma0 > 0: every search ends in quiescence, so even d1 contains the jump from the static eval to the QS value
  (most of the capture part).
- Alternative to test against it: random-walk growth, sigma ~ sqrt(d) (concave, no limit). Over d = 1 .. 6 both
  look alike; for RFP both say the same: the margin should grow less than linearly.
- What we have: one point, smeared over the final depths of timed searches, on the flat part. It cannot fit three
  parameters; at most it checks sigmaInf.

## Two refinements (user, 2026-12-04)

- sigma0 is not a constant. The jump from the static eval to the QS value depends on the position: how many
  pieces are attacked (both sides: hanging, en prise, attacked) and how open the kings are (checks). It can enter
  later as a factor on sigma0 (or on the whole margin), m(d) = f(position) * g(d). The export of every sample root
  has the matching columns (`ewEnpHanging`, `ewEnpEnPrise`, `ewEnpAttacked`, `ewKingOpen`, ...): a quantile
  regression of eval - v_1 on them gives f. `--perf-scores` starts at depth 1, which already contains QS plus one
  ply; a clean v_0 (QS only) would need a small option in SelfPlay.
- The same risk is not worth the same at every depth. A wrong cut matters only when it changes the root score.
  Near the horizon the cut nodes are many but each covers a small subtree, and their errors are often overwritten:
  the parent has other moves, the line is searched again at the next iteration, minimax damps them. A wrong cut
  with more remaining depth decides about a larger subtree and reaches the root more directly (and with less
  total depth also closer to the root in plies). On the other side the cut saves more there (subtree ~ b^d). So
  the risk p should be a function of d as well: p(d) = p1 * r^(d-1), with r < 1 meaning more caution with depth.
  Only matches can weigh it: the candidate gets two free parameters, the overall scale p1 and the slope r, instead
  of one scale. Remaining depth and distance from the root are different things (in a search of depth 20 a node of
  remaining depth 6 lies at ply 14); a ply term is a later question.

## Experiments

1. Per-depth values: a sample of the test roots (about 50k, all phases), searched by the compiled engine at fixed
   depths d = 0 (QS), 1, 2, 3, 4, 6; store v_0 .. v_6 with the static eval of compiled and kq 60 (deterministic
   perf build, so the values are reproducible). Check first whether SelfPlay can print the score per position and
   depth, otherwise a small option.
2. Quantiles of eval - v_d by depth and phase (the 4 phase bins of 65), fit the curve per phase (saturating
   against sqrt), compare sigmaInf with the deep root point.
3. Margin table m(d, phase) at a constant risk p, p taken as the risk of the current margin at d3 .. d4 (about
   1-3%); compare with 50 d: where the shape differs most.
4. Candidate for matches: the margin from the fitted curve (per phase if the phases differ, which 65 suggests: sd
   121 at full material, 225 in the transition) at the risk p(d) = p1 r^(d-1) (two free parameters, scale and
   slope); screened against S78 (RFP by phase), SPRT at 10+0.1 as search changes.
5. Normal futility (forward, the eval too low; margins 24 << (d-1)): the same data, its own discussion.
