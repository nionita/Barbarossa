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

## Stand pat: two tails, not one spread (2026-12-04)

Every search value rests on QS leaves, and QS lets the side to move stand pat: it takes the captures that help it
and keeps the static eval otherwise; threats against it are never searched. So the error e_d = static - v_d is
one sided at each step:

| tail | meaning | first visible | matters for |
|---|---|---|---|
| v_d > static (eval too low) | own captures and threats of the side to move | d0: v0 >= static (except in check) | normal futility |
| v_d < static (eval too high) | the opponent's captures and threats | d1: the opponent needs a move | RFP |

- sigma0 is two numbers: for RFP the curve starts at d1 (the first answer of the opponent; v0 is 0 in this
  tail by construction), for futility at d0. Fit two quantile curves, q_hi(d) of static - v_d (RFP) and q_lo(d)
  of v_d - static (futility), not one symmetric spread; the sd of 65 and 66 mixed them, and their gains were in
  the futility tail. This is also a reason why the futility margins need not be the mirror of the RFP margins
  (user's suspicion: they cannot be symmetric).
- Odd and even depths: the side that stands pat at the leaves alternates. At odd d it is the opponent (our
  threats of the last move stay unanswered: v_d pessimistic for us, static - v_d larger), at even d it is us.
  Fit per parity or with a parity term, else the zigzag goes into the noise. RFP at depth d is judged against a
  depth d search with the same bias, so the measurement stays consistent; a smooth margin averages over it.
- The position factor of sigma0 splits by side: the RFP tail by own pieces attacked or hanging and the own king
  open (the +100 `epRFutT` with own pieces hanging is a crude form of it), the futility tail by the opponent's
  attacked pieces and king. Finding 57 (no support for cutting more when an opponent piece hangs) fits: that
  feature belongs to the other tail.

## In check (user, 2026-12-04)

- RFP is optimistic (the side to move is assumed to be fine): in check it is off (`isRevFutil`: `tacticalPos`),
  as is the null move. Right: being in check is bad for the side to move, the static eval does not see it.
- Normal futility is pessimistic (the eval is so bad that only captures could save the node): in check it is
  on (`isPruneFutil` has no check condition). Captures, checks and passed pawn moves are never pruned
  (`canPruneMove`), so only quiet evasions go; in a zero window node all of them, and the node fails low when
  every legal move was pruned (stalemate checked). The user's argument: being in check makes the position worse
  than the static eval, so the futility pruning should stay allowed. A cut is wrong when a quiet evasion reaches
  static + margin; the risk is an evasion that gains (an interposition with an attack, a king move to safety
  with a counter threat), not seen by the static eval either. To measure: q_lo(d) on the roots in check against
  the others (in check v0 can be below the static eval: QS searches the evasions, no stand pat).

## Experiments

1. Per-depth values: a sample of the test roots (about 50k, all phases), searched by the compiled engine at fixed
   depths d = 0 (QS), 1, 2, 3, 4, 6; store v_0 .. v_6 with the static eval of compiled and kq 60 (deterministic
   perf build, so the values are reproducible). Check first whether SelfPlay can print the score per position and
   depth, otherwise a small option.
   Done 2026-12-04: `C:\Learn\Tune\roots\depth` (`sample.py`, `join.py`, `values.csv`): 50,000 roots drawn
   at random from the root test (41.8k with |score| <= 300), deterministic perf build of rel100 (`SelfPlay -P
   --perf-scores`, d 1 .. 10, 4 processes, 70 min); v0 by `--perf-qs` (branch `pscqs`, local, a2d6311, -d 1).
   Columns: the sample (fen, root score, result, phase, source, compiled eval, eval of the kq 60 fit), stat, v0 ..
   v10 (side to move), check (3,852 in check). Checks: stat = export eval within 2 cp except 9 endgames with
   special knowledge (KRK, KNNK); v0 < stat only in check (and 4 others); v1 differs between the depth 10 run and
   the v0 run in 918 roots (1.8%, median 24 cp): the hash carries over between positions, the values hold for
   this file and order. 1006 fens end the board part with `/` (accepted by the engine, python-chess needs it cut).
2. Quantiles of eval - v_d by depth and phase (the 4 phase bins of 65), fit the curve per phase (saturating
   against sqrt), compare sigmaInf with the deep root point.
   Prediction (2026-12-04, before the fits; roots with |root score| <= 300, not in check, the 9 special endgames
   out; q_hi(d) = 98% quantile of stat - v_d, the RFP tail; q_lo(d) = 98% quantile of v_d - stat, the futility
   tail): (a) compiled q_hi: d1 120 .. 180 cp, d6 200 .. 280, d10 220 .. 320, the ratio d10 / d1 1.5 .. 2.2 (a
   linear margin grows 10x); (b) the saturating curve fits at least as well as sqrt(d); (c) odd depths above the
   mean of their even neighbours by 5 .. 20%; (d) q_lo above q_hi by 20 .. 50% at d1 .. d3 (asymmetric); (e) the
   kq 60 eval within +-5% of compiled at every depth; (f) by phase q_hi largest at 64 .. 191, smallest at full
   material.
   Result (`roots\depth\curves.py`, `curves.txt`; 39,008 roots): compiled q_hi d1 .. d10: 60, 79, 92, 104, 108,
   116, 124, 132, 136, 144, the root score 152. sqrt fits as well as the saturating curve (rmse 1.8 against 2.2
   cp; 27 + 37 sqrt(d)); the saturating fit has k 0.15 and sigmaInf 170, above the deep point: no saturation
   visible up to d10. No parity effect (odd against even neighbours -2 .. +5%, parity term -2 cp). Risk of the
   current margin, P(stat - v_d > 50 d): d1 2.73%, d2 1.05%, d3 0.65%, d4 0.32%, d5 0.22%, d6 0.13%, d10 0.03%: a
   factor 20 from d1 to d6. Margins at the constant risk 0.48% (the mean of d3, d4): d1 .. d6 120, 148, 168, 180,
   184, 194 (now 50 .. 300): 2.4x at d1, equal at d3, 0.65x at d6; about 70 + 50 sqrt(d). By phase (d1 .. d6 at
   that risk): >= 192 128 .. 188, 128-191 118 .. 202, 64-127 139 .. 215, < 64 104 .. 176: the middle game
   (64 .. 191) needs about +10%, the end game (< 64) about -10%. The kq 60 eval is worse at small depths (q_hi d1
   71, +18%; risk of 50 d at d1 4.45% against 2.73%), equal from d5. q_lo is flat at about 450 from d0 (456) to
   d10 (447): the roots carry captures pending for the side to move, QS takes them all at d0. Futility never
   prunes captures (`canPruneMove`), so v_d is the wrong reference for it: its tail needs the best quiet move
   (`SelfPlay --perf-quiet`).
   Prediction: (a) wrong, the levels are half (d1 60, d6 116, d10 144), the ratio d10 / d1 2.4 just above; (b)
   wrong, sqrt fits as well; (c) wrong, no parity; (d) the direction right, the measure not meaningful for
   futility; (e) wrong at small depths (+18% at d1); (f) half right: largest at 64 .. 191, but smallest in the end
   game, not at full material. Finding 57 (errors largest in end games) holds only with the decided positions:
   with |score| > 300 included, P(stat - score > 100) is 13.1% for phase < 64; in the pruning zone 4.7%, as at
   full material. So `rfpph` b (mid 35, end 70; S78 +3.3 +- 5.0) raises the margin where the data asks for less.
   Readings: the eval for interior nodes stays the compiled one (the root fit is worse where RFP cuts most). The
   linear margin is far from a constant risk: too tight at d1 (risk 2.7%), too wide from d4. The margin should
   grow like sqrt(d) (no saturation within d <= 10, so the user's saturating model and sqrt agree here), plus a
   phase factor (middle game more, end game less). The risk itself is an upper bound (beta must lie in the gap),
   and the +100 with own pieces hanging is not modelled: the overall scale and the slope of the risk with depth
   (p1, r) are for the matches.
3. Margin table m(d, phase) at a constant risk p, p taken as the risk of the current margin at d3 .. d4 (about
   1-3%); compare with 50 d: where the shape differs most.
4. Candidate for matches: the margin from the fitted curve (per phase if the phases differ, which 65 suggests: sd
   121 at full material, 225 in the transition) at the risk p(d) = p1 r^(d-1) (two free parameters, scale and
   slope); screened against S78 (RFP by phase), SPRT at 10+0.1 as search changes.
   Played (S79, 2026-12-04): linear approximations of constant risk, a 100 + 15 d, b 60 + 25 d against 50 d at
   10k nodes: a -10.5 +- 5.0, b -4.0 +- 5.0 (perf nodes +10.0%, +5.1%). With S78 about -1 Elo per +1% nodes: the
   risk at small depths is cheap, the nodes there are many. The model gives the shape of the error, not the
   target: a margin may go below 50 d where the curve is below (from d4), it may not go above it at d1, d2.
   Played (S81, 2026-12-05), one end at a time (branch `rfptab`, a margin per depth): L 115, 130 at d1, d2 -13.2
   +- 5.0 (+10.8% nodes), H 160, 175, 190 at d4 .. d6 -2.0 +- 5.0 (+0.4%). The d1, d2 side explains S79; going
   below 50 d from d4 gains nothing (and more risk there costs little or nothing, as experiment 6 found).
   Played (S82, 2026-12-05), the other direction at d1, d2: RFP 35, 75 +6.2 +- 5.0 (-3.8% nodes), futility 16, 32
   +3.0 +- 5.0 (-3.1%). The d1, d2 margins act by their nodes in both directions; narrower ones gain at 10k.
5. Normal futility (forward, the eval too low; margins 24 << (d-1)): the same data with v0 (`SelfPlay
   --perf-qs`, branch `pscqs`), q_lo(d) from d0, roots in check apart; its own discussion.
   Done before in finding 35 (2026-10, 5k quiet positions of self-play, `--perf-quiet`, `hv_margins.py`): harmful
   cuts at the current margins d1 14.4%, d2 8.9%, d3 5.0%, d4 2.4%, d5 1.1%, d6 0.25%; five margin directions at
   50k nodes all negative (100-400 games each, +-27 .. 55): the margins a local optimum, equal risk no predictor.
   Repeated 2026-12-04 on the 50k roots (`roots\depth\quiet-<c>.csv`, `SelfPlay -P --perf-quiet -d 6`, rel100
   perf build): per root and d the best value of the prunable quiet moves Q_d and of the other moves R_d, each
   child to d - 1 (QS at d1). A cut at margin m is harmful when Q_d > max(R_d, static + m) (the smallest alpha
   that prunes, worst case: an upper bound). Rows as in 2 (|score| <= 300, special endgames out); new against 35:
   real game roots, the current eval, in check apart, ten times the data.
   Prediction (before the run ends): (a) harmful at the current margins, not in check: d1 13 .. 18%, d2 8 .. 11%,
   d3 4 .. 6%, d4 2 .. 3%, d5 0.8 .. 1.5%, d6 0.2 .. 0.4% (a little above 35: the roots carry pending tactics);
   (b) the margins for a constant risk grow much slower than doubling, as in 35 (2%: about 70 .. 300 for d1 ..
   d6); (c) by phase the transition needs the largest margins, the end game not more than the middle game; (d) in
   check (2,824 rows in the pruning zone) the harmful share is lower than not in check, by at least 20% at d1 ..
   d3 (the user's argument: the static eval overrates the side in check, a quiet evasion rarely gains).
   Result (`roots\depth\futq.py`, `futq.txt`; 49,962 roots with a prunable quiet move, 39,008 in the pruning
   zone not in check, 2,796 in check): a quiet move is the best move in 64 .. 69% of the roots (in check 86%).
   Harmful at the current margins, not in check: d1 9.17%, d2 3.26%, d3 1.02%, d4 0.17%, d5 0.01%, d6 0.00%.
   Margins for a constant risk (d1 .. d6): 5% 40, 40, 48, 48, 48, 48; 2% 56, 64, 76, 76, 80, 80; 1% 72, 88, 100,
   103, 104, 108 (now 24, 48, 96, 192, 384, 768). By phase at 2%: middle 64 .. 84, transition 60 .. 88, end game
   48 .. 72. In check against not in check, harmful at the current margins: d1 0.48, d2 0.65, d3 0.85, d4 1.93,
   d5 10.5 (few cuts there); margins at 2% in check 44, 52, 72, 72, 76, 80.
   Prediction: (a) wrong, the harmful shares are lower at every depth (9.2% at d1, 35 had 14.4%; from d4 almost
   none: 35 had 2.4, 1.1, 0.25%; the cause is open: the eval since 35, quiet positions there against real roots
   here); (b) right and stronger: the tail is nearly flat in d (2%: 56 .. 80), flatter than in 35 (72 .. 292);
   (c) half right: middle and transition equal and largest, the end game smallest (-15 .. -25%); (d) right at
   d1, d2 (-52%, -35%), not at d3 (-15%); from d4 in check is worse, with few cuts.
   Readings: the futility tail does not grow with depth, unlike the RFP tail (sqrt(d), experiment 2): a quiet
   move gains over the static eval about as much at d6 as at d2, the deeper search mostly finds the captures, and
   those are searched anyway. The doubling schedule spends its risk at d1, d2 (9%, 3%) and prunes nearly nothing
   from d4 (192 .. 768 cp above alpha: a quiet move that the static eval puts there is rare). A flat margin at a
   constant risk would prune less at d1, d2 and much more at d3 .. d6. Finding 35's match tests (A 72 / 144 / 192
   / 224 / 248 / 296: -45 +- 55; E no futility at d5, d6: -14 +- 27) were too small to judge this and did not try
   a flat schedule. In check the static eval overrates the mover at small depths, as the user argued: futility
   in check is safe at d1, d2. Candidates (configs, `epFutil1 .. 6`, no code): F1 flat at 2% (56, 64, 76, 80,
   80, 80), F2 the current d1, d2 with a flat rest (24, 48, 76, 80, 80, 80: only more pruning at d3 .. d6);
   10k-node SelfPlay against rel100 on MEMO after `rfpsq`, prediction before.
   Played (S80, 2026-12-05): F1 -13.0 +- 5.0, F2 -0.4 +- 5.0 (perf nodes -3.4%, -5.6%). The price of a wrong cut
   grows with the depth: at d1, d2 the cuts are worth far more than their risk (F1 - F2 about -12.6 at +2.3%
   nodes), at d3 .. d6 2% risk costs about what 5.6% nodes gain. Constant risk per depth is not the target for
   futility either (as for RFP, S79); the measured tails give the error, a model of its price per depth is
   missing (the user: an error near the root goes into the root score, one near the horizon is often
   overwritten).
6. The price of a wrong cut by depth (user, 2026-12-05): a wrong cut at remaining depth d reaches the root only
   if it survives every ancestor; at a cut node it dies when another move refutes too (survival q), at an all
   node it passes, so about q^(h/2) at the height h = D - d. Measured directly by error injection (local branch
   `errinj` 937fbcc, perf build, measurement only): `epErrD` (depth), `epErrP` (rate in 1/1024), `epErrT` (1: a
   reverse futility cut where RFP does not cut, 2: futility pruning where futility does not prune), the choice per
   node fixed by the zobrist key; `SelfPlay --perf-root` gives per root score, best move, nodes and injections, each
   root with a fresh TT and history (`roots\errinj`: 2,000 roots of the pruning zone, not in check, seed
   20261205; search to depth 10). Off = rel100 (perf nodes 10251160). A forced cut is wrong only sometimes (the
   node may fail high or low anyway); the measure is the root change per forced cut, compared across depths.
   Prediction (before any injected run): (a) the share of roots whose best move changes, per injected cut, rises
   with d, by a factor 5 .. 30 from d1 to d6 (q about 0.5: a factor 2 per two plies, plus fewer forced cuts that
   are harmless at small d); (b) per injected cut the RFP type costs more than the futility type at the same d
   (it skips the whole node, futility only the quiet moves); (c) log of the price per cut about linear in d (the
   q^(h/2) shape), no parity effect worth a factor 2.
   Result, low dose (`roots\errinj\errinj.py`, `stage1.txt`, `stage2.txt`; rate 2^(d-1)/1024, about 8 .. 16
   forced cuts per root): the root best move changes in 5 .. 9% of the roots; per forced cut (moves changed /
   cuts) RFP type d1 .. d6 0.0034, 0.0052, 0.0057, 0.0062, 0.0085, 0.0086, futility type 0.0045, 0.0088, 0.0080,
   0.0089, 0.0099, 0.0107. A deeper clean search (depth 11) of both moves of every changed root: the changed moves
   are as good as the clean ones, mean loss -4 .. +8 cp (se 2 .. 5, median 0 in every run; losses >= 50 cp about
   as frequent as gains >= 50 cp), only futility d6 hints at a loss (+7.6 +- 4.7). The changes are swaps between
   near equal moves (any change of the tree reshuffles them), not damage.
   Prediction: (a) wrong, the change rate per cut rises only 2.4 .. 2.6x from d1 to d6, and it measures no loss;
   (b) wrong, the futility type changes the root more per cut at every depth; (c) not testable at this dose.
   Reading: a few forced cuts per search are absorbed, the root move is robust; a price per cut needs a dose of
   the size a margin change has (a share of all nodes at a depth), next: 12.5% of the eligible nodes per depth.
   Result, high dose (rate 128/1024 at every depth; `roots\errinj\hi\`, `hi-stage1.txt`, `hi-stage2.txt`): forced
   cuts per root RFP type d1 .. d6 2535, 1012, 487, 224, 98, 45, futility type 1941, 563, 293, 143, 67, 32. The root
   best move changes in 13 .. 23% of the roots, the root score by 3 .. 7 cp on average. Loss of the changed moves
   (depth 11, clean), per change / per root in cp, RFP type d1 .. d6: 4.0 / 0.80, 1.7 / 0.34, 2.6 / 0.49, 0.9 / 0.16,
   0.7 / 0.11, 3.2 / 0.41 (se per change 1.5 .. 2.9); futility type: 1.6 / 0.35, 2.0 / 0.45, 1.0 / 0.19, 0.1 / 0.02,
   3.3 / 0.50, 8.6 / 1.17 (se 1.1 .. 3.3). Per forced cut the loss rises from d1 to d6 about 30x (RFP) and 180x
   (futility), but only futility at d6 is clearly above zero (2.6 se); the rest is within 2 se of 0, together a
   small positive loss (about 2 cp per changed move). The forced cuts cost nodes instead of saving them: +8 ..
   +14% (RFP type), +3 .. +13% (futility type) at the same depth 10 (contradicting entries in the TT, re-searches).
   Prediction (a) right in the direction per cut (larger than 5 .. 30x for futility), but resting on losses mostly
   within the noise; (b) wrong, RFP type is not dearer per cut; (c) not resolved.
   Readings: the root is robust: even an eighth of the nodes of one depth cut without regard to the eval moves the
   chosen root move by well under 1 cp per root at depth 10 (only futility at d6 1.2 cp). At a fixed depth the
   price of wrong cuts is far too small to explain S79 and S80 (up to -13 Elo for margin changes that touch fewer
   nodes than this dose); the matches act through the node budget and the search dynamics (forced cuts here raise
   the node count by up to 14%), not through the quality of the root move at a given depth. So the model of the
   error (experiments 1 .. 5) and of its price at fixed depth (6) do not predict the matches; margins are decided
   by matches at fixed nodes. The one price that shows: futility at the largest depth, which matches F2 (S80: more
   risk at d3 .. d6 bought nothing). Experiment 6 closed; `errinj` stays local, measurement only.
   Repeat: `SelfPlay -P -i <fens> -d 6 --perf-quiet <out>` grows in memory with the roots (3 of 4 processes of
   12,500 roots died with a full page file); run pieces of 1,000 roots (`qpieces\`), about 45 min for 50k on
   mini with 4 processes.
