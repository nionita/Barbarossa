# King defence, attacks with x-rays, multiple threats: design before implementation

State (2026-12-19): A2 small (`kdefa2` +1.1 at 10k), B lost timed on speed (S98, S99; cheaper `katkx` still
about -9%), C's cheap flag rejected (S100), D closed for the threat signal (D3 -4.9 / -4.4 at 10k, S101; D1 by its census;
D2 covered by `epRFutT`, S86, S88); details in `history/TUNING-HISTORY.md` 82 .. 85
and the register `SEARCH-IDEAS.md` ("Now", block "Eval").

2026-12-16. Started by the user's review of single positions in the move-choice view (`mcy_view.py`, BarbarossaTuning)
next to Stockfish's search and static eval of the two leaves (`mcy_sfleaf.py`). Why a design first (the user): the
eval looks close to the best its features allow by the statistics (Texel, move choice), while the engine plays about
1000 Elo below Stockfish and the other strong HCE engines; finer judgements must be missing. A term family is not
closed after one random form failed: each family below has several forms, judged on several yardsticks, and is closed
only when all of its forms failed on all of them, including a match.

## What the positions showed

The far-down roots (Stockfish's move under 1% at the compiled eval, 12,513 of 603,790), split by Stockfish's static
eval (no search) of the two leaves: in 1,438 it prefers the leaf of Stockfish's move by 50 cp or more (median +97),
where Barbarossa puts it 244 cp below. Of these 1,137 are sacrifices (that leaf has less material): Barbarossa has no
compensation; 301 have the same material, and there `ewKingSafe` is the largest term against the teacher's leaf
(mean -54 cp, at -20 cp or worse in 32% of the roots), then `ewPassPawnLev` (-25) and `ewKingOpen` (-11). The user's
reading of 27 positions:

- King safety counts attackers only: overrated when enough defenders stand around the king (1/15), underrated when the
  defenders are too far to come back in time (5/15, 11/15).
- Several attacked pieces and mate threats at once are judged as single, small, additive threats (2/15, 8/15).
- X-ray attacks are missing: a rook or bishop that attacks the king zone, a mate square (f7, h7) or a piece behind
  another piece (2/15, 6/15, 7/15; the pin of 3/15 the next ply finds).
- Small terms may matter in interior nodes (pruning decisions) more than in leaves; the loss of a removal (simp9:
  nine small terms, -10.9 Elo removed, finding 81) is invisible to the leaf losses.

## What the engine has now

- `kingSafe` (`ksSide`, weight `ewKingSafe` = 1, 0): only when the attacker has a queen; per attacking piece type the
  number of attacked squares of the defender's king zone (king attack squares), a quality per type (1, 3, 3, 5, 7, 3),
  the count of attacker types, minus the zone squares with no unattacked defender pawn; through the table `attCoef`
  (cubic, max 4500 / 4000 scale). The only defence it sees: shelter pawns not attacked. No defending pieces, no
  x-rays, no count of attacks per square.
- `ewKingProtB`, `ewKingProtN` (`kingPlace`): the sum of the distances of all own bishops (knights) to the own king,
  side to move minus other. A distance, not a defence of the zone: a far bishop on the long diagonal defending the
  king counts as far.
- `ewKingOpen`: rook and bishop rays from the king through pawns only, weighted by the enemy rooks and queens.
- `ewSChkMover`: the side to move's safe check squares (finding 76).
- Threats: `enPrise` (the mover's own hanging, en prise and attacked pieces by value, linear; weak pawns);
  `threats` (j5, finding 77: per side the two highest values of its threatened pieces and a flag for two or more,
  side to move and other apart); `pieceTerms` (pins to the king and to the queen, `ewDblAttack` on the enemy half,
  defended pieces); `forks` (pawn and knight forks one move away, side to move and other apart).
- X-rays: only the pins. Attack maps are pseudo attacks with full occupancy (pinned pieces attack, no x-rays).
- Pruning (`Search/Core.hs`): `canPruneMove` never prunes checks, passed pawn moves and a quiet queen move that starts an
  attack on the king zone under pressure (`newQueenAttack`); RFP, futility and null move use the static eval.

## What was tried (findings in `history/TUNING-HISTORY.md`, matches in `SEARCH-TUNING.md`)

- 44: king safety bias tables; 45: king attack features (attackers, attacked zone squares, shelter) no gain on Texel,
  worse than `kingSafe` as a replacement; 47: the hidden constants of the attack table are at their optimum (tangent
  fit, branch `kspar`); 50: coarse weights at a finer scale -0.07%; 51: pawn storm and shelter no gain.
- 52: threatened pieces of both sides no gain on Texel ("threats belong to the search"); 77: threats, pins, forks pass
  jointly on the move choice (`j5`, +50.8 Elo at 10k nodes, SPRT H1), merged.
- 76: the safe checks: on Texel worse, on the move choice and in play a gain.
- S86, S88 (register "King pressure and futility"): king pressure as a futility guard is weak (quiet attack-building
  moves are pruned wrongly about as often as any quiet move); RFP of the pressed side errs 2 .. 4x as often with 3+
  attackers on its zone, but in under 1% of the nodes.

Lesson for this design: Texel was wrong twice about king and threat terms (76, 77); the move choice was the better
screen there, but it also missed simp9's loss. No single yardstick decides a family.

## The families and their forms

All forms keep the eval linear in the weights (a nonlinear shape becomes several columns, one weight each, e.g. a value
split by buckets), so that `TuneSGD -X` and the fits stay exact. Each form gets a switch parameter on its branch
(as `epQsdPro` of `qsdpromo`), so that one build plays several forms in the 10k-node matches.

### A. King defence (the defenders the attack table ignores)

- A1 Defended zone squares: per side the king zone squares attacked by the enemy and defended by own pieces other than
  the king (and pawns), against attacked and undefended ones; as input of `ksSide` (the `freco` term counts shelter
  pawns only) or as two linear columns next to it.
- A2 Attack by defender buckets: the `kingSafe` value split into columns by the number of own minor pieces, rooks and
  the queen defending the zone (0, 1, 2, 3+); the fit finds the factor per bucket (a ratio attack/defence, linear).
- A3 Defenders in reach: own pieces that can reach a zone square in one move (not only those on or defending it now),
  for the "too far to come back" cases; with A2's buckets or as a column.
- A4 Refine `ewKingProtB/N`: replace the distance sum by zone defence per minor (a bishop on a long diagonal through
  the zone, a knight attacking zone squares), `--drop` of the old weights.
- A5 Attacks without the attacker's queen: `ksSide` is 0 then; a smaller table or a linear column for queenless
  attacks (rook and minor attacks on a castled king in the endgame transitions).

### B. Attacks on pieces and on the king zone, x-rays included

- B1 Pressure: per side the pairs (own attacker, enemy piece attacked), weighted by the target's value, by attacker
  type; each attack adds a little (the user's "all attacked pieces add a bit"), not only hanging or en prise ones.
- B2 Zone attacks per square: the number of own attacks on each king zone square (two attackers on one square count
  more than one on two), as a column or as input of `ksSide`.
- B3 X-rays of bishops, rooks and queens through one blocker: through any piece of either colour; through pawns only
  where the pawn can clear the line (own pawn free to advance: the bishop through it on its diagonal, the rook only
  along a rank, never along its file). Targets as separate columns: king zone squares, enemy pieces of higher value
  (potential pins, skewers, discovered attacks), the mate squares next to the king.
- B4 Side to move and other apart (as j5): the side to move's attacks are threats it can execute, the other's are
  threats it must parry; the leaf has the root mover to move in 44% of the move-choice leaves.

### C. Multiple threats

- C1 SEE values instead of piece values: the threatened pieces by their exchange loss; for the side to move the
  second largest loss (it saves the largest), for the other side the largest gain of the mover.
- C2 Count shape: 0, 1, 2, 3+ threatened pieces (or a quadratic term of the count, value-weighted), side apart.
- C3 Threats with a safe check or a mate square attacked: a flag column (a check gains the tempo to execute a threat).
- Already in j5: top-two values and the flag; C refines it (`--drop` of `ewThrMover*`, `ewThrOther*` against the
  refined columns).

### D. Interior nodes: the same signals in pruning

- D1 Futility: do not prune a quiet move that attacks an enemy piece (not defended, or by a lower value attacker) or
  adds an attack on the king zone, when the static score is far below alpha (the escape from a bad position by
  threats); variants by count (1, 2+) and by margin.
- D2 RFP: a larger margin when the side to move has two or more threatened pieces (the static overrates it) or 3+
  attackers on its king zone (S88's signal).
- D3 LMR: less reduction for quiet moves that create a threat (B1, C) or a zone attack (B2, B3).

## Yardsticks (each sees a different use of a term)

- Y1 Texel test loss (`r100fit`, `hv_fit.py`), section 4 of the skill `eval-term-test`: necessary for Texel fits, not
  for terms of the move choice.
- Y2 Held-out move choice of the teachers (bsw t1, t3; `mcy_fit.py`): the bar of the move-choice fits (76, 77).
- Y3 Leaf pairs against Stockfish's static eval: on the disagreeing roots, does the term move Barbarossa's gap between
  the teacher's leaf and its own top leaf toward Stockfish's static gap (the 1,438 and 301 slices above, the 2,996
  control roots for "no harm")? Measured, not fitted: Stockfish's static eval sees what a static eval can see.
- Y4 Pruning error census (`kpfut.py`, `kprfp.py` on the roots of `Search/RFP-MARGIN-MODEL.md`): does the feature
  predict wrong futility and RFP cuts beyond the controls (phase, mobility)? For D and for every A, B, C form.
- Y5 10k-node SelfPlay match per form against the compiled engine (one build, switch parameters), 4000+ games.
- Y6 SPRT at 10+0.1 on MEMO (`match-runs`): eval forms [0, 5]; pruning forms by the protocol for search changes.
- Speed per form with the deterministic perf build (x-rays and per-square counts cost; 1-2% accepted while exploring).

## Plan and rules

1. Python first (`hv_feat.py`): one set per family with all its forms as columns; check them against the engine's
   attack maps on 3000 positions.
2. Score test (`hv_score.py`) on Texel and on the move choice, ranked by the gain after a refit (Schur complement).
3. Fits per form: Texel + move choice (`mcy_fit.py --free`), Y1 and Y2; Y3 on the Stockfish slices; Y4 census.
4. A form goes to Haskell when it passes any of Y2, Y3, Y4, or when it is a judgement form the user wants played (the
   skill allows it); predictions before every fit and match, in the register.
5. Y5 for every implemented form; the best forms to Y6.
6. Closing: a form is closed by its own failure; a family only when all its forms failed on Y2 .. Y5; each closure
   says which forms and why, and a review condition (new data, an on-policy round with the term compiled in, a change
   of the attack maps).

Order: A (the clearest error in the positions, the largest term in the same-material slice), then B3 and B1 (new
information: no x-rays now), then C (a refinement of j5), and D next to each, because D needs only the features.
