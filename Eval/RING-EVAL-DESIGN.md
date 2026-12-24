# Ring eval: design of a one-pass implementation

State (2026-12-23): built and playing (branch `ring` and its weight versions); the gains now come from move-choice fits
of the weights: `ringmc03`, `ringmc1`, `ringmc3`, with a PST refit `ringmp3` (register "Now" and "Ring eval", S102 .. S111).
`ringmc3` is level with the HCE: +1.2 +- 12.5 against `r100f` (10+0.1, 2000 games, S107); `ringmp3` beats `ringmc3` by
+9.7 +- 6.8 (S108), the 7 new terms of `ringx` (`Eval/RingX.hs`) give +14.4 +- 8.7 (S109);
`ringScale` 64 beats 55 by +5.9 +- 4.7 (S110), all together in the base `ringb2`, +46.0 +- 12.3 against the HCE of `r100f` (S114):
merged into `rel100` 2026-12-23. At 60+1 +35.9 +- 16.2 (S116).
Speed (2026-12-22, branch `ringspd`): pawns, knights and kings by one table entry per piece, eval cache: +16 .. +20%
nodes/s, exact (`PROFILING.md` "ringspd").

State (2026-12-20): timed against `r100f` -86.2 +- 16.7 (10+0.1, 1000 games, register S102); on-policy data
`ring1-a`, `ring1-b` (2026-12-21): the refit on them gains nothing (-16.17% against -16.11% of the current weights,
HCE -13.70% on these games; finding 86): the gap is not in the Texel loss. Before: Python prototype (`hv_feat.py --set ring`, `--set ring2`, BarbarossaTuning); results in
`history/TUNING-HISTORY.md` 86. Pure rings (all 46 HCE weights replaced, PST kept) at +4.4% test loss against the compiled
eval, 73% of the HCE's part (passers on rings +13 points, king products +1.3; ridge and PST refit nothing); with set
`ring3` (pawn cells around every pawn, passer extensions; 2026-12-20) +2.7%, 83%; in the branch since eaa166b; with
`ring4` (bishop pair, attacks on pieces, safe mobility) +1.3%, 92%; in the branch since f05fc86.
First Haskell form on the local branch `ring` (1123a07, the user's request: see it play in the GUI): `Eval/Ring.hs`
replaces the HCE terms (`useRing`), weights of the ridge fit at 2 cp (`fit-ring2-h2`, test as without ridge) generated
by `ring_weights.py` (BarbarossaTuning); export eval = Python model (98% of the rows within 1 cp, the rest mostly sign
changes of the scale factors), colour flip 0 differences on 57,831 rows; `ringScale` 55/64 puts the eval on the
compiled scale (sigmoid k 92.5 against 108.5 of the fit). Fast build `Barbarossa-ring-fast.exe`. First speed, 4
positions at 4 s on mini, twice: 180 .. 220k nodes/s in the middle game against 290 .. 320k of `r100f` (about -35%),
endgame -17%: the plain form is slower than the HCE, not faster (lists per eval for the products, mid and end apart,
three weight and two cell loads per attacked square, the pawn hash bypassed). Not measured with the perf build yet.
Second form (eaa166b, 2026-12-20): ring3 (pawn cells in the pawn hash, `ringPawnGroup`; passer extensions in the
pass), weights of `fit-ring3-all`, tables packed (mid * 2^32 + end), no lists per eval; exact as the first (98.3% within
1 cp, colour flip 0 of 57,831, perft right). Speed on mini (4 positions at 4 s, twice): middle game 220 .. 257k
against 205 .. 237k of the first form and 318 .. 347k of `r100f` (still about -32%), endgame -20%. Next: find where
the time goes (the cell tables are `UArray Int Int`, 32 KB each: as Word8 4 KB; a direct timer of the eval as in
`PROFILING.md`).
Eval timing (7d8b948, 2026-12-20; `TuneSGD --evalbench <dir> <rounds>`: each part over 57,831 positions of 4 val
files, 10 rounds, ns per call on mini; a fresh pawn table per part, which misses here far more than in a search):

| Part | eaa166b | 7d8b948 |
|---|---|---|
| ring pass over the pieces | 5,180 | 823 |
| + king zone | | 830 |
| + passers | | 1,026 |
| + king attack products | | 1,391 |
| ring terms (+ pawn structure from the pawn table) | 4,973 | 2,148 |
| HCE terms (compiled weights, for comparison) | 1,103 | 1,103 |
| ring pawn structure without the table | 554 | 552 |
| posEval with the ring terms | 5,215 | 2,345 |

The first forms were slow by code size, not by work: with the passer and product loops inlined, GHC copied them into
every branch of the conditions around them (side, the opponent's pieces, tempo): `Eval/Ring.o` 19 MB (`Eval/Core.o`,
all the HCE, 213 KB), 30 minutes of build, the eval in instruction cache misses. In functions of their own (NOINLINE)
221 KB, the same eval (export byte identical), 26 s of build. In the search only +5 .. 10% nodes/s: middle game 233 ..
278k against 330 .. 363k of `r100f` (-25%), endgame 366k against 412k. Still twice the HCE terms: the pass 0.8 us,
the products 0.36 us (55 products through a case per factor, most factors 0), the passers 0.2 us; the pawn part
depends on the pawn table's hit rate. Lesson: check the object size of a new eval module (and the build time), a
large one means duplicated code.

Then (b794c5e): the weights of the pass fused per king square (`attOK`, `attXK`, `occOK`, `occXK`: index (king square,
type, square), 196 KB each, a position reads 6 rows of 512 bytes; 2 loads per attacked square instead of 5) and the
king products as straight-line multiply-adds (55 + 25). Bench: pass 823 -> 686 ns, products 365 -> 49 ns, ring terms
2,148 -> 1,841 ns (the HCE terms 1,103 .. 1,245 ns in the same runs: mini's noise). Search on mini, three alternating
rounds of 4 positions at 4 s: middle game about 300k nodes/s against 321k of `r100f` (-7%), endgame 378k against 388k
(-3%). Export byte identical.

ring4 in the branch (f05fc86): the pair in the side's sum, the threats from the attack unions per type (LazyBits,
straight line, the other's negated in its side's sum, as they have their own weights), safe mobility in the pass.
Exact as before (98.6% within 1 cp, colour flip 0, perft). Bench: ring4 costs at most 100 .. 150 ns per eval, below
mini's noise (the same part varies by +-100 ns between runs). Search on mini (cooler that day, three alternating
rounds): middle game `r100f` 448k, ring3 form 439k, ring4 form 395k nodes/s (-12%); endgame 582k, 588k, 526k. More
than the eval time: a different eval searches a different tree, so nodes/s between evals are a weak measure; a timed
match decides.

Lesson: no bang patterns on the bindings of a loop step in `where` (forced before the guard: square 64 on an empty
bitboard read the knight table out of bounds).

## The idea (the user, 2026-12-19)

An eval from the relative placement of the pieces and their attacks, not from hand-shaped terms: the important points
of the board are the own king, the enemy king, the centre and "forward" (the relative rank). Every piece and every
attacked square is counted in the ring (distance) around each point it lies in, without its exact square. The weights
are fitted; the eval stays linear in them. It replaces the HCE terms, not adds to them: the PST, the endgame
knowledge (specials, scale factors) and the phase stay. Two goals: the eval must be fast (the speed of the HCE is one
of its problems: `posEval` 513 ns per call, 30% of the time, `PROFILING.md`), and it must catch the most important
chess-specific things in general form. Further knowledge comes later and only for what the rings are shown to miss.

## The features (as in the prototype)

Per side, mover minus other; types P N B R Q K; attacks counted per piece (a square attacked by two knights counts
twice); slider attacks stop at the first piece (own or enemy).

| Block | Content | Columns |
|---|---|---|
| Rank | attacks of type T on relative rank r | 46 |
| Centre | attacks of type T on centre ring r (ring 0 = d4 e4 d5 e5) | 18 |
| King cells, occupancy | own piece of type T in cell c of the own king / of the enemy king | 2 x 70 |
| King cells, attacks | attacks of type T on cell c of the own king / of the enemy king | 75 + 89 |
| Zone buckets | one-hot: attackers of the enemy king zone (1..4+, with and without queen), safe ring-1 squares | 13 |
| Passers | passer on relative rank r; own / enemy king at distance g (0..4, 5+) from its stop square | 66 |
| King products | products of the 10 attack counts on the enemy king's rings 1, 2 by type (55); those attacks times the defender's pieces on the rings (25) | 80 |

A cell = ring group (1, 2, 3, 4, 5+) x sector (front, side, behind, as seen by the king's owner), plus cell 0 = the
king's square (attacks on it = check). Occupancy of rank and centre is not a feature: it is a function of the square,
the PST holds it.

## Principle: weighted sums, not counts

The eval is linear in the weights, so the engine never needs the feature counts, only their weighted sum: every
occupied square and every attacked square adds a weight looked up from small tables. Counts are needed only for the
nonlinear part (the king products: 10 attack counts and 5 defender counts per side) and for the tuning export.

Values in 1/8 cp like the other weights; mid and end packed into one `Int` as `pstPack` (`pstPacked`, `Moves/Core.hs`),
so one addition updates both, unpacked once at the end.

## Tables

All from the side's own view: a black piece uses the vertically mirrored squares (`sq xor 56`), as `pstIndex` does, so
one table serves both colours.

- `cellOf :: UArray Int Word8`, index `k * 64 + s`: the cell (0..15) of square `s` around a king on `k`, own view.
  4 KB, built once at start. The Chebyshev distance exists already (`squareDistArr`).
- Attack weights, packed: `attO[t * 16 + c]` (attack of type t on cell c of the own king), `attX[t * 16 + c]` (enemy
  king), `attR[t * 64 + s]` (rank and centre folded into one square table: rank weight of s + centre-ring weight of s).
  96 + 96 + 384 entries.
- Occupancy weights, packed: `occO[t * 16 + c]`, `occX[t * 16 + c]`, 80 + 80 entries.
- Passers: `pasR[r]`, `pasO[r * 6 + g]`, `pasX[r * 6 + g]`.
- King products: `kq[i * 10 + j]` (i <= j) and `kd[t * 5 + u]`, mid and end apart (multiplied, not added).

Everything together is a few KB and stays in L1. Two loads per lookup (cell, then weight) are cheaper than one load
from a king-pair table: `t x k x s` tables would be 5 x 4096 entries per point (160 KB), out of L1.

## The pass

One function per side (called for the mover and the other, result mine minus yours), one loop over the side's pieces:

```
ringSide c:
  ko, kx        own / enemy king square (own view)
  rowO = ko * 64, rowX = kx * 64          -- offsets into cellOf
  acc = 0 (packed), a[10] = 0 (zone attack counts)
  for every piece of the side, type t, square q:
      if t /= King: acc += occO[t, cellOf(rowO + q)] + occX[t, cellOf(rowX + q)]
      att = attacks t q occ                -- magic lookups as in posLazy
      for every square s in att:
          cO = cellOf(rowO + s); cX = cellOf(rowX + s)
          acc += attO[t, cO] + attX[t, cX] + attR[t, s]
          if t /= King and ringOf(cX) in {1, 2}: a[t, ring] += 1    -- for the products
  for every passer q of the side (passed .&. own): r = rank, st = stop square
      acc += pasR[r] + pasO[r, min 5 (dist ko st)] + pasX[r, min 5 (dist kx st)]
  d[u] = popCount (pieces of type u of the other side .&. ring12 kx)
  products: sum over i <= j with a[i] a[j] /= 0 of kq[i, j] a[i] a[j], plus kd[t, u] (a[t, 1] + a[t, 2]) d[u]
  zone buckets: from the number of pieces whose att touches ring01 kx, and the safe ring-1 squares
```

Cost, measured on the benchmark rows (PV leaves of games, 2026-12-19): 13.5 pieces and 72 attacked squares per position
(both sides), 1.1 passers. So about 150 attack-square steps per eval (2 loads for the cells, 3 for the weights, 3 adds,
one compare) and 13 occupancy steps, plus the magic lookups the current eval does too. The middle game has about twice
the pieces and squares. A first guess, to be measured: the pass alone below half of the 513 ns of `posEval`.

Notes for the code (lessons of `pieceSide` / `pcFoldN`, `PROFILING.md`):
- one worker loop per piece type (knights, sliders, pawns, king), called once, not inlined into branches (the compiler
  copied inlined loops into every branch: 17 copies of the rook loop);
- strict accumulators, the result built at the end so it is returned unboxed; `unsafeAt` on `UArray Int Int`;
- pawns: per pawn or from the two shifted pawn attack sets (union + the squares attacked twice = intersection of the two
  shifts, exact: at most two pawns attack a square); the per-type unions are hardly shorter than the per-piece sets
  (70 against 72 squares), so per piece for the other types;
- the sector and ring of a cell from the cell number (`c = 0` king square, else ring group `(c - 1) / 3 + 1`, sector
  `(c - 1) mod 3`), no further tables.

## What stays, what goes

- Stays: the PST (incremental, `pstPack`), `gamePhase`, the specials and scale factors (`normalParts`, `drawScale`,
  `scaleFactor`), the 50 moves scaling, the pawn hash if pawn-only parts are added later.
- Goes in the pure ring eval: all terms of `evalTermSum` except `pstTerm`.
- `LazyBits` (the per-type attack unions, `posLazy`) stays as it is first: the search uses them (checks, SEE,
  pruning). Later the ring pass could deliver them, or use them: kept separate until the speed numbers say otherwise.

## Incremental parts (later, after the speed of the plain pass is known)

The occupancy part is a king-relative piece-square table: it changes only for the moved pieces (two lookups per point)
and is recomputed when a king moves, as an NNUE accumulator refresh. It could be kept in `MyPos` next to `pstPack`.
It is the small part (13 of about 165 steps), so only worth it if the rest is cheap. The attacks cannot be kept
incrementally at a reasonable cost (sliders change with every move).

## Tuning export and checks

- The export (`TuneSGD -X`) needs the counts: a counting twin of the pass (same loop, writes the counts into a vector),
  checked against the weighted pass (sum of counts x weights = the weighted pass, exact) and against the Python
  harness on the benchmark rows (0 differences, as for every term: skill `eval-term-test`).
- Python harness = reference: same definitions of passers (engine definition), attacks, cells.
- Checks as usual: colour symmetry eval(p) = eval(flip p) on a data set, perft, perf nodes with the deterministic build,
  speed with the perf build on mini and MEMO.

## Where the bar is

The loss gap converts to play at about 8 .. 15 Elo per 1% near the optimum (finding 48). Replacing the 46 HCE weights
by the first ring blocks left +6.8% test loss (finding 86): at equal nodes 50 .. 100 Elo worse, more than any speed
gain buys (the eval is 30% of the time: even a free eval gives about +40% nodes/s, about +30 .. 40 Elo). So the
pure ring eval must first close most of its loss gap in Python (passers, king products, ridge, PST refit, then what the
residuals point at); Haskell starts when the remaining gap is in the range a speed gain can pay for.

## Stages

1. Python: pure-ring fits until the gap is small enough (done: passers, products, ridge, PST refit: +4.4% left).
   Next: what the rings miss, measured by adding back the HCE term groups one by one on top of the pure rings.
2. A branch `ring`: the pass as an alternative eval (a compile switch, the HCE untouched), weights from the fit, the
   counting twin for the export; checks as above.
3. Speed of the pass alone against `posEval` (perf build), then 10k nodes and timed against `rel100`.
4. Only then: what the rings miss (residual bias tables by descriptor, `hv_bias.py`), added as ring-style blocks where
   possible.

## Open questions

- Multiplicity: per-piece counts (now) or per-type unions; x-rays through own pieces (a battery behind a queen).
  X-rays, safe checks, pins and knight forks as extra terms: -1.06% held-out move choice (TUNING-HISTORY 87).
- Safe attacks (squares not defended by enemy pawns) as an extra cell flag for the king rings: doubles those tables.
- Pawn structure in ring form: pawns around own pawns (rings around each pawn) would be the general form of isolated,
  backward, connected; costs a loop over pawns, could go into the pawn hash.
- The tempo (side to move) for the passer race: mover minus other loses who moves first.
