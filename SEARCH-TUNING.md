# Search tuning - the log (1.0.0 development)

The log of the search experiments: facts, later corrections as notes. Findings are cited as S1, S2, ...; the
numbers run on across releases. The current reading of every idea is in the register `SEARCH-IDEAS.md`. This file
lives on the release collector (`rel100`), as commits that touch nothing else: the experiment branches carry code, so
a merged or dropped branch never takes its findings with it. Every finding names the branch and commit it came from.

Data of the measurements: `C:\Learn\Data\measurements\search` (see `C:\Learn\Data\DATA.md`; the work folders of
0.9.0 packed in `work-archives\`, a cited path `C:\Learn\Tune\<name>\...` is in `<name>.zip`); tools: BarbarossaTuning
(`sample_roots.py`, `node_scan.ps1`, `node_scan_report.py`, `rfp_shadow_report.py`). Elo values are from the
candidate's side, with 95% error bars. How to test and record: skill `search-idea-test`.

## History

- S1-S77, the 0.9.0 development (2026-10 to 2026-11-23, from 0.8.0 to the release 0.9.0):
  `history/SEARCH-TUNING-090.md`, unchanged. The index below names each finding; the full text, numbers and
  commits are there. Branch commits cited there exist only while the local branches are kept, the whole repository
  also in `C:\Learn\Data\history\barbarossa-all.bundle`.

| S | Topic |
|---|---|
| S1 | One piece value table (PST means) for SEE, QS delta pruning, special evals: base of 0.9.0 |
| S2-S3 | How to measure search changes; what 10k-node games reach (method) |
| S4 | History init per search from piece order + PST |
| S5-S6 | Quiet moves of threatened pieces first; softer variants |
| S7 | Both orderings combined (`hpqt`) |
| S8-S9 | Reverse futility pruning, linear margin; `hprf` |
| S10 | Pruning parameters by the minimum of the total nodes at fixed depth (method) |
| S11 | RFP shadow diagnostic: wrong cuts by margin, depth, node features |
| S12 | RFP threat margin |
| S13 | Node scan and shadow on 2000 real-game roots; LMR near-mate guard removed; fixed against adaptive LMR level |
| S14 | HCE: the en-prise term and what RFP shows about it |
| S15 | Late move pruning |
| S16 | Speed and the module structure; direct timers |
| S17 | History overflow at the root, history malus |
| S18 | History bonus by remaining depth |
| S19 | Counter moves |
| S20 | Why ordering changes seemed to raise the nodes (method: move 4+ cuts at a fixed level) |
| S21 | History malus and gravity under the method of S20 |
| S22 | Two SPRTs on MEMO (filter before the sort, threat margin with adaptive LMR) |
| S23 | Continuation history |
| S24 | New base `fbas` |
| S25 | Continuation history on top of the counter moves, SPRT |
| S26 | Counter moves alone against `fbas` |
| S27 | `chcm` against `expo`, 4000 games |
| S28 | Late move pruning on the new ordering |
| S29 | Overflow of the history bonus at the root, fixed on the current base |
| S30 | How late move pruning interacts with the adaptive LMR |
| S31 | LMP shadow by history |
| S32 | Late move reduction by history |
| S33 | LMR level carried over between iterations |
| S34 | Less reduction where an iteration starts, and in PV nodes |
| S35 | The constants of the adaptive LMR as parameters |
| S36 | What the adaptive LMR level does in games (trace) |
| S37 | The cap of the LMR ramp as a parameter, at fixed time |
| S38 | LMR caps above 15 |
| S39 | Does the adaptive LMR level follow the game phase |
| S40 | The LMR cap at a long time control; m3b set up |
| S41 | Time use in games against other engines (ICS log) |
| S42 | LMR census at fixed levels |
| S43 | Mate bound fixes, local checks |
| S44 | The check extension in the KQ/KR explosions |
| S45 | LMR depth floor, local checks |
| S46 | Screening at the long time control (method) |
| S47 | Stalemate after pruning and the eval clamp |
| S48 | LMR depth floor at the long time control |
| S49-S50 | Hash size of the matches; fix of the hash option, merged |
| S51 | Speed of the move generation, merged |
| S52-S53 | LMR depth floor at the short time control; adopted |
| S54-S55 | Mate bound fixes at the short time control; depth of `mbnd` in its games |
| S56 | `rel090` (`r90a`) against `chcm` at the long time control |
| S57 | Eval package `pegk` adopted |
| S58 | `mbsp` sanity run |
| S59 | TT replacement fix at 10+0.1 |
| S60 | Aspiration windows by node counts; PV node type after a fail low |
| S61 | `mbsp` trend games |
| S62 | PV node type after a fail low at 10+0.1 |
| S63-S64 | TT replacement fix at 60+1; merged |
| S65-S66 | Floor on cap 13; cap 12 against 13 at the long time control |
| S67 | PV node type after a fail low at 60+1 |
| S68 | LMR depth floor replayed on the fixed TT at 60+1 |
| S69 | RFP margin with an opponent passer on its 6th or 7th rank |
| S70 | Mate bound fixes without the guards (`mbsp`) at 60+1 |
| S71-S72 | LMR cap 13 against 15 on the fixed TT; on `r90c`, pooled |
| S73 | Depth cap 40 against 25 |
| S74 | `r90c` against release 0.8.0 at 60+1 |
| S75 | Check extension limit, form D k=3 |
| S76 | Ponder against no ponder at 60+1 |
| S77 | Gauntlet of `r90e` against other engines at 60+1 (about 2730 CCRL) |

## Findings (1.0.0)

From S78 on.

**S78.** RFP margin by game phase at 10k nodes (2026-12-03/04). `rfpph` 219c08d (from rel100 f51a89c): the margin
per depth m = (`epRFutM` * gph + `epRFutME` * (256 - gph)) >> 8 with the eval's game phase; `a` (`epRFutM` 40,
`epRFutME` 60) and `b` (35 / 70) against the defaults (50 / 50 = rel100, `rfpph-off.cfg`), SelfPlay at 10k nodes,
MEMO, 12800 games each (4 shards x 1600 pairs), openings 0-6399 of `cxig/open/open-moves-uniq.fen`. Perf nodes
against the defaults: a -6.8%, b -6.2%. The idea came from the root data of TUNING-HISTORY 57 (the static eval's
error grows from full material to end games).
Prediction (register, before any game): a +3 +- 5.1, b +1 +- 5.1; above +5 an SPRT [0, 5] at 10+0.1.
Result: a +2.4 +- 5.0 (W/D/L 4422 / 4046 / 4332, 50.4%, LOS about 83%), b +3.3 +- 5.0 (4497 / 3925 / 4376, 50.5%,
12798 games, LOS about 90%).
Prediction right for a, b within its interval (2.3 above the most likely value). Both forms gain a little, neither
reaches the +5 that was set for an SPRT; the two share the openings and the opponent, so they do not pool into a
tighter estimate. The gain at fixed nodes, if real, is about +3: the smaller middle game margin buys depth, the
larger end game margin costs nothing measurable.
Results in `C:\Learn\Data\results\memo\rfpph-a-10k`, `rfpph-b-10k`.

**S79.** RFP margins at about constant risk at 10k nodes (2026-12-04, night). From the eval error model
(`Search/RFP-MARGIN-MODEL.md`, experiment 2: the RFP tail grows like sqrt(d), the linear 50 d takes a risk of 2.7%
at d1 and 0.13% at d6), linear approximations without code, configs for `rfpph` 219c08d: `a` 100 + 15 d (risk 0.55
.. 0.69% at d1 .. d6), `b` 60 + 25 d (1.0% at d1 falling to 0.39% at d6), against 0 + 50 d (`rfpph-off.cfg`, =
rel100), SelfPlay at 10k nodes, MEMO, 12800 games each (4 shards x 1600 pairs), openings 0-6399 of
`cxig/open/open-moves-uniq.fen`. Perf nodes against rel100: a +10.0%, b +5.1%.
Prediction (register, before any game): a -2 +- 5.0, b +1 +- 5.0.
Result: a -10.5 +- 5.0 (W/D/L 4227 / 3958 / 4615, 48.5%), b -4.0 +- 5.0 (4289 / 4076 / 4435, 49.4%).
Prediction wrong for a (8.5 below), b at the lower edge of its interval. Both lose, in the order of their extra
nodes: with S78 (a -6.8% nodes +2.4, b -6.2% +3.3) the four RFP forms lie near -1 Elo per +1% perf nodes. At a
fixed node budget the cost of the wider margins at d1, d2 (fewer cuts where most RFP nodes are) is not paid back
by the safer cuts; the narrower margins from d4 (a 160 at d4 against 200) do not help either. A constant risk per
depth is not the target (as finding 35 found for futility): the risk of a cut near the horizon is cheap, the
nodes count. Next for RFP: only narrower, never wider than 50 d (the constant-risk curve where it is below 50 d,
from d4), and the phase split of S78; the risk model gives the shape of the error, the matches the price.
Results in `C:\Learn\Data\results\memo\rfpsq-a-10k`, `rfpsq-b-10k`.

**S80.** Futility margins flat in depth at 10k nodes (2026-12-05). From the futility tail on the 50k roots
(`Search/RFP-MARGIN-MODEL.md`, experiment 5: the tail of the best quiet move over the static eval is nearly flat in d,
the doubling margins 24 << (d-1) prune riskily at d1, d2 and almost nothing from d4), configs `epFutil1 .. 6` for
`rfpph` 219c08d with the RFP of rel100: F1 56/64/76/80/80/80 (flat at 2% risk), F2 24/48/76/80/80/80 (the current d1,
d2, flat from d3), against `rfpph-off.cfg` (24/48/96/192/384/768 = rel100), SelfPlay at 10k nodes, MEMO, 12800 games
each, openings 0-6399 of `cxig/open/open-moves-uniq.fen`. Perf nodes against rel100: F1 -3.4%, F2 -5.6%.
Prediction (register, before any game): F1 +1 +- 5.0, F2 +3 +- 5.0. The user's reading of S79 (risk at large depths
costs) predicted F2 negative.
Result: F1 -13.0 +- 5.0 (W/D/L 4210 / 3900 / 4690, 48.1%), F2 -0.4 +- 5.0 (4355 / 4074 / 4371, 49.9%).
Prediction wrong for F1 (14 below), F2 within its interval (3.4 below the most likely value). Readings: F1 and F2
differ only at d1, d2 (56 / 64 against 24 / 48): the wider margins there cost about 12.6 at +2.3% nodes, far more than
the nodes explain (-1 Elo per +1% in S78, S79). At small depths a risky cut is cheap and the cuts themselves are
worth more than their nodes: the user's point (2026-12-04) that errors at low depth are overwritten by the rest of
the tree. F2 adds risk at d3 .. d6 (from almost none to about 2% at the bound) for -5.6% nodes and lands at 0: the
node gain and the cost of the risk at larger depths about cancel, so neither reading alone holds; the risk at
larger depths costs (the user's reading), about as much as the nodes it saves. The risk model measures the error
right but weighs it wrong: the price of a wrong cut grows with depth. Futility stays as it is; candidates now go the
other way at d1, d2 (finding 35's D, 16/32 at d1, d2, was -23.5 +- 26.7 on 400 games: not judged).
Results in `C:\Learn\Data\results\memo\futfl-1-10k`, `futfl-2-10k`.

**S81.** RFP margin table, one end changed at a time, at 10k nodes (2026-12-05). To tell apart the two readings of S79
(the node reading: the wider margins at d1, d2 cost their nodes; the user's reading: the higher risk at d4 .. d6 costs),
branch `rfptab` (69d8bd4, local: `epRFut1 .. 6`, the margin per depth, 0 = 50 d) with L 115, 130 at d1, d2 (50 d from
d3) and H 160, 175, 190 at d4 .. d6 (50 d up to d3) against `rfptab-off.cfg` (50 d = rel100), SelfPlay at 10k nodes,
MEMO, 12800 games each, openings 0-6399 of `cxig/open/open-moves-uniq.fen`. Perf nodes against rel100: L +10.8%,
H +0.4%.
Prediction (register, before any game; the node reading, about -1 Elo per +1% nodes): L -8 +- 5.0, H -1 +- 5.0. The
user's reading predicted H clearly negative (below -5).
Result: L -13.2 +- 5.0 (W/D/L 4200 / 3913 / 4687, 48.1%), H -2.0 +- 5.0 (4384 / 3959 / 4457, 49.7%).
Prediction: L 5.2 below (at the edge of its interval, about 2 se), H within (1 below). Readings: L alone loses as
much as `rfpsq` a (-10.5 at +10.0% nodes), so the wider d1, d2 margins explain S79 a; with F1 - F2 of S80 (-12.6 at
+2.3% nodes) the cuts at d1, d2 are worth at least their nodes, for RFP and futility. H, more risk at d4 .. d6 at
the same nodes, is not clearly negative: the user's reading is not confirmed, a cost up to about 7 Elo not excluded;
it gains nothing either, so the "narrower than 50 d from d4" candidate of S79 is out. With experiment 6 (the price of
a forced cut at fixed depth is below 1 cp per root) the cost of risk at large depths is small or none; what loses
is fewer cuts at small depths. RFP stays 50 d, futility 24 << (d-1); the only direction left: more cuts at d1, d2
(finding 35's D for futility, a narrower RFP at d1, d2), each a 10k-node test with a prediction first.
Results in `C:\Learn\Data\results\memo\rfptab-L-10k`, `rfptab-H-10k`.

**S82.** More cuts at d1, d2 at 10k nodes (2026-12-05). After S80, S81 (fewer cuts at d1, d2 lose more than their nodes),
the other direction, configs for `rfptab` 69d8bd4 with the rest as rel100: R RFP 35, 75 at d1, d2 (now 50, 100), F
futility 16, 32 at d1, d2 (now 24, 48; finding 35's D), each against `rfptab-off.cfg` (= rel100), SelfPlay at 10k nodes,
MEMO, 12800 games each, openings 0-6399 of `cxig/open/open-moves-uniq.fen`. Perf nodes against rel100: R -3.8%, F -3.1%.
Prediction (register, before any game): R +3 +- 5.0, F +2 +- 5.0 (a little below the node rule).
Result: R +6.2 +- 5.0 (W/D/L 4517 / 3993 / 4290, 50.9%), F +3.0 +- 5.0 (4413 / 4086 / 4301, 50.4%).
Prediction right in direction and within the intervals (R 3.2 above, F 1.0 above). Readings: both gain about what
the node rule says (R +6.2 for -3.8% nodes, F +3.0 for -3.1%), R a little more; with S79 .. S81 the d1, d2 margins act
by their nodes in both directions, the extra risk of the narrower margins costs little at 10k. R is the first margin
change above +5 since S78; F is below. At 10k a gain is an upper bound (Methods, "Depth by budget": the Elo per 1% nodes
shrinks with depth), so neither is adopted from 10k. Next by the committed rule: R to an SPRT [0, 5] at 10+0.1 and R2
(25, 60, -4.5% nodes) at 10k; F with R together (R+F).
Results in `C:\Learn\Data\results\memo\lowd-R-10k`, `lowd-F-10k`.

**S83.** Still more cuts at d1, d2 at 10k nodes (2026-12-06). After S82, as S82 against `rfptab-off.cfg` (= rel100),
configs for `rfptab` 69d8bd4: R2 RFP 25, 60 at d1, d2 (perf nodes -4.5%), R+F RFP 35, 75 and futility 16, 32 at d1,
d2 (-5.6%); MEMO, 12800 games each, openings 0-6399.
Prediction (register, before the runs): R2 +5 +- 5.0, R+F +7 +- 5.0.
Result R2: +8.0 +- 5.0 (W/D/L 4536 / 4023 / 4241, 51.2%). Prediction right in direction and within (3.0 above).
Reading: R2 gains more than its nodes (+8.0 for -4.5%), as R (+6.2 for -3.8%); the step R -> R2 (+1.8) is below the
interval of a difference of two runs (about +- 7), and below the 3 of the committed rule: R stays the candidate of the
timed test (SPRT running). The d1, d2 RFP margins have not yet reached the point where the risk outweighs the nodes
at 10k; at 10k a gain is an upper bound (Methods, "Depth by budget").
Result R+F: +6.1 +- 5.0 (W/D/L 4481 / 4062 / 4257, 50.9%). Prediction right in direction and within (0.9 below).
Reading: R+F gains as much as R alone (+6.2), less than its nodes (-5.6%): on top of the narrower RFP the narrower
futility adds nothing (alone +3.0 in S82); where RFP already cuts, the futility nodes saved are the risky ones.
Futility stays 24 << (d-1); the d1, d2 line goes on with RFP only (R the timed candidate, R2 the narrower option).
Results in `C:\Learn\Data\results\memo\lowd-R2-10k`, `lowd-RF-10k`.

**S84.** RFP 15, 45 at d1, d2 at 10k nodes (2026-12-06). After S83 (R2 25, 60 +8.0), to find where narrowing turns:
R3 `lowd-R3.cfg` for `rfptab` 69d8bd4, the rest as rel100, against `rfptab-off.cfg` (= rel100), MEMO, 12800 games,
openings 0-6399. Perf nodes -11.5% (R2 -4.5%).
Prediction (register, before the run): +5 +- 5.0 (below R2, far below the node rule).
Result: +7.4 +- 5.0 (W/D/L 4565 / 3942 / 4293, 51.1%). Prediction right in direction and within (2.4 above).
Reading: the d1, d2 RFP margins form a plateau at 10k: R 35, 75 +6.2, R2 25, 60 +8.0, R3 15, 45 +7.4, all within one
interval of each other, while the nodes saved go -3.8%, -4.5%, -11.5%. From R2 to R3 the extra 7% nodes are eaten by
the risk: the turn lies about at R2. R3 does not replace R2 (rule: more than 3); a narrower margin than 25, 60 is not
tested further. At greater depth the risk side weighs more (Methods, "Depth by budget"): of the plateau, the wider
end (R) is the safer timed candidate, and R2 the next if the SPRT of R passes.
Results in `C:\Learn\Data\results\memo\lowd-R3-10k`.

**S85.** Futility F2 at 10+0.1 (2026-12-06), the re-run of S80 F2 (-0.4 at 10k) at the depth of timed games (Methods,
"Depth by budget": 10k was thought to overstate the price of risk at d4 .. d6). SPRT [0, 5] on MEMO, hash 16, `rfptab`
fast (69d8bd4) as `rfptab-F2` with `-p epFutil3=76,epFutil4=80,epFutil5=80,epFutil6=80` (futility 24/48/76/80/80/80,
now 24/48/96/192/384/768) against `r100b`, openings from 31981. Perf nodes at depth 10 -5.6%.
Prediction (register, before the run): +1.5, H0 more likely (60 : 40).
Result: -25.1 +- 13.3 (1246 games, W/D/L 294 / 568 / 384, LOS 0.01%), H0 accepted. Prediction wrong in direction and
far below.
Reading: the opposite of the hypothesis behind the re-run: at depth 10 the narrower futility at d3 .. d6 costs far
more than at 10k (-0.4), though it saves the same nodes. A wrong cut at d4 .. d6 is 4 .. 6 plies deep in a tree of 10:
it hides a whole subtree that the deeper search would have used, while at 10k such a node is near the root's horizon
anyway. So the price of risk at d4 .. d6 grows with the depth, and 10k understates it (not overstates). For the
margins: 10k screens d1, d2 (S82 .. S84), a margin change at d3 and above is judged only at 10+0.1 or more, and a
narrower one there is expected to lose. The doubling 24 << (d-1) stays. For H (narrower RFP at d4 .. d6, S81 -2.0 at
10k, no nodes saved at depth 10) the same reading predicts a loss.
Results in `C:\Learn\Data\results\memo\rfptab-F2-r100b-tc10`.

**S86.** RFP off under king pressure at 10k nodes (2026-12-06/07), the first form of the king-pressure idea (register, RFP margins
block; the user's idea that king terms act through pruning). Branch `rfpka` (16ce020):
`epRFutK` = 1000, no RFP when 3+ enemy pieces attack the own king zone (0.42% of the RFP candidates). SelfPlay on MEMO
against `rfpka-off.cfg` (= rel100), 12800 games, openings 0-6399. Perf nodes at depth 10 +0.01%.
Prediction (register, before the run): +1 +- 5.0.
Result: -0.2 +- 5.0 (W/D/L 4356 / 4080 / 4364). Prediction right (inside the band, as expected undecided).
Reading: no effect measurable at 10k; with 0.4% of the RFP cuts touched and about 3% of those wrong, the size of the
effect is well under 1 Elo, and no test here resolves that. Below the bar for an SPRT (+5); the form is harmless (no
nodes, no loss) but not merged. K50 follows as prepared (expected the same).
Results in `C:\Learn\Data\results\memo\rfpka-K1000-10k`.

**S87.** RFP R (35, 75 at d1, d2) at 10+0.1 (2026-12-06/07), the timed screen of S82 R (+6.2 at 10k, nodes -3.8%). SPRT
[0, 5] on MEMO, hash 16, `rfptab` fast (69d8bd4) as `rfptab-lowdR` with `-p epRFut1=35,epRFut2=75` against `r100b`,
openings from 21981.
Prediction (register, before the run): +1.5, H0 more likely (60 : 40).
Result: +6.1 +- 4.9 (10026 games, W/D/L 2828 / 4547 / 2651, LOS 99.35%, pentanomial 303 / 1191 / 1903 / 1258 / 358),
H1 accepted after 22 h. One time loss of the candidate (none of the opponent), no crash. Prediction wrong (too low):
the first of the margin predictions to err on the pessimistic side.
Reading: the narrower RFP at d1, d2 gains at depth about 10 as much as at 10k (+6.2), for the same -3.8% of nodes: at
the horizon the Elo per 1% nodes did not shrink with depth as assumed (Methods, "Depth by budget": 10k gains there were
taken as an upper bound). It is the mirror of S85: risk near the horizon is cheap at every depth, risk deeper costs more
with depth. Next by the committed rule: a fixed match at 60+1 decides (Methods); R2 (25, 60; +8.0 at 10k) is the next
timed form.
Results in `C:\Learn\Data\results\memo\rfptab-lowdR-r100b-tc10`.

**S88.** RFP margin +50 under king pressure at 10k nodes (2026-12-07), the second form after S86. `rfpka` (16ce020),
`epRFutK` = 50 (3+ enemy pieces on the own king zone), SelfPlay on MEMO against `rfpka-off.cfg` (= rel100), 12800 games,
openings 0-6399. Perf nodes at depth 10 -0.42%.
Prediction (register, before the run): +0.5 +- 5.0.
Result: -1.4 +- 5.0 (W/D/L 4354 / 4041 / 4405). Prediction right (within).
Reading: as S86, no effect measurable. The king-pressure idea is closed for RFP and futility: the signal in the data is
real (2 .. 4 times the RFP error) but too rare (under 1% of the nodes) to show in play. `rfpka` not merged.
Results in `C:\Learn\Data\results\memo\rfpka-K50-10k`.

**S89.** RFP R (35, 75 at d1, d2) at 60+1 (2026-12-07/08), the deciding fixed match after S87 (Methods). Two pooled
batches on MEMO in parallel, planned before the first, none read before the pooling: `rfptab-lowdR-r100b-tc60-b1`
(openings 51981-52480) and `-b2` (52481-52980), each 1000 games, hash 64, `rfptab` fast (69d8bd4) as `rfptab-lowdR`
with `-p epRFut1=35,epRFut2=75` against `r100b`; about 15 h each.
Prediction (register, before the run): +4 +- 10 pooled, LOS >= 95% less likely than not (35 : 65).
Result, pooled (lab `pool_results.py`): +12.3 +- 9.4 (2000 games, LOS 99.49%, pentanomial 32 / 213 / 447 / 268 / 40).
Batches: b1 +0.7 +- 13.5 (W/D/L 208 / 586 / 206), b2 +24.0 +- 13.1 (246 / 577 / 177); their difference is 2.4 standard
errors (about 1 in 65 by chance, same builds and conditions, disjoint openings): noted, the pooled number is the one
planned. Prediction wrong (too low), as for S87: the second pessimistic miss in a row for R.
Reading: LOS >= 95%: R is adopted by the committed rule (merge of the defaults 35, 75 into rel100 on the user's
request). The gain of the narrower horizon margins does not shrink with depth: 10k +6.2 (S82), 10+0.1 +6.1 (S87),
60+1 +12.3 +- 9.4 (S89). The margin predictions assumed a gain that falls with depth; for the d1, d2 margins it does
not. R2 (25, 60; +8.0 at 10k, nodes -4.5%) is the next form, at 10+0.1 against the new base.
Results in `C:\Learn\Data\results\memo\rfptab-lowdR-r100b-tc60-b1` and `-b2`.

**S90.** RFP R2 (25, 60 at d1, d2) against R (35, 75) directly at 10k nodes (2026-12-09), the screen of the step after
R was adopted (S89). MEMO, SelfPlay `SelfPlay-rfptab.exe` (69d8bd4), `lowd-R2.cfg` against `lowd-R.cfg`, 4 shards x
1600 pairs, openings 0-6399 of `open-moves-uniq.fen` (as S82 .. S84).
Prediction (register, before the run): +1.0 +- 5.0.
Result: +1.8 +- 5.0 (12800 games, W/D/L 4371 / 4123 / 4306, 50.3%). Prediction right (within).
Reading: the step R -> R2 is within the noise, as the plateau of S82 .. S84 said (R +6.2, R2 +8.0, R3 +7.4 against the
old rel100). Below the committed bar (+5): no timed test of R2; R stays the form, the d1, d2 margins are closed.
Results in `C:\Learn\Data\results\memo\lowd-R2-R-10k`.

**S91.** LMR under king pressure, `lmrkp` k 2 at 10+0.1 (2026-12-09): the LMR level 2 lower in nodes where the side to
move has 2+ pieces on the other king's zone (the diagnostic: wrong reductions 1.9x more frequent there). SPRT [0, 5] on
MEMO, hash 16, `lmrkp` fast (8aa4270) as `lmrkp-k2` with `-p epLmrKA=2` against `r100b`, openings from 52981.
Prediction (register, before the run): +1.5, H0 more likely (65 : 35).
Result: -6.6 +- 7.7 (4124 games, W/D/L 1091 / 1864 / 1169, pentanomial 168 / 482 / 803 / 478 / 131), H0 after 9 h. No
crash reported. Prediction right for the decision, too high (-6.6 against +1.5, at the edge of the interval).
Reading: the repairs are real but rare (under 0.5% of the reduced searches); the +2.3% nodes cost more than they bring.
Like the RFP and futility forms (S86, S88), king pressure as a search condition does not pay. k 4 and S 1 not tried;
`lmrkp` not merged. 200 targeted games had given +17 +- 24: the gain in king-attack positions, if any, does not
carry to normal games.
Results in `C:\Learn\Data\results\memo\lmrkp-k2-r100b-tc10`.

**S92.** `improving`, RFP form at 10+0.1 (2026-12-09): RFP margin 20 lower when the static score of the side to move rose
over two plies, 20 higher when not (`-p epImpRF=20,epImpNRF=20`; at d1 15 / 55 against R's 35, up to d6), nodes -7.1%.
SPRT [0, 5] on MEMO, hash 16, `improving` fast (f69b39d) as `improving-rf20` against `r100c`, openings from 62981.
Prediction (register, before the run): +2, H0 more likely (60 : 40).
Result: -9.6 +- 8.9 (2956 games, W/D/L 751 / 1372 / 833, pentanomial 113 / 353 / 607 / 313 / 92), H0 after 6.6 h.
Prediction right for the decision, too high.
Reading: the narrower RFP in improving nodes costs more than its 7% nodes bring, as every narrowing beyond R did (S84,
S90 at d1, d2; S85 at d3 .. d6). The improving split does not make narrower margins safe here. The forms in the other
direction remain: futility wider when improving (`epImpFut`, prunes less) and less LMR when improving (`epImpLmr`).
Results in `C:\Learn\Data\results\memo\improving-rf20-r100c-tc10`.

**S93.** `improving`, LMR form at 10+0.1 (2026-12-10): one ply less reduction in improving nodes (`-p epImpLmr=1`, 60% of
the nodes), perf nodes +15.6% at depth 10. SPRT [0, 5] on MEMO slot 2, hash 16, `improving` fast (f69b39d) as
`improving-lmr1` against `r100c`, openings from 82981.
Prediction (register, before the run): -3, H0 (80 : 20).
Result: -19.4 +- 11.9 (1648 games, W/D/L 393 / 770 / 485, pentanomial 68 / 213 / 330 / 169 / 44), H0 after 3.7 h.
Prediction right for the decision, far too high.
Reading: a broad cut of the reductions costs about its nodes and more (+15.6% nodes, -19 Elo); the adaptive LMR level
does not absorb it, and the improving nodes are not where the reductions go wrong. As with the LMR start and level forms
that reduced less (S33, S34), the reductions in Barbarossa are at their local optimum on broad conditions.
Results in `C:\Learn\Data\results\memo\improving-lmr1-r100c-tc10`.

**S94.** `improving`, futility form at 10+0.1 (2026-12-10): futility margin 30 wider in improving nodes (`-p epImpFut=30`,
fewer quiet moves pruned there), perf nodes +4.9% at depth 10. SPRT [0, 5] on MEMO slot 1, hash 16, `improving` fast
(f69b39d) as `improving-fut30` against `r100c`, openings from 72981.
Prediction (register, before the run): -1, H0 (75 : 25).
Result: -4.1 +- 6.5 (5362 games, W/D/L 1416 / 2467 / 1479, pentanomial 169 / 683 / 1034 / 632 / 163), H0 after 11.8 h.
Prediction right for the decision, a bit high; the value is what the node rule gives (+4.9% nodes, about -4).
Reading: a wider futility margin where the static score rises buys nothing for its nodes; with S92 (RFP form) and S93
(LMR form) no lever of the improving flag gains. `improving` is closed; the branch stays (the flag is a tool for a later
late move pruning try).
Results in `C:\Learn\Data\results\memo\improving-fut30-r100c-tc10`.

**S95.** Root best move deprioritized deeper, `hrootw` at 10+0.1 (2026-12-10/11): the root history overflow replaced by
form 3 (`-p epHRoot=3`: a new best move and a fail high at the root set its entry to `maxBound`, sorted last among the
quiet moves, without halving the table), perf nodes +1.1% at depth 10. SPRT [0, 5] on MEMO slot 2, hash 16, `hrootw`
fast (2972d03) as `hrootw-h3` against `r100c` (10c84a8), openings from 92981.
Prediction (register, before the run): about +1, H0 (65 : 35).
Result: -0.3 +- 4.3 (12582 games, W/D/L 3305 / 5960 / 3317, pentanomial 387 / 1557 / 2433 / 1509 / 405), H0 after
27.6 h. Prediction right. 2 time losses of `r100c`, none of `hrootw-h3`, no crash (games not read: since the bestmove
fix about 4 time losses in 47,000 games of `r100b` / `r100c`, the rare overrun near a low clock of the register, not
growing).
Reading: a stability bias at the root, if any, is below 3 Elo at 10+0.1; the root overflow of the history stays as it
is (S29). Closed.
Results in `C:\Learn\Data\results\memo\hrootw-h3-r100c-tc10`.

**S96.** Score grain 1 cp, `grain1` at 10+0.1 (2026-12-15/16): no rounding of the static eval (was 4 cp), zero windows
of 1, the null move trigger (-60) and improved margin (8) kept in cp, its window one grain (fail hard: the result reaches
`nmb` only so). Branch `grain1` cc9e77c on rel100 cf63ee3; perf nodes 9439687 (+5.5%, expected +3 .. +10%). SPRT [0, 5]
against the frozen base `r100d` on MEMO, hash 16, openings 142981-152980: H0 after 4852 games, **-5.1 +- 7.0** (nElo
-7.1), LOS 7.7%, 10.8 h. Prediction +1, H0 about 65%: H0 right, the value a little low. No timeouts, no crash.
Reading: the finer score does not pay for the 5.5% larger tree (fewer ties at a bound, more re-searches); the grain of
4 stays. A grain 2 was the follow-up only for a run near 0 with a positive trend: not given. Closed.
Results in `C:\Learn\Data\results\memo\grain1-r100d-tc10`.

**S97.** QS delta cut at a possible promotion, `qsdpromo` at 10+0.1 (2026-12-16/17): no delta cut in the middle branch
(deficit bishop .. queen) when the mover has a pawn on its 7th with the square ahead free or a capture onto the 8th.
Branch `qsdpromo` a326907 on rel100 c86d6be; perf nodes 8978611 (+0.37%); 0.51% of the old cuts blocked; at 10k nodes
+0.3 +- 9. Non-regression SPRT [-5, 0] against the frozen base `r100d` on MEMO, hash 16, openings 152981-162980: H1
after 7256 games, **+2.2 +- 5.5** (nElo +3.2, pentanomial 207 / 858 / 1469 / 870 / 224), LOS 78%, 16.1 h. Prediction
+0.5, H1 about 85%: right. No time losses or crashes reported in the summary.
Reading: the bug fix (the TODO of the delta cut) costs nothing measurable and may help a little in promotion endings.
Adopted by the rule (merge, compiled default; no 60+1 run): before the merge the cheaper form (register).
Results in `C:\Learn\Data\results\memo\qsdpromo-r100d-tc10`.

**S98.** Family B attack terms, `katkb` at 10+0.1 (2026-12-17/18; eval, register "Family B"; TUNING-HISTORY 83): the 30
Bthin terms (attacks on pieces and on the king zone with x-rays) with attack slices in `posLazy`, branch `katkb` a013918
(ee3976b + rel100 c32456e), against the frozen base `r100e`; perf 8978611 neutral, 9102538 compiled; -12.8% nodes/s on
MEMO; at 10k nodes +20.6 +- 5.1. SPRT [0, 5] on MEMO, hash 16, openings 162981-172980: H0 after 1966 games, **-15.7 +-
10.9** (nElo -22.2, pentanomial 81 / 248 / 382 / 223 / 49), LOS 0.2%, 4.3 h. Prediction +6 +- 7, H1 about 50%: wrong,
by 22 Elo. No time losses or crashes reported in the summary.
Reading: the rule "timed = 0.3 .. 0.45 of the 10k gain" (j5, chksm) does not carry over: -12.8% speed costs about 12
Elo here and the eval gain at 10k nodes mostly does not reach the time control (shallower search, the terms' gain may
need depth). The 10k node match does not price speed; for costly terms the speed is the first number. Family B as an eval
term: rejected in this form; open only in pruning (Y4) or in a much cheaper form.
Results in `C:\Learn\Data\results\memo\katkb-r100e-tc10`.

**S99.** Family B attack terms, `katkb` at 60+1 (2026-12-18/19; eval, register "Family B"; TUNING-HISTORY 83): the
same builds as S98 (`katkb` a013918 against `r100e` 9fff9e8), 60+1, hash 64, 500 rounds (1000 games, read once at the
end), openings 172981-173480, MEMO: **+2.8 +- 14.0** (nElo +4.3 +- 21.5), LOS 65%, pentanomial 26 / 112 / 207 / 138 / 17,
15.4 h. Prediction -6 +- 15: right (within), neither above +5 (a cheaper form worth it at long time controls) nor
below -10 (B closed as an eval term): inconclusive.
Reading: 18 Elo better than at 10+0.1 (-15.7 +- 10.9), about one combined standard error: a hint that B's gain grows
with depth or its speed cost weighs less, not a finding. S98's decision stands (rejected in this form); B stays open in
a much cheaper form or in pruning (Y4). A second 60+1 batch was not run: LOS 65% is far from the 95% that would call
for one.
Results in `C:\Learn\Data\results\memo\katkb-r100e-tc60`.

**S100.** Family C cheap flag Ck-e, `cke` at 10+0.1 (2026-12-19; eval, register "Family C"; TUNING-HISTORY 84): 4
terms (`ewCeM`, `ewCeO`, `ewCeVM`, `ewCeVO`: a piece of a side losing by the engine's threat rule while the enemy has a
safe check square; only the new weights fitted), branch `cke` 9309aef against the frozen base `r100f` (rel100
1b5b926); perf 8978611 neutral, 9034206 compiled; speed 0.987 on MEMO; at 10k nodes +7.8 +- 5.0. SPRT [0, 5] on MEMO,
hash 16, openings 173481-183480: H0 after 3752 games, **-6.8 +- 7.7** (nElo -9.7), LOS 4.3%, pentanomial 121 / 470 /
758 / 415 / 112, 8.3 h; one time loss of cke, no crashes. Prediction +5 +- 6, H1 about 60%: wrong, by 12 Elo.
Reading: unlike S98 the speed cost (1.3%, about 1.5 Elo) does not explain it: the 10k gain did not reach the time
control at all. The rule "timed = 0.3 .. 0.45 of the 10k gain" (j5, chksm) would have given +2 .. +4; the result is
1.3 standard errors below that, so a small 10k gain (under about +10) does not predict a timed gain. Ck-e as an eval
term rejected.
Results in `C:\Learn\Data\results\memo\cke-r100f-tc10`.

**S101.** Threat moves reduced less by LMR (family D3), `thrmv` at 10k nodes (2026-12-19/20; register block "Eval",
D1 / D3): a quiet move whose piece attacks from its target an undefended enemy piece or one worth more is reduced 1
(`epLmrThr` 1) or 2 plies less. SelfPlay `thrmv` 934ec68 with `thrmv-d31.cfg` / `thrmv-d32.cfg` against `thrmv-off.cfg`
(= rel100's search), 12800 games each at 10k nodes, openings 0-6399, MEMO slots 1 and 2. Census before: threat moves
11 .. 13% of the reduced searches, their fail highs confirmed by the full re-search about 4x as often; perf nodes +7.0%
and +12.2%. Prediction: -1 +- 5 and -3 +- 5. Result: **1 ply -4.9 +- 5.0** (W/D/L 4327 / 3966 / 4507; shards -12 .. +1),
**2 plies -4.4 +- 5.0** (4273 / 4092 / 4435). Both predictions right (within).
Reading: the better ordering of the reductions does not pay for the nodes, as the other LMR forms here (S91, S93); the
adaptive LMR already takes the share. By the rule (below +2) D3 closed; D1 not played (its census: futility prunes
threat moves as often as the others, a rescued move fails high in 0.17%, +18% nodes). Family D's threat signal in
pruning closed with D2 (covered by `epRFutT`, king pressure S86, S88). Branch `thrmv` stays local.
Results in `C:\Learn\Data\results\memo\thrmv-d31-10k`, `thrmv-d32-10k`.

**S102 .. S111, S114 .. S116.** Ring eval matches (2026-12-20 .. 24; eval, register block "Ring eval" with the full predictions and
readings; TUNING-HISTORY 86). All on MEMO, fast builds, at 10+0.1, hash 16 (S116: 60+1, hash 64); pentanomials in the register.

| No. | Match | Test, openings | Prediction | Result |
|---|---|---|---|---|
| S102 | `ring` f05fc86 against `r100f` 70d731e | 1000 games, 183481-183980 | -70 +- 35 | **-86.2 +- 16.7**, right |
| S103 | `ringmc03` 09f42a9 against `ring` | SPRT [0, 5], from 183981 | +15 +- 15 | H1, 1178 games, **+42.4 +- 15.9**, too low |
| S104 | `ringmc1` e8ba0a2 against `ringmc03` | SPRT [0, 5], from 203981 | +8 +- 15 | H1, 1570 games, **+27.5 +- 12.6**, too low |
| S105 | `ringmr03` 0116a7c against `ringmc03` | SPRT [-3, 2], from 193981 | +3 +- 12 | stopped by the user at 7200 games, LLR -0.48, **-1.4 +- 5.9**, right |
| S106 | `ringmc3` 8c49157 against `ringmc1` | SPRT [0, 5], from 213981 | +5 +- 15 | stopped by the user at about 5465 games, LLR 1.70, **+6.9 +- 7.0** (at 5398 games), right |
| S107 | `ringmc3` 8c49157 against `r100f` 70d731e | 2000 games, random order | -20 +- 20 | **+1.2 +- 12.5**, a little too low; 1 time loss of `ringmc3` |
| S108 | `ringmp3` a99e3ce against `ringmc3` 8c49157 | SPRT [0, 5], from 223981, random order | +3 +- 12 | H1, 5542 games, LLR 2.98, **+9.7 +- 6.8**, right (upper half); 1 time loss of `ringmp3` |
| S109 | `ringx` b720bb7 against `ringspd` c2b51f2 | SPRT [0, 5], random order | +4 +- 10 | H1, 3174 games, LLR 2.98, **+14.4 +- 8.7**, at the upper edge |
| S110 | `ringmc3s64` b1a4e26 against `ringmc3` 8c49157 (ring scale 64 against 55) | SPRT [0, 5], random order | +2 +- 10 | H1, 10906 games, LLR 2.95, **+5.9 +- 4.7**, right |
| S111 | `ringmc3s47` 875617d against `ringmc3` (ring scale 47 against 55) | SPRT [0, 5], random order | -6 +- 10 | H0, 3072 games, LLR -2.95, **-10.0 +- 9.0**, right |
| S114 | `ringb2` 33fd9a1 against `r100f` 70d731e | 2000 games, random order | +29 +- 18 | **+46.0 +- 12.3**, at the upper edge |
| S115 | `ringb2s74` 268189e against `ringb2` 33fd9a1 (ring scale 74 against 64) | SPRT [0, 5], random order | +1 +- 8 | H0, 2294 games, LLR -2.98, **-12.0 +- 9.7**, below the range |
| S116 | `ringb2` 33fd9a1 against `r100f` 70d731e, **60+1** | 1000 games, random order | +32 +- 18 | **+35.9 +- 16.2**, right |

Reading: the pure ring eval with Texel weights is behind the HCE; fitting all its weights to Stockfish's move choice pays
in play, more weight on it pays more (early H1 stops overstate both), from lam 1 to 3 only a little; a ridge against extreme
weights is neutral. With `ringmc3` the ring eval is level with the HCE (S107; from -86 in S102), at search margins tuned
for the HCE: it becomes the main line of the eval work. The PST refit in the same fit pays too (S108): it stays free in
later move-choice fits. New terms (safe checks, pins to the king, discovered checks) pay more than their time (S109).
The ring scale 55 was too small: 64 is the new value (S110, S111); 74 loses
to it (S115), the scale is closed.
All steps together put the ring eval clearly ahead of the HCE (S114, a fixed match, so no early stop bias): the gains of ring
against ring carry over. Part of it should be speed (eval cache and tables; `j5spd2`, +3.4%, is in `ringb2` and not in `r100f`), so it
is hardly all eval quality. Merged into `rel100` 2026-12-23. The gain holds at 60+1 (S116); the difference to 10+0.1,
-10 +- 20, is within the errors, so a shrinking with time is not shown. All in self-play, not yet against other engines.
Results in `C:\Learn\Data\results\memo\<run>`.

**S112.** How much of a futility change the adaptive LMR takes back (2026-12-23; user's question, after reading Chilo's futility
model). `rel100` 1b5b926, deterministic perf build, depth 10, the first 250 roots of roots-500 in 10 groups of 25 (each group one
process), `epFutil1 .. 6` by `-p`, under the adaptive LMR and with `epLmrFix` 11. Node totals against the current margins of the
same LMR (34.6M adaptive, 39.3M fixed), 95% bootstrap over the groups:

| Futility | Adaptive | Fixed 11 | Ratio adaptive / fixed |
|---|---|---|---|
| Off | +63.6% [+57.8, +69.8] | +97.9% [+83.5, +112.6] | -17.3% [-23.5, -10.5] |
| x 1.5 (36 .. 1152) | +6.4% [+3.6, +9.3] | +9.2% [0.0, +18.4] | -2.5% [-9.2, +5.6] |
| 16, 32 at d1, d2 | -2.7% [-4.6, -0.7] | -9.6% [-15.5, -4.3] | +7.6% [+1.3, +15.6] |
| 24/48/76/80/80/80 (F2) | -5.2% [-7.4, -3.1] | -5.0% [-12.7, +2.5] | -0.2% [-6.3, +7.1] |

Trace (`-l 2`, same node totals): node weighted mean level 9.94 now, 9.93 with F2, 11.09 with futility off (level 15: 6.4%, 7.2%,
20.6% of the nodes); with the current margins 2042 steps up, 10 down.
Reading: the controller works against a change of the tree size, in both directions; with futility off it takes back about 28% (in
log nodes), for small margin changes it is clear only for 16, 32. The cause is not the re-search penalty but the ramp (S36): a
pruned move gives no credit, so more pruning climbs more slowly. Margins are judged with the adaptive LMR on. Caveats: level 11 is
not the mean level of the adaptive runs, and only 10 groups; nodes, no strength.
Data and scripts in `C:\Learn\Data\measurements\search\futlmr` (`an.py`, `lev.py`).

**S113.** Futility tail of the ring eval against the HCE (2026-12-23): do the margins fit `ringb2` (33fd9a1, scale 64)? 4000 of the
50k roots (`roots\depth`), `SelfPlay -P --perf-quiet -d 4`, perf builds of `ringb2` and `rel100` 1b5b926 on the same roots; measure
as experiment 5 of `Search/RFP-MARGIN-MODEL.md`; 3102 roots with both static evals within 300 and not in check.

| | d1 | d2 | d3 | d4 |
|---|---|---|---|---|
| Harmful at the current margins, HCE | 7.70% | 3.48% | 0.93% | 0.26% |
| Harmful at the current margins, ring | 6.61% | 4.51% | 1.19% | 0.26% |
| Difference (paired se) | -1.10 (0.50) | +1.03 (0.39) | +0.26 (0.19) | 0.00 (0.05) |
| Margin at 2% risk, HCE / ring | 56 / 52 | 64 / 76 | 72 / 76 | 84 / 84 |

Reading: the tails are about the same (d1 a little safer, d2 a little riskier, both about 2 to 3 se), so scale 64 gives no reason to
rescale the futility margins. Says nothing about RFP, null move and QS delta (the other tail), and the risk does not predict
matches (S80, S85). To repeat if the ring scale changes (75 s with 8 processes).
Data and scripts in `C:\Learn\Data\measurements\search\futlmr` (`q`, `tail.py`).

**S117.** RFP tail of the ring eval against the HCE (2026-12-24): the other tail, from the data of S113 (no new run). The value
v_d of a root is the best of its quiet and other moves at depth d; a cut is wrong when static - v_d is over the margin (upper
bound, beta must lie in the gap). Roots within 300, not in check, with a piece; own hanging pieces found in Python (close to
`ownHanging`, not the same code).

| | d1 | d2 | d3 | d4 |
|---|---|---|---|---|
| Nothing hanging (2244 roots): wrong at the current margins (35, 75, 150, 200), HCE | 9.05% | 2.45% | 0.62% | 0.40% |
| the same, ring | 19.79% | 3.16% | 0.94% | 0.36% |
| Difference (paired se) | +10.74 (0.80) | +0.71 (0.34) | +0.31 (0.20) | -0.04 (0.08) |
| Own piece hanging (829 roots, margin + 100): difference | +0.12 (0.27) | +0.12 (0.12) | +0.12 (0.21) | +0.24 (0.17) |

The ring eval needs 50 at d1 for the risk that 35 has with the HCE (9.0%). It is no offset of the static eval (mean difference
ring - HCE -0.4 +- 0.9 cp for the mover) but the d1 value: the bulk of static - v1 lies higher (quantiles 50 / 75 / 90%: 8 / 28 / 48
against 4 / 16 / 32), in all phases. d3 a little the same way, d2 and d4 hardly: an odd depth effect, so perhaps the moving bonus
(`epMovingMid`, `epMovingEnd`, tuned for the HCE) is too large for the ring eval; not tested.
Nodes on 250 real roots, depth 9, 10 groups (95% bootstrap): `epRFut1` 50 +3.7% [+1.0, +6.6]; futility 16, 32 -3.2% [-5.9, -0.6]
(on tests.fen +3.4%, -7.0%: 50 positions are too few).
Reading: the first margin with a measured reason to change under the ring eval; the risk did not predict matches before (S79 ..
S81, S85), so games decide (register "Search margins for the ring eval").
Scripts in `C:\Learn\Data\measurements\search\futlmr` (`rfptail.py`, `rfpshift.py`), nodes in `...\search\ringmarg`.

**S118.** RFP and futility at d1, d2 under the ring eval, at 10k nodes (2026-12-24; after S117). SelfPlay `ringb2` 33fd9a1 (normal
build), each against `rmarg-off.cfg` (compiled values), MEMO slots 1 and 2, 4 shards x 1600 pairs, openings 0-6399.

| Form | Change | Nodes | Prediction | Result |
|---|---|---|---|---|
| R50 | `epRFut1` 50 (35) | +3.7% | -1 +- 5 | **-0.3 +- 5.0**, W/D/L 4431 / 3926 / 4443 |
| F16 | `epFutil1`, `epFutil2` 16, 32 (24, 48) | -3.2% | +2 +- 5 | **-2.3 +- 5.0**, 4404 / 3906 / 4488 (12798 games, one pair short in shard 2) |

Reading: no gain from either, both predictions right (within). Neither follows its nodes (about -4 and +3 by the rule of S79 ..
S82), in the direction the risk says, but the errors do not exclude the node rule. The margins at d1, d2 are on a flat top for the
ring eval too: the doubled d1 risk of S117 costs nothing visible. Closed by the rule (below +2); `epRFut1` 25 not played (its
condition was R50 below -5).
Results in `C:\Learn\Data\results\memo\rmarg-R50-10k`, `rmarg-F16-10k`.

**S119.** The moving bonus and the d1 effect of S117 (2026-12-24). `epMovingMid` = `epMovingEnd` = 156 is 19.5 cp for the side to
move, a value from the HCE. `ringb2` perf build with both at 0, 78, 156, 234 (`-p`), 1568 of the roots of S113 (|static| <= 300 at
156, not in check, with a piece; hanging pieces not taken out), static - v_d as in S117:

| Bonus | 0 | 78 (9.8 cp) | 156 (19.5 cp) | 234 (29.2 cp) |
|---|---|---|---|---|
| Mean of static - v_d (cut at 60 cp), d1 / d2 / d3 | -18.8 / -8.0 / -10.4 | -8.5 / -6.1 / -1.7 | +1.5 / -4.1 / +6.6 | +10.8 / -1.8 / +14.2 |
| Wrong at the RFP margin of d1 / d2 / d3 (35, 75, 150) | 5.9 / 3.3 / 0.6% | 10.6 / 3.8 / 0.8% | 19.0 / 4.2 / 1.0% | 30.0 / 4.7 / 1.6% |
| Nodes, 250 real roots, depth 9 (95%) | | -3.4% [-7.0, +0.7] | 0 | +7.5% [+4.2, +10.8] |

104 (13 cp): nodes -4.9% [-7.3, -2.9]; 208: +4.9% [+1.7, +8.3].
Reading: the bonus moves the d1 and d3 values against the static eval, d2 hardly. Half of it brings the d1 risk to about that of
the HCE. The means of d1 and d2 meet at about 110, the smallest odd / even swing. That says how consistent the eval is
between depths, not strength; games decide (register "Search margins for the ring eval").
Data and script in `C:\Learn\Data\measurements\search\ringmarg` (`tq`, `tn`, `tempo.py`).

**S120.** The moving bonus under the ring eval at 10k nodes (2026-12-24; after S119). SelfPlay `ringb2` 33fd9a1 (normal build), each
against `tempo-off.cfg` (156, the compiled value), MEMO slots 1 and 2, 4 shards x 1600 pairs, openings 0-6399.

| Form | `epMovingMid`, `epMovingEnd` | Nodes | Prediction | Result |
|---|---|---|---|---|
| T78 | 78 (9.8 cp) | -3.4% | +3 +- 5 | **+7.5 +- 5.0**, W/D/L 4532 / 4011 / 4257 |
| T234 | 234 (29.2 cp) | +7.5% | -6 +- 5 | **-23.7 +- 5.1**, 4058 / 3813 / 4929 |

Parabola through the three points: top at 81 (95% 19 .. 108), +7.5 there; 104 +6.8, 52 +6.4 (interpolated, not played).
Reading: T78 within its prediction, T234 far below. The bonus of the HCE is too large for the ring eval; 78 is at the top of the
curve, and the values around it are too close to separate. The loss of T234 is much larger than its nodes say. Above +5: SPRT at
10+0.1 by the rule; a 10k gain under about +10 does not predict a timed one (S98, S100).
Results in `C:\Learn\Data\results\memo\tempo-T78-10k`, `tempo-T234-10k`.

**S121.** The moving bonus 78 in timed games (2026-12-25; after S120). `ringb2-t78` (`ringb2` fast 33fd9a1 with
`epMovingMid`, `epMovingEnd` 78) against `ringb2` (156), same binary, MEMO, 10+0.1, hash 16, SPRT [0, 5], openings random order.
Given up at the interim of 13800 games, no decision: **+2.2 +- 4.2** (LOS 85%, LLR -0.34, W/D/L 3894 / 6099 / 3807).
Prediction +3 +- 8 right.
Reading: probably slightly better, not proven. About 75-80% of the continuations to the cap of 20000 games would have ended without
a decision either.
**Adopted by the user as an exception to the rule** (which knew only H1 and H0): no code, no speed price, a loss of more than 2 Elo
unlikely (about 2%). No passed SPRT: do not count it as a proven gain. (The same games give an LLR of about +5.2 for [-5, 0], but
that test was not set before the start.)
Compiled in on branch `ringb3` (7b54f15, from `rel100` 2f8fc01, local): perf nodes 8385174 = `ringb2` with the two parameters.
The HCE code shares the constants, so its eval changes too (not in use).
Result in `C:\Learn\Data\results\memo\ringb2-t78-ringb2-tc10`.

**S122.** Null move trigger and QS delta margin under the ring eval, risk and nodes, no games (2026-12-25). Branch `nqpar` c39e2d7
(from `rel100` ec11c2b, local): the constants as parameters `epNulTrig` (-60: null move only with static >= beta - 60 cp) and
`epQsDelta` (100); defaults identical, 8385174 nodes. HCE side: `r100f` with the same patch (8978611 nodes, as before).
Null move: 3063 roots of S113 (|static| <= 300, not in check, with a piece); beta = static - x, the null move searched as the engine
does (QS at d2 .. d4, 1 ply at d5, 2 at d6), "wrong" = it fails high but the full search of depth d stays below beta. Ring eval:

| x = static - beta | -60 | -30 | -15 | 0 | 30 | 60 |
|---|---|---|---|---|---|---|
| Fails high, d2 .. d4 | 0.0% | 0.0% | 0.0% | 4.1% | 26.0% | 59.3% |
| Fails high, d5 | 0.2% | 0.8% | 1.5% | 8.3% | 28.3% | 51.1% |
| Fails high, d6 | 0.6% | 1.5% | 3.4% | 10.4% | 29.3% | 48.8% |
| Wrong of these, d2 / d3 / d4 / d5 / d6 | - | - | - | 33 / 49 / 47 / 31 / 16% | 6 / 9 / 11 / 10 / 4% | 2 / 4 / 6 / 5 / 2% |

The HCE is about the same. Below beta the null move at d2 .. d4 cannot work: the opponent stands pat in the QS, so its value is at
most the static score (less the moving bonus on both sides). The trigger -60 buys there only a wasted search (and the threat
killer), at d5, d6 a cut in 1 .. 3%.
QS delta: 3643 positions behind a random legal reply (not in check, |static| <= 600): how often the QS value without the cut is over
static + best capturable piece (as `qsDelta` counts it) + margin. Random replies are often blunders, so the levels are too high;
the comparison counts:

| Margin | 0 | 50 | 75 | 100 | 150 | 200 |
|---|---|---|---|---|---|---|
| HCE | 11.5% | 8.0% | 6.5% | 5.6% | 3.7% | 2.9% |
| Ring | 10.3% | 7.1% | 5.9% | 4.7% | 3.4% | 2.5% |

Nodes, 500 real roots, depth 9, 20 groups (95% bootstrap; compiled values = 0):

| `epNulTrig` | -90 | -30 | 0 | +16 |
|---|---|---|---|---|
| Nodes | +1.0% [-0.2, +2.5] | -0.9% [-2.6, +0.5] | **-2.2% [-3.9, -0.7]** | +6.9% [+3.5, +10.7] |

| `epQsDelta` | 50 | 75 | 150 | 200 |
|---|---|---|---|---|
| Nodes | -1.9% [-4.2, +0.2] | -0.9% [-2.1, +0.5] | +0.6% [-1.2, +2.3] | +1.6% [-0.6, +3.8] |

Reading: neither margin is off because of the ring eval. The trigger is too low for either eval: 0 saves nodes and gives up almost
no cuts; over 0 real cuts are lost. The delta margin is flat; about 80 would have the HCE's risk. Strength not measured.
Aspiration window: the third margin named before does not exist in play, `useAspirWin` is False since 2013 (`Search/Core.hs`; S60,
parked).
Data and scripts in `C:\Learn\Data\measurements\search\ringmarg` (`nqin.py`, `nqrun.sh`, `nqrisk.py`, `nqnodes.sh`, `nqnodes.py`,
`nq`, `nqn`, `nqexe`; the patch `nqpatch.py`).

**S123.** Range of the ring eval against the mate scores (2026-12-25, the user's question: checked for the HCE, S47, S57; does it still
hold?). It holds: `posEval` clamps every static score, ring, HCE and specials, to +-`evalMax` = 19744 < 20000, after all sums and
scales. The packed sums cannot overflow either (mid and end 32 bits each, 2^31; the king products are at most about 151 x 360^2 =
2 x 10^7, the largest single weight is 29307).
Measured (`nqpar` c39e2d7 with compiled values = `rel100`): hill climb on the score over reachable material, up to 9 queens: exactly
19744 reached with 6 and 7 queens, never more; up to 5 queens at most 19668 (HCE at the same places 10000 .. 17000). 308980 self-play
positions of `ring1-a`, `ring1-b`: at most 3396 (HCE 3912), lone king specials at most 18780. So the clamp never acts in real games.
Side finding: the extreme pawn weights of the free move-choice fit (register "Extreme weights in all lam > 0") are visible in won
endings. A side with pieces against only pawns loses 160 .. 360 cp when its passed pawn goes from the 5th to the 6th rank, where the HCE
gains about 30 (K+Q+R+Pd5 v K+P 980, d6 688, d7 736; HCE 1072, 1104, 1132): `ringPm`, column "no pieces", mid -7384, -6199, -2446,
-24929. The other way: pawns d7, e6, f7 +1920 cp (HCE +620), `ringPc` mid 29307. In 2999 real positions of the first kind 5 have
HCE > 600 but ring < 300; no position has opposite signs with both over 200. Effect on play not measured.
Data and scripts in `C:\Learn\Data\measurements\search\ringmax` (`gen.py`, `gen2.py`, `real.py`, `probe.py`).

**S124.** The extreme passer weights tamed, `ringb4` 498027b (2026-12-25, after S123; from `rel100`, local; no games). Changed: `ringPm`, column
"opponent without pieces", mid -7384 / -6199 / -2446 / -24929 (ranks 2-3, 4, 5, 6-7) -> -6000 for all; `ringPc` for two own pawns
beside or one rank ahead of a pawn on rank 6-7: (-15294, 5755) -> (1264, 564), (29307, 5997) -> (7506, 7614), twice the single pawn's
value (as the fit has it for the neighbour cells; 35 and 21 rows, no measurable loss).
Where the penalty came from (the fit's data): the 6th / 7th rank passer of a side with ONE minor piece against pawns scores only
0.826 (eval says 0.864 with the penalty, 0.906 without); with more pieces 0.99 .. 1.00. The mid part is linear in the phase, so the
fit's answer to the minor piece grew with rooks and queens.
Safe passer pushes on `ring1-a`, `ring1-b` positions, mean change of the static eval (share of pushes losing over 30 cp):

| Push | Pieces | HCE | Before | `ringb4` |
|---|---|---|---|---|
| 5th -> 6th | with R or Q (4912) | +47 (1%) | **-210 (100%)** | **+52 (4%)** |
| 5th -> 6th | one minor (2014) | +51 (1%) | -72 (78%) | +35 (11%) |
| 4th -> 5th | with R or Q (2733) | +32 (3%) | +76 (1%) | +30 (5%) |

Losses where the four weights act (se): held-out move choice SF -0.19% (0.06), T1 -0.36% (0.10), T3 +0.01% (0.07); Texel
validation +5.8%, +5.0%, training +8.4% (the minor piece case; 5% of the rows). Other forms: no penalty at all Texel +5.1 .. +8.0%, T3
+0.14%; -10000 Texel +6.6 .. +10.2%, T3 -0.04%; free per rank = the old weights.
Engine checks: 195506 positions, 8481 change, all but 8 pieces against pawns only, mean 49 cp, at most 764; colour flip 0
differences; no warnings. Perf nodes 8385174 as `rel100`: `tests.fen` has at least 5 pieces per side in every position and cannot show
the change; 60 endings pieces against pawns -0.8%, 60 small endings -2.0% nodes (depth 10).
Data and scripts in `C:\Learn\Tune\ringdata\tame`.

**S125.** Three general checks of the ring eval (2026-12-25; `ringb4` 498027b, no games, nothing changed in the engine). Positions: 80000 from
the validation files of `ring1-a`, `ring1-b` (not in the fit's training part), 10000 per class of 1, 2, 3, 4, 5-6, 7-8, 9-11, 12-14
pieces (without pawns and kings); 7200 further roots with all their legal moves (200017 positions). Reference: Stockfish 18, depth
8 (roots: MultiPV over all moves). The score rebuilt from features (815 + the 7 of `ringXs` + PST) is the engine's within 2 cp in 95%
(the engine rounds to 4), so contributions of single weights can be read.
**Result: no second gross fault like the passers of S123.** The largest errors against Stockfish are tactics (mates), not weights.
1. Support against effect. Per weight it says little: many features are exact or nearly exact sums of others (`r3OAdj*_3` -2892 / -5785 against
   `r3OSup*_3` 2868 / 5688 and `r3OFw*_3`: large, but the sums are ordinary). So per position: how far the fit's data (information
   matrix of the Texel loss, prior 100 cp per feature) leave its score open: median 12 cp, 99% 47 cp, 99.9% 80 cp; after any legal
   move median 15, 99% 97 cp. The most open ones: the two pawn cells and the column pieces against pawns of S124 (found again without
   looking for them), and after moves the attacks of or on queens (`r4TmQQu` in 91% of the 0.2% most open).
2. Disagreement. Each eval with its own best multiplier per class: ring closer to Stockfish than the HCE up to 8 pieces (rms win share e.g.
   0.1477 against 0.1529 at 4), equal at 9 and more; against the game results better at 1 and 2 pieces, no clear difference elsewhere.
   (Without the multipliers the ring looked worse with 9+ pieces: only scale.) Both evals are too large there against results: ring x0.84
   at 9-11, x0.70 at 12-14 pieces, HCE x0.92, x0.76; near 1 below.
3. Moves. Change of the static score of quiet moves (up to 400 cp worse than the best) against Stockfish's: correlation ring 0.24 .. 0.29,
   HCE 0.10 .. 0.22, ring better in all 8 classes. Large jumps with a large error are attacks on pieces (a move that leaves a piece
   attacked): work of the search.
Factors of whole groups relative to material, PST and reach (1 = right), against Stockfish / against results (se 0.04 .. 0.22), and the change of the
loss on the other half of the positions when all factors are applied:

| Class | Tendency, both judges agree | Loss on the other half |
|---|---|---|
| 3 pieces | king attack 0.74 / 0.53, mobility 1.51 / 1.51 | -2.7% / -1.8% |
| 5-6, 7-8, 9-11 | pawn cells 0.80 / 0.79, 0.80 / 0.77, 0.83 / 0.69 | -1.9% / -0.6%, -1.2% / -0.6%, -1.0% / -0.2% |
| one minor piece against pawns | passers 1.95 / 1.84, own king 0.40 / 0.52 | -4.1% / **+5.2%**: not confirmed |

The judges disagree on the attacks on pieces (`r4T*`): Stockfish 1.2 .. 1.3, results 0.64 .. 0.68 with 7 and more pieces. Single weight,
both against it: `r3Pm3_1` (passer on the 6th / 7th, opponent with one kind of piece left) overrated by 0.053 (0.010) / 0.040 (0.010) win
share where it is over 40 cp (458 positions).
Reading: small, spread over groups and mostly by number of pieces, which one mid / end pair per weight can hardly follow; nothing to
repair by hand, input for the next fit.
Tool defect found: `TuneSGD -X` of a ring build writes wrong `ew*` columns and "Term sum not linear in the weights" (`dmid`, `dend` are
right; `eval` is the ring eval of that build: against `ringb4`, with the old bonus and passer weights allowed for, median 2 cp, 99% 10 cp, max 19
in 10000 positions; the rest not explained). The eval check of AGENTS.md (`eval` column) still works; feature exports for a fit need an HCE build (as the fit used) or a repair.
Data and scripts in `C:\Learn\Tune\ringdata\checks` (`c1` .. `c6`, `common.py`).
Repaired 2026-12-25 on branch `rexp` 2a22d7c, merged into `rel100` 0c29602 the same day (perf nodes 8385174 as before, perft right) and deployed: the probes set single HCE weights to 1, which the ring eval ignores, so every column got
the whole ring sum. A ring build now writes two columns, `ewRingMid` (weights 1, 0) and `ewRingEnd` (0, 1): the fit tools subtract and drop
`ew*`, so the base left over is the moving bonus and the PST (HCE builds: the PST of the HCE and its bonus), features from Python as before.
Checks on 25003 positions after moves: ring sum = Python features x compiled weights (815 + 7) exactly in all; eval against the linear
sum at most 1.02 cp; `ringmcy.py feat` runs unchanged (3000 rows, base = `const` within 1 cp, features equal); an HCE build of the same source
gives the older HCE export's values in the 40 common columns, 0 differences. No engine code changed (`Eval.Core` exports two more names).

**S126.** Which correction terms on top of the linear ring eval? (2026-12-25; the user's idea: terms which act only where the linear form
is most distorted; no games, no engine change.) Base: `ringb4` with all terms, weights fixed. Data of the ring fits: 956502 Texel rows and 76269
move-choice roots for the coefficients (results + 3 x move choice, as the fits), 634055 rows and 95674 roots of the validation part for the
numbers below (loss change, negative = better; several forms looked at on it, so slightly favourable). 11 groups of terms (passers, own king, king attack, king
products, mobility, pawn cells, threats, reach, safe checks and pins, bishop pair, material + PST), each times one of 18 regions (phase shapes,
queens off, few pieces, rook / minor endings, one minor against pawns, pawn count, material lead) or cut off above 50 / 100 cp.

| Correction | Results | Move choice SF / T1 / T3 |
|---|---|---|
| material + PST x 1.05 without queens (1 value) | -0.11% | -0.06 / -0.07 / -0.07% |
| true exchanges, one value each (6 values) | -0.38% | -0.02 / -0.03 / -0.03% |
| all imbalances (13 values) + queens off | -0.30% | -0.11 / -0.12 / -0.14% |
| seven small ones together (rook endings: passers +10%, pawn cells +17%; safe checks and pins above 50 cp x 0.2; pawn cells above 50 cp x 0.8; one minor v pawns: passers +15%; ..) | -0.13% | -0.04 / -0.05 / -0.06% |
| all of it (21 values) | -0.42% | -0.14 / -0.16 / -0.18% |
| for comparison: factor on the whole score per material class (104 .. 1404 values) | -0.57 .. -1.07% | **+1.5 .. +2.6%** |

Exchange values found: queen against one minor piece -103 cp, queen against rook -42 cp for the queen's side, queen against rook and minor +12 cp, against two
rooks +22 cp, rook against one minor +11 cp, rook against two minors -15 cp. Queen against rook overrated: the same as finding 42 / 43 under
the HCE (-77 cp, -0.23%).
Ceiling: boosted trees on the results alone, from the score -0.36%, + phase and piece counts -1.60%, + all group sums -2.28%. So most of what
a non-linear form can gain at this level depends on the material, little on the single groups; and most of the material part is a scale (how much a lead is worth),
which spoils the move choice as the score jumps at every trade. (The scale of 1.0.0, finding 37, also looked bad in move choice and
gave about +4 Elo: move choice is not a safe judge of scales.)
Not useful alone, against the tendencies of S125: king attack, mobility and pawn cells with few pieces (0.00 .. 0.02%).
Not covered: distortions inside a group (single weights, one side's king attack with or without its queen).
Scripts: `C:\Learn\Tune\ringdata\corr` (`red.py`, `scr.py`, `joint2.py`, `ceil.py`, `mat.py`).

**S127.** Exchange values and the factor without queens built in as parameters, branch `rimb` 25d3e0c (2026-12-25, after S126; from `rel100`, local; no
games yet). `epNoQ` = 11 (material + PST x 1 + 11/256 without queens), exchange values in cp for the side with the queen (or the rook), mid = end,
only for exactly these piece differences: queen v rook `epXQR` -90, v one minor `epXQm` -150, v two rooks `epXQRR` 25, v rook + minor `epXQRm`
13, rook v minor `epXRm` 14, v two minors `epXRmm` -18. Compiled 0 = off.
Values: joint fit (results + 3 x move choice) -108, -278, 26, 13, 14, -18, +4.3%. (S126 took differences of 2 minors or more
as 2 and gave cp after the drawishness scale, so other numbers there.) The queen values are large because most of these positions have few
pawns, where the drawishness scale takes up to two thirds; seen from the results the queen's side is overrated by 40 .. 80 cp against a rook and 80 .. 130 against a
minor piece while the eval says 0 .. +300 (e.g. queen v minor at +200 .. +300: 0.724 real, 0.878 predicted), not above +450. Rounded down to -90, -150 for
positions with many pawns; a grid shows hardly a loss: held-out results -0.33 .. -0.35%, move choice -0.08 .. -0.10%. Refitting the
piece values with them: results worse (-0.14% instead of -0.35%), left out.
Checks: off 8385174 nodes and 0 of 40000 static scores different from `rel100`; on: 8059292 nodes, change of the static score as computed in Python (within
5 cp in 99.98%, max 7; the engine rounds to 4), 0 changes in 16543 positions where no rule applies, 0 colour flip differences in 20000; time -0.1%
+- 0.2 (26 alternating pairs); no warnings; 40 smoke games without errors.

**S128.** Null move trigger 0 and QS delta margin 50 at 10k nodes (MEMO, 2026-12-25; runs `nqpar-N0-10k`, `nqpar-Q50-10k`, SelfPlay `nqpar`
c39e2d7, each config against `nqpar-off.cfg` = compiled -60, 100; 12800 games each, openings 0-6399, 95% at game level):

| Config | WDL | Elo | Predicted |
|---|---|---|---|
| `epNulTrig` 0 | 4392 / 3989 / 4419 | **-0.7 +- 5.0** | +3 +- 5 |
| `epQsDelta` 50 | 4361 / 4084 / 4355 | **+0.2 +- 5.0** | 0 +- 5 |

Both predictions right within their errors, both under +2: closed by the rule, the compiled values stay. The 2% fewer nodes of S122 did
not show as strength (2% is worth less than these runs resolve). Of the search margins screened for the ring eval only the moving
bonus moved anything (S120, S121): RFP and futility at d1, d2, null move trigger and QS delta are flat around the compiled values.

**S129.** Left/right mirrored positions as extra training data? (2026-12-25, the user's question; Python, no games.) The ring features are the same for a
position and its mirror image; only the PST sees the side (40000 positions without castling rights: the difference is the PST's within 4 cp
in 99.4%, the rest not looked into). The eval of the two differs by 22.6 cp on average (median 16, 99% under 96), although without castling rights
(98% of the self-play positions) they are worth exactly the same.
Doubling the data by mirroring gives exactly a symmetric PST (convex loss), so no new information for the ring weights; it can be had by tying the
weights. Held-out loss, PST refitted with the ring weights fixed (weak ridge, so the free refit is the control, itself a little overfitted):

| PST | Results | Move choice SF / T1 / T3 |
|---|---|---|
| free refit (control) | +0.147% | -0.034 / +0.031 / -0.070% |
| symmetric (= mirrored data) | +0.351% | +0.114 / +0.348 / -0.039% |
| penalty on the left/right part 1e-5 | +0.112% | -0.042 / +0.039 / -0.110% |
| penalty 1e-4 | +0.136% | -0.009 / +0.138 / -0.139% |
| `ringb4`'s PST, left/right part x 0.75, no refit | -0.032% | 0.000 / +0.029 / -0.070% |

So the left/right part is mostly signal: it stands in for something the rings do not see (not identified), and full symmetry loses. A quarter of it
is noise at most; a soft penalty is worth about 0.03%, nothing to play for. Not tested: ring weights refitted with a symmetric PST.
Seen on the way: of the 76269 move-choice training roots only about 1% have an |eval| over 400 (`mcy_roots.py --max-score 400`) and 6.5% have 0 or 1
piece: won endings are practically missing there, which fits the passer fault of S123, S124.
Scripts: `C:\Learn\Tune\ringdata\lr` (`m1.py`, `m2.py`, `m3.py`, `ends.py`).

**S130.** Move-choice roots from endings and a limit for rare weights (2026-12-25, the user's go; Python, no games, no engine change).
- Roots: 48889 (train) and 11793 (validation, other files) from `ring1-a`, `ring1-b`, 1 .. 7 pieces, 69% with |score| 400 .. 2000. Stockfish 18 scored
  all legal moves (MultiPV, 100k nodes for train, 300k for validation; 21 min together on mini). In a 200-root sample at 2M nodes 5 moves (median)
  are within 50 cp of the best, only 14% have a single best move. Target = softmax of the scores (400 asinh(cp / 400), T 50). Moves
  the weights cannot change (mates, known wins, |v| > 5000) are left out: with them the loss was only about them.
- Fit: `nf.py`, `solve.py`, second order around `ringb4`: 815 ring weights, the 7 `ringXs` and the PST together, loss, gradient and Hessian of every data
  part once (about 3 min), then any mix and ridge in seconds (before: about 75 min per setting, `ringXs` apart). Eval equal to the earlier one,
  gradient and quadratic model checked against numbers.
- Limit: ridge on a weight's effect over the rows where it occurs (tau cp) instead of over all rows. Weights with under 1000 rows change by at
  most 1 cp (tau 1, 2) instead of 59 (old ridge, htau 2), held-out losses equal or better.

| Held-out change against `ringb4` | Results | Move choice SF / T1 / T3 | Endings | Static choice in endings |
|---|---|---|---|---|
| old ridge, htau 2, no endings | -0.12% | -0.12 / -0.22 / -0.34% | | |
| limit tau 1, no endings | -0.14% | -0.13 / -0.26 / -0.33% | +0.01% | 0.0 cp |
| limit tau 1, endings x 0.3 | -0.14% | -0.15 / -0.27 / -0.34% | -0.23% | -0.2 cp |
| limit tau 1, endings x 1 | -0.10% | -0.17 / -0.29 / -0.36% | -0.68% | -1.2 +- 0.8 of 68.5 cp |
| limit tau 1, endings x 3 | +0.12% | -0.16 / -0.23 / -0.29% | -1.55% | -2.2 +- 0.9 cp |

- Against it: on the independent check positions (S125) the static score of every refit, also without the endings, fits Stockfish's depth 8 score about 2% worse with 1 .. 8
  pieces (se 0.1 .. 0.2), while results there are level or better and quiet moves a little better (-0.1%). Not explained; it is not the passers alone nor the PST alone.
- The rare weights are needed as they are: shrinking those under 1000 rows towards 0 (n / (n + 1000)) makes the choice among quiet moves 3.0% worse (se 0.1). So
  the limit holds them at their present values, not at 0, and the attacks on queens (`r4T*Q*`) are no suspects.
Reading: about 1 .. 3 Elo by the usual rate (10 per 1% move choice), not worth a match of its own. The best ridge is the tightest one tried, so the
fit is limited by data, not by the form of the limit.
Scripts: `C:\Learn\Tune\ringdata\ends` (roots, labels, features), `C:\Learn\Tune\ringdata\nfit`.

**S131.** The ring fit with all self-play positions, and the weight of the move choice again (2026-12-25; Python, no games). The unused 12 files of `ring1-a`,
`ring1-b` added: 1895652 Texel rows instead of 956502 (conversion checked on a file done before: identical). Fit as S130, around `ringb4`, limit
tau 1, endings x 1. Held-out change against `ringb4`:

| Data, weight of the move choice | Results | Move choice SF / T1 / T3 | Endings |
|---|---|---|---|
| half 1 (S130), 3 | -0.10% | -0.17 / -0.29 / -0.36% | -0.68% |
| half 2 alone, 3 | -0.06% | -0.23 / -0.32 / -0.44% | -0.72% |
| both, 3 | -0.18% | -0.26 / -0.36 / -0.49% | -0.90% |
| both, 6 | +1.12% | -0.52 / -0.52 / -0.81% | -1.26% |
| **both, 2.2** | **-0.66%** | **-0.09 / -0.24 / -0.29%** | **-0.72%** |
| both, 1.5 | -1.17% | +0.16 / -0.03 / +0.01% | -0.50% |
| both, 0.75 | -1.78% | +0.66 / +0.46 / +0.66% | -0.09% |

- The data pays: about twice the gain on results, a third more on the move choice.
- The gain on results at a smaller weight is not a rescaling: the size of the eval stays (x 0.999) and -1.13% of -1.17% (-0.64 of -0.66%) remain with each eval
  at its own best multiplier.
- The open point of S130 (refits fit Stockfish's score worse with few pieces): the changes at weight 3 are about 10 cp per position and hardly
  point towards Stockfish's score, so most of the loss is added scatter; with both halves it gets smaller, at weight 2.2 the total is +1.1, +0.4, -0.3, -4.0%
  (0 .. 2, 3 .. 4, 5 .. 8, 9+ pieces). Quiet moves of the check positions: 2.2 -0.01%, 1.5 +0.33%, 0.75 +0.75%.
- Which weight? The matches of finding 86: 0.3 -> 1 (results +0.3, move choice -1.35%) +27.5; 1 -> 3 (results +1.5, move choice -1.0%) +6.9 +- 7.0. Two steps, two
  unknowns: about 20 Elo per 1% move choice, 9 per 1% results, very rough. With it: weight 3 about +9, 2.2 +10, 1.5 +11, 6 +2: flat between
  1.5 and 3. 2.2 is the choice as every held-out measure gains. Several settings were compared on the same held-out data, so a little favourable.
Weights: `w-s5.npz` (`lam2.2-t1-k1`), scripts `conv.py`, `s3.py` .. `s6.py` in `C:\Learn\Tune\ringdata\nfit`.

**S132.** Branch `ringb5` f957148 (2026-12-25, from `ringb4` 498027b, local): the fit `lam2.2-t1-k1` of S131 compiled in, 1511 of 1644 ring weights and 721 of
768 PST entries changed (mostly by little). Checks: the generator reproduces `ringb4`'s tables from the fit's start values; change of the static
score as in the fit (40000 positions, 99.95% within 5 cp, max 17; the change itself 12.4 cp rms, max 104), colour flip 0 differences in
20000, five perft counts right, perf nodes 8330337, nodes/s +0.7% +- 0.4 against `ringb4` (20 alternating pairs), safe passer pushes with a
won piece as in `ringb4`, no warnings, 16 smoke games clean.
Ring weights are compiled in, so there is no 10k screen from one binary; a timed SPRT with two builds, as for the candidates before.

**S133.** Two engine fixes merged into `rel100` on the user's request (2026-12-25), without a match; perf reference now 8394761 (before 8385174).
- `mdist` ca86756: mate scores with the distance (21024 - 4 per ply from the root, one step = one score grain, at least 20000; in the TT
  relative to the node; the UCI distance from the score). Checked on 225 mates in 1 .. 5: never shorter than deep Stockfish, 5 longer at depth 11.
  Play-outs at 20 ms, 60 random starts each, all won: KQK 21.6 -> 6.0 moves, KRK 9.0 -> 10.7 (+1.7 +- 0.3, cause not known, max 19). Nodes on
  tests.fen +0.11%, all from mate scores (step 0 gives the old count); nodes/s +0.3% +- 0.2. Mate distance pruning is in the code, off (`useMateDist`):
  80% fewer nodes in won positions at depth 10, but no fewer moves to mate (KRK +0.6 +- 0.3, KQK -0.2 +- 0.1).
  Logs: a mate is now |score| >= 20000, not = 20000 (`log_roots.py`, `mate_time3.py` in BarbarossaTuning still test the old value).
- `kbpk` 88be6ab: bishop(s) and rook pawn(s) with the wrong bishop against the lone king = 0, when the king is at the corner or wins the race to it.
  60000 random positions against the Syzygy tables: 7917 of 15019 draws found, no won position scored 0; colour flip right. The special evals are now
  selected by a decision tree (root: both sides have pieces -> none applies): same scores, not faster (the lists were already fused), but new ones
  cost normal positions nothing. Nodes as before; nodes/s -0.9% +- 0.1 here, -0.0% +- 0.3 in the session's run (same tree: code layout).
  Left: deep searches of these draws still show up to 76 cp, from the QS delta cut (a capture out of a "known win" is worth more than a queen);
  own branch `qskw`.
Merged engine: perft right, mates and static scores equal to the two branches, no warnings.

**S134.** `rimb-10k` (MEMO, 2026-12-25; `rimb` 25d3e0c, `rimb-on.cfg` against `rimb-off.cfg`, 12800 games at 10k nodes): 4334 / 3962 / 4504, **-4.6 +- 5.0**.
Predicted +2 +- 5: the interval -9.6 .. +0.4 hardly touches it. Closed by the rule (below +2). Exchange values (results -0.38%, move choice level) and the
factor without queens (-0.11%, -0.06%) were tested together, so the parts are not separated. Reading: a gain in results of this size with level move choice did not
become Elo, here rather the opposite; it lowers the trust in the rate "9 Elo per 1% results" of S131, which carries most of the
prediction for `ringb5` (results -0.66%, move choice -0.2%). That prediction (+6 +- 8, S132) stays as written.

**S135.** `qskw` 1cf8f1a merged into `rel100` on the user's request (2026-12-25), without a match: no QS delta cut when the static score is a known win of the
opponent (at most -10000, `lkBase`). The cut assumes that a capture brings at most a queen; against the lone king it can turn a known win into a draw
(promotion next to the king), so the drawing capture was never tried. Depth 12, positions from the Syzygy tables, 40 draws and 40 decided each:
wrong bishop draws at exactly 0: 38 instead of 20 (the other 2 unchanged), all 40 wins kept; KRPvK, KRvKP, KPPvK, KNPvK, KPvKP, KQvKP about as before
(one KRvKP win seen a depth later). Nodes on tests.fen the same (8394761), nodes/s +0.3% +- 0.3. Merged engine: perft right, scores as on the branch, no warnings.
Not covered: alpha above a known win for the side to move (a capture of the last piece may reach it), the same assumption from the other side; not measured.

**S136.** `ringb5-ringb4-tc10` (MEMO, 2026-12-26; `ringb5` fast f957148 against `ringb4` fast 498027b, 10+0.1, hash 16, SPRT [0, 5]): H1 after 4102
games, **+11.8 +- 7.8** (nElo +16.1 +- 10.6, LOS 99.85%, W/D/L 1229 / 1783 / 1090, pairs 126 / 471 / 770 / 506 / 178, 9.2 h). Predicted +6 +- 8, H1 more likely
than not: right. The size is probably too high, as always when an SPRT stops early at H1. By the rule `ringb5` is adopted; the merge waits for the user's
request. It contains the weight changes of `ringb4`, whose own match (`ringb4-ringb3-tc10`, SPRT [-5, 0]) still runs. Reading: the refit with
all 1.90M rows, the ending roots and the move choice at weight 2.2 is a gain together; the parts are not separated. About as S131's rates said (+10), so
the doubt raised by `rimb` (S134) is not confirmed for a refit of all weights; two cases do not settle the rate.

**S137.** `ringb5` f957148 merged into `rel100` on the user's request (2026-12-26), before the end of `ringb4-ringb3-tc10`: for `ringb5` to be weaker than the
`ringb3` weights, `ringb4` would have to lose about as much as `ringb5` gained (12 measured). If `ringb4` loses, the passer weights are looked at again on
top of `ringb5`. Perf reference now **8330789** nodes (`ringb5` alone 8330337, `rel100` before 8394761). Checks of the merged engine: the code difference
to `ringb5` is exactly the changes made on `rel100` since the fork (`mdist`, `kbpk`, `qskw` and the older ones), weight files as on the branch; perft right on
5 positions; 18794 positions against `ringb5`: static score different in 23, all wrong bishop draws now 0; at depth 1 419 differ, 389 of them mate
scores, 30 endings with 4 to 6 men; all 2643 zero scores in 20000 ending positions of the `kbpk` test still 0; no warnings. Not
measured again: speed (`ringb5` against `ringb4` +0.7% +- 0.4, S132).

**S138.** `rookp` 8dfb21c (local, from `rel100` 644710f, 2026-12-26; merged into `rel100` the same day on the user's request): two or more pawns of one side on the same rook file against the lone king are a
draw, when the front pawn alone draws (the KPK bitbase) and the lone king is on the pawns' file or the next one. Found while checking the wrong bishop
draw (S133): with two rook pawns the search gave the bishop away for a pawn ending scored about +250. A leaf under `onlyPawns`, normal positions do not
reach it. Exact solution for all 63 pawn sets on the file (0 of 30000 different from Syzygy): no false draw in 306464 won positions, 52% of the
52805 draws; without the condition for the king all draws, but also 1% of the wins (a pawn behind guards the square the king needs). Engine, 40000
positions of both colors and files: as the rule in every one; 19992 other pawn endings unchanged. Depth 12: of 300 draws 299 at exactly 0 instead of 166, 300
wins kept. Nodes on tests.fen the same (8330789), perft right, no warnings in the modules rebuilt, nodes/s -0.6% +- 0.4 (20 alternating pairs; the tree is the same, so
this is layout or noise). No match: too rare to measure. Scripts: `C:\Learn\Data\measurements\search\rookp`.

**S139.** A PST that depends on the own king, middle game part only (the user's idea, 2026-12-26; Python, no games, no engine change). Differences from the common
PST for the pieces beside the king, on top of `ringb5`: blend (the user's form: two differences, queenside and rank 3+, mixed by the king's square; 608
weights) and hard zones (queenside, centre, rank 3+; 912). Data and fit as S131 (move choice at 2.2, endings x 1), old weights refitted with them; control = the same
refit without zones. Features equal to python-chess in 3000 positions, gradient and curvature equal to numeric ones. The own king in these data, weighted by the
middle game phase: f to h on ranks 1, 2 70%, rank 3+ 20%, d and e 6%, a to c 4%.

| Held-out change against `ringb5` | Results | Move choice SF / T1 / T3 | Endings |
|---|---|---|---|
| control, no zones | -0.01% | -0.00 / -0.01 / -0.02% | -0.22% |
| blend, limit 1 cp | +0.02% | -0.03 / -0.02 / -0.04% | -0.23% |
| blend, limit 10 cp | +0.13% | +0.02 / +0.09 / +0.03% | -0.23% |
| hard, limit 1 cp | +0.01% | -0.06 / -0.04 / -0.08% | -0.21% |
| hard, limit 10 cp | +0.16% | -0.01 / +0.11 / -0.00% | -0.21% |

- Each half of the self-play data as the test of the other (0.95M rows each), zones against the refit without them, limit 10: fitted half -0.34%, other half +0.16% (blend);
  -0.47%, +0.22% (hard). So the noise costs more than the zones bring; half the difference is the gain with endless data: about 0.09% (blend), 0.12%
  (hard), some 1 Elo by the rate of S131. The rings, which hold the places of the pieces relative to both kings, already have nearly all of it.
- Blend or hard zones: no difference that matters; the jumps of the eval were not measured, there is nothing to smooth.
- Noise of today's weights, the same way (fits on disjoint halves, limit 1 cp): 0.15% of the results loss is left in a fit on all 1.90M rows, another doubling
  brings about 0.07%. The noise of the move choice part is not in it (the same roots in both halves). So 1 to 2 Elo for the next doubling, less for each further one.
Reading: closed in this form. Not tested: the enemy king, and pairs of king zones. More data pays little for the present form and does not rescue this one.
Scripts: `C:\Learn\Tune\ringdata\kzone` (`kz.py`, `judge.py`, `cross.py`, `var.py`).

**S140.** Quiet hash moves pruned by futility, a count without a change of the search (2026-12-26; `futtt` fc622f8, local, counters on `rel100`; perf nodes 8330789 as
`rel100`). Depth 10, the first 250 roots of roots-500 and the first 120 of pos400, 50.5M nodes; zero window futility nodes not in check:

| | roots-500 | pos400 |
|---|---|---|
| futility nodes | 2252773 | 1409449 |
| with a hash move | 651130 | 381758 |
| hash move quiet and prunable | 208224 | 79125 |
| of these from an upper bound (fail low) | 205225 | 77525 |
| bound or exact score below beta | 2954 | 1567 |
| **lower bound or exact score >= beta** | **45** | **33** |

78 of 3.66M futility nodes (0.002%), 62 of them returned a fail low. Reason: the margins grow with the depth and the static score is the same, so with the same window
the move would have been pruned at the smaller depth too and could not have failed high there. The other hash moves come from fail lows and say nothing about the
move. Chilo's exemption of the first move has nothing to act on here; no lever built, closed. Data: `C:\Learn\Data\measurements\search\futtt`.

**S141.** The hash move of a fail low, ordering scan (2026-12-26; `ttfl` 6220ef7, local, from `rel100`; parameter `epTTLow`, off identical, 8330789 perf nodes). S140
showed that nearly all quiet hash moves in futility nodes come from fail lows; a fail low stores the first move of the node, which was not found better than any
other. Forms: 1 = such a move is not used as hash move; 2 = stored only when it was already the hash move or comes from the internal search, else the entry has
no move; 3 = 2 without the internal search for a node whose entry has no move. `hist_scan.py`, fixed LMR level 11, depth 10, against off:

| Form | openings: cuts at move 4+ | late cuts | nodes | real games: cuts at move 4+ | late cuts | nodes |
|---|---|---|---|---|---|---|
| 1 | +0.007 | +0.076 | +3.8 +- 1.7% | +0.021 | +0.055 | +6.0 +- 2.6% |
| 2 | -0.003 | +0.006 | -0.3 +- 1.3% | -0.006 | +0.024 | -1.5 +- 1.7% |
| 3 | -0.006 | -0.003 | +0.3 +- 1.3% | +0.003 | +0.076 | +0.3 +- 1.8% |
| control: no threat sort | +0.127 | -0.047 | -0.5 +- 1.2% | +0.097 | +0.059 | -1.2 +- 3.0% |
| noise floor (S21) | +-0.03 | +-0.10 | 6% spread | +-0.065 | +-0.17 | 6% spread |

(cuts in percentage points, +- one standard error.) The control shows as before (S20: +0.115, +0.121), so the scan sees ordering; all forms are inside the noise.
Form 1 has more nodes on both sets, no better cuts: no reason to try it. Probable reason (not measured): the stored move is the first of our own ordering, so
without it mostly the same move comes first. No games, closed. Data: `C:\Learn\Data\measurements\search\ttfl`.

**S142.** Singular extensions, the count (2026-12-26; `sngl` 4676baa, local, from `rel100`; counters on `snglc` 79b7aa7). Switch `epSngD` (minimum remaining
depth, 0 = off: identical, 8330789 perf nodes), `epSngM` (margin in cp per remaining depth, 2), `epSngX` (plies, 1; 0 = only the check). Condition: hash move not
from a fail low, entry at most 3 plies shallower, no mate score, no futility in the node, ply below twice the draft; the other moves are searched in the node itself
with zero window below hash score - margin at depth (d - 1) / 2; all fail low = singular. 100 openings and 100 real positions, one process each, adaptive LMR.

Nodes against off (typical = geometric mean per position):

| Form | Depth | openings: typical, sum, worst | real games: typical, sum, worst, 3x and more |
|---|---|---|---|
| D6, check only (X0) | 10 | +3%, +3%, x1.5 | +9%, +7%, x1.9, 0 of 100 |
| D6 M2 | 10 | +51%, +46%, x4.3 | +74%, +88%, x17.1, 12 of 100 |
| D6 M1 | 10 | +61%, +55%, x5.4 | +88%, +101%, x28.9, 15 of 100 |
| D6 M4 | 10 | +35%, +32%, x4.6 | +57%, +68%, x22.5, 9 of 100 |
| D8 M2 | 10 | +24%, +20%, x4.7 | +37%, +32%, x10.5, 5 of 100 |
| D6 M2 | 12 | +40%, +43%, x2.4 (25 pos.) | +51%, +74%, x5.1, 4 of 25 |

Counts of X0 at depth 10, zero window nodes with remaining depth >= 6 in both sets: condition met 46041, singular 7905 (17%; 794 with no other legal move), other move at
or above beta already at half depth ("multicut") 7530 (16%), singular in check 3204 (41% of the singular). The node failed low in the end in 4.3% of the singular and 1.5%
of the other nodes.
Reading: the test itself is cheap and picks nodes where the hash move matters more; the extension is dear, with explosions in some real positions. Suspects, not yet
shown: the evasions (their line was extended for the check already) and the missing cut in the multicut case. Next forms: no singular extension in check; a cut
in the multicut case. Nodes only, no strength.
Data and scripts: `C:\Learn\Data\measurements\search\sngl` (`count.py`, `an.py`).

**S143.** Singular extensions, two forms against the cost (2026-12-26; `sngl` 90a6fd6, local; counters `snglc` c2e1d12). `epSngC` 1 = not in check nodes; `epSngB` 1 = a
zero window node fails high when a second move reaches beta in the test (both off: identical, 8330789; both 0 with D6: 11150426 as in S142). Same 200 positions
as S142, depth 10, nodes against off, typical with 2 standard errors:

| Form | openings | worst | real games | worst | 3x and more |
|---|---|---|---|---|---|
| D6 M2 (S142) | +51% (41 .. 62) | x4.3 | +74% (55 .. 94) | x17.1 | 12 of 100 |
| D6 C1 | +47% (38 .. 57) | x4.3 | +54% (40 .. 70) | x10.2 | 7 |
| D6 B1 | +47% (37 .. 58) | x4.7 | +69% (51 .. 89) | x17.1 | 10 |
| D6 C1 B1 | +43% (33 .. 52) | x4.6 | +48% (34 .. 63) | x11.8 | 6 |
| D6 C1 B1 M4 | +29% (22 .. 37) | x4.6 | +38% (26 .. 50) | x7.1 | 5 |
| D8 M2 (S142) | +24% (17 .. 30) | x4.7 | +37% (26 .. 51) | x10.5 | 5 |
| **D8 C1 B1** | **+21% (15 .. 28)** | x4.6 | **+28% (17 .. 39)** | x8.9 | 4 |
| D6 B1, no extension (X0) | -1% (-3 .. 2) | x1.5 | +4% (-1 .. 8) | x1.9 | 0 |

The cut is safe in this measure: of 7530 second-move cuts only 18 (0.24%) were in nodes which fail low in the full search (other not singular nodes 1.5% with the cut
ones). It pays about for the test, not more, so without the extension it is no lever. No extension in check takes out part of the explosions of the real positions,
not all. The main cost is the extension of ordinary singular moves: that is what a match must judge. Nodes only, no strength.

**S144.** `ringb4` 498027b (tamed passer weights, S124) against `ringb3` 7b54f15 (2026-12-25/26): MEMO, 10+0.1, hash 16, SPRT [-5, 0]: **H1** after 10860 games
(23.9 h), **+0.6 +- 4.5** (LOS 61%, LLR 2.97). Prediction +1 +- 4: right. Reading: the correction of the penalty on safe passer pushes costs nothing measurable and
gains nothing measurable: positions where these weights act are rare in games at this time control. The change was already in `rel100` with `ringb5` (S137); the
question is closed. Data: `C:\Learn\Data\results\memo\ringb4-ringb3-tc10`.

**S145.** Singular extensions at 10+0.1 (2026-12-26): `sngl` 90a6fd6 with `epSngD=8,epSngC=1,epSngB=1` (D8, not in check, second move cut; S143) against `r100g`
81c2424, MEMO, hash 16, SPRT [0, 5]: **H1** after 906 games (1.9 h), **+42.0 +- 15.4** (LOS 100%, pentanomial 20 / 64 / 194 / 137 / 38). Prediction 0 +- 10: wrong, far too
low: the 20 to 30% more nodes per depth were priced at 15 to 25 Elo, the gain of the better moves was not seen from node counts. An early SPRT stop
overstates the size; the sign is safe. Next: 60+1, 1000 fixed games. Data: `C:\Learn\Data\results\memo\sngl-d8-r100g-tc10`.

**S146.** Singular extensions at 60+1 (2026-12-27): the players of S145 (`sngl-d8` = `sngl` 90a6fd6 with `epSngD=8,epSngC=1,epSngB=1`, against `r100g`
81c2424), MEMO, hash 64, 1000 games fixed, concurrency 8, read once at the end: **+25.1 +- 13.5** (nElo +40.2 +- 21.5), LOS 99.99%, 53.60%,
W/D/L 240 / 592 / 168, pentanomial 17 / 86 / 231 / 140 / 26, 7 h 19 min. Prediction +30 +- 15: right. The gain is confirmed at the long time
control: adopted by the rule (LOS >= 95%); the compiled form is `sngl8` dce99c8, not merged yet. Data: `C:\Learn\Data\results\memo\sngl-d8-r100g-tc60`.

**S147.** `sngl8` dce99c8 merged into `rel100` (2026-12-27, on the user's request): singular extensions with `epSngD=8,epSngM=2,epSngX=1,epSngC=1,epSngB=1`
compiled in. The merged code differs from `sngl8` only by the identity. Perf reference now **9158623** nodes (as `sngl8`; before 8330789).
Perft right on the five standard positions, no warnings, the normal build plays over UCI.

**S148.** Pawn structure and pieces on top of the ring eval, Python screen (2026-12-30, the user's question about bad bishops, open and closed positions, backward pawns and
chains; no games, no engine change). 28 features in 5 groups, only their weights free (mid, end, from 0) on top of `ringb5`, data and mix of S131, ridge 10 cp
per active row. Checks: backward pawns and locked pairs equal to the engine's columns in 80935 rows, all features equal to a slow python-chess version in 3000.
Held-out change against `ringb5` (standard errors about 0.01 results, 0.02 T1 / T3):

| Fit | Results | Move choice SF / T1 / T3 | Endings |
|---|---|---|---|
| all | -0.16% | -0.05 / +0.02 / +0.04% | -0.07% |
| bad bishop (own and enemy pawns on its colour, fixed ones, blocked centre) | +0.02% | -0.03 / -0.00 / +0.03% | +0.00% |
| closedness (locked pairs, open files, pawns times pieces) | -0.08% | +0.00 / +0.02 / +0.02% | -0.05% |
| own or enemy piece before a pawn | -0.04% | -0.02 / -0.02 / -0.01% | -0.00% |
| backward and isolated on a half-open file, space | -0.06% | -0.01 / +0.01 / +0.02% | -0.01% |
| chains (base, head, direction to the enemy king) | -0.02% | -0.00 / -0.00 / +0.02% | +0.00% |
| all, move choice x 5 instead of 2.2 | +0.04% | -0.11 / -0.04 / -0.04% | -0.04% |
| control: the 7 terms of `ringx` (+14.4 timed, S109) taken out and fitted back | +0.16% | -1.02 / -1.09 / -1.00% | -1.29% |

- No group passes the rule written before (-0.05% on the mean of T1 and T3); expected were -0.35 / -0.20% for all. The control shows that the method would see
  terms worth something in the move choice.
- Many weights differ between the two halves of the data (backward on a half-open file +1.6 and -17.9 cp).
- Where it matters: by locked pawn pairs the new terms change the results loss by -0.17, -0.11, -0.06, -0.20, -1.74% (0, 1, 2, 3, 4+ pairs; the last 0.8% of the rows, error
  0.8 by game). The move choice does not follow (-0.11 +- 0.11%).
- The eval is too large in closed positions: best multiplier of `ringb5`'s eval 0.98, 0.97, 0.93, 0.88, 0.83 with 0, 1, 2, 3, 4+ pairs on the training rows, 0.97, 1.00, 0.91, 0.88, 0.84
  on the held-out ones. As a factor held out -0.16 +- 0.06% (2 pairs), -0.31 +- 0.18% (3), -0.44 +- 0.68% (4+): under 0.05% over all positions.
Limits: self-play leaves hold few closed positions (3+ pairs 3.4%); finding 81 (nine small terms gone, -10.9 at 10k, unseen by the fits) says that such a screen
does not exclude a few Elo. Reading: mobility, rings and pawn cells already hold most of these features. Scripts: `C:\Learn\Tune\ringdata\pstruc`
(`pf.py`, `chk.py`, `cache.py`, `fit.py`, `ctl.py`, `sub.py`, `scl.py`).

**S149.** Correction history, a count without a change of the search (2026-12-30; `corhc` 3d9bdaa, local, from `rel100`; perf nodes 9158623 as `rel100`). Tables by side to
move and key learn min or max(0, bound - static score) of every searched node (not in check, best move no capture, not near mate), weight min(16, d + 1) / 256, "fast" 4 times
that; "zeros" = also updated with 0 where the static score agrees. Read at the start of a node, not used. Measure: logistic model of "the node reaches b" from static
score - b (level and scale per depth) plus the corrections with a fitted multiplier, fitted on half of the games, log loss on the others; "wrong side" = predicted
side wrong. 120 stretches of 12 own moves in a row from `bsw-g1`, depth 10, tables kept over the 12 (193M nodes, 0.89M of them written).

| Correction | Log loss, all | d 1 | d 2 | d 3-4 | d 5+ | Wrong side, d 5+ |
|---|---|---|---|---|---|---|
| constant by side to move | -3.9 +- 0.8% | -0.9% | -1.8% | -5.6% | -8.2% | -10% |
| pawns, fast | -4.2 +- 0.8% | -1.0% | -1.8% | -5.5% | -8.2% | -10% |
| pawns, fast, no zeros | -2.4 +- 0.6% | -0.3% | -0.9% | -3.0% | -5.9% | -8% |
| pieces of each side | -4.8 +- 0.9% | -0.7% | -2.0% | -6.5% | -10.2% | -11% |
| last move | -4.3 +- 0.8% | -0.8% | -2.1% | -6.1% | -9.4% | -10% |
| all keys | -6.0 +- 1.1% | -1.2% | -2.5% | -8.2% | -12.7% | -13% |
| all keys beyond the constant (paired by game) | -2.15 +- 0.39% | -0.3% | -0.6% | -2.7% | -5.0% | -3.5% |

- About two thirds of the gain is one number per side to move: the static scores of a whole search tree are off in the same direction. The pawn key alone adds
  nothing to it (-0.24 +- 0.21%), pawns + pieces + last move -2.11 +- 0.39%.
- With empty tables and one search per position (200 positions, 33M nodes, slow rate) the keys were no better than the constant: they need time to fill.
- The gain is at remaining depth 3 and more: null move and the deeper RFP, less the futility at depth 1 and 2.
Limits: nodes cut by RFP are not seen (the search never learns their result); "all" weights depths over 3 eight times more than they occur; a better prediction is not
Elo. Data and scripts: `C:\Learn\Data\measurements\search\corh` (`games.py`, `run2.py`, `an2.py`, `pair.py`).

**S150.** Correction history in the engine, first games (2026-12-30; `corh` 837103f, `epCorr` off = 9158623 nodes as `rel100`, five perft counts right). C1 `epCorr=1,epCorrM=192`: one
constant by side to move; C2 `epCorr=2,epCorrM=64`: the sum of constant, pawns, pieces of each side, last move; at most 60 cp, used by null move, RFP and futility.

| Form | Speed, same tree (5 rounds) | Nodes, depth 9, 120 game stretches | 10k nodes, 1000 games against the compiled engine (openings 9000-9499) |
|---|---|---|---|
| C1 | -2.0 +- 0.9% | +1.1 +- 0.9% | 336 / 321 / 343, -2.4 +- 17 |
| C2 | -2.6 +- 1.1% | +1.5 +- 0.9% | 333 / 343 / 324, +3.1 +- 17 |

Both forms on the same openings. The games only exclude a large loss; at 10k nodes the searches are shallow, where S149 found the least gain. Other settings, nodes only:
C1 with weight 1 +1.5%, C2 with weight 1.5 +2.1%, C2 with cap 120 cp +3.0% (each about +-1%).

**S151.** A transposition table for several threads (2026-12-30; `smptt` bc9b3cc, local, from `rel100`; design `THREADED-SEARCH.md`). An entry is read once and then checked; its first word is stored xor (second word * odd constant).
One thread: perf nodes 9158623 as `rel100`, five perft counts right. Stress (8 threads, 32 positions in 4 cells, every entry's content follows from its key and nodes): wrong entries returned 357241 and 358660 of 24M hits with the old
table, 1 and 2 of 19M with the plain xor (predicted: its uncompared bits), 0 of 47M (3 runs) with the final form.
Speed, one thread, `t25.fen` depth 9, 14 blocks a b b a: -1.1% (median, 95% -1.2 .. -0.3) against `r100h`. A first form which built its result on the heap (+3.7% allocation) was replaced.
Method: a placebo first. The probe build `smpp` has the engine code of `r100h` and only other code in `Main/SelfPlay.hs`, and ran 6.7 +- 1.3% faster: against it the new table seemed to cost 6.5 .. 8%. So speed differences of a few %
between two builds can be code layout; compare against more than one build of the base, and judge on MEMO.

**S152.** UCI option `Threads` (2026-12-30; `smp` 683c3cf, local, on top of `smptt`). One main thread as before, helpers with own history, eval cache and pawn hash, ended before `bestmove`; the main thread's move is played.
One thread: perf nodes 9158623. Stress over UCI (stop, ponderhit, resize, thread changes, quit; 1 to 8 threads): 1422 searches, no fault, idle after `bestmove`, stop answered in 1 ms (median).
Nodes per second (5 positions, interleaved): 489k with 1 thread, 1646k with 4 (x3.4), 2898k with 8 (x5.9); `r100h` 504k: -3% for one thread, not separated from code layout (S151). GC settings again without effect.

| Threads | Time to depth 13, adaptive LMR (24 positions) | Time to depth 12, `epLmrFix=11` |
|---|---|---|
| 2 | x0.91 (0.79 .. 1.05) | |
| 4 | x1.02 (0.90 .. 1.15) | x1.38 (1.18 .. 1.62) |
| 8 | x1.06 (0.97 .. 1.17) | x1.64 (1.38 .. 1.96) |

So the adaptive level uses up the gain in depth (probably: deeper entries of other threads refute reduced searches, the level falls, the trees get wider; not traced yet).
Correction (S153): not so. The threads do save nodes (x1.56 with 4), the time gain was lost to the slower cores of this PC under load, and the level is lower mainly because its ramp gets fewer nodes.

| 100 games, 3+0.03, hash 64, mini, concurrency 2 | Elo | W / D / L |
|---|---|---|
| 4 threads against 1, adaptive | +66.8 +- 51.2 | 41 / 37 / 22 |
| 4 threads with `epLmrFix=11` against 1 thread adaptive | +111.4 +- 53.7 | 48 / 35 / 17 |

Expected +60 and +80. One time loss, of the 1 thread side (4 ms over, at 0.03 s increment). Data and scripts: `C:\Learn\Data\measurements\search\smp`.

**S153.** The adaptive LMR level with several threads, traced (2026-12-30; `smp` 683c3cf with search counters on, log of the main thread, 24 game positions, `go depth`, this PC).
The level restarts at `epLmrIni` = 8 in every iteration and climbs a step per `epLmrLim` = 8500 net successes. With helpers the main thread needs fewer own nodes per iteration, so it gets less far:

| Draft 13 | Own nodes | Mean level | Last level | Re-searches of reduced |
|---|---|---|---|---|
| 1 thread | 151k | 12.48 | 14.38 | 0.51% |
| 4 threads | 96k | 11.68 | 13.79 | 0.39% |
| 8 threads | 77k | 11.12 | 13.58 | 0.40% |

At equal own nodes (20k, 50k, 100k) the level is the same: -0.21 +- 0.48 at most with 4 threads. In a second run at draft 12: equal at 20k and 50k, -0.8 +- 0.6 at 100k and 150k. So the ramp explains most of it; the explanation of S152
(entries of other threads refute reductions) is refuted as the main cause (fewer re-searches, not more), a small part is not excluded.

| Depth 12, 4 threads against 1 | Own nodes fewer | Time shorter |
|---|---|---|
| adaptive, as now | x1.56 (1.44 .. 1.68) | x1.03 (0.95 .. 1.11) |
| `epLmrLim=5400` on both sides | x1.43 (1.29 .. 1.58) | x0.96 (0.86 .. 1.08) |
| `epLmrFix=11` on both sides | x1.86 (1.62 .. 2.12) | x1.26 (1.14 .. 1.40) |

The shorter ramp with 4 threads: mean level 13.11 instead of 12.43 (1 thread 13.36), own nodes x1.06 fewer (0.98 .. 1.14): little to gain. With 1 thread it saves x1.15 (1.08 .. 1.23) nodes to the depth, which says nothing about strength.
Why the time does not follow: the main thread ran at 358 kn/s with 4 threads against 545 alone. Control: one engine next to three separate one-thread processes keeps 0.67 +- 0.04 of its speed, a thread of four 0.61 +- 0.02; a warm engine is
the same. So most of the loss is this PC under load (it was 0.84 in the fast spell of S152), about 8% the shared process. Time to depth on this PC is no measure for threads: use own nodes to depth, and the speed on MEMO.
Data: `C:\Learn\Data\measurements\search\smp\tr`.

**S154.** Correction history, form C1 (one constant by side to move, weight 3), SPRT on MEMO (2026-12-30/31): `corh-c1` = `corh` 837103f with `epCorr=1,epCorrM=192` against `r100h` 269a573, 10+0.1, hash 16, SPRT [0, 5], concurrency 4, openings random order.
H0 after 3160 games (786 / 1510 / 864), **-8.6 +- 8.5** (LOS 2.4%, LLR -2.96), 6 h 46 min. Prediction +2: too high. C1 is rejected. A stopped SPRT overstates the size of the loss a little; about 2% of speed (S150) explains only a part.
The count of S149 gave this constant -3.9% log loss against the static score: a better forecast of "at least b" did not make the pruning stronger. `corh-c2-r100h-tc10` still plays.

**S155.** Correction history, form C2 (constant, pawns, pieces of each side, last move, weight 1), SPRT on MEMO (2026-12-30/31): `corh-c2` = `corh` 837103f with `epCorr=2,epCorrM=64` against `r100h` 269a573, 10+0.1, hash 16, SPRT [0, 5], concurrency 4, openings random order.
H1 after 6618 games (1799 / 3166 / 1653), **+7.7 +- 5.8** (LOS 99.5%, LLR 2.96), 14 h 9 min. Prediction +8: right; the estimate of a stopped SPRT is somewhat too high. Goes to 60+1 with fixed games (`corh-c2-r100h-tc60`).
Smoke of that setup on mini (hash 64, 16 games): all terminations normal.

**S156.** Where one thread of `smp` loses speed (2026-12-31, during `smp-r100h-tc10`, interim -10.3 +- 7.6 at 3998 games; the user suspected the TT). The search tree with one thread is the same as in `r100h` (helpers and root rule off), so only speed can differ.
Binaries of the match flavour (fast, UCI, hash 16, one thread), 49 positions x 3, `go movetime 500`, a new process for every search, order rotated, 4 at a time on mini:

| Binary | Against `r100h` | Against `smptt` |
|---|---|---|
| `smptt` bc9b3cc (only the safe TT) | -1.9 +- 0.3% | |
| `smp` 683c3cf (the match binary) | -2.6 +- 0.4% | -0.7 +- 0.3% |
| `smp`, abort check in one function which is not inlined (probe, not committed) | -1.9 +- 0.4% | 0.0 +- 0.3% |

So the TT is the larger part (the user was right), the case of the helpers in `timeToAbort`, inlined in all inner loops, the smaller one, and that is repaired by the probe.
The deterministic perf build does not show it: `smp` -0.3 +- 0.8%, `smptt` -1.0 +- 0.6% against `r100h`, and the placebo `smpp` +5.1%. Speed for a match has to be measured on the match binaries.
Method: with one long lived process per engine `smp` against `smptt` gave -3.0% and -1.8% in two runs, each with an error of 0.8%: the speed differs from process to process, so a new process for every search.
2.6% of speed is worth about 3 Elo: the middle of the interim is worse than that, its upper end fits. Code layout is still a part of all these numbers. Scripts: `fresh.py`, `fastcore.py`, `four.py`, patch `smpb-abortcheck.patch` in `C:\Learn\Data\measurements\search\smp`.

**S157.** The speed loss of one thread repaired: `smpf` a89d252 (2026-12-31, local, from `smp` 683c3cf; `smp` stays as it plays). Two changes: the abort check of the inner loops in one function which is not inlined (`checkAbort`), and the whole TT read with the check of the move likewise (`ttProbe`, `Moves/Internal/Base.hs`).
Match binaries as in S156, 49 positions x 3, new process for every search: `smpf` **+0.6 +- 0.4%** against `r100h`, +3.3 +- 0.4% against `smp` (`smp` -2.6 +- 0.4%).
Cause of the TT part, by probes (49 positions x 1 each, errors 0.5 .. 2%): the safety itself costs nothing (without the xor and the multiplication -0.4 +- 0.6%); `smpf` with the old table and the old call +2.0 +- 0.5%; the table is aligned to cache lines, allocation equal. It is the code around the read, inlined three times in the large search functions.
No use: the lookup inlined (-0.6 +- 1.3%), a plain comparison for "not found" (-0.6 +- 1.9%), functions aligned to 64 bytes (`-fproc-alignment=64`: `r100h` +0.1 +- 1.3%, `smpf` -1.2 +- 0.5%).
Checks: perf nodes 9158623, five perft counts right, `Hash/TransTab.hs` unchanged since its stress (S151), UCI stress 1231 searches with 1 to 8 threads without a fault, stop answered in 1 ms (median), smoke 16 games normal, no warnings.

**S158.** One thread of the thread support does not lose, SPRT on MEMO (2026-12-31): `smpf` a89d252 (option `Threads` not set) against `r100h` 269a573, 10+0.1, hash 16, SPRT [-5, 0], concurrency 4, openings random order.
H1 after 1814 games (512 / 873 / 429), **+15.9 +- 10.9** (LOS 99.8%, LLR 2.96), 3 h 52 min. Prediction 0 +- 4, H1 75 : 25: the decision right, the value far above it.
The +15.9 is not a gain to count on: the search tree with one thread is the same and the speed +0.6% (S157), worth about 1 Elo; a run stopped early by H1 overstates. The result says "not worse by 5", no more.
Likewise the distance to `smp` (-10.3 +- 7.6, stopped by hand) is about 26 +- 13 Elo, while 3.3% of speed explain about 4: chance in both runs is the likely reading, not proved.

**S159.** Correction history, form C2, at the long time control on MEMO (2026-12-31 .. 2027-01-01): `corh-c2` = `corh` 837103f with `epCorr=2,epCorrM=64` against `r100h` 269a573, 60+1, hash 64, 2000 games fixed, concurrency 4, openings random order, read once at the end.
431 / 1211 / 358, **+12.7 +- 9.4** (LOS 99.6%), 29 h 15 min; one time loss of `r100h` (at most one point of 2000, no influence on the decision). Rule fixed before the start (above 0): **adopted**; it passes the usual rule (LOS >= 95%) too.
Expected +5 +- 8: inside. With +7.7 +- 5.8 at 10+0.1 (S155) the gain does not shrink in longer games; that it grows is not shown (difference 5 +- 11).

**S160.** 2 threads against 1, MEMO (2027-01-01): `smpf` a89d252 on both sides, 10+0.1, hash 64, 1000 games fixed, concurrency 2, next to S159, openings random order.
401 / 459 / 140, **+92.8 +- 15.3**, 4 h 14 min, no time losses. Expected +30 +- 20 (the user about 0): both far too low. Two threads are of great use in games.
My estimate rested on the time to depth on mini (x0.91 for 2 threads), which S153 had already called no measure for threads: now seen in games. Memory created by another thread is therefore no obstacle that matters at 2 threads; the speed table on MEMO will show the rest.
Smoke of 4 threads against 1 on mini: 16 games normal.

**S161.** Speed of threads on MEMO (2027-01-01, machine idle): `smpf` a89d252 (match binary), n threads in one process against n processes with one thread, total hash 64 in both, 12 positions x 2, 2 s each, order rotated, new processes (`speed_threads.ps1` of the machines repository).

| n | Threads, kn/s | Times 1 thread | Processes, kn/s | Threads / processes |
|---|---|---|---|---|
| 1 | 584 | 1 | 584 | |
| 2 | 1097 | 1.88 +- 0.02 | 1137 | 0.965 +- 0.006 |
| 4 | 1949 | 3.34 +- 0.02 | 2035 | 0.958 +- 0.006 |
| 8 | 3266 | 5.60 +- 0.06 | 3328 | 0.981 +- 0.007 |

Sharing one process costs 2 .. 4%: that is the most which tables local to the thread could win back, so they are not built now. The loss at 8 threads is the machine (8 processes: 5.70). Data: `C:\Learn\Data\measurements\search\smp\memo`.

**S162.** Frozen base `r100i` ce189cb (`rel100` cc5e7aa: thread support + correction history C2) and its speed (mini, match binaries as in S156, one thread, hash 16, 49 positions x 3, 500 ms, new process for every search; `freshp.py`):
`r100i` against `corh-c2` (the match player) **+0.4 +- 0.3%**: the merge of the two branches costs no speed. Against `r100h`: `corh-c2` -3.9 +- 0.5%, `r100i` -3.6 +- 0.4%.
So C2 pays about 4% nodes/s (the search tree differs too, so a part can be other positions), more than the about 2% noted in S150; the gains of S155 and S159 contain this cost. A cheaper form could win back a few Elo.

**S163.** Speed of the correction history C2 (2027-01-01, mini, no games): half of the loss repaired in `corhf` 059b128 (local, from `rel100` cc5e7aa), the same search.
Match binaries, one thread, 49 positions x 3, 400 ms, new process for every search, pinned to cores (`cfgspeed.py`):

| Binary | Against `r100h` | Against `r100i` |
|---|---|---|
| `r100i` (C2 as played) | -3.2 +- 0.5% | |
| `r100i` with `epCorr=0` | -1.9 +- 0.4% | +1.4 +- 0.4% |
| `corhf` | **-1.5 +- 0.4%** | **+1.8 +- 0.3%** |

The repair: reading and learning as two functions which are not inlined and take the position as one pointer (`OPAQUE`), as with the TT read in S157.
Where C2 costs, same tree inside one binary (weight 0, perf build, depth 7, 997723 nodes in every mode): in all -2.3 +- 0.3%; the learning step with its guards about 1.1%, cache misses of the 512 KB tables about 0.6%, the reading path about 0.3%, the keys nothing; allocation only +0.3%.
Without use: the values for the learning kept with the keys (0.0 +- 1.1%), a prefetch of the entries before the TT read (-1.4 +- 0.6%); patches `corhf-repair2.patch`, `corhf-repair3.patch`, probe modes `corh-probe-modes.py`.
On the same tree the repair showed less of this: its two forms (C2 on and off) were both about 1% faster than the probe build, so part of the gain is code layout. What is left against `r100h` is mostly there with C2 off as well.
Method: pinning every engine to its own core (and high priority for the perf runs) makes the error 3 to 5 times smaller; unpinned runs of the same binaries gave -3.6, -1.1 and -0.6%, and one called this repair worse (-2.2 +- 1.5%). Errors computed from unpinned runs are too small to trust.
Checks: perf nodes 9161607, with `epCorr=0` 9158623, five perft counts right, no warnings, UCI stress 677 searches with 1 to 8 threads without a fault.

**S164.** 4 threads against 1, MEMO (2027-01-01): `smpf` a89d252 on both sides, 10+0.1, hash 64, 500 games fixed, concurrency 2 (whole machine), openings random order.
168 / 268 / 64, **+73.3 +- 19.7**, 2 h 3 min. Expected +150 +- 30: far too high. 2 threads gave +92.8 +- 15.3 (S160) against the same opponent: 4 threads are no better than 2 (difference -20 +- 25), although they search 3.34 against 1.88 times the nodes/s (S161).
It agrees with the 100 games at 3+0.03 on mini (+66.8 +- 51.2, S152). Something takes away the gain of threads 3 and 4; not explained yet.
First look, depth per move in the smokes on mini (16 games each, plies 1 .. 60, `pgndepth.py`): 2 threads +0.15 +- 0.18, 4 threads +0.37 +- 0.14, 8 threads +0.52 +- 0.19 plies deeper than 1 thread, equal time per move, no time losses. So no fault in the time use there, but little depth for the added nodes.
Open explanations: the helpers search the same iterations as the main thread and repeat its work (`epSmpAhd` = 0); the lower LMR level with helpers (S153); in games on MEMO 2 x 4 threads fill all 8 cores, and a thread taken off its core holds up the others. Next: the same look at the games of S160 and S164.

**S165.** Speed of `corhf` on MEMO (2027-01-01, idle, `speed_builds.ps1`: one thread, 24 positions x 2 x 3 cores, 500 ms, pinned): against `r100h` `r100i` -4.1 +- 0.6%, `corhf` -3.4 +- 0.7%; `corhf` against `r100i` **+0.8 +- 0.6%** (mini: +1.8 +- 0.3%, and +1.6 +- 0.6% with this script).
Faster on both machines with the same nodes: merged into `rel100` (cd5252f). Perf nodes 9161607, five perft counts right, no warnings, UCI stress 392 searches with 1 to 8 threads without a fault.

**S166.** Why 4 threads are no better than 2 (2027-01-01). Depth per move in the games of S160 and S164 (MEMO, plies 1 .. 60, `pgndepth.py`; no time losses, threads use 4 .. 5% less time):

| Match | 1 thread | n threads | Difference |
|---|---|---|---|
| 2 against 1 (next to `corh-c2-r100h-tc60`) | 10.35 | 10.78 | +0.43 +- 0.02 |
| 4 against 1 (machine for itself) | 10.86 | 11.22 | +0.36 +- 0.04 |

So the depth says the same as the Elo. Nodes per thread to depth 11 (mini, `smpf`, hash 64, 49 positions x 2, `ownnodes.py`; independent of the speed):

| Threads | Nodes per thread fewer | Speed per thread, mini | Speed per thread, MEMO idle (S161) | Product with MEMO |
|---|---|---|---|---|
| 2 | x1.15 (1.12 .. 1.19) | 0.85 | 0.94 | 1.08 |
| 2, `epSmpAhd=1` | x1.23 (1.18 .. 1.28) | 0.83 | | 1.16 |
| 4 | x1.33 (1.28 .. 1.38) | 0.80 | 0.84 | 1.11 |
| 4, `epSmpAhd=1` | x1.46 (1.40 .. 1.53) | 0.78 | | 1.22 |

Reading: the main cause is repeated work: 4 threads save the main thread only 16% more nodes than 2. The lower speed per thread (the user's point: shared L3, also clock and memory) takes 11% of that back, so almost nothing is left: 1.11 against 1.08.
The one-thread player was half a ply deeper in the second match (10.86 against 10.35): the load of the other slot costs every engine speed. L3, clock and memory are not separated.
Not explained: the products are small for the +0.43 plies and +93 Elo of 2 threads; the games gain more than searches from an empty table show.
`epSmpAhd=1` (every second helper at least one depth ahead) saves 7% (2 threads) and 10% (4 threads) more nodes: the first candidate.

**S167.** Which drafts the helper threads search (2027-01-01, mini, no games): `smps` c23452f (local, from `rel100`), `epSmpAhd` with more forms: 0 = all drafts like the main thread (now); 1 = every second helper at least one ahead; digits = drafts ahead per helper (102: 1, 0, 2); 9 = skip patterns, every helper leaves out drafts in blocks of its own.
Nodes per thread to depth 11 fewer than with form 0 at the same number of threads (49 positions x 2, hash 64, `ownnodes.py`):

| Form | 2 threads | 4 threads | 8 threads |
|---|---|---|---|
| 1 | x1.07 (1.03 .. 1.11) | x1.10 (1.06 .. 1.14) | x1.11 (1.05 .. 1.16) |
| 102 (2 threads: 20) | x1.08 (1.03 .. 1.13) | x1.13 (1.07 .. 1.20) | x1.20 (1.14 .. 1.26) |
| 9 | x1.06 (1.02 .. 1.11) | x1.14 (1.08 .. 1.20) | **x1.26 (1.18 .. 1.34)** |

A first screening with 4 threads (49 positions, seven forms) had 9 on top (x1.18), 11, 12 and 22 (all helpers ahead) at x1.06 .. 1.09; the table is from fresh runs. Time to depth gains a little less (speed per thread x0.94 .. 0.99).
Form 9 is taken: never worse, best with many threads, and the helpers need not look at the main thread. With 2 and 4 threads the forms are not separated.
One thread: perf nodes 9161607 as `rel100`. Smoke of form 9 against form 0 with 4 threads: 16 games normal.

**S168.** 8 threads against 1, MEMO (2027-01-01): `smpf` a89d252 on both sides, 10+0.1, hash 64, 200 games fixed, concurrency 1, openings random order.
78 / 101 / 21, **+101.8 +- 29.4**, 1 h 41 min. Expected +80 +- 40: inside. With 2 threads +92.8 +- 15.3 and 4 threads +73.3 +- 19.7 (S160, S164): from 2 to 8 threads no clear gain with helpers that all search the same drafts (`epSmpAhd=0`), as S166 explains.

**S169.** Which move is played at the end with several threads (2027-01-01, mini, no games): `smps` c23452f, start form 9, one random position from each of 1500 games of S160 and S164, 320 ms per search, hash 64 (8 threads: the first 600).
Rules: A = the main thread's move (now); B = the move of the deepest finished iteration of any thread (the main thread's at equal depth); C = vote, every thread's last finished iteration with weight (score - lowest score + 10 cp) * depth.

| | 4 threads | 8 threads |
|---|---|---|
| All threads agree with A | 70.5% | 55.3% |
| A helper finished a deeper iteration than the main thread | 3.9% | 11.2% |
| B differs from A | 1.2% | 2.2% |
| C differs from A | 9.1% | 13.0% |

Both moves of every differing position searched with 4 threads for 2.5 s (8 times longer) from the position after the move; expected score in points of 100 (cp scale 300):

| Rule against A | Positions | Better / worse / equal (10 cp) | Expected score of the other move |
|---|---|---|---|
| B, 4 threads | 18 | 3 / 8 / 7 | -1.6 +- 1.4 |
| B, 8 threads | 13 | 5 / 4 / 4 | +0.4 +- 2.8 |
| C, 4 threads | 136 | 43 / 59 / 34 | -1.6 +- 1.6 |
| C, 8 threads | 78 | 27 / 27 / 24 | -0.8 +- 1.7 |

B is too rare to matter, C is rather worse (together -1.3 +- 1.2): **rule A stays**. A reason: the main thread's move contains its last, unfinished iteration, the votes do not. The judge is the same engine, so errors common to both searches stay unseen; other weights of the vote were not tried.
Scripts and data: `C:\Learn\Data\measurements\search\smp\bm`.

**S170.** Skip patterns for the helper threads, SPRT on MEMO (2027-01-01): `smps` c23452f with `epSmpAhd=9` against 0, 4 threads on both sides, 10+0.1, hash 64, SPRT [0, 10], concurrency 2, openings random order.
H1 after 356 games (107 / 196 / 53), **+53.1 +- 24.5** (LLR 2.98), 1 h 30 min; one time loss of the old form. Expected +15 +- 12: the decision right, the value too low; an SPRT stopped this early overstates, but even the lower end is above +25.
Fewer nodes per thread to a depth (x1.14, S167) understated the gain in games, as with 2 threads (S160, S166). The helpers' repeated work (S166) was the main brake.
Merged into `rel100` (6779f60) with form 9 compiled in: one thread unchanged (perf nodes 9161607), perft right, no warnings, UCI stress 736 searches with 1 to 8 threads without a fault.

**S171.** 4 threads against 1 with the skip patterns, MEMO (2027-01-02): `r100j` 44eae12 on both sides, 10+0.1, hash 64, 500 games fixed, concurrency 2, openings random order.
**+109.8 +- 19.5** (202 / 249 / 49), expected +115 +- 30; no time loss reported. With the old start form it was +73.3 +- 19.7 (S164): +37 +- 28 more, which fits the +53.1 +- 24.5 of the direct match (S170).
4 threads are now level with what 8 threads gave with the old form (+101.8 +- 29.4, S168). 2 and 8 threads were not measured with the new form.
