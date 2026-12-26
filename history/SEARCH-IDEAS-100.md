# Search ideas of 1.0.0: closed blocks

Blocks moved out of `SEARCH-IDEAS.md` when their idea closed; the result is in its table "Closed".

### Futility: a quiet TT move is not exempt (status: closed 2026-12-26, S140)
2026-12-23, from the comparison with Chilo's futility model (reply in `futility-notes-for-chilo.md`, sent to Chilo, not in the
repository): Chilo never prunes the first move of a node. Here a zero window node prunes every move `canPruneMove` accepts,
also the first (`pvInnerLoop`: `(zw || movno nst > 1) && pruneMove`), so also a quiet TT move, even one stored with a lower
bound >= beta from a smaller depth. First step, a count without a change of the search: in futility nodes with a quiet prunable
TT move, how often its entry is a lower bound >= beta, by depth, and how often the move fails high when searched. A lever
(exempt such a TT move) only if it is frequent enough; margins at d3 and above are judged at 10+0.1 (S85).
Also from the comparison: Chilo's local risk fit gives margins for a constant risk nearly flat from d2, as experiment 5 here.
Hypothesis why the flat margins lose with depth (S85): with growing margins a pruned move is looked at again when the node
comes back with a larger remaining depth, with flat ones it stays pruned. The adaptive LMR damps futility changes: S112.

### Singular extensions (status: adopted, merged into `rel100` 2026-12-27, S142, S143, S145 .. S147)
Built behind a switch (`sngl` 4676baa, local, off identical; `epSngD`, `epSngM`, `epSngX`), counted, not played (S142, 2026-12-26): 17% of the tested
hash moves are singular, the test costs 3 to 9% nodes, but the extension 50 to 75% at depth 10 (D6 M2), with explosions up to x17 to x29 in real positions.
2026-12-26 (S143, `sngl` 90a6fd6): no extension in check (`epSngC`) and a cut when a second move reaches beta in the test (`epSngB`, wrong in 0.24%) lower the cost
to +21% / +28% nodes in the cheapest form, D8 C1 B1 (`epSngD=8,epSngC=1,epSngB=1`), worst x8.9.
Run (prepared 2026-12-26 for the free MEMO slot): `sngl-d8-r100g-tc10`, player `sngl-d8` = `sngl` 90a6fd6 with `epSngD=8,epSngC=1,epSngB=1`
against `r100g` 81c2424, 10+0.1, hash 16, SPRT [0, 5]. Smoke 16 games clean. Prediction: 0 +- 10; the 20 to 30% more nodes per depth cost an
estimated 15 to 25 Elo, which the better moves must win back. 10k node games are no screen: they rarely reach a remaining depth of 8.
After it: H1 or a clear plus: 60+1, fixed games. About 0: 60+1 can still decide for it (the extension acts more in deep searches; user's
rule). Clear minus (below -10): this form closed, one try with a larger margin (`epSngM`) at most.
**Result** (2026-12-26, S145): H1 after 906 games, **+42.0 +- 15.4** (overstated by the early stop); prediction wrong, too low.
Next run (MEMO, the same builds): `sngl-d8-r100g-tc60`, 60+1, hash 64, 1000 games fixed, read once at the end. Prediction (before the start):
+30 +- 15; adopted with LOS >= 95%.
**Result** (2026-12-27, S146): **+25.1 +- 13.5**, LOS 99.99%, 1000 games; prediction right. Decided: with singular extensions.
Build for the user's GUI (2026-12-26): `sngl8` dce99c8 (local) = `sngl` with the three values compiled in, equal to `sngl-d8` by the perf nodes
(9158623; 8330789 with `epSngD=0`); this is the branch to merge.
Then a stop (user, 2026-12-26): when singular extensions are decided, with or without them, the resulting engine first plays in the
user's UCI GUI; no new search improvement is implemented before that. The GUI passes no options: the decided values are compiled in.
