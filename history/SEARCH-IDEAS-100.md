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
