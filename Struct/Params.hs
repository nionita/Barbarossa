module Struct.Params (
    params,
) where

import Struct.ParamsPre

-- The configurable parameters we use
-- Every parameter has only one value (i.e. it does not depend on game phase)
-- The format is: (paramName, defaultValue)
-- All parameters have type Int
params :: [EvalParamSpec]
params = [
        ("epMovingMid",        78),
        ("epMovingEnd",        78),
        ("epMaterMinor",        1),
        ("epMaterRook",         4),
        ("epMaterQueen",       13),
        ("epMaterScale",        1),
        ("epMaterBonusScale",   5),
        ("epPawnBonusScale",    1),
        ("epPassA",            12),
        ("epPassB",           -48),
        ("epPassC",            98),
        ("epPassKingProx",     12),
        ("epPassBlockO",       11),
        ("epPassBlockA",       17),
        ("epPassMin",          30),
        ("epPassMyCtrl",        6),
        ("epPassYoCtrl",        7),
        -- futility margins (cp) of the remaining depths 1 .. 6 (Search.Core, maxFutilDepth)
        ("epFutil1",           24),
        ("epFutil2",           48),
        ("epFutil3",           96),
        ("epFutil4",          192),
        ("epFutil5",          384),
        ("epFutil6",          768),
        -- history init of a new search (Moves.History.initHist), bits: 1 = from the compiled PST in the phase
        -- of the root position, shifted by epHistPstSh (left, or right when negative), 2 = piece order of
        -- the move generation; 0 = zero
        ("epHistPst",           3),
        ("epHistPstSh",        -4),
        -- counter move (1 = on): the quiet move which last cut after a given move is tried after the killers
        ("epCMov",              1),
        -- continuation history, bits (0 = off): 1 = by the move before (opponent), 2 = by the own move before; the sort
        -- value of a quiet move is its history plus epCHistW / 4 times these
        ("epCHist",             3),
        ("epCHistW",            2),
        -- sort of the quiet moves (Moves.Internal.Base.quietSort), bits: 1 = moves of a piece to a square
        -- attacked by a cheaper enemy piece last, 2 = moves of a piece away from such a square first;
        -- 0 = by history only
        ("epQThr",              2),
        -- reverse futility pruning (Search.Core.isRevFutil): zero window nodes of a remaining depth up to
        -- epRFutD (0 = off) fail high when the static score is over beta by epRFutA + epRFutM * depth (cp),
        -- plus epRFutT (cp, 0 = off) when own pieces hang (Search.Core.ownHanging)
        ("epRFutD",             6),
        ("epRFutA",             0),
        ("epRFutM",            50),
        ("epRFutT",           100),
        -- reverse futility margin of the depth d = 1 .. 6 (cp); 0 = the linear form epRFutA + epRFutM * d
        -- (Search.Core.rfutMarginsOf; depths over 6 always linear)
        ("epRFut1",            35),
        ("epRFut2",            75),
        ("epRFut3",             0),
        ("epRFut4",             0),
        ("epRFut5",             0),
        ("epRFut6",             0),
        -- late move reduction: fixed level (0 = least reductions .. 15 = most), -1 = adaptive (Search.Core.moreLMR)
        ("epLmrFix",           -1),
        -- late move reduction: start of the adaptive LMR in every iteration (Search.Core.alphaBeta): level and node limit
        -- to raise the level (as before: 8, 8500)
        ("epLmrIni",            8),
        ("epLmrLim",         8500),
        -- late move reduction: reduce so many plies less for the late moves of PV nodes (0 = as before)
        ("epLmrPV",             0),
        -- late move reduction, the hard coded constants before (Search.Core): growth of the reduction table with the
        -- move number in hundredths (120 = factor 1.2), base of the re-search penalty 2^d in tenths (20), no LMR up to
        -- this depth (1)
        ("epLmrGrw",          120),
        ("epLmrPen",           20),
        ("epLmrNoD",            1),
        -- late move reduction: highest level the adaptive LMR climbs to (0 .. 19, as before 15; a level 15 + k reduces the
        -- moves level 15 reduces by k plies more)
        ("epLmrMax",           15),
        -- late move reduction: floor of the reduced depth in eighths of the remaining depth, d' >= max 1 (d * f / 8)
        -- (0 = off: d' >= 1; history/LMR-DEPTH-BOUND.md); 4 since 2026-11-17 (SEARCH-TUNING S48, S52)
        ("epLmrFlr",            4),
        -- replacement rule of the transposition table in a full cell (Hash.TransTab.writeCache), fixed in the table
        -- by posToState: 0 = as before (by mistake the entry with the smallest move code), 1 = generation > type >
        -- depth > nodes (the move masked away), 2 = the smallest (depth - 4 * age, type, nodes), age = generations
        -- since the store (SEARCH-REVIEW-BUGS finding 3); compiled 2 since 2026-11-19 (SEARCH-TUNING S59, S63)
        ("epTTRep",             2),
        -- PV nodes (Search.Core.checkFailOrPVLoop, checkFailOrPVRoot): 1 = the moves after the first one are searched
        -- with zero window also when the first one failed low; 0 = before 2026-11-18: only after a move raised alpha, so
        -- a PV node whose first move fails low (a PV re-search after a zero window fail high, or an aspiration window)
        -- searches its moves as PV nodes until one raises alpha (history/ASPIRATION.md on aspw)
        ("epPvsNt",             1),
        -- singular extension (Search.Core.singularExt): minimum remaining depth (0 = off; 8 since S145), margin below the hash score in cp
        -- per remaining depth, extension of a singular hash move in plies (0 = only the verification search, to measure)
        ("epSngD",              8),
        ("epSngM",              2),
        ("epSngX",              1),
        -- singular extension: 1 = not when in check (the check was extended already), 0 = also then
        ("epSngC",              1),
        -- singular extension: 1 = a zero window node fails high when a second move reaches beta in the verification search
        ("epSngB",              1),
        -- several search threads (UCI option Threads): 1 = the odd helpers search at least one draft deeper than the main thread
        ("epSmpAhd",            0),
        -- correction history (Hash.CorrTab): 0 = off, 1 = one constant by side to move, 2 = also by pawns, pieces of each side
        -- and last move; the correction of the static score is the sum of the entries times epCorrM / 64, at most epCorrL
        ("epCorr",              2),
        ("epCorrM",            64),
        ("epCorrL",            60),
        -- drawishness scale of the whole eval (Eval.Core.normalParts), instead of the heuristic rules of
        -- scaleFactor when epScaleNew = 1 (default: compiled in, scale-c-lin, TUNING-HISTORY finding 37;
        -- epScaleNew = 0 is the old scaling); factors in 1/64 (64 = 1), fitted by hv_scale.py --constrained
        -- (BarbarossaTuning) on the round 3 self-play data with the old linear 50 moves scale: all <= 1,
        -- pawn factors monotone, so normal middle game positions keep factor 1
        ("epScaleNew",          1),
        ("epScP0",             22),	-- stronger side (by the sign of the eval) has 0 .. 7, 8+ pawns
        ("epScP1",             36),
        ("epScP2",             52),
        ("epScP3",             59),
        ("epScP4",             63),
        ("epScP5",             64),
        ("epScP6",             64),
        ("epScP7",             64),
        ("epScP8",             64),
        ("epScOcbOnly",        23),	-- opposite coloured bishops, no other pieces
        ("epScOcbPcs",         53),	-- opposite coloured bishops and other pieces
        ("epScOneWing",        55),	-- pawns of the stronger side on one wing only (a-d or e-h)
        ("epScRookEnd",        59),	-- one rook each, no other pieces
        ("epScQueenEnd",       50),	-- one queen each, no other pieces
        ("epSc50Pow",          -1),	-- 50 moves scale (1 - m50 / 100) ^ (epSc50Pow / 100), < 0: old linear
        ("epSc50Knee",          0),	-- > 0: 50 moves scale of two linear segments, knee at this m50
        ("epSc50KneeH",      1024)	-- ... and its height there (1/1024): (0, 1) -> (knee, h) -> (100, 0)
    ]
