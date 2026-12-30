{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE TypeFamilies #-}

module Eval.Core (
    lkBase,
    initEvalState, addPawnTab,
    posEval, evalMax,
    posExactEval,
    gamePhase,
    evalTermSum, evalTermSumHce,
    evalScales,
    evalFullSum,
    evalPstSum,
    evalSpecialScore,
    scaleKnowledge,
    useRing, ringScale
) where

import Data.Array.Base (unsafeAt)
import Data.Bits
import Data.Char (ord)
import Data.List (elemIndex, stripPrefix)
import Data.Maybe (mapMaybe)
import Data.Array.Unboxed
import Data.Int
import Data.Word (Word64, byteSwap64)
import GHC.Exts (runRW#)
import GHC.IO (unIO)

import Struct.Struct
import Struct.Status
import Struct.Config
import Struct.MidEnd
import Moves.Core
import Eval.KPK (kpkProbe)
import Eval.Ring (ringTerm, ringPawnTerms)
import Hash.PawnTab
import Hash.EvalTab
import Hash.CorrTab (newCorrTab)

------------------------------------------------------------------
-- Parameters of this module ------------
granCoarse, granCoarse2, granCoarseM, shift2Cp :: Int
granCoarse    = 4	-- coarse granularity
granCoarse2   = granCoarse `div` 2
granCoarseM   = complement (granCoarse - 1)
shift2Cp      = 3	-- we have 2^shift2Cp units per centipawn
-----------------------------------------------

initEvalState :: [(String, Double)] -> EvalState
initEvalState sds = EvalState {
        esEParams  = ep,
        esEWeights = npSetParm (colParams sds :: CollectFor EvalWeights),
        esPst      = pstTable sds,
        esPstOn    = all (\(n, v) -> n /= "pst.off" || v == 0) sds,
        esM50      = m50Table (epSc50Pow ep) (epSc50Knee ep) (epSc50KneeH ep),
        esPawnTab  = Nothing,
        esEvalTab  = Nothing,
        esCorrTab  = Nothing
    }
    where ep = npSetParm (colParams sds :: CollectFor EvalParams)

-- An eval state with its own pawn hash, eval cache and correction history (for the searches of one engine: the cached values depend
-- on the weights); pure users (tuning) keep the state without
addPawnTab :: EvalState -> IO EvalState
addPawnTab est = do
    t <- newPawnTab
    v <- newEvalTab
    c <- newCorrTab
    return est { esPawnTab = Just t, esEvalTab = Just v, esCorrTab = Just c }

-- The 50 moves scale of the new scaling in 1/1024, for m50 = 0 .. 100: with a knee kn > 0 two linear
-- segments (0, 1024) -> (kn, kh) -> (100, 0); else (1 - m50 / 100) ^ (pw / 100), pw < 0: the old linear
-- scale (128 - m50) / 128
m50Table :: Int -> Int -> Int -> UArray Int Int
m50Table pw kn kh
    | kn > 0 && kn < 100 = listArray (0, 100) [ knee m | m <- [0 .. 100] ]
    | pw < 0    = listArray (0, 100) [ (128 - m) * 8 | m <- [0 .. 100] ]
    | otherwise = listArray (0, 100) [ round (1024 * (1 - fromIntegral m / 100 :: Double) ** e)
                                     | m <- [0 .. 100 :: Int] ]
    where e = fromIntegral pw / 100 :: Double
          knee m | m <= kn   = 1024 - ((1024 - kh) * m) `div` kn
                 | otherwise = (kh * (100 - m)) `div` (100 - kn)

-- The compiled piece square table (Struct.Pst, summed incrementally in MyPos by Moves.Core) is part
-- of the normal evaluation; a config parameter pst.off = 1 switches it off (e.g. to play the old
-- evaluation against the new one in the same program)

-- Optional piece square table (experiment): parameters named pst.mid.<piece><square> and
-- pst.end.<piece><square>, e.g. pst.mid.Ne4 = 37, piece one of PNBRQK, values in 1/8 centipawns
-- like the weights. The table is from the owner's view (black pieces use the vertically mirrored
-- square) and antisymmetric: pieces of the side to move add, the opponent's subtract
-- Without such parameters there is no table and the eval is unchanged
-- Index: phase * 384 + piece * 64 + square (phase 0 = mid, 1 = end)
pstTable :: [(String, Double)] -> Maybe (UArray Int Int)
pstTable sds
    | null ps   = Nothing
    | otherwise = Just $ listArray (0, 2 * 384 - 1) (replicate (2 * 384) 0) // ps
    where ps = mapMaybe pstAssign sds

pstAssign :: (String, Double) -> Maybe (Int, Int)
pstAssign (name, v)
    | name == "pst.off" = Nothing
    | Just rest <- stripPrefix "pst." name
        = case rest of
              'm':'i':'d':'.':pfr -> Just (entry 0 pfr)
              'e':'n':'d':'.':pfr -> Just (entry 1 pfr)
              _                   -> bad
    | otherwise = Nothing
    where bad :: a
          bad = error $ "Wrong PST parameter: " ++ name
          entry ph [pc, f, r]
              | Just t <- elemIndex pc "PNBRQK", f >= 'a', f <= 'h', r >= '1', r <= '8'
                  = (ph * 384 + t * 64 + (ord r - ord '1') * 8 + ord f - ord 'a', round v)
          entry _ _ = bad

pstTerm :: MyPos -> Maybe (UArray Int Int) -> MidEnd -> MidEnd
pstTerm _ Nothing    = id
pstTerm p (Just tab) = \acc -> MidEnd (mid acc + side 0) (end acc + side 384)
    where !mw = moving p == White
          own sq | mw        = sq
                 | otherwise = sq `xor` 56
          opp sq | mw        = sq `xor` 56
                 | otherwise = sq
          pcs = zip [0 ..] [pawns p, knights p, bishops p, rooks p, queens p, kings p]
          side o = sum [ unsafeAt tab (o + t * 64 + own sq) | (t, bb) <- pcs, sq <- bbToSquares (bb .&. me p) ]
                 - sum [ unsafeAt tab (o + t * 64 + opp sq) | (t, bb) <- pcs, sq <- bbToSquares (bb .&. yo p) ]

-- The static eval stays within +-evalMax: an eval score, never a mate score (nearmate in Moves.Internal.Base
-- starts above it), below minMate (20000, Struct.Context). A multiple of the grain, so the rounding keeps it (as the old
-- clamp at 20000 - 255, which the rounding brought to the same value)
evalMax :: Int
evalMax = 20000 - 256

useSpecials :: Bool
useSpecials = True

-- The ring eval (Eval.Ring) instead of the HCE terms; the compiled PST, the specials and the scales stay
-- ringScale (1/64) scales the ring sum and the PST together; 64 = the fitted values. It is also the scale of the
-- eval against the search margins. Chosen by matches at 10+0.1: 64 beats 55 by 5.9 (S110), 47 loses to 55 by 10.0 (S111)
useRing :: Bool
useRing = True

ringScale :: Int
ringScale = 64

{-# INLINE posEval #-}
posEval :: MyPos -> EvalState -> Int
posEval p !sti = scc
    where !sce | useSpecials = evalDispatch          p sti
               | otherwise   = normalEval NotMatched p sti
          !scl = min evalMax $ max (-evalMax) sce
          !scc = if granCoarse > 0 then (scl + granCoarse2) .&. granCoarseM else scl

-- Don't use specials for tuning
{-# INLINE posExactEval #-}
posExactEval :: MyPos -> EvalState -> Int
posExactEval = normalEval NotMatched

data SpecialResult = NotMatched | Score Int | Scale Int

type SpecialEval = MyPos -> SpecialResult

evalDispatch :: MyPos -> EvalState -> Int
evalDispatch p sti
    = case specialEval p of
          Score s -> s
          sr      -> normalEval sr p sti

-- The special evals are the leaves of a decision tree: every node tests one cheap condition and passes the
-- position to the evals (or nodes) which need it. The root is the only thing a normal position pays: both sides
-- have pieces (beside king and pawns), then no special eval applies (in searches from middle game positions this
-- is so for all but some 20 of a million evals). A new special eval for a side without pieces goes under
-- noPiecesSide and costs nothing in normal play; one with pieces on both sides needs a test of its own at the root
{-# INLINE specialEval #-}
specialEval :: SpecialEval
specialEval p
    | pieces .&. me p /= 0 && pieces .&. yo p /= 0 = NotMatched
    | otherwise                                    = noPiecesSide p
    where !pieces = occup p `less` (kings p .|. pawns p)

-- At least one side has only king and pawns
{-# NOINLINE noPiecesSide #-}
noPiecesSide :: SpecialEval
noPiecesSide p
    | kings p .|. pawns p == occup p = onlyPawns p
    | yo p .&. kings p == yo p       = againstKing True  p
    | me p .&. kings p == me p       = againstKing False p
    | otherwise                      = NotMatched

-- Kings and pawns (or nothing more than the kings)
-- KPK first: the bitbase is exact, the race is not
onlyPawns :: SpecialEval
onlyPawns p = case popCount (pawns p) of
                  0 -> Score 0
                  1 -> kpkEval p
                  _ | rookPawnsDraw p -> Score 0
                    | otherwise       -> pawnEndGame p

-- Pieces (and maybe pawns) against the lone king; mywin: yours is the lone king
againstKing :: Bool -> SpecialEval
againstKing mywin p
    | pawns p == 0                                 = kingAlone mywin p
    | kings p .|. pawns p .|. bishops p == occup p = wrongBishop mywin p
    | otherwise                                    = NotMatched

-- The score of a special eval, when one applies (then posEval returns it instead of the normal eval)
evalSpecialScore :: MyPos -> Maybe Int
evalSpecialScore p = case specialEval p of
                         Score s -> Just s
                         _       -> Nothing

-- In the normal evaluation (features & weights) the calculation is in
-- units of 1/8 centipawns, so when we return the normal score (in centipawns)
-- we must divide again by 8 (see shift2Cp)
-- For the 50 moves rscale we don't get to 0 but to 28/100 (see: 128 - ...)
normalEval :: SpecialResult -> MyPos -> EvalState -> Int
normalEval sr p !sti = (sc * wholeScale p sti dsc) `unsafeShiftR` (shift2Cp + 28)
    where !v = case esEvalTab sti of
                   Nothing -> compute
                   Just t  -> case runRW# (unIO (probe t)) of (# _, r #) -> r
          !sc  = (fromIntegral v :: Int) `unsafeShiftR` 24
          !dsc = fromIntegral (v .&. 0xFFFFFF) :: Int
          probe t = do
              r <- readEvalTab t (zobkey p)
              if r /= evalTabMiss
                 then return r
                 else do
                     let !x = compute
                     writeEvalTab t (zobkey p) x
                     return x
          compute = let !(s, _, d) = normalParts sr p sti in packParts s d

-- The scaled sum in the high 40, the drawishness factor in the low 24 bits (both far below their ranges, so a
-- stored value is never evalTabMiss)
packParts :: Int -> Int -> Word64
packParts !s !d = (fromIntegral s `unsafeShiftL` 24) .|. (fromIntegral d .&. 0xFFFFFF)

-- The parts of the normal evaluation: the phase interpolated sum (1/8 cp * 256) with the end game
-- part scaled by the end game scale factor (1/64, also returned), and the drawishness factor, from which
-- wholeScale makes the scale of the whole eval (1/2^20), so that eval = sum * scale / 2 ^ (shift2Cp + 28)
-- None of them depends on the 50 moves count (the eval cache holds them)
-- Old scaling (epScaleNew = 0): end game scale factor = scaleFactor, whole eval scale = the linear
-- 50 moves scale (128 - m50) / 128
-- New scaling: end game scale factor = only the knowledge rule (scaleKnowledge), whole eval scale =
-- drawScale (product of factors by pawns of the stronger side, opposite bishops, ...) times the
-- 50 moves scale (1 - m50 / 100) ^ p (table esM50)
{-# INLINE normalParts #-}
normalParts :: SpecialResult -> MyPos -> EvalState -> (Int, Int, Int)
normalParts sr p !sti
    | epScaleNew ep == 0 = let !sfo = scaleFactor p (end nev) sr
                           in (sumWith sfo, sfo, 0)
    | otherwise          = let !sfn = case scaleKnowledge p (end nev) of
                                          Just s -> s
                                          _      -> case sr of
                                                        Scale s -> s
                                                        _       -> 64
                               !scn = sumWith sfn
                               !dsc = drawScale ep p (scn >= 0)
                           in (scn, sfn, dsc)
    where ep   = esEParams  sti
          !gph = gamePhase p
          !nev = evalFullSum p sti
          sumWith sf = (mid nev + epMovingMid ep) * gph
                     + (((end nev * sf) `unsafeShiftR` 6) + epMovingEnd ep) * (256 - gph)

-- The scale of the whole eval (1/2^20): the 50 moves scale, with the new scaling times the drawishness factor
{-# INLINE wholeScale #-}
wholeScale :: MyPos -> EvalState -> Int -> Int
wholeScale p !sti !dsc
    | epScaleNew (esEParams sti) == 0 = (128 - m50) `unsafeShiftL` 13
    | otherwise                       = dsc * (esM50 sti `unsafeAt` min 100 m50)
    where !m50 = get50Moves p

-- The drawishness factor of the new scaling (1/1024), given whether the side to move is the stronger
-- side (sign of the eval): product of the factors (1/64) which apply, in this order (rounding)
drawScale :: EvalParams -> MyPos -> Bool -> Int
drawScale ep p meStrong = f4
    where mul f t = (f * t) `unsafeShiftR` 6
          !f0 = mul 1024 pawnFactor
          !f1 | not ocb       = f0
              | others == 0   = mul f0 (epScOcbOnly ep)
              | otherwise     = mul f0 (epScOcbPcs ep)
          !f2 | oneWing       = mul f1 (epScOneWing ep)
              | otherwise     = f1
          !f3 | rookEnd       = mul f2 (epScRookEnd ep)
              | otherwise     = f2
          !f4 | queenEnd      = mul f3 (epScQueenEnd ep)
              | otherwise     = f3
          strong | meStrong  = me p
                 | otherwise = yo p
          !spw   = pawns p .&. strong
          !nsp   = popCount spw
          pawnFactor = case nsp of
                           0 -> epScP0 ep
                           1 -> epScP1 ep
                           2 -> epScP2 ep
                           3 -> epScP3 ep
                           4 -> epScP4 ep
                           5 -> epScP5 ep
                           6 -> epScP6 ep
                           7 -> epScP7 ep
                           _ -> epScP8 ep
          others = knights p .|. rooks p .|. queens p
          ocb    = popCount (bishops p) == 2 && popCount (bishops p .&. me p) == 1
                   && popCount (bishops p .&. darkSquares) == 1
          oneWing = spw /= 0 && (spw .&. queenSide == 0 || spw .&. kingSide == 0)
          queenSide = fileA .|. fileB .|. fileC .|. fileD
          kingSide  = fileE .|. fileF .|. fileG .|. fileH
          rookEnd  = popCount (rooks p) == 2 && popCount (rooks p .&. me p) == 1
                     && (knights p .|. bishops p .|. queens p) == 0
          queenEnd = popCount (queens p) == 2 && popCount (queens p .&. me p) == 1
                     && (knights p .|. bishops p .|. rooks p) == 0

-- The end game scale factor (1/64) and the scale of the whole eval (1/2^20) of the normal evaluation
-- (no special eval), see normalParts (for the tuning export)
evalScales :: MyPos -> EvalState -> (Int, Int)
evalScales p sti = (sf, wholeScale p sti dsc)
    where (_, sf, dsc) = normalParts NotMatched p sti

-- The sum of all weighted eval terms (mid & end) in units of 1/8 centipawns, before the
-- game phase interpolation, the end game scale factor and the 50 moves scaling
-- Every term is linear in its weight (mad weight feature), so with a unit weight
-- the sum is the feature value of that weight (used by the tuning export)
-- The optional PST (pstTerm) is added as it is (no weight)
{-# INLINE evalTermSum #-}
evalTermSum :: MyPos -> EvalState -> MidEnd
evalTermSum p !sti
    | useRing   = ringPawnGroup (esPawnTab sti) p (ringTerm p (MidEnd 0 0))
    | otherwise = evalTermSumHce p sti

-- The HCE terms (also for the bench of the ring eval)
evalTermSumHce :: MyPos -> EvalState -> MidEnd
evalTermSumHce p !sti = foldr ($) (MidEnd 0 0) [
                         evalBishops p ew
                       , kingSafe p ew
                       , kingPlace ep p ew
                       , mobiLity p ew
                       , centerDiff p ew
                       , spaceDiff p ew
                       , adversDiff p ew
                       , evalRookPlc p ew
                       , enPrise p ew
                       , pawnBl p ew
                       , pawnGroup (esPawnTab sti) p ew	-- isolDiff, backDiff, advPawns, pawnStruct
                       , passPawns gph ep p ew
                       , safeChecks p ew
                       , pieceTerms p ew
                       , threats p ew
                       , forks p ew
                       , pstTerm p (esPst sti)
                    ]
    where ep   = esEParams  sti
          ew   = esEWeights sti
          !gph = gamePhase p

-- The pawn only terms (they depend only on the pawns and the side to move), from the pawn hash
-- when the eval state has one. NOINLINE: one call in the eval entry points instead of the terms
-- in each. The lookup is in the pure eval (the eval is lazy in the search, so nodes which are
-- never evaluated do not pay for it): the table only remembers a pure function and has the full
-- key, so a hit and a miss give the same value. The terms are mine minus yours, so the value with
-- Black to move is the negative of that with White to move: the table holds White's value.
{-# NOINLINE pawnGroup #-}
pawnGroup :: Maybe PawnTab -> MyPos -> EvalWeights -> MidEnd -> MidEnd
pawnGroup Nothing  p !ew m = pawnTerms p ew m
pawnGroup (Just t) p !ew (MidEnd m e)
    | moving p == White = MidEnd (m + vm) (e + ve)
    | otherwise         = MidEnd (m - vm) (e - ve)
    where !wp = pawns p .&. (if moving p == White then me p else yo p)
          !bp = pawns p `xor` wp
          -- as unsafeDupablePerformIO, but without its lazy, which boxed the value at every eval
          !v  = case runRW# (unIO probe) of (# _, r #) -> r
          probe = do
                    r <- readPawnTab t wp bp
                    if r /= pawnTabMiss
                       then return r
                       else do
                           let !(MidEnd dm de) = pawnTerms p ew (MidEnd 0 0)
                               !x | moving p == White = packMidEnd dm de
                                  | otherwise         = packMidEnd (negate dm) (negate de)
                           writePawnTab t wp bp x
                           return x
          !vm = fromIntegral (fromIntegral v `unsafeShiftR` 32 :: Int)
          !ve = fromIntegral (fromIntegral v :: Int32)

-- The pawn structure part of the ring eval (Eval.Ring.ringPawnTerms), from the pawn hash as pawnGroup: in the ring
-- eval the table holds these values instead of those of pawnTerms (White's value)
{-# NOINLINE ringPawnGroup #-}
ringPawnGroup :: Maybe PawnTab -> MyPos -> MidEnd -> MidEnd
ringPawnGroup Nothing  p (MidEnd m e) = let !(MidEnd dm de) = ringPawnTerms p in MidEnd (m + dm) (e + de)
ringPawnGroup (Just t) p (MidEnd m e)
    | moving p == White = MidEnd (m + vm) (e + ve)
    | otherwise         = MidEnd (m - vm) (e - ve)
    where !wp = pawns p .&. (if moving p == White then me p else yo p)
          !bp = pawns p `xor` wp
          !v  = case runRW# (unIO probe) of (# _, r #) -> r
          probe = do
                    r <- readPawnTab t wp bp
                    if r /= pawnTabMiss
                       then return r
                       else do
                           let !(MidEnd dm de) = ringPawnTerms p
                               !x | moving p == White = packMidEnd dm de
                                  | otherwise         = packMidEnd (negate dm) (negate de)
                           writePawnTab t wp bp x
                           return x
          !vm = fromIntegral (fromIntegral v `unsafeShiftR` 32 :: Int)
          !ve = fromIntegral (fromIntegral v :: Int32)

-- Mid in the high, end in the low 32 bits (the values are far below 2^31, so a stored value is
-- never pawnTabMiss)
packMidEnd :: Int -> Int -> Word64
packMidEnd !m !e = (fromIntegral m `unsafeShiftL` 32) .|. (fromIntegral e .&. 0xFFFFFFFF)

{-# NOINLINE pawnTerms #-}
pawnTerms :: MyPos -> EvalWeights -> MidEnd -> MidEnd
pawnTerms p !ew = isolDiff p ew . backDiff p ew . advPawns p ew . pawnStruct p ew

-- The term sum plus the compiled PST (if on): this is the sum the normal evaluation scales
{-# INLINE evalFullSum #-}
evalFullSum :: MyPos -> EvalState -> MidEnd
evalFullSum p !sti
    | useRing     = MidEnd (rsc (mid nev + mid ps)) (rsc (end nev + end ps))
    | esPstOn sti = MidEnd (mid nev + mid ps) (end nev + end ps)
    | otherwise   = nev
    where !nev = evalTermSum p sti
          !ps  = evalPstSum p
          rsc x = (x * ringScale) `unsafeShiftR` 6

-- The compiled PST sums from the p.o.v. of the side to move
{-# INLINE evalPstSum #-}
evalPstSum :: MyPos -> MidEnd
evalPstSum p
    | moving p == White = MidEnd (pstMid p) (pstEnd p)
    | otherwise         = MidEnd (negate (pstMid p)) (negate (pstEnd p))

-- For specific material configurations which reduce the chance of winning
-- Not reduced: 64
scaleFactor :: MyPos -> Int -> SpecialResult -> Int
scaleFactor p eg sr
    | eg == 0                                             = 64
    | Just s <- scaleKnowledge p eg                       = s
    -- Next one seems too low:
    | oppoBishops
      -- && nonPawnWin == bishopMg && nonPawnLos == bishopMg = 18 + 4 * (popCount $ passed p .&. winPart)
      && nonPawnWin == bishopMg && nonPawnLos == bishopMg = 18 + 8 * (pawnCountWin + popCount (passed p .&. winPart))
    | oppoBishops                                         = 22 + 3 * popCount winPart
    | nonPawnWin == rookMg && nonPawnLos == rookMg
      && pawnCountWin - pawnCountLos <= 1                 = rookEndgame winPawnsOneFlank losKingOnOwnPawn
    | popCount (queens p) == 1                            = oneQueen p winPart losPart
    -- Next one seems too small! For example KRPKB
    -- | otherwise                                           = min sf (36 + 7 * pawnCountWin)
    | otherwise                                           = sf
    where !winPart | eg > 0    = me p
                   | otherwise = yo p
          !pawnsWin = pawns p .&. winPart
          pawnCountWin = popCount pawnsWin
          bishopMg = matPiece1 Bishop
          rookMg   = matPiece1 Rook
          nonPawnWin = npMat winPart
          losPart = occup p `less` winPart
          nonPawnLos = npMat losPart
          pawnsLos = pawns p .&. losPart
          pawnCountLos = popCount pawnsLos
          losKingOnOwnPawn | eg > 0    = yoKAttacs p .&. pawnsLos
                           | otherwise = myKAttacs p .&. pawnsLos
          oppoBishops | popCount (bishops p) /= 2          = False
                      | popCount (bishops p .&. me p) /= 1 = False
                      | otherwise = popCount (bishops p .&. darkSquares)  == 1
                                 && popCount (bishops p .&. lightSquares) == 1
          npMat part = matPiece1 Queen  * popCount (queens  p .&. part)
                     + rookMg           * popCount (rooks   p .&. part)
                     + bishopMg         * popCount (bishops p .&. part)
                     + matPiece1 Knight * popCount (knights p .&. part)
          sf = case sr of
                   Scale s -> s
                   _       -> 64
          queenSide = fileA .|. fileB .|. fileC .|. fileD
          kingSide  = fileE .|. fileF .|. fileG .|. fileH
          -- pawnsOnBothFlanks = pawns p .&. queenSide /= 0 && pawns p .&. kingSide /= 0
          winPawnsOneFlank  = pawnsWin .&. queenSide == 0 || pawnsWin .&. kingSide == 0

-- The part of the end game scale factor which is chess knowledge (not a heuristic): the winning side
-- (by the sign of the end game sum eg) has no pawns and at most a bishop more in pieces
{-# INLINE scaleKnowledge #-}
scaleKnowledge :: MyPos -> Int -> Maybe Int
scaleKnowledge p eg
    | eg /= 0 && pawns p .&. winPart == 0
      && nonPawnWin - nonPawnLos <= matPiece1 Bishop = Just $ noPawnsLowMatDiff nonPawnWin nonPawnLos
    | otherwise                                     = Nothing
    where !winPart | eg > 0    = me p
                   | otherwise = yo p
          losPart = occup p `less` winPart
          nonPawnWin = npMat winPart
          nonPawnLos = npMat losPart
          npMat part = matPiece1 Queen  * popCount (queens  p .&. part)
                     + matPiece1 Rook   * popCount (rooks   p .&. part)
                     + matPiece1 Bishop * popCount (bishops p .&. part)
                     + matPiece1 Knight * popCount (knights p .&. part)

noPawnsLowMatDiff :: Int -> Int -> Int
noPawnsLowMatDiff npWin npLos
    | npWin <  matPiece1 Rook   =  0
    | npLos <= matPiece1 Bishop =  4
    | otherwise                 = 14

rookEndgame :: Bool -> BBoard ->Int
rookEndgame winponeflank loskp
    | winponeflank && loskp /= 0 = 36
    | otherwise                  = 64

oneQueen :: MyPos -> BBoard -> BBoard -> Int
oneQueen p winp losp
    | queens p .&. winp /= 0 = 37 + 3 * popCount (losp .&. (bishops p .|. knights p))
    | otherwise              = 37 + 3 * popCount (winp .&. (bishops p .|. knights p))

-- Pieces without pawns against the lone king; mywin: yours is the lone king
kingAlone :: Bool -> SpecialEval
kingAlone mywin p
    | majorcnt >  0  = mateKMajxK mywin p
    | minorcnt == 1  = Score 0
    | minorcnt /= 2  = NotMatched       -- here should be maybe same like KBBK
    | bishops p == 0 = Score 0          -- KNNK
    | knights p == 0 = mateKBBK mywin p
    | otherwise      = mateKBNK mywin p
    where minorcnt = popCount $ bishops p .|. knights p
          majorcnt = popCount $ queens  p .|. rooks   p

-- Won endings against the lone king (scoreToMate): base, material compressed into [0, lkMatMax), progress
-- The total stays below the clamp of the static eval for any material:
-- lkBase + lkMatMax + lkProg * 80 = 19650 < 19744
lkBase, lkMatMax, lkMatC, lkProg :: Int
lkBase   = 10000	-- known win
lkMatMax = 9250		-- the material part tends to this (but stays below)
lkMatC   = 2000		-- material (2^shift2Cp units per cp) at half of lkMatMax
lkProg   = 5		-- per unit of edge^2 - kingdist^2

mateKBBK :: Bool -> SpecialEval
mateKBBK = scoreToMate pushToEdge

-- It seems that with 2 bishops or 1 major it's the same
-- rule to go to mate
mateKMajxK :: Bool -> SpecialEval
mateKMajxK = mateKBBK

mateKBNK :: Bool -> SpecialEval
mateKBNK mywin p
    | bishops p .&. lightSquares == 0 = scoreToMate pushToDarkCorner  mywin p
    | otherwise                       = scoreToMate pushToLightCorner mywin p

-- Make a score to mate the alone king
-- Given: a function to drive the weak king to some edge or corner (higher value means better score)
-- and which king is weak (mywin = True means: yours is weak)
-- The strong king must go near the weak king too
scoreToMate :: (Square -> Int) -> Bool -> SpecialEval
scoreToMate f mywin p = Score msc
    where !kweak | mywin     = ky
                 | otherwise = km
          !km = kingSquare (kings p) (me p)
          !ky = kingSquare (kings p) (yo p)
          !distk = squareDistance km ky	-- distance between kings - drive to low
          !distc = f kweak	-- driving function: drive to high
          -- The material of the strong side, compressed: strictly increasing, below lkMatMax
          -- (a plain cap would make the loss of a piece free when both ends are capped)
          !mat = abs (materWhite p) `unsafeShiftL` shift2Cp
          !mtc = lkMatMax * mat `quot` (mat + lkMatC)
          !sc  = lkBase + mtc + lkProg * (distc * distc - distk * distk)
          !msc = if mywin then sc else -sc	-- here the score is in centipawns

{-
squareDistArr :: UArray Int Int32
squareDistArr = array (0, 64*64-1) [(sqSqIdx s1 s2, squareDist s1 s2) | s1 <- [0..63], s2 <- [0..63]]
    where squareDist f t = max (abs (fr - tr)) (abs (fc - tc))
              where (fr, fc) = rankFile $ fromIntegral f
                    (tr, tc) = rankFile $ fromIntegral t

squareDistance :: Square -> Square -> Int
squareDistance !sq1 !sq2 = fromIntegral $ squareDistArr `unsafeAt` sqSqIdx sq1 sq2

sqSqIdx :: Square -> Square -> Int
sqSqIdx !sq1 !sq2 = (sq1 `unsafeShiftL` 6) + sq2
-}

{-# INLINE squareDistance #-}
squareDistance :: Square -> Square -> Int
squareDistance sq1 sq2 = max (abs $ r1 - r2) (abs $ f1 - f2)
    where (r1, f1) = rankFile $ fromIntegral sq1
          (r2, f2) = rankFile $ fromIntegral sq2

-- Distance to en adge on rank of file (i.e. 0 to 7) - take the nearest edge
edgeDistance :: Int -> Int
edgeDistance r = min r (7 - r)

-- pushTo... - used in special evaluations
-- pushToEdge - drive the weak king to an edge
-- Values: 0 (in center), 5, 8, 9 (on egde)
pushToEdge :: Square -> Int
pushToEdge sq = 9 - md * md
    where (r, f) = rankFile sq
          rd = edgeDistance r
          fd = edgeDistance f
          md = min rd fd

-- pushToDarkCorner: for KBNK end games with dark color bishop
-- push the weak king to A1 or H8
-- Values: 0 (on diagonale A8H1) to 7 (on A1 or H8)
pushToDarkCorner :: Square -> Int
pushToDarkCorner sq = abs $ r + f - 7
    where (r, f) = rankFile sq

-- pushToLightCorner: for KBNK end games with light color bishop
-- push the weak king to A8 or H1
-- Values: 0 (on diagonale A1H8) to 7 (on A8 or H1)
pushToLightCorner :: Square -> Int
pushToLightCorner sq = abs $ r - f
    where (r, f) = rankFile sq

----------------------------------------------------------------------------
-- Here we have the implementation of the evaluation items
----------------------------------------------------------------------------

------ King Safety ------
kingSafe :: MyPos -> EvalWeights -> MidEnd -> MidEnd
kingSafe p !ew = mad (ewKingSafe ew) ksafe
    where !ksafe = ksSide (yo p) (yoKAttacs p) (myPAttacs p) (myNAttacs p) (myBAttacs p) (myRAttacs p)
                          (myQAttacs p) (myKAttacs p) (myAttacs p)
                 - ksSide (me p) (myKAttacs p) (yoPAttacs p) (yoNAttacs p) (yoBAttacs p) (yoRAttacs p)
                          (yoQAttacs p) (yoKAttacs p) (yoAttacs p)

-- To make the sum and count in one pass
data Flc = Flc !Int !Int

fadd :: Flc -> Flc -> Flc
fadd (Flc f1 q1) (Flc f2 q2) = Flc (f1+f2) (q1+q2)

ksSide :: BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Int
ksSide !yop !yok !myp !myn !myb !myr !myq !myk !mya
    | myq == 0  = 0
    | otherwise = mattacs
    where qual a p
              | yoka == 0 = Flc 0 0
              | y == 1    = Flc 1 p
              | y == 2    = Flc 1 (p `unsafeShiftL` 1)
              | y == 3    = Flc 1 (p `unsafeShiftL` 2)
              | otherwise = Flc 1 (p `unsafeShiftL` 3)
              where !yoka = yok .&. a
                    y = popCount yoka
          -- qualWeights = [1, 3, 3, 5, 7, 3]
          !qp = qual myp 1
          !qn = qual myn 3
          !qb = qual myb 3
          !qr = qual myr 5
          !qq = qual myq 7
          !qk = qual myk 3
          !(Flc c q) = fadd qp $ fadd qn $ fadd qb $ fadd qr $ fadd qq qk
          !mattacs
              | c == 0 = 0
              | otherwise = fromIntegral $ attCoef `unsafeAt` ixt
              -- where !freey = popCount $ yok `less` (mya .|. yop)
              --       !conce = popCount $ yok .&. mya
              -- This is equivalent to:
              where !freco = popCount $ yok `less` (yop `less` mya)
                    !ixm = c * q `unsafeShiftR` 2
                    !ixt = ixm + c + ksShift - freco
                    ksShift = 13

-- We take the maximum of 283 because:
-- Quali max: 8 * (1 + 3 + 3 + 5 + 7 + 3) = 176
-- Flag max: 6
-- 6 * 176 / 4 + 6 + 13 = 283
attCoef :: UArray Int Int32
attCoef = listArray (0, 283) $ take zeros (repeat 0) ++ [ f x | x <- [0..63] ] ++ repeat (f 63)
    where -- Without the scaling, f will take max value of 4000 for 63
          f :: Int -> Int32
          f x = let y = fromIntegral x :: Double
                in round $ maxks * (2.92968750 - 0.03051758*y)*y*y / 4000
          zeros = 8
          maxks = 4500

kingSquare :: BBoard -> BBoard -> Square
kingSquare kingsb colorp = firstOne $ kingsb .&. colorp
{-# INLINE kingSquare #-}

------ Safe checks ------

-- The safe check squares of the side to move (branch chksm: the one feature which carries the safe checks term
-- of branch chks, TUNING-HISTORY finding 76; reference: scM of chks_features in hv_feat.py, BarbarossaTuning):
-- per piece type X (N, B, R, Q) the empty squares from which a piece of type X of the side to move which
-- reaches the square now would give check to the other king and which the other side does not attack (any
-- piece, king and pawns included), summed over the types (a square counts once per type which reaches it)
-- Side to move only, not a difference: it can give these checks now
-- The attack maps are those of the position (Moves.Core.posLazy: pseudo attacks with the full occupancy, as
-- attacks_mask of python-chess: pinned pieces count, no x-rays)
safeChecks :: MyPos -> EvalWeights -> MidEnd -> MidEnd
safeChecks p !ew = mad (ewSChkMover ew) sc
    where !ksq  = kingSquare (kings p) (yo p)
          !occ  = occup p
          !safe = complement (occ .|. yoAttacs p)
          !cb   = bAttacs occ ksq
          !cr   = rAttacs occ ksq
          !sc   = popCount (myNAttacs p .&. nAttacs ksq .&. safe)
                + popCount (myBAttacs p .&. cb .&. safe)
                + popCount (myRAttacs p .&. cr .&. safe)
                + popCount (myQAttacs p .&. (cb .|. cr) .&. safe)

------ Move-choice terms: pawn structure, pins and defence, low mobility, threats, forks ------

-- The five feature sets of the move-choice screen which pass together (branch mcj5, set j5 of TUNING-HISTORY
-- finding 77). The reference is hv_feat.py of BarbarossaTuning (branch mcy): pstr_side, pind_side, zmob_side
-- (without the queen), threat_features and fork_side; the columns of TuneSGD -X equal its values
-- The attack maps are those of the position (Moves.Core.posLazy: pseudo attacks with the full occupancy, as
-- attacks_mask of python-chess: pinned pieces attack and defend, no x-rays, a king attacks all its neighbours)

-- Pawn structure (pstr_side), side to move minus other:
-- ewUnopp3/4/5: pawns, not passed, with no enemy pawn ahead on their file (unopposed), by relative rank (<= 3,
--   4, >= 5)
-- ewUnoppConn: unopposed pawns with an unopposed own pawn on an adjacent file, rank +- 1
-- ewCandPass3/4/5: unopposed pawns with at least as many own pawns on the adjacent files level or behind as
--   enemy pawns on the adjacent files ahead (candidate passers), by relative rank
-- ewPassBehind: passed pawns with an own pawn directly behind
-- ewPassDist: file distance of the outermost own passed pawns (0 with less than two)
pawnStruct :: MyPos -> EvalWeights -> MidEnd -> MidEnd
pawnStruct p !ew = mad (ewUnopp3     ew) (mu3 - yu3) .
                   mad (ewUnopp4     ew) (mu4 - yu4) .
                   mad (ewUnopp5     ew) (mu5 - yu5) .
                   mad (ewUnoppConn  ew) (muc - yuc) .
                   mad (ewCandPass3  ew) (mc3 - yc3) .
                   mad (ewCandPass4  ew) (mc4 - yc4) .
                   mad (ewCandPass5  ew) (mc5 - yc5) .
                   mad (ewPassBehind ew) (mpb - ypb) .
                   mad (ewPassDist   ew) (mpd - ypd)
    where !mps = pawns p .&. me p
          !yps = pawns p .&. yo p
          !(PStr mu3 mu4 mu5 muc mc3 mc4 mc5 mpb mpd) = pawnStrSide (moving p) mps yps (passed p)
          !(PStr yu3 yu4 yu5 yuc yc3 yc4 yc5 ypb ypd) = pawnStrSide (other (moving p)) yps mps (passed p)

data PStr = PStr !Int !Int !Int !Int !Int !Int !Int !Int !Int

data C3 = C3 !Int !Int !Int

-- The pawn structure of one side: its colour, own pawns, enemy pawns, all passed pawns
pawnStrSide :: Color -> BBoard -> BBoard -> BBoard -> PStr
pawnStrSide c !own !opp !pass = PStr u3 u4 u5 uc c3 c4 c5 pb pd
    where !mp = own .&. pass
          !uo = (own `less` pass) `less` back opp	-- no enemy pawn ahead on the file
          !u3 = popCount (uo .&. r3)
          !u4 = popCount (uo .&. r4)
          !u5 = popCount uo - u3 - u4
          !un = uo .|. (uo `unsafeShiftL` 8) .|. (uo `unsafeShiftR` 8)
          !uc = popCount (uo .&. sides un)
          !(C3 c3 c4 c5) = cands uo (C3 0 0 0)
          cands !b acc
              | b == 0    = acc
              | otherwise = cands (b .&. (b - 1)) (cand (b .&. negate b) acc)
          cand !bb acc@(C3 a3 a4 a5)
              | sup < sen      = acc
              | bb .&. r3 /= 0 = C3 (a3 + 1) a4 a5
              | bb .&. r4 /= 0 = C3 a3 (a4 + 1) a5
              | otherwise      = C3 a3 a4 (a5 + 1)
              where !sen = popCount (sides (ahead bb) .&. opp)	-- enemy pawns on the adjacent files ahead
                    !sup = popCount (sides (back bb .|. bb) .&. own)	-- own pawns there level or behind
          !pb = popCount (mp .&. ahead1 own)
          !pd | mp .&. (mp - 1) == 0 = 0
              | otherwise            = 63 - countLeadingZeros fs - countTrailingZeros fs
          fs = let !x1 = mp .|. (mp `unsafeShiftR` 32)
                   !x2 = x1 .|. (x1 `unsafeShiftR` 16)
               in (x2 .|. (x2 `unsafeShiftR` 8)) .&. 0xFF	-- the files of the passed pawns
          sides x = bbLeft x .|. bbRight x
          ahead x | c == White = shadowUp x
                  | otherwise  = shadowDown x
          back x  | c == White = shadowDown x
                  | otherwise  = shadowUp x
          ahead1 x | c == White = x `unsafeShiftL` 8
                   | otherwise  = x `unsafeShiftR` 8
          r3 | c == White = row1 .|. row2 .|. row3
             | otherwise  = row6 .|. row7 .|. row8
          r4 | c == White = row4
             | otherwise  = row5

-- Pins and defence (pind_side) and low mobility (zmob_side without the queen), side to move minus other:
-- ewPinKing: own knights, bishops, rooks, queens pinned to the own king by an enemy bishop, rook or queen
-- ewPinQueen: own knights, bishops, rooks pinned to an own queen by an enemy bishop or rook (pairs of queen
--   and pinner)
-- ewDblAttack: squares of the enemy half (relative ranks 5 - 8) attacked by two or more own knights, bishops,
--   rooks, queens
-- ewDefended: own knights, bishops, rooks, queens defended by any own piece; ewDefByPawn: by an own pawn
-- ewMob0X / ewMob1X (X = knight, bishop, rook): pieces of type X which attack no / exactly one square of the
--   mobility area (that of mobDiff)
-- ewOpenDirB / R: the open directions of the bishops (rooks), summed: a direction is open when its ray (up to
--   and with the first blocker) has a square of the mobility area; ewLowDirB / R: bishops (rooks) with at most
--   one open direction
pieceTerms :: MyPos -> EvalWeights -> MidEnd -> MidEnd
pieceTerms p !ew = mad (ewPinKing    ew) (mpk - ypk) .
                   mad (ewPinQueen   ew) (mpq - ypq) .
                   mad (ewDblAttack  ew) (mdb - ydb) .
                   mad (ewDefended   ew) (mdf - ydf) .
                   mad (ewDefByPawn  ew) (mdp - ydp) .
                   mad (ewMob0Knight ew) (mn0 - yn0) .
                   mad (ewMob1Knight ew) (mn1 - yn1) .
                   mad (ewMob0Bishop ew) (mb0 - yb0) .
                   mad (ewMob1Bishop ew) (mb1 - yb1) .
                   mad (ewMob0Rook   ew) (mr0 - yr0) .
                   mad (ewMob1Rook   ew) (mr1 - yr1) .
                   mad (ewOpenDirB   ew) (mbd - ybd) .
                   mad (ewOpenDirR   ew) (mrd - yrd) .
                   mad (ewLowDirB    ew) (mbl - ybl) .
                   mad (ewLowDirR    ew) (mrl - yrl)
    where !(PcS mpk mpq mdb mdf mdp mn0 mn1 mb0 mb1 mr0 mr1 mbd mrd mbl mrl) = pieceSide True  p
          !(PcS ypk ypq ydb ydf ydp yn0 yn1 yb0 yb1 yr0 yr1 ybd yrd ybl yrl) = pieceSide False p

data PcS = PcS !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int

-- The attacks of the pieces folded so far: squares attacked once or more, twice or more; then the pieces
-- with no / one square of the mobility area, the open directions and the pieces with at most one
data PcA = PcA !BBoard !BBoard !Int !Int !Int !Int

-- Pins, defence and low mobility of one side (the side to move or the other)
-- The attacks of a piece are the attacks of its type when it is the only one of the type; for the bishops
-- also when no two of them stand on squares of the same colour (a bishop attacks only that colour)
pieceSide :: Bool -> MyPos -> PcS
pieceSide mv p = PcS pk pq dbl dfd dfp n0 n1 b0 b1 r0 r1 bd rd bl rl
    where (!c, !own, !opp, !oatt, !opatt, !epatt, !onatt, !obatt, !oratt, !oqatt)
              | mv        = (moving p, me p, yo p, myAttacs p, myPAttacs p, yoPAttacs p,
                             myNAttacs p, myBAttacs p, myRAttacs p, myQAttacs p)
              | otherwise = (other (moving p), yo p, me p, yoAttacs p, yoPAttacs p, myPAttacs p,
                             yoNAttacs p, yoBAttacs p, yoRAttacs p, yoQAttacs p)
          !occ  = occup p
          !ops  = pawns p .&. own
          !ons  = knights p .&. own
          !obs  = bishops p .&. own
          !ors  = rooks p .&. own
          !oqs  = queens p .&. own
          !nbr  = ons .|. obs .|. ors
          !pcs  = nbr .|. oqs
          !ksq  = kingSquare (kings p) own
          (!lowr, !blk, !half)
              | c == White = (row2 .|. row3, occ `unsafeShiftR` 8, row5 .|. row6 .|. row7 .|. row8)
              | otherwise  = (row6 .|. row7, occ `unsafeShiftL` 8, row1 .|. row2 .|. row3 .|. row4)
          !area = complement $ (ops .&. (lowr .|. blk)) .|. (kings p .&. own) .|. epatt
          !pk = pinsR occ ksq pcs ((rooks p .|. queens p) .&. opp)
              + pinsB occ ksq pcs ((bishops p .|. queens p) .&. opp)
          !pq | oqs == 0  = 0
              | otherwise = queenPins occ oqs nbr (rooks p .&. opp) (bishops p .&. opp)
          -- Mobility per piece and the squares attacked twice
          !bcol = popCount (obs .&. lightSquares) <= 1 && popCount (obs .&. darkSquares) <= 1
          !(PcA o1 t1 n0 n1 _  _ ) = pcFoldN area ons onatt
          !(PcA o2 t2 b0 b1 bd bl) = pcFoldS False bcol  occ area obs obatt o1 t1
          !(PcA o3 t3 r0 r1 rd rl) = pcFoldS True  False occ area ors oratt o2 t2
          !t4 | oqs .&. (oqs - 1) == 0 = t3 .|. (o3 .&. oqatt)
              | otherwise              = queensTwice occ oqs o3 t3
          !dbl = popCount (t4 .&. half)
          !dfd = popCount (pcs .&. oatt)
          !dfp = popCount (pcs .&. opatt)

-- The per piece folds of pieceSide are functions of their own, called once per type: inlined into pieceSide,
-- the compiler copied their loops into every branch before them (17 copies of the rook loop)
-- The counts of a step have no branches (nonZeroI): with them the step was compiled as a tree of its outcomes

-- Knights: mobility area, knights, attacks of the knights; the squares attacked once or more, twice or more,
-- the knights with no / one square of the mobility area (open directions 0)
pcFoldN :: BBoard -> BBoard -> BBoard -> PcA
pcFoldN !area !bb !un = go bb 0 0 0 0
    where !single = bb .&. (bb - 1) == 0
          -- The result is built at the end (no accumulator returned as it is): so it is returned unboxed; the
          -- bindings of a step are lazy: they are used in the recursive call only (firstOne 0 is no square)
          go !b !o !t !z0 !z1
              | b == 0    = PcA o t z0 z1 0 0
              | otherwise = go (b .&. (b - 1)) (o .|. a) (t .|. (o .&. a)) z0' z1'
              where sq  = firstOne b
                    a | single    = un
                      | otherwise = nAttacs sq
                    aa  = a .&. area
                    nz  = nonZeroI aa
                    z0' = z0 + 1 - nz	-- no square of the area
                    z1' = z1 + nz - nonZeroI (aa .&. (aa - 1))	-- one square

-- Bishops (rk False) or rooks (rk True): whether the attacks of a bishop are those of its colour (csp),
-- occupancy, mobility area, the pieces, their attacks, the squares attacked once or more, twice or more by
-- the pieces folded before
pcFoldS :: Bool -> Bool -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> PcA
pcFoldS !rk !csp !occ !area !bb !un !o0 !t0 = go bb o0 t0 0 0 0 0
    where !single = bb .&. (bb - 1) == 0
          go !b !o !t !z0 !z1 !d !l
              | b == 0    = PcA o t z0 z1 d l
              | otherwise = go (b .&. (b - 1)) (o .|. a) (t .|. (o .&. a)) z0' z1' (d + od) l'
              where sq  = firstOne b
                    a | single    = un
                      | csp       = un .&. sqColour sq
                      | rk        = rAttacs occ sq
                      | otherwise = bAttacs occ sq
                    aa  = a .&. area
                    nz  = nonZeroI aa
                    z0' = z0 + 1 - nz	-- no square of the area
                    z1' = z1 + nz - nonZeroI (aa .&. (aa - 1))	-- one square
                    -- Rooks: the rank of the rook splits E from N and W from S
                    -- Bishops: the files right of the bishop split NE from NW and SE from SW
                    sp | rk        = 0xFF `unsafeShiftL` (sq .&. 56)
                       | otherwise = ((0xFE `unsafeShiftL` (sq .&. 7)) .&. 0xFF) * fileA
                    od  = openDirs aa sq sp
                    l'  = l + fromIntegral ((fromIntegral (od - 2) :: BBoard) `unsafeShiftR` 63)	-- od <= 1

-- Two or more queens: the squares attacked twice or more, given occupancy, queens and the squares attacked
-- once or more, twice or more by the other pieces
queensTwice :: BBoard -> BBoard -> BBoard -> BBoard -> BBoard
queensTwice !occ !bb !o0 !t0 = go bb o0 t0
    where go !b !o !t
              | b == 0    = t
              | otherwise = let !a = qAttacs occ (firstOne b) in go (b .&. (b - 1)) (o .|. a) (t .|. (o .&. a))

-- Open directions of a slider on a square, given its attacks in the mobility area and the split of the rays
-- with a higher square index (and the lower ones) in two directions
openDirs :: BBoard -> Square -> BBoard -> Int
openDirs !aa !sq !s = nonZeroI (hi .&. s) + nonZeroI (hi `less` s) + nonZeroI (lo .&. s) + nonZeroI (lo `less` s)
    where !b  = uBit sq
          !lo = aa .&. (b - 1)
          !hi = aa `less` (b .|. (b - 1))

-- The squares of the colour of a square
{-# INLINE sqColour #-}
sqColour :: Square -> BBoard
sqColour sq
    | lightSquares `uTestBit` sq = lightSquares
    | otherwise                  = darkSquares

-- The lines of a square on the empty board, of the rook and of the bishop
rLinesArr, bLinesArr :: UArray Int BBoard
rLinesArr = listArray (0, 63) [ rAttacs 0 sq | sq <- [0 .. 63] ]
bLinesArr = listArray (0, 63) [ bAttacs 0 sq | sq <- [0 .. 63] ]

-- Pins on the rook (bishop) rays of a square: the first piece on the ray is one which can be pinned (pn), the
-- next one an enemy slider of the ray's kind (sl); counted by pinner (each pins one piece)
pinsR, pinsB :: BBoard -> Square -> BBoard -> BBoard -> Int
pinsR !occ !sq !pn !sl
    | rLinesArr `unsafeAt` sq .&. sl == 0 = 0
    | otherwise = let !a = rAttacs occ sq
                      !x = rAttacs (occ `less` (a .&. pn)) sq
                  in popCount ((x `less` a) .&. sl)
pinsB !occ !sq !pn !sl
    | bLinesArr `unsafeAt` sq .&. sl == 0 = 0
    | otherwise = let !a = bAttacs occ sq
                      !x = bAttacs (occ `less` (a .&. pn)) sq
                  in popCount ((x `less` a) .&. sl)

-- Pins to the queens: occupancy, own queens, own pieces which can be pinned, enemy rooks, enemy bishops
queenPins :: BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Int
queenPins !occ !qs !pn !er !eb = go qs 0
    where go !b !s
              | b == 0    = s
              | otherwise = let !q = firstOne b
                            in go (b .&. (b - 1)) (s + pinsR occ q pn er + pinsB occ q pn eb)

-- Threatened pieces (threat_features), the side to move (ewThrMover*) and the other side (ewThrOther*) apart,
-- not differences: a pawn, knight, bishop, rook or queen is threatened when it is attacked and not defended, or
-- attacked by a less valuable piece (values 1, 3, 3, 5, 9; a king is never the cheaper attacker)
-- ewThrX1, ewThrX2: the value of the most valuable / second most valuable threatened piece of the side (0: none)
-- ewThrXTwo: 1 when the side has two or more threatened pieces
threats :: MyPos -> EvalWeights -> MidEnd -> MidEnd
threats p !ew = mad (ewThrMover1   ew) m1 .
                mad (ewThrMover2   ew) m2 .
                mad (ewThrMoverTwo ew) mn .
                mad (ewThrOther1   ew) o1 .
                mad (ewThrOther2   ew) o2 .
                mad (ewThrOtherTwo ew) on
    where !(Thr m1 m2 mn) = threatSide p (me p) (myAttacs p) (yoAttacs p)
                                       (yoPAttacs p) (yoNAttacs p) (yoBAttacs p) (yoRAttacs p)
          !(Thr o1 o2 on) = threatSide p (yo p) (yoAttacs p) (myAttacs p)
                                       (myPAttacs p) (myNAttacs p) (myBAttacs p) (myRAttacs p)

data Thr = Thr !Int !Int !Int

-- The threatened pieces of one side: the position, own pieces, own attacks, enemy attacks (all, pawns,
-- knights, bishops, rooks)
-- Without branches: the classes of threatened pieces (pawns, knights and bishops, rooks, queens: i = 0 .. 3)
-- as bits of a word, bit 2i+1 for one or more threatened pieces of class i, bit 2i+2 for two or more, bit 0
-- always; the highest bit gives the most valuable threatened piece, the highest after it the second (0 when
-- it is bit 0); thrVals holds the values by bit index in its nibbles
-- NOINLINE: so small, it would be inlined twice into threats, and threats into the 4 eval entry points
{-# NOINLINE threatSide #-}
threatSide :: MyPos -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Thr
threatSide p !own !oatt !eatt !epa !ena !eba !era = Thr v1 v2 n2
    where !hang = eatt `less` oatt
          !a1   = epa .|. ena .|. eba
          !xp   = own .&. pawns p .&. hang
          !xm   = own .&. (knights p .|. bishops p) .&. (hang .|. epa)
          !xr   = own .&. rooks p .&. (hang .|. a1)
          !xq   = own .&. queens p .&. (hang .|. a1 .|. era)
          !w    = 1 .|. thermo 1 xp .|. thermo 3 xm .|. thermo 5 xr .|. thermo 7 xq
          !h1   = 63 - countLeadingZeros w
          !h2   = 63 - countLeadingZeros ((w `xor` uBit h1) .|. 1)
          !v1   = fromIntegral $ (thrVals `unsafeShiftR` (4 * h1)) .&. 15
          !v2   = fromIntegral $ (thrVals `unsafeShiftR` (4 * h2)) .&. 15
          !u    = xp .|. xm .|. xr .|. xq
          !n2   = fromIntegral $ nonZero (u .&. (u - 1))

-- The values of the threatened pieces by the bit index of threatSide: 0, 1, 1, 3, 3, 5, 5, 9, 9
thrVals :: BBoard
thrVals = 0x995533110

-- Bit i when a bitboard is not empty, bit i+1 when it has two or more squares
{-# INLINE thermo #-}
thermo :: Int -> BBoard -> BBoard
thermo !i !x = (nonZero x `unsafeShiftL` i) .|. (nonZero (x .&. (x - 1)) `unsafeShiftL` (i + 1))

-- 1 when a bitboard is not empty, else 0, without a branch
{-# INLINE nonZero #-}
nonZero :: BBoard -> BBoard
nonZero !x = (x .|. negate x) `unsafeShiftR` 63

{-# INLINE nonZeroI #-}
nonZeroI :: BBoard -> Int
nonZeroI = fromIntegral . nonZero

-- Forks one move away (fork_side), the side to move (Mover) and the other side (Other) apart, not differences:
-- ewForkPX: 1 when a safe pawn push (single or double) attacks two enemy pieces (not pawns, the king counts)
-- ewPushThrX: the enemy pieces (not pawns) attacked from the squares of the safe pawn pushes
-- ewForkNX: 1 when a knight can go to a safe square from which it attacks two valuable targets (king, queen,
--   rook, a knight or bishop not defended)
-- Safe: not attacked by an enemy pawn, and not attacked by the enemy or defended (for the knight: by the
-- side's other pieces)
forks :: MyPos -> EvalWeights -> MidEnd -> MidEnd
forks p !ew = mad (ewForkPMover   ew) fm .
              mad (ewForkPOther   ew) fo .
              mad (ewPushThrMover ew) pm .
              mad (ewPushThrOther ew) po .
              mad (ewForkNMover   ew) nm .
              mad (ewForkNOther   ew) no
    where !nonm = myPAttacs p .|. myBAttacs p .|. myRAttacs p .|. myQAttacs p .|. myKAttacs p
          !nony = yoPAttacs p .|. yoBAttacs p .|. yoRAttacs p .|. yoQAttacs p .|. yoKAttacs p
          !(Frk fm pm nm) = forkSide (moving p) p (me p) (yo p) (myAttacs p) (yoAttacs p) (yoPAttacs p) nonm
                                     (myNAttacs p)
          !(Frk fo po no) = forkSide (other (moving p)) p (yo p) (me p) (yoAttacs p) (myAttacs p) (myPAttacs p) nony
                                     (yoNAttacs p)

data Frk = Frk !Int !Int !Int

-- The forks of one side: its colour, the position, own and enemy pieces, own and enemy attacks, enemy pawn
-- attacks, own attacks without the knights, own knight attacks
forkSide :: Color -> MyPos -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Frk
forkSide c p !own !opp !oatt !eatt !epa !nonn !onatt = Frk fp pt nf
    where !occ  = occup p
          !ops  = pawns p .&. own
          !tgt  = opp `less` pawns p
          !safe = complement epa .&. (complement eatt .|. oatt)
          (!push, !both, !hits)
              | c == White = let !s  = (ops `unsafeShiftL` 8) `less` occ
                                 !d  = ((s .&. row3) `unsafeShiftL` 8) `less` occ
                                 !ps = (s .|. d) .&. safe
                             in (ps, ((tgt `less` fileA) `unsafeShiftR` 9) .&. ((tgt `less` fileH) `unsafeShiftR` 7),
                                 ((ps `less` fileA) `unsafeShiftL` 7) .|. ((ps `less` fileH) `unsafeShiftL` 9))
              | otherwise  = let !s  = (ops `unsafeShiftR` 8) `less` occ
                                 !d  = ((s .&. row6) `unsafeShiftR` 8) `less` occ
                                 !ps = (s .|. d) .&. safe
                             in (ps, ((tgt `less` fileA) `unsafeShiftL` 7) .&. ((tgt `less` fileH) `unsafeShiftL` 9),
                                 ((ps `less` fileA) `unsafeShiftR` 9) .|. ((ps `less` fileH) `unsafeShiftR` 7))
          !fp | push .&. both /= 0 = 1
              | otherwise          = 0
          !pt = popCount (hits .&. tgt)
          !ons = knights p .&. own
          !val = opp .&. (kings p .|. queens p .|. rooks p .|. ((knights p .|. bishops p) `less` eatt))
          -- A knight can go to a fork square (from which a knight attacks two or more valuable targets): a
          -- square it attacks, not of an own piece or attacked by an enemy pawn, and not attacked by the enemy
          -- or defended by the side's other pieces. Set-wise over all knights: a square attacked by two own
          -- knights is defended by the other one, for each of them
          !nf | ons == 0 || val .&. (val - 1) == 0 = 0
              | reach == 0 || knightTwice val .&. reach == 0 = 0
              | otherwise = 1
          reach = (onatt `less` (own .|. epa)) .&. (complement eatt .|. nonn .|. twice)
          twice | ons .&. (ons - 1) == 0 = 0
                | otherwise              = knightTwice ons

-- The squares attacked twice or more by knights on the squares of a bitboard, set-wise by the 8 knight
-- directions: two knights attack a square from two different directions
knightTwice :: BBoard -> BBoard
knightTwice !b = t8
    where !o1 = (b `less` fileH) `unsafeShiftL` 17
          !d2 = (b `less` fileA) `unsafeShiftL` 15
          !d3 = (b `less` (fileG .|. fileH)) `unsafeShiftL` 10
          !d4 = (b `less` (fileA .|. fileB)) `unsafeShiftL` 6
          !d5 = (b `less` fileA) `unsafeShiftR` 17
          !d6 = (b `less` fileH) `unsafeShiftR` 15
          !d7 = (b `less` (fileA .|. fileB)) `unsafeShiftR` 10
          !d8 = (b `less` (fileG .|. fileH)) `unsafeShiftR` 6
          !t2 = o1 .&. d2
          !o2 = o1 .|. d2
          !t3 = t2 .|. (o2 .&. d3)
          !o3 = o2 .|. d3
          !t4 = t3 .|. (o3 .&. d4)
          !o4 = o3 .|. d4
          !t5 = t4 .|. (o4 .&. d5)
          !o5 = o4 .|. d5
          !t6 = t5 .|. (o5 .&. d6)
          !o6 = o5 .|. d6
          !t7 = t6 .|. (o6 .&. d7)
          !o7 = o6 .|. d7
          !t8 = t7 .|. (o7 .&. d8)

------ Material ------

-- Material is part of the compiled PST (the piece values on every square, see Struct.Pst), like the
-- former terms for rook pawns and knights in the center (branch fold)

------ King placement and opennes ------

-- Depending on which pieces are on the board we have some preferences
-- where the king should be placed. For example, in the opening and middle game it should
-- be in some corner, in endgame it should be near some (passed) pawn(s)
-- We calculate the king opennes here, as we have all we need
-- We also give a bonus for a king beeing near pawn(s)
kingPlace :: EvalParams -> MyPos -> EvalWeights -> MidEnd -> MidEnd
kingPlace ep p !ew = mad (ewKingPawn      ew) kpa .
                     mad (ewKingThreat    ew) ktr .
                     mad (ewKingOpen      ew) ko .
                     mad (ewKingPlaceCent ew) kcd .
                     mad (ewKingPlacePwns ew) kpd .
                     mad (ewKingProtB     ew) kpb .
                     mad (ewKingProtN     ew) kpn
    where !kcd = (mpl - ypl) `unsafeShiftR` epMaterBonusScale ep
          !kpd = (mpi - ypi) `unsafeShiftR` epPawnBonusScale  ep
          !mks = kingSquare (kings p) $ me p
          !yks = kingSquare (kings p) $ yo p
          !mkm = materFun yminor yrooks yqueens
          !ykm = materFun mminor mrooks mqueens
          (!mpl, !ypl, !mpi, !ypi)
              | moving p == White = ( kingMaterBonus yqueens White mpawns mkm mks
                                    , kingMaterBonus mqueens Black ypawns ykm yks
                                    , kingPawnsBonus mks mpassed ypassed
                                    , kingPawnsBonus yks mpassed ypassed
                                    )
              | otherwise         = ( kingMaterBonus yqueens Black mpawns mkm mks
                                    , kingMaterBonus mqueens White ypawns ykm yks
                                    , kingPawnsBonus mks ypassed mpassed
                                    , kingPawnsBonus yks ypassed mpassed
                                    )
          !mrooks  = popCount $ rooks p .&. me p
          !mqueens = popCount $ queens p .&. me p
          !mminor  = popCount $ (bishops p .|. knights p) .&. me p
          !yrooks  = popCount $ rooks p .&. yo p
          !yqueens = popCount $ queens p .&. yo p
          !yminor  = popCount $ (bishops p .|. knights p) .&. yo p
          !mpawns  = pawns p .&. me p
          !ypawns  = pawns p .&. yo p
          !mpassed = passed p .&. me p
          !ypassed = passed p .&. yo p
          materFun m r q = (m * epMaterMinor ep + r * epMaterRook ep + q * epMaterQueen ep)
                               `unsafeShiftR` epMaterScale ep
          !ko = adv - own
          mwb = popCount $ bAttacs (pawns p) mks .&. nopawns
          mwr = popCount $ rAttacs (pawns p) mks .&. nopawns
          ywb = popCount $ bAttacs (pawns p) yks .&. nopawns
          ywr = popCount $ rAttacs (pawns p) yks .&. nopawns
          nopawns = complement $ pawns p
          comb !oR !oQ !wb !wr = let r = oR * wr
                                     q = oQ * (wb + wr)
                                 in r + q*q
          own = comb yrooks yqueens mwb mwr
          adv = comb mrooks mqueens ywb ywr
          -- King on pawns: more is better (now linear)
          pmkpa = popCount (myKAttacs p .&. pawns p)
          pykpa = popCount (yoKAttacs p .&. pawns p)
          !kpa = pmkpa - pykpa
          -- Threat by king only pieces:
          -- pieces attacked by king and not defended by a pawn
          pmktr = popCount (myKAttacs p .&. yo p .&. nopawns `less` yoPAttacs p)
          pyktr = popCount (yoKAttacs p .&. me p .&. nopawns `less` myPAttacs p)
          !ktr = pmktr - pyktr
          -- King protector: bishops & knights malus when far from own king
          !mkpb = foldr (perBishop mks) 0 $ bbToSquares $ bishops p .&. me p
          !ykpb = foldr (perBishop yks) 0 $ bbToSquares $ bishops p .&. yo p
          !kpb  = mkpb - ykpb
          !mkpn = foldr (perKnight mks) 0 $ bbToSquares $ knights p .&. me p
          !ykpn = foldr (perKnight yks) 0 $ bbToSquares $ knights p .&. yo p
          !kpn  = mkpn - ykpn
          perBishop ks sq pro = pro + squareDistance ks sq
          perKnight ks sq pro = pro + squareDistance ks sq

-- Rank & File of a square
rankOf :: Square -> Int
rankOf s = s `unsafeShiftR` 3

fileOf :: Square -> Int
fileOf s = s .&. 7

rankFile :: Square -> (Int, Int)
rankFile sq = sq `divMod` 8

promoW, promoB :: Square -> Square
promoW s = fileOf s + 56
promoB s = fileOf s

-- We give bonus also for pawn promotion squares, if the pawn is near enough to promote
-- Give as parameter bitboards for all pawns, white pawns and black pawns for performance
-- The squares in front of the passers and their promotion squares, one per passer (a square can
-- count more than once), as bitboard loops without lists
kingPawnsBonus :: Square -> BBoard -> BBoard -> Int
kingPawnsBonus !ksq !wpass !bpass
    = kpbSum ksq 63 0 (wpass `unsafeShiftL` 8) + kpbSum ksq 63 0 (bpass `unsafeShiftR` 8)
    + kpbSum ksq 7 56 wpass + kpbSum ksq 7 0 bpass

-- Sum of the pawn bonus for the distances from the king square to the squares of the bitboard,
-- every square first mapped by: and with sm, or with so (63 0: itself, 7 56 / 7 0: the white /
-- black promotion square)
kpbSum :: Square -> Int -> Int -> BBoard -> Int
kpbSum !ksq !sm !so = go 0
    where go !acc !b
              | b == 0    = acc
              | otherwise = go (acc + pawnBonus (sqDistNoBranch ksq sq)) (b .&. (b - 1))
              where sq = (firstOne b .&. sm) .|. so

-- This is a bonus for the king beeing near one corner
-- It's bigger when the enemy has more material (only pieces)
-- and when that corner has a pawn shelter
-- NOINLINE: inlined, it would be copied to the 4 calls in kingPlace
{-# NOINLINE kingMaterBonus #-}
kingMaterBonus :: Int -> Color -> BBoard -> Int -> Square -> Int
kingMaterBonus !qs c !myp !mat !ksq
    | qs == 0   = 0
    | otherwise = kMatBonus c myp mat ksq

-- Black is mirrored to White (pawns byte swapped, king square xor 56; kings are always on the
-- board), so only the 4 distances to the own corners are computed, and without branches
kMatBonus :: Color -> BBoard -> Int -> Square -> Int
kMatBonus c !myp !mat !ksq = matFactor mat * (prxA + prxH)
    where !cm | c == White = 0
              | otherwise  = complement 0
          !mp = myp `xor` ((myp `xor` byteSwap64 myp) .&. cm)	-- own pawns, as for White
          !ks = ksq `xor` (56 .&. fromIntegral cm)		-- king square, as for White
          !prxA = (unsafeShiftL (opawns shA2) 1 + opawns shA3) * (prxBoQ 0 + prxBo 1)
          !prxH = (unsafeShiftL (opawns shH2) 1 + opawns shH3) * (prxBoQ 7 + prxBo 6)
          opawns = popCount . (.&. mp)
          prxBo  = proxyBonus . sqDistNoBranch ks
          prxBoQ = flip unsafeShiftR 2 . prxBo
          matFactor = unsafeAt matKCArr
          -- The shelter bitboards (for White)
          shA2 = row2 .&. (fileA .|. fileB .|. fileC)
          shA3 = row3 .&. (fileA .|. fileB .|. fileC)
          shH2 = row2 .&. (fileF .|. fileG .|. fileH)
          shH3 = row3 .&. (fileF .|. fileG .|. fileH)

-- Make it longer, for artificially increased distances
proxyBonusArr :: UArray Int Int    -- 0   1  2  3  4  5  6  7
proxyBonusArr = listArray (0, 15) $ [55, 20, 8, 4, 3, 2, 1] ++ repeat 0

pawnBonusArr :: UArray Int Int     -- 0    1   2   3   4   5  6  7
pawnBonusArr = listArray (0, 15) $ [220, 120, 70, 35, 23, 14, 7] ++ repeat 0

proxyBonus :: Int -> Int
proxyBonus = unsafeAt proxyBonusArr

pawnBonus :: Int -> Int
pawnBonus = unsafeAt pawnBonusArr

matKCArr :: UArray Int Int   -- 0              5             10
matKCArr = listArray (0, 63) $ [0, 0, 0, 1, 1, 2, 3, 4, 5, 7, 9, 10, 11, 12] ++ repeat 12

------ Rook placement points ------

evalRookPlc :: MyPos -> EvalWeights -> MidEnd -> MidEnd
evalRookPlc p !ew = mad (ewRookHOpen    ew) ho .
                    mad (ewRookConn     ew) rc .
                    mad (ewRookKingFile ew) kf .
                    mad (ewRookKingRank ew) kr
    where !mRs = rooks p .&. me p
          !mPs = pawns p .&. me p
          !mho = foldr (perRookPawns mPs) 0 $ bbToSquares mRs
          !yRs = rooks p .&. yo p
          !yPs = pawns p .&. yo p
          !yho = foldr (perRookPawns yPs) 0 $ bbToSquares yRs
          !ho  = mho - yho
          !mrc | myRAttacs p .&. me p .&. rooks p == 0 = 0
               | otherwise                             = 1
          !yrc | yoRAttacs p .&. yo p .&. rooks p == 0 = 0
               | otherwise                             = 1
          !rc = mrc - yrc
          -- Rook on opponent king ring file
          !mkf = foldr (perRookKingFile (yoKAttacs p)) 0 $ bbToSquares mRs
          !ykf = foldr (perRookKingFile (myKAttacs p)) 0 $ bbToSquares yRs
          !kf  = mkf - ykf
          -- Rook on opponent king ring rank
          !mkr = foldr (perRookKingRank (yoKAttacs p)) 0 $ bbToSquares mRs
          !ykr = foldr (perRookKingRank (myKAttacs p)) 0 $ bbToSquares yRs
          !kr  = mkr - ykr

perRookPawns :: BBoard -> Square -> Int -> Int
perRookPawns myp rsq ho
    | rco .&. myp  == 0 = ho + 1
    | otherwise         = ho
    where rco = fileBB rsq

perRookKingFile :: BBoard -> Square -> Int -> Int
perRookKingFile kir rsq kr
    | rco .&. kir  == 0 = kr + 1
    | otherwise         = kr
    where rco = fileBB rsq

perRookKingRank :: BBoard -> Square -> Int -> Int
perRookKingRank kir rsq kr
    | rco .&. kir  == 0 = kr + 1
    | otherwise         = kr
    where rco = rankBB rsq

fileBB :: Square -> BBoard
fileBB sq = rcolls `unsafeAt` (fileOf sq)
    where rcolls :: UArray Int BBoard
          rcolls = listArray (0, 7) [ fileA, fileB, fileC, fileD, fileE, fileF, fileG, fileH ]

rankBB :: Square -> BBoard
rankBB sq = rcolls `unsafeAt` (rankOf sq)
    where rcolls :: UArray Int BBoard
          rcolls = listArray (0, 7) [ row1, row2, row3, row4, row5, row6, row7, row8 ]

------ Mobility ------

mobiLity :: MyPos -> EvalWeights -> MidEnd -> MidEnd
mobiLity p ew mide
    | moving p == White = mobDiff p r23 r67 pbw pbb ew mide
    | otherwise         = mobDiff p r67 r23 pbb pbw ew mide
    where r23 = row2 .|. row3
          r67 = row6 .|. row7
          pbw = occup p `unsafeShiftR` 8
          pbb = occup p `unsafeShiftL` 8

-- No pawn mobility (which, calculated as attacks, is useless)
-- Mobility inspired by Stockfish, with mobility aria
mobDiff :: MyPos -> BBoard -> BBoard -> BBoard -> BBoard -> EvalWeights -> MidEnd -> MidEnd
mobDiff p mylr yolr mypb yopb ew = mad (ewMobilityKnight ew) n .
                                   mad (ewMobilityBishop ew) b .
                                   mad (ewMobilityRook   ew) r .
                                   mad (ewMobilityQueen  ew) q
    where !myPMA = me p .&. pawns p .&. (mylr .|. mypb)
          !yoPMA = yo p .&. pawns p .&. (yolr .|. yopb)
          !myMA  = complement $ myPMA .|. (kings p .&. me p) .|. yoPAttacs p
          !yoMA  = complement $ yoPMA .|. (kings p .&. yo p) .|. myPAttacs p
          !myN = popCount $ myNAttacs p .&. myMA
          !myB = popCount $ myBAttacs p .&. myMA
          !myR = popCount $ myRAttacs p .&. myMA
          !myQ = popCount $ myQAttacs p .&. myMA
          !yoN = popCount $ yoNAttacs p .&. yoMA
          !yoB = popCount $ yoBAttacs p .&. yoMA
          !yoR = popCount $ yoRAttacs p .&. yoMA
          !yoQ = popCount $ yoQAttacs p .&. yoMA
          !n = myN - yoN
          !b = myB - yoB
          !r = myR - yoR
          !q = myQ - yoQ

------ Center control ------

-- Bishops: take extended center
-- The attacks of pawns, knights and king on the center depend only on their squares (not on blockers):
-- they are in the PST (branch esimp, TUNING-HISTORY finding 39)
centerDiff :: MyPos -> EvalWeights -> MidEnd -> MidEnd
centerDiff p !ew = mad (ewCenterBAtts ew) bd .
                   mad (ewCenterRAtts ew) rd .
                   mad (ewCenterQAtts ew) qd
    where !mba = popCount $ myBAttacs p .&. excent
          !yba = popCount $ yoBAttacs p .&. excent
          !bd  = mba - yba
          !mra = popCount $ myRAttacs p .&. center
          !yra = popCount $ yoRAttacs p .&. center
          !rd  = mra - yra
          !mqa = popCount $ myQAttacs p .&. center
          !yqa = popCount $ yoQAttacs p .&. center
          !qd  = mqa - yqa
          center = 0x0000003C3C000000
          excent = 0x00003C3C3C3C0000

-------- Space for own pieces in our courtyard -----------

spaceDiff :: MyPos -> EvalWeights -> MidEnd -> MidEnd
spaceDiff p !ew = mad (ewSpace ew) sd
    where !sd = ms - ys
          (ms, ys)
              | moving p == White = (
                  spaceWhite (pawns p .&. me p) (myAttacs p) (yoPAttacs p) (yoAttacs p),
                  spaceBlack (pawns p .&. yo p) (yoAttacs p) (myPAttacs p) (myAttacs p)
                  )
              | otherwise = (
                  spaceBlack (pawns p .&. me p) (myAttacs p) (yoPAttacs p) (yoAttacs p),
                  spaceWhite (pawns p .&. yo p) (yoAttacs p) (myPAttacs p) (myAttacs p)
                  )

{-# INLINE spaceWhite #-}
spaceWhite :: BBoard -> BBoard -> BBoard -> BBoard -> Int
spaceWhite !mpawns !matts !ypatts !yatts = sv
    where yard = (fileC .|. fileD .|. fileE .|. fileF) .&. (row2 .|. row3 .|. row4)
          safe = (yard .&. (matts .|. complement yatts)) `less` (mpawns .|. ypatts)
          behi = shadowDown mpawns
          spa = popCount $ (safe `unsafeShiftL` 32) .|. (behi .&. safe)
          !sv = fromIntegral $ spaceVals `unsafeAt` spa

{-# INLINE spaceBlack #-}
spaceBlack :: BBoard -> BBoard -> BBoard -> BBoard -> Int
spaceBlack !mpawns !matts !ypatts !yatts = sv
    where yard = (fileC .|. fileD .|. fileE .|. fileF) .&. (row7 .|. row6 .|. row5)
          safe = (yard .&. (matts .|. complement yatts)) `less` (mpawns .|. ypatts)
          behi = shadowUp mpawns
          spa = popCount $ (safe `unsafeShiftR` 32) .|. (behi .&. safe)
          !sv = fromIntegral $ spaceVals `unsafeAt` spa

-- Non linear space values:
spaceVals :: UArray Int Int32
spaceVals = listArray (0, 24) $ map f [1..25]
    where f x = round $ spf * (sqrt x - 1)
          spf = 270 :: Double

-------- Attacks to adverse squares ----------

adversDiff :: MyPos -> EvalWeights -> MidEnd -> MidEnd
adversDiff p !ew = mad (ewAdvAtts ew) ad .
                   mad (ewWeakSq  ew) ws .
                   mad (ewWeakSqA ew) wa
    where !ad = md - yd
          !md = popCount $ myAttacs p .&. yoH
          !yd = popCount $ yoAttacs p .&. myH
          !ws = popCount wsm - popCount wsy
          !wsm = myH `less` (myAttacs p .|. ah45)
          !wsy = yoH `less` (yoAttacs p .|. ah45)
          !wa  = wam - way
          !wam = popCount $ myAttacs p .&. wsy
          !way = popCount $ yoAttacs p .&. wsm
          (myH, yoH) | moving p == White = (ah14, ah58)
                     | otherwise         = (ah58, ah14)
          ah14 = 0xFFFFFFFF
          ah58 = 0xFFFFFFFF00000000
          ah45 = row4 .|. row5

-------- Isolated pawns --------

isolDiff :: MyPos -> EvalWeights -> MidEnd -> MidEnd
isolDiff p !ew = mad (ewIsolPawns  ew) nd .
                 mad (ewIsolPassed ew) pd
    where (!myr, !myp) = isol (pawns p .&. me p) (passed p)
          (!yor, !yop) = isol (pawns p .&. yo p) (passed p)
          !nd = myr - yor
          !pd = myp - yop

isol :: BBoard -> BBoard -> (Int, Int)
isol ps pp = (ris, pis)
    where !myp = ps .&. pp
          !myr = ps `less` myp
          !myf = bbLeft ps .|. bbRight ps
          !myu = myf `unsafeShiftL` 8
          !myd = myf `unsafeShiftR` 8
          !myc = myf .|. myu .|. myd
          !nomyc = complement myc
          !ris = popCount $ myr .&. nomyc
          !pis = popCount $ myp .&. nomyc

-------- Backward pawns --------

backDiff :: MyPos -> EvalWeights -> MidEnd -> MidEnd
backDiff p !ew mide
    | moving p == White
    = let wp = pawns p .&. me p
          bp = pawns p .&. yo p
          (bpw, bpow) = backPawns White wp bp (yoPAttacs p)
          (bpb, bpob) = backPawns Black bp wp (myPAttacs p)
          !bpd  = popCount bpw  - popCount bpb
          !bpod = popCount bpow - popCount bpob
      in mad (ewBackPawns ew) bpd $! mad (ewBackPOpen ew) bpod mide
    | otherwise
    = let bp = pawns p .&. me p
          wp = pawns p .&. yo p
          (bpw, bpow) = backPawns White wp bp (myPAttacs p)
          (bpb, bpob) = backPawns Black bp wp (yoPAttacs p)
          !bpd  = popCount bpb  - popCount bpw
          !bpod = popCount bpob - popCount bpow
      in mad (ewBackPawns ew) bpd  $! mad (ewBackPOpen ew) bpod mide

backPawns :: Color -> BBoard -> BBoard -> BBoard -> (BBoard, BBoard)
backPawns White !mp !op !opa = (bp, bpo)
    where fa = frontAttacksWhite mp
          stops = mp `unsafeShiftL` 8
          !bp  = stops .&. opa .&. complement fa;
          !bpo = bp `less` shadowDown op
backPawns Black !mp !op !opa = (bp, bpo)
    where fa = frontAttacksBlack mp
          stops = mp `unsafeShiftR` 8
          !bp = stops .&. opa .&. complement fa;
          !bpo = bp `less` shadowUp op

frontAttacksWhite :: BBoard -> BBoard
frontAttacksWhite !b = fa
    where fal = bbLeft b
          far = bbRight b
          !fa = shadowUp (fal .|. far)	-- shadowUp is exclusive the original!

frontAttacksBlack :: BBoard -> BBoard
frontAttacksBlack !b = fa
    where fal = bbLeft b
          far = bbRight b
          !fa = shadowDown (fal .|. far)	-- shadowUp is exclusive the original!

------ En prise ------
-- enpHanging and enpEnPrise optimised (only mean) with Clop by running 4222
-- games at 15+0.25 sec against pass3v, resulting in a Clop forecast of 62 +- 39 ELO
-- enpAttacked optimised (together with epMovingMid & epMovingEnd), only mean, with Clop
-- by 3712 games at 15+0.25 sec against pass3v, Clop forecast: 82 +- 40 ELO
-- enpHanging and enpEnPrise again optimised (only mean) with Clop by running 16300
-- games at 15+0.25 sec against pass3w, resulting in a Clop forecast of 63 +- 19 ELO

-- Here we should only take at least the opponent attacks! When we evaluate,
-- we are in one on this situations:
-- 1. we have no further capture and evaluate in a leaf
-- 2. we are evaluating for delta cut
-- In 1 we should take the opponent attacks and analyse them:
-- - if he has more than 2 attacks, than our sencond best attacked piece will be lost
-- (but not always, for example when we can check or can defent one with the other)
-- - if he has only one attack, we are somehow restricted to defend or move that piece
-- In 2 we have a more complicated analysis, which maybe is not worth to do
enPrise :: MyPos -> EvalWeights -> MidEnd -> MidEnd
enPrise p !ew = mad (ewEnpHanging  ew) ha .
                mad (ewEnpEnPrise  ew) ep .
                mad (ewEnpAttacked ew) at .
                mad (ewWepTotal    ew) wp .
                mad (ewWepAttacked ew) wa
    where !meP = me p .&. pawns   p	-- my pieces
          !meM = me p .&. (knights p .|. bishops p)
          !meR = me p .&. rooks   p
          !meQ = me p .&. queens  p
          !atP = meP  .&. yoAttacs p	-- my attacked pieces
          !atM = meM  .&. yoAttacs p
          !atR = meR  .&. yoAttacs p
          !atQ = meQ  .&. yoAttacs p
          !noma = complement $ myAttacs p
          !haP = atP .&. noma	-- attacked and not defended (hanging)
          !haM = atM .&. noma
          !haR = atR .&. noma
          !haQ = atQ .&. noma
          !epM = meM .&. yoPAttacs p	-- defended, but attacked by less valuable opponent pieces
          !epR = meR .&. yoA1
          !epQ = meQ .&. yoA2
          !yoA1 = yoPAttacs p .|. yoNAttacs p .|. yoBAttacs p
          !yoA2 = yoA1 .|. yoRAttacs p
          !ha = popCount haP + 3 * popCount haM + 5 * popCount haR + 9 * popCount haQ
          !ep =                3 * popCount epM + 5 * popCount epR + 9 * popCount epQ
          !at = popCount atP + 3 * popCount atM + 5 * popCount atR + 9 * popCount atQ
          -- Weak pawns: total & attacked
          !mwp = meP `less` myPAttacs p	-- my weak pawns
          !ywp = yo p .&. pawns p `less` yoPAttacs p	-- your weak pawns
          !mwa = mwp .&. yoAttacs p	-- my weak attacked pawns
          !ywa = ywp .&. myAttacs p	-- your weak attacked pawns
          !wp = popCount ywp - popCount mwp
          !wa = popCount ywa - popCount mwa

------ Bishops: bishop pair and bad bishops ------

-- This function is optimised
evalBishops :: MyPos -> EvalWeights -> MidEnd -> MidEnd
evalBishops p !ew = mad (ewBishopPawns ew) pa .
                    mad (ewBishopPair  ew) bp
    where !wbl = bishops p .&. me p .&. lightSquares
          !wbd = bishops p .&. me p .&. darkSquares
          !bbl = bishops p .&. yo p .&. lightSquares
          !bbd = bishops p .&. yo p .&. darkSquares
          !bpwl = popCount wbl
          !bpwd = popCount wbd
          !bpw = bpwl .&. bpwd	-- tricky here: exact 1 and 1 is ok
          !bpbl = popCount bbl
          !bpbd = popCount bbd
          !bpb = bpbl .&. bpbd	-- and here
          !bp  = bpw - bpb
          !mpal = bpwl * (popCount (pawns p .&. lightSquares) - pawnEven)
          !mpad = bpwd * (popCount (pawns p .&. darkSquares) - pawnEven)
          !ypal = bpbl * (popCount (pawns p .&. lightSquares) - pawnEven)
          !ypad = bpbd * (popCount (pawns p .&. darkSquares) - pawnEven)
          !pa = mpal + mpad - ypal - ypad
          pawnEven = 6

{--
------ Knight & Rook correction according to own pawns ------
data NRCorrection = NRCorrection

instance EvalItem NRCorrection where
    evalItem _ _ p _ = evalNRCorrection p
    evalItemNDL _  = [("nrCorrection", ((0, 0), (0, 8)))]

-- This function seems to be already optimised
evalNRCorrection :: MyPos -> [Int]
evalNRCorrection p = [md]
    where !wpc = popCount (pawns p .&. me p) - 5
          !bpc = popCount (pawns p .&. yo p) - 5
          !wnp = popCount (knights p .&. me p) * wpc * 6	-- 1/16 for each pawn over 5
          !bnp = popCount (knights p .&. yo p) * bpc * 6	-- 1/16 for each pawn over 5
          !wrp = - popCount (rooks p .&. me p) * wpc * 12	-- 1/8 for each pawn under 5
          !brp = - popCount (rooks p .&. yo p) * bpc * 12	-- 1/8 for each pawn under 5
          !md = wnp + wrp - bnp - brp
--}

------ Blocked pawns ------

pawnBl :: MyPos -> EvalWeights -> MidEnd -> MidEnd
pawnBl p !ew mide
    | moving p == White = let (wp, wo, wa) = pawnBloWhite mer mef yof
                              (bp, bo, ba) = pawnBloBlack yor yof mef
                          in mad (ewPawnBlockP ew) (wp-bp) $!
                             mad (ewPawnBlockO ew) (wo-bo) $!
                             mad (ewPawnBlockA ew) (wa-ba) mide
    | otherwise         = let (wp, wo, wa) = pawnBloWhite yor yof mef
                              (bp, bo, ba) = pawnBloBlack mer mef yof
                          in mad (ewPawnBlockP ew) (bp-wp) $!
                             mad (ewPawnBlockO ew) (bo-wo) $!
                             mad (ewPawnBlockA ew) (ba-wa) mide
    where !mep = pawns p .&. me p	-- my pawns
          !mes = mep .&. passed p	-- my passed pawns
          !mer = mep `less` mes		-- my rest pawns
          !yop = pawns p .&. yo p	-- your pawns
          !yos = yop .&. passed p	-- your passed pawns
          !yor = yop `less` yos		-- your rest pawns
          !mef = me p `less` mep	-- my figures
          !yof = yo p `less` yop	-- your figures

cntPaBlo :: BBoard -> BBoard -> BBoard -> BBoard -> (Int, Int, Int)
cntPaBlo !ps !op !ofi !afi = (f op, f ofi, f afi)
    where f = popCount . (ps .&.)

pawnBloWhite :: BBoard -> BBoard -> BBoard -> (Int, Int, Int)
pawnBloWhite !pa !op !tp = cntPaBlo p1 pa op tp
    where !p1 = pa `unsafeShiftL` 8

pawnBloBlack :: BBoard -> BBoard -> BBoard -> (Int, Int, Int)
pawnBloBlack !pa !op !tp = cntPaBlo p1 pa op tp
    where !p1 = pa `unsafeShiftR` 8

------ Passed pawns ------

-- Every passed pawn will be evaluated separately
passPawns :: Int -> EvalParams -> MyPos -> EvalWeights -> MidEnd -> MidEnd
passPawns !gph ep p !ew = mad (ewPassPawnLev ew) dpp
    where !mppbb = passed p .&. me p
          !yppbb = passed p .&. yo p
          !myc = moving p
          !yoc = other myc
          !mypp = sum $ map (perPassedPawn gph ep p myc) $ bbToSquares mppbb
          !yopp = sum $ map (perPassedPawn gph ep p yoc) $ bbToSquares yppbb
          !dpp  = mypp - yopp

-- The value of the passed pawn depends answers to this questions:
-- - is it defended/attacked? by which pieces?
-- - how many squares ahead are blocked by own/opponent pieces?
-- - how many squares ahead are controlled by own/opponent pieces?
-- - does it has a rook behind?
perPassedPawn :: Int -> EvalParams -> MyPos -> Color -> Square -> Int
perPassedPawn !gph ep p c sq
    | c /= moving p	-- attacked and not defended (but if we have more than one like that?)
        && toia .&. sqbb .&. complement moia /= 0 = epPassMin ep
    | otherwise = perPassedPawnOk gph ep p c sq sqbb moi toi moia toia
    where !sqbb = 1 `unsafeShiftL` sq
          (!moi, !toi, !moia, !toia)
               | moving p == c = (me p, yo p, myAttacs p, yoAttacs p)
               | otherwise     = (yo p, me p, yoAttacs p, myAttacs p)

perPassedPawnOk :: Int -> EvalParams -> MyPos -> Color -> Square -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Int
perPassedPawnOk !gph ep p c sq sqbb moi toi moia toia = val
    where !cm | c == White = 0	-- colour as mask: a branch here doubled the code below
              | otherwise  = complement 0
          !sup = shadowUp sqbb
          !sdn = shadowDown sqbb
          !way    = sup `xor` ((sup `xor` sdn) .&. cm)
          !behind = sdn `xor` ((sup `xor` sdn) .&. cm)
          !asq    = sq + 8 - (16 .&. fromIntegral cm)
          !mblo = popCount $ moi .&. way
          !yblo = popCount $ toi .&. way
          !rookBehind = behind .&. (rooks p .|. queens p)
          -- the rook behind selects as masks: branches here made GHC copy the arithmetic below
          !mrbm = notEmptyMask $ rookBehind .&. moi
          !trbm = notEmptyMask $ rookBehind .&. toi
          !mebehind = mrbm .&. complement trbm	-- all ones when only my rook (queen) is behind
          !yobehind = trbm .&. complement mrbm
          !bbmyctrl = way .&. (moia .|. mebehind)
          !bbyoctrl = (way `less` bbmyctrl) .&. (toia .|. yobehind)
          !myctrl = popCount bbmyctrl
          !yoctrl = popCount bbyoctrl
          !x = 8 - popCount way
          !pmax = (epPassA ep * x + epPassB ep) * x + epPassC ep
          !myking = kingSquare (kings p) moi
          !yoking = kingSquare (kings p) toi
          !mdis = sqDistNoBranch myking asq
          !ydis = sqDistNoBranch yoking asq
          !kingprx = (kdDist (mdis - ydis) * epPassKingProx ep * (256 - gph)) `unsafeShiftR` 8
          !val1 = (pmax * (128 - kingprx) * (128 - epPassBlockO ep * mblo)) `unsafeShiftR` 14
          !val2 = (val1 * (128 - epPassBlockA ep * yblo)) `unsafeShiftR` 7
          !val  = (val2 * (128 + epPassMyCtrl ep * myctrl) * (128 - epPassYoCtrl ep * yoctrl))
                    `unsafeShiftR` 14

-- Square distance (as squareDistance, for squares 0 to 64) without branches: the branches of
-- max and abs in the inlined squareDistance, with the colour and rook behind selects, made GHC
-- copy the passed pawn arithmetic 36 times
sqDistNoBranch :: Square -> Square -> Int
sqDistNoBranch !sq1 !sq2 = ar - (d .&. (d `unsafeShiftR` 63))
    where !ar = absNoBranch $ (sq1 `unsafeShiftR` 3) - (sq2 `unsafeShiftR` 3)
          !af = absNoBranch $ (sq1 .&. 7) - (sq2 .&. 7)
          !d  = ar - af

-- All ones for a not empty bitboard, else 0
notEmptyMask :: BBoard -> BBoard
notEmptyMask !b = fromIntegral (fromIntegral (b .|. negate b) `unsafeShiftR` 63 :: Int)

absNoBranch :: Int -> Int
absNoBranch !x = (x `xor` s) - s
    where !s = x `unsafeShiftR` 63

kdDistArr :: UArray Int Int  --  -7 -6 -5 -4 -3 -2 -1  0  1  2  3  4  5  6  7
kdDistArr = listArray (0, 14) $ [-4,-3,-3,-3,-2,-2,-1, 0, 1, 2, 2, 3, 3, 3, 4]

kdDist :: Int -> Int
kdDist = (kdDistArr `unsafeAt`) . (7+)

------ Advanced pawns, on 6th & 7th rows (not passed) ------

advPawns :: MyPos -> EvalWeights -> MidEnd -> MidEnd
advPawns p !ew = mad (ewAdvPawn6 ew) ap6 .
                 mad (ewAdvPawn5 ew) ap5
    where !apbb  = pawns p `less` passed p
          !mapbb = apbb .&. me p
          !yapbb = apbb .&. yo p
          (my5, my6, yo5, yo6)
              | moving p == White = (0x000000FF00000000, 0x0000FF0000000000, 0xFF000000, 0xFF0000)
              | otherwise         = (0xFF000000, 0xFF0000, 0x000000FF00000000, 0x0000FF0000000000)
          !map5 = popCount $ mapbb .&. my5
          !map6 = popCount $ mapbb .&. my6
          !yap5 = popCount $ yapbb .&. yo5
          !yap6 = popCount $ yapbb .&. yo6
          !ap5  = map5 - yap5
          !ap6  = map6 - yap6

-- King and pawn against king: the bitbase decides; a win scores the win bonus plus a term for the
-- relative rank of the pawn (progress), anything else is a draw
kpkEval :: SpecialEval
kpkEval p
    | kpkProbe pwhite smoves sk wk psq = Score (if smoves then sc else -sc)
    | otherwise                        = Score 0
    where !psq    = firstOne (pawns p)
          !smoves = pawns p .&. me p /= 0               -- the side with the pawn moves
          !pwhite = smoves == (moving p == White)
          !sk     = kingSquare (kings p) (if smoves then me p else yo p)
          !wk     = kingSquare (kings p) (if smoves then yo p else me p)
          !rrank  | pwhite    = psq `unsafeShiftR` 3
                  | otherwise = 7 - psq `unsafeShiftR` 3
          !sc     = kpkWinScore + 10 * rrank

kpkWinScore :: Int
kpkWinScore = 1000

-- More pawns of one side, all on the same rook file, against the lone king: a draw, when the front pawn alone draws
-- (bitbase) and the lone king is on the file of the pawns or next to it. From farther away a pawn behind the front one
-- can guard the square the king needs. Compared with the exact solution for all sets of pawns on the file: no won
-- position is called a draw; found are 52% of the draws (without the condition for the king all, but also 1% of the
-- won positions: the rest is left to the search)
rookPawnsDraw :: MyPos -> Bool
rookPawnsDraw p
    | pawns p .&. complement fileA == 0 = oneSide && kfile <= 1 && frontDraws
    | pawns p .&. complement fileH == 0 = oneSide && kfile >= 6 && frontDraws
    | otherwise                         = False
    where mine       = pawns p .&. yo p == 0              -- the side with the pawns moves
          oneSide    = mine || pawns p .&. me p == 0
          white      = mine == (moving p == White)        -- the color of the pawns
          strong     = kingSquare (kings p) (if mine then me p else yo p)
          weak       = kingSquare (kings p) (if mine then yo p else me p)
          kfile      = weak .&. 7
          front | white     = 63 - countLeadingZeros (pawns p)
                | otherwise = countTrailingZeros (pawns p)
          frontDraws = not $ kpkProbe white mine strong weak front

-- Bishops and rook pawns against the lone king, when no bishop controls the promotion corner: a draw if the
-- king gets to the corner. mywin: yours is the lone king (and the side with the pawns moves)
-- In the corner or next to it the king can never be driven out, whatever the number of pawns and bishops.
-- From farther away (one bishop) it is a race: against the strong king to the square diagonal to the corner
-- (b7 for a8), and the front pawn must not be too advanced (a pawn on the 2nd rank counts as on the 3rd).
-- Compared with the exact solution for all sets of pawns on the file: no won position is called a draw; found
-- are 52% of the draws with one pawn, 54% to 84% with more (the rest depends on the bishop's square or is a longer
-- way of the king: left to the search)
wrongBishop :: Bool -> SpecialEval
wrongBishop mywin p
    | pawns p .&. complement fileA == 0 = go 0
    | pawns p .&. complement fileH == 0 = go 7
    | otherwise                         = NotMatched
    where go !file
              | bishops p .&. cornerColor /= 0     = NotMatched
              | dking <= 1                         = Score 0
              | popCount (bishops p) == 1
                && dking + 1 - tempo <= dstrong
                && dking + max 3 rank <= 6 + tempo = Score 0
              | otherwise                          = NotMatched
              where !corner  = if white then 56 + file else file
                    cornerColor | testBit lightSquares corner = lightSquares
                                | otherwise                   = darkSquares
                    !dking   = squareDistance weak corner
                    !dstrong = squareDistance strong (corner `xor` 9)
          white  = mywin == (moving p == White)         -- the color of the side with the pawns
          tempo  = if mywin then 0 else 1 :: Int        -- the lone king moves
          weak   = kingSquare (kings p) (if mywin then yo p else me p)
          strong = kingSquare (kings p) (if mywin then me p else yo p)
          -- Relative rank of the front pawn, 2 to 7
          rank | white     = 8 - countLeadingZeros  (pawns p) `unsafeShiftR` 3
               | otherwise = 8 - countTrailingZeros (pawns p) `unsafeShiftR` 3

-- Pawn end games are treated specially
-- We consider escaped passed pawns in 2 situations:
-- pawn race: when both colors have at least one escaped pp
-- winning promotion: when only one side has it
-- Both are only valid in pawn endings
-- The pawn race is tricky when equal:
-- 1. What if the first promoting part gives check (or even mate)? Or what if after both promotions,
-- the first one can check and evntually capture the opposite queen? We just hope this situations are
-- 2. What about the rest of pawns? Here we make a trick: we shift the passed
-- pawns virtually one row back, which gives less points for the possibly remaining
-- passed pawns - now with queens)
pawnEndGame :: SpecialEval
pawnEndGame p
    | not (null mescds) && not (null yescds) = Score dpr
    | not (null mescds)                      = Score myrace
    |                      not (null yescds) = Score yorace
    | otherwise                              = NotMatched
    -- | -- here we will consider what is with 2 passed pawns which are far enough from each other
    -- and even with connected (or defended) passed pawns
    where !mfpbb = passed p .&. me p
          !yfpbb = passed p .&. yo p
          !myking = kingSquare (kings p) (me p)
          !yoking = kingSquare (kings p) (yo p)
          (escMe, escYo, maDiff)
              | moving p == White = (escMeWhite yoking, escYoBlack myking,   materWhite p)
              | otherwise         = (escMeBlack yoking, escYoWhite myking, - materWhite p)
          mpsqs  = map escMe $ bbToSquares mfpbb	-- my pp squares & distances to promotion
          mescds = map snd $ filter fst mpsqs		-- my escaped passed pawns
          ypsqs  = map escYo $ bbToSquares yfpbb	-- your pp squares & distances to promotion
          yescds = map snd $ filter fst ypsqs		-- your escaped passed pawns
          dpr | mim < miy     = myrace
              | mim > miy + 1 = yorace
              | otherwise     = withQueens     -- Here: this is more complex, e.g. if check while promoting
                                               -- or direct after promotion + queen capture?
          mim = minimum $ map snd mescds      -- who is promoting first? (the distance)
          miy = minimum $ map snd yescds
          myrace =  promoBonus - distMalus mim
          yorace = -promoBonus + distMalus miy
          promoBonus = 1000     -- i.e. almost a queen (here the unit is 1 cp)
          distMalus x = unsafeShiftL x 3        -- to bring at least 8 cp per move until promotion
          -- We try to estimate staticaly what will be after promotions of both queens
          -- This will be another specialized evaluation function...
          -- But now we consider only the material difference (which consists only of pawns)
          withQueens = maDiff

escMeWhite :: Square -> Square -> (Bool, (Square, Int))
escMeWhite !ksq !psq = (esc, (psq, dis))
    where !tsq = promoW psq
          !dis = squareDistance psq tsq
          !esc = dis < squareDistance ksq tsq

escYoWhite :: Square -> Square -> (Bool, (Square, Int))
escYoWhite !ksq !psq = (esc, (psq, dis))
    where !tsq = promoW psq
          !dis = squareDistance psq tsq
          !esc = dis < squareDistance ksq tsq - 1       -- because we move

escMeBlack :: Square -> Square -> (Bool, (Square, Int))
escMeBlack !ksq !psq = (esc, (psq, dis))
    where !tsq = promoB psq
          !dis = squareDistance psq tsq
          !esc = dis < squareDistance ksq tsq

escYoBlack :: Square -> Square -> (Bool, (Square, Int))
escYoBlack !ksq !psq = (esc, (psq, dis))
    where !tsq = promoB psq
          !dis = squareDistance psq tsq
          !esc = dis < squareDistance ksq tsq - 1       -- because we move

{--
simplePawnEndGame :: MyPos -> Int
simplePawnEndGame p = d
    where !d = mepv - yopv
          !mepv = simplePvMe $ me p .&. pawns p
          !yopv = simplePvYo $ yo p .&. pawns p
          (simplePvMe, simplePvYo) | moving p == White = (simplePvWhite, simplePvBlack)
                                   | otherwise         = (simplePvBlack, simplePvWhite)

-- Just a simple weighted count
simplePvWhite :: BBoard -> Int
simplePvWhite !bb = pv
    where !pv = 100 * pc
          !pc0 = popCount $ bb  .&. band
          !bb1 = bb  `unsafeShiftL` 16
          !pc1 = popCount $ bb1 .&. band
          !bb2 = bb1 `unsafeShiftL` 16
          !pc2 = popCount $ bb2 .&. band
          !pc  = (pc0 `unsafeShiftL` 2) + (pc1 `unsafeShiftL` 1) + pc2
          band = 0x00FFFF0000000000	-- row 6 and 7

simplePvBlack :: BBoard -> Int
simplePvBlack !bb = pv
    where !pv = 100 * pc
          !pc0 = popCount $ bb  .&. band
          !bb1 = bb  `unsafeShiftR` 16
          !pc1 = popCount $ bb1 .&. band
          !bb2 = bb1 `unsafeShiftR` 16
          !pc2 = popCount $ bb2 .&. band
          !pc  = (pc0 `unsafeShiftL` 2) + (pc1 `unsafeShiftL` 1) + pc2
          band = 0x0000000000FFFF00	-- row 2 and 3

halfPawnMax :: Int -> Int -> Int
halfPawnMax mx d
    | steps > mx = 100 * mx
    | otherwise  = 100 * steps
    where steps = (d + 1) `unsafeShiftR` 1
--}
--------------------------------------
