{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternGuards #-}
module Search.Core (
    alphaBeta,
    qsValue
) where
import Control.Monad
import Control.Monad.State hiding (gets, modify)
import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed
import Data.Bits
import Data.Int
#ifdef LMR_CENSUS
import qualified Data.IntMap.Strict as IM
#endif
import Data.List
import Data.Maybe (fromMaybe)
import Search.CStateMonad
import Search.AlbetaTypes
import Struct.Struct
import Struct.Context (mateScore, mateStep, mateAt)
import Eval.Core (lkBase)
import Moves.Core
import Moves.Internal.Base
import Moves.Internal.BaseTypes (Game)
import Struct.Status (MyState(..), EvalState(..), EvalParams(..))
import Moves.Notation
import Hash.CorrTab

-- This is a specialized monad transformer for state
absurd :: String -> Game ()
absurd s = logmes $ "Absurd: " ++ s	-- used for messages when assertions fail

collectFens :: Bool
#ifdef QS_COLLECT
collectFens = True
#else
collectFens = False
#endif

-- Parameter for aspiration
useAspirWin :: Bool
useAspirWin = False

-- Some fix search parameter
scoreGrain, minPvDepth :: Int
scoreGrain  = 4	-- score granularity
minPvDepth  = 2	-- from this depth we use pv search
useTTinPv :: Bool
useTTinPv   = False	-- retrieve from TT in PV?

-- Parameter for killer moves
maxKillers :: Int
maxKillers = 3

-- Parameters for late move reduction:
lmrInitLv, lmrInitLim, lmrLevMin, lmrLevTop, lmrLevDef, lmrLevMax :: Int
lmrInitLv  = 8
lmrInitLim = 8500
lmrLevMin  = 0
lmrLevTop  = 15	-- highest level of the table formula (its first step is 1 move wide)
lmrLevDef  = 15	-- default cap of the adaptive level (as before)
lmrLevMax  = 19	-- levels above lmrLevTop: k more plies for the moves level lmrLevTop reduces

-- The late move reduction is variable and regulated by the number of re-searches
-- Lower levels (towards 0) means less reductions, higher - more
-- The table grows with the move number by the factor g (hundredths, 120 = 1.2)
lmrTable :: Int -> UArray (Int, Int) Int
lmrTable g = array ((lmrLevMin, 0), (lmrLevMax, 255))
               [ ((l, i), red l i) | l <- [lmrLevMin..lmrLevMax], i <- [0..255]]
    where gf = fromIntegral g / 100
          red l i | l <= lmrLevTop = varImp gf (fromIntegral (1+lmrLevTop-l)) (fromIntegral i)
                  | otherwise      = let r = red lmrLevTop i in if r > 0 then r + l - lmrLevTop else 0

-- Here b == 1 is not good, too sharp
varImp :: Double -> Double -> Double -> Int
varImp gf lev w = round $ go 0 lev w
    where go :: Double -> Double -> Double -> Double
          go !lv !b !i | i <= b    = lv
                       | otherwise = go (lv+1) (b*gf) (i-b)

-- Re-search penalty of the adaptive LMR by depth: base^d, base in tenths (20 = 2^d as before), capped against overflow
lmrPenTable :: Int -> UArray Int Int
lmrPenTable p = listArray (0, 63) [ penOf d | d <- [0..63::Int] ]
    -- limited to 2^50 before the conversion to Int (overflow from about d = 40 for p = 30, 2^63 for d = 63)
    where penOf d | p == 20   = 2^(min 50 d)
                  | otherwise = floor (min (2^(50::Int)) ((fromIntegral p / 10 :: Double) ^ d))

-- A fixed LMR level from the parameter epLmrFix: off when < 0, else a valid level
lmrFixLevel :: Int -> Int
lmrFixLevel fx = if fx < 0 then -1 else min lmrLevMax fx

-- Parameters for futility pruning:
maxFutilDepth :: Int
maxFutilDepth = 6

-- Futility margins
-- The futility margins of the remaining depths 1 .. maxFutilDepth (index d - 1) come from the eval
-- parameters epFutil1 .. epFutil6 (so they can be changed by a config); the defaults are
-- futMinVal << (d - 1), as before
defaultFutMargins :: UArray Int Int
defaultFutMargins = listArray (0, maxFutilDepth - 1) [ futMinVal `unsafeShiftL` (d - 1) | d <- [1 .. maxFutilDepth] ]

futMarginsOf :: EvalParams -> UArray Int Int
futMarginsOf ep = listArray (0, maxFutilDepth - 1)
                      [epFutil1 ep, epFutil2 ep, epFutil3 ep, epFutil4 ep, epFutil5 ep, epFutil6 ep]

-- Parameters for futility pruning
futMinVal :: Int
futMinVal = 24

-- Mate distance pruning: no search where even the fastest mate possible from here cannot change the result
-- (off: the plain distances; on: 80% fewer nodes in won positions at depth 10, the same mates)
useMateDist :: Bool
useMateDist = False

-- Search switches for the cuts which compare the static score against margins: futility pruning,
-- null move, QS delta cut. They were off for the eval tuning (branch nopr), so that the search does
-- not depend on the scale of the evaluation; for play they are on. LMR does not look at the evaluation.
useFutility, useNullMove, useQsDelta :: Bool
useFutility = True
useNullMove = True
useQsDelta  = True

-- Parameters for null move pruning
nulMargin, nulSubmrg, nulTrig :: Int
nulMargin = 1		-- margin to search the null move (over beta) (in scoreGrain units!)
nulSubmrg = 2		-- improved margin (in scoreGrain units!)
nulTrig   = -15	-- static margin to beta, to trigger null move (in scoreGrain units!)
nulSubAct :: Bool
nulSubAct = True

-- Parameters for internal iterative deepening
minIIDPV, minIIDCut, minIIDCutNK, maxIIDDepth :: Int
minIIDPV    = 5
minIIDCutNK = 6
minIIDCut   = 8
maxIIDDepth = 2

iidNewDepth :: Int -> Int
iidNewDepth = subtract 1

-- Parameter for quiescenst search
qsDeltaMargin :: Int
qsDeltaMargin  = 100

type Search a = CState PVState Game a

data Pvsl = Pvsl {
        pvPath :: Path,		-- pv path
        pvNodes :: !Int64	-- number of nodes in the current search
    } deriving Show

newtype Killer = Killer [Move] deriving Show

-- Read only parameters of the search, so that we can change them programatically
data PVStRO
    = PVStRO {
          draft  :: !Int,	-- root search depth
          tuning :: !Bool,	-- in tuning we do not prune nor reduce (self play)
          abpol  :: !AbortPolicy,	-- search abort policy (time, nodes or none)
          rootb  :: !Bool,	-- several threads: no exact root entry in the TT before all root moves are searched
          cmfrom :: !Int,	-- inform the current root move from this time on (absolute ms, 0 = never)
          futmar :: !(UArray Int Int),	-- futility margins of the depths 1 .. maxFutilDepth (index d - 1)
          cmv    :: !Bool,	-- use counter moves
          chp    :: !Int,	-- continuation history: bits of the tables (0 = off)
          chw    :: !Int,	-- continuation history: weight in quarters
          rfutd  :: !Int,	-- reverse futility pruning: maximum depth (0 = off)
          lmrfx  :: !Int,	-- late move reduction: fixed level, < 0 = adaptive
          lmrpv  :: !Int,	-- late move reduction: so many plies less in PV nodes
          sngd   :: !Int,	-- singular extension: minimum remaining depth (0 = off)
          sngm   :: !Int,	-- singular extension: margin per remaining depth
          sngx   :: !Int,	-- singular extension: plies
          sngc   :: !Bool,	-- singular extension: not when in check
          sngb   :: !Bool,	-- singular extension: cut when a second move reaches beta
          corm   :: !Int,	-- correction history: mode (0 = off)
          corw   :: !Int,	-- correction history: weight in 1/64
          corl   :: !Int,	-- correction history: largest correction
          cort   :: !(Maybe CorrTab),	-- correction history: the tables
          lmrtb  :: !(UArray (Int, Int) Int),	-- late move reduction: reductions by level and move number
          lmrpn  :: !(UArray Int Int),	-- late move reduction: re-search penalty by depth (0 .. 63)
          lmrnd  :: !Int,	-- late move reduction: none up to this depth
          lmrmx  :: !Int,	-- late move reduction: highest level of the adaptive LMR
          lmrfl  :: !Int,	-- late move reduction: floor of the reduced depth in eighths of the depth (0 = off)
          rfutmr :: !(UArray Int Int),	-- reverse futility pruning: margins of the depths 1 .. rfutd (index d - 1)
          rfutt  :: !Int,	-- reverse futility pruning: extra margin with own pieces hanging (cp, 0 = off)
          pvsnt  :: !Bool	-- PV nodes: the moves after the first one are zero window also when it failed low
    } deriving Show

data PVState
    = PVState {
          ronly   :: PVStRO,	-- read only parameters
          stats   :: SStats,	-- search statistics
          absdp   :: !Int,	-- absolute depth (root = 0)
          maxdp   :: !Int,	-- maximum reached depth (>= absdp)
          abort   :: !Bool,	-- search aborted (time)
          lmrhi   :: !Int,	-- upper limit of nodes to raise the lmr level
          lmrlv   :: !Int,	-- LMR level
          lmrrs   :: !Int	-- counter for nodes/re-searches, to adapt the LMR level
      } deriving Show

-- This is a state which reflects the status of alpha beta in a node while going through the edges
data NodeState
    = NSt {
          crtnt  :: !NodeType,	-- parent node type (actually expected)
          nxtnt  :: !NodeType,	-- expected child node type
          movno  :: !Int,	-- current move number
          prnno  :: !Int,	-- number of pruned moves (zero window)
          spcno  :: !Int,	-- last move number of a special move
          albe   :: !Bool,	-- in alpha/beta search (for small depths)
          rbmch  :: !Int,	-- number of changes in root best move / score type otherwise
          killer :: !Killer,	-- the current killer moves
          prvmv  :: !Move,	-- the move before this node (Move 0: null move or none)
          prvmv2 :: !Move,	-- the move before that
          cursc  :: Path,	-- current alpha value (now plus path & depth)
          cpos   :: MyPos,	-- current position for this node
          pvsl   :: [Pvsl]	-- principal variation list (at root) with node statistics
      } deriving Show

deepNSt :: NodeState -> NodeState
deepNSt nst = nst { crtnt = nxtnt nst, nxtnt = deepNodeType (nxtnt nst) }

-- The node type is the expected node type of the new (child) node, which
-- is obtained by making one move from the current (parent) node
data NodeType = PVNode | CutNode | AllNode deriving (Eq, Show)

deepNodeType :: NodeType -> NodeType
deepNodeType PVNode  = PVNode
deepNodeType CutNode = AllNode
deepNodeType AllNode = CutNode

nextNodeType :: NodeType -> NodeType
nextNodeType PVNode = CutNode
nextNodeType t      = t

newtype Alt e = Alt { unalt :: [e] } deriving Show
newtype Seq e = Seq { unseq :: [e] } deriving Show

data Path
    = Path {
         pathScore :: !Int,
         pathDepth :: !Int,
         pathMoves :: Seq Move,
         pathMPos  :: Maybe MyPos
      } deriving Show

drawPath :: Path
drawPath = Path { pathScore = 0, pathDepth = maxSearchDepth, pathMoves = Seq [], pathMPos = Nothing }

-- The side to move is mated at this ply (absolute depth)
matedPath :: Int -> Path
matedPath ply = drawPath { pathScore = - mateAt ply }

alpha0, beta0 :: Int
alpha0 = - mateScore - 1
beta0  = mateScore + 1

-- In the search the mate scores (and bounds) count the plies from the root, in the TT from the node of the entry,
-- so that an entry is right at every ply. The shift is monotone and keeps bounds valid, also those which no mate
-- from this node can reach (a relative score over mateScore is just a trivial bound; the field has 16 bits)
{-# INLINE scoreToTT #-}
scoreToTT :: Int -> Int -> Int
scoreToTT ply s
    | not $ nearmate s = s
    | s > 0            = s + mateStep * ply
    | otherwise        = s - mateStep * ply

{-# INLINE scoreFromTT #-}
scoreFromTT :: Int -> Int -> Int
scoreFromTT ply s
    | not $ nearmate s = s
    | s > 0            = s - mateStep * ply
    | otherwise        = s + mateStep * ply

-- TT access of a node at the given ply: all reads and writes of the search go through these two
{-# INLINE ttReadAt #-}
ttReadAt :: Int -> Game (Int, Int, Int, Move, Int64)
ttReadAt !ply = do
    (hdeep, tp, hsc, e, nodes) <- ttRead
    let !sc = scoreFromTT ply hsc
    return (hdeep, tp, sc, e, nodes)

{-# INLINE ttStoreAt #-}
ttStoreAt :: Int -> Int -> Int -> Int -> Move -> Int64 -> Game ()
ttStoreAt !ply !d !tp !sc !e !nodes = ttStore d tp (scoreToTT ply sc) e nodes

-- Making a path from a plain score:
pathFromScore :: Int -> Path
pathFromScore s = Path { pathScore = s, pathDepth = 0, pathMoves = Seq [], pathMPos = Nothing }

pathFromScorePos :: Int -> Maybe MyPos -> Path
pathFromScorePos s mp = Path { pathScore = s, pathDepth = 0, pathMoves = Seq [], pathMPos = mp }

-- Add a move to a path:
addToPath :: Move -> Path -> Path
addToPath e p = p { pathDepth = pathDepth p + 1, pathMoves = Seq $ e : unseq (pathMoves p) }

pmating :: Path -> Bool
pmating = isMating . pathScore

pnextlev :: Path -> Path
pnextlev p = p { pathScore = - pathScore p }

noMove :: Alt Move -> Bool
noMove (Alt es) = null es

nullSeq :: Seq Move -> Bool
nullSeq (Seq es) = null es

emptySeq :: Seq Move
emptySeq = Seq []

-- The path of a TT cut: an upper limit entry (type 0) comes from a node where no move was better
-- than alpha, its move is just the first generated one (not searched there, and possibly illegal,
-- because the TT move is checked only for pseudo legality), so it must not be part of a path
ttPathMoves :: Int -> Move -> Seq Move
ttPathMoves 0 _ = emptySeq
ttPathMoves _ e = Seq [e]

-- The QS value (side to move) of the current position with the full window, outside of a search
-- (used to measure the search margins)
qsValue :: Game Int
qsValue = do
    (q, _) <- runCState (pvQSearch alpha0 beta0) pvsInit
    return $ qsScore q

pvsInit :: PVState
pvsInit = PVState { ronly = pvro00, stats = ssts0, absdp = 0, maxdp = 0, abort = False,
                    lmrhi = lmrInitLim, lmrlv = lmrInitLv, lmrrs = 0 }
nst0 :: NodeState
nst0 = NSt { crtnt = PVNode, nxtnt = PVNode, cursc = pathFromScore 0, rbmch = -1,
             movno = 1, prnno = 0, spcno = 1, killer = Killer [], prvmv = Move 0, prvmv2 = Move 0, albe = False, cpos = initPos, pvsl = [] }
             -- we start with spcno = 1 as we consider the first move as special
             -- to avoid in any way reducing the tt move

-- Remember a counter move at a cut
cutCounter :: NodeState -> Move -> Search ()
cutCounter nst e = do
    on <- gets (cmv . ronly)
    when on $ lift $ counterCut (prvmv nst) e
    bits <- gets (chp . ronly)
    when (bits /= 0) $ do
        adp <- gets absdp
        lift $ contCut bits adp (prvmv nst) (prvmv2 nst) e

resetNSt :: Path -> Killer -> NodeState -> NodeState
resetNSt !sc kill nst = nst { cursc = sc, movno = 1, prnno = 0, spcno = 1, killer = kill, rbmch = 0 }

pvro00 :: PVStRO
pvro00 = PVStRO { draft = 0, tuning = False, abpol = NoAbort, rootb = False, cmfrom = 0, futmar = defaultFutMargins,
                  cmv = False, chp = 0, chw = 4, lmrfx = -1, lmrpv = 0, sngd = 0, sngm = 0, sngx = 0, sngc = False, sngb = False,
                  corm = 0, corw = 0, corl = 0, cort = Nothing,
                  lmrtb = lmrTable 120, lmrpn = lmrPenTable 20, lmrnd = 1,
                  lmrmx = lmrLevDef, lmrfl = 0, rfutd = 0, rfutmr = rfutMarginsOf 0 0 0 [], rfutt = 0,
                  pvsnt = False }

alphaBeta :: ABControl -> Game (Int, [Move], [Move], Bool, Int, Int)
alphaBeta abc = do
    let !d = maxdepth abc
        rmvs = Alt $ rootmvs abc
        lpv  = Seq $ lastpv abc
        searchReduced a b = pvRootSearch a      b     d lpv rmvs True
        -- We have lastpath as a parameter here (can change after fail low or high)
        searchFull    lp  = pvRootSearch alpha0 beta0 d lp  rmvs False
    est <- gets evalst
    let pvro = PVStRO { draft = d, tuning = intuning abc,
                            abpol = abortPolicy abc, rootb = rootBound abc, cmfrom = currMoveMs abc, futmar = futMarginsOf (esEParams est),
                            cmv = epCMov (esEParams est) /= 0,
                            chp = epCHist (esEParams est), chw = epCHistW (esEParams est),
                            lmrfx = lmrFixLevel (epLmrFix (esEParams est)), lmrpv = epLmrPV (esEParams est),
                            sngd = epSngD (esEParams est), sngm = epSngM (esEParams est), sngx = epSngX (esEParams est),
                            sngc = epSngC (esEParams est) /= 0, sngb = epSngB (esEParams est) /= 0,
                            corm = maybe 0 (const $ epCorr $ esEParams est) (esCorrTab est),
                            corw = epCorrM (esEParams est), corl = epCorrL (esEParams est), cort = esCorrTab est,
                            lmrtb = lmrTable (epLmrGrw (esEParams est)),
                            lmrpn = lmrPenTable (epLmrPen (esEParams est)),
                            lmrnd = max 1 $ epLmrNoD (esEParams est),	-- 0 would reduce d1 = 0 to 1
                            lmrmx = max lmrLevMin $ min lmrLevMax $ epLmrMax (esEParams est),
                            lmrfl = max 0 $ min 7 $ epLmrFlr (esEParams est),
                            rfutd = epRFutD (esEParams est),
                            rfutmr = rfutMarginsOf (epRFutD ep) (epRFutA ep) (epRFutM ep)
                                         [epRFut1 ep, epRFut2 ep, epRFut3 ep, epRFut4 ep, epRFut5 ep, epRFut6 ep],
                            rfutt = epRFutT (esEParams est),
                            pvsnt = epPvsNt (esEParams est) /= 0 }
        ep = esEParams est
        lv0 | lmrfx pvro >= 0 = lmrfx pvro
            | otherwise       = max lmrLevMin $ min lmrLevMax $ epLmrIni (esEParams est)
        pvs0 = pvsInit { ronly = pvro, lmrlv = lv0, lmrhi = epLmrLim (esEParams est) }	-- :: PVState
    -- We will get a result and a final state:
    (r, s) <- if useAspirWin
                 then case lastscore abc of
                     Just sp -> do
                        let !alpha1 = sp - window abc
                            !beta1  = sp + window abc
                        -- informStr $ "+++ Aspi search with d = " ++ show d
                        --                ++ " alpha = " ++ show alpha1
                        --                ++ " beta = " ++ show beta1
                        -- aspirWin alpha1 beta1 d lpv rmvs aspTries
                        r1@((s1, es1, _, _), pvsf)
                            <- runCState (searchReduced alpha1 beta1) pvs0
                        if abort pvsf || (s1 > alpha1 && s1 < beta1 && not (nullSeq es1))
                            then return r1
                            else if nullSeq es1
                                then runCState (searchFull lpv) pvs0
                                else runCState (searchFull es1) pvs0
                     Nothing -> runCState (searchFull lpv) pvs0
                 else runCState (searchFull lpv) pvs0
    let timint   = abort s
        seldepth = maxdp s
    -- When aborted, return the last found good move
    -- We have to trust that abort is never done in draft 1!
    -- The path goes to the GUI: cut it before the first illegal move (just a safety net,
    -- the root move itself is always legal, and only that one is used in the next iteration)
    case r of (sc, Seq path, Alt rmvs', ch) -> if null path
                  then return (fromMaybe 0 $ lastscore abc, lastpv abc, [], timint, 0, 0)
                  else do
                      pos <- getPos
                      return (sc, legalPrefix pos path, rmvs', timint, ch, seldepth)

{--
aspirWin :: Int -> Int -> Int -> Seq Move -> Alt Move -> Int -> m (Int, Seq Move, Alt Move)
aspirWin _ _ d lpv rmvs 0 = liftM fst $ runCState (pvRootSearch alpha0 beta0 d lpv rmvs True) pvsInit
aspirWin a b d lpv rmvs t = do
    r@(s, p, ms) <- liftM fst $ runCState (pvRootSearch a b d lpv rmvs True) pvsInit
    if s <= a
       then aspirWin (a - incr) b d lpv rmvs (t-1)
       else if s >= b
            then aspirWin a (b + incr) d p ms (t-1)
            else if nullSeq p
                    then aspirWin (a - incr) (b + incr) d lpv rmvs (t-1)
                    else return r
    where incr = aspIncr!t
--}

-- Root PV Search
pvRootSearch :: Int -> Int -> Int -> Seq Move -> Alt Move -> Bool
             -> Search (Int, Seq Move, Alt Move, Int)
pvRootSearch a b d lastpath rmvs aspir = do
    pos <- lift getPos
    edges <- if null (unalt rmvs)	-- only when d==1, but we could have lastpath from the previous real move
                then genAndPick False nst0 { cpos = pos } Nothing a b d	-- no IID here as d==1
                else case lastpath of
                         Seq []    -> return rmvs	-- does this happen? - check to simplify!
                         Seq (e:_) -> return $ Alt $ e : delete e (unalt rmvs)
    let !nsti = nst0 { cursc = pathFromScore a, cpos = pos }
    nstf <- pvLoop (pvInnerRoot b d) nsti edges
    case pathMPos (cursc nstf) of
        Just opos -> lift $ do
            modify $ \s -> s { lorig = Just opos }
            logmes $ "Origin |" ++ posToFen pos ++ "|" ++ show d
                ++ "|" ++ show (staticScore opos) ++ "|" ++ posToFen opos
        Nothing
            | d == 1 -> lift $ logmes $ "NoEval |" ++ posToFen pos ++ "|" ++ show d
            | otherwise -> return ()
    abrt <- gets abort
    rbd <- gets (rootb . ronly)
    reportStats
    let (sc, pm) | d > 1             = (pathScore (cursc nstf), pathMoves (cursc nstf))
                 | ms:_ <- pvsl nstf = (pathScore $ pvPath ms,  pathMoves (pvPath ms))
                 | otherwise         = (a, emptySeq)
        p = unseq pm
    -- Root is pv node, cannot fail low, except when aspiration fails!
    if sc <= a	-- failed low or timeout when searching PV
         then do
           unless (abrt || aspir) $ lift $ informStr "Failed low at root??"
           return (a, emptySeq, edges, rbmch nstf)	-- just to permit aspiration to retry
         else do
            -- lift $ mapM_ (\m -> informStr $ "Root move: " ++ show m) (pvsl nstf)
            case p of		-- all root moves are searched: now the score is exact
                m:_ | rbd && not abrt && sc < b -> do
                    adp <- gets absdp
                    let nds = maybe 1 pvNodes $ find ((== sc) . pathScore . pvPath) $ pvsl nstf
                    lift $ ttStoreAt adp d 2 sc m nds
                _   -> return ()
            let allrmvs = if sc >= b then unalt edges else map pvslToMove (pvsl nstf)
                xrmvs | (best':_) <- p = Alt $ best' : delete best' allrmvs	-- best on top
                      | otherwise      = Alt allrmvs
            return (sc, Seq p, xrmvs, rbmch nstf)

pvslToMove :: Pvsl -> Move
pvslToMove (Pvsl { pvPath = Path { pathMoves = Seq (m:_)}}) = m
pvslToMove _ = undefined	-- just for Wall

legalResult :: DoResult -> Bool
legalResult Illegal = False
legalResult _       = True

-- This is the inner loop of the PV search of the root, executed at root once per possible move
-- See the parameter
-- Returns: ...flag if it was a beta cut and new status
pvInnerRoot :: Int 	-- current beta
            -> Int	-- current search depth
            -> NodeState 	-- node status
            -> Move	-- move to search
            -> Search (Bool, NodeState)
pvInnerRoot b d nst e = timeToAbort (True, nst) $ do
         -- do the move
         exd <- lift $ doMove e
         if legalResult exd
            then do
                old <- get
                let cmf = cmfrom (ronly old)
                when (cmf > 0) $ do
                    late <- lift $ isTimeout cmf
                    when late $ lift $ informCM e $ movno nst
                newNode d
                let adp = absdp old + 1
                    mdp = max (maxdp old) adp
                modify $ \s -> s { absdp = adp, maxdp = mdp }
                s <- case exd of
                         Exten exd' _ _ -> pvInnerRootExten b d exd' (deepNSt nst)
                         Final   -> return drawPath
                         Illegal -> error "Cannot be illegal here"
                -- undo the move if it was legal
                lift undoMove
                lift incrementRootMoveNumber
                modify $ \s' -> s' { absdp = absdp old }
                let s' = addToPath e s
                checkFailOrPVRoot (stats old) b d e s' nst
            else return (False, nst)

pvInnerRootExten :: Int -> Int -> Int -> NodeState -> Search Path
pvInnerRootExten b d !exd nst = do
    let !pvnode = crtnt nst == PVNode
        !d1   = d + exd - 1	-- this is the normal (unreduced) depth for the next search
        a     = pathScore $ cursc nst
    if pvnode || d <= minPvDepth	-- search of principal variation
       then do
           -- Set albe only when not in PV and not already set (to spare a copy)
           let nst' = if not (pvnode || albe nst) then nst { albe = True } else nst
           pnextlev <$> pvSearch nst' (-b) (-a) d1
       else do
           -- no futility pruning & no LMR for root moves!
           -- Here we expect to fail low
           s1 <- pnextlev <$> pvZeroW nst (-a) d1
           whenAbort s1 $
               if pathScore s1 <= a -- we failed low as expected
                  then return s1
                  else do
                      -- Here we didn't fail low and need re-search
                      -- As we don't reduce (beeing in a PV node), re-search is full window
                      lift $ logmes $ "Research: a = " ++ show a ++ ", s1 = " ++ show s1
                      let nst' = nst { crtnt = PVNode, nxtnt = PVNode }
                      pnextlev <$> pvSearch nst' (-b) (-a) d1

checkFailOrPVRoot :: SStats -> Int -> Int -> Move -> Path -> NodeState -> Search (Bool, NodeState)
checkFailOrPVRoot xstats b d e s nst = whenAbort (True, nst) $ do
    sst <- get
    let mn = movno nst
        a  = pathScore $ cursc nst
        !nodes0 = sNodes xstats + sRSuc xstats
        !nodes1 = sNodes (stats sst) + sRSuc (stats sst)
        !nodes' = nodes1 - nodes0
        pvg     = Pvsl s nodes'	-- the good
        -- de = max d $ pathDepth s
    -- Treat all depth the same
    -- This also means, we do not have a known score for every root move
    if pathScore s <= a
       then do	-- failed low
           let xpvslb = insertToPvs d pvg (pvsl nst)
               nnt | pvsnt (ronly sst) = nextNodeType (nxtnt nst)
                   | otherwise         = nxtnt nst
               nst1   = nst { movno = mn + 1, pvsl = xpvslb, killer = newKiller d s nst, nxtnt = nnt }
           return (False, nst1)
       else if pathScore s >= b
               then do
                 -- what when a root move fails high? We must be in aspiration
                 lift $ do
                     let typ = 1	-- beta cut (score is lower limit) with move e
                     ttStoreAt (absdp sst) d typ b e nodes'
                     betaCut (absdp sst) e
                 let xpvslg = insertToPvs d pvg (pvsl nst)	-- the good
                     csc = s { pathScore = b }
                     nst1 = nst { cursc = csc, pvsl = xpvslg, rbmch = rbmch nst + 1 }
                 return (True, nst1)
               else do	-- means: > a && < b
                 let sc = pathScore s
                     pa = unseq $ pathMoves s
                 informPV sc (draft $ ronly sst) pa
                 lift $ do
                     -- Best move so far: the score is exact only when no later root move is better. The root position is read
                     -- below the root now and then (over null moves, in the QS): one thread reads its own alpha,
                     -- right in effect, for another thread it would be a wrong exact score (pvRootSearch)
                     let typ = if rootb (ronly sst) then 1 else 2
                     ttStoreAt (absdp sst) d typ sc e nodes'
                     betaCut (absdp sst) e	-- not really cut, but good move
                 let xpvslg = insertToPvs d pvg (pvsl nst)	-- the good
                     nst1 = nst { cursc = s, nxtnt = nextNodeType (nxtnt nst),
                                  movno = mn + 1, pvsl = xpvslg, rbmch = rbmch nst + 1 }
                 return (False, nst1)

insertToPvs :: Int -> Pvsl -> [Pvsl] -> [Pvsl]
insertToPvs _ p [] = [p]
insertToPvs d p ps@(q:qs)
    | d <= dscore && betters       = p : ps
    | pmate && not qmate           = p : ps
    | not pmate && qmate           = q : insertToPvs d p qs
    | pmate && betters             = p : ps
    | bettern || equaln && betters = p : ps
    | otherwise                    = q : insertToPvs d p qs
    where betters = pathScore (pvPath p) >  pathScore (pvPath q)
          equaln  = pvNodes p == pvNodes q
          bettern = pvNodes p > pvNodes q
          pmate   = pmating $ pvPath p	-- only mates for us go first, a mated move stays behind
          qmate   = pmating $ pvPath q
          dscore  = 1

-- PV Search
pvSearch :: NodeState -> Int -> Int -> Int -> Search Path
pvSearch _ !a !b !d | d <= 0 = do
    qss <- pvQSearch a b
    return $! pathFromScorePos (qsScore qss) (qsMPos qss)	-- ok: fail hard in QS
pvSearch nst !a !b !d = do
    cut <- mateDistCut a b
    case cut of
        Just s  -> return $! pathFromScore s
        Nothing -> pvSearchGo nst a b d

pvSearchGo :: NodeState -> Int -> Int -> Int -> Search Path
pvSearchGo nst !a !b !d = do
    let pvnode = crtnt nst == PVNode
    -- Here we are always in PV if enough depth:
    when (not $ pvnode || albe nst) $ lift $ absurd $ "pvSearch: not pvnode, not albe, nst = " ++ show nst
    -- Check first for a TT entry of the position to search
    ply <- gets absdp
    (hdeep, tp, hsc, e, nodes') <- reTrieve >> lift (ttReadAt ply)
    -- Here we search for an exact score, either by alpha/beta search in the first few depths,
    -- or by PV search, in all the higher depths. Looking in the TT we can get 3 cases:
    -- tp == 2 => we got an exact score with the right depth: use it (return)
    -- tp == 1 => score >= hsc, so if hsc >= a then we improved,
    --    but we can't we use hsc in PV: the score is not exact!
    --    So we use it (return) only if better than beta; otherwise search for exact score
    -- tp == 0 => score <= hsc, so if hsc <= a then we fail low and
    --    can terminate the search
    if hdeep >= d && (useTTinPv || albe nst) && (
            tp == 2		-- exact score: always good
         || tp == 1 && hsc >= b	-- we will fail high
         || tp == 0 && hsc <= a	-- we will fail low
       )
       then do
           let !ttpath = Path { pathScore = trimax a b hsc, pathDepth = hdeep, pathMoves = ttPathMoves tp e, pathMPos = Nothing }
           -- we will treat the beta cut here too, if it happens
           when (tp == 1 || tp == 2 && hsc > a) $ do
               lift $ betaCut ply e
               cutCounter nst e
           reSucc nodes' >> return ttpath
       else do
           when (hdeep < 0) reFail
           -- TODO: when albe, we should do null move search
           pos <- lift getPos
           -- Use the found TT move as best move
           let mttmv = if hdeep > 0 then Just e else Nothing
               !nst'  = nst { cpos = pos }
           ck    <- corrOf pos (prvmv nst)
           edges <- genAndPick False nst' mttmv a b d
           case unalt edges of
              []   -> return $! failHardNoValidMove ply a b pos
              ev:_ -> do
                nodes0 <- gets (sNodes . stats)
                -- Here we could maybe raise alpha when we got tp == 1 from TT, but with hsc < b:
                -- if hsc > a then we know there must be something better than a, so we could search for it
                -- If we do so, we should put a' = hsc - scoreGrain, so that we get at least
                -- one variation. But the question is: is it possible that we don't find one?
                -- And if yes: what to do in that case?
                -- Futility pruning:
                fm <- gets (futmar . ronly)
                let !prune | useFutility = isPruneFutil fm True d a (staticScore pos + corVal ck)
                           | otherwise   = False
                    !nsti  = resetNSt (pathFromScore a) (Killer []) nst'
                -- Loop thru the moves
                !ext  <- singularExt maxBound nsti d hdeep tp hsc prune edges
                !nstf <- pvSLoopExt ext b d False prune nsti edges
                let s = cursc nstf
                whenAbort s $
                    if movno nstf == 1
                       then return $! failHardNoValidMove ply a b pos
                       else do
                           -- let de = max d $ pathDepth s
                           nodes1 <- gets (sNodes . stats)
                           lift $ do
                               let !deltan = nodes1 - nodes0
                                   mvs = pathMoves s
                                   mv  = case unseq mvs of
                                             []   -> ev
                                             pv:_ -> pv
                               ttStoreAt ply d (rbmch nstf) (pathScore s) mv deltan
                           corrLearn ck pos d a b s
                           return s

-- PV Zero Window
pvZeroW :: NodeState -> Int -> Int -> Search Path
pvZeroW !_ !b !d | d <= 0 = do
    qss <- pvQSearch bGrain b
    return $! pathFromScorePos (qsScore qss) (qsMPos qss)
    where !bGrain = b - scoreGrain
pvZeroW !nst !b !d = do
    cut <- mateDistCut (b - scoreGrain) b
    case cut of
        Just s  -> return $! pathFromScore s
        Nothing -> pvZeroWGo nst b d

pvZeroWGo :: NodeState -> Int -> Int -> Search Path
pvZeroWGo !nst !b !d = do
    -- Check if we have it in TT
    ply <- gets absdp
    (hdeep, tp, hsc, e, nodes') <- reTrieve >> lift (ttReadAt ply)
    if hdeep >= d && (tp == 2 || tp == 1 && hsc >= b || tp == 0 && hsc < b)
       then do
           let !ttpath = Path { pathScore = trimax bGrain b hsc, pathDepth = hdeep, pathMoves = ttPathMoves tp e, pathMPos = Nothing }
           -- we will treat the beta cut here too, if it happens
           when (tp == 1 || tp == 2 && hsc >= b) $ do
               lift $ betaCut ply e
               cutCounter nst e
           reSucc nodes' >> return ttpath
       else do
           when (hdeep < 0) reFail
           pos <- lift getPos
           ro <- gets ronly
           ck <- corrOf pos (prvmv nst)
           !nmhigh <- if useFutility && isRevFutil ro pos (corVal ck) b d
                         then return NullMoveHigh	-- fails high like after a null move
                         else nullMoveFailsHigh pos nst (corVal ck) b d
           whenAbort (pathFromScore b) $ do
               case nmhigh of
                 NullMoveHigh -> return $ pathFromScore b
                 _ -> do
                   -- Use the TT move as best move
                   let mttmv = if hdeep > 0 then Just e else Nothing
                       !nst' = nst { cpos = pos }
                   -- futility pruning: in check the flag stays lazy, as genMovesC generates all evasions
                   -- (no filter) and pvInnerLoop asks it only for a prunable evasion: without one the
                   -- static eval is not needed (72% of these nodes)
                   fm <- gets (futmar . ronly)
                   let prune | useFutility = isPruneFutil fm False d bGrain (staticScore pos + corVal ck)
                             | otherwise   = False
                       !flt = not (tacticalPos pos) && prune
                   edges <- genAndPick flt nst' mttmv bGrain b d
                   case unalt edges of
                      []   -> return $! failHardNoValidMove ply bGrain b pos
                      ev:_ -> do
                        !nodes0 <- gets (sNodes . stats)
                        -- Loop thru the moves
                        let kill1 = case nmhigh of
                                        NullMoveThreat s -> newTKiller pos d s
                                        _                -> Killer []
                            !nsti = resetNSt (pathFromScore bGrain) kill1 nst'
                        !ext  <- singularExt b nsti d hdeep tp hsc prune edges
                        !nstf <- if ext < 0
                                    then return nsti { cursc = pathFromScore b, movno = 2 }
                                    else pvSLoopExt ext b d True prune nsti edges
                        let s = cursc nstf
                        whenAbort s $ if ext < 0 then return s else
                            -- No legal move searched: none at all, or all pruned and none legal (stalemate)
                            if movno nstf == 1 || prnno nstf == movno nstf - 1 && not (hasLegalMove pos)
                               then return $! failHardNoValidMove ply bGrain b pos
                               else do
                                   -- let !de = max d $ pathDepth s
                                   !nodes1 <- gets (sNodes . stats)
                                   lift $ do
                                       let !deltan = nodes1 - nodes0
                                           mvs = pathMoves s
                                           mv = case unseq mvs of
                                                     [] -> ev
                                                     pv:_ -> pv
                                       ttStoreAt ply d (rbmch nstf) (pathScore s) mv deltan
                                   corrLearn ck pos d bGrain b s
                                   return s
    where !bGrain = b - scoreGrain

-- The score of a node at ply p is at least -mateAt p (mated here) and at most mateAt (p + 1) (mate by the next move)
{-# INLINE mateDistCut #-}
mateDistCut :: Int -> Int -> Search (Maybe Int)
mateDistCut !a !b
    | not $ useMateDist && (nearmate a || nearmate b) = return Nothing
    | otherwise = do
        ply <- gets absdp
        return $! if a >= mateAt (ply + 1) then Just a
                                           else if b <= - mateAt ply then Just b else Nothing

-- Correction history: the entries of the node and the correction of its static score (none in check)
data Corr = Corr { corKeys :: !CorrKeys, corVal :: !Int }

noCorr :: Corr
noCorr = Corr noCorrKeys 0

-- Reading and learning as single functions outside of the large search functions, without a worker that takes the unpacked
-- position (OPAQUE): +1.8% nodes/s on the match binary (SEARCH-TUNING S163)
{-# OPAQUE corrRead #-}
corrRead :: CorrTab -> PVStRO -> MyPos -> Move -> IO Corr
corrRead t ro pos pm = do
    let !k = corrKeys (corm ro) pos pm
    v <- readCorr t k
    return $! Corr k $ max (- corl ro) $ min (corl ro) $ (v * corw ro) `unsafeShiftR` 14

{-# INLINE corrOf #-}
corrOf :: MyPos -> Move -> Search Corr
corrOf pos pm = do
    ro <- gets ronly
    case cort ro of
        Just t | corm ro /= 0 && not (tacticalPos pos) -> do
            lift $ lift $ liftIO $ corrRead t ro pos pm
        _ -> return noCorr

-- A searched node with window (a, b) and score s: what it says about the static score. The search is fail hard: a bound
-- is an error only when it contradicts the static score. Nothing is learned in check, near mate, or when the best move
-- of a node over a is a capture (then the static score was not asked for a quiet position)
{-# INLINE corrLearn #-}
corrLearn :: Corr -> MyPos -> Int -> Int -> Int -> Path -> Search ()
corrLearn ck pos d a b path = do
    ro <- gets ronly
    case cort ro of
        Just t | corm ro /= 0 && not (tacticalPos pos) -> lift $ lift $ liftIO $ corrUpd t ck pos d a b path
        _   -> return ()

{-# OPAQUE corrUpd #-}
corrUpd :: CorrTab -> Corr -> MyPos -> Int -> Int -> Int -> Path -> IO ()
corrUpd t ck pos d a b path
    | nearmate a || nearmate b || nearmate s || not quiet = return ()
    | otherwise = updCorr t (corKeys ck) d err
    where s = pathScore path
          v = staticScore pos
          err | s >= b    = max 0 (b - v)
              | s <= a    = min 0 (a - v)
              | otherwise = s - v
          quiet = s <= a || case unseq (pathMoves path) of
                                m:_ -> not $ moveIsCapture pos m
                                _   -> True

data NullMoveResult = NoNullMove | NullMoveHigh | NullMoveLow | NullMoveThreat Path

-- At a mate bound b the null move answers from a reduced search ("not mated within d-R"), a known
-- inexactness; a guard cost about 5 Elo at 10+0.1 (SEARCH-TUNING S54, S55), then with mate scores without
-- distance. The null move does not count as a ply for the mate distance
nullMoveFailsHigh :: MyPos -> NodeState -> Int -> Int -> Int -> Search NullMoveResult
nullMoveFailsHigh pos nst corr b d
    | not useNullMove = return NoNullMove
    | d < 2 || tacticalPos pos || zugZwang pos		-- no null move at d < 2
      || crtnt nst == AllNode = return NoNullMove	-- no null move in all nodes
    | otherwise = do
        let v = staticScore pos + corr
        if v < b + nulTrig * scoreGrain
           then return NoNullMove
           else do
               when nulDebug $ incReBe 1
               lift doNullMove	-- do null move
               newNode d
               let nst' = (deepNSt nst) { prvmv = Move 0, prvmv2 = prvmv nst }
               val <- if v > b + bigDiff
                         then pnextlev <$> pvZeroW nst' (-nma) d2
                         else pnextlev <$> pvZeroW nst' (-nma) d1
               lift undoMove	-- undo null move
               if pathScore val >= nmb
                  then return NullMoveHigh
                  else do
                       when nulDebug $ do
                           incReMi
                           when (not $ nullSeq (pathMoves val)) $ lift $ do
                               when collectFens $ finNode "NMLO" 0
                               logmes $ "fail low path: " ++ show val
                       if nullSeq (pathMoves val)
                          then return $ NullMoveLow
                          else return $ NullMoveThreat val
    where dIx = max 0 $ min nmDMaxIx d
          d1  = nmDArr1 `unsafeAt` dIx
          d2  = nmDArr2 `unsafeAt` dIx
          nmb = if nulSubAct then b - (nulSubmrg * scoreGrain) else b
          nma = nmb - (nulMargin * scoreGrain)
          bigDiff = 500	-- if we are very far ahead

-- This is now more than reduction 3 for depth over 9 (extended to depth 25)
nmDMaxIx :: Int
nmDMaxIx = 25

nmDArr1, nmDArr2 :: UArray Int Int
------------------------------0  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16  17  18  19  20
nmDArr1 = listArray (0, nmDMaxIx) [ 0, 0, 0, 0, 0, 1, 2, 3, 4, 4, 5, 6, 7, 7, 8, 9, 9, 10, 11, 11, 12, 13, 13, 14, 15, 15 ]
nmDArr2 = listArray (0, nmDMaxIx) [ 0, 0, 0, 0, 0, 0, 1, 2, 3, 3, 4, 5, 6, 6, 7, 8, 8,  9, 10, 10, 11, 12, 12, 13, 14, 14 ]

isCut :: Int -> NodeState -> Bool
isCut b nst = pathScore (cursc nst) >= b

pvSLoop :: Int -> Int -> Bool -> Bool -> NodeState -> Alt Move -> Search NodeState
pvSLoop b d zw p = go
    where go !s (Alt []) = return s
          go !s (Alt (e:es)) = do
             !s' <- pvInnerLoop b d zw p s e
             if isCut b s' then return s'
                           else go s' $ Alt es

-- The same loop, but the first move is searched with an extension
pvSLoopExt :: Int -> Int -> Int -> Bool -> Bool -> NodeState -> Alt Move -> Search NodeState
pvSLoopExt !ext b d zw p !s (Alt (e:es))
    | ext > 0 = do
        !s' <- pvInnerLoop b (d + ext) zw p s e
        if isCut b s' then return s' else pvSLoop b d zw p s' $ Alt es
pvSLoopExt _ b d zw p s es = pvSLoop b d zw p s es

-- Singular extension: the hash move (first of the moves) failed high or is exact at nearly the same depth, and all
-- other moves fail low against a bound below its score, searched with zero window and half the depth. They are searched
-- in this node, without its own hash entry. Not when futility prunes here (the quiet moves can be missing), not near mate,
-- and only up to twice the depth of the draft. Returns the plies to extend the hash move,
-- or -1 (epSngB): another move reaches beta too, the node can fail high (b: beta of a zero window node, else maxBound)
singularExt :: Int -> NodeState -> Int -> Int -> Int -> Int -> Bool -> Alt Move -> Search Int
singularExt !b !nst !d !hdeep !tp !hsc prune (Alt es) = do
    ro  <- gets ronly
    adp <- gets absdp
    if sngd ro <= 0 || d < sngd ro || tp == 0 || hdeep < max 1 (d - 3) || nearmate hsc || adp >= 2 * draft ro
         || sngc ro && tacticalPos (cpos nst) || prune
       then return 0
       else do
           let !sb  = (hsc - sngm ro * d) .&. complement (scoreGrain - 1)
               !nt  = if crtnt nst == PVNode then CutNode else crtnt nst
               !nsv = (resetNSt (pathFromScore (sb - scoreGrain)) (Killer []) nst)
                          { crtnt = nt, nxtnt = deepNodeType nt }
           !nsf <- pvSLoop sb ((d - 1) `unsafeShiftR` 1) True False nsv $ Alt $ drop 1 es
           whenAbort 0 $ return $! if not (isCut sb nsf) then sngx ro else if sngb ro && sb >= b then -1 else 0

-- This is the unified inner loop of the PV & ZW search, executed at every level (except root)
-- once per possible move
-- See the parameter
-- Returns: flag if it was a beta cut and new status
pvInnerLoop :: Int 	-- current beta
            -> Int	-- current search depth
            -> Bool	-- zero window search?
            -> Bool	-- prune?
            -> NodeState 	-- node status
            -> Move	-- move to search
            -> Search NodeState
pvInnerLoop b d zw prune nst e = timeToAbort nst $
    if (zw || movno nst > 1) && pruneMove
       then return $! nst { movno = movno nst + 1, prnno = prnno nst + 1 }
       else do
           !exd <- lift $ doMove e	-- do the move
           if legalResult exd
              then do
                  newNode d
                  old <- get
                  let adp = absdp old + 1
                      mdp = max (maxdp old) adp
                  modify $ \s -> s { absdp = adp, maxdp = mdp }
                  (s, nst1) <- case exd of
                      Exten exd' cap nolmr -> do
                          -- Resetting means we reduce less (only with distance to last capture)
                          let nst1 | cap       = resetSpc nst
                                   | otherwise = nst
                          s <- extenFunc b d (cap || nolmr) exd' (deepNSt nst1) { prvmv = e, prvmv2 = prvmv nst1 }
                          return (s, nst1)
                      Final   -> return (drawPath, nst)
                      Illegal -> error "Cannot be illegal here"
                  lift undoMove	-- undo the move
                  modify $ \s' -> s' { absdp = absdp old }
                  let s' = addToPath e s
                  checkFunc b d e s' nst1
              else return nst
    where -- in check prune can be lazy (see pvZeroW): ask it last
          pruneMove | tacticalPos (cpos nst) = canPruneMove (cpos nst) e && prune
                    | otherwise              = prune && canPruneMove (cpos nst) e
          extenFunc | zw        = pvInnerLoopExtenZ
                    | otherwise = pvInnerLoopExten
          checkFunc | zw        = checkFailOrPVLoopZ
                    | otherwise = checkFailOrPVLoop

resetSpc :: NodeState -> NodeState
resetSpc nst = nst { spcno = movno nst }

pvInnerLoopExten :: Int -> Int -> Bool -> Int -> NodeState -> Search Path
pvInnerLoopExten b d spec !exd nst = do
    let !pvnode = crtnt nst == PVNode
        !d1   = d + exd - 1	-- this is the normal (unreduced) depth for next search
        a     = pathScore $ cursc nst
    if pvnode || d <= minPvDepth
       then do
           -- Set albe only when not in PV and not already set (to spare a copy)
           let nst' = if not (pvnode || albe nst) then nst { albe = True } else nst
           pnextlev <$> pvSearch nst' (-b) (-a) d1
       else do
           -- Here we must be in a Cut node (will fail low)
           -- and we should have: crtnt = CutNode, nxtnt = AllNode
           old <- get
           let d' = min d1 $ reduceLmr (ronly old) spec d1 (lmrlv old) (movno nst - spcno nst) + lmrpv (ronly old)
           !s1 <- zeroWithLMR d' d1 (-a) (a+scoreGrain) nst
           whenAbort s1 $
               if pathScore s1 <= a
                  then return s1	-- failed low (as expected) or aborted
                  else do
                      -- we didn't fail low and need re-search: full window
                      let !nst1 = nst { crtnt = PVNode, nxtnt = PVNode }
                      pnextlev <$> pvSearch nst1 (-b) (-a) d1

-- For zero window
pvInnerLoopExtenZ :: Int -> Int -> Bool -> Int -> NodeState -> Search Path
pvInnerLoopExtenZ b d spec !exd nst = do
    old  <- get
    -- late move reduction
    let !d1 = d + exd - 1	-- this is the normal (unreduced) depth for next search
        d' = reduceLmr (ronly old) spec d1 (lmrlv old) (movno nst - spcno nst)
        !onemB = scoreGrain - b
    zeroWithLMR d' d1 onemB b nst

zeroWithLMR :: Int -> Int -> Int -> Int -> NodeState -> Search Path
zeroWithLMR !d' !d1 !onemB !b nst = do
    lv0 <- censusLevel
    if d' == d1
       then do
           moreLMR True 1	-- more LMR
           !sz <- pnextlev <$> pvZeroW nst onemB d'
           whenAbort sz $ do
               census lv0 d' d1 nst 0
               return sz
       else do
           incRedu
           nds0 <- gets $ sNodes . stats
           !sr <- pnextlev <$> pvZeroW nst onemB d'
           nds1 <- gets $ sNodes . stats
           let nodre = nds1 - nds0
           whenAbort sr $
               if pathScore sr < b
                  then do
                    moreLMR True 1	-- more LMR
                    census lv0 d' d1 nst 1
                    return sr		-- failed low (as expected)
                  else do
                    -- was reduced and didn't fail low: re-search with full depth
                    incReSe nodre	-- so many nodes we wasted by reducing this time
                    moreLMR False d'	-- less LMR
                    -- Now we expect to fail high, i.e. exchange the crt/nxt node type
                    let nst1 = nst { crtnt = nxtnt nst, nxtnt = crtnt nst }
                    !sf <- pnextlev <$> pvZeroW nst1 onemB d1
                    whenAbort sf $ do
                        when (pathScore sf >= b) $ moreLMR False d1
                        census lv0 d' d1 nst (if pathScore sf >= b then 3 else 2)
                        return sf

-- LMR census (build flag lmrcensus, SelfPlay only; the search is unchanged): counts of the zero window searches
-- of zeroWithLMR which were not aborted, by the level at the start, the remaining depth d1, the reduced depth d'
-- and w = moves since the last capture. Key = kind * 10000 + level * 100 + a * 10 + b, level 0 for levels below 8:
-- kind 1 (a = d1 class, b = d' class): reduced searches; kind 2, 3, 4 (a = d1 class, b = w class): reduced searches,
-- of them failed high (re-search), of them confirmed by the re-search; kind 5 (a = d1 class, b = 0): searches not
-- reduced; kind 6 (a = d1 class, b = 0): sum of the reductions d1 - d'.
-- Classes: d1 2-3 (and less), 4-6, 7-10, 11+ (0..3); d' 1, 2, 3-6, 7+ (0..3); w 2 (and less), 3-5, 6-10, 11+ (0..3)
censusLevel :: Search Int
#ifdef LMR_CENSUS
censusLevel = gets lmrlv
#else
censusLevel = return 0
#endif

census :: Int -> Int -> Int -> NodeState -> Int -> Search ()
#ifdef LMR_CENSUS
census lv d' d1 nst outc = modStat $ \s -> s { sLmrC = foldl' add (sLmrC s) ks }
    where add m (k, n) = IM.insertWith (+) k n m
          !lb = if lv < 8 then 0 else lv
          !w  = movno nst - spcno nst
          !c1 | d1 <= 3   = 0
              | d1 <= 6   = 1
              | d1 <= 10  = 2
              | otherwise = 3
          !cr | d' <= 1   = 0
              | d' == 2   = 1
              | d' <= 6   = 2
              | otherwise = 3
          !cw | w <= 2    = 0
              | w <= 5    = 1
              | w <= 10   = 2
              | otherwise = 3
          key kd a b = kd * 10000 + lb * 100 + a * 10 + b
          ks | outc == 0 = [(key 5 c1 0, 1)]
             | otherwise = [(key 1 c1 cr, 1), (key 2 c1 cw, 1), (key 6 c1 0, fromIntegral (d1 - d'))]
                           ++ [ (key 3 c1 cw, 1) | outc >= 2 ] ++ [ (key 4 c1 cw, 1) | outc == 3 ]
#else
census _ _ _ _ _ = return ()
#endif

checkFailOrPVLoop :: Int -> Int -> Move -> Path -> NodeState -> Search NodeState
checkFailOrPVLoop b d e s nst = whenAbort nst $ do
    sst <- get
    let mn = movno nst
    if pathScore s <= pathScore (cursc nst)
       then if pvsnt (ronly sst)
               then return $! nst { movno = mn+1, killer = newKiller d s nst, nxtnt = nextNodeType (nxtnt nst) }
               else return $! nst { movno = mn+1, killer = newKiller d s nst }
       else if pathScore s >= b
               then do
                 lift $ betaCut (absdp sst) e -- anounce a beta move (for example, update history)
                 cutCounter nst e
                 incBeta mn
                 let fhsc = s { pathScore = b }
                 return $! nst { cursc = fhsc, movno = mn+1, rbmch = 1 }
               else do	-- means: > a && < b
                   lift $ do
                       betaCut (absdp sst) e -- not really a cut, but good move here
                       -- let de = max d $ pathDepth s
                       ttStoreAt (absdp sst) d 1 (pathScore s) e 0	-- best move so far (score is lower limit)
                   let nnt  = nextNodeType (nxtnt nst)
                   return $! nst { cursc = s, nxtnt = nnt, movno = mn+1, rbmch = 2 }

-- For zero window
checkFailOrPVLoopZ :: Int -> Int -> Move -> Path -> NodeState -> Search NodeState
checkFailOrPVLoopZ b d e s nst = whenAbort nst $ do
    sst <- get
    let mn = movno nst
    if pathScore s < b	-- failed low
       then return $! nst { movno = mn+1, killer = newKiller d s nst }
       else do	-- here is s >= b: failed high
           lift $ betaCut (absdp sst) e -- anounce a beta move (for example, update history)
           cutCounter nst e
           incBeta mn
           let fhsc = s { pathScore = b }
           return $! nst { cursc = fhsc, movno = mn+1, rbmch = 1 }

newKiller :: Int -> Path -> NodeState -> Killer
newKiller d s nst
    | d >= 2, (mm:km:_) <- unseq $ pathMoves s,
      isKillCand (cpos nst) mm km = pushKiller km (killer nst)
    | otherwise                   = killer nst

-- Same as newKiller, but the path begins with the killer move
-- as it is coming from null move search
-- It is called before a NSt reset, so no need to consider
-- previous killer moves
newTKiller :: MyPos -> Int -> Path -> Killer
newTKiller pos d s
    | d >= 2, (km:_) <- unseq $ pathMoves s,
      isTKillCand pos km = Killer [km]
    | otherwise          = Killer []

-- We generate the moves, which come already sorted from genMoves
-- But we pick the best move (TT or IID) and the killers first
genAndPick :: Bool -> NodeState -> Maybe Move -> Int -> Int -> Int -> Search (Alt Move)
genAndPick !flt !nst mttmv !a !b !d = do
    path <- case mttmv of
                Just mv -> return [mv]
                Nothing -> bestMoveFromIID nst a b d	-- it will do nothing for AllNode
    on <- gets (cmv . ronly)
    bits <- gets (chp . ronly)
    wgt <- gets (chw . ronly)
    let cont t bt pm@(Move w) | bits .&. bt /= 0 && w /= 0 = contOffset t pm
                               | otherwise                   = -1
        !o1 = cont 0 (1 :: Int) (prvmv nst)
        !o2 = cont 1 2 (prvmv2 nst)
    lift $ do
        cm <- if on then counterOf (prvmv nst) else return (Move 0)
        let kl0 = filter (isMoveLegal (cpos nst)) $ killerToList (killer nst)
            kl | cm /= Move 0 && cm `notElem` kl0 && cm `notElem` path
                 && isMoveLegal (cpos nst) cm && not (moveIsCapture (cpos nst) cm) = kl0 ++ [cm]
               | otherwise = kl0
        esp <- genMovesC flt wgt o1 o2 d
        let es = bestFirst path kl esp
        return $ Alt es

-- Late Move Reduction
-- With a variable lmrlev the reduction should stay in a region
-- where the number of researches has an acceptable level
{-# INLINE reduceLmr #-}
reduceLmr :: PVStRO -> Bool -> Int -> Int -> Int -> Int
reduceLmr ro spec d lmrlev w
    | spec || d <= lmrnd ro = d
    | otherwise             = max dmin $ d - lmrtb ro ! (lmrlev, w)
    where dmin = max 1 $ (d * lmrfl ro) `unsafeShiftR` 3

-- Adjust the LMR related parameters in the state
moreLMR :: Bool -> Int -> Search ()
moreLMR more !d = do
    s <- get
    let !i  | more      = 1
            | otherwise = - (lmrpn (ronly s) ! min 63 d)
        !i1 = lmrrs s + i
    if lmrfx (ronly s) >= 0 then return () else
     if i1 < 0
       then if lmrlv s <= lmrLevMin
               then change s s { lmrhi = findir (lmrhi s), lmrrs = 0 }
               else change s s { lmrlv = lmrlv s - 1, lmrrs = 0 }
       else if i1 > lmrhi s
               then if lmrlv s >= lmrmx (ronly s)
                       then change s s { lmrhi = fdir (lmrhi s), lmrrs = 0 }
                       else change s s { lmrlv = lmrlv s + 1, lmrrs = 0 }
               else put s { lmrrs = i1 }
    where change :: PVState -> PVState -> Search ()
          change s0 s1 = do
              put s1
              -- trace of the adaptive level (log level info; rare: one step up needs lmrhi nodes)
              lift $ logmes $ "LMR change: draft " ++ show (draft $ ronly s0)
                  ++ " nodes " ++ show (sNodes $ stats s0) ++ " ply " ++ show (absdp s0)
                  ++ " pen " ++ (if more then "0" else show d)
                  ++ " lv " ++ show (lmrlv s0) ++ " " ++ show (lmrlv s1)
                  ++ " hi " ++ show (lmrhi s0) ++ " " ++ show (lmrhi s1)
          fdir x = x `unsafeShiftL` 2
          findir x = max 1 $ x `unsafeShiftR` 1

-- This is a kind of monadic fold optimized for (beta) cut
pvLoop :: Monad m => (s -> e -> m (Bool, s)) -> s -> Alt e -> m s
pvLoop _ s (Alt [])     = return s
pvLoop f s (Alt (e:es)) = do
    (cut, s') <- f s e
    if cut then return s'
           else pvLoop f s' $ Alt es

-- Futility pruning:
isPruneFutil :: UArray Int Int -> Bool -> Int -> Int -> Int -> Bool
isPruneFutil fm pv d a v
    | nearmate a               = False
    | d <  1                   = False
    | d >  maxFutilDepth       = False
    | d >= maxFutilDepth && pv = False	-- for PV nodes: less prune
    | otherwise                = v + fm `unsafeAt` (d - 1) <= a

-- Reverse futility pruning (beta side): in a zero window node of remaining depth d <= rfutd the node fails
-- high without search when the static score is over beta by the margin of the depth (rfutmr), plus rfutt when
-- own pieces hang (the static score does not see the threat); not in check, not near mate and not with only
-- king and pawns (zugzwang, as for the null move)
isRevFutil :: PVStRO -> MyPos -> Int -> Int -> Int -> Bool
isRevFutil ro pos corr b d
    | d > rfutd ro || nearmate b || tacticalPos pos || zugZwang pos = False
    | otherwise = v >= b && (rfutt ro == 0 || v - rfutt ro >= b || ownHanging pos == 0)
    where v = staticScore pos + corr - rfutmr ro `unsafeAt` (d - 1)

-- Reverse futility margins of the depths 1 .. max 6 maxd (index d - 1): the table value of the depth when > 0,
-- else the linear form a + m * d (depths over the table always linear)
rfutMarginsOf :: Int -> Int -> Int -> [Int] -> UArray Int Int
rfutMarginsOf maxd a m tab = listArray (0, n - 1) [ marg d | d <- [1 .. n] ]
    where n = max 6 maxd
          marg d | t > 0     = t
                 | otherwise = a + m * d
              where t = if d <= length tab then tab !! (d - 1) else 0

-- Own pieces (no king) attacked by a cheaper enemy piece (as in the quiet sort by threats) or attacked and
-- not defended
ownHanging :: MyPos -> BBoard
ownHanging p = me p .&. (cheaper .|. yoAttacs p .&. complement (myAttacs p .|. kings p))
    where cheaper  = (knights p .|. bishops p) .&. thrMinor .|. rooks p .&. thrRook .|. queens p .&. thrQueen
          thrMinor = yoPAttacs p
          thrRook  = thrMinor .|. yoNAttacs p .|. yoBAttacs p
          thrQueen = thrRook  .|. yoRAttacs p

failHardNoValidMove :: Int -> Int -> Int -> MyPos -> Path
failHardNoValidMove !ply !a !b pos = trimaxPath a b $! if tacticalPos pos then matedPath ply else drawPath

trimaxPath :: Int -> Int -> Path -> Path
trimaxPath !a !b x = x { pathScore = trimax a b (pathScore x) }

trimax :: Int -> Int -> Int -> Int
trimax !a !b !x
    | x <= a    = a
    | x >= b    = b
    | otherwise = x

#ifdef QS_COLLECT
type QSScore = (Int, Maybe MyPos)

toQSScore :: Int -> QSScore
toQSScore v = (v, Nothing)

qsScorePos :: Int -> MyPos -> QSScore
qsScorePos s pos = (s, Just pos)

qsScore :: QSScore -> Int
qsScore = fst

qsMPos :: QSScore -> Maybe MyPos
qsMPos = snd

negateQSScore :: QSScore -> QSScore
negateQSScore (s, mp) = (-s, mp)
#else
type QSScore = Int

toQSScore :: Int -> QSScore
toQSScore = id

qsScorePos :: Int -> MyPos -> QSScore
qsScorePos s _ = s

qsScore :: QSScore -> Int
qsScore = id

qsMPos :: QSScore -> Maybe MyPos
qsMPos _ = Nothing

negateQSScore :: QSScore -> QSScore
negateQSScore = negate
#endif

maxQSScore :: QSScore -> QSScore -> QSScore
maxQSScore qsa qsx
    | qsScore qsx <= qsScore qsa = qsa
    | otherwise                  = qsx

minQSScore :: QSScore -> QSScore -> QSScore
minQSScore qsb qsx
    | qsScore qsx >= qsScore qsb = qsb
    | otherwise                  = qsx

-- Quiescent Search
-- The absolute depth of the state stays the one of the first QS node; the QS counts its own plies from there
-- (ply, only for the mate scores)
pvQSearch :: Int -> Int -> Search QSScore
pvQSearch !a !b = do
    ply <- gets absdp
    qSearch ply (toQSScore a) (toQSScore b) True

{-# INLINABLE qSearch #-}
qSearch :: Int -> QSScore -> QSScore -> Bool -> Search QSScore
qSearch !ply !qsa !qsb front = do
    (hdeep, tp, hsc, _, _) <- reTrieve >> lift (ttReadAt ply)
    if hdeep >= 0
       then qSearchFound    ply qsa qsb tp hsc front
       else qSearchNotFound ply qsa qsb        front

-- When we found a TT entry, we sometimes may terminate the QS immediately,
-- and sometimes we may at least improve the search limits
qSearchFound :: Int -> QSScore -> QSScore -> Int -> Int -> Bool -> Search QSScore
qSearchFound !ply !qsa !qsb !tp !hsc front = do
    reSucc 1
    -- tp == 2 => we have an exact score
    -- tp == 1 => score >= hsc, so if hsc >  a then we at least improved
    -- tp == 0 => score <= hsc, so if hsc <= a then we fail low
    if tp == 2	-- exact score: always good, terminate
       then return $ toQSScore $ max (qsScore qsa) $ min (qsScore qsb) hsc
       else if tp == 1 && hsc >= qsScore qsb
               then return qsb	-- fail high
               else if tp == 0 && hsc <= qsScore qsa
                       then return qsa	-- fail low
                       else do
                           -- Here we have one and only one of:
                           -- tp == 1 && hsc < b
                           -- tp == 0 && hsc > a
                           -- We can possibly improve one of the limit
                           -- This cannot happen in zero window search!
                           if qsScore qsa + scoreGrain == qsScore qsb
                              then qSearchLims ply qsa qsb front
                              else if tp == 1
                                      then qSearchLims ply (maxQSScore qsa (toQSScore hsc)) qsb front
                                      else qSearchLims ply qsa (minQSScore qsb (toQSScore hsc)) front

qSearchNotFound :: Int -> QSScore -> QSScore -> Bool -> Search QSScore
qSearchNotFound !ply !qsa !qsb front = reFail >> qSearchLims ply qsa qsb front

qSearchLims :: Int -> QSScore -> QSScore -> Bool -> Search QSScore
qSearchLims !ply !qsa !qsb front = do
    pos <- lift getPos
    if tacticalPos pos
       then qsInCheck ply qsa qsb pos
       else qsNormal  ply qsa qsb pos front

-- The delta cut of the QS (switched by useQsDelta). At a mate bound alpha it answers from no search
-- ("no shorter mate here"), a known inexactness; a guard cost about 5 Elo at 10+0.1 (SEARCH-TUNING S54, S55),
-- see nullMoveFailsHigh. No cut when the static score is a known win of the opponent (lone king, Eval.Core): there a
-- capture can be worth much more than a queen (KQK after a promotion next to our king: the capture is a draw)
qsDeltaCut :: QSScore -> MyPos -> Search Bool
qsDeltaCut !qsa pos
    | useQsDelta && staticScore pos > - lkBase = lift $ qsDelta $ qsScore qsa - staticScore pos - qsDeltaMargin
    | otherwise                                = return False

qsInCheck :: Int -> QSScore -> QSScore -> MyPos -> Search QSScore
qsInCheck !ply !qsa !qsb pos = do
    edges <- Alt <$> lift genEscapeMoves
    if noMove edges
       then return $ maxQSScore qsa (toQSScore $ - mateAt ply)	-- remain in limits (a could even be minBound!)
       else do
          !dcut <- qsDeltaCut qsa pos
          if dcut
             then do
                 when collectFens $ finWithNodes "DELT"
                 return qsa
             -- else pvQLoop b (max s a) edges
             -- do not trust eval in check
             else pvQLoop ply qsb qsa edges

qsNormal :: Int -> QSScore -> QSScore -> MyPos -> Bool -> Search QSScore
qsNormal !ply !qsa !qsb pos front
    | staticScore pos >= qsScore qsb = do
         when collectFens $ finWithNodes "BETA"
         return qsb
    | otherwise = do
         !dcut <- qsDeltaCut qsa pos
         if dcut
            then do
                when collectFens $ finWithNodes "DELT"
                return qsa
            else do
                let qss = qsScorePos (staticScore pos) pos
                edges <- Alt <$> lift (genTactMoves front)
                if noMove edges
                   then do	-- no more captures
                       when collectFens $ finWithNodes "NOCA"
                       return (maxQSScore qsa qss)
                   else pvQLoop ply qsb (maxQSScore qsa qss) edges

pvQLoop :: Int -> QSScore -> QSScore -> Alt Move -> Search QSScore
pvQLoop !ply !qsb = go
    where go !qss (Alt [])     = return qss
          go !qss (Alt (e:es)) = do
              qss' <- pvQInnerLoop ply qsb qss e
              if qsScore qss' >= qsScore qsb then return qsb
                                             else go qss' $ Alt es

{-# INLINABLE pvQInnerLoop #-}
pvQInnerLoop :: Int -> QSScore -> QSScore -> Move -> Search QSScore
pvQInnerLoop !ply !qsb !qsa e = timeToAbort qsb $ do
    r <- lift $ doQSMove e
    if r
       then do
           newNodeQS
           qss <- negateQSScore <$> qSearch (ply + 1) (negateQSScore qsb) (negateQSScore qsa) False
           lift undoMove
           return $ maxQSScore qsa qss
       else return qsa

{-# INLINE finWithNodes #-}
finWithNodes :: String -> Search ()
finWithNodes s = do
    n <- gets $ sNodes . stats
    lift $ finNode s n

{-# INLINE bestMoveFromIID #-}
bestMoveFromIID :: NodeState -> Int -> Int -> Int -> Search [Move]
bestMoveFromIID nst a b d
    | nt == AllNode = return []
    | nt == CutNode
          = if d >= minIIDCut || (d >= minIIDCutNK && noKiller (killer nst))
               then do s <- pvZeroW nst b d'
                       return $! unseq $ pathMoves s
               else return []
    | otherwise -- => PVNode
          = if d >= minIIDPV
               then do s <- pvSearch nst a b d'
                       return $! unseq $ pathMoves s
               else return []
    where d' = min maxIIDDepth (iidNewDepth d)
          nt = crtnt nst

noKiller :: Killer -> Bool
noKiller (Killer kl) = null kl

{-# INLINE timeToAbort #-}
timeToAbort :: a -> Search a -> Search a
timeToAbort a act = do
    s <- get
    if abort s
       then return a
       else if (4 * 1024 - 1) .&. sNodes (stats s) /= 0 && not (byNodes (abpol (ronly s)))
               then act
               else do
                   !abrt <- checkAbort
                   if abrt then return a else act
    where byNodes (AbortByNodes _) = True
          byNodes _                = False

-- The abort checks, every so many nodes (with a node budget at every call); not inlined: timeToAbort is in all inner loops
{-# NOINLINE checkAbort #-}
checkAbort :: Search Bool
checkAbort = do
    s <- get
    let ro = ronly s
        stop :: String -> Search Bool
        stop msg = do
            lift $ informStr msg
            put s { abort = True }
            return True
    if draft ro <= 1
       then return False
       else case abpol ro of
                AbortByTime t1 ti
                    | ti > 0 -> do
                        rmn <- lift getRootMoveNumber
                        !abrt <- lift $ isTimeout $ if rmn > 1 then ti else t1
                        if abrt
                           then stop $ if rmn > 1 then "Time abort" else "Time abort in move 1"
                           else return False
                    | otherwise -> return False
                AbortByNodes nmax
                    | nmax > 0 && sNodes (stats s) >= fromIntegral nmax -> stop "Nodes abort"
                    | otherwise -> return False
                NoAbort -> return False
                NoAbortCount -> lift (publishNodes (sNodes (stats s))) >> return False

{-# INLINE whenAbort #-}
whenAbort :: a -> Search a -> Search a
whenAbort a act = do
    !abrt <- gets abort
    if abrt then return a else act

{-# INLINE reportStats #-}
reportStats :: Search ()
reportStats = do
    s <- get
    lift $ do
       let dst = stats s
       draftStats dst
       logmes $ "Search statistics after draft " ++ show (draft $ ronly s) ++ ":"
       mapM_ logmes $ formatStats dst
       logmes $ "Variable LMR: hi = " ++ show (lmrhi s)
                    ++ ", lv = " ++ show (lmrlv s) ++ ", qu = " ++ show (lmrrs s)

-- Functions to keep statistics
modStat :: (SStats -> SStats) -> Search ()
modStat f = modify $ \s -> case f (stats s) of st -> s { stats = st }

-- The counters which the search does not read: not in the engine, every change copies the records (S16, PROFILING.md)
modInfo :: (SStats -> SStats) -> Search ()
#ifdef NO_SEARCH_STATS
modInfo _ = return ()
#else
modInfo = modStat
#endif

incNodes :: Int -> SStats -> SStats
incNodes 1 s = incNodesQS s	-- d can't be < 0 here
incNodes _ s = case sNodes s + 1 of n1 -> s { sNodes = n1 }

incNodesQS :: SStats -> SStats
incNodesQS s = case sNodes s + 1 of
                 n1 -> case sNodesQS s + 1 of n2 -> s { sNodes = n1, sNodesQS = n2 }

incReTrieve :: SStats -> SStats
incReTrieve s = case sRetr s + 1 of n1 -> s { sRetr = n1 }

incReFail :: SStats -> SStats
incReFail s = case sRFal s + 1 of n1 -> s { sRFal = n1 }

addReSucc :: Int64 -> SStats -> SStats
addReSucc n s = s { sRFnd = sRFnd s + 1, sRSuc = sRSuc s + n }

newNode :: Int -> Search ()
newNode   = modStat . incNodes

newNodeQS :: Search ()
newNodeQS = modStat incNodesQS

reTrieve :: Search ()
reTrieve  = modInfo incReTrieve

reFail :: Search ()
reFail = modInfo incReFail

reSucc :: Int64 -> Search ()
reSucc n  = modStat (addReSucc n)

incBeta :: Int -> Search ()
incBeta 1 = modInfo $ \s -> s { sBeta = sBeta s + 1, sBM1  = sBM1  s + 1 }
incBeta 2 = modInfo $ \s -> s { sBeta = sBeta s + 1, sBM2  = sBM2  s + 1 }
incBeta 3 = modInfo $ \s -> s { sBeta = sBeta s + 1, sBM3  = sBM3  s + 1 }
incBeta _ = modInfo $ \s -> s { sBeta = sBeta s + 1, sBM4p = sBM4p s + 1 }

incReSe :: Int64 -> Search ()
incReSe n = modInfo $ \s -> s { sReSe = sReSe s + 1, sReNo = sReNo s + n }

incRedu :: Search ()
incRedu = modInfo $ \s -> s { sRedu = sRedu s + 1 }

incReBe :: Int64 -> Search ()
incReBe n = modInfo $ \s -> s { sReBe = sReBe s + n }

incReMi :: Search ()
incReMi = modInfo $ \s -> s { sReMi = sReMi s + 1 }

bestFirst :: [Move] -> [Move] -> ([Move], [Move]) -> [Move]
bestFirst []    kl (es1, es2) = es1 ++ kl ++ chainUniqFilters kl es2
bestFirst (e:_) kl (es1, es2) = e : uniqFilter e es1 ++ kl ++ chainUniqFilters (e : kl) es2

-- When filtering the TT & killer moves from the generated ones
-- we use delete, which has a bit of an inefficiency because
-- it does not assume anything about the list
-- But out move list consists of unique moves, which maybe could
-- accelerate a bit the filtering
uniqFilter :: Move -> [Move] -> [Move]
uniqFilter !e = go
    where go [] = []
          go (m:ms) | m == e    = ms
                    | otherwise = m : go ms

-- Here we chain the filters for more moves (composition)
chainUniqFilters :: [Move] -> [Move] -> [Move]
chainUniqFilters = foldr (\m f -> uniqFilter m . f) id

pushKiller :: Move -> Killer -> Killer
pushKiller e (Killer kl) = Killer $ take maxKillers $ e : uniqFilter e kl

killerToList :: Killer -> [Move]
killerToList (Killer kl) = kl

--- Communication to the outside - some convenience functions ---
informCM :: Move -> Int -> Game ()
informCM a b = informCtx (CurrMv a b)

informStr :: String -> Game ()
informStr s = informCtx (InfoStr s)

logmes :: String -> Game ()
logmes s = informCtx (LogMes s)

informPV :: Int -> Int -> [Move] -> Search ()
informPV s d es = do
    st <- get
    let ss = stats st
    lift $ do
        n <- curNodes $ sNodes ss
        pos <- getPos	-- called at root, cut the path before the first illegal move
        informCtx (BestMv s d (maxdp st) n (legalPrefix pos es))
