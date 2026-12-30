module Search.AlbetaTypes (
    DoResult(..),
    Comm(..),
    AbortPolicy(..),
    ABControl(..),
    SStats(..),
    ssts0, formatStats, addStats,
    nulDebug,
    maxSearchDepth
) where

import Data.Int
import qualified Data.IntMap.Strict as IM
import Struct.Struct

-- The maximum iteration depth (draft) of a search: the default of UCI go without depth and the depth of the
-- draw and mated paths (exact at any draft below it); the TT stores depths up to 40 (Moves.Internal.Base.ttStore)
maxSearchDepth :: Int
maxSearchDepth = 40

data AbortPolicy
    = AbortByTime {
          firstMoveMs :: Int,
          laterMovesMs :: Int
      }
    | AbortByNodes {
          nodeBudget :: Int
      }
    | NoAbort
    | NoAbortCount	-- helper thread: runs until it is killed, publishes its nodes
    deriving Show

data ABControl = ABC {
        maxdepth  :: Int,
        lastpv    :: [Move],
        lastscore :: Maybe Int,
        rootmvs   :: [Move],
        window    :: Int,
        intuning  :: Bool,
        abortPolicy :: AbortPolicy,
        currMoveMs :: Int,	-- inform the current root move from this time on (absolute ms, 0 = never)
        rootBound :: Bool	-- several threads: see Search.Core.rootb
    } deriving Show

data DoResult = Exten !Int !Bool !Bool	-- return mit extension, iscapt & canlmr
              | Final			-- this is always draw
              | Illegal			-- illegal move

data Comm = LogMes String
          | BestMv Int Int Int Int64 [Move]
          | CurrMv Move Int
          | InfoStr String

-- Data type for search statistics:
data SStats = SStats {
        sNodes, sNodesQS,
        sRetr, sRFnd, sRFal, sRSuc, sBeta, sBM1, sBM2, sBM3, sBM4p,
        sRedu, sReMi, sReBe, sReSe, sReNo :: !Int64,
        sLmrC :: !(IM.IntMap Int64)	-- LMR census (build flag lmrcensus), key: see Search.Core.censusKey
    } deriving Show

ssts0 :: SStats
ssts0 = SStats { sNodes = 0, sNodesQS = 0,
                 sRetr = 0, sRFnd = 0, sRFal = 0, sRSuc = 0,
                 sBeta = 0, sBM1 = 0, sBM2 = 0, sBM3 = 0, sBM4p = 0,
                 sRedu = 0, sReMi = 0, sReBe = 0, sReSe = 0, sReNo = 0, sLmrC = IM.empty }

addStats :: SStats -> SStats -> SStats
addStats a b = SStats {
    sNodes = sNodes a + sNodes b, sNodesQS = sNodesQS a + sNodesQS b,
    sRetr = sRetr a + sRetr b, sRFnd = sRFnd a + sRFnd b, sRFal = sRFal a + sRFal b,
    sRSuc = sRSuc a + sRSuc b,
    sBeta = sBeta a + sBeta b, sBM1 = sBM1 a + sBM1 b, sBM2 = sBM2 a + sBM2 b,
    sBM3  = sBM3 a + sBM3 b, sBM4p = sBM4p a + sBM4p b,
    sRedu = sRedu a + sRedu b, sReMi = sReMi a + sReMi b, sReBe = sReBe a + sReBe b,
    sReSe = sReSe a + sReSe b, sReNo = sReNo a + sReNo b,
    sLmrC = IM.unionWith (+) (sLmrC a) (sLmrC b)
    }

nulDebug :: Bool
nulDebug = False

formatStats :: SStats -> [String]
formatStats sst = [
       "Nodes: " ++ show (sNodes sst) ++ ", in QS: " ++ show (sNodesQS sst) ++ " (QS%: "
            ++ show (if sNodes sst == 0 then 0 else 100 * sNodesQS sst `div` sNodes sst) ++ ")",
       "Retrieve: " ++ show (sRetr sst) ++ ", not found: " ++ show (sRFal sst)
            ++ ", found usable: " ++ show (sRFnd sst)
            ++ ", found not usable: " ++ show (sRetr sst - (sRFal sst + sRFnd sst))
            ++ " (usable%: " ++ show (if sRetr sst == 0 then 0 else 100 * sRFnd sst `div` sRetr sst)
            ++ ", success: " ++ show (sRSuc sst) ++ ")",
       "Beta cuts: " ++ show (sBeta sst) ++ ", move 1: " ++ show (sBM1 sst)
            ++ ", move 2: " ++ show (sBM2 sst) ++ ", move 3: " ++ show (sBM3 sst)
            ++ ", move 4+: " ++ show (sBM4p sst) ++ " (move 1%: "
            ++ show (if sBeta sst == 0 then 0 else 100 * sBM1 sst `div` sBeta sst) ++ ")"
    ] ++
          if nulDebug
             then [ "Null moves: " ++ show (sReBe sst) ++ ", Low: " ++ show (sReMi sst) ]
             else [ "Reduced: " ++ show (sRedu sst) ++ ", Re-Searched: " ++ show (sReSe sst) ]
