{-# LANGUAGE TypeFamilies #-}
module Struct.Context (
    Context(..),
    CtxIO,
    LogLevel(..),
    Changing(..), PonderInfo(..), Helper(..), activeHelpers, moveOverheadDefault,
    UciData(..), UciSink(..),
    IterResult,
    readChanging, modifyChanging,
    beginSearch, attachSearchThread, publishSearchProgress,
    finishSearch, stopSearch, ctxLog, logging,
    getMyTime, formatMyTime, startSecond, currMilli,
    answer, bestMove, infos,
    informGuiBM, informGuiCM, informGuiDraft, informGuiSt,
    mateScore, mateStep, mateAt
) where

import Control.Concurrent.Chan
import Control.Concurrent
import Control.Monad.State.Strict
import Control.Monad.Reader
import Control.Monad (when)
import Data.Int
import Data.IORef
import Data.Maybe (isNothing)
import Data.Time.Clock (UTCTime(..), getCurrentTime, diffUTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import System.IO (Handle)

import Struct.Struct
import Struct.Status
import Moves.History (History)

-- Mate scores carry the distance: a mate given at ply p from the root of the search is worth
-- mateScore - mateStep * p for the mating side (mateAt). A step is one grain of the scores (scoreGrain in
-- Search.Core, granCoarse in Eval.Core), so that the zero windows separate neighbouring distances
-- Plies over maxMatePly count as maxMatePly, so every mate score is at least minMate, over the static eval
-- (evalMax in Eval.Core)
mateScore, mateStep, maxMatePly, minMate :: Int
mateScore  = 21024
mateStep   = 4
maxMatePly = 256
minMate    = mateScore - mateStep * maxMatePly	-- 20000

{-# INLINE mateAt #-}
mateAt :: Int -> Int
mateAt ply = mateScore - mateStep * min maxMatePly ply

data LogLevel = DebugSearch | DebugUci | LogInfo | LogWarning | LogError | LogNever
    deriving (Eq, Ord)

levToPrf :: LogLevel -> String
levToPrf DebugSearch = "DebugS"
levToPrf DebugUci    = "DebugU"
levToPrf LogInfo     = "Info"
levToPrf LogWarning  = "Warning"
levToPrf LogError    = "Error"
levToPrf LogNever    = "Never"

-- This is the context in which the other components run
-- it has a fix part, established at the start of the programm,
-- and a variable part (type Changing) which is kept in an MVar
data Context = Ctx {
        logger :: Chan String,          -- the logger channel
        writer :: Chan String,          -- the writer channel
        strttm :: UTCTime,              -- the program start time
        loglev :: LogLevel,             -- loglevel, only higher messages will be logged
        evpid  :: String,		-- identifier for the eval parameter config
        change :: MVar Changing,        -- the changing context
        ucidata :: Maybe (MVar UciData),	-- data collection in UCI mode (option -d)
        helperNds :: Maybe (IORef Int64)	-- context of a helper thread: it sends nothing, its nodes go here
    }

-- A helper thread of the search (UCI option Threads): searches the same position with its own mutable tables, the
-- transposition table is the only thing it shares (THREADED-SEARCH.md)
data Helper = Helper {
        hpHist  :: History,		-- own history
        hpEval  :: EvalState,		-- the eval parameters with own eval cache and pawn hash
        hpNodes :: IORef Int64,		-- nodes of the current search, updated every few thousand nodes
        hpBest  :: IORef (Maybe (Int, Int, [Move]))	-- draft, score and path of its last finished iteration
    }

-- The helpers used with the current option Threads
activeHelpers :: Changing -> [Helper]
activeHelpers c = take (nThreads c - 1) (helperPool c)

-- Data collection in UCI mode: the output file (opened at the first write) and the start position
-- and the ply of the next move of the last position command
data UciData = UciData {
        udSink  :: UciSink,
        udStart :: String,	-- "startpos" or the fen of the position command
        udPly   :: !Int		-- ply of the next move from the start position, from 1
    }

data UciSink = UciSinkClosed | UciSinkOpen Handle | UciSinkFailed

-- This is the variable context part (global mutable context)
data Changing = Chg {
        searchToken :: Int,            -- token of the latest started search
        working    :: Bool,             -- are we in tree search?
        compThread :: Maybe ThreadId,   -- the search thread id
        crtStatus  :: MyState,          -- current state
        realPly    :: Maybe Int,	-- real ply so far (if defined)
        forGui     :: Maybe [Move],     -- info for gui: best path so far (if any)
        srchStrtMs :: Int,              -- search start time (milliseconds)
        myColor    :: Color,            -- our play color
        totBmCh    :: Int,		-- all BM changes in this search
        lastChDr   :: Int,		-- last draft which changed root BM
        lmvScore   :: Maybe Int,	-- last move score
        ponderOpt  :: Bool,		-- UCI option Ponder: bestmove carries a ponder move
        moveOverhead :: Int,		-- UCI option Move Overhead: ms per move reserved for the communication
        pondering  :: Maybe PonderInfo,	-- the search ponders (go ponder, no ponderhit yet)
        lastIter   :: Maybe (Int, Int),	-- draft and score of the last finished iteration of the search
        nThreads   :: Int,		-- UCI option Threads: search threads, the main one included
        helperPool :: [Helper],		-- all helpers created so far, see activeHelpers
        helperThrs :: [ThreadId]	-- the helper threads of the latest search (they may have ended)
    }

-- A ponder search runs without time limit; at ponderhit the time management starts with the clock
-- values of the go ponder command
data PonderInfo = PonderInfo {
        pdTim   :: Int,		-- remaining time, increment, moves to go, movetime (ms) of go ponder
        pdTpm   :: Int,
        pdMtg   :: Int,
        pdMvt   :: Int,
        pdRept  :: Int,		-- repetitions in the root position
        pdGoMs  :: Int,		-- start of the ponder search (ms)
        pdDone  :: Bool		-- the search finished: bestmove waits for ponderhit or stop
    }

-- Default of the UCI option Move Overhead (ms per move reserved for the communication)
moveOverheadDefault :: Int
moveOverheadDefault = 100

type CtxIO = ReaderT Context IO

-- Result of a search
type IterResult = ([Move], Int, [Move], Bool, MyState, Int)

readChanging :: CtxIO Changing
readChanging = do
    ctx <- ask
    liftIO $ readMVar $ change ctx

modifyChanging :: (Changing -> Changing) -> CtxIO ()
modifyChanging f = do
    ctx <- ask
    liftIO $ modifyMVar_ (change ctx) (return . f)

beginSearch :: (Changing -> Changing) -> CtxIO Int
beginSearch f = do
    ctx <- ask
    liftIO $ modifyMVar (change ctx) $ \c -> do
        let tok = searchToken c + 1
            c' = (f c) {
                    searchToken = tok,
                    working = True,
                    compThread = Nothing,
                    forGui = Nothing,
                    lastIter = Nothing
                 }
        return (c', tok)

attachSearchThread :: Int -> ThreadId -> CtxIO Bool
attachSearchThread tok tid = do
    ctx <- ask
    liftIO $ modifyMVar (change ctx) $ \c ->
        if working c && searchToken c == tok
           then do
               let c' = c { compThread = Just tid }
               return (c', True)
           else return (c, False)

publishSearchProgress :: Int -> (Changing -> Changing) -> CtxIO Bool
publishSearchProgress tok f = do
    ctx <- ask
    liftIO $ modifyMVar (change ctx) $ \c ->
        if working c && searchToken c == tok
           then do
               let c' = f c
               return (c', True)
           else return (c, False)

finishSearch :: Int -> CtxIO (Maybe Changing)
finishSearch tok = do
    ctx <- ask
    liftIO $ modifyMVar (change ctx) $ \c ->
        if working c && searchToken c == tok
           then do
               let c' = c { working = False, compThread = Nothing, forGui = Nothing, pondering = Nothing }
               return (c', Just c)
           else return (c, Nothing)

stopSearch :: CtxIO (Maybe Changing)
stopSearch = do
    ctx <- ask
    liftIO $ modifyMVar (change ctx) $ \c ->
        if working c
           then do
               let c' = c { working = False, compThread = Nothing, forGui = Nothing, pondering = Nothing }
               return (c', Just c)
           else return (c, Nothing)

ctxLog :: LogLevel -> String -> CtxIO ()
ctxLog lev mes = do
    ctx <- ask
    when (lev >= loglev ctx) $ liftIO $ logging (logger ctx) (strttm ctx) (levToPrf lev) mes

logging :: Chan String -> UTCTime -> String -> String -> IO ()
logging lchan refs prf mes = do
    cms <- currMilli refs
    writeChan lchan $ show cms ++ " [" ++ prf ++ "]: " ++ mes

-- A few time related convenience functions
getMyTime :: IO UTCTime
getMyTime = getCurrentTime

formatMyTime :: UTCTime -> String
formatMyTime utc = formatTime defaultTimeLocale "%F %T" utc

startSecond :: Context -> Integer
startSecond ctx = truncate s
    where UTCTime _ s = strttm ctx

-- Current time in ms since program start
currMilli :: UTCTime -> IO Int
currMilli ref = do
    utc <- getCurrentTime
    return $ truncate $ diffUTCTime utc ref * 1000

-- A few functions to communicate with the GUI
-- Communicate best path so far
informGuiBM :: Int -> Int -> Int -> Int64 -> [Move] -> CtxIO ()
informGuiBM sc depth seld nds path = do
    ctx <- ask
    chg <- readChanging
    currt <- lift $ currMilli $ strttm ctx
    let infoTime = currt - srchStrtMs chg
    hns <- liftIO $ mapM (readIORef . hpNodes) $ activeHelpers chg
    answer $ formInfoBM sc depth seld infoTime (nds + sum hns) path

-- Communicate the current move
informGuiCM :: Move -> Int -> CtxIO ()
informGuiCM m = answer . formInfoCM m

-- Communicate the current depth
informGuiDraft :: Int -> CtxIO ()
informGuiDraft = answer . formInfoDraft

informGuiSt :: String -> CtxIO ()
informGuiSt = answer . infos

-- Answers the GUI with a string (a helper thread is silent)
answer :: String -> CtxIO ()
answer s = do
    ctx <- ask
    when (isNothing $ helperNds ctx) $ liftIO $ writeChan (writer ctx) s

-- Functions to format the UCI answers to GUI
bestMove :: Move -> Maybe Move -> String
bestMove m mp = s
    where s = "bestmove " ++ toString m ++ sp
          sp = maybe "" (\v -> " ponder " ++ toString v) mp

-- Format best move info:
formInfoBM :: Int -> Int -> Int -> Int -> Int64 -> [Move] -> String
formInfoBM sc depth seld time nodes path = "info"
    ++ formScore esc
    ++ " depth " ++ show depth
    ++ " seldepth " ++ show seld
    ++ " time " ++ show time
    ++ " nodes " ++ show nodes
    ++ nps'
    ++ " pv" ++ concatMap (\m -> ' ' : toString m) path
    where nps' = case time of
                     0 -> ""
                     x -> " nps " ++ show (nodes `div` fromIntegral x * 1000)
          esc = scoreToExtern sc

data ExternScore = Score Int | Mate Int

-- The distance to mate comes from the score (not from the path, which can end early at a TT cut), in moves
scoreToExtern :: Int -> ExternScore
scoreToExtern sc
    | sc >=  minMate = Mate $ (plies + 1) `div` 2
    | sc <= -minMate = Mate $ negate $ plies `div` 2
    | otherwise      = Score sc
    where plies = (mateScore - abs sc) `div` mateStep

-- formInfoB :: InfoToGui -> String
-- formInfoB itg = "info"
--     -- ++ " score cp " ++ show isc
--     ++ formScore isc
--     ++ " pv" ++ concatMap (\m -> ' ' : toString m) (infoPv itg)
--     where isc = infoScore itg

formScore :: ExternScore -> String
formScore (Score s) = " score cp " ++ show s
formScore (Mate n)  = " score mate " ++ show n

formInfoDraft :: Int -> String
formInfoDraft depth = "info depth " ++ show depth

formInfoCM :: Move -> Int -> String
formInfoCM mv n
    = "info currmove " ++ toString mv ++ " currmovenumber " ++ show n

infos :: String -> String
infos s = "info string " ++ s
