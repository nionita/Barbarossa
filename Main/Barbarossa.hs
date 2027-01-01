{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where
import Control.Monad
import Control.Monad.Reader
import Control.Concurrent
import Control.Exception
import Data.Array.Unboxed
import Data.IORef
-- import Data.Foldable (foldrM)
import Data.List (intercalate, intersperse)
import Data.Maybe
import Data.Time.Clock (UTCTime)
import Data.Typeable
import System.Console.GetOpt
import System.Environment (getArgs)
import System.IO
import System.Process (getCurrentPid)
import System.Random

import Struct.Struct
import Struct.Status
import Struct.Context
import Struct.Config
import Hash.TransTab
import Hash.CorrTab (clearCorrTab)
import Uci.UCI
import Uci.UciGlue
import Moves.Core (movesInit, posFromFen, initPos)
import Moves.Internal.Base
import Moves.Notation (posToFen)
import Moves.History
import Search.CStateMonad (execCState)
import Search.AlbetaTypes (formatStats, SStats(..), ssts0, maxSearchDepth)
import Eval.Core (addPawnTab)
import Eval.FileParams (makeEvalState)
import Eval.KPK (kpkInit)

-- Name, author, version and suffix:
progName, progVersion, progVerSuff, progAuthor :: String
progName    = "Barbarossa"
progAuthor  = "Nicu Ionita"
progVersion = "1.0.0"
progVerSuff = "rel100"

data Options = Options {
        optConfFile :: Maybe String,    -- config file
        optParams   :: [String],        -- list of eval parameter assignements
        optLogging  :: LogLevel,        -- logging level
        optBuildInfo :: Bool,           -- print build flavor and opposite build command
        optData     :: Bool,            -- write the leaf of every search to a data file
        optAFenFile :: Maybe FilePath   -- annotated fen file for self analysis
    }

logOptDefault :: LogLevel
logOptDefault = if length progVerSuff == 0 then LogNever else LogInfo

defaultOptions :: Options
defaultOptions = Options {
        optConfFile = Nothing,
        optParams   = [],
        optLogging  = logOptDefault,
        optBuildInfo = False,
        optData     = False,
        optAFenFile = Nothing
    }

setConfFile :: String -> Options -> Options
setConfFile cf opt = opt { optConfFile = Just cf }

addParam :: String -> Options -> Options
addParam pa opt = opt { optParams = pa : optParams opt }

setLogging :: String -> Options -> Options
setLogging lev opt = opt { optLogging = llev }
    where llev = case levi of
                   0 -> DebugSearch
                   1 -> DebugUci
                   2 -> LogInfo
                   3 -> LogWarning
                   4 -> LogError
                   _ -> if levi < 0 then DebugSearch else LogNever
          levi = read lev :: Int

addAFile :: FilePath -> Options -> Options
addAFile fi opt = opt { optAFenFile = Just fi }

setBuildInfo :: Options -> Options
setBuildInfo opt = opt { optBuildInfo = True }

setData :: Options -> Options
setData opt = opt { optData = True }

options :: [OptDescr (Options -> Options)]
options = [
        Option "c" ["config"]  (ReqArg setConfFile "STRING") "Configuration file",
        Option "l" ["loglev"]  (ReqArg setLogging "STRING")  "Logging level from 0 (debug) to 5 (never)",
        Option "p" ["param"]   (ReqArg addParam "STRING")    "Eval/search/time parameters: name=value,...",
        Option "B" ["build-info"] (NoArg setBuildInfo)       "Show build flavor and opposite build command",
        Option "d" ["data"]    (NoArg setData)               "Write the leaf of every search to a data file",
        Option "a" ["analyse"] (ReqArg addAFile "STRING")    "Analysis file"
    ]

theOptions :: IO (Options, [String])
theOptions = do
    args <- getArgs
    case getOpt Permute options args of
        (o, n, []) -> return (foldr ($) defaultOptions o, n)
        (_, _, es) -> ioError (userError (concat es ++ usageInfo header options))
    where header = "Usage: " ++ idName ++ " [-c CONF] [-l LEV] [-p name=val[,...]] [-B] [-d] [-a AFILE]"

buildFlavor, otherBuildCmd :: String
#ifdef QS_COLLECT
buildFlavor = "collect mode (QS_COLLECT enabled)"
otherBuildCmd = "stack build --flag Barbarossa:-qscollect Barbarossa:exe:Barbarossa"
#else
buildFlavor = "speed mode (QS_COLLECT disabled)"
otherBuildCmd = "stack build --flag Barbarossa:qscollect Barbarossa:exe:Barbarossa"
#endif

showBuildInfo :: IO ()
showBuildInfo = do
    putStrLn $ "Barbarossa build flavor: " ++ buildFlavor
    putStrLn $ "To build the other flavor use:"
    putStrLn $ "  " ++ otherBuildCmd

initContext :: Options -> IO Context
initContext opts = do
    clktm <- getMyTime
    let llev = optLogging opts
    lchan <- newChan
    wchan  <- newChan
    ha <- newCache 64   -- the default of the Hash option
    hi <- newHist
    let paramList
            | null $ optParams opts = []
            | otherwise             = stringToParams $ concat $ intersperse "," $ optParams opts
    (parc, evs) <- makeEvalState (optConfFile opts) paramList progVersion progVerSuff
    let chg = Chg {
            searchToken = 0,
            working = False,
            compThread = Nothing,
            crtStatus = posToState initPos ha hi evs,
            realPly = Nothing,
            forGui = Nothing,
            srchStrtMs = 0,
            myColor = White,
            totBmCh = 0, lastChDr = 0, lmvScore = Nothing,
            ponderOpt = False, moveOverhead = moveOverheadDefault, pondering = Nothing, lastIter = Nothing,
            nThreads = 1, helperPool = [], helperThrs = []
         }
    ctxVar <- newMVar chg
    mud <- if optData opts
              then Just <$> newMVar UciData { udSink = UciSinkClosed, udStart = "startpos", udPly = 1 }
              else return Nothing
    let context = Ctx {
            logger = lchan,
            writer = wchan,
            strttm = clktm,
            change = ctxVar,
            loglev = llev,
            evpid  = parc,
            ucidata = mud,
            helperNds = Nothing
         }
    return context

main :: IO ()
main = do
    (opts, _) <- theOptions
    if optBuildInfo opts
       then showBuildInfo
       else do
           ctx <- initContext opts
           case optAFenFile opts of
               Nothing -> runReaderT interMachine ctx   -- the normal (interactive) mode
               Just fi -> runReaderT (analysingMachine fi) ctx  -- the analysis mode

-- The logger, writer and informer will be started only once, here,
-- so every setting about them cannot be changed later, which mainly
-- excludes logging level and log file name
interMachine :: CtxIO ()
interMachine = do
    startLogger
    startWriter True
    beforeReadLoop
    ctxCatch theReader
        $ \e -> ctxLog LogError $ "Reader error: " ++ show e
    -- whatever to do when ending:
    beforeProgExit

analysingMachine :: FilePath -> CtxIO ()
-- Comment this out as not used since a while
analysingMachine _ = return ()
{--
analysingMachine fi = do
    startLogger
    startWriter False
    beforeReadLoop
    fileReader fi
    -- whatever to do when ending:
    beforeProgExit
--}

-- The logger will be startet anyway, but will open a file
-- only when it has to write the first message
-- When it cannot open or write that file, it records the error and goes on
-- consuming the messages without logging, so that the channel does not grow
data LoggerState = LoggerFile String
                 | LoggerHandle Handle
                 | LoggerError

-- The log file name contains the start second and the process id, so that
-- engines started in the same second in the same directory do not share it
startLogger :: CtxIO ()
startLogger = do
    ctx <- ask
    pid <- liftIO getCurrentPid
    let file = progLogName ++ "-" ++ show (startSecond ctx) ++ "-" ++ show pid ++ ".log"
    void $ liftIO $ forkIO $ catch (theLogger (logger ctx) (LoggerFile file)) loggerEnd
    ctxLog LogInfo "Logger started"

-- At program end the logger is blocked reading the channel, which nobody else
-- references anymore: this is its normal end, not an error
loggerEnd :: SomeException -> IO ()
loggerEnd e
    | Just BlockedIndefinitelyOnMVar <- fromException e = return ()
    | otherwise                                         = collectError e

theLogger :: Chan String -> LoggerState -> IO ()
theLogger lchan lst = do
    s <- readChan lchan
    case lst of
        LoggerError  -> theLogger lchan lst
        LoggerFile f -> do
            eh <- try $ openFile f AppendMode
            case eh of
                Left e  -> loggerFailed e
                Right h -> loggerWrite h s
        LoggerHandle h -> loggerWrite h s
    where loggerWrite h s = do
              ew <- try $ hPutStrLn h s >> hFlush h
              case ew of
                  Left e   -> loggerFailed e
                  Right () -> theLogger lchan (LoggerHandle h)
          loggerFailed :: IOException -> IO ()
          loggerFailed e = do
              collectError $ toException e
              theLogger lchan LoggerError

-- The writer just writes to standard output
-- But it is necessary to write from a single thread, as this is a shared resource
startWriter :: Bool -> CtxIO ()
startWriter inter = do
    ctx <- ask
    void $ liftIO $ forkIO
         $ theWriter inter (writer ctx) (logger ctx) (LogInfo >= loglev ctx) (strttm ctx)

theWriter :: Bool -> Chan String -> Chan String -> Bool -> UTCTime -> IO ()
theWriter inter wchan lchan mustlog refs = forever $ do
    s <- readChan wchan
    when inter $ do     -- we write only in intercative mode
        putStrLn s
        hFlush stdout
    when mustlog $ logging lchan refs "Output" s

-- The reader is executed by the main thread
-- It reads commands from the GUI and interprets them
theReader :: CtxIO ()
theReader = do
    line <- liftIO getLine
    ctxLog DebugUci $ "Input: " ++ line
    let euci = parseUciStr line
    stop <- case euci of
        Left erm  -> do
            ctxLog LogWarning $ "Input: " ++ line
            ctxLog LogWarning $ "Parse: " ++ show erm
            answer $ infos $ "Parse: " ++ show erm
            return False
        Right uci -> interpret uci
    unless stop theReader

interpret :: UCIMess -> CtxIO Bool
interpret uci =
    case uci of
        Quit           -> doQuit
        Uci            -> goOn doUci
        IsReady        -> goOn doIsReady
        UciNewGame     -> goOn doUciNewGame
        Position p mvs -> goOn $ doPosition p mvs
        Go cmds        -> goOn $ doGo cmds
        Stop           -> goOn doStop
        Ponderhit      -> goOn doPonderhit
        SetOption o    -> goOn $ doSetOption o
        _              -> goOn ignore

doQuit :: CtxIO Bool
doQuit = do
    mchg <- stopSearch
    case mchg >>= compThread of
        Just tid -> liftIO $ killThread tid
        Nothing  -> return ()
    maybe (return ()) (endHelpers . helperThrs) mchg
    ctxLog LogInfo "Normal exit"
    let ms = 500   -- sleep 0.5 second to let the channels time to process
    liftIO $ threadDelay $ ms * 1000
    return True

goOn :: CtxIO () -> CtxIO Bool
goOn action = action >> return False

doUci :: CtxIO ()
doUci = do
    evid <- asks evpid  -- the config file, if any
    answer $ idName ++ if null evid then "" else ' ' : evid
    answer idAuthor
    mapM_ sendOption guiUciOptions
    answer uciOk

doIsReady :: CtxIO ()
doIsReady = do
    when (movesInit == 0) $ return ()
    _ <- liftIO $ evaluate kpkInit      -- the KPK bitbase is computed here, not in the first search
    answer readyOk

doSetOption :: Option -> CtxIO ()
doSetOption opt = do
    let (on, ov) = unifyOption opt
    chg <- readChanging
    if working chg
       then ctxLog LogWarning "GUI sent SetOption while I'm working..."
       else case on of
                "Hash"   -> setOptionHash ov
                "Ponder" -> do
                    modifyChanging $ \c -> c { ponderOpt = ov == "true" }
                    ctxLog LogInfo $ "Ponder: " ++ ov
                "Move Overhead" -> setOptionOverhead ov
                "Threads" -> setOptionThreads ov
                _      -> ctxLog LogWarning
                              $ "Unknown option from engine: " ++ on ++ " with value " ++ ov

unifyOption :: Option -> (String, String)
unifyOption (Name on)         = (on, "true")
unifyOption (NameValue on ov) = (on, ov)

setOptionHash :: String -> CtxIO ()
setOptionHash sval =
    case reads sval of
        [(val, "")] -> do
            chg <- readChanging
            -- not working: the search thread is finished or killed, no snapshot holds the table,
            -- so the old table can be freed (same number of entries: it is kept)
            let st = crtStatus chg
            ha <- liftIO $ resizeCache (hash st) val
            modifyChanging $ \c -> c { crtStatus = st { hash = ha }}
            ctxLog LogInfo $ "Cache was set on " ++ sval ++ " MB"
        _           -> ctxLog LogError $ "GUI: wrong number of MB for option Hash: " ++ sval

setOptionOverhead :: String -> CtxIO ()
setOptionOverhead sval =
    case reads sval of
        [(val, "")] | val >= moveOverheadMin && val <= moveOverheadMax -> do
            modifyChanging $ \c -> c { moveOverhead = val }
            ctxLog LogInfo $ "Move Overhead was set on " ++ sval ++ " ms"
        _ -> ctxLog LogError $ "GUI: wrong value for option Move Overhead: " ++ sval

maxThreads :: Int
maxThreads = 64

-- Every search thread runs on its own capability (newSearchThread, startHelpers), with one thread as before. The helpers
-- once created are kept
setOptionThreads :: String -> CtxIO ()
setOptionThreads sval =
    case reads sval of
        [(val, "")] | val >= 1 && val <= maxThreads -> do
            chg <- readChanging
            new <- liftIO $ forM [length (helperPool chg) + 1 .. val - 1] $ \_ ->
                       Helper <$> newHist <*> addPawnTab (evalst $ crtStatus chg) <*> newIORef 0 <*> newIORef Nothing
            liftIO $ setNumCapabilities val
            modifyChanging $ \c -> c { nThreads = val, helperPool = helperPool c ++ new }
            ctxLog LogInfo $ "Threads was set on " ++ sval
        _ -> ctxLog LogError $ "GUI: wrong value for option Threads: " ++ sval

ignore :: CtxIO ()
ignore = notImplemented "ignored"

notImplemented :: String -> CtxIO ()
notImplemented s = ctxLog LogWarning $ "not implemented: " ++ s

doUciNewGame :: CtxIO ()
doUciNewGame = do
    ctxLog LogInfo "New game"
    writeData "N"
    chg <- readChanging
    -- the correction histories of the main thread and of the helpers
    unless (working chg) $ liftIO $
        forM_ (evalst (crtStatus chg) : map hpEval (helperPool chg)) $ mapM_ clearCorrTab . esCorrTab
    modifyChanging $ \c -> c { totBmCh = 0, lastChDr = 0, lmvScore = Nothing }

doPosition :: Pos -> [Move] -> CtxIO ()
doPosition fen mvs = do
    -- ctxLog DebugUci $ "Position: " ++ show fen ++ " moves " ++ show mvs
    chg <- readChanging
    if working chg
        then ctxLog LogWarning "GUI sent Position while I'm working..."
        else do
            hi <- liftIO newHist
            let es = evalst $ crtStatus chg
            (mi, ns) <- newState fen mvs (hash . crtStatus $ chg) hi es
            -- reset the last move score when we begin new game:
            let lsc = case mi of
                          Just x  -> if x == 1 || x == 2 then Nothing else lmvScore chg
                          Nothing -> lmvScore chg
            modifyChanging $ \c -> c { crtStatus = ns, realPly = mi, myColor = myCol, lmvScore = lsc }
            setDataPosition fen (length mvs)
    where newState fpos ms c h es = foldM execMove (stateFromFen fpos c h es) ms
          execMove (mi, s) m = do
              let mj = ((+) 1) <$> mi   -- increment real ply
              s' <- execCState (doRealMove m) s
              return (mj, s')
          fenColor = movingColor fen
          myCol = if even (length mvs) then fenColor else other fenColor

stateFromFen :: Pos -> Cache -> History -> EvalState -> (Maybe Int, MyState)
stateFromFen StartPos  c h es = (Just 1,  posToState initPos c h es)
stateFromFen (Pos fen) c h es = (Nothing, posToState (posFromFen fen) c h es)

movingColor :: Pos -> Color
movingColor fen
    | Pos str <- fen
        = case words str of
              _ : (c:_) : _ -> case c of
                                 'w' -> White
                                 'b' -> Black
                                 _   -> error $ "Wrong fen: " ++ str
              _ -> error $ "Wrong fen: " ++ str
    | otherwise = White     -- startposition

doGo :: [GoCmds] -> CtxIO ()
doGo cmds = do
    ctxLog DebugUci $ "Go: " ++ show cmds
    chg <- readChanging
    if working chg
        then ctxLog DebugUci "GUI sent Go while I'm working..."
        else do
            let mvt  = max 0 $ fromMaybe 0 (findMoveTime cmds)    -- fixed time per move (ms), 0 = none
                (tim, tpm, mtg) | mvt > 0   = (0, 0, 0)  -- movetime replaces the clock
                                | otherwise = getUCITime cmds $ myColor chg
                rept = countRepetitions $ crtStatus chg
                dpt  = fromMaybe maxSearchDepth (findDepth cmds)
            startWorking (Ponder `elem` cmds) tim tpm mtg mvt dpt rept

data Agreg = Agreg {
         agrCumErr :: !Integer, -- accumulated error
         agrFenOk  :: !Int      -- number of fens analysed
         -- agrFenNOk :: !Int   -- number of fens aborted
     } deriving Show

-- Comment this out as not used since a while
-- The file reader reads an annotated analysis file
-- and analyses every fen, acummulating the error and reporting it
{--
fileReader :: FilePath -> CtxIO ()
fileReader fi = do
    inp <- liftIO $ readFile fi
    let header : fens = lines inp
        "Reference" : "depth" : sdepth : _ = words header
        dpt = read sdepth
    ctxLog LogInfo $ "Start analysing from: " ++ header
    agr <- foldrM (perFenLine dpt) (Agreg 0 0) fens
    lift $ putStrLn $ show agr

perFenLine :: Int -> String -> Agreg -> CtxIO Agreg
perFenLine dpt fenLine agr = do
    let (refsc, fen') = break ((==) '\t') fenLine
        rsc = read refsc
        fen = tail fen' -- it has the \t in front
    ctxLog LogInfo $ "Ref.Score " ++ refsc ++ " fen " ++ fen
    doPosition (Pos fen) []
    modifyChanging $ \c -> c { working = True }
    sc <- searchTheTree 1 dpt 0 0 0 0 0 0 Nothing [] []
    return $ aggregateError agr rsc sc

aggregateError :: Agreg -> Int -> Int -> Agreg
aggregateError agr refsc sc
    = agr { agrCumErr = agrCumErr agr + fromIntegral (dif * dif), agrFenOk = agrFenOk agr + 1 }
    where dif = sc - refsc
--}

getUCITime :: [GoCmds] -> Color -> (Int, Int, Int)
getUCITime cs c
    | tpm == 0 && tim == 0 = (0, 0, 0)
    | otherwise            = (tim, tpm, mtg)
    where tpm = fromMaybe 0 $ findTInc c cs
          tim = fromMaybe 0 $ findTime c cs
          mtg = fromMaybe 0 $ findMovesToGo cs

-- These parameters should be optimised (i.e.: first made options)
remTimeFracIni, remTimeFracFin, remTimeFracDev :: Double
remTimeFracIni = 0.15   -- fraction of remaining time which we can consume at once - initial value
remTimeFracFin = 0.5    -- same at final (when remaining time is near zero)
remTimeFracDev = remTimeFracFin - remTimeFracIni

extendScoreMargin :: Int
extendScoreMargin = 24

-- This function calculates the normal time for the next search loop and
-- the maximum of that (which cannot be exceeded), in milliseconds; Nothing when there is no time control
-- With a time control both are at least 1 ms: a maximum of 0 would mean "no time limit" in the search
-- (an unlimited iteration and a loss on time when little time is left, or with an increment only)
-- ovh is the reserve per move for the communication (UCI option Move Overhead)
-- A clock at or below 0 (some GUIs send a negative clock after a small overrun and do not forfeit): the
-- increment only, minus the overdraft (but at least half of it); without increment there is no time
-- at all (1 ms, move at once)
-- Below 2 s on the clock: a share of the clock and of the increment, at most half of what is safe to use
-- from the clock (with a Fischer increment the time usable for this move is the clock alone)
-- Clock of a few increments (from 2 s, below lowClockIncs increments, increment, no moves to go): the plan
-- 0.8 inc + clock / 20 (at most half the safe clock), the hard limit inc + clock / 8, so that the clock
-- settles near 4 increments and a stretched move cannot eat several increments; from lowClockFull to
-- lowClockIncs increments blended linearly into the normal plan and limit, which hold unchanged above
compTime :: Int -> Int -> Int -> Int -> Int -> Int -> Maybe (Int, Int)
compTime ovh tim tpm fixmtg cursc rept
    | tim == 0 && tpm == 0 = Nothing
    | tim <= 0 && tpm == 0 = Just (1, 1)                        -- clock out, no increment
    | tim <= 0             = Just (max 1 (lim `div` 2), lim)    -- increment only
    | lowc                 = Just (max 1 (min ctf tmf), tmf)
    | otherwise            = Just (max 1 (min ctm tmx), tmx)
    where mtg = if fixmtg > 0 then fixmtg else estimateMovesToGo cursc
          mtr | rept >= 2 = 3   -- consider repetitions
              | mtg == 0  = 1
              | otherwise = mtg
          ctn = tpm + tim `div` mtr
          ctl = min (tim `div` 10 + tpm `div` 2) (safeTime ovh tim `div` 2)
          ctm = if tim < 2000 then ctl else ctn
          frtim = fromIntegral $ max 0 $ tim - ctm      -- rest time after this move
          fctm  = fromIntegral ctm :: Double
          rtimprc = fctm / max frtim fctm
          rtimfrc = remTimeFracIni + remTimeFracDev * rtimprc
          tmxt = round $ fctm + rtimfrc * frtim
          tmx  = max 1 $ min tmxt $ safeTime ovh tim
          lim  = max 1 $ safeTime ovh $ max (tpm `div` 2) (tpm + tim)  -- overdraft: at most half the increment
          lowc = fixmtg <= 0 && tpm > 0 && tim >= 2000 && tim < lowClockIncs * tpm
          wlc  = max 0 $ min 1 $ fromIntegral (tim - lowClockFull * tpm)
                                   / fromIntegral ((lowClockIncs - lowClockFull) * tpm) :: Double
          blend :: Int -> Int -> Int
          blend a b = round $ (1 - wlc) * fromIntegral a + wlc * fromIntegral b
          ctlc = min (safeTime ovh tim `div` 2) ((4 * tpm) `div` 5 + tim `div` 20)
          ctf  = min ctm $ blend ctlc ctm
          tmf  = max 1 $ min tmx $ blend (tpm + tim `div` 8) tmx

-- Clock in increments: below lowClockFull the low clock plan and limit, up to lowClockIncs blended into
-- the normal ones
lowClockFull, lowClockIncs :: Int
lowClockFull = 8
lowClockIncs = 16

-- The part of a time we may use: all but the reserve for the communication, but at most half when the
-- time is small
safeTime :: Int -> Int -> Int
safeTime ovh t
    | t > 2 * ovh = t - ovh
    | otherwise   = t `div` 2

estMvsToGo :: Array Int Int
estMvsToGo = listArray (0, 8) [50, 36, 24, 15, 10, 7, 5, 3, 2]

estimateMovesToGo :: Int -> Int
estimateMovesToGo sc = estMvsToGo ! mvidx
    where mvidx = min 8 $ abs sc `div` 100

newThread :: CtxIO () -> CtxIO ThreadId
newThread a = do
    ctx <- ask
    liftIO $ forkIO $ runReaderT a ctx

-- The main search thread: always on the first capability, the helpers have the others
newSearchThread :: CtxIO () -> CtxIO ThreadId
newSearchThread a = do
    ctx <- ask
    liftIO $ forkOn 0 $ runReaderT a ctx

-- Start the helpers of the search (option Threads), called by the main search thread with exceptions masked: when it
-- is killed here, or the search was taken out of work meanwhile, no helper stays alive
startHelpers :: Int -> CtxIO [ThreadId]
startHelpers tok = do
    ctx <- ask
    chg <- readChanging
    liftIO $ do
        tidv <- newIORef []
        let killAll = readIORef tidv >>= mapM_ killThread
        flip onException killAll $ do
            forM_ (zip [1..] $ activeHelpers chg) $ \(i, h) -> do
                writeIORef (hpNodes h) 0
                writeIORef (hpBest h) Nothing
                let st = (crtStatus chg) { hist = hpHist h, evalst = hpEval h, mstats = ssts0 }
                var <- newMVar chg { crtStatus = st }
                let hctx = ctx { change = var, loglev = LogNever, ucidata = Nothing, helperNds = Just (hpNodes h) }
                tid <- forkOnWithUnmask i $ \unmask ->
                           handle helperEnd $ unmask $ runReaderT (helperSearch (change ctx) i h st) hctx
                modifyIORef tidv (tid :)
            tids <- readIORef tidv
            ok <- modifyMVar (change ctx) $ \c -> return $
                      if working c && searchToken c == tok then (c { helperThrs = tids }, True) else (c, False)
            if ok then return tids else killAll >> return []
    where helperEnd :: SomeException -> IO ()
          helperEnd e = case fromException e of
                            Just ThreadKilled -> return ()
                            _                 -> collectError $ SomeException $ SearchException $ "helper: " ++ show e

-- End the helpers of a search; when it returns, they do not search any more
endHelpers :: [ThreadId] -> CtxIO ()
endHelpers = liftIO . mapM_ killThread

-- The iterations of helper i: no time limit, no output, it runs until it is killed. The result of every finished iteration
-- is kept in the helper. epSmpAhd says which drafts the helpers search (main: the main thread's context var, its last
-- finished iteration):
--    0: all drafts, as the main thread (the first form; 9 is the default since S170)
--    1: the odd helpers stay at least one draft ahead of the main thread, the even ones as with 0
--    9: no helper looks at the main thread, each leaves out drafts in a pattern of its own (blocks of 1, 1, 2, 2, 2, 2,
--       3 .. drafts searched and left out in turn)
-- >= 10: the decimal digits are the drafts ahead of the helpers 1, 2, .. (again from the first digit after the last)
helperSearch :: MVar Changing -> Int -> Helper -> MyState -> CtxIO ()
helperSearch mainVar i h st0 = go 1 st0 Nothing [] []
    where form  = epSmpAhd (esEParams $ evalst st0)
          ahead | form == 0 || form == 9 = 0
                | form < 10              = if odd i then form else 0
                | otherwise              = let ds = show form in fromEnum (ds !! ((i - 1) `mod` length ds)) - fromEnum '0'
          -- pattern of form 9: block size and phase of the helper
          (size, phase) = patterns !! ((i - 1) `mod` length patterns)
          patterns = [ (n, p) | n <- [1 .. 4], p <- [0 .. 2 * n - 1] ] :: [(Int, Int)]
          nxt d  | form == 9 && d < maxSearchDepth && odd ((d + phase) `div` size) = nxt (d + 1)
                 | otherwise = d
          go draft st lsc lpv rmvs = when (draft <= maxSearchDepth) $ do
              (path, sc, rmvsf, _, st', _) <- bestMoveCont False Nothing draft 0 0 st lsc lpv rmvs
              liftIO $ writeIORef (hpBest h) $ Just (draft, sc, path)
              mli <- if ahead > 0 then lastIter <$> liftIO (readMVar mainVar) else return Nothing
              go (nxt $ max (draft + 1) $ maybe 0 ((+ (1 + ahead)) . fst) mli) st' (Just sc) path rmvsf

-- With ponder the search runs without time limit until ponderhit or stop; the clock values are kept
-- for the time management after ponderhit
startWorking :: Bool -> Int -> Int -> Int -> Int -> Int -> Int -> CtxIO ()
startWorking pond tim tpm mtg mvt dpt rept = do
    ctx <- ask
    currms <- lift $ currMilli (strttm ctx)
    ctxLog DebugUci $ "Start at " ++ show currms
        ++ " to " ++ (if pond then "ponder" else "search") ++ ": "
        ++ show tim ++ " / " ++ show tpm ++ " / " ++ show mtg ++ " / movetime " ++ show mvt
        ++ " - maximal " ++ show dpt ++ " plys"
    let pinfo | pond      = Just PonderInfo { pdTim = tim, pdTpm = tpm, pdMtg = mtg, pdMvt = mvt,
                                              pdRept = rept, pdGoMs = currms, pdDone = False }
              | otherwise = Nothing
    tok <- beginSearch $ \c -> c {
            srchStrtMs = currms,
            totBmCh = 0,
            lastChDr = 0,
            crtStatus = (posNewSearch (crtStatus c)) { lorig = Nothing },
            pondering = pinfo
        }
    -- The search thread starts searching only after it was attached (gate): a search that finishes
    -- by itself (fast with one legal move) must not be ended by the attach and the kill (the kill hit
    -- it in reportBestMove, before bestmove was sent); the kill is only for a search taken out of work
    -- before the attach, whose thread still waits at the gate
    gate <- liftIO newEmptyMVar
    tid <- newSearchThread $ liftIO (takeMVar gate) >> startSearchThread tok tim tpm mtg mvt dpt rept
    ok <- attachSearchThread tok tid
    liftIO $ if ok then putMVar gate () else killThread tid

startSearchThread :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> CtxIO ()
startSearchThread tok tim tpm mtg mvt dpt rept = do
    ctx <- ask
    liftIO $ bracket (runReaderT (startHelpers tok) ctx) (\tids -> runReaderT (endHelpers tids) ctx) $ \tids ->
      flip runReaderT ctx $ ctxCatch (void $ searchTheTree tok 1 dpt 0 0 tim tpm mtg mvt rept Nothing [] [])
        $ \e -> do
            endHelpers tids
            chg <- readChanging
            if searchToken chg /= tok || not (working chg)
               then ctxLog DebugUci "search thread stopped"
               else case fromException e of
                        Just ThreadKilled -> ctxLog DebugUci "search thread killed"
                        _ -> do
                            let mes = "searchTheTree terminated by exception: " ++ show e
                            answer $ infos mes
                            msnap <- finishSearch tok
                            case msnap >>= forGui of
                                Just ms -> reportBestMove True (msnap >>= (Just . crtStatus)) Nothing ms
                                Nothing -> return ()
                            ctxLog LogError mes
                            lift $ collectError $ SomeException (SearchException mes)

data SearchException = SearchException String deriving (Show, Typeable)

instance Exception SearchException

ctxCatch :: CtxIO a -> (SomeException -> CtxIO a) -> CtxIO a
ctxCatch a f = do
    ctx <- ask
    liftIO $ catch (runReaderT a ctx)
            (\e -> runReaderT (f e) ctx)

-- Search with the given depth
-- mvt > 0: fixed time per move (go movetime), tim, tpm and mtg are then 0
searchTheTree :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Maybe Int -> [Move] -> [Move]
              -> CtxIO Int
searchTheTree tok draft mdraft timx1 timx tim tpm mtg mvt rept lsc lpv rmvs = do
    ctxLog LogInfo $ "searchTheTree starts draft " ++ show draft
    ctx <- ask
    chg <- readChanging
    ctxLog LogInfo $ "Time = " ++ show tim ++ " Timx1 = " ++ show timx1 ++ " Timx = " ++ show timx
    (path, sc, rmvsf, timint, stfin, ch) <- bestMoveCont False Nothing draft timx1 timx (crtStatus chg) lsc lpv rmvs
    let totch = totBmCh chg + ch
        ldCh | ch > 0    = draft
             | otherwise = lastChDr chg
    when (ch > 0) $
        ctxLog LogInfo $ "Changes in draft " ++ show draft ++ ": " ++ show ch ++ " / " ++ show totch
    ok <- publishSearchProgress tok $
        \c -> c { crtStatus = stfin, totBmCh = totch, lastChDr = ldCh, forGui = Just path,
                  lastIter = Just (draft, sc) }
    if not ok
       then return sc
       else do
           -- pondering: no time limit; after ponderhit the time of the move starts at ponderhit
           chp <- readChanging
           currms <- lift $ currMilli (strttm ctx)
           let pond = isJust $ pondering chp
               mvtp = if pond then 0 else mvt
               mbtime = if pond then Nothing else compTime (moveOverhead chp) tim tpm mtg sc rept
               timed = isJust mbtime
               (ms, mx) = fromMaybe (0, 0) mbtime
               exte = maybe False id $ do
                         los <- lsc
                         gls <- lmvScore chg
                         return $ sc < los - extendScoreMargin
                               || sc < gls - extendScoreMargin
               reds = case lmvScore chg of
                          Just osc -> timeProlongation osc sc
                          _        -> 1
               redp  = reduceBegin $ realPly chg
               start = srchStrtMs chp
               used  = currms - start
               over  = timed && used >= mx || mvtp > 0 && used >= mvtp
               onlyone = timed && length rmvsf == 1 && draft >= 4       -- only in normal play
               draftmax = draft >= mdraft       --  or maximal draft
               mes = "Draft " ++ show draft ++ " Score " ++ show sc ++ " path " ++ show path
                         ++ " ms " ++ show ms ++ " used " ++ show used
           ctxLog LogInfo mes
           ctxLog LogInfo $ "Time factors (reds/redp): " ++ show reds ++ " / " ++ show redp
           (justStop, mxr) <- if timed
                                 then stopByChance (reds * redp) exte ms used mx draft ch totch ldCh
                                 else return (False, 0)
           ctxLog LogInfo $ "compTime (ms/mx/mxr): " ++ show ms ++ " / " ++ show mx ++ " / " ++ show mxr
           if draftmax || timint || over || onlyone || justStop
              then do
                  ctxLog LogInfo $ "searchTheTree terminated in first if: "
                      ++ show draftmax ++ "/"
                      ++ show timint ++ "/"
                      ++ show over ++ "/"
                      ++ show onlyone ++ "/"
                      ++ show justStop
                  -- Store last score for this move
                  void $ publishSearchProgress tok $ \c -> c { lmvScore = Just sc }
                  if pond then ponderFinished tok sc path else giveBestMove tok sc path
                  return sc
              else do
                  ctxLog LogInfo $ "searchTheTree finishes draft " ++ show draft
                  chg' <- readChanging
                  if working chg' && searchToken chg' == tok
                      then if mvtp > 0  -- fixed time per move: abort at its end, in every root move
                              then do
                                  let mvte = start + mvt
                                  searchTheTree tok (draft+1) mdraft mvte mvte tim tpm mtg mvt rept (Just sc) path rmvsf
                              else if not timed -- no time constraint (take original maximum)
                              then searchTheTree tok (draft+1) mdraft 0 0 tim tpm mtg mvt rept (Just sc) path rmvsf
                              else do
                                  -- absolute times, 0 would mean no limit
                                  let mxt  = max 1 $ start + mxr
                                      mxt1 = max 1 $ start + mxr `div` firstMoveTimeReductionFactor
                                  searchTheTree tok (draft+1) mdraft mxt1 mxt tim tpm mtg mvt rept (Just sc) path rmvsf
                      else do
                          ctxLog DebugUci "in searchTheTree: not working"
                          return sc
    where firstMoveTimeReductionFactor = 3

-- The time management changes like this:
-- We calculate the normal and maximum time to use for this move, as before
-- we correct the time per move with some factor (ply in game, score drop)
-- we calculate what would be the max draft we could reach at this rate
-- if we reached the max draft - stop the search
-- else we calculate a probability that next draft will change the best move based on:
-- - last draft
-- - number of changes in last draft
-- - total number of changes in this search
-- - last draft with changes
-- Than based on this probability we limit the interrupt time for next search (in case it starts)
-- if max draft is greater than next draft we start next search
-- if max draft = next draft we decide probabilistically if we start the next draft or not
stopByChance :: Double -> Bool -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> CtxIO (Bool, Int)
stopByChance red extend ms used mx draft ch totch ldCh
    | extend      = return (False, mx)
    | used >= msr = return (True, mx)
    | otherwise   = do
    let dmax = maxDepthAtThisRate draft used msr
    ctxLog LogInfo $ "stopByChance: draft = " ++ show draft ++ " dmax = " ++ show dmax
    if dmax < draft
       then return (True, mx)
       else do
          -- We need the probability to limit the interrupt time at least:
          let imbalance = 1
              p = imbalance * probChange (fromIntegral draft) (fromIntegral ch)
                                         (fromIntegral totch) (fromIntegral ldCh)
              mxf = fromIntegral mx
              mxr = min mx $ round $ red * (mxf + mxf * p) / 2
          if dmax > draft + 1
             then return (False, mxr)   -- we have more than 1 draft to go
             else do
                 ctxLog LogInfo $ "stopByChance: d/ch/tch/ldch = "
                     ++ show draft ++ " / " ++ show ch ++ " / " ++ show totch ++ " / " ++ show ldCh
                 ctxLog LogInfo $ "stopByChance: p = " ++ show p
                 r <- liftIO $ getStdRandom (randomR (0::Double, 1))
                 if r < p then return (False, mxr) else return (True, mxr)
    where msr = round $ red * fromIntegral ms

maxDepthAtThisRate :: Int -> Int -> Int -> Int
maxDepthAtThisRate d used ms
    | d == 1    = floor dmax1
    | otherwise = floor dmax
    where branchingFactor = 1.5 :: Double
          logs  = 1 / log branchingFactor
          bfd   = branchingFactor ** fromIntegral d
          msf   = fromIntegral ms
          usedf = fromIntegral (used+1)
          dmax  = (log (bfd * msf - msf + usedf) - log usedf) * logs
          dmax1 = (log (msf + usedf) - log usedf) * logs

-- This is just a prediction using logistic regression on the 4 parameters
-- The parameters were found outside and have reached 68,7% prediction rate
-- 600k samples, class_weight balanced, scaled, L2, C=100
probChange :: Double -> Double -> Double -> Double -> Double
probChange d c ct dc = 1 / (1 + exp (-z))
    where w0 = 1.701
          w1 = -4.977 / 19
          w2 = 3.269 / 6
          w3 =  0.723 / 18
          w4 = 2.729 / 19
          z  = w0 + w1 * d + w2 * c + w3 * ct + w4 * dc

reduceBegin :: Maybe Int -> Double
reduceBegin mi | Just i <- mi = reduce i
               | otherwise    = 1
    where reduce i | i < 6     = 0.5
                   | i < 10    = fromIntegral i / 10
                   | otherwise = 1

timeProlongation :: Int -> Int -> Double
timeProlongation osc sc
    | sc >= osc - tpMargin = 1
    | otherwise            = 1 + log ((oscf - scf) / fm)
    where oscf = fromIntegral osc
          scf  = fromIntegral sc
          tpMargin = 8
          fm = fromIntegral tpMargin

-- wdata: write the data line (option -d), not for a stopped ponder search (position not played)
-- With the option Ponder the second move of the path is the ponder move
reportBestMove :: Bool -> Maybe MyState -> Maybe Int -> [Move] -> CtxIO ()
reportBestMove wdata mstt msc mvs = do
    case mvs of
        []  -> answer $ infos "empty pv"
        m:mvs' -> do
            when wdata $ dataSearch mstt msc m
            pdo <- ponderOpt <$> readChanging
            let mp = if pdo then listToMaybe mvs' else Nothing
            answer $ bestMove m mp
    case mstt of
        Just st -> do
            ctxLog LogInfo $ "Search statistics:"
            mapM_ (ctxLog LogInfo) $ formatStats $ mstats st
        Nothing -> return ()

-- The last finished iterations of all threads, to compare rules for the best move (THREADED-SEARCH.md, 6)
logHelpers :: Changing -> CtxIO ()
logHelpers chg = unless (null hs) $ do
    ctxLog LogInfo $ "Threads: main " ++ show (lastIter chg) ++ " " ++ show (take 1 <$> forGui chg)
    forM_ (zip [1 :: Int ..] hs) $ \(i, h) -> do
        b <- liftIO $ readIORef $ hpBest h
        n <- liftIO $ readIORef $ hpNodes h
        ctxLog LogInfo $ "Threads: helper " ++ show i ++ " " ++ show ((\(d, sc, p) -> (d, sc, take 1 p)) <$> b) ++ " nodes " ++ show n
    where hs = activeHelpers chg

giveBestMove :: Int -> Int -> [Move] -> CtxIO ()
giveBestMove tok sc mvs = do
    msnap <- finishSearch tok
    case msnap of
        Just snap -> do
            endHelpers $ helperThrs snap
            logHelpers snap
            reportBestMove True (Just $ crtStatus snap) (Just sc) mvs
        Nothing   -> return ()

-- A ponder search reached its end (maximal draft): bestmove waits for ponderhit or stop, unless
-- ponderhit came in the meantime
ponderFinished :: Int -> Int -> [Move] -> CtxIO ()
ponderFinished tok sc mvs = do
    ctx <- ask
    waits <- liftIO $ modifyMVar (change ctx) $ \c ->
        case pondering c of
            Just p | working c && searchToken c == tok -> return (c { pondering = Just p { pdDone = True } }, True)
            _                                          -> return (c, False)
    if waits
       then ctxLog LogInfo "Ponder search finished: bestmove waits for ponderhit or stop"
       else giveBestMove tok sc mvs

-- Data collection in UCI mode (option -d), file <progLogName>-<start second>-<pid>.data in the
-- current directory, one line per search (written before the bestmove):
-- S|ply|start|root fen|root score|leaf score|leaf fen|best move
-- start and ply: start position of the GUI's position command ("startpos" or its fen) and ply of
-- this move counted from it (1 = first move); root score: score of the last iteration (empty after
-- a stop); leaf: the evaluated position of the last root iteration with its static score, as
-- SelfPlay --data writes it (empty when there is none); and a line N at every ucinewgame
-- When the file cannot be opened or written, the error is collected and the data collection ends
dataSearch :: Maybe MyState -> Maybe Int -> Move -> CtxIO ()
dataSearch mstt msc m = do
    ctx <- ask
    case ucidata ctx of
        Nothing -> return ()
        Just dv -> do
            ud <- liftIO $ readMVar dv
            let root = maybe "" posToFen $ mstt >>= listToMaybe . stack
                (lsc, lfen) = case mstt >>= lorig of
                                  Just leaf -> (show (staticScore leaf), posToFen leaf)
                                  Nothing   -> ("", "")
            writeData $ intercalate "|"
                ["S", show (udPly ud), udStart ud, root, maybe "" show msc, lsc, lfen, toString m]

setDataPosition :: Pos -> Int -> CtxIO ()
setDataPosition p n = do
    ctx <- ask
    case ucidata ctx of
        Nothing -> return ()
        Just dv -> liftIO $ modifyMVar_ dv $ \ud -> return ud { udStart = start, udPly = n + 1 }
    where start = case p of
                      StartPos -> "startpos"
                      Pos fen  -> fen

writeData :: String -> CtxIO ()
writeData line = do
    ctx <- ask
    case ucidata ctx of
        Nothing -> return ()
        Just dv -> liftIO $ modifyMVar_ dv $ \ud -> do
            sink <- dataWrite ctx (udSink ud) line
            return ud { udSink = sink }

dataWrite :: Context -> UciSink -> String -> IO UciSink
dataWrite _   UciSinkFailed _ = return UciSinkFailed
dataWrite ctx UciSinkClosed line = do
    pid <- getCurrentPid
    let file = progLogName ++ "-" ++ show (startSecond ctx) ++ "-" ++ show pid ++ ".data"
    eh <- try $ openFile file AppendMode
    case eh of
        Left e  -> dataFailed e
        Right h -> dataWrite ctx (UciSinkOpen h) line
dataWrite _ sink@(UciSinkOpen h) line = do
    ew <- try $ hPutStrLn h line >> hFlush h
    case ew of
        Left e   -> dataFailed e
        Right () -> return sink

dataFailed :: IOException -> IO UciSink
dataFailed e = do
    collectError $ toException e
    return UciSinkFailed

beforeReadLoop :: CtxIO ()
beforeReadLoop = do
    chg <- readChanging
    let evst = evalst $ crtStatus chg
    ctxLog LogInfo "Eval parameters and weights:"
    ctxLog LogInfo $ show (esEParams evst)
    -- forM_ (zip3 weightNames (esDWeightsM evst) (esDWeightsE evst))
    --    $ \(n, vm, ve) -> ctxLog LogInfo $! n ++ "\t" ++ show vm ++ "\t" ++ show ve
    bm <- liftIO $ hGetBuffering stdin
    ctxLog DebugUci $ "Stdin: " ++ show bm

beforeProgExit :: CtxIO ()
beforeProgExit = return ()

-- A stop right after go (frequent when pondering) waits for the first iteration, so that there is
-- a best move to send
doStop :: CtxIO ()
doStop = do
    waitFirstIteration (200 :: Int)
    mchg <- stopSearch
    case mchg of
        Just chg -> do
            let pond = isJust $ pondering chg
            when pond $ ctxLog LogInfo "Stop while pondering"
            endStopped (not pond) False chg
        Nothing -> return ()
    where waitFirstIteration n = when (n > 0) $ do
              chg <- readChanging
              when (working chg && isNothing (forGui chg)) $ do
                  liftIO $ threadDelay 1000
                  waitFirstIteration (n - 1)

-- The search was taken out of work (working = False, by stopSearch or similar): end its thread and
-- send the best move of the last finished iteration
-- wdata: write the data line (option -d); hit: an answer after ponderhit, which repeats the info of the
-- last finished iteration (sent while pondering, the GUI would have no score and depth for the move)
endStopped :: Bool -> Bool -> Changing -> CtxIO ()
endStopped wdata hit chg = do
    case compThread chg of
        Just tid -> liftIO $ killThread tid
        Nothing  -> return ()
    endHelpers $ helperThrs chg
    logHelpers chg
    case forGui chg of
        Just ms -> do
            let mli = if hit then lastIter chg else Nothing
            case mli of
                Just (d, sc) -> informGuiBM sc d d (sNodes $ mstats $ crtStatus chg) ms
                Nothing      -> return ()
            reportBestMove wdata (Just $ crtStatus chg) (snd <$> mli) ms
        Nothing -> answer $ infos "no best move yet"

data PonderHit = PhIgnore
               | PhAnswer Changing      -- the stopped search
               | PhGoOn Int Int         -- the search goes on: token and hard time limit (ms, 0 = none)

-- Ponderhit: the ponder search becomes the normal search of the move, the time of the move starts now
-- (with the clock values of go ponder); answer at once when the search already finished, or when it
-- already ran (pondering) as long as the normal time of the move
-- The iteration running at ponderhit has no time limit: a watchdog stops it at the hard limit of the
-- move; the later iterations have the normal limits
doPonderhit :: CtxIO ()
doPonderhit = do
    ctx <- ask
    currms <- lift $ currMilli (strttm ctx)
    r <- liftIO $ modifyMVar (change ctx) $ \c ->
        case pondering c of
            Just p | working c -> do
                let budget | pdMvt p > 0 = Just (pdMvt p, pdMvt p)
                           | otherwise   = compTime (moveOverhead c) (pdTim p) (pdTpm p) (pdMtg p)
                                                    (maybe 0 snd $ lastIter c) (pdRept p)
                    deep = case budget of
                               Just (ms, _) -> isJust (forGui c) && currms - pdGoMs p >= ms
                               Nothing      -> False
                if pdDone p || deep
                   then return (c { working = False, compThread = Nothing, forGui = Nothing, pondering = Nothing },
                                PhAnswer c)
                   else return (c { pondering = Nothing, srchStrtMs = currms },
                                PhGoOn (searchToken c) (maybe 0 snd budget))
            _ -> return (c, PhIgnore)
    case r of
        PhIgnore -> ctxLog LogWarning "Ponderhit without ponder search: ignored"
        PhAnswer chg -> do
            ctxLog LogInfo "Ponderhit: answer at once"
            endStopped True True chg
        PhGoOn tok mx -> do
            ctxLog LogInfo $ "Ponderhit: search goes on, hard limit " ++ show mx
            when (mx > 0) $ void $ newThread $ ponderWatch tok mx

ponderWatch :: Int -> Int -> CtxIO ()
ponderWatch tok mx = do
    liftIO $ threadDelay $ mx * 1000
    ctx <- ask
    mchg <- liftIO $ modifyMVar (change ctx) $ \c ->
        if working c && searchToken c == tok && isNothing (pondering c)
           then return (c { working = False, compThread = Nothing, forGui = Nothing }, Just c)
           else return (c, Nothing)
    case mchg of
        Just chg -> do
            ctxLog LogInfo "Ponderhit: hard time limit reached, stop"
            endStopped True True chg
        Nothing -> return ()

-- Name of the log file
progLogName :: String
progLogName = "barbarossa" ++ '-' : progVersion
                 ++ if null progVerSuff then ""
                                        else '-' : progVerSuff

-- These are the possible answers from engine to GUI:
idName, idAuthor, uciOk, readyOk :: String
idName = "id name " ++ progName ++ ' ' : progVersion
             ++ if null progVerSuff then "" else ' ' : progVerSuff
idAuthor = "id author " ++ progAuthor
uciOk = "uciok"
readyOk = "readyok"

-- These are the supported Uci options
data UciGUIOptionType = UGOTRange String String
                      | UGOTList [String]
                      | UGOTNone

guiUciOptions :: [(String, String, String, UciGUIOptionType)]
guiUciOptions = [
        ("Hash", "spin", "64", UGOTRange "4" "1024"),   -- hash size in MB (start: newCache 64)
        ("Threads", "spin", "1", UGOTRange "1" (show maxThreads)),
        ("Ponder", "check", "false", UGOTNone),
        ("Move Overhead", "spin", show moveOverheadDefault,
            UGOTRange (show moveOverheadMin) (show moveOverheadMax))  -- ms per move for the communication
    ]

moveOverheadMin, moveOverheadMax :: Int
moveOverheadMin = 0
moveOverheadMax = 5000

sendOption :: (String, String, String, UciGUIOptionType) -> CtxIO ()
sendOption odesc = do
    let str = describeOption odesc
    answer str

describeOption :: (String, String, String, UciGUIOptionType) -> String
describeOption (oname, otype, odef, ovals)
    = "option name " ++ oname ++ " type " ++ otype
        ++ " default " ++ odef ++ makeOptionVals ovals

makeOptionVals :: UciGUIOptionType -> String
makeOptionVals (UGOTRange mi ma) = " min " ++ mi ++ " max " ++ ma
makeOptionVals (UGOTList li) = foldl (\a x -> a ++ " var " ++ x) "" li
makeOptionVals UGOTNone = ""

-- Append error info to error file:
collectError :: SomeException -> IO ()
collectError e = handle cannot $ do
    let efname = "Barbarossa_collected_errors.txt"
    tm <- getMyTime
    ef <- openFile efname AppendMode
    hPutStrLn ef $ formatMyTime tm ++ " " ++ idName ++ ": " ++ show e
    hClose ef
    where cannot :: IOException -> IO ()
          cannot _ = return ()
