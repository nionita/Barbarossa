{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TemplateHaskell #-}

module Struct.Status (
    MyState(..),
    EvalState(..),
    EvalParams(..),
    EvalWeights(..)
) where

import Data.Array.Unboxed (UArray)

import Struct.Struct
import Struct.Config
import Struct.ParamsPost
import Struct.MidEnd
import Moves.History
import Hash.TransTab
import Hash.PawnTab (PawnTab)
import Hash.EvalTab (EvalTab)
import Hash.CorrTab (CorrTab)
import Search.AlbetaTypes

-- Here we generate the data types EvalParams and EvalWeights with instances for CollectParams
$(genEvalParams)
$(genEvalWeights)

data MyState = MyState {
        stack  :: [MyPos],	-- stack of played positions
        hash   :: Cache,	-- transposition table
        hist   :: History,	-- history table
        mstats :: SStats,	-- per move search statistics
        evalst :: EvalState,	-- eval status (parameter & statistics)
        rootmn :: !Int,		-- root move number
        lorig  :: Maybe MyPos	-- leaf (eval) position of the last root search iteration (data collection)
    }

data EvalState = EvalState {
        esEParams   :: EvalParams,
        esEWeights  :: EvalWeights,
        esPst       :: Maybe (UArray Int Int),	-- optional piece square table (mid & end), see Eval.Core
        esPstOn     :: Bool,			-- use the compiled PST (incremental in MyPos), see Eval.Core
        esM50       :: UArray Int Int,		-- 50 moves scale of the new scaling (1/1024), see Eval.Core
        esPawnTab   :: Maybe PawnTab,		-- pawn hash for the pawn only terms (searches), see Eval.Core
        esEvalTab   :: Maybe EvalTab,		-- eval cache (searches), see Eval.Core
        esCorrTab   :: Maybe CorrTab		-- correction history (searches), see Hash.CorrTab
    } deriving Show
