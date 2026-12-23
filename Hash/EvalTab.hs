{-# LANGUAGE BangPatterns #-}

-- The eval cache: a direct mapped table of the normal eval of a position before the 50 moves scaling (Eval.Core,
-- normalEval), so that an entry holds for every 50 moves count. The key is the full Zobrist key: a wrong hit needs
-- two positions with the same 64 bits, as in the transposition table.
-- One table per eval state (the values depend on the weights), used by one search thread at a time, as Hash.PawnTab.
module Hash.EvalTab (
    EvalTab,
    newEvalTab,
    readEvalTab,
    writeEvalTab,
    evalTabMiss
) where

import Data.Bits
import Data.Word
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr
import Foreign.Storable

newtype EvalTab = EvalTab (Ptr Word64)

instance Show EvalTab where
    show _ = "<eval table>"

-- 2^evalTabBits entries of 16 bytes: 4 MB (2^16 is 1.5% nodes/s slower, also with 8 engines at once)
evalTabBits :: Int
evalTabBits = 18

entryShift :: Int
entryShift = 4

-- A new table, aligned to the cache line (never freed: it lives as long as its eval state)
newEvalTab :: IO EvalTab
newEvalTab = do
    let bytes = 1 `unsafeShiftL` (evalTabBits + entryShift)
    p0 <- mallocBytes (bytes + 63)
    let p = alignPtr p0 64
    fillBytes p 0xFF bytes
    return $ EvalTab p

-- The value read at a miss (a stored value is never this: see Eval.Core, packParts)
evalTabMiss :: Word64
evalTabMiss = 0x8000000000000000

{-# INLINE entryPtr #-}
entryPtr :: EvalTab -> Word64 -> Ptr Word64
entryPtr (EvalTab base) !key = base `plusPtr` (idx `unsafeShiftL` entryShift)
    where !idx = fromIntegral (key `unsafeShiftR` (64 - evalTabBits)) :: Int

{-# INLINE readEvalTab #-}
readEvalTab :: EvalTab -> Word64 -> IO Word64
readEvalTab t !key = do
    let !e = entryPtr t key
    k <- peekElemOff e 0
    if k == key
       then peekElemOff e 1
       else return evalTabMiss

{-# INLINE writeEvalTab #-}
writeEvalTab :: EvalTab -> Word64 -> Word64 -> IO ()
writeEvalTab t !key !v = do
    let !e = entryPtr t key
    pokeElemOff e 0 key
    pokeElemOff e 1 v
