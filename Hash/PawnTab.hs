{-# LANGUAGE BangPatterns #-}

-- The pawn hash: a direct mapped table of a value which depends only on the pawns (Eval.Core uses
-- it for the pawn only eval terms). An entry has the full key (white and black pawns), so a hit is
-- always right: the table only saves computations, it never changes a value.
-- One table per eval state (the values depend on the weights), used by one search thread at a
-- time: there are no locks, a write is not atomic.
module Hash.PawnTab (
    PawnTab,
    newPawnTab,
    readPawnTab,
    writePawnTab,
    pawnTabMiss
) where

import Data.Bits
import Data.Word
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr
import Foreign.Storable

newtype PawnTab = PawnTab (Ptr Word64)

instance Show PawnTab where
    show _ = "<pawn table>"

-- 2^13 entries of 32 bytes (3 words used): 256 KB, a part of the L2 cache
pawnTabBits :: Int
pawnTabBits = 13

entryShift :: Int
entryShift = 5

-- A new table, aligned to the cache line (never freed: it lives as long as its eval state), every
-- entry with an impossible key (all squares with pawns of both colours)
newPawnTab :: IO PawnTab
newPawnTab = do
    let bytes = 1 `unsafeShiftL` (pawnTabBits + entryShift)
    p0 <- mallocBytes (bytes + 63)
    let p = alignPtr p0 64
    fillBytes p 0xFF bytes
    return $ PawnTab p

-- The value read at a miss (a stored value is never this: see Eval.Core, packMidEnd)
pawnTabMiss :: Word64
pawnTabMiss = 0x8000000000000000

{-# INLINE entryPtr #-}
entryPtr :: PawnTab -> Word64 -> Word64 -> Ptr Word64
entryPtr (PawnTab base) !wp !bp = base `plusPtr` (idx `unsafeShiftL` entryShift)
    where !h   = wp * 0x9E3779B97F4A7C15 `xor` bp * 0xC2B2AE3D27D4EB4F
          !idx = fromIntegral (h `unsafeShiftR` (64 - pawnTabBits)) :: Int

-- The value of the pawns, or pawnTabMiss
{-# INLINE readPawnTab #-}
readPawnTab :: PawnTab -> Word64 -> Word64 -> IO Word64
readPawnTab t !wp !bp = do
    let !e = entryPtr t wp bp
    k1 <- peekElemOff e 0
    k2 <- peekElemOff e 1
    if k1 == wp && k2 == bp
       then peekElemOff e 2
       else return pawnTabMiss

{-# INLINE writePawnTab #-}
writePawnTab :: PawnTab -> Word64 -> Word64 -> Word64 -> IO ()
writePawnTab t !wp !bp !v = do
    let !e = entryPtr t wp bp
    pokeElemOff e 0 wp
    pokeElemOff e 1 bp
    pokeElemOff e 2 v
