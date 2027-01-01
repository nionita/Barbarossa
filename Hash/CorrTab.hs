{-# LANGUAGE BangPatterns #-}

-- Correction history (epCorr; SEARCH-TUNING S149): learns during the search how far the results of the nodes lie from
-- their static score, and corrects the static score where the search prunes with it. Values in score units * 256, seen by
-- the side to move, in tables by side to move and a key of the position: one constant (slow), and with epCorr = 2 also
-- the pawns, the pieces of each side and the last move (4 times as fast). A collision only gives a worse correction.
-- One table per eval state, used by one search thread at a time, as Hash.EvalTab; cleared at a new game.
module Hash.CorrTab (
    CorrTab, CorrKeys,
    newCorrTab, clearCorrTab,
    noCorrKeys, corrKeys, readCorr, updCorr
) where

import Data.Bits
import Data.Int
import Data.Word
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr
import Foreign.Storable

import Struct.Struct

newtype CorrTab = CorrTab (Ptr Int32)

instance Show CorrTab where
    show _ = "<correction table>"

-- The entries of a position: constant, pawns, white pieces, black pieces, last move
-- (the constant alone: the pawn entry is negative; no correction: the constant is negative too)
data CorrKeys = CorrKeys !Int !Int !Int !Int !Int

noCorrKeys :: CorrKeys
noCorrKeys = CorrKeys (-1) (-1) 0 0 0

-- 2^keyBits entries per key and side to move
keyBits, tabSize, tabBytes :: Int
keyBits  = 14
tabSize  = 2 `unsafeShiftL` keyBits
tabBytes = (4 * tabSize + 2) * 4

newCorrTab :: IO CorrTab
newCorrTab = do
    t <- CorrTab . (`alignPtr` 64) <$> mallocBytes (tabBytes + 63)
    clearCorrTab t
    return t

clearCorrTab :: CorrTab -> IO ()
clearCorrTab (CorrTab p) = fillBytes p 0 tabBytes

-- The keys for the mode (1: the constant alone, 2: all) and the move before (Move 0: null move or none)
corrKeys :: Int -> MyPos -> Move -> CorrKeys
corrKeys !mode !p !m
    | mode == 1 = CorrKeys kc (-1) 0 0 0
    | otherwise = CorrKeys kc (off 0 kp) (off 1 kw) (off 2 kb) (off 3 kl)
    where !stm | moving p == White = 0
               | otherwise         = 1 :: Int
          !kc = 4 * tabSize + stm
          !wh | moving p == White = me p
              | otherwise         = yo p
          !bl = occup p `xor` wh
          off t k = t * tabSize + (stm `unsafeShiftL` keyBits) + k
          fin h = fromIntegral ((h * 0xC2B2AE3D27D4EB4F) `unsafeShiftR` (64 - keyBits)) :: Int
          !kp = fin $ mix (mix 0x1234567 (pawns p .&. wh)) (pawns p .&. bl)
          pcs c = mix (mix (mix (mix (mix 0x1234567 (knights p .&. c)) (bishops p .&. c)) (rooks p .&. c)) (queens p .&. c))
                      (kings p .&. c)
          !kw = fin $ pcs wh
          !kb = fin $ pcs bl
          !to = toSquare m
          !tb = 1 `unsafeShiftL` to
          !typ | pawns p   .&. tb /= 0 = 0
               | knights p .&. tb /= 0 = 1
               | bishops p .&. tb /= 0 = 2
               | rooks p   .&. tb /= 0 = 3
               | queens p  .&. tb /= 0 = 4
               | otherwise             = 5
          !kl | m == Move 0 = 1000
              | otherwise   = to * 7 + typ

{-# INLINE mix #-}
mix :: Word64 -> Word64 -> Word64
mix !h !b = x * 0x9E3779B97F4A7C15 `xor` (x `unsafeShiftR` 29)
    where !x = h `xor` b

-- The sum of the entries (score units * 256)
readCorr :: CorrTab -> CorrKeys -> IO Int
readCorr (CorrTab t) (CorrKeys c p w b l)
    | c < 0     = return 0
    | p < 0     = rd c
    | otherwise = do
        !vc <- rd c
        !vp <- rd p
        !vw <- rd w
        !vb <- rd b
        !vl <- rd l
        return $! vc + vp + vw + vb + vl
    where rd i = fromIntegral <$> peekElemOff t i :: IO Int

-- The result of a node of remaining depth d was at least err over (err > 0) or under (err < 0) the static
-- score, 0: no contradiction
updCorr :: CorrTab -> CorrKeys -> Int -> Int -> IO ()
updCorr (CorrTab t) (CorrKeys c p w b l) !d !err
    | c < 0     = return ()
    | p < 0     = upd wd c
    | otherwise = upd wd c >> upd wf p >> upd wf w >> upd wf b >> upd wf l
    where !wd = min 16 (d + 1)
          !wf = 4 * wd
          !e  = max (-1024) (min 1024 err) * 256
          upd :: Int -> Int -> IO ()
          upd !r !i = do
              v <- fromIntegral <$> peekElemOff t i
              pokeElemOff t i $! fromIntegral (v + ((e - v) * r) `unsafeShiftR` 8 :: Int)
