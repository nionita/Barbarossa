{-# LANGUAGE BangPatterns #-}

-- New terms on top of the ring eval (TUNING-HISTORY finding 87; reference: ringx.py of the ring fits and set chks of
-- hv_feat.py, BarbarossaTuning): safe checks, pins to the king, discovered checks. The x-ray squares are counted in the
-- pass over the sliders (Eval.Ring.typeSum), which has their attacks. Knight forks and the lines to queens and rooks
-- were built, too (commits before this form): they gain less than their time costs
-- The attack maps are those of the position (pseudo attacks with the full occupancy: pinned pieces count, no x-rays)
-- Weights: ringXs of Eval.RingWeights, packed as in Eval.Ring, index: 0 piece types with a safe check, 1 safe check
-- squares of the mover, 2 .. 5 own N B R Q pinned to the king, 6 discovered check, 7 .. 9 x-ray squares of B R Q
module Eval.RingX (
    xsw, safeCheckSum, kingLines
) where

import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed
import Data.Bits

import Struct.Struct
import Moves.Core
import Eval.RingWeights (ringXs)

xsw :: UArray Int Int
xsw = listArray (0, length ringXs - 1) [ m * 4294967296 + e | (m, e) <- ringXs ]

-- Safe checks of a side (mover or not) on the king square of the other: the number of piece types with a safe check
-- square (empty, not attacked by the other side) and, for the mover only, the number of these squares over the types
{-# NOINLINE safeCheckSum #-}
safeCheckSum :: Bool -> MyPos -> Square -> Int
safeCheckSum !mv !p !kx
    | mv        = sums (yoAttacs p) (myNAttacs p) (myBAttacs p) (myRAttacs p) (myQAttacs p)
    | otherwise = sums (myAttacs p) (yoNAttacs p) (yoBAttacs p) (yoRAttacs p) (yoQAttacs p)
    where sums !oatt !aN !aB !aR !aQ
              | mv        = xsw `unsafeAt` 0 * nt + xsw `unsafeAt` 1 * (popCount cN + popCount cB + popCount cR + popCount cQ)
              | otherwise = xsw `unsafeAt` 0 * nt
              where !occ  = occup p
                    !safe = complement (occ .|. oatt)
                    !kb   = bAttacs occ kx
                    !kr   = rAttacs occ kx
                    !cN   = aN .&. nAttacs kx .&. safe
                    !cB   = aB .&. kb .&. safe
                    !cR   = aR .&. kr .&. safe
                    !cQ   = aQ .&. (kb .|. kr) .&. safe
                    !nt   = one cN + one cB + one cR + one cQ
          one b = fromIntegral ((b .|. negate b) `unsafeShiftR` 63) :: Int

-- One piece alone between a slider of a side and the enemy king: an own piece (no pawn, no king) = a discovered check; an enemy
-- knight, bishop, rook or queen = pinned: counted for the other side, so negative here
{-# NOINLINE kingLines #-}
kingLines :: MyPos -> BBoard -> Square -> Int
kingLines !p !own !kx = go 0 ((rLinesArr `unsafeAt` kx .&. (rooks p .|. queens p)
                               .|. bLinesArr `unsafeAt` kx .&. (bishops p .|. queens p)) .&. own)
    where !occ = occup p
          !row = kx * 64
          go !w !cs
              | cs == 0 = w
              | m == 0 || m .&. (m - 1) /= 0 || m .&. (pawns p .|. kings p) /= 0 = go w cs'
              | m .&. own /= 0 = go (w + xsw `unsafeAt` 6) cs'
              | otherwise      = go (w - pinW m) cs'
              where !cs' = cs .&. (cs - 1)
                    !m   = betwArr `unsafeAt` (row + countTrailingZeros cs) .&. occ
          pinW !m
              | m .&. knights p /= 0 = xsw `unsafeAt` 2
              | m .&. bishops p /= 0 = xsw `unsafeAt` 3
              | m .&. rooks p /= 0   = xsw `unsafeAt` 4
              | otherwise            = xsw `unsafeAt` 5

-- The lines of a square on the empty board, of the rook and of the bishop
rLinesArr, bLinesArr :: UArray Int BBoard
rLinesArr = listArray (0, 63) [ rAttacs 0 sq | sq <- [0 .. 63] ]
bLinesArr = listArray (0, 63) [ bAttacs 0 sq | sq <- [0 .. 63] ]

-- The squares strictly between two squares on a line (else empty), index a * 64 + b, 32 KB
betwArr :: UArray Int BBoard
betwArr = listArray (0, 4095) [ betw a b | a <- [0 .. 63], b <- [0 .. 63] ]
    where betw a b | a /= b && rAttacs 0 a .&. bit b /= 0 = rAttacs (bit b) a .&. rAttacs (bit a) b
                   | a /= b && bAttacs 0 a .&. bit b /= 0 = bAttacs (bit b) a .&. bAttacs (bit a) b
                   | otherwise                            = 0
