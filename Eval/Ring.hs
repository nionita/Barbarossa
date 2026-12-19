{-# LANGUAGE BangPatterns #-}

-- The ring eval (design: Eval/RING-EVAL-DESIGN.md; features: hv_feat.py sets ring and ring2, BarbarossaTuning;
-- finding 86 of history/TUNING-HISTORY.md): the pieces and their attacks counted on distance rings around the own
-- king, the enemy king, the centre and by relative rank, passed pawns by rank and king distance, products of the
-- attacks next to the enemy king. Linear in the weights (Eval.RingWeights): the pass adds the weight of every
-- occupied and every attacked square, the counts are only kept for the products and the zone buckets.
-- Mine minus yours, in 1/8 cp, mid and end.
module Eval.Ring (
    ringTerm
) where

import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed
import Data.Bits

import Struct.Struct
import Struct.MidEnd
import Moves.Core
import Eval.RingWeights

-- Weight tables, mid and end apart
mkMid, mkEnd :: [(Int, Int)] -> UArray Int Int
mkMid xs = listArray (0, length xs - 1) (map fst xs)
mkEnd xs = listArray (0, length xs - 1) (map snd xs)

attRM, attRE, attOM, attOE, attXM, attXE, occOM, occOE, occXM, occXE :: UArray Int Int
attRM = mkMid ringAttR
attRE = mkEnd ringAttR
attOM = mkMid ringAttO
attOE = mkEnd ringAttO
attXM = mkMid ringAttX
attXE = mkEnd ringAttX
occOM = mkMid ringOccO
occOE = mkEnd ringOccO
occXM = mkMid ringOccX
occXE = mkEnd ringOccX

znM, znE, zqM, zqE, zsM, zsE, prM, prE, poM, poE, pxM, pxE, kqM, kqE, kdM, kdE :: UArray Int Int
znM = mkMid ringZn
znE = mkEnd ringZn
zqM = mkMid ringZq
zqE = mkEnd ringZq
zsM = mkMid ringZs
zsE = mkEnd ringZs
prM = mkMid ringPr
prE = mkEnd ringPr
poM = mkMid ringPo
poE = mkEnd ringPo
pxM = mkMid ringPx
pxE = mkEnd ringPx
kqM = mkMid ringKq
kqE = mkEnd ringKq
kdM = mkMid ringKd
kdE = mkEnd ringKd

cheb :: Int -> Int -> Int
cheb a b = max (abs ((a .&. 7) - (b .&. 7))) (abs ((a `unsafeShiftR` 3) - (b `unsafeShiftR` 3)))

-- Cell of square s around a king on k (own view), index k * 64 + s: 0 = the king's square, else
-- 1 + 3 * (ring group - 1) + sector, ring groups 1, 2, 3, 4, 5+, sectors front, side, behind; front is the
-- higher rank for the own king (sg 1), the lower rank for the enemy king (sg -1, seen by its owner)
cellTab :: Int -> UArray Int Int
cellTab sg = listArray (0, 4095) [ cellOf k s | k <- [0 .. 63], s <- [0 .. 63] ]
    where cellOf k s
              | d == 0    = 0
              | otherwise = 1 + 3 * (min d 5 - 1) + sec
              where d  = cheb k s
                    dy = ((s `unsafeShiftR` 3) - (k `unsafeShiftR` 3)) * sg
                    sec | dy > 0    = 0
                        | dy == 0   = 1
                        | otherwise = 2

cellO, cellX :: UArray Int Int
cellO = cellTab 1
cellX = cellTab (-1)

-- Squares at distance 1, 2 and up to 1 (with the king's square) of a square (board coordinates)
ringMask :: (Int -> Bool) -> UArray Int BBoard
ringMask f = listArray (0, 63) [ foldr (.|.) 0 [ bit s | s <- [0 .. 63], f (cheb k s) ] | k <- [0 .. 63] ]

ring1, ring2, ring01 :: UArray Int BBoard
ring1  = ringMask (== 1)
ring2  = ringMask (== 2)
ring01 = ringMask (<= 1)

-- Sum of one piece type: mid, end, attacks on the enemy king's rings 1 and 2, pieces touching its zone
data TS = TS !Int !Int !Int !Int !Int

-- The pieces of type t (0 .. 5 = P N B R Q K) of a side: occupancy and attack weights
-- No bang patterns on the bindings of a loop step: they are forced before the guard, also when the bitboard is
-- empty (square 64: the knight and king tables are read out of bounds)
typeSum :: Int -> Bool -> BBoard -> Int -> Int -> Int -> BBoard -> BBoard -> BBoard -> BBoard -> TS
typeSum !t !white !occ !fl !rowO !rowX !r1 !r2 !z0 = go
    where go !bb = goP bb 0 0 0 0 0
          goP !b !m !e !a1 !a2 !nz
              | b == 0    = TS m e a1 a2 nz
              | otherwise = goP (b .&. (b - 1)) (m + om + sm) (e + oe + se) (a1 + popCount (att .&. r1))
                                (a2 + popCount (att .&. r2)) (nz + zt)
              where sq = countTrailingZeros b
                    v  = sq `xor` fl
                    att = attacks sq
                    (om, oe)
                        | t == 5    = (0, 0)
                        | otherwise = let co = t * 16 + cellO `unsafeAt` (rowO + v)
                                          cx = t * 16 + cellX `unsafeAt` (rowX + v)
                                      in (occOM `unsafeAt` co + occXM `unsafeAt` cx,
                                          occOE `unsafeAt` co + occXE `unsafeAt` cx)
                    zt  | t >= 1 && t <= 4 && att .&. z0 /= 0 = 1
                        | otherwise                          = 0
                    SQ sm se = sqSum att 0 0
          sqSum !a !m !e
              | a == 0    = SQ m e
              | otherwise = sqSum (a .&. (a - 1)) (m + rm) (e + re)
              where s  = countTrailingZeros a
                    v  = s `xor` fl
                    ir = t * 64 + v
                    io = t * 16 + cellO `unsafeAt` (rowO + v)
                    ix = t * 16 + cellX `unsafeAt` (rowX + v)
                    rm = attRM `unsafeAt` ir + attOM `unsafeAt` io + attXM `unsafeAt` ix
                    re = attRE `unsafeAt` ir + attOE `unsafeAt` io + attXE `unsafeAt` ix
          attacks sq = case t of
                           0 | white     -> pawnWhiteAttacks (bit sq)
                             | otherwise -> pawnBlackAttacks (bit sq)
                           1 -> nAttacs sq
                           2 -> bAttacs occ sq
                           3 -> rAttacs occ sq
                           4 -> qAttacs occ sq
                           _ -> kAttacs sq

data SQ = SQ !Int !Int

data RS = RS !Int !Int

-- The ring eval of one side (the side to move or the other)
ringSide :: Bool -> MyPos -> RS
ringSide mv p = RS (mP + mN + mB + mR + mQ + mK + zm + pm + qm) (eP + eN + eB + eR + eQ + eK + ze + pe + qe)
    where (!own, !opp, !c) | mv        = (me p, yo p, moving p)
                           | otherwise = (yo p, me p, other (moving p))
          !white = c == White
          !fl  | white     = 0
               | otherwise = 56
          !ko  = countTrailingZeros (kings p .&. own)
          !kx  = countTrailingZeros (kings p .&. opp)
          !kov = ko `xor` fl
          !kxv = kx `xor` fl
          !rowO = kov * 64
          !rowX = kxv * 64
          !occ = occup p
          !r1  = ring1 `unsafeAt` kx
          !r2  = ring2 `unsafeAt` kx
          !z0  = ring01 `unsafeAt` kx
          ts t bb = typeSum t white occ fl rowO rowX r1 r2 z0 (bb .&. own)
          !(TS mP eP aP1 aP2 _  ) = ts 0 (pawns p)
          !(TS mN eN aN1 aN2 zN) = ts 1 (knights p)
          !(TS mB eB aB1 aB2 zB) = ts 2 (bishops p)
          !(TS mR eR aR1 aR2 zR) = ts 3 (rooks p)
          !(TS mQ eQ aQ1 aQ2 zQ) = ts 4 (queens p)
          !(TS mK eK _   _   _ ) = ts 5 (kings p)
          -- King zone buckets
          !natt = min 4 (zN + zB + zR + zQ)
          !hasQ = queens p .&. own /= 0
          (!ownAtt, !oppNK)
              | mv        = (myAttacs p, yoPAttacs p .|. yoNAttacs p .|. yoBAttacs p .|. yoRAttacs p .|. yoQAttacs p)
              | otherwise = (yoAttacs p, myPAttacs p .|. myNAttacs p .|. myBAttacs p .|. myRAttacs p .|. myQAttacs p)
          !safe = min 5 $ popCount (r1 .&. ownAtt .&. complement oppNK)
          !zm = znM `unsafeAt` natt + (if hasQ then zqM `unsafeAt` natt else 0) + zsM `unsafeAt` safe
          !ze = znE `unsafeAt` natt + (if hasQ then zqE `unsafeAt` natt else 0) + zsE `unsafeAt` safe
          -- Passed pawns
          !(SQ pm pe) = pasSum (passed p .&. own) 0 0
          pasSum !b !m !e
              | b == 0    = SQ m e
              | otherwise = pasSum (b .&. (b - 1)) (m + prM `unsafeAt` r + poM `unsafeAt` io + pxM `unsafeAt` ix)
                                                   (e + prE `unsafeAt` r + poE `unsafeAt` io + pxE `unsafeAt` ix)
              where v  = countTrailingZeros b `xor` fl
                    r  = v `unsafeShiftR` 3
                    st = v + 8
                    io = r * 6 + min 5 (cheb kov st)
                    ix = r * 6 + min 5 (cheb kxv st)
          -- King attack products
          av :: UArray Int Int
          av = listArray (0, 9) [aP1, aN1, aB1, aR1, aQ1, aP2, aN2, aB2, aR2, aQ2]
          !near = r1 .|. r2
          dd :: UArray Int Int
          dd = listArray (0, 4) [ popCount (bb .&. opp .&. near)
                                | bb <- [pawns p, knights p, bishops p, rooks p, queens p] ]
          !(SQ qm qe) = prodSum 0 0 0 0
          prodSum !i !j !m !e
              | i >= 10   = kdSum 0 0 m e
              | j >= 10   = prodSum (i + 1) (i + 1) m e
              | x == 0    = prodSum (i + 1) (i + 1) m e
              | otherwise = prodSum i (j + 1) (m + kqM `unsafeAt` k * xy) (e + kqE `unsafeAt` k * xy)
              where x  = av `unsafeAt` i
                    xy = x * av `unsafeAt` j
                    k  = i * 10 + j
          kdSum !t !u !m !e
              | t >= 5    = SQ m e
              | u >= 5    = kdSum (t + 1) 0 m e
              | otherwise = kdSum t (u + 1) (m + kdM `unsafeAt` k * y) (e + kdE `unsafeAt` k * y)
              where y = (av `unsafeAt` t + av `unsafeAt` (t + 5)) * dd `unsafeAt` u
                    k = t * 5 + u

-- The ring eval, mine minus yours, added to the accumulator
ringTerm :: MyPos -> MidEnd -> MidEnd
ringTerm p (MidEnd m e) = MidEnd (m + m1 - m2) (e + e1 - e2)
    where !(RS m1 e1) = ringSide True  p
          !(RS m2 e2) = ringSide False p
