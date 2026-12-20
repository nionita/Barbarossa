{-# LANGUAGE BangPatterns #-}

-- The ring eval (design: Eval/RING-EVAL-DESIGN.md; features: hv_feat.py sets ring, ring2, ring3, BarbarossaTuning;
-- finding 86 of history/TUNING-HISTORY.md): the pieces and their attacks counted on distance rings around the own
-- king, the enemy king, the centre and by relative rank, passed pawns (by rank, king distance, path, number and the
-- opponent's pieces), products of the attacks next to the enemy king, and pawn structure as cells around every pawn.
-- Linear in the weights (Eval.RingWeights): the pass adds the weight of every occupied and every attacked square,
-- the counts are only kept for the products and the buckets. Mid and end are packed into one Int (as pstPack):
-- mid * 2^32 + end, unpacked at the end. Mine minus yours, in 1/8 cp.
module Eval.Ring (
    ringTerm, ringPawnTerms, ringLevel
) where

import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed
import Data.Bits
import Data.Int (Int32)

import Struct.Struct
import Struct.MidEnd
import Moves.Core
import Eval.RingWeights

-- Packed weight tables
pk :: (Int, Int) -> Int
pk (m, e) = m * 4294967296 + e

mkPk :: [(Int, Int)] -> UArray Int Int
mkPk xs = listArray (0, length xs - 1) (map pk xs)

unpack :: Int -> MidEnd
unpack x = MidEnd ((x - e) `unsafeShiftR` 32) e
    where e = fromIntegral (fromIntegral x :: Int32)

attR, attO, attX, occO, occX, zn, zq, zs, pr, po, px, kq, kd :: UArray Int Int
attR = mkPk ringAttR
attO = mkPk ringAttO
attX = mkPk ringAttX
occO = mkPk ringOccO
occX = mkPk ringOccX
zn   = mkPk ringZn
zq   = mkPk ringZq
zs   = mkPk ringZs
pr   = mkPk ringPr
po   = mkPk ringPo
px   = mkPk ringPx
kq   = mkPk ringKq
kd   = mkPk ringKd

pc, bw, pq, pcf, pm, ps, pout :: UArray Int Int
pc   = mkPk ringPc
bw   = mkPk ringBw
pq   = mkPk ringPq
pcf  = mkPk ringPcf
pm   = mkPk ringPm
ps   = mkPk ringPs
pout = mkPk ringPout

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

bbOf :: (Int -> Bool) -> BBoard
bbOf f = foldr (.|.) 0 [ bit s | s <- [0 .. 63], f s ]

-- Squares at distance 1, 2 and up to 1 (with the king's square) of a square (board coordinates)
ringMask :: (Int -> Bool) -> UArray Int BBoard
ringMask f = listArray (0, 63) [ bbOf (f . cheb k) | k <- [0 .. 63] ]

ring1, ring2, ring01 :: UArray Int BBoard
ring1  = ringMask (== 1)
ring2  = ringMask (== 2)
ring01 = ringMask (<= 1)

-- Masks around a pawn (board coordinates), index c * 64 + s, c = 0 white, 1 black: the predicate gets the
-- relative rank difference of a square (positive = ahead in the pawn's direction) and its file distance
pawnMask :: (Int -> Int -> Bool) -> UArray Int BBoard
pawnMask f = listArray (0, 127) [ bbOf (\q -> f (rel c (q `unsafeShiftR` 3) - rel c (s `unsafeShiftR` 3))
                                               (abs ((q .&. 7) - (s .&. 7))))
                                | c <- [0, 1 :: Int], s <- [0 .. 63] ]
    where rel c r = if c == 0 then r else 7 - r

fileAhead, fileBehind, adjAll, adjBehind1, adjSame, adjAhead1, adjAhead, adjSup, pasNb, stopSq :: UArray Int BBoard
fileAhead  = pawnMask (\d f -> f == 0 && d > 0)
fileBehind = pawnMask (\d f -> f == 0 && d < 0)
adjAll     = pawnMask (\_ f -> f == 1)
adjBehind1 = pawnMask (\d f -> f == 1 && d == -1)
adjSame    = pawnMask (\d f -> f == 1 && d == 0)
adjAhead1  = pawnMask (\d f -> f == 1 && d == 1)
adjAhead   = pawnMask (\d f -> f == 1 && d > 0)
adjSup     = pawnMask (\d f -> f == 1 && d <= 0)
pasNb      = pawnMask (\d f -> f == 1 && abs d <= 1)
stopSq     = pawnMask (\d f -> f == 0 && d == 1)

-- Rank class of a relative rank (0 .. 7): ranks 2-3, 4, 5, 6-7
rankClass :: Int -> Int
rankClass r | r <= 2    = 0
            | r == 3    = 1
            | r == 4    = 2
            | otherwise = 3

------ Pawn structure (pawns only: for the pawn hash) ------

-- The pawn cells of one side, packed: own pawns, enemy pawns, enemy pawn attacks, own passers, colour index
pawnSide :: BBoard -> BBoard -> BBoard -> BBoard -> Int -> Int
pawnSide !own !enp !enpatt !pas !ci = go own 0
    where go !b !acc
              | b == 0    = acc
              | otherwise = go (b .&. (b - 1)) (acc + cells + bwv)
              where s   = countTrailingZeros b
                    i   = ci * 64 + s
                    rr  = if ci == 0 then s `unsafeShiftR` 3 else 7 - (s `unsafeShiftR` 3)
                    rc  = rankClass rr
                    cnt k m = let v = min 2 (popCount m)
                              in if v == 0 then 0 else pc `unsafeAt` ((k * 2 + v - 1) * 4 + rc)
                    sup = own .&. adjSup `unsafeAt` i
                    cells = cnt 0 (own .&. fileAhead `unsafeAt` i)
                          + cnt 1 (own .&. fileBehind `unsafeAt` i)
                          + cnt 2 (enp .&. fileAhead `unsafeAt` i)
                          + cnt 3 (enp .&. stopSq `unsafeAt` i)
                          + cnt 4 (own .&. adjBehind1 `unsafeAt` i)
                          + cnt 5 (own .&. adjSame `unsafeAt` i)
                          + cnt 6 (own .&. adjAhead1 `unsafeAt` i)
                          + cnt 7 (own .&. adjAll `unsafeAt` i)
                          + cnt 8 sup
                          + cnt 9 (enp .&. adjAhead `unsafeAt` i)
                          + cnt 10 (enp .&. adjAhead1 `unsafeAt` i)
                    bwv | sup == 0 && stopSq `unsafeAt` i .&. enpatt /= 0 && not (testBit pas s) = bw `unsafeAt` rc
                        | otherwise = 0

-- The pawn structure part, mine minus yours (depends only on the pawns and the side to move)
ringPawnTerms :: MyPos -> MidEnd
ringPawnTerms p = unpack (mv - yv)
    where !myp  = pawns p .&. me p
          !yop  = pawns p .&. yo p
          !white = moving p == White
          (!wp, !bp) | white     = (myp, yop)
                     | otherwise = (yop, myp)
          !wv   = pawnSide wp bp (pawnBlackAttacks bp) (passed p .&. wp) 0
          !bv   = pawnSide bp wp (pawnWhiteAttacks wp) (passed p .&. bp) 1
          (!mv, !yv) | white     = (wv, bv)
                     | otherwise = (bv, wv)

------ The ring pass ------

-- Sum of one piece type: packed weights, attacks on the enemy king's rings 1 and 2, pieces touching its zone
data TS = TS !Int !Int !Int !Int

-- The pieces of type t (0 .. 5 = P N B R Q K) of a side: occupancy and attack weights
-- No bang patterns on the bindings of a loop step: they are forced before the guard, also when the bitboard is
-- empty (square 64: the knight and king tables are read out of bounds)
typeSum :: Int -> Bool -> BBoard -> Int -> Int -> Int -> BBoard -> BBoard -> BBoard -> BBoard -> TS
typeSum !t !white !occ !fl !rowO !rowX !r1 !r2 !z0 = go
    where go !bb = goP bb 0 0 0 0
          goP !b !w !a1 !a2 !nz
              | b == 0    = TS w a1 a2 nz
              | otherwise = goP (b .&. (b - 1)) (w + ow + sqSum att 0) (a1 + popCount (att .&. r1))
                                (a2 + popCount (att .&. r2)) (nz + zt)
              where sq = countTrailingZeros b
                    v  = sq `xor` fl
                    att = attacks sq
                    ow | t == 5    = 0
                       | otherwise = occO `unsafeAt` (t * 16 + cellO `unsafeAt` (rowO + v))
                                   + occX `unsafeAt` (t * 16 + cellX `unsafeAt` (rowX + v))
                    zt  | t >= 1 && t <= 4 && att .&. z0 /= 0 = 1
                        | otherwise                          = 0
          sqSum !a !w
              | a == 0    = w
              | otherwise = sqSum (a .&. (a - 1)) (w + aw)
              where s  = countTrailingZeros a
                    v  = s `xor` fl
                    aw = attR `unsafeAt` (t * 64 + v)
                       + attO `unsafeAt` (t * 16 + cellO `unsafeAt` (rowO + v))
                       + attX `unsafeAt` (t * 16 + cellX `unsafeAt` (rowX + v))
          attacks sq = case t of
                           0 | white     -> pawnWhiteAttacks (bit sq)
                             | otherwise -> pawnBlackAttacks (bit sq)
                           1 -> nAttacs sq
                           2 -> bAttacs occ sq
                           3 -> rAttacs occ sq
                           4 -> qAttacs occ sq
                           _ -> kAttacs sq

-- Passers: packed weights and the numbers by rank class
data PS = PS !Int !Int !Int !Int !Int

-- The ring eval of one side (the side to move or the other), packed
{-# INLINE ringSide #-}
ringSide :: Bool -> MyPos -> Int
ringSide = ringSideLv 9

-- lv (bench only): 0 the pass over the pieces, 1 + king zone, 2 + passers, 3 + products
-- NOINLINE, and the passers and products in functions of their own: inlined, GHC copied their loops into
-- every branch of the conditions around them (side, the opponent's pieces, tempo), 19 MB of code
{-# NOINLINE ringSideLv #-}
ringSideLv :: Int -> Bool -> MyPos -> Int
ringSideLv !lv !mv !p = wP + wN + wB + wR + wQ + wK + zw + pw + qw
    where !own | mv        = me p
               | otherwise = yo p
          !opp = occup p `xor` own
          !white = (moving p == White) == mv
          !ci  | white     = 0
               | otherwise = 1 :: Int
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
          !(TS wP aP1 aP2 _ ) = typeSum 0 white occ fl rowO rowX r1 r2 z0 (pawns p .&. own)
          !(TS wN aN1 aN2 zN) = typeSum 1 white occ fl rowO rowX r1 r2 z0 (knights p .&. own)
          !(TS wB aB1 aB2 zB) = typeSum 2 white occ fl rowO rowX r1 r2 z0 (bishops p .&. own)
          !(TS wR aR1 aR2 zR) = typeSum 3 white occ fl rowO rowX r1 r2 z0 (rooks p .&. own)
          !(TS wQ aQ1 aQ2 zQ) = typeSum 4 white occ fl rowO rowX r1 r2 z0 (queens p .&. own)
          !(TS wK _   _   _ ) = typeSum 5 white occ fl rowO rowX r1 r2 z0 (kings p .&. own)
          !ownAtt | mv        = myAttacs p
                  | otherwise = yoAttacs p
          !oppAtt | mv        = yoAttacs p
                  | otherwise = myAttacs p
          -- King zone buckets
          !zw | lv < 1    = 0
              | otherwise = zoneSum p mv (zN + zB + zR + zQ) (queens p .&. own /= 0) r1 ownAtt
          -- Passed pawns
          !pas = passed p .&. own
          !pw | lv < 2 || pas == 0 = 0
              | otherwise = passers p pas own opp ownAtt oppAtt ci fl kov kxv (1 - fromEnum mv)
          -- King attack products
          !qw | lv < 3    = 0
              | otherwise = products p opp (r1 .|. r2) aP1 aN1 aB1 aR1 aQ1 aP2 aN2 aB2 aR2 aQ2

-- King zone: pieces touching the zone, with the queen, safe squares next to the enemy king
{-# NOINLINE zoneSum #-}
zoneSum :: MyPos -> Bool -> Int -> Bool -> BBoard -> BBoard -> Int
zoneSum !p !mv !nz !hasQ !r1 !ownAtt = zn `unsafeAt` natt + qv + zs `unsafeAt` safe
    where !natt = min 4 nz
          !qv | hasQ      = zq `unsafeAt` natt
              | otherwise = 0
          !oppNK | mv        = yoPAttacs p .|. yoNAttacs p .|. yoBAttacs p .|. yoRAttacs p .|. yoQAttacs p
                 | otherwise = myPAttacs p .|. myNAttacs p .|. myBAttacs p .|. myRAttacs p .|. myQAttacs p
          !safe = min 5 $ popCount (r1 .&. ownAtt .&. complement oppNK)

-- The passers of a side: each by rank, king distances, the opponent's pieces, stop square and path, square
-- rule; then the products of their numbers by class, connected pairs, far apart
{-# NOINLINE passers #-}
passers :: MyPos -> BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Int -> Int -> Int -> Int -> Int -> Int
passers !p !pas !own !opp !ownAtt !oppAtt !ci !fl !kov !kxv !tempo
    = case pasSum pas 0 0 0 0 0 of
          PS w n0 n1 n2 n3 -> w + multi n0 n1 n2 n3
    where !mb | queens p .&. opp /= 0 = 4
              | otherwise = let mat = 3 * popCount ((knights p .|. bishops p) .&. opp)
                                    + 5 * popCount (rooks p .&. opp)
                            in if mat == 0 then 0 else if mat <= 3 then 1 else if mat <= 6 then 2 else 3 :: Int
          !blk = opp .|. oppAtt
          !outw | mb == 0   = pout `unsafeAt` 0 + pout `unsafeAt` 1
                | otherwise = pout `unsafeAt` 0
          pasSum :: BBoard -> Int -> Int -> Int -> Int -> Int -> PS
          pasSum !b !w !m0 !m1 !m2 !m3
              | b == 0    = PS w m0 m1 m2 m3
              | otherwise = let s   = countTrailingZeros b
                                b'  = b .&. (b - 1)
                                v   = s `xor` fl
                                r   = v `unsafeShiftR` 3
                                rc  = rankClass r
                                w'  = w + passer s v r rc
                            in case rc of
                                   0 -> pasSum b' w' (m0 + 1) m1 m2 m3
                                   1 -> pasSum b' w' m0 (m1 + 1) m2 m3
                                   2 -> pasSum b' w' m0 m1 (m2 + 1) m3
                                   _ -> pasSum b' w' m0 m1 m2 (m3 + 1)
          passer :: Int -> Int -> Int -> Int -> Int
          passer !s !v !r !rc = base + on (own .&. sb) 0 + on (opp .&. sb) 1 + on (oppAtt .&. sb) 2
                                     + on (ownAtt .&. sb) 3 + on (opp .&. beyond) 4 + on (oppAtt .&. beyond) 5
                                     + free + out
              where !i    = ci * 64 + s
                    !sb   = stopSq `unsafeAt` i
                    !path = fileAhead `unsafeAt` i
                    !beyond = path .&. complement sb
                    !st   = v + 8
                    !base = pr `unsafeAt` r + po `unsafeAt` (r * 6 + min 5 (cheb kov st))
                          + px `unsafeAt` (r * 6 + min 5 (cheb kxv st)) + pm `unsafeAt` (rc * 5 + mb)
                    on m x | m /= 0    = ps `unsafeAt` (x * 4 + rc)
                           | otherwise = 0
                    !free | blk .&. path == 0 = ps `unsafeAt` (24 + rc)
                          | otherwise         = 0
                    !moves | r > 1     = 7 - r
                           | otherwise = 5
                    !out | cheb kxv (56 + (v .&. 7)) - tempo > moves = outw
                         | otherwise                                 = 0
          multi :: Int -> Int -> Int -> Int -> Int
          multi !n0 !n1 !n2 !n3
              = pq `unsafeAt` 0 * n0 * n0 + pq `unsafeAt` 1 * n0 * n1 + pq `unsafeAt` 2 * n0 * n2
              + pq `unsafeAt` 3 * n0 * n3 + pq `unsafeAt` 5 * n1 * n1 + pq `unsafeAt` 6 * n1 * n2
              + pq `unsafeAt` 7 * n1 * n3 + pq `unsafeAt` 10 * n2 * n2 + pq `unsafeAt` 11 * n2 * n3
              + pq `unsafeAt` 15 * n3 * n3
              + pcf `unsafeAt` 0 * (conSum pas 0 `unsafeShiftR` 1) + far
          conSum :: BBoard -> Int -> Int
          conSum !b !k
              | b == 0    = k
              | otherwise = conSum (b .&. (b - 1))
                                   (k + popCount (pas .&. pasNb `unsafeAt` (ci * 64 + countTrailingZeros b)))
          !fset = fileSet pas
          far | popCount pas >= 2 && (63 - countLeadingZeros fset) - countTrailingZeros fset >= 3 = pcf `unsafeAt` 1
              | otherwise = 0

-- King attack products: attacks of the types on rings 1 (a*1) and 2 (a*2) of the enemy king, products of
-- pairs (kq) and with the defender's pieces near its king (kd)
{-# NOINLINE products #-}
products :: MyPos -> BBoard -> BBoard -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
products !p !opp !near !aP1 !aN1 !aB1 !aR1 !aQ1 !aP2 !aN2 !aB2 !aR2 !aQ2
    = prodSum 0 0 0 + kdSum 0 0 0
    where aAt :: Int -> Int
          aAt i = case i of
                      0 -> aP1
                      1 -> aN1
                      2 -> aB1
                      3 -> aR1
                      4 -> aQ1
                      5 -> aP2
                      6 -> aN2
                      7 -> aB2
                      8 -> aR2
                      _ -> aQ2
          !nd = near .&. opp
          !dP = popCount (nd .&. pawns p)
          !dN = popCount (nd .&. knights p)
          !dB = popCount (nd .&. bishops p)
          !dR = popCount (nd .&. rooks p)
          !dQ = popCount (nd .&. queens p)
          ddAt :: Int -> Int
          ddAt u = case u of
                       0 -> dP
                       1 -> dN
                       2 -> dB
                       3 -> dR
                       _ -> dQ
          prodSum :: Int -> Int -> Int -> Int
          prodSum !i !j !w
              | i >= 10   = w
              | j >= 10   = prodSum (i + 1) (i + 1) w
              | x == 0    = prodSum (i + 1) (i + 1) w
              | otherwise = prodSum i (j + 1) (w + kq `unsafeAt` (i * 10 + j) * x * aAt j)
              where x = aAt i
          kdSum :: Int -> Int -> Int -> Int
          kdSum !t !u !w
              | t >= 5    = w
              | u >= 5    = kdSum (t + 1) 0 w
              | y == 0    = kdSum (t + 1) 0 w
              | otherwise = kdSum t (u + 1) (w + kd `unsafeAt` (t * 5 + u) * y * ddAt u)
              where y = aAt t + aAt (t + 5)

-- The files (bits 0 .. 7) which hold a square of the bitboard
fileSet :: BBoard -> BBoard
fileSet b = b3 .&. 0xFF
    where b1 = b .|. (b `unsafeShiftR` 32)
          b2 = b1 .|. (b1 `unsafeShiftR` 16)
          b3 = b2 .|. (b2 `unsafeShiftR` 8)

-- Bench only: the ring pass up to a level (see ringSideLv)
{-# NOINLINE ringLevel #-}
ringLevel :: Int -> MyPos -> Int
ringLevel lv p = ringSideLv lv True p - ringSideLv lv False p

-- The ring eval (without the pawn structure, see ringPawnTerms), mine minus yours, added to the accumulator
ringTerm :: MyPos -> MidEnd -> MidEnd
ringTerm p (MidEnd m e) = MidEnd (m + rm) (e + re)
    where !(MidEnd rm re) = unpack (ringSide True p - ringSide False p)
