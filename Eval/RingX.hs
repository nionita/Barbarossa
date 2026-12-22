{-# LANGUAGE BangPatterns #-}

-- New terms on top of the ring eval (TUNING-HISTORY finding 87; reference: ringx.py, sets chks, pind and fork of hv_feat.py,
-- BarbarossaTuning): safe checks, pins to the king and the queens, knight forks. The x-rays through own pieces are
-- counted in the pass over the sliders (Eval.Ring.typeSum), which has their attacks
-- The attack maps are those of the position (pseudo attacks with the full occupancy: pinned pieces count, no x-rays)
-- The helpers of the pins and forks are used by the HCE terms (Eval.Core), too
-- Weights: ringXs of Eval.RingWeights, packed as in Eval.Ring, index: 0 piece types with a safe check, 1 safe check
-- squares of the mover, 2 .. 5 own N B R Q pinned to the king, 6 pinned to a queen, 7 / 8 knight fork of the mover / the
-- other, 9 .. 11 x-ray squares of B R Q, 12 .. 14 enemy king, queen, rook behind an own piece
module Eval.RingX (
    xsw, safeCheckSum, pinSum, knightFork,
    pinsR, pinsB, queenPins, knightTwice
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

-- Pins of a side: own pieces (no pawns), its king square, enemy pieces: own knights, bishops, rooks, queens pinned to
-- the king by a slider; own knights, bishops, rooks pinned to an own queen by an enemy rook or bishop
{-# NOINLINE pinSum #-}
pinSum :: MyPos -> BBoard -> Square -> BBoard -> Int
pinSum !p !own !ko !opp = kr + kb + qp
    where !occ = occup p
          !er  = rooks p .&. opp
          !eb  = bishops p .&. opp
          !eq  = queens p .&. opp
          !oq  = queens p .&. own
          !mr  = (knights p .|. bishops p .|. rooks p) .&. own
          !pn  = mr .|. oq
          !kr | rLinesArr `unsafeAt` ko .&. (er .|. eq) == 0 = 0
              | otherwise = line rAttacs (er .|. eq)
          !kb | bLinesArr `unsafeAt` ko .&. (eb .|. eq) == 0 = 0
              | otherwise = line bAttacs (eb .|. eq)
          !qp | oq == 0   = 0
              | otherwise = xsw `unsafeAt` 6 * queenPins occ oq mr er eb
          {-# INLINE line #-}
          line att sl
              | a == 0    = 0
              | otherwise = go ((att (occ `xor` a) ko .&. complement a0) .&. sl) 0
              where !a0 = att occ ko
                    !a  = a0 .&. pn
                    -- by pinner: the pinned piece is the one of a on its line to the king
                    go !b !w
                        | b == 0    = w
                        | otherwise = go (b .&. (b - 1)) (w + pinW (att occ (countTrailingZeros b) .&. a))
          pinW !x
              | x .&. knights p /= 0 = xsw `unsafeAt` 2
              | x .&. bishops p /= 0 = xsw `unsafeAt` 3
              | x .&. rooks p /= 0   = xsw `unsafeAt` 4
              | otherwise            = xsw `unsafeAt` 5

-- A knight of a side can go to a safe square from which it attacks two valuable targets (nf of fork_side): king, queen,
-- rook, a minor not defended; safe: not attacked by an enemy pawn, and not attacked or defended by another own piece
{-# NOINLINE knightFork #-}
knightFork :: Bool -> MyPos -> BBoard -> BBoard -> Bool
knightFork !mv !p !own !opp
    | ons == 0  = False
    | mv        = fork (yoAttacs p) (yoPAttacs p) (myNAttacs p)
                       (myPAttacs p .|. myBAttacs p .|. myRAttacs p .|. myQAttacs p .|. myKAttacs p)
    | otherwise = fork (myAttacs p) (myPAttacs p) (yoNAttacs p)
                       (yoPAttacs p .|. yoBAttacs p .|. yoRAttacs p .|. yoQAttacs p .|. yoKAttacs p)
    where !ons = knights p .&. own
          fork !eatt !epa !onatt !nonn
              | val .&. (val - 1) == 0 || reach == 0 = False
              | otherwise                            = knightTwice val .&. reach /= 0
              where !val   = opp .&. (kings p .|. queens p .|. rooks p
                                      .|. ((knights p .|. bishops p) .&. complement eatt))
                    !reach = onatt .&. complement (own .|. epa) .&. (complement eatt .|. nonn .|. twice)
          twice | ons .&. (ons - 1) == 0 = 0
                | otherwise              = knightTwice ons

-- The lines of a square on the empty board, of the rook and of the bishop
rLinesArr, bLinesArr :: UArray Int BBoard
rLinesArr = listArray (0, 63) [ rAttacs 0 sq | sq <- [0 .. 63] ]
bLinesArr = listArray (0, 63) [ bAttacs 0 sq | sq <- [0 .. 63] ]

-- Pins on the rook (bishop) rays of a square: the first piece on the ray is one which can be pinned (pn), the
-- next one an enemy slider of the ray's kind (sl); counted by pinner (each pins one piece)
pinsR, pinsB :: BBoard -> Square -> BBoard -> BBoard -> Int
pinsR !occ !sq !pn !sl
    | rLinesArr `unsafeAt` sq .&. sl == 0 = 0
    | otherwise = let !a = rAttacs occ sq
                      !x = rAttacs (occ `less` (a .&. pn)) sq
                  in popCount ((x `less` a) .&. sl)
pinsB !occ !sq !pn !sl
    | bLinesArr `unsafeAt` sq .&. sl == 0 = 0
    | otherwise = let !a = bAttacs occ sq
                      !x = bAttacs (occ `less` (a .&. pn)) sq
                  in popCount ((x `less` a) .&. sl)

-- Pins to the queens: occupancy, own queens, own pieces which can be pinned, enemy rooks, enemy bishops
queenPins :: BBoard -> BBoard -> BBoard -> BBoard -> BBoard -> Int
queenPins !occ !qs !pn !er !eb = go qs 0
    where go !b !s
              | b == 0    = s
              | otherwise = let !q = firstOne b
                            in go (b .&. (b - 1)) (s + pinsR occ q pn er + pinsB occ q pn eb)

-- The squares attacked twice or more by knights on the squares of a bitboard, set-wise by the 8 knight
-- directions: two knights attack a square from two different directions
knightTwice :: BBoard -> BBoard
knightTwice !b = t8
    where !o1 = (b `less` fileH) `unsafeShiftL` 17
          !d2 = (b `less` fileA) `unsafeShiftL` 15
          !d3 = (b `less` (fileG .|. fileH)) `unsafeShiftL` 10
          !d4 = (b `less` (fileA .|. fileB)) `unsafeShiftL` 6
          !d5 = (b `less` fileA) `unsafeShiftR` 17
          !d6 = (b `less` fileH) `unsafeShiftR` 15
          !d7 = (b `less` (fileA .|. fileB)) `unsafeShiftR` 10
          !d8 = (b `less` (fileG .|. fileH)) `unsafeShiftR` 6
          !t2 = o1 .&. d2
          !o2 = o1 .|. d2
          !t3 = t2 .|. (o2 .&. d3)
          !o3 = o2 .|. d3
          !t4 = t3 .|. (o3 .&. d4)
          !o4 = o3 .|. d4
          !t5 = t4 .|. (o4 .&. d5)
          !o5 = o4 .|. d5
          !t6 = t5 .|. (o5 .&. d6)
          !o6 = o5 .|. d6
          !t7 = t6 .|. (o6 .&. d7)
          !o7 = o6 .|. d7
          !t8 = t7 .|. (o7 .&. d8)
