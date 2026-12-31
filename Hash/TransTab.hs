{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE EmptyDataDecls #-}
module Hash.TransTab (
    Cache, newCache, freeCache, resizeCache, readCache, writeCache, newGener, setReplRule,
    -- checkProp
    ) where

-- import Control.Applicative ((<$>))
import Data.Bits
import Data.Int
import Data.Word
import Foreign.Marshal.Array
import Foreign.Marshal.Alloc (free)
import Foreign.Storable
import Foreign.Ptr
-- import Test.QuickCheck hiding ((.&.))

import Struct.Struct

-- type Index = Int
type Mask = Word64

cacheLineSize :: Int
cacheLineSize = 64	-- this should be the size in bytes of a memory cache line on modern processors

-- The data type Cell and its Storable instance is declared only for alignement purposes
-- The operations in the cell are done on PCacheEn elements
data Cell

instance Storable Cell where
    sizeOf _    = cacheLineSize
    alignment _ = cacheLineSize
    peek _      = return undefined
    poke _ _    = return ()

data Cache
    = Cache {
          mem 	 :: Ptr Cell,	-- the cache line aligned byte array for the data
          lomask, mimask,
          zemask :: !Mask,	-- masks depending on the size (in entries) of the table
          gener  :: !Word64,	-- the generation of the current search
          repru  :: !Int	-- the replacement rule (parameter epTTRep, see scoreReplaceLow)
      }

data PCacheEn = PCacheEn { hi, lo :: {-# UNPACK #-} !Word64 }	-- a packed TT entry

pCacheEnSize :: Int
pCacheEnSize  = 2 * sizeOf (undefined :: Word64)	-- i.e. 16 bytes

instance Storable PCacheEn where
    sizeOf _    = pCacheEnSize
    alignment _ = alignment  (undefined :: Word64)
    {-# INLINE peek #-}
    peek p = let !q = castPtr p
             in do wh <- peek  q
                   wl <- peek (q `plusPtr` 8)
                   return PCacheEn { lo = wl, hi = wh `xor` mixLow wl }
    {-# INLINE poke #-}
    poke p (PCacheEn { lo = wl, hi = wh })
           = let !q = castPtr p
             in do poke  q             (wh `xor` mixLow wl)
                   poke (q `plusPtr` 8) wl

-- The table is shared by the search threads without locks. The 2 words of an entry are written one after the other, so
-- a reader can get the words of 2 different writes: a right key with the score of one and the depth and type of
-- the other. Therefore the high word is stored xor a mix of the low word: then the key of such a pair is wrong (but
-- for a chance of 2^-44 or less). The low word alone, without the multiplication, would not do: its move and
-- nodes bits lie over the bits of the high word which are not compared (score, unused), and 2 writes of the same
-- position, which often differ only there, would pass with a wrong score (THREADED-SEARCH.md, 3)
-- An empty entry (0, 0) stays (0, 0)
mixLow :: Word64 -> Word64
mixLow w = w * 0x9E3779B97F4A7C15
{-# INLINE mixLow #-}

{--
A packed cache entry consists of 2 Word64 parts (the order of the bit fields is fixed):
- word 1 (high) contains (ttbitlen is the number of bits to represent the table length in cells,
  i.e. for 2^18 cells, ttbitlen = 18):
	- part 1 of the ZKey: - the first (64 - ttbitlen - 2) higher bits of the ZKey
	- unused bits - variable length depending on number of tt entries (= ttbitlen - 16)
	- score - 16 bits
	- part 3 of the ZKey: the last 2 bits
- word 2 (low) contains (new):
	- generation - 8 bits
	- node type - 2 bit: exact = 2, lower = 1, upper = 0
	- depth -  6 bits
	- nodes - 32 bits
	- move  - 16 bits
It results that anyway the number of entries in the table must be at least 2^18
(i.e. 2^16 cells with 4 entries each), in which case the "unused bits" part is empty (0 bits).
Part 2 of the ZKey is the cell number where the entry resides.

These are fields of the word 1 and the masks that we keep (here for minimum of 2^18 entries):
|6   5    2         1         0|
|32109...1098765432109876543210|
|<--part 1--><----score-----><>|
|            <-----lomask----->|    lomask and mimask cover also the unused bits, if any
|...      ...<-----mimask--->..|    zemask is the complement of mimask
--}

part3Mask :: Mask
part3Mask = 0x03 :: Mask	-- the cell has 4 entries (other option: 8)

minEntries :: Int
minEntries = 0x40000	-- 2 ^ 18

-- Number of entries of a table with the given (integral) number of MB:
-- a power of 2 (rounded down), at least minEntries (sizes below 1 MB count as 1 MB)
cacheEntries :: Int -> Int
cacheEntries mb = max minEntries $ nextPowOf2 $ max 1 mb * 1024 * 1024 `div` pCacheEnSize

-- Create a new transposition table with a number of entries
-- corresponding to the given (integral) number of MB
-- The memory is zeroed, so that the content does not depend on memory reuse
newCache :: Int -> IO Cache
newCache mb = do
    let nentries = cacheEntries mb
        ncells   = nentries `div` 4	-- 4 entries per cell
        lom      = fromIntegral $ nentries - 1
        mim      = lom .&. cellMask
    memc <- callocArray ncells
    return Cache { mem = memc, lomask = lom, mimask = mim, zemask = complement mim, gener = 0, repru = 0 }
    where cellMask = complement part3Mask	-- for speed we keep both masks

freeCache :: Cache -> IO ()
freeCache = free . mem

-- Table for a new size in MB: the same table when the number of entries does not change,
-- otherwise the old table is freed and a new one allocated
-- The old table must not be used any more by anyone when the size changes
-- The replacement rule is kept
resizeCache :: Cache -> Int -> IO Cache
resizeCache tt mb
    | cacheEntries mb == fromIntegral (lomask tt) + 1 = return tt
    | otherwise = do
        freeCache tt
        setReplRule (repru tt) <$> newCache mb

-- Set the replacement rule of the table (0, 1 or 2, see scoreReplaceLow; other values act as 2)
setReplRule :: Int -> Cache -> Cache
setReplRule r c = c { repru = r }

generInc, generMsk :: Word64
generInc = 0x0100000000000000	-- 1 in first byte
generMsk = 0xFF00000000000000	-- to mask all except generation

-- Increase the generation by 1 for a new search, it wraps automatically, beeing in higherst 8 bits
newGener :: Cache -> Cache
newGener c = c { gener = gener c + generInc }

{--
-- This computes the adress of the first entry of the cell where an entry given by the key
-- should be stored, and the (ideal) index of that entry
-- The (low) mask of the transposition table is also used - this determines the size of the index
zKeyToCellIndex :: Cache -> ZKey -> (Ptr PCacheEn, Index)
zKeyToCellIndex tt zkey = (base, idx)
    where idx = fromIntegral $ zkey .&. lomask tt
          -- This is the wanted calculation:
          -- cell = idx `unsafeShiftR` 2				-- 2 because we have 4 entries per cell
          -- base = mem tt `plusPtr` (cell * sizeOf Cell)
          -- NB: plusPtr advances Bytes!
          -- And this is how it is done efficiently:
          -- idx is entry number, we want cell number: 4 entries per cell ==> shiftR 2
          -- plusPtr needs bytes, 16 bytes/entry * 4 entries/cell = 64 bytes/cell ==> shiftL 6
          !base = mem tt `plusPtr` ((idx `unsafeShiftR` 2) `unsafeShiftL` 6)

-- Retrieve the ZKey of a packed entry
getZKey :: Cache -> Index -> PCacheEn -> ZKey
getZKey tt !idx (PCacheEn {hi = w1}) = zkey
    where !zkey =  w1   .&. zemask tt	-- the first part of the stored ZKey
               .|. widx .&. mimask tt	-- the second part of the stored ZKey
          widx = fromIntegral idx
--}

-- This computes the adress of the first entry of the cell where an entry given by the key
-- should be stored - see the remarks from zKeyToCellIndex for the calculations
zKeyToCell :: Cache -> ZKey -> Ptr Word64
zKeyToCell tt zkey = base
    where idx = fromIntegral $ zkey .&. lomask tt
          !base = mem tt `plusPtr` ((idx `unsafeShiftR` 2) `unsafeShiftL` 6)

-- Search a position in table based on ZKey
-- The position ZKey determines the cell where the TT entry should be, and there we do a linear search
-- (i.e. 4 comparisons in case of a miss)
-- We are already in the correct cell, so the mid part of the key (which in TT is overwritten by the score) is
-- always the same (zkey .&. lomask tt): we mask it in the sought key once and in every entry, and don't need
-- to reconstruct the original key
-- An entry is read once and what was checked is returned: another thread can replace it at any time
readCache :: Cache -> ZKey -> IO (Maybe (Int, Int, Int, Move, Int64))
readCache tt zkey = do
    en <- findEntry tt zkey
    return $! if lo en == missLow then Nothing else Just (cacheEnToQuint en)
{-# INLINE readCache #-}

-- The low word returned by findEntry when the key is not in the table: node type 3 does not exist
missLow :: Word64
missLow = 0xFFFFFFFFFFFFFFFF

-- Not inlined, the result is returned in registers: a Maybe built here, on the heap at every probe, cost 8% of the speed
findEntry :: Cache -> ZKey -> IO PCacheEn
findEntry !tt !zkey = go bas
    where !bas   = zKeyToCell tt zkey
          !mmask = zemask tt
          !mkey  = zkey .&. mmask
          !lasta = bas `plusPtr` lastaAmount
          go :: Ptr Word64 -> IO PCacheEn
          go !crt = do
              en <- peek (castPtr crt)
              if hi en .&. mmask == mkey
                 then return en
                 else if crt >= lasta
                         then return $! PCacheEn { hi = 0, lo = missLow }
                         else go $ crt `plusPtr` pCacheEnSize
{-# NOINLINE findEntry #-}

-- Write the position in the table
-- We want to keep table entries that:
-- + are from the same generation, or
-- + have more nodes behind (from a previous search), or
-- + have been searched deeper, or
-- + have a more precise score (node type 2 before 1 and 0)
-- That's why we choose the order in second word like it is (easy comparison)
-- Actually we always search in the whole cell in the hope to find the zkey and replace it
-- but also keep track of the weakest entry in the cell, which will be replaced otherwise
writeCache :: Cache -> ZKey -> Int -> Int -> Int -> Move -> Int64 -> IO ()
writeCache !tt !zkey !depth !tp !score !move !nodes = do
    let bas   = zKeyToCell tt zkey
        gen   = gener tt
        pCE   = quintToCacheEn tt zkey depth tp score move nodes
        mkey  = zkey .&. zemask tt
        lasta = bas `plusPtr` lastaAmount
    case repru tt of
        0 -> store scoreReplaceLow  gen (zemask tt) mkey pCE lasta bas bas maxBound
        1 -> store scoreReplaceLow1 gen (zemask tt) mkey pCE lasta bas bas maxBound
        _ -> store scoreReplaceLow2 gen (zemask tt) mkey pCE lasta bas bas maxBound
    where store srl !gen !mmask !mkey !pCE !lasta = go
              where go !crt0 !rep0 !sco0 = do
                         en <- peek (castPtr crt0)
                         if hi en .&. mmask == mkey
                            then poke (castPtr crt0) pCE	 -- here we found the same entry: just update (but depth?)
                            else
                                srl gen (lo en) crt0 rep0 sco0
                                    (\r -> poke (castPtr r) pCE)
                                    (\r s -> if crt0 >= lasta
                                                then poke (castPtr r) pCE
                                                else go (crt0 `plusPtr` pCacheEnSize) r s)
          {-# INLINE store #-}

lastaAmount :: Int
lastaAmount = 3 * pCacheEnSize	-- for computation of the last address in the cell

-- Here we implement the logic which decides which entry is weaker: in a full cell the entry
-- with the smallest replacement score is replaced
-- The low word of an entry (quintToCacheEn), bit positions:
--   63 .. 56  generation (8 bits, the current one is in gener, it wraps)
--   55 .. 54  type (2 - exact - only few entries, PV, 1 - lower bound: have good moves, 0 - upper bound)
--   53 .. 48  depth (6 bits, stored up to 40)
--   47 .. 16  nodes (32 bits)
--   15 ..  0  move
-- Rule 0 (epTTRep = 0, as before): by mistake the mask keeps the move and drops the rest: the entry
-- with the smallest move code is replaced (generation only by the wrap test)
-- Rule 1: the move masked away: generation (when > curr gen: replaced at once), type, depth, nodes
-- Rule 2: the smallest (depth - 4 * age, type, nodes), age = (gen - generation) mod 256 (0 .. 255),
-- no special case for the wrap
type ScoreReplace = Word64 -> Word64 -> Ptr Word64 -> Ptr Word64 -> Word64
    -> (Ptr Word64 -> IO ())		-- terminating function
    -> (Ptr Word64 -> Word64 -> IO ())	-- continue function
    -> IO ()

scoreReplaceLow :: ScoreReplace
scoreReplaceLow gen lowc crt rep sco term cont
    | generation > gen = term crt
    | lowm < sco = cont crt lowm
    | otherwise  = cont rep sco
    where generation = lowc .&. generMsk
          lowm = lowc .&. 0xFFFF	-- meant to mask the move away, keeps only the move (rule 0)
{-# INLINE scoreReplaceLow #-}

scoreReplaceLow1 :: ScoreReplace
scoreReplaceLow1 gen lowc crt rep sco term cont
    | generation > gen = term crt
    | lowm < sco = cont crt lowm
    | otherwise  = cont rep sco
    where generation = lowc .&. generMsk
          lowm = lowc .&. complement 0xFFFF	-- mask the move
{-# INLINE scoreReplaceLow1 #-}

scoreReplaceLow2 :: ScoreReplace
scoreReplaceLow2 gen lowc crt rep sco _ cont
    | key < sco = cont crt key
    | otherwise = cont rep sco
    where key = replaceKey2 gen lowc
{-# INLINE scoreReplaceLow2 #-}

-- Replacement score of rule 2: (1024 + depth - 4 * age) in bits 34 and up (always > 0),
-- type in bits 33 .. 32, nodes in 31 .. 0
replaceKey2 :: Word64 -> Word64 -> Word64
replaceKey2 gen lowc = (val `unsafeShiftL` 34) .|. (typ `unsafeShiftL` 32) .|. nodes
    where age   = (gen - (lowc .&. generMsk)) `unsafeShiftR` 56	-- 0 .. 255
          depth = (lowc `unsafeShiftR` 48) .&. 0x3F
          typ   = (lowc `unsafeShiftR` 54) .&. 0x3
          nodes = (lowc `unsafeShiftR` 16) .&. 0xFFFFFFFF
          val   = 1024 + depth - 4 * age
{-# INLINE replaceKey2 #-}

quintToCacheEn :: Cache -> ZKey -> Int -> Int -> Int -> Move -> Int64 -> PCacheEn
quintToCacheEn !tt !zkey !depth !tp !score !(Move move) !nodes = pCE
    where w1 =   (zkey .&. zemask tt)
             .|. fromIntegral ((score .&. 0xFFFF) `unsafeShiftL` 2)
          w2 = gener tt
             .|. (fromIntegral tp    `unsafeShiftL` 54)
             .|. (fromIntegral depth `unsafeShiftL` 48)
             .|. (fromIntegral (min 0xFFFFFFFF nodes) `unsafeShiftL` 16)	-- 32 bits, not into depth and type
             .|. (fromIntegral move)
          !pCE = PCacheEn { hi = w1, lo = w2 }

cacheEnToQuint :: PCacheEn -> (Int, Int, Int, Move, Int64)
cacheEnToQuint (PCacheEn { hi = w1, lo = w2 }) = (de, ty, sc, Move mv, no)
    where u32  = fromIntegral (w1 `unsafeShiftR` 2) :: Word32
          s16  = fromIntegral (u32 .&. 0xFFFF) :: Int16
          !sc  = fromIntegral s16
          !no  = fromIntegral $ (w2 `unsafeShiftR` 16) .&. 0xFFFFFFFF
          w2lo = fromIntegral w2 :: Word32
          !mv  = fromIntegral $ w2lo .&. 0xFFFF
          w2hi = fromIntegral   (w2   `unsafeShiftR` 32) :: Word32
          !de  = fromIntegral $ (w2hi `unsafeShiftR` 16) .&. 0x3F
          !ty  = fromIntegral $ (w2hi `unsafeShiftR` 22) .&. 0x3
          -- perhaps is not a good idea to make them dependent on each other
          -- this must be tested and optimised for speed

nextPowOf2 :: Int -> Int
nextPowOf2 x = bit (l - 1)
    where pow2s = iterate (* 2) 1
          l = length $ takeWhile (<= x) pow2s

{--
dumpTT :: Cache -> String -> IO ()
dumpTT tt fname = withFile fname WriteMode $ \h -> do
    forM [0 .. lomask tt] $ \idx -> do
        let adr = mem tt `plusPtr` idx * 16
        ent <- peek adr
        let zk = getZKey tt idx ent
            (de, ty, sc, mv, no) = cacheEnToQuint ent
        putStrLn $ show idx ++ ": (" ++ showHex (hi ent) . showHex (lo ent)
                     (show zk ++ " " ++ show de ++ " " ++ show ty ++ " " ++ show sc
                         ++ " " ++ show mv ++ " " ++ show no)
--}

----------- Test in IO -------------
{--
testIt :: IO Cache
testIt = do
    tt <- newCache 32
    let z = 118896
    putStrLn $ "tt = " ++ show (mem tt)
    putStrLn $ "z = " ++ show z
    putStrLn "Write: 5 2 124 (Move 364) 123456"
    writeCache tt z 5 2 124 (Move 364) 123456
    putStrLn "Read:"
    mr <- readCache tt z
    putStrLn $ show mr
    return tt

----------- QuickCheck -------------
newtype Quint = Q (Int, Int, Int, Move, Int) deriving Show

mvm :: Word16
mvm = (1 `shiftL` 16) - 1

instance Arbitrary Quint where
    arbitrary = do
        sc <- choose (-20000, 20000)
        ty <- choose (0, 2)
        de <- choose (0, 63)
        mv <- arbitrary `suchThat` (<= mvm)
        no <- arbitrary `suchThat` (>= 0)
        return $ Q (de, ty, sc, Move mv, no)

prop_Inverse :: Cache -> ZKey -> Int -> Quint -> Bool
prop_Inverse tt zkey _ (Q q@(de, ty, sc, mv, no))	-- unused: gen
    = q == cacheEnToQuint (quintToCacheEn tt zkey de ty sc mv no)

checkProp :: IO ()
checkProp = do
    tt <- newCache 128
    let zkey = 0
        gen  = 0 :: Int
    putStrLn $ "Fix zkey & gen: " ++ show zkey ++ ", " ++ show gen
    -- quickCheck $ prop_Inverse tt zkey gen
    verboseCheck $ prop_Inverse tt zkey gen
    putStrLn $ "Arbitrary zkey, fixed gen = " ++ show gen
    -- quickCheck $ \z -> prop_Inverse tt z gen
    verboseCheck $ \z -> prop_Inverse tt z gen
--}
