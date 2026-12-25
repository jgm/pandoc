{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.CFB
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Minimal reader for the Compound File Binary (OLE2) container format
described in [MS-CFB], as used by legacy Word @.doc@ files.  Only
reading of named streams is supported.
-}
module Text.Pandoc.Readers.Doc.CFB
  ( CFB
  , DirEntry(..)
  , readCFB
  , cfbEntries
  , getStream
  ) where

import Control.Monad (unless, when)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as B
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32, Word64)
import Text.Pandoc.Readers.Doc.Bytes (u16, u32)

-- | A parsed compound file.
data CFB = CFB
  { cfbData        :: B.ByteString
  , cfbSectorSize  :: Int
  , cfbFat         :: B.ByteString  -- ^ concatenated FAT sectors
  , cfbMiniFat     :: B.ByteString  -- ^ concatenated mini FAT sectors
  , cfbMiniStream  :: B.ByteString
  , cfbMiniCutoff  :: Int
  , cfbEntries     :: [DirEntry]
  }

-- | A directory entry.
data DirEntry = DirEntry
  { deName        :: Text
  , deType        :: Int     -- ^ 1 storage, 2 stream, 5 root
  , deStartSector :: Word32
  , deSize        :: Word64
  } deriving (Show, Eq)

endOfChain, freeSect :: Word32
endOfChain = 0xFFFFFFFE
freeSect   = 0xFFFFFFFF

-- | Parse a compound file.
readCFB :: B.ByteString -> Either Text CFB
readCFB bs = do
  when (B.length bs < 512) $ Left "file too short for a compound file"
  unless (B.take 8 bs == B.pack [0xD0,0xCF,0x11,0xE0,0xA1,0xB1,0x1A,0xE1]) $
    Left "not a compound file (bad signature)"
  majorVersion <- fromIntegral <$> u16 bs 0x1A :: Either Text Int
  sectorShift <- fromIntegral <$> u16 bs 0x1E :: Either Text Int
  miniShift <- fromIntegral <$> u16 bs 0x20 :: Either Text Int
  unless (sectorShift == 9 || sectorShift == 12) $
    Left "invalid sector size in compound file"
  unless (miniShift == 6) $
    Left "invalid mini sector size in compound file"
  let secSize = 1 `shiftL` sectorShift
  numFatSectors <- u32 bs 0x2C
  firstDirSector <- u32 bs 0x30
  miniCutoff <- u32 bs 0x38
  firstMiniFat <- u32 bs 0x3C
  firstDifat <- u32 bs 0x44
  headerDifat <- mapM (\i -> u32 bs (0x4C + 4 * i)) [0 .. 108]
  let maxSectors = max 0 (B.length bs `div` secSize)
      sectorBytes n
        | n' + secSize <= B.length bs = Right (B.take secSize (B.drop n' bs))
        | otherwise = Left "sector out of range in compound file"
        where n' = (fromIntegral n + 1) * secSize
  -- DIFAT sectors: each holds secSize/4 - 1 FAT sector numbers, then a
  -- pointer to the next DIFAT sector.
  let perDifat = secSize `div` 4 - 1
      difatChain seen n acc
        | n == endOfChain || n == freeSect = Right (concat (reverse acc))
        | Set.member n seen = Left "cycle in DIFAT chain"
        | Set.size seen > maxSectors = Left "DIFAT chain too long"
        | otherwise = do
            sec <- sectorBytes n
            entries <- mapM (u32 sec . (* 4)) [0 .. perDifat - 1]
            next <- u32 sec (perDifat * 4)
            difatChain (Set.insert n seen) next (entries : acc)
  extraDifat <- difatChain Set.empty firstDifat []
  let fatSectors = take (fromIntegral numFatSectors) $
                   filter (/= freeSect) (headerDifat ++ extraDifat)
  fat <- B.concat <$> mapM sectorBytes fatSectors
  let followFat start = chain fat maxSectors start
      readChain start = B.concat <$> (followFat start >>= mapM sectorBytes)
  dirBytes <- readChain firstDirSector
  let numEntries = B.length dirBytes `div` 128
  entries <- mapM (\i -> parseDirEntry (majorVersion == 3)
                           (B.take 128 (B.drop (i * 128) dirBytes)))
                  [0 .. numEntries - 1]
  root <- case filter ((== 5) . deType) entries of
            (r:_) -> Right r
            []    -> Left "no root entry in compound file"
  miniStream <- if deSize root == 0
                   then Right B.empty
                   else B.take (fromIntegral (deSize root)) <$>
                          readChain (deStartSector root)
  miniFat <- if firstMiniFat == endOfChain
                then Right B.empty
                else readChain firstMiniFat
  return CFB { cfbData = bs
             , cfbSectorSize = secSize
             , cfbFat = fat
             , cfbMiniFat = miniFat
             , cfbMiniStream = miniStream
             , cfbMiniCutoff = fromIntegral miniCutoff
             , cfbEntries = entries }

parseDirEntry :: Bool -> B.ByteString -> Either Text DirEntry
parseDirEntry isV3 bs = do
  nameLen <- fromIntegral <$> u16 bs 0x40 :: Either Text Int
  let nameBytes = B.take (max 0 (min 64 nameLen - 2)) bs
  typ <- (`mod` 256) <$> u16 bs 0x42
  start <- u32 bs 0x74
  sizeLo <- u32 bs 0x78
  sizeHi <- u32 bs 0x7C
  let size = if isV3
                then fromIntegral sizeLo
                else fromIntegral sizeLo .|.
                       (fromIntegral sizeHi `shiftL` 32 :: Word64)
  return DirEntry { deName = decodeUtf16LEWith lenientDecode nameBytes
                  , deType = fromIntegral typ
                  , deStartSector = start
                  , deSize = size }

-- | Get the contents of a stream by name (case-insensitive).
getStream :: CFB -> Text -> Either Text B.ByteString
getStream cfb name =
  case filter (\e -> deType e == 2 && T.toCaseFold (deName e) == name')
              (cfbEntries cfb) of
    [] -> Left ("stream not found: " <> name)
    (e:_)
      | deSize e < fromIntegral (cfbMiniCutoff cfb) -> do
          secs <- chain (cfbMiniFat cfb) maxMini (deStartSector e)
          let ms = cfbMiniStream cfb
          parts <- mapM (\n -> let off = fromIntegral n * 64
                               in if off + 64 <= B.length ms
                                     then Right (B.take 64 (B.drop off ms))
                                     else Left "mini sector out of range")
                        secs
          Right (takeSize e (B.concat parts))
      | otherwise -> do
          let secSize = cfbSectorSize cfb
              bs = cfbData cfb
          secs <- chain (cfbFat cfb) (B.length bs `div` secSize)
                    (deStartSector e)
          parts <- mapM (\n -> let off = (fromIntegral n + 1) * secSize
                               in if off + secSize <= B.length bs
                                     then Right (B.take secSize (B.drop off bs))
                                     else Left "sector out of range")
                        secs
          Right (takeSize e (B.concat parts))
  where
    name' = T.toCaseFold name
    maxMini = B.length (cfbMiniStream cfb) `div` 64
    takeSize e = B.take (fromIntegral (min (deSize e)
                                         (fromIntegral (maxBound :: Int))))

-- | Follow a sector chain through an allocation table, stopping at
-- ENDOFCHAIN.  Fails if the chain is longer than the given limit (which
-- also guards against cycles) or leaves the table.
chain :: B.ByteString -> Int -> Word32 -> Either Text [Word32]
chain table limit = go 0 []
  where
    go :: Int -> [Word32] -> Word32 -> Either Text [Word32]
    go count acc n
      | n == endOfChain = Right (reverse acc)
      | count > limit = Left "sector chain too long (cycle?)"
      | otherwise = do
          next <- u32 table (fromIntegral n * 4)
          go (count + 1) (n : acc) next

