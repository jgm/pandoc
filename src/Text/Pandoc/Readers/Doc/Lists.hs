{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Lists
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

List definitions of a legacy Word (@.doc@) file: the PlfLst (LSTF and LVL
records) and PlfLfo (LFO and LFOData records) in the table stream
([MS-DOC] 2.9.150 PlfLst, 2.9.149 PlfLfo).

Malformed list data is ignored rather than treated as an error, so that
the text can still be read.
-}
module Text.Pandoc.Readers.Doc.Lists
  ( Lists
  , ListLevel(..)
  , readLists
  , lookupListLevel
  ) where

import Control.Monad (replicateM)
import Data.Binary.Get
import Data.Bits (testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Props (Sprm, parseGrpprl)

-- | Formatting of one level of a list.
data ListLevel = ListLevel
  { lvStartAt :: !Int
  , lvNfc     :: !Int     -- ^ number format (MSONFC): 0x17 bullet, 0xFF none
  , lvText    :: !Text    -- ^ number text, with placeholders as @%1@ etc.
  , lvPapx    :: [Sprm]   -- ^ paragraph formatting for this level
  } deriving (Show)

-- | An LFO: a reference to a list, with optional per-level overrides
-- (start value and/or a replacement level).
data Lfo = Lfo
  { lfoLsid      :: !Int
  , lfoOverrides :: IM.IntMap (Maybe Int, Maybe ListLevel)
  }

data Lists = Lists
  { listDefs :: M.Map Int (IM.IntMap ListLevel)  -- ^ levels, by lsid
  , listLfos :: IM.IntMap Lfo                    -- ^ by 1-based iLfo
  }

-- | Read the PlfLst and PlfLfo.
readLists :: B.ByteString -> (Int, Int) -> (Int, Int) -> Lists
readLists table plfLst plfLfo =
  Lists { listDefs = either (const M.empty) id (readPlfLst table plfLst)
        , listLfos = either (const IM.empty) id (readPlfLfo table plfLfo) }

readPlfLst :: B.ByteString -> (Int, Int)
           -> Either Text (M.Map Int (IM.IntMap ListLevel))
readPlfLst table (fc, lcb)
  | lcb == 0 = Right M.empty
  | otherwise = parseAt fc plfLst table
  where
    plfLst = do
      cLst <- max 0 . fromIntegral <$> getInt16le
      lstfs <- replicateM cLst getLstf
      -- the LVLs follow the PlfLst (lcbPlfLst doesn't include them):
      -- one for a simple list, nine otherwise
      M.fromList <$> mapM (\(lsid, nLevels) ->
                             (,) lsid . IM.fromList . zip [0 ..] <$>
                               replicateM nLevels getLvl)
                          lstfs

-- | An LSTF (28 bytes): the list id and the number of levels.
getLstf :: Get (Int, Int)
getLstf = do
  lsid <- fromIntegral <$> getInt32le
  skip 22                  -- tplc, rgistdPara
  flags <- getWord8
  skip 1                   -- grfhic
  return (lsid, if testBit flags 0 then 1 else 9)

-- | An LVL: an LVLF (28 bytes), grpprlPapx, grpprlChpx, and the number
-- text (an Xst).
getLvl :: Get ListLevel
getLvl = do
  startAt <- fromIntegral <$> getInt32le
  nfc <- fromIntegral <$> getWord8
  skip 1                   -- jc and flags
  numPositions <- B.unpack <$> getByteString 9
  skip 9                   -- ixchFollow, dxaIndentSav, unused2
  cbChpx <- fromIntegral <$> getWord8
  cbPapx <- fromIntegral <$> getWord8
  skip 2                   -- ilvlRestartLim, grfhic
  papx <- getByteString cbPapx
  skip cbChpx
  cch <- fromIntegral <$> getWord16le
  chars <- replicateM cch getWord16le
  let placeholders = [ fromIntegral p | p <- numPositions, p /= 0 ]
  return ListLevel { lvStartAt = startAt
                   , lvNfc = nfc
                   , lvText = T.concat (zipWith (toText placeholders) [1 ..] chars)
                   , lvPapx = parseGrpprl papx }
  where
    -- placeholder characters hold the (zero-based) level they stand for
    toText :: [Int] -> Int -> Word16 -> Text
    toText placeholders pos c
      | pos `elem` placeholders = "%" <> T.pack (show (fromIntegral c + 1 :: Int))
      | otherwise = T.singleton (toEnum (fromIntegral c))

readPlfLfo :: B.ByteString -> (Int, Int) -> Either Text (IM.IntMap Lfo)
readPlfLfo table (fc, lcb)
  | lcb == 0 = Right IM.empty
  | otherwise = parseAt fc plfLfo table
  where
    plfLfo = do
      lfoMac <- fromIntegral . min 0xFFFF <$> getWord32le
      lfos <- replicateM lfoMac getLfo
      -- an LFOData for each LFO follows: a CP, then the LFOLVLs
      IM.fromList . zip [1 ..] <$>
        mapM (\(lsid, clfolvl) -> do
                skip 4
                Lfo lsid . IM.fromList <$> replicateM clfolvl getLfoLvl)
             lfos

-- | An LFO (16 bytes): the list id and the number of level overrides.
getLfo :: Get (Int, Int)
getLfo = do
  lsid <- fromIntegral <$> getInt32le
  skip 8                   -- unused1, unused2
  clfolvl <- fromIntegral <$> getWord8
  skip 3                   -- ibstFltAutoNum, grfhic, unused3
  return (lsid, clfolvl)

-- | An LFOLVL: a start-at value and flags, then a replacement LVL if
-- fFormatting is set.
getLfoLvl :: Get (Int, (Maybe Int, Maybe ListLevel))
getLfoLvl = do
  startAt <- fromIntegral <$> getInt32le
  flags <- getWord32le
  mbLvl <- if testBit flags 5 then Just <$> getLvl else return Nothing
  return ( fromIntegral (flags .&. 0x0F)
         , (if testBit flags 4 then Just startAt else Nothing, mbLvl) )

-- | The list (lsid), level formatting, and whether a start-at override
-- applies, for a paragraph's iLfo and iLvl.  Returns 'Nothing' if the
-- paragraph isn't in a list.
lookupListLevel :: Lists -> Int -> Int -> Maybe (Int, ListLevel, Bool)
lookupListLevel lists ilfo ilvl = do
  lfo <- IM.lookup ilfo (listLfos lists)
  levels <- M.lookup (lfoLsid lfo) (listDefs lists)
  let override = IM.lookup ilvl (lfoOverrides lfo)
  base <- case override of
            Just (_, Just lvl) -> Just lvl
            _ -> IM.lookup ilvl levels
  let (lvl, restart) = case override of
        Just (Just start, _) -> (base { lvStartAt = start }, True)
        _ -> (base, False)
  return (lfoLsid lfo, lvl, restart)
