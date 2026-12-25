{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Fkp
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Formatted disk pages (FKPs) and their bin tables, which give the direct
character and paragraph formatting of a legacy Word (@.doc@) file
([MS-DOC] 2.8.1 PlcBteChpx, 2.8.2 PlcBtePapx, 2.9.44 ChpxFkp,
2.9.175 PapxFkp).

Formatting is keyed by FC (byte offset in the @WordDocument@ stream).
Malformed pages are skipped, so damaged formatting never prevents the
text from being read.
-}
module Text.Pandoc.Readers.Doc.Fkp
  ( FcRuns
  , ChpxRun
  , PapxRun(..)
  , readChpxRuns
  , readPapxRuns
  , lookupFc
  , runsInRange
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.))
import qualified Data.Map.Strict as M
import Data.Text (Text)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Props (Sprm, parseGrpprl)

-- | Runs keyed by start FC; each value holds the (exclusive) end FC.
type FcRuns a = M.Map Int (Int, a)

type ChpxRun = [Sprm]

data PapxRun = PapxRun
  { papxIstd  :: !Int
  , papxSprms :: [Sprm]
  } deriving (Show)

-- | Page numbers listed in a bin table (a PLC with 4-byte PnFkp data).
readBinTable :: B.ByteString -> (Int, Int) -> [Int]
readBinTable table (fc, lcb) =
  case slice fc lcb table of
    Left _ -> []
    Right plc ->
      let n = (lcb - 4) `div` 8
          pnStart = 4 * (n + 1)
      in [ fromIntegral (pn .&. 0x3FFFFF)
         | i <- [0 .. n - 1]
         , Right pn <- [u32 plc (pnStart + 4 * i)] ]

fkpPage :: B.ByteString -> Int -> Maybe B.ByteString
fkpPage wordDoc pn = either (const Nothing) Just (slice (pn * 512) 512 wordDoc)

-- | The FCs at the start of an FKP page, given the run count.
pageFcs :: B.ByteString -> Int -> Either Text [Int]
pageFcs page n = mapM (\i -> fromIntegral <$> u32 page (4 * i)) [0 .. n]

readChpxRuns :: B.ByteString -> B.ByteString -> (Int, Int)
             -> FcRuns ChpxRun
readChpxRuns wordDoc table fclcb =
  M.fromList $ concatMap pageRuns (readBinTable table fclcb)
  where
    pageRuns pn = case fkpPage wordDoc pn of
      Nothing -> []
      Just page ->
        let crun = fromIntegral (B.last page)
        in case pageFcs page crun of
             Left _ -> []
             Right fcs ->
               [ (fcStart, (fcEnd, chpx page crun i))
               | (i, (fcStart, fcEnd)) <- zip [0 ..] (zip fcs (drop 1 fcs)) ]
    -- rgb (one byte per run) follows the crun+1 FCs
    chpx page crun i =
      case u8 page (4 * (crun + 1) + i) of
        Right b | b /= 0 ->
          let off = 2 * fromIntegral b
          in case u8 page off of
               Right cb -> either (const []) parseGrpprl
                             (slice (off + 1) (fromIntegral cb) page)
               Left _ -> []
        _ -> []

readPapxRuns :: B.ByteString -> B.ByteString -> (Int, Int)
             -> FcRuns PapxRun
readPapxRuns wordDoc table fclcb =
  M.fromList $ concatMap pageRuns (readBinTable table fclcb)
  where
    pageRuns pn = case fkpPage wordDoc pn of
      Nothing -> []
      Just page ->
        let cpara = fromIntegral (B.last page)
        in case pageFcs page cpara of
             Left _ -> []
             Right fcs ->
               [ (fcStart, (fcEnd, papx page cpara i))
               | (i, (fcStart, fcEnd)) <- zip [0 ..] (zip fcs (drop 1 fcs)) ]
    papx page cpara i =
      case u8 page (4 * (cpara + 1) + 13 * i) of
        Right b | b /= 0 ->
          let off = 2 * fromIntegral b
              grpprlAndIstd = do
                cb <- fromIntegral <$> u8 page off
                if cb == 0
                   then do
                     cb' <- fromIntegral <$> u8 page (off + 1)
                     slice (off + 2) (2 * cb') page
                   else slice (off + 1) (2 * cb - 1) page
          in case grpprlAndIstd of
               Right bs | Right istd <- u16 bs 0 ->
                 PapxRun (fromIntegral istd) (parseGrpprl (B.drop 2 bs))
               _ -> PapxRun 0 []
        _ -> PapxRun 0 []

-- | Find the run containing an FC.
lookupFc :: Int -> FcRuns a -> Maybe a
lookupFc fc runs =
  case M.lookupLE fc runs of
    Just (_, (end, x)) | fc < end -> Just x
    _ -> Nothing

-- | The runs overlapping the FC range @[start, end)@, clipped to it, with
-- gaps filled by the given default.
runsInRange :: a -> Int -> Int -> FcRuns a -> [(Int, Int, a)]
runsInRange def start end runs = fill start overlapping
  where
    overlapping =
      [ (max start s, min end e, x)
      | (s, (e, x)) <- maybe [] (\(k, v) -> [(k, v)]) (M.lookupLT start runs)
                         ++ M.toAscList (M.takeWhileAntitone (< end)
                                (M.dropWhileAntitone (< start) runs))
      , e > start, s < end ]
    fill pos [] = [ (pos, end, def) | pos < end ]
    fill pos ((s, e, x) : rest)
      | e <= pos = fill pos rest
      | s > pos = (pos, s, def) : fill s ((s, e, x) : rest)
      | otherwise = (max pos s, e, x) : fill e rest
