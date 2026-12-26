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
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Fib
import Text.Pandoc.Readers.Doc.Props (Sprm, parseGrpprl, parseGrpprlFor,
                                      word1Chpx, word2Chpx)

-- | Runs keyed by start FC; each value holds the (exclusive) end FC.
type FcRuns a = M.Map Int (Int, a)

type ChpxRun = [Sprm]

data PapxRun = PapxRun
  { papxIstd  :: !Int
  , papxSprms :: [Sprm]
  } deriving (Show)

-- | The FKP pages of a bin table: a PLC whose data are page numbers (4
-- bytes, the low 22 bits used, in Word 97; 2 bytes before).  In Word 6
-- and Word 2 the bin table may be incomplete, and the FIB gives the
-- first page and the number of pages, which are consecutive.
binTablePages :: WordVersion -> B.ByteString -> (Int, Int) -> Int -> Int
              -> [Int]
binTablePages version table fclcb pnFirst cpn
  | version < Word8, length listed < cpn, pnFirst > 0 =
      [pnFirst .. pnFirst + cpn - 1]
  | otherwise = listed
  where
    pnSize = if version == Word8 then 4 else 2
    listed = [ if version == Word8 then pn .&. 0x3FFFFF else pn .&. 0xFFFF
             | d <- snd (readPlc table fclcb pnSize)
             , Right pn <- [fromIntegral <$> (if pnSize == 4 then u32 d 0
                                                else fromIntegral <$> u16 d 0)] ]

fkpPage :: B.ByteString -> Int -> Maybe B.ByteString
fkpPage wordDoc pn = either (const Nothing) Just (slice (pn * 512) 512 wordDoc)

-- | The runs of an FKP page: the FCs at its start (one more than the
-- count in its last byte), each run paired with its index.
pageRuns :: B.ByteString -> (Int -> Int -> a) -> [(Int, (Int, a))]
pageRuns page entry =
  let n = fromIntegral (B.last page)
  in case mapM (\i -> fromIntegral <$> u32 page (4 * i)) [0 .. n] of
       Left _ -> []
       Right fcs -> [ (fcStart, (fcEnd, entry n i))
                    | (i, (fcStart, fcEnd)) <- zip [0 ..] (zip fcs (drop 1 fcs)) ]

readChpxRuns :: Fib -> B.ByteString -> B.ByteString -> FcRuns ChpxRun
readChpxRuns fib wordDoc table =
  M.fromList $ concat
    [ pageRuns page (chpx page)
    | pn <- binTablePages version table (fcLcb fib FcPlcfBteChpx)
              (fibPnChpFirst fib) (fibCpnBteChp fib)
    , Just page <- [fkpPage wordDoc pn] ]
  where
    version = fibVersion fib
    -- rgb (one byte per run) follows the crun+1 FCs; each points to a
    -- one-byte size followed by a grpprl (Word 1 and 2: a CHP prefix)
    chpx page crun i =
      case u8 page (4 * (crun + 1) + i) of
        Right b | b /= 0 ->
          let off = 2 * fromIntegral b
          in case u8 page off >>= \cb -> slice (off + 1) (fromIntegral cb) page of
               Right bs | version == Word1 -> word1Chpx bs
                        | version == Word2 -> word2Chpx bs
                        | otherwise -> parseGrpprlFor version bs
               Left _ -> []
        _ -> []

readPapxRuns :: Fib -> B.ByteString -> B.ByteString -> FcRuns PapxRun
readPapxRuns fib wordDoc table =
  M.fromList $ concat
    [ pageRuns page (papx page)
    | pn <- binTablePages version table (fcLcb fib FcPlcfBtePapx)
              (fibPnPapFirst fib) (fibCpnBtePap fib)
    , Just page <- [fkpPage wordDoc pn] ]
  where
    version = fibVersion fib
    -- the entries after the FCs (13 bytes in Word 97, 7 in Word 6, 1
    -- before) start with a word offset to a PapxInFkp
    bxSize = case version of
               Word8 -> 13
               Word6 -> 7
               _ -> 1
    papx page cpara i =
      case u8 page (4 * (cpara + 1) + bxSize * i) of
        Right b | b /= 0 ->
          let off = 2 * fromIntegral b
          in either (const (PapxRun 0 [])) id (papxInFkp page off)
        _ -> PapxRun 0 []
    -- a size in words, then the style and the grpprl.  Word 97: an odd
    -- size 2cb-1, or 0 and then a size in words; a 2-byte istd.  Word 6:
    -- a size 2cb, a 2-byte istd.  Word 1 and 2: a size 2cb, a 1-byte style
    -- code (stc), and 6 bytes of paragraph height (PHE).
    papxInFkp page off = do
      cb <- fromIntegral <$> u8 page off
      case version of
        Word8 -> do
          bs <- if cb == 0
                   then do cb' <- fromIntegral <$> u8 page (off + 1)
                           slice (off + 2) (2 * cb') page
                   else slice (off + 1) (2 * cb - 1) page
          istd <- u16 bs 0
          return (PapxRun (fromIntegral istd) (parseGrpprl (B.drop 2 bs)))
        Word6 -> do
          bs <- slice (off + 1) (min (2 * cb) (511 - off)) page
          istd <- u16 bs 0
          return (PapxRun (fromIntegral istd) (parseGrpprlFor Word6 (B.drop 2 bs)))
        _ -> do
          bs <- slice (off + 1) (min (2 * cb) (511 - off)) page
          stc <- u8 bs 0
          return (PapxRun (fromIntegral stc)
                    (parseGrpprlFor version (B.drop 7 bs)))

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
