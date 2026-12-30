{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Dos
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Microsoft Word for DOS files.  Everything is little-endian and organized
in 128-byte pages: a header page, the text (one byte per character, in a
DOS code page), then pages with character formatting, paragraph
formatting, footnotes, and so on, whose page numbers are in the header.
The formatting pages are like the FKPs of later versions, but instead of
sprms they contain prefixes of fixed structures (CHP and PAP), which are
translated here to Word 97 sprms.

Styles are defined in a separate style sheet (@.STY@) file.  The document
has the name of this file and the numeric codes of the styles (stc).  Some
codes have a fixed meaning, including the headings.  For the others, if
the style sheet is not available, we have no formatting, and use names
based on the codes.  A style sheet has the same structure as a document;
its text consists of a 32-byte record for each style, whose formatting is
the style's.

There is no official documentation of the format.  This is based on the
descriptions in antiword and libwps, and on sample files.
-}
module Text.Pandoc.Readers.Doc.Dos
  ( DosDoc(..)
  , DosNote(..)
  , isDosWord
  , readDosDoc
  , readDosStyleSheet
  ) where

import Control.Monad (guard, when)
import Data.Binary.Get
import Data.Bits (shiftR, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Fkp (ChpxRun, FcRuns, PapxRun (..), lookupFc)
import Text.Pandoc.Readers.Doc.Pieces
import Text.Pandoc.Readers.Doc.Props (Style (..), Stylesheet (..))
import Text.Pandoc.Readers.Doc.Sprm (Sprm (..), runningHeadSprm)

-- | The parts of a Word for DOS document, in the form used for later
-- versions.
data DosDoc = DosDoc
  { dosWordDoc  :: B.ByteString  -- ^ the header and text
  , dosClx      :: Clx
  , dosCcpText  :: Int           -- ^ length of the main text, without notes
  , dosCodePage :: Int           -- ^ 0 if not specified
  , dosStyles   :: Stylesheet
  , dosStyleSheet :: Text        -- ^ file name of the style sheet, without
                                 -- a directory; may be empty
  , dosNeedsStyles :: Bool       -- ^ whether styles are used whose
                                 -- formatting is only in the style sheet
  , dosChpx    :: FcRuns ChpxRun
  , dosPapx     :: FcRuns PapxRun
  , dosNotes    :: [DosNote]
  , dosTitle    :: Text          -- ^ from the summary information
  , dosAuthor   :: Text
  }

data DosNote = DosNote
  { dnRef        :: Int          -- ^ CP of the reference
  , dnRange      :: (Int, Int)   -- ^ CP range of the text
  , dnAnnotation :: Bool         -- ^ an annotation, not a footnote
  }

-- | Is this a Word for DOS file?  Windows Write files have the same
-- signature, but also a page count at offset 96, which is 0 here.
isDosWord :: B.ByteString -> Bool
isDosWord bs = B.take 2 bs == "\x31\xBE" &&
               either (const True) (== 0) (u16 bs 96)

-- | The size of a page, and the offset of the text, which follows the
-- header page.
pageSize :: Int
pageSize = 128

readDosDoc :: B.ByteString -> Either Text DosDoc
readDosDoc bs = do
  header <- slice 0 pageSize bs
  let word off = fromIntegral <$> u16 header off
  docType <- word 2
  when (docType /= (0 :: Int)) $
    Left "this is a Word for DOS style sheet or glossary, not a document"
  status <- u8 header 0x75
  when (testBit status 1) $
    Left "autosaved Word for DOS documents are not supported"
  fcMac <- fromIntegral <$> u32 header 0x0E
  pnPara <- word 0x12
  pnFntb <- word 0x14
  pnBkmk <- word 0x16
  pnSumd <- word 0x1C
  pnMac <- word 0x6A
  codePage <- word 0x7E
  text <- slice pageSize (fcMac - pageSize) bs
  let -- the last paragraph need not have a mark, but its formatting
      -- extends one character past the end of the text; so we add a mark
      ccp = B.length text + 1
      notes = if pnFntb > 0 && pnFntb < pnBkmk
                 then readNoteTable bs text (pnFntb * pageSize)
                 else []
      (title, author) =
        if pnSumd > 0 && pnSumd < pnMac
           then readSummary codePage (B.drop (pnSumd * pageSize) bs)
           else ("", "")
      -- the character formatting starts on the page after the text
      chps = readRuns bs fcMac (pageAfterText fcMac)
      paps = readRuns bs fcMac pnPara
      -- a DOS path
      styleSheetPath = decodeText codePage $ B.takeWhile (/= 0) $
                         B.take 66 $ B.drop 30 header
  return DosDoc
    { dosWordDoc = header <> text <> "\n"
    , dosClx = Clx { clxGrpprls = []
                   , clxPieces = [ Piece { pcCpStart = 0
                                         , pcCpEnd = ccp
                                         , pcFc = pageSize
                                         , pcCompressed = True
                                         , pcPrm = 0
                                         , pcCharset = DosCodePage codePage } ] }
      -- the text of the notes follows the main text
    , dosCcpText = minimum (ccp : map (fst . dnRange) notes)
    , dosCodePage = codePage
    , dosStyles = defaultStylesheet
    , dosStyleSheet = T.takeWhileEnd (`notElem` ['\\', '/', ':']) styleSheetPath
    , dosNeedsStyles =
        any ((`notElem` [0, 13, 26]) . styleCode . snd) chps ||
        any ((`notElem` ([0, 30, 39, 87] ++ [88 .. 94])) . styleCode . snd) paps
    , dosChpx = fmap chpSprms <$> chps
    , dosPapx = fmap papRun <$> paps
    , dosNotes = notes
    , dosTitle = title
    , dosAuthor = author }

-- | The styles defined in a style sheet, and the default ones for codes
-- it doesn't define.  Each 32-byte record of the text has a style code, a
-- two-character key code, and a description, ending with a newline.  The
-- given code page is that of the document, as style sheets don't have one.
readDosStyleSheet :: Int -> B.ByteString -> Either Text Stylesheet
readDosStyleSheet codePage bs = do
  signature <- slice 0 2 bs
  docType <- u16 bs 2
  when (signature /= "\x31\xBE" || docType /= 2) $
    Left "not a Word for DOS style sheet"
  fcMac <- fromIntegral <$> u32 bs 0x0E
  pnPara <- fromIntegral <$> u16 bs 0x12
  text <- slice pageSize (fcMac - pageSize) bs
  let chps = readRuns bs fcMac (pageAfterText fcMac)
      paps = readRuns bs fcMac pnPara
      Stylesheet defaults = defaultStylesheet
      define styles i = fromMaybe styles $ do
        let off = 32 * i
        stc <- fromIntegral <$> B.indexMaybe text off
        let istd = styleIndex stc
            description = decodeText codePage (B.take 28 (B.drop (off + 3) text))
        style <- IM.lookup istd styles
        return $ IM.insert istd style
          { stName = if stSti style == userDefined && stc /= footnoteStyle &&
                          not (T.null description)
                        then description
                        else stName style
          , stChpx = maybe [] chpSprms (lookupFc (pageSize + off) chps)
          , stPapx = if stc < 30    -- a character style
                        then []
                        else maybe [] (papxSprms . papRun)
                               (lookupFc (pageSize + off) paps)
          } styles
  return $ Stylesheet $
    L.foldl' define defaults [0 .. B.length text `div` 32 - 1]

-- | The page after the text, given the FC of the end of the text.
pageAfterText :: Int -> Int
pageAfterText fcMac = (fcMac + pageSize - 1) `div` pageSize

-- | Decode text, dropping control characters and surrounding space.
decodeText :: Int -> B.ByteString -> Text
decodeText codePage =
  T.strip . T.filter (>= ' ') . T.pack . map (decodeDos codePage) . B.unpack

-- | The runs of consecutive formatting pages, starting at the given page:
-- for each run, the CHP or PAP prefix.  A page has the FC where its first
-- run starts, and for each run a 6-byte entry with the FC of its end and
-- an offset (from the first entry) to a one-byte size followed by the
-- prefix, or 0xFFFF for default formatting.  The number of runs is in the
-- last byte.  The pages continue until the runs cover all of the text.
readRuns :: B.ByteString -> Int -> Int -> FcRuns B.ByteString
readRuns bs fcMac = M.fromList . go pageSize
  where
    go fc pn = either (const []) id $ do
      page <- slice (pn * pageSize) pageSize bs
      fcFirst <- fromIntegral <$> u32 page 0
      let entries = [ (fromIntegral lim, prefix page (fromIntegral off))
                    | i <- [0 .. fromIntegral (B.last page) - 1]
                    , Right lim <- [u32 page (4 + 6 * i)]
                    , Right off <- [u16 page (8 + 6 * i)] ]
          lims = map fst entries
          runs = [ (s, (e, x)) | (s, (e, x)) <- zip (fcFirst : lims) entries
                               , e > s ]
          fcNext = maximum (fc : lims)
      return $ if fcFirst /= fc || fcNext <= fc
                  then []    -- not a formatting page that continues the runs
                  else runs ++ if fcNext < fcMac then go fcNext (pn + 1) else []
    prefix page off = either (const B.empty) id $ do
      cb <- u8 page (4 + off)
      slice (5 + off) (fromIntegral cb) page

-- | The byte at an offset in a structure prefix; those beyond the end have
-- their default value, 0.
byteAt :: B.ByteString -> Int -> Int
byteAt bs i = maybe 0 fromIntegral (B.indexMaybe bs i)

-- | The style code of a CHP or PAP, bits 1-7 of the first byte.
styleCode :: B.ByteString -> Int
styleCode bs = byteAt bs 0 `shiftR` 1

-- | Whether a CHP or PAP gives the complete formatting, overriding the
-- style's, so that properties not set in it are turned off.  Otherwise
-- (if bit 0 of the first byte is set, or there is no CHP or PAP) the
-- formatting is that of the style.
isComplete :: B.ByteString -> Bool
isComplete bs = not (B.null bs) && not (testBit (byteAt bs 0) 0)

-- | Character formatting.  The bytes of a CHP are: the style code; bold,
-- italic, and the font (bits 2-7); the size; flags (see below); unused;
-- the position, positive if raised and negative if lowered; the color.
chpSprms :: B.ByteString -> [Sprm]
chpSprms chp =
  [ Sprm 0x4A30 (B.pack [fromIntegral stc, 1])   -- adds charStyleOffset
  | stc /= 0, stc `notElem` [13, 26] ] ++        -- note reference styles
  [ Sprm op (if on then "\1" else "\0") | (op, on) <-
      [ (0x0835, testBit b1 0)                   -- bold
      , (0x0836, testBit b1 1)                   -- italic
      , (0x2A3E, testBit b3 0 || testBit b3 2)   -- single, double underline
      , (0x0837, testBit b3 1)                   -- strikethrough
      , (0x0801, testBit b3 3)                   -- inserted (revision mark)
      , (0x083A, testBit b3 5)                   -- small capitals
      , (0x083B, testBit b3 4 && not (testBit b3 5))   -- capitals
      , (0x083C, testBit b3 7) ]                 -- hidden
  , on || isComplete chp ] ++
  [ Sprm 0x2A48 (if pos == 0 then "\0" else if pos < 128 then "\1" else "\2")
  | pos /= 0 || isComplete chp ]
  where
    stc = styleCode chp
    b1 = byteAt chp 1
    b3 = byteAt chp 3
    pos = byteAt chp 5

-- | Paragraph formatting.  The PAP starts with a style code, as in a CHP;
-- then, at the given offsets, are the justification (1, bits 0-1), left
-- indent (6), first-line indent (8), and the position of a running head
-- (16, bits 1-3).
papRun :: B.ByteString -> PapxRun
papRun pap = PapxRun
  { papxIstd = if stc < 30 then 0 else styleIndex stc
  , papxSprms =
      [ Sprm 0x2403 (B.singleton (fromIntegral jc)) | jc /= 0 || complete ] ++
      [ s | left /= "\0\0" || left1 /= "\0\0" || complete
          , s <- [Sprm 0x840F left, Sprm 0x8411 left1] ] ++
      [ Sprm runningHeadSprm (if runningHead then "\1" else "\0")
      | runningHead || complete ] }
  where
    stc = styleCode pap
    complete = isComplete pap
    runningHead = byteAt pap 16 .&. 0x0E /= 0
    jc = byteAt pap 1 .&. 3
    left = int16At 6
    left1 = int16At 8
    int16At i = B.pack [ fromIntegral (byteAt pap i)
                       , fromIntegral (byteAt pap (i + 1)) ]

-- | The index in our stylesheet of the style with the given code: codes
-- below 30 are character styles, which are put at an offset, and 30 is the
-- standard paragraph style, which is 0 in later versions.
styleIndex :: Int -> Int
styleIndex stc
  | stc < 30 = charStyleOffset + stc
  | stc == 30 = 0
  | otherwise = stc

charStyleOffset, footnoteStyle, userDefined :: Int
charStyleOffset = 0x100
footnoteStyle = 39
userDefined = 0x0FFE   -- the sti of user-defined styles

-- | The styles without their formatting, used if there is no style sheet.
defaultStylesheet :: Stylesheet
defaultStylesheet = Stylesheet $ IM.fromList $
  [ (0, style 1 0 "Normal")
  , (footnoteStyle, style 1 userDefined "footnote text") ] ++
  [ (87 + n, style 1 n ("heading " <> tshow n)) | n <- [1 .. 7] ] ++
  [ (stc, style 1 userDefined ("Paragraph Style " <> tshow stc))
  | stc <- [31 .. 127], stc /= footnoteStyle, stc < 88 || stc > 94 ] ++
  [ (charStyleOffset + stc, style 2 userDefined ("Character Style " <> tshow stc))
  | stc <- [1 .. 127] ]
  where
    tshow = T.pack . show
    style stk sti name = Style { stSti = sti, stStk = stk, stBase = 0x0FFF
                               , stName = name, stPapx = [], stChpx = [] }

-- | Footnotes and annotations: a count, the count including deleted ones,
-- and then for each the CPs of the reference and of the text.  There may
-- be an extra entry at the end, giving the end of the text of the last
-- one.  The reference is a special character, 5 for a footnote and 4 for
-- an annotation.
readNoteTable :: B.ByteString -> B.ByteString -> Int -> [DosNote]
readNoteTable bs text off =
  [ DosNote { dnRef = ref, dnRange = (start, end), dnAnnotation = c == 4 }
  | (ref, start) <- entries
  , ref < start
  , Just c <- [B.indexMaybe text ref], c == 4 || c == 5
  , Just end <- [IS.lookupGT start limits] ]
  where
    entries = either (const []) id $ parseAt off table bs
    table = do
      n <- fromIntegral <$> getWord16le
      skip 2
      upTo n $ (,) <$> (fromIntegral <$> getWord32le)
                   <*> (fromIntegral <$> getWord32le)
    limits = IS.fromList $ B.length text :
                             filter (< B.length text) (map snd entries)

-- | The title and author from the summary information, which starts with
-- the offsets of its (null-terminated) fields.
readSummary :: Int -> B.ByteString -> (Text, Text)
readSummary codePage bs = (field 0, field 2)
  where
    field i = either (const "") id $ do
      first <- u16 bs 0
      off <- fromIntegral <$> u16 bs i
      return $ maybe "" (const (decodeAt off)) $
        guard (first == 18 && off >= 18 && off < 1024)  -- otherwise garbage
    decodeAt off = decodeText codePage $ B.takeWhile (/= 0) $
                     B.take 256 $ B.drop off bs
