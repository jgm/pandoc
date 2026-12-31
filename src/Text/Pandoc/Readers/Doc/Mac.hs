{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Mac
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Microsoft Word for the Macintosh, versions 4 and 5.  The design is that of
Word for Windows 1.x and 2.0 (a FIB with the locations of the other
structures, FKPs with the formatting, and a piece table if the file was
fast-saved), but everything is big-endian, the FIB has a different layout,
and the text is in the MacRoman character set.  Unlike for Word for
Windows 1.x and 2.0, we read the style sheet.

There is no official documentation of the format.  This is based on
libmwaw's import filter.
-}
module Text.Pandoc.Readers.Doc.Mac
  ( MacDoc(..)
  , isMacWord
  , readMacDoc
  , readMacPicture
  ) where

import Control.Monad (guard, replicateM, when)
import Data.Binary.Get
import Data.Bits (shiftR, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
import Data.List (zip4)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Fib (WordVersion (..))
import Text.Pandoc.Readers.Doc.Fkp (ChpxRun, FcRuns, PapxRun (..))
import Text.Pandoc.Readers.Doc.Picture (Picture (..))
import Text.Pandoc.Readers.Doc.Pieces
import Text.Pandoc.Readers.Doc.Props (Style (..), Stylesheet (..))
import Text.Pandoc.Readers.Doc.Sprm (macChpx, parseGrpprlFor)

-- | The parts of a Word for Macintosh document, in the form used for
-- other versions.
data MacDoc = MacDoc
  { macClx       :: Clx
  , macCcpText   :: Int           -- ^ length of the main text
  , macStyles    :: Stylesheet
  , macChpxRuns  :: FcRuns ChpxRun
  , macPapxRuns  :: FcRuns PapxRun
  , macNotes     :: [(Int, (Int, Int))]
    -- ^ footnotes: CP of the reference, CP range of the text
  , macFonts     :: IM.IntMap Text  -- ^ font names, by font number
  , macTextWidth :: Int           -- ^ width of the text area, twips
  , macTitle     :: Text          -- ^ from the summary information (Word 5)
  , macAuthor    :: Text
  }

-- | Is this a Word for Macintosh 4 or 5 file?
isMacWord :: B.ByteString -> Bool
isMacWord bs = B.take 4 bs `elem` ["\xFE\x37\0\x1C", "\xFE\x37\0\x23"]

-- | A structure in the file: its offset and size.
type Zone = (Int, Int)

readMacDoc :: B.ByteString -> Either Text MacDoc
readMacDoc bs = do
  nFib <- u8 bs 3
  status <- u8 bs 0x0A
  (fcMin, fcMac, ccpText, ccpFtn) <- parseAt 0x14 fibStart bs
  when (fcMin <= 0 || fcMac < fcMin || fcMac > B.length bs) $
    Left "invalid text position in Word for Macintosh document"
  zones <- parseAt 64 (replicateM 20 getZone) bs
  let -- Word 5 has more zones, after two unknown 16-bit integers
      moreZones = if nFib >= 0x23
                     then either (const []) id (parseAt 188 (upTo 11 getZone) bs)
                     else []
      zone n = fromMaybe (0, 0) $ listToMaybe $ drop n $ zones ++ moreZones
      fastSaved = testBit status 5
  clx <- if snd (zone 18) > 0
            then case (readMacClx bs (zone 18), fastSaved) of
                   (Right x, _) -> Right x
                   (Left err, True) -> Left err
                   (Left _, False) -> Right (simpleClx fcMin fcMac)
            else if fastSaved
                    then Left "missing piece table in fast-saved document"
                    else Right (simpleClx fcMin fcMac)
  let textLength = maximum (0 : map pcCpEnd (clxPieces clx))
      (title, author) = readSummary bs (zone 24)
      -- the text of the notes follows the main text
      noteRange (s, e) = ( ccpText + s, ccpText + min e ccpFtn )
      noteRefs = fst (readMacPlc bs (zone 2) 2)
      noteTexts = fst (readMacPlc bs (zone 3) 0)
  return MacDoc
    { macClx = clx
    , macCcpText = min ccpText textLength
    , macStyles = readMacStylesheet bs (zone 1)
    , macChpxRuns = readMacRuns bs (zone 9) chpxRun
    , macPapxRuns = readMacRuns bs (zone 10) papxRun
    , macNotes = [ (ref, noteRange (s, e))
                 | (ref, (s, e)) <- zip (take (length noteRefs - 1) noteRefs)
                                        (zip noteTexts (drop 1 noteTexts))
                 , s >= 0, e > s ]
      -- fonts have fixed numbers, but a name in the file takes precedence
    , macFonts = readMacFonts bs (zone 21) <> IM.singleton 23 "Symbol"
    , macTextWidth = readMacTextWidth bs (zone 15)
    , macTitle = title
    , macAuthor = author }
  where
    fibStart = do
      fcMin <- int32
      fcMac <- int32
      skip 8                   -- end of the data, unknown
      ccpText <- max 0 <$> int32
      ccpFtn <- max 0 <$> int32
      return (fcMin, fcMac, ccpText, ccpFtn)
    getZone = (,) <$> int32 <*> (fromIntegral <$> getWord16be)

int32 :: Get Int
int32 = fromIntegral <$> getInt32be

-- | Read a PLC: n+1 CPs (or FCs), then n data elements of the given size.
-- A malformed PLC gives empty lists.
readMacPlc :: B.ByteString -> Zone -> Int -> ([Int], [B.ByteString])
readMacPlc bs (off, size) cbData
  | size < 4 = ([], [])
  | otherwise = either (const ([], [])) id $
      slice off size bs >>= runGetStrict (macPlc size (getByteString cbData) cbData)

macPlc :: Int -> Get a -> Int -> Get ([Int], [a])
macPlc size getData cbData =
  (,) <$> replicateM (n + 1) int32 <*> replicateM n getData
  where n = (size - 4) `div` (4 + cbData)

-- * Pieces

-- | The piece of a file that was not fast-saved.
simpleClx :: Int -> Int -> Clx
simpleClx fcMin fcMac = Clx
  { clxGrpprls = []
  , clxPieces = [ macPiece 0 (fcMac - fcMin) fcMin 0 ] }

macPiece :: Int -> Int -> Int -> Word16 -> Piece
macPiece cpStart cpEnd fc prm = Piece
  { pcCpStart = cpStart
  , pcCpEnd = max cpStart cpEnd
  , pcFc = fc
  , pcCompressed = True
  , pcPrm = prm
  , pcCharset = MacRoman }

-- | The piece table: any number of grpprls (1, a 2-byte size, the
-- grpprl), then a PLC (2, a 2-byte size, the PLC), with 8 bytes for each
-- piece: two bytes of flags, the FC, and a modifier.  If the high bit of
-- the modifier is set, the rest is the index of a grpprl; otherwise it is
-- a sprm with a one-byte operand, for which we add a grpprl.
readMacClx :: B.ByteString -> Zone -> Either Text Clx
readMacClx bs (off, size) = slice off size bs >>= runGetStrict (clx [])
  where
    clx acc = do
      clxt <- getWord8
      size' <- fromIntegral <$> getWord16be
      case clxt of
        1 -> getByteString size' >>= clx . (: acc)
        2 | size' >= 4 -> do
          (cps, pcds) <- macPlc size' pcd 8
          let grpprls = reverse acc
              inline = [ B.pack [fromIntegral (m `shiftR` 8), fromIntegral m]
                       | (_, m) <- pcds, isInline m ]
          return Clx
            { clxGrpprls = grpprls ++ inline
            , clxPieces = mkPieces (length grpprls)
                            (zip (zip cps (drop 1 cps)) pcds) }
        _ -> fail "invalid piece table"
    pcd = do
      skip 2
      (,) <$> int32 <*> getWord16be
    isInline m = m /= 0 && not (testBit m 15)
    -- the first argument is the index of the next inline grpprl
    mkPieces _ [] = []
    mkPieces next (((cp0, cp1), (fc, m)) : rest)
      | isInline m = macPiece cp0 cp1 fc (prm next) : mkPieces (next + 1) rest
      | m == 0     = macPiece cp0 cp1 fc 0 : mkPieces next rest
      | otherwise  = macPiece cp0 cp1 fc (prm (fromIntegral (m .&. 0x7FFF))) :
                       mkPieces next rest
    -- as in later versions, a Prm with bit 0 set has the index of a grpprl
    prm :: Int -> Word16
    prm i | i <= 0x7FFF = fromIntegral (2 * i + 1)
          | otherwise = 0

-- * Formatting

-- | The formatting runs from FKPs, 512-byte pages found through a bin
-- table (a PLC with 2-byte page numbers).  A page has n+1 FCs, then n
-- bytes that point to the formatting; n is in the last byte.  A page may
-- cover only the start of the range that the bin table gives for it; in
-- that case the following page continues it.
readMacRuns :: B.ByteString -> Zone -> (B.ByteString -> Int -> a) -> FcRuns a
readMacRuns bs zone entry = M.fromList $ concat
  [ pageRuns fcStart fcEnd pn
  | (fcStart, fcEnd, Right pn) <- zip3 fcs (drop 1 fcs)
                                    (map (runGetStrict getWord16be) pns) ]
  where
    (fcs, pns) = readMacPlc bs zone 2
    pageRuns fcStart fcEnd pn = either (const []) id $ do
      page <- slice (fromIntegral pn * 512) 512 bs
      let n = fromIntegral (B.last page) :: Int
      limits <- runGetStrict (replicateM (n + 1) int32) page
      offs <- slice (4 * (n + 1)) n page
      let runs = [ (s, (e, entry page (2 * fromIntegral off)))
                 | (s, e, off) <- zip3 limits (drop 1 limits) (B.unpack offs)
                 , e > s ]
          fcNext = maximum (fcStart : limits)
      return $ if take 1 limits /= [fcStart] || fcNext <= fcStart
                  then []     -- not a page that starts here
                  else runs ++ if fcNext < fcEnd && pn < maxBound
                                  then pageRuns fcNext fcEnd (pn + 1)
                                  else []

-- | Character formatting at an offset in an FKP: a one-byte size, then a
-- CHPX.  The offset 0 means no formatting.
chpxRun :: B.ByteString -> Int -> ChpxRun
chpxRun _ 0 = []
chpxRun page off = either (const []) macChpx $ do
  cb <- fromIntegral <$> u8 page off
  slice (off + 1) cb page

-- | Paragraph formatting at an offset in an FKP: a one-byte size in words,
-- then a style code, 6 bytes with the height of the paragraph, and sprms.
papxRun :: B.ByteString -> Int -> PapxRun
papxRun _ 0 = PapxRun 0 []
papxRun page off = either (const (PapxRun 0 [])) id $ do
  cw <- fromIntegral <$> u8 page off
  papx <- slice (off + 1) (min (2 * cw) (510 - off)) page
  stc <- u8 papx 0
  return $ PapxRun (fromIntegral stc) (parseGrpprlFor WordMac (B.drop 7 papx))

-- * Styles

-- | The style sheet has the number of built-in styles, then four parts:
-- the names, CHPXs, and PAPXs of the styles, each a 2-byte size (which
-- includes itself) followed by an item for each style; and for each style
-- the codes of the next style and the style it is based on.  An item is a
-- one-byte size and the data; a size of 0xFF means that the style isn't
-- defined.  The built-in styles come first; their codes count up to 255,
-- and those of the other styles count up from 0 (Normal).
--
-- If the style sheet is malformed, we still have the built-in styles,
-- without formatting.
readMacStylesheet :: B.ByteString -> Zone -> Stylesheet
readMacStylesheet bs (off, size) = Stylesheet $
  either (const id) IM.union (slice off size bs >>= runGetStrict stsh)
    builtinStyles
  where
    stsh = do
      nBuiltin <- fromIntegral <$> getWord16be
      names <- part
      chpxs <- part
      papxs <- part
      nStyles <- fromIntegral <$> getWord16be
      bases <- upTo nStyles (getWord8 *> (fromIntegral <$> getWord8))
      return $ IM.fromList
        [ (stc, Style { stSti = maybe userDefined stSti builtin
                      , stStk = 1
                      , stBase = if base == noStyle then 0x0FFF else base
                      , stName = case (decodeMac name, builtin) of
                                   ("", Just st) -> stName st
                                   ("", Nothing) -> "Style " <>
                                                      T.pack (show stc)
                                   (nm, _) -> nm
                      , stPapx = parseGrpprlFor WordMac
                                   (B.drop 7 (fromMaybe "" papx))
                      , stChpx = maybe [] macChpx chpx })
        | (i, mbname, chpx, papx) <- zip4 [0 ..] names
                                       (chpxs ++ repeat Nothing)
                                       (papxs ++ repeat Nothing)
        , Just name <- [mbname]
        , let stc = (i - nBuiltin) `mod` 256
              builtin = IM.lookup stc builtinStyles
              base = fromMaybe noStyle (listToMaybe (drop i bases)) ]
    part = do
      cb <- fromIntegral <$> getWord16be
      items <- getByteString (max 0 (cb - 2))
      return $ either (const []) id $ runGetStrict (untilEnd item) items
    item = do
      cb <- getWord8
      if cb == 0xFF
         then return Nothing
         else Just <$> getByteString (fromIntegral cb)

-- | The code that stands for no style, and the sti of user-defined styles.
noStyle, userDefined :: Int
noStyle = 222
userDefined = 0x0FFE

-- | The built-in styles we know, without formatting.  They have the same
-- codes as in Word 2.
builtinStyles :: IM.IntMap Style
builtinStyles = IM.fromList $
  (0, style 0 "Normal") :
  [ (255 - n, style n ("heading " <> T.pack (show n))) | n <- [1 .. 9] ] ++
  [ (stc, style userDefined name)
  | (stc, name) <- [ (245, "footnote text"), (244, "footnote reference")
                   , (243, "header"), (242, "footer") ] ]
  where
    style sti name = Style { stSti = sti, stStk = 1, stBase = 0x0FFF
                           , stName = name, stPapx = [], stChpx = [] }

-- * Other properties

-- | Decode text, dropping control characters and surrounding space.
decodeMac :: B.ByteString -> Text
decodeMac =
  T.strip . T.filter (>= ' ') . T.pack . map decodeMacRoman . B.unpack

-- | Font names (Word 5): a 2-byte count, then for each font an unknown
-- 2-byte integer, the font number, and the name (with a one-byte size).
readMacFonts :: B.ByteString -> Zone -> IM.IntMap Text
readMacFonts bs (off, size) =
  either (const IM.empty) IM.fromList $ slice off size bs >>= runGetStrict fonts
  where
    fonts = do
      n <- fromIntegral <$> getWord16be
      upTo n $ do
        skip 2
        num <- fromIntegral <$> getWord16be
        cb <- fromIntegral <$> getWord8
        name <- getByteString cb
        return (num, decodeMac name)

-- | The width of the text area, from the document properties, which start
-- with the page's height and width and the top, left, bottom, and right
-- margins.
readMacTextWidth :: B.ByteString -> Zone -> Int
readMacTextWidth bs (off, size) =
  case slice off size bs >>= runGetStrict (replicateM 6 getInt16be) of
    Right [_, pageWidth, _, left, _, right]
      | width <- fromIntegral pageWidth - fromIntegral left - fromIntegral right
      , width > 0 -> width
    _ -> 9360

-- | The title and author from the summary information (Word 5): a 2-byte
-- size, then strings with a one-byte size (0xFF if missing).
readSummary :: B.ByteString -> Zone -> (Text, Text)
readSummary bs (off, size) = (field 0, field 2)
  where
    field i = maybe "" decodeMac (listToMaybe (drop i fields))
    fields = either (const []) id $
      slice off size bs >>= runGetStrict (skip 2 *> untilEnd string)
    string = do
      cb <- getWord8
      if cb == 0xFF then return "" else getByteString (fromIntegral cb)

-- * Pictures

-- | A picture at an offset in the file: a 4-byte size, a one-byte count, a
-- byte of flags, and a rectangle, then for each part a 4-byte size, 4
-- bytes of flags, a rectangle, and data in PICT format.  We use the first
-- part that has data.  (Usually there is just one.)
readMacPicture :: B.ByteString -> Int -> Maybe Picture
readMacPicture bs off = either (const Nothing) id $ parseAt off picture bs
  where
    picture = do
      skip 4
      n <- fromIntegral <$> getWord8
      skip 1
      size <- rect
      parts <- upTo (min 4 n) $ do
        cb <- fromIntegral <$> getInt32be
        skip 4
        partSize <- rect
        contents <- if cb < 16 then fail "invalid size"
                               else getByteString (cb - 16)
        return (partSize, contents)
      return $ do
        (partSize, contents) <- listToMaybe
          [ p | p@(_, c) <- parts, B.length c > 10 ]
        let (w, h) = if fst size > 0 && snd size > 0 then size else partSize
        guard (w >= 0 && h >= 0)
        return Picture { -- a PICT file starts with 512 unused bytes
                         picContents = B.replicate 512 0 <> contents
                       , picExtension = ".pict"
                       , picMimeType = "image/x-pict"
                       , picWidth = 20 * w      -- from points to twips
                       , picHeight = 20 * h
                       , picDescription = "" }
    rect = do
      [top, left, bottom, right] <- replicateM 4 (fromIntegral <$> getInt16be)
      return (right - left, bottom - top) :: Get (Int, Int)
