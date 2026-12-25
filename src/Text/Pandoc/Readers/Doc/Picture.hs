{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Picture
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Inline pictures of a legacy Word (@.doc@) file: a PICF header in the
@Data@ stream ([MS-DOC] 2.9.192 PICFAndOfficeArtData) followed by
OfficeArt records containing the image itself as a BLIP ([MS-ODRAW]
2.2.15 OfficeArtInlineSpContainer, 2.2.23 OfficeArtBlip).
-}
module Text.Pandoc.Readers.Doc.Picture
  ( Picture(..)
  , readPicture
  , Drawings
  , readDrawings
  , floatingPicture
  ) where

import qualified Codec.Compression.Zlib.Internal as Zlib
import Control.Monad (guard, replicateM, unless)
import Data.Binary.Get
import Data.Bits (shiftL, shiftR, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16)
import Text.Pandoc.Readers.Doc.Bytes

data Picture = Picture
  { picContents    :: B.ByteString
  , picExtension   :: Text    -- ^ e.g. @.png@
  , picMimeType    :: Text
  , picWidth       :: Int     -- ^ display width, twips
  , picHeight      :: Int     -- ^ display height, twips
  , picDescription :: Text    -- ^ alternative text, if any
  } deriving (Show)

-- | An OfficeArt record: version, instance, type, and contents.
data Record = Record
  { recVer      :: !Int
  , recInstance :: !Int
  , recType     :: !Word16
  , recData     :: B.ByteString
  }

-- | Read the picture whose PICF is at the given offset in the Data
-- stream.  BLIPs that are not embedded are looked up at their offset in
-- the WordDocument stream (the "delay stream").
readPicture :: B.ByteString -> B.ByteString -> Int -> Maybe Picture
readPicture dataStream wordDoc loc = do
  (lcb, hdrLen, dxaGoal, dyaGoal, mx, my) <-
    eitherToMaybe (parseAt loc getPicf dataStream)
  -- the OfficeArt data runs to the end of the PICFAndOfficeArtData
  let body = B.take (lcb - hdrLen) (B.drop (loc + hdrLen) dataStream)
      records = allRecords (parseRecords body)
  (contents, ext, mime) <- listToMaybe
    [ b | r <- records
        , Just b <- [ if recType r == 0xF007
                         then fbseBlip wordDoc r
                         else decodeBlip r ] ]
  let scale goal m = if m == 0 then goal else goal * m `div` 1000
  return Picture { picContents = contents
                 , picExtension = ext
                 , picMimeType = mime
                 , picWidth = scale dxaGoal mx
                 , picHeight = scale dyaGoal my
                 , picDescription = fromMaybe "" $ listToMaybe
                     [ d | r <- records, recType r == 0xF00B
                         , Just d <- [description r] ] }

-- | A PICF (68 bytes), and for MM_SHAPEFILE pictures the file name that
-- follows it.  Returns the total size, the size of the header (with the
-- name), and the size and scaling of the picture.
getPicf :: Get (Int, Int, Int, Int, Int, Int)
getPicf = do
  lcb <- fromIntegral <$> getInt32le
  cbHeader <- getWord16le
  unless (cbHeader == 0x44 && lcb > 0x44) $ fail "invalid PICF"
  mm <- getWord16le
  skip 20                  -- rest of mfpf, innerHeader
  dxaGoal <- fromIntegral <$> getInt16le
  dyaGoal <- fromIntegral <$> getInt16le
  mx <- fromIntegral <$> getWord16le
  my <- fromIntegral <$> getWord16le
  skip 32                  -- rest of picmid, cProps
  nameLen <- if mm == 0x66
                then (+ 1) . fromIntegral <$> getWord8
                else return 0
  return (lcb, 0x44 + nameLen, dxaGoal, dyaGoal, mx, my)

-- | The pictures in the drawing data of the main document: the BLIP
-- store of the drawing group, and the shapes (by shape id) with their
-- BLIP index and description.
data Drawings = Drawings
  { drBlips  :: IM.IntMap (B.ByteString, Text, Text)  -- ^ by 1-based index
  , drShapes :: IM.IntMap (Int, Text)
  }

-- | Read the OfficeArtContent at fcDggInfo in the table stream: an
-- OfficeArtDggContainer, then OfficeArtWordDrawings, each a one-byte
-- dgglbl (0 for the main document) and an OfficeArtDgContainer.  BLIPs
-- that are not embedded are in the WordDocument stream.
readDrawings :: B.ByteString -> B.ByteString -> (Int, Int) -> Drawings
readDrawings table wordDoc (fc, lcb) =
  case slice fc lcb table >>= runGetStrict officeArtContent of
    Left _ -> Drawings IM.empty IM.empty
    Right (dgg, drawings) ->
      let bstore = [ r | r <- allRecords [dgg], recType r == 0xF001 ]
          blips = IM.fromList
            [ (i, b) | (i, fbse) <- zip [1 ..]
                         (concatMap (parseRecords . recData) bstore)
                     , Just b <- [fbseBlip wordDoc fbse] ]
          shapes = IM.fromList
            [ (spid, (pib, fromMaybe "" (listToMaybe
                                [ d | p <- props, Just d <- [description p] ])))
            | (0, dg) <- drawings   -- dgglbl 0: the main document
            , sp <- allRecords [dg], recType sp == 0xF004
            , let children = parseRecords (recData sp)
                  props = [ c | c <- children
                              , recType c `elem` [0xF00B, 0xF121, 0xF122] ]
            , spid <- take 1 [ fromIntegral s | c <- children
                                              , recType c == 0xF00A
                                              , Right s <- [u32 (recData c) 0] ]
            , pib <- take 1 [ v | p <- props, Just v <- [simpleProp 0x0104 p] ] ]
      in Drawings blips shapes
  where
    officeArtContent = (,) <$> getRecord
                           <*> untilEnd ((,) <$> getWord8 <*> getRecord)

-- | The picture for the shape with the given id, displayed at the given
-- size (twips).
floatingPicture :: Drawings -> Int -> Int -> Int -> Maybe Picture
floatingPicture drawings spid width height = do
  (pib, descr) <- IM.lookup spid (drShapes drawings)
  (contents, ext, mime) <- IM.lookup pib (drBlips drawings)
  return Picture { picContents = contents
                 , picExtension = ext
                 , picMimeType = mime
                 , picWidth = width
                 , picHeight = height
                 , picDescription = descr }

-- | The properties in a property table (OfficeArtFOPT and its secondary
-- and tertiary variants): each is an id with either a value or, for
-- complex properties, data stored after the table.  Truncated complex
-- data is cut short rather than discarding the table.
properties :: Record -> [(Word16, Either Int B.ByteString)]
properties r =
  case runGetOrFail (replicateM (recInstance r) fopte)
                    (BL.fromStrict (recData r)) of
    Left _ -> []
    Right (rest, _, entries) -> complexData (BL.toStrict rest) entries
  where
    fopte = (,) <$> getWord16le <*> (fromIntegral <$> getWord32le)
    complexData _ [] = []
    complexData bs ((opid, op) : es)
      | testBit opid 15 =
          let (d, bs') = B.splitAt op bs
          in (opid .&. 0x3FFF, Right d) : complexData bs' es
      | otherwise = (opid .&. 0x3FFF, Left op) : complexData bs es

-- | The value of a simple (non-complex) property in a property table.
simpleProp :: Word16 -> Record -> Maybe Int
simpleProp pid r = listToMaybe [ v | (p, Left v) <- properties r, p == pid ]

-- | The wzDescription property (0x0381): a complex UTF-16 property.
description :: Record -> Maybe Text
description r = listToMaybe
  [ T.dropWhileEnd (== '\0') (decodeUtf16LEWith lenientDecode d)
  | (0x0381, Right d) <- properties r ]

eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe = either (const Nothing) Just

-- | An OfficeArt record: an 8-byte header (version and instance, type,
-- length), then the contents.
getRecord :: Get Record
getRecord = do
  verInst <- getWord16le
  typ <- getWord16le
  len <- fromIntegral <$> getWord32le
  contents <- getByteString len
  return Record { recVer = fromIntegral (verInst .&. 0x0F)
                , recInstance = fromIntegral (verInst `shiftR` 4)
                , recType = typ
                , recData = contents }

-- | Parse a sequence of records; stops at the first malformed one.
parseRecords :: B.ByteString -> [Record]
parseRecords = either (const []) id . runGetStrict (untilEnd getRecord)

-- | Records and, recursively, the records inside containers.
allRecords :: [Record] -> [Record]
allRecords = concatMap expand
  where
    expand r
      | recVer r == 0x0F = r : allRecords (parseRecords (recData r))
      | otherwise = [r]

-- | The BLIP of an OfficeArtFBSE: embedded after the 36-byte header and
-- name, or else at foDelay in the delay stream.
fbseBlip :: B.ByteString -> Record -> Maybe (B.ByteString, Text, Text)
fbseBlip delayStream r = do
  (size, foDelay, cbName) <- eitherToMaybe (runGetStrict fbse (recData r))
  let embedded = B.drop (36 + cbName) (recData r)
  blip <- if not (B.null embedded)
             then Just embedded
             else do guard (size > 0)
                     eitherToMaybe (slice foDelay size delayStream)
  listToMaybe (parseRecords blip) >>= decodeBlip
  where
    fbse = do
      skip 20              -- btWin32, btMacOS, rgbUid, tag
      size <- fromIntegral <$> getWord32le
      skip 4               -- cRef
      foDelay <- fromIntegral <$> getWord32le
      skip 1               -- unused1
      cbName <- fromIntegral <$> getWord8
      return (size, foDelay, cbName)

-- | Image data, file extension, and MIME type of a BLIP record.  An odd
-- instance means the record has a second 16-byte UID.
decodeBlip :: Record -> Maybe (B.ByteString, Text, Text)
decodeBlip r =
  case recType r of
    0xF01D -> bitmap ".jpg" "image/jpeg"
    0xF02A -> bitmap ".jpg" "image/jpeg"
    0xF01E -> bitmap ".png" "image/png"
    0xF029 -> bitmap ".tiff" "image/tiff"
    0xF01F -> do (dib, _, _) <- bitmap ".bmp" "image/bmp"
                 bmp <- dibToBmp dib
                 return (bmp, ".bmp", "image/bmp")
    0xF01A -> metafile ".emf" "image/x-emf"
    0xF01B -> metafile ".wmf" "image/x-wmf"
    0xF01C -> metafile ".pict" "image/x-pict"
    _ -> Nothing
  where
    uids = if odd (recInstance r) then 32 else 16
    -- bitmaps: UIDs, a one-byte tag, then the image
    bitmap :: Text -> Text -> Maybe (B.ByteString, Text, Text)
    bitmap ext mime = do
      let img = B.drop (uids + 1) (recData r)
      guard (not (B.null img))
      return (img, ext, mime)
    -- metafiles: UIDs, a 34-byte header, then the (maybe compressed) data
    metafile :: Text -> Text -> Maybe (B.ByteString, Text, Text)
    metafile ext mime = do
      (compression, raw) <- eitherToMaybe $ parseAt uids metafileData (recData r)
      img <- if compression == 0 then safeDecompress raw else Just raw
      return (img, ext, mime)
    metafileData = do
      skip 28              -- cbSize, rcBounds, ptSize
      cbSave <- fromIntegral <$> getWord32le
      compression <- getWord8
      skip 1               -- filter
      raw <- getByteString cbSave
      return (compression, raw)

-- | Add a BITMAPFILEHEADER to a device-independent bitmap.
dibToBmp :: B.ByteString -> Maybe B.ByteString
dibToBmp dib = do
  (headerSize, bitCount, compression, clrUsed) <-
    eitherToMaybe (runGetStrict bitmapInfoHeader dib)
  let colors | clrUsed > 0 = clrUsed
             | bitCount <= 8 = 1 `shiftL` bitCount
             | otherwise = 0 :: Int
      masks = if compression == 3 && headerSize == 40 then 12 else 0
      offset = 14 + headerSize + masks + 4 * colors
      le32 n = B.pack [ fromIntegral (n `shiftR` s) | s <- [0, 8, 16, 24] ]
  return $ B.concat [ "BM", le32 (14 + B.length dib), le32 (0 :: Int)
                    , le32 offset, dib ]
  where
    bitmapInfoHeader = do
      headerSize <- fromIntegral <$> getWord32le
      skip 10              -- biWidth, biHeight, biPlanes
      bitCount <- fromIntegral <$> getWord16le
      compression <- getWord32le
      skip 12              -- biSizeImage, biXPelsPerMeter, biYPelsPerMeter
      clrUsed <- fromIntegral <$> getWord32le
      return (headerSize :: Int, bitCount, compression, clrUsed)

-- | Decompress a zlib stream, returning Nothing on malformed input.
safeDecompress :: B.ByteString -> Maybe B.ByteString
safeDecompress bs = fmap B.concat $
  Zlib.foldDecompressStreamWithInput
    (\chunk rest -> (chunk :) <$> rest)
    (const (Just []))
    (const Nothing)
    (Zlib.decompressST Zlib.zlibFormat Zlib.defaultDecompressParams)
    (BL.fromStrict bs)
