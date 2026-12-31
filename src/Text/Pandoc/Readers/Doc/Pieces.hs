{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Pieces
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

The piece table ([MS-DOC] 2.9.38 Clx, 2.9.177 Pcd), which maps
character positions (CPs) to text in the @WordDocument@ stream.
-}
module Text.Pandoc.Readers.Doc.Pieces
  ( Piece(..)
  , Charset(..)
  , Clx(..)
  , textCharset
  , tableCharset
  , decodeCharset
  , decodeDos
  , macRomanCode
  , readClx
  , readPieces
  , cpText
  , pieceText
  , pieceFc
  , cpToFc
  ) where

import Control.Monad (replicateM, when)
import Data.Binary.Get
import Data.Bits (testBit, (.&.))
import qualified Data.ByteString as B
import Data.Char (chr)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16, Word8)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Fib

data Piece = Piece
  { pcCpStart    :: Int
  , pcCpEnd      :: Int     -- ^ exclusive
  , pcFc         :: Int     -- ^ byte offset of the text in WordDocument
  , pcCompressed :: Bool
  , pcPrm        :: Word16
  , pcCharset    :: Charset -- ^ used if the piece is compressed
  } deriving (Show, Eq)

-- | The character set of 8-bit text.
data Charset
  = FcCompressed     -- ^ the [MS-DOC] FcCompressed mapping (Word 97)
  | Cp1252           -- ^ Windows-1252 (Word 6 and earlier)
  | DosCodePage Int  -- ^ a DOS code page, with the special characters of
                     -- Word for DOS (see 'decodeDos')
  | MacRoman         -- ^ MacRoman (Word 6 for Macintosh)
  | MacWord          -- ^ MacRoman, with the special characters of Word for
                     -- Macintosh 4 and 5 (see 'decodeMacWord')
  deriving (Show, Eq)

-- | The character set of 8-bit text, and that of 8-bit strings outside the
-- text, in Word 6 and earlier.
textCharset, tableCharset :: Fib -> Charset
textCharset fib = if fibMacText fib then MacRoman else Cp1252
tableCharset fib = if fibMacTables fib then MacRoman else Cp1252

data Clx = Clx
  { clxGrpprls :: [B.ByteString]  -- ^ from the Prc records, for Prm1
  , clxPieces  :: [Piece]
  } deriving (Show)

-- | The pieces of the text.  Word 97 files always have a piece table;
-- in older formats, only fast-saved ("complex") files do, and otherwise
-- the text is a single run of 8-bit characters from fcMin to fcMac.
readPieces :: Fib -> B.ByteString -> Either Text Clx
readPieces fib table
  | fibVersion fib == Word8 = readClx Word8 FcCompressed table (fcLcb fib FcClx)
  | fibComplex fib, snd (fcLcb fib FcClx) > 0 =
      readClx (fibVersion fib) (textCharset fib) table (fcLcb fib FcClx)
  | otherwise = Right Clx
      { clxGrpprls = []
      , clxPieces = [ Piece { pcCpStart = 0
                            , pcCpEnd = max 0 (fibFcMac fib - fibFcMin fib)
                            , pcFc = fibFcMin fib
                            , pcCompressed = True
                            , pcPrm = 0
                            , pcCharset = textCharset fib } ] }

-- | Parse a Clx from the table stream at the given offset and size: any
-- number of Prc records (0x01, a 2-byte size, a grpprl), then a Pcdt
-- (0x02, a size -- 2 bytes in Word 1 and 2, otherwise 4 -- and a PlcPcd).
readClx :: WordVersion -> Charset -> B.ByteString -> (Int, Int)
        -> Either Text Clx
readClx version charset table (fc, lcb) =
  slice fc lcb table >>= runGetStrict (clx [])
  where
    clx acc = do
      clxt <- getWord8
      case clxt of
        1 -> do
          cb <- max 0 . fromIntegral <$> getInt16le
          grpprl <- getByteString cb
          clx (grpprl : acc)
        2 -> do
          lcbPlc <- if version <= Word2
                       then fromIntegral <$> getWord16le
                       else fromIntegral <$> getWord32le
          pieces <- isolate lcbPlc (plcPcd version charset lcbPlc)
          return Clx { clxGrpprls = reverse acc, clxPieces = pieces }
        _ -> fail "invalid Clx in table stream"

-- | A PlcPcd: n+1 CPs, then n 8-byte Pcds (2 bytes of flags, an
-- FcCompressed, and a Prm).
plcPcd :: WordVersion -> Charset -> Int -> Get [Piece]
plcPcd version charset lcbPlc = do
  let n = (lcbPlc - 4) `div` 12
  when (n < 0) $ fail "invalid PlcPcd"
  cps <- replicateM (n + 1) (fromIntegral <$> getWord32le)
  pcds <- replicateM n $ do
    skip 2
    fcc <- getWord32le
    prm <- getWord16le
    return (fcc, prm)
  -- a PlcPcd whose size isn't 4 + 12n has trailing bytes
  skip (lcbPlc - 4 - 12 * n)
  return [ if version == Word8
              then let compressed = testBit fcc 30
                       fc = fromIntegral (fcc .&. 0x3FFFFFFF)
                   in Piece { pcCpStart = cp0
                            , pcCpEnd = max cp0 cp1
                            , pcFc = if compressed then fc `div` 2 else fc
                            , pcCompressed = compressed
                            , pcPrm = prm
                            , pcCharset = charset }
              -- before Word 97, the FC is a plain byte offset of 8-bit text
              else Piece { pcCpStart = cp0
                         , pcCpEnd = max cp0 cp1
                         , pcFc = fromIntegral fcc
                         , pcCompressed = True
                         , pcPrm = prm
                         , pcCharset = charset }
         |((cp0, cp1), (fcc, prm)) <- zip (zip cps (drop 1 cps)) pcds ]

-- | Text of the CP range @[start, end)@.  Parts of the range not covered
-- by any piece, or lying outside the stream, are omitted.
cpText :: B.ByteString -> [Piece] -> (Int, Int) -> Text
cpText wordDoc pieces (start, end) =
  T.concat [ pieceText wordDoc p (max start (pcCpStart p)) (min end (pcCpEnd p))
           | p <- pieces, pcCpEnd p > start, pcCpStart p < end ]

-- | Text of the CP range @[s, e)@, which must lie within the piece.
pieceText :: B.ByteString -> Piece -> Int -> Int -> Text
pieceText wordDoc p s e
  | pcCompressed p =
      decodeCharset (pcCharset p) $
        B.take (e - s) (B.drop (pieceFc p s) wordDoc)
  | otherwise =
      decodeUtf16LEWith lenientDecode $
        B.take (2 * (e - s)) (B.drop (pieceFc p s) wordDoc)

-- | Decode 8-bit text; each byte gives one character.
decodeCharset :: Charset -> B.ByteString -> Text
decodeCharset charset = T.pack . map decode . B.unpack
  where
    decode = case charset of
               FcCompressed   -> decodeCompressed
               Cp1252         -> decodeCp1252
               DosCodePage cp -> decodeDos cp
               MacRoman       -> decodeMacRoman
               MacWord        -> decodeMacWord

-- | The FC (byte offset in WordDocument) of a CP within a piece.
pieceFc :: Piece -> Int -> Int
pieceFc p cp = pcFc p + (if pcCompressed p then 1 else 2) * (cp - pcCpStart p)

-- | The FC of a CP, if some piece contains it.
cpToFc :: [Piece] -> Int -> Maybe Int
cpToFc pieces cp =
  case [ p | p <- pieces, pcCpStart p <= cp, cp < pcCpEnd p ] of
    (p:_) -> Just (pieceFc p cp)
    []    -> Nothing

-- | Decode a byte of compressed text ([MS-DOC] 2.9.73 FcCompressed).
decodeCompressed :: Word8 -> Char
decodeCompressed w = case w of
  0x82 -> '\x201A'
  0x83 -> '\x0192'
  0x84 -> '\x201E'
  0x85 -> '\x2026'
  0x86 -> '\x2020'
  0x87 -> '\x2021'
  0x88 -> '\x02C6'
  0x89 -> '\x2030'
  0x8A -> '\x0160'
  0x8B -> '\x2039'
  0x8C -> '\x0152'
  0x91 -> '\x2018'
  0x92 -> '\x2019'
  0x93 -> '\x201C'
  0x94 -> '\x201D'
  0x95 -> '\x2022'
  0x96 -> '\x2013'
  0x97 -> '\x2014'
  0x98 -> '\x02DC'
  0x99 -> '\x2122'
  0x9A -> '\x0161'
  0x9B -> '\x203A'
  0x9C -> '\x0153'
  0x9F -> '\x0178'
  _    -> chr (fromIntegral w)

-- | Decode a byte of Windows-1252 text.  (This differs from
-- 'decodeCompressed' only in the euro sign and z with caron, which the
-- [MS-DOC] mapping omits.)
decodeCp1252 :: Word8 -> Char
decodeCp1252 w = case w of
  0x80 -> '\x20AC'
  0x8E -> '\x017D'
  0x9E -> '\x017E'
  _    -> decodeCompressed w

-- | Decode a byte of Word for DOS text in the given code page.  (Only 437
-- and 850 are supported; others are treated as 437.)  Control characters
-- are mapped to those with the same meaning in later versions, or to a
-- null, which is ignored, so that each byte gives one character.
decodeDos :: Int -> Word8 -> Char
decodeDos codePage w
  | w >= 0x80 = T.index (if codePage == 850 then cp850 else cp437)
                        (fromIntegral w - 0x80)
  | w >= 0x20 = chr (fromIntegral w)
  | otherwise = case w of
      0x04 -> '\x02'    -- annotation reference
      0x05 -> '\x02'    -- footnote reference
      0x09 -> '\t'
      0x0A -> '\r'      -- paragraph end; a preceding 0x0D is ignored
      0x0B -> '\x0B'    -- line break
      0x0C -> '\x0C'    -- section or page break
      0x0E -> '\x0E'    -- column break
      0x0F -> '\x2014'  -- em dash
      0x1F -> '\x1F'    -- optional hyphen
      _    -> '\0'      -- page number, date, time, sequence marks

-- | Decode a byte of MacRoman text.
decodeMacRoman :: Word8 -> Char
decodeMacRoman w
  | w >= 0x80 = T.index macRoman (fromIntegral w - 0x80)
  | otherwise = chr (fromIntegral w)

-- | Decode a byte of Word for Macintosh 4 or 5 text.  As in 'decodeDos',
-- control characters are mapped to those with the same meaning in later
-- versions.
decodeMacWord :: Word8 -> Char
decodeMacWord w
  | w >= 0x20 = decodeMacRoman w
  | otherwise = case w of
      0x01 -> '\x01'    -- picture
      0x05 -> '\x02'    -- footnote reference
      0x06 -> '\\'      -- formula character
      0x07 -> '\x07'    -- end of table cell or row
      0x09 -> '\t'
      0x0B -> '\x0B'    -- line break
      0x0C -> '\x0C'    -- section or page break
      0x0D -> '\r'      -- paragraph end
      0x11 -> '\x2318'  -- command key
      0x1E -> '\x1E'    -- nonbreaking hyphen
      0x1F -> '\x1F'    -- optional hyphen
      _    -> '\0'      -- page number, dates, times

-- | The byte that represents a character in MacRoman, as a character;
-- characters not in MacRoman are unchanged.  This is for text in symbol
-- fonts, which don't use the MacRoman character set.
macRomanCode :: Char -> Char
macRomanCode c
  | c < '\x80' = c
  | otherwise = maybe c (chr . (+ 0x80)) (T.findIndex (== c) macRoman)

-- | The upper half of MacRoman.
macRoman :: Text
macRoman =
  "ÄÅÇÉÑÖÜáàâäãåçéèêëíìîïñóòôöõúùûü†°¢£§•¶ß®©™´¨≠ÆØ\
  \∞±≤≥¥µ∂∑∏π∫ªºΩæø¿¡¬√ƒ≈∆«»…\x00A0ÀÃÕŒœ–—“”‘’÷◊ÿŸ⁄¤‹›ﬁﬂ\
  \‡·‚„‰ÂÊÁËÈÍÎÏÌÓÔ\xF8FFÒÚÛÙıˆ˜¯˘˙˚¸˝˛ˇ"

-- | The upper halves of code pages 437 and 850.
cp437, cp850 :: Text
cp437 =
  "ÇüéâäàåçêëèïîìÄÅÉæÆôöòûùÿÖÜ¢£¥₧ƒáíóúñÑªº¿⌐¬½¼¡«»\
  \░▒▓│┤╡╢╖╕╣║╗╝╜╛┐└┴┬├─┼╞╟╚╔╩╦╠═╬╧╨╤╥╙╘╒╓╫╪┘┌█▄▌▐▀\
  \αßΓπΣσµτΦΘΩδ∞φε∩≡±≥≤⌠⌡÷≈°∙·√ⁿ²■\x00A0"
cp850 =
  "ÇüéâäàåçêëèïîìÄÅÉæÆôöòûùÿÖÜø£Ø×ƒáíóúñÑªº¿®¬½¼¡«»\
  \░▒▓│┤ÁÂÀ©╣║╗╝¢¥┐└┴┬├─┼ãÃ╚╔╩╦╠═╬¤ðÐÊËÈıÍÎÏ┘┌█▄¦Ì▀\
  \ÓßÔÒõÕµþÞÚÛÙýÝ¯´\x00AD±‗¾¶§÷¸°¨·¹³²■\x00A0"
