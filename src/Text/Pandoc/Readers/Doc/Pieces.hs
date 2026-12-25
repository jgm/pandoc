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
  , Clx(..)
  , readClx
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

data Piece = Piece
  { pcCpStart    :: Int
  , pcCpEnd      :: Int     -- ^ exclusive
  , pcFc         :: Int     -- ^ byte offset of the text in WordDocument
  , pcCompressed :: Bool
  , pcPrm        :: Word16
  } deriving (Show, Eq)

data Clx = Clx
  { clxGrpprls :: [B.ByteString]  -- ^ from the Prc records, for Prm1
  , clxPieces  :: [Piece]
  } deriving (Show)

-- | Parse a Clx from the table stream at the given offset and size: any
-- number of Prc records (0x01, a 2-byte size, a grpprl), then a Pcdt
-- (0x02, a 4-byte size, a PlcPcd).
readClx :: B.ByteString -> (Int, Int) -> Either Text Clx
readClx table (fc, lcb) = slice fc lcb table >>= runGetStrict (clx [])
  where
    clx acc = do
      clxt <- getWord8
      case clxt of
        1 -> do
          cb <- max 0 . fromIntegral <$> getInt16le
          grpprl <- getByteString cb
          clx (grpprl : acc)
        2 -> do
          lcbPlc <- fromIntegral <$> getWord32le
          pieces <- isolate lcbPlc (plcPcd lcbPlc)
          return Clx { clxGrpprls = reverse acc, clxPieces = pieces }
        _ -> fail "invalid Clx in table stream"

-- | A PlcPcd: n+1 CPs, then n 8-byte Pcds (2 bytes of flags, an
-- FcCompressed, and a Prm).
plcPcd :: Int -> Get [Piece]
plcPcd lcbPlc = do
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
  return [ Piece { pcCpStart = cp0
                 , pcCpEnd = max cp0 cp1
                 , pcFc = if compressed then fc `div` 2 else fc
                 , pcCompressed = compressed
                 , pcPrm = prm }
         | ((cp0, cp1), (fcc, prm)) <- zip (zip cps (drop 1 cps)) pcds
         , let compressed = testBit fcc 30
               fc = fromIntegral (fcc .&. 0x3FFFFFFF) ]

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
      T.pack . map decodeCompressed . B.unpack $
        B.take (e - s) (B.drop (pieceFc p s) wordDoc)
  | otherwise =
      decodeUtf16LEWith lenientDecode $
        B.take (2 * (e - s)) (B.drop (pieceFc p s) wordDoc)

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
