{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Bytes
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Bounds-checked little-endian accessors for binary data, used by the
legacy Word (@.doc@) reader.  All functions fail with an error message
rather than crashing on out-of-range access.
-}
module Text.Pandoc.Readers.Doc.Bytes
  ( u8
  , u16
  , u32
  , i16
  , i32
  , slice
  , readPlc
  , readSttb
  , readSttbRaw
  , readXsts
  , runGetStrict
  , parseAt
  , upTo
  , untilEnd
  ) where

import Control.Applicative ((<|>))
import Control.Monad (replicateM, when)
import Data.Binary.Get
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int16, Int32)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word32, Word8)
import Data.Text.Encoding (decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)

outOfRange :: Either Text a
outOfRange = Left "unexpected end of data"

u8 :: B.ByteString -> Int -> Either Text Word8
u8 bs off
  | off >= 0 && off < B.length bs = Right (B.index bs off)
  | otherwise = outOfRange

u16 :: B.ByteString -> Int -> Either Text Word16
u16 bs off
  | off >= 0 && off + 2 <= B.length bs =
      Right $ fromIntegral (B.index bs off) .|.
              (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
  | otherwise = outOfRange

u32 :: B.ByteString -> Int -> Either Text Word32
u32 bs off
  | off >= 0 && off + 4 <= B.length bs =
      Right $ foldr (\i acc -> (acc `shiftL` 8) .|.
                               fromIntegral (B.index bs (off + i)))
                    0 [0 .. 3]
  | otherwise = outOfRange

i16 :: B.ByteString -> Int -> Either Text Int16
i16 bs off = fromIntegral <$> u16 bs off

i32 :: B.ByteString -> Int -> Either Text Int32
i32 bs off = fromIntegral <$> u32 bs off

-- | Run a parser on strict input.  Failure (including running out of
-- input) is returned as an error message, never thrown.
runGetStrict :: Get a -> B.ByteString -> Either Text a
runGetStrict g bs =
  case runGetOrFail g (BL.fromStrict bs) of
    Left (_, _, err) -> Left (T.pack err)
    Right (_, _, x) -> Right x

-- | Run a parser on the input starting at the given offset.
parseAt :: Int -> Get a -> B.ByteString -> Either Text a
parseAt off g bs
  | off >= 0 && off <= B.length bs = runGetStrict g (B.drop off bs)
  | otherwise = outOfRange

-- | @slice off len bs@ returns @len@ bytes starting at @off@.
slice :: Int -> Int -> B.ByteString -> Either Text B.ByteString
slice off len bs
  | off >= 0 && len >= 0 && off + len <= B.length bs =
      Right (B.take len (B.drop off bs))
  | otherwise = outOfRange

-- | Read a PLC ([MS-DOC] 2.2.2): n+1 CPs (or FCs) followed by n data
-- elements of the given size.  Returns the positions and the data
-- elements; a malformed PLC gives empty lists.
readPlc :: B.ByteString -> (Int, Int) -> Int -> ([Int], [B.ByteString])
readPlc table (fc, lcb) cbData
  | lcb < 4 = ([], [])
  | otherwise =
      either (const ([], [])) id $ slice fc lcb table >>= runGetStrict plc
  where
    n = (lcb - 4) `div` (4 + cbData)
    plc = (,) <$> replicateM (n + 1) (fromIntegral <$> getInt32le)
              <*> replicateM n (getByteString cbData)

-- | Read an STTB string table ([MS-DOC] 2.2.4): the strings and the extra
-- data stored with each.  A malformed table gives the entries read so far.
-- The first argument decodes 8-bit strings.
readSttb :: (B.ByteString -> Text) -> B.ByteString -> (Int, Int)
         -> [(Text, B.ByteString)]
readSttb decode table plc =
  [ (if extended then decodeUtf16LEWith lenientDecode str else decode str,
     extra)
  | (extended, str, extra) <- readSttbRaw table plc ]

-- | Read an STTB, returning for each entry whether it is extended (2-byte
-- characters), the raw string bytes, and the extra data.
readSttbRaw :: B.ByteString -> (Int, Int) -> [(Bool, B.ByteString, B.ByteString)]
readSttbRaw table (fc, lcb) =
  either (const []) id $ slice fc lcb table >>= runGetStrict sttb
  where
    sttb = do
      -- an extended STTB (2-byte characters) starts with 0xFFFF
      extended <- (== 0xFFFF) <$> lookAhead getWord16le
      when extended $ skip 2
      cData <- fromIntegral <$> getWord16le
      cbExtra <- fromIntegral <$> getWord16le
      upTo cData $ do
        cch <- if extended then fromIntegral <$> getWord16le
                           else fromIntegral <$> getWord8
        str <- getByteString (if extended then 2 * cch else cch)
        extra <- getByteString cbExtra
        return (extended, str, extra)

-- | Read an array of Xst strings (a 2-byte count followed by UTF-16
-- characters) filling the given range.
readXsts :: B.ByteString -> (Int, Int) -> [Text]
readXsts table (fc, lcb) =
  either (const []) id $ slice fc lcb table >>= runGetStrict (untilEnd xst)
  where
    xst = do
      cch <- fromIntegral <$> getWord16le
      decodeUtf16LEWith lenientDecode <$> getByteString (2 * cch)

-- | Parse up to the given number of items, stopping (without failing) at
-- the first that can't be parsed.
upTo :: Int -> Get a -> Get [a]
upTo n p
  | n <= 0 = return []
  | otherwise = do
      mbx <- (Just <$> p) <|> return Nothing
      case mbx of
        Just x -> (x :) <$> upTo (n - 1) p
        Nothing -> return []

-- | Parse items until the end of input, stopping (without failing) at the
-- first that can't be parsed.
untilEnd :: Get a -> Get [a]
untilEnd p = do
  done <- isEmpty
  if done
     then return []
     else do
       mbx <- (Just <$> p) <|> return Nothing
       maybe (return []) (\x -> (x :) <$> untilEnd p) mbx
