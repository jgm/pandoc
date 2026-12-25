{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Fib
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

The File Information Block (FIB) at the start of the @WordDocument@
stream of a legacy Word (@.doc@) file ([MS-DOC] 2.5.1).
-}
module Text.Pandoc.Readers.Doc.Fib
  ( Fib(..)
  , FcLcb(..)
  , readFib
  , fcLcb
  ) where

import Control.Monad (replicateM, unless)
import Data.Binary.Get
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import Data.Text (Text)
import Data.Word (Word16)
import Text.Pandoc.Readers.Doc.Bytes

data Fib = Fib
  { fibNFib       :: Word16
  , fibTable1     :: Bool   -- ^ table stream is @1Table@ (else @0Table@)
  , fibEncrypted  :: Bool
  , fibObfuscated :: Bool
  , fibCcpText    :: Int
  , fibCcpFtn     :: Int
  , fibCcpHdd     :: Int
  , fibCcpMcr     :: Int
  , fibCcpAtn     :: Int
  , fibCcpEdn     :: Int
  , fibCcpTxbx    :: Int
  , fibCcpHdrTxbx :: Int
  , fibRgFcLcb    :: [(Int, Int)]  -- ^ (fc, lcb) pairs, in table stream
  } deriving (Show)

-- | Indices into @fibRgFcLcbBlob@ ([MS-DOC] 2.5.6 FibRgFcLcb97).
data FcLcb
  = FcStshfOrig | FcStshf | FcPlcffndRef | FcPlcffndTxt | FcPlcfandRef
  | FcPlcfandTxt | FcPlcfSed | FcPlcfHdd | FcPlcfBteChpx | FcPlcfBtePapx
  | FcSttbfFfn | FcPlcfFldMom | FcSttbfBkmk | FcPlcfBkf | FcPlcfBkl | FcDop | FcClx
  | FcGrpXstAtnOwners | FcSttbfAtnBkmk | FcPlcfAtnBkf | FcPlcfAtnBkl
  | FcSttbfRMark
  | FcPlcSpaMom | FcPlcfendRef | FcPlcfendTxt | FcDggInfo | FcPlcftxbxTxt
  | FcPlfLst | FcPlfLfo | FcAtrdExtra
  deriving (Show, Eq)

fcLcbIndex :: FcLcb -> Int
fcLcbIndex x = case x of
  FcStshfOrig   -> 0
  FcStshf       -> 1
  FcPlcffndRef  -> 2
  FcPlcffndTxt  -> 3
  FcPlcfandRef  -> 4
  FcPlcfandTxt  -> 5
  FcPlcfSed     -> 6
  FcPlcfHdd     -> 11
  FcPlcfBteChpx -> 12
  FcPlcfBtePapx -> 13
  FcSttbfFfn    -> 15
  FcPlcfFldMom  -> 16
  FcSttbfBkmk   -> 21
  FcPlcfBkf     -> 22
  FcPlcfBkl     -> 23
  FcDop         -> 31
  FcClx         -> 33
  FcGrpXstAtnOwners -> 36
  FcSttbfAtnBkmk -> 37
  FcPlcSpaMom   -> 40
  FcPlcfAtnBkf  -> 42
  FcPlcfAtnBkl  -> 43
  FcSttbfRMark  -> 51
  FcPlcfendRef  -> 46
  FcPlcfendTxt  -> 47
  FcDggInfo     -> 50
  FcPlcftxbxTxt -> 56
  FcPlfLst      -> 73
  FcPlfLfo      -> 74
  FcAtrdExtra   -> 111  -- FibRgFcLcb2002

-- | Look up an (fc, lcb) pair; @(0, 0)@ if the FIB is too short to have it.
fcLcb :: Fib -> FcLcb -> (Int, Int)
fcLcb fib x =
  case drop (fcLcbIndex x) (fibRgFcLcb fib) of
    (p:_) -> p
    []    -> (0, 0)

readFib :: B.ByteString -> Either Text Fib
readFib = runGetStrict $ do
  wIdent <- getWord16le
  unless (wIdent == 0xA5EC) $ fail "not a Word document (bad FIB signature)"
  nFib <- getWord16le
  skip 6                   -- unused, lid, pnNext
  flags <- getWord16le
  skip 20                  -- rest of FibBase (32 bytes)
  csw <- fromIntegral <$> getWord16le
  skip (2 * csw)           -- fibRgW
  cslw <- fromIntegral <$> getWord16le
  unless (cslw >= 11) $ fail "FIB too short"
  -- fibRgLw97: cbMac, two reserved fields, then the ccp counts
  skip 12
  [ccpText, ccpFtn, ccpHdd, ccpMcr, ccpAtn, ccpEdn, ccpTxbx, ccpHdrTxbx] <-
    replicateM 8 (fromIntegral . max 0 <$> getInt32le)
  skip (4 * (cslw - 11))   -- rest of fibRgLw
  cbRgFcLcb <- fromIntegral <$> getWord16le
  -- tolerate a fibRgFcLcbBlob truncated by a short stream
  pairs <- upTo cbRgFcLcb $
    (,) <$> (fromIntegral <$> getWord32le) <*> (fromIntegral <$> getWord32le)
  return Fib { fibNFib = nFib
             , fibTable1 = flags .&. 0x0200 /= 0
             , fibEncrypted = flags .&. 0x0100 /= 0
             , fibObfuscated = flags .&. 0x8000 /= 0
             , fibCcpText = ccpText
             , fibCcpFtn = ccpFtn
             , fibCcpHdd = ccpHdd
             , fibCcpMcr = ccpMcr
             , fibCcpAtn = ccpAtn
             , fibCcpEdn = ccpEdn
             , fibCcpTxbx = ccpTxbx
             , fibCcpHdrTxbx = ccpHdrTxbx
             , fibRgFcLcb = pairs }
