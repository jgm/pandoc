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
  , WordVersion(..)
  , readFib
  , readOldFib
  , fcLcb
  ) where

import Control.Monad (replicateM, unless, when)
import Data.Binary.Get
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import Data.Text (Text)
import Data.Word (Word16)
import Text.Pandoc.Readers.Doc.Bytes

-- | The version of the file format.  'Word8' covers Word 97 and later,
-- the format described by [MS-DOC]; the others are older formats, whose
-- FIBs are normalized here to the Word 97 layout, except that Word for DOS
-- and Word for Macintosh (4 and 5) files are read by
-- "Text.Pandoc.Readers.Doc.Dos" and "Text.Pandoc.Readers.Doc.Mac".
data WordVersion = WordDos | WordMac | Word1 | Word2 | Word6 | Word8
  deriving (Show, Eq, Ord)

data Fib = Fib
  { fibVersion    :: WordVersion
  , fibNFib       :: Word16
  , fibComplex    :: Bool   -- ^ fast-saved: text is in a piece table
  , fibFcMin      :: Int    -- ^ start of the text (if not complex)
  , fibFcMac      :: Int    -- ^ end of the text (if not complex)
  , fibPnChpFirst :: Int    -- ^ first CHPX FKP page (Word 2, 6)
  , fibPnPapFirst :: Int    -- ^ first PAPX FKP page (Word 2, 6)
  , fibCpnBteChp  :: Int    -- ^ number of CHPX FKP pages (Word 1, 2, 6)
  , fibCpnBtePap  :: Int    -- ^ number of PAPX FKP pages (Word 1, 2, 6)
  , fibTable1     :: Bool   -- ^ table stream is @1Table@ (else @0Table@)
  , fibEncrypted  :: Bool
  , fibObfuscated :: Bool
  , fibMacText    :: Bool   -- ^ 8-bit text is MacRoman (Word 6 or earlier)
  , fibMacTables  :: Bool   -- ^ the same for strings outside the text
  , fibCcpText    :: Int
  , fibCcpFtn     :: Int
  , fibCcpHdd     :: Int
  , fibCcpMcr     :: Int
  , fibCcpAtn     :: Int
  , fibCcpEdn     :: Int
  , fibCcpTxbx    :: Int
  , fibCcpHdrTxbx :: Int
  , fibRgFcLcb    :: [(Int, Int)]
    -- ^ (fc, lcb) pairs, in the table stream, at their Word 97 indices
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

-- | Read the FIB at the start of a WordDocument stream (Word 6 and later).
readFib :: B.ByteString -> Either Text Fib
readFib = runGetStrict $ do
  wIdent <- lookAhead getWord16le
  if wIdent == 0xA5DC || (wIdent >= 0xA697 && wIdent <= 0xA699)
     then fib6
     else fib8

-- | Read the FIB at the start of a Word for Windows 1.x or 2.0 file, which
-- (unlike later formats) is not a compound file.
readOldFib :: B.ByteString -> Either Text Fib
readOldFib = runGetStrict $ do
  wIdent <- lookAhead getWord16le
  case wIdent of
    0xA59B -> fib2 Word1
    0xA59C -> fib2 Word1    -- Word 1 for OS/2
    0xA5DB -> fib2 Word2
    _ -> fail "not a Word document (bad FIB signature)"

-- | The start of the FIB of Word 6 and earlier, up to the (fc, lcb)
-- pairs: version, flags, fcMin, fcMac, and the eight ccp counts.
fibStart :: WordVersion -> Get Fib
fibStart version = do
  skip 2                   -- wIdent
  nFib <- getWord16le
  skip 6                   -- nProduct, lid, pnNext
  flags <- getWord16le
  skip 8                   -- nFibBack, lKey, envr
  -- character sets of the text and of other strings: 0 for the Windows
  -- one, 0x100 for the Macintosh one
  chse <- getWord16le
  chseTables <- getWord16le
  fcMin <- fromIntegral <$> getInt32le
  fcMac <- fromIntegral <$> getInt32le
  skip 20                  -- cbMac, four reserved longs
  [ccpText, ccpFtn, ccpHdd, ccpMcr, ccpAtn, ccpEdn, ccpTxbx, ccpHdrTxbx] <-
    replicateM 8 (fromIntegral . max 0 <$> getInt32le)
  skip 4                   -- reserved
  return Fib { fibVersion = version
             , fibNFib = nFib
             , fibComplex = flags .&. 0x0004 /= 0
             , fibFcMin = fcMin
             , fibFcMac = fcMac
             , fibPnChpFirst = 0, fibPnPapFirst = 0
             , fibCpnBteChp = 0, fibCpnBtePap = 0
             , fibTable1 = False
             , fibEncrypted = flags .&. 0x0100 /= 0
             , fibObfuscated = False
             , fibMacText = chse == 0x0100
             , fibMacTables = chseTables == 0x0100
             , fibCcpText = ccpText, fibCcpFtn = ccpFtn, fibCcpHdd = ccpHdd
             , fibCcpMcr = ccpMcr, fibCcpAtn = ccpAtn, fibCcpEdn = ccpEdn
             , fibCcpTxbx = ccpTxbx, fibCcpHdrTxbx = ccpHdrTxbx
             , fibRgFcLcb = [] }

-- | Word 6.0 and Word 95.  The (fc, lcb) pairs, with 4-byte lcbs, follow
-- the Word 97 order up to fcSttbfAtnbkmk (index 37); then come four
-- 2-byte FKP fields, and pairs for the drawing objects of Word 6 (which
-- Word 97 doesn't have) followed by pairs matching Word 97 indices 40-61.
fib6 :: Get Fib
fib6 = do
  fib <- fibStart Word6
  pairs <- replicateM 38 pair
  skip 2
  [pnChp, pnPap, cpnChp, cpnPap] <- replicateM 4 (fromIntegral <$> getWord16le)
  later <- upTo 24 pair
  return fib
    { fibPnChpFirst = pnChp, fibPnPapFirst = pnPap
    , fibCpnBteChp = cpnChp, fibCpnBtePap = cpnPap
    , fibRgFcLcb = pairs ++ [(0, 0), (0, 0)] ++ drop 2 later }
  where
    pair = (,) <$> (fromIntegral <$> getInt32le)
               <*> (fromIntegral . max 0 <$> getInt32le)

-- | Word for Windows 1.x and 2.0: (fc, lcb) pairs with 2-byte lcbs, in the
-- Word 97 order up to fcSttbfAtnbkmk, except that Word 1 lacks fcPrDrvr
-- and fcPrEnvLand.  Then come the FKP fields (Word 1 lacks the first-page
-- fields).
fib2 :: WordVersion -> Get Fib
fib2 version = do
  fib <- fibStart version
  first <- replicateM 27 pair       -- fcStshfOrig .. fcSttbfMcr
  printer <- if version == Word2
                then replicateM 3 pair
                else (\p -> [(0, 0), p, (0, 0)]) <$> pair
  rest <- replicateM 8 pair         -- fcWss .. fcSttbfAtnbkmk
  when (version == Word1) $ skip 4
  skip 2
  (pnChp, pnPap) <- if version == Word2
                       then (,) <$> word <*> word
                       else return (0, 0)
  cpnChp <- word
  cpnPap <- word
  return fib
    { fibPnChpFirst = pnChp, fibPnPapFirst = pnPap
    , fibCpnBteChp = cpnChp, fibCpnBtePap = cpnPap
    , fibRgFcLcb = first ++ printer ++ rest }
  where
    pair = (,) <$> (fromIntegral <$> getInt32le)
               <*> (fromIntegral <$> getWord16le)
    word = fromIntegral <$> getWord16le

-- | Word 97 and later ([MS-DOC] 2.5.1).
fib8 :: Get Fib
fib8 = do
  wIdent <- getWord16le
  unless (wIdent == 0xA5EC) $ fail "not a Word document (bad FIB signature)"
  nFib <- getWord16le
  skip 6                   -- unused, lid, pnNext
  flags <- getWord16le
  skip 12                  -- rest of FibBase up to fcMin
  fcMin <- fromIntegral <$> getInt32le
  fcMac <- fromIntegral <$> getInt32le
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
  return Fib { fibVersion = Word8
             , fibNFib = nFib
             , fibComplex = True
             , fibFcMin = fcMin
             , fibFcMac = fcMac
             , fibPnChpFirst = 0, fibPnPapFirst = 0
             , fibCpnBteChp = 0, fibCpnBtePap = 0
             , fibTable1 = flags .&. 0x0200 /= 0
             , fibEncrypted = flags .&. 0x0100 /= 0
             , fibObfuscated = flags .&. 0x8000 /= 0
             , fibMacText = False
             , fibMacTables = False
             , fibCcpText = ccpText
             , fibCcpFtn = ccpFtn
             , fibCcpHdd = ccpHdd
             , fibCcpMcr = ccpMcr
             , fibCcpAtn = ccpAtn
             , fibCcpEdn = ccpEdn
             , fibCcpTxbx = ccpTxbx
             , fibCcpHdrTxbx = ccpHdrTxbx
             , fibRgFcLcb = pairs }
