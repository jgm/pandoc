{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Props
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Property modifiers (sprms), character and paragraph properties, and the
stylesheet of a legacy Word (@.doc@) file ([MS-DOC] 2.6, 2.9.271 STSH).
-}
module Text.Pandoc.Readers.Doc.Props
  ( Sprm(..)
  , parseGrpprl
  , parseGrpprlFor
  , word2Chpx
  , word1Chpx
  , sprmSgc
  , sprmOperandInt
  , CharProps(..)
  , defaultCharProps
  , applyChpx
  , ParaProps(..)
  , defaultParaProps
  , applyPapx
  , Style(..)
  , Stylesheet(..)
  , readStylesheet
  , lookupStyle
  , styleChain
  , styleParaProps
  , styleCharProps
  , charPropsFor
  ) where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Binary.Get
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as L
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Fib (Fib (..), WordVersion (..))
import Text.Pandoc.Readers.Doc.Pieces (decodeCharset, tableCharset)
import Text.Pandoc.Readers.Doc.Sprm

-- | The character properties we track.
data CharProps = CharProps
  { cpBold      :: !Bool
  , cpItalic    :: !Bool
  , cpStrike    :: !Bool
  , cpDStrike   :: !Bool
  , cpSmallCaps :: !Bool
  , cpCaps      :: !Bool
  , cpVanish    :: !Bool
  , cpUnderline :: !Bool
  , cpIss       :: !Int          -- ^ 0 normal, 1 superscript, 2 subscript
  , cpIstd      :: !Int          -- ^ character style
  , cpSpec      :: !Bool         -- ^ special characters (pictures, notes)
  , cpPicLoc    :: !(Maybe Int)  -- ^ offset in the Data stream
  , cpData      :: !Bool
  , cpOle2      :: !Bool
  , cpRMarkDel  :: !Bool
  , cpRMarkIns  :: !Bool
  , cpFtc       :: !Int          -- ^ font (index into SttbfFfn)
  , cpSymbol    :: !(Maybe (Int, Char))  -- ^ symbol: font and character
  , cpRMarkInsAuthor :: !Int    -- ^ index into SttbfRMark
  , cpRMarkInsDate   :: !Int    -- ^ DTTM (0 = none)
  , cpRMarkDelAuthor :: !Int
  , cpRMarkDelDate   :: !Int
  } deriving (Show, Eq)

defaultCharProps :: CharProps
defaultCharProps = CharProps
  { cpBold = False, cpItalic = False, cpStrike = False, cpDStrike = False
  , cpSmallCaps = False, cpCaps = False, cpVanish = False
  , cpUnderline = False, cpIss = 0, cpIstd = 10, cpSpec = False
  , cpPicLoc = Nothing, cpData = False, cpOle2 = False
  , cpRMarkDel = False, cpRMarkIns = False, cpFtc = 0, cpSymbol = Nothing
  , cpRMarkInsAuthor = 0, cpRMarkInsDate = 0, cpRMarkDelAuthor = 0
  , cpRMarkDelDate = 0 }

-- | Apply character sprms.  The first argument holds the properties of
-- the applicable style, used to interpret toggle operands 0x80 and 0x81.
applyChpx :: CharProps -> CharProps -> [Sprm] -> CharProps
applyChpx style = L.foldl' step
  where
    toggle sel s = case B.unpack (B.take 1 (sprmOperand s)) of
      [0x00] -> False
      [0x01] -> True
      [0x80] -> sel style
      [0x81] -> not (sel style)
      _      -> sel style
    step cp s = case sprmOp s of
      0x0835 -> cp { cpBold = toggle cpBold s }
      0x0836 -> cp { cpItalic = toggle cpItalic s }
      0x0837 -> cp { cpStrike = toggle cpStrike s }
      0x083A -> cp { cpSmallCaps = toggle cpSmallCaps s }
      0x083B -> cp { cpCaps = toggle cpCaps s }
      0x083C -> cp { cpVanish = toggle cpVanish s }
      0x2A3E -> cp { cpUnderline = sprmOperandInt s /= 0 }
      0x2A48 -> cp { cpIss = sprmOperandInt s }
      0x2A53 -> cp { cpDStrike = sprmOperandInt s /= 0 }
      0x0855 -> cp { cpSpec = sprmOperandInt s /= 0 }
      0x6A03 -> cp { cpPicLoc = Just (sprmOperandInt s) }
      0x0806 -> cp { cpData = sprmOperandInt s /= 0 }
      0x080A -> cp { cpOle2 = sprmOperandInt s /= 0 }
      0x4A30 -> cp { cpIstd = sprmOperandInt s }
      0x0800 -> cp { cpRMarkDel = toggle cpRMarkDel s }
      0x0801 -> cp { cpRMarkIns = toggle cpRMarkIns s }
      0x4804 -> cp { cpRMarkInsAuthor = sprmOperandInt s }
      0x6805 -> cp { cpRMarkInsDate = sprmOperandInt s }
      0x4863 -> cp { cpRMarkDelAuthor = sprmOperandInt s }
      0x6864 -> cp { cpRMarkDelDate = sprmOperandInt s }
      0x4A4F -> cp { cpFtc = sprmOperandInt s }  -- sprmCRgFtc0
      0x6A09 -> -- sprmCSymbol: ftc (2 bytes), xchar (2 bytes)
                cp { cpSymbol = case (u16 (sprmOperand s) 0,
                                      u16 (sprmOperand s) 2) of
                                  (Right f, Right c) ->
                                    Just (fromIntegral f, toEnum (fromIntegral c))
                                  _ -> Nothing }
      _ -> cp

-- | The paragraph properties we track.
data ParaProps = ParaProps
  { ppIstd        :: !Int
  , ppJc          :: !Int
  , ppInTable     :: !Bool
  , ppTtp         :: !Bool
  , ppItap        :: !Int
  , ppInnerCell   :: !Bool
  , ppInnerTtp    :: !Bool
  , ppIlvl        :: !Int
  , ppIlfo        :: !Int
  , ppOutLvl      :: !Int   -- ^ 0-8 outline levels, 9 body text
  , ppTableHeader :: !Bool
  , ppDxaLeft     :: !(Maybe Int)  -- ^ left indent, twips
  , ppDxaLeft1    :: !(Maybe Int)  -- ^ first-line indent relative to left
  , ppAnld        :: !(Maybe B.ByteString)
    -- ^ Word 6 autonumbering: the ANLD (sprmPAnld)
  , ppNLvlAnm     :: !Int
    -- ^ Word 6 autonumbering level (sprmPNLvlAnm): 0 none, 1-9 outline
    -- levels, 10 numbered, 11 bulleted
  , ppRunningHead :: !Bool     -- ^ Word for DOS header or footer
  } deriving (Show, Eq)

defaultParaProps :: ParaProps
defaultParaProps = ParaProps
  { ppIstd = 0, ppJc = 0, ppInTable = False, ppTtp = False, ppItap = 0
  , ppInnerCell = False, ppInnerTtp = False, ppIlvl = 0, ppIlfo = 0
  , ppOutLvl = 9, ppTableHeader = False, ppDxaLeft = Nothing
  , ppDxaLeft1 = Nothing, ppAnld = Nothing, ppNLvlAnm = 0
  , ppRunningHead = False }

applyPapx :: ParaProps -> [Sprm] -> ParaProps
applyPapx = L.foldl' step
  where
    step pp s = case sprmOp s of
      0x4600 -> pp { ppIstd = sprmOperandInt s }
      0x2403 -> pp { ppJc = sprmOperandInt s }
      0x2461 -> pp { ppJc = sprmOperandInt s }
      0x2416 -> pp { ppInTable = sprmOperandInt s /= 0 }
      0x2417 -> pp { ppTtp = sprmOperandInt s /= 0 }
      0x6649 -> pp { ppItap = sprmOperandInt s }
      0x244B -> pp { ppInnerCell = sprmOperandInt s /= 0 }
      0x244C -> pp { ppInnerTtp = sprmOperandInt s /= 0 }
      0x260A -> pp { ppIlvl = sprmOperandInt s }
      0x460B -> pp { ppIlfo = sprmOperandInt s }
      0x2640 -> pp { ppOutLvl = sprmOperandInt s }
      0x3404 -> pp { ppTableHeader = sprmOperandInt s /= 0 }
      0x845E -> pp { ppDxaLeft = Just (signed16 s) }
      0x840F -> pp { ppDxaLeft = Just (signed16 s) }
      0x8460 -> pp { ppDxaLeft1 = Just (signed16 s) }
      0x8411 -> pp { ppDxaLeft1 = Just (signed16 s) }
      op | op == anldSprm -> pp { ppAnld = Just (sprmOperand s) }
         | op == nLvlAnmSprm -> pp { ppNLvlAnm = sprmOperandInt s }
         | op == runningHeadSprm -> pp { ppRunningHead = sprmOperandInt s /= 0 }
      _ -> pp
    signed16 s = let n = sprmOperandInt s `mod` 0x10000
                 in if n >= 0x8000 then n - 0x10000 else n

-- | A style definition.
data Style = Style
  { stSti  :: !Int    -- ^ built-in style identifier (0x0FFE user-defined)
  , stStk  :: !Int    -- ^ 1 paragraph, 2 character, 3 table, 4 numbering
  , stBase :: !Int    -- ^ istd of the base style (0x0FFF none)
  , stName :: !Text
  , stPapx :: [Sprm]
  , stChpx :: [Sprm]
  } deriving (Show)

newtype Stylesheet = Stylesheet (IM.IntMap Style)

lookupStyle :: Stylesheet -> Int -> Maybe Style
lookupStyle (Stylesheet m) istd = IM.lookup istd m

-- | Parse the STSH: an LPStshi (a 2-byte size and the STSHI), then an
-- LPStd for each style.  Malformed style definitions are skipped.
readStylesheet :: Fib -> B.ByteString -> (Int, Int)
               -> Either Text Stylesheet
readStylesheet fib table (fc, lcb)
  -- the Word 1.x/2.0 stylesheet has a different format, which we don't
  -- read; but the style codes (stc) of the built-in styles are fixed
  | fibVersion fib <= Word2 = Right word2Styles
  | lcb == 0 = Right (Stylesheet IM.empty)
  | otherwise = slice fc lcb table >>= runGetStrict stsh
  where
    stsh = do
      cbStshi <- fromIntegral <$> getWord16le
      -- the STSHI starts with cstd and cbSTDBaseInFile
      (cstd, cbStdBase) <- lookAhead $
        (,) <$> (fromIntegral <$> getWord16le) <*> (fromIntegral <$> getWord16le)
      skip cbStshi
      stds <- upTo cstd $ do
        cb <- fromIntegral <$> getWord16le
        std <- getByteString cb
        optionalPadding cb   -- LPStds are padded to even lengths
        return std
      return $ Stylesheet $ IM.fromList
        [ (istd, st) | (istd, std) <- zip [0 ..] stds
                     , not (B.null std)
                     , Right st <- [parseStd fib cbStdBase std] ]

-- | The built-in styles of Word 1.x/2.0 that we use: Normal (stc 0) and
-- the headings (stc 254 for Heading 1 down to 246 for Heading 9).  As
-- these don't record formatting, heading text is not bold, etc.
word2Styles :: Stylesheet
word2Styles = Stylesheet $ IM.fromList $
  (0, builtin 0 "Normal") :
  [ (255 - n, builtin n ("heading " <> T.pack (show n))) | n <- [1 .. 9] ]
  where
    builtin sti name = Style { stSti = sti, stStk = 1, stBase = 0x0FFF
                             , stName = name, stPapx = [], stChpx = [] }

-- | An STD: an Stdf (StdfBase, maybe followed by StdfPost2000), the name
-- (an Xstz), then the UPXs, which start on an even offset.
parseStd :: Fib -> Int -> B.ByteString -> Either Text Style
parseStd fib cbStdBase = runGetStrict $ do
  let version = fibVersion fib
  w0 <- getWord16le
  w1 <- getWord16le
  w2 <- getWord16le
  when (cbStdBase < 6) $ fail "invalid cbSTDBaseInFile"
  skip (cbStdBase - 6)       -- rest of the Stdf
  -- the name: UTF-16 with a 2-byte count (Word 97), or 8-bit with a
  -- 1-byte count (Word 6), followed by a null terminator
  name <- if version == Word8
             then do cch <- fromIntegral <$> getWord16le
                     decodeUtf16LEWith lenientDecode <$> getByteString (2 * cch)
             else do cch <- fromIntegral <$> getWord8
                     decodeCharset (tableCharset fib) <$> getByteString cch
  skip (if version == Word8 then 2 else 1) <|> return ()
  pos <- bytesRead
  when (odd pos) $ skip 1 <|> return ()
  let stk = fromIntegral (w1 .&. 0x000F)
      cupx = fromIntegral (w2 .&. 0x000F)
  upxs <- upTo cupx $ do
    cb <- fromIntegral <$> getWord16le
    upx <- getByteString cb
    optionalPadding cb
    return upx
  let (papx, chpx) = case (stk, upxs) of
        (1, p : c : _) -> (B.drop 2 p, c)   -- UpxPapx starts with istd
        (1, [p])       -> (B.drop 2 p, B.empty)
        (2, c : _)     -> (B.empty, c)
        _              -> (B.empty, B.empty)
  return Style { stSti = fromIntegral (w0 .&. 0x0FFF)
               , stStk = stk
               , stBase = fromIntegral (w1 `shiftR` 4)
               , stName = name
               , stPapx = parseGrpprlFor version papx
               , stChpx = parseGrpprlFor version chpx }

-- | Skip the padding byte after a record of odd length, if present.
optionalPadding :: Int -> Get ()
optionalPadding cb = when (odd cb) $ skip 1 <|> return ()

-- | The chain of styles from the root base style down to the given one.
styleChain :: Stylesheet -> Int -> [Style]
styleChain ss = go IS.empty []
  where
    go seen acc istd
      | istd == 0x0FFF || IS.member istd seen = acc
      | otherwise = case lookupStyle ss istd of
          Nothing -> acc
          Just st -> go (IS.insert istd seen) (st : acc) (stBase st)

-- | Paragraph properties defined by a paragraph style.
styleParaProps :: Stylesheet -> Int -> ParaProps
styleParaProps ss istd =
  (L.foldl' (\pp st -> applyPapx pp (stPapx st)) defaultParaProps
          (styleChain ss istd)) { ppIstd = istd }

-- | Character properties defined by a style (paragraph or character),
-- applied on top of the given properties.
styleCharProps :: Stylesheet -> CharProps -> Int -> CharProps
styleCharProps ss start istd =
  L.foldl' (\cp st -> applyChpx cp cp (stChpx st)) start (styleChain ss istd)

-- | Final character properties for text with the given direct character
-- sprms in a paragraph with the given paragraph style.
charPropsFor :: Stylesheet -> Int -> [Sprm] -> CharProps
charPropsFor ss paraIstd direct =
  let paraCp = styleCharProps ss defaultCharProps paraIstd
      cistd = L.foldl' (\i s -> if sprmOp s == 0x4A30
                                 then sprmOperandInt s
                                 else i) 10 direct
      styleCp = (styleCharProps ss paraCp cistd) { cpIstd = cistd }
  in applyChpx styleCp styleCp direct
