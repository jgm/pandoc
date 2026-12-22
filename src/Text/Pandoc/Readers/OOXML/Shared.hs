{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Readers.OOXML.Shared
   Copyright   : © 2025 Anton Antic
   License     : GNU GPL, version 2 or above

   Maintainer  : Anton Antic <anton@everworker.ai>
   Stability   : alpha
   Portability : portable

Shared utilities for Office Open XML (OOXML) readers (DOCX, PPTX).
Provides common functions for ZIP archive handling, XML parsing,
namespace management, and DrawingML parsing.
-}
module Text.Pandoc.Readers.OOXML.Shared
  ( -- * Constants
    emusPerInch
  , emuToInches
  , inchesToEmu
    -- * Types
  , NameSpaces
  , elemName
  , elemToNameSpaces
  , isElem
  , findChildByName
  , findChildrenByName
  , findElementByName
  , findAttrByName
    -- * DrawingML text
  , drawingMLParagraphLines
  , drawingMLText
  ) where

import qualified Data.ByteString as B
import qualified Data.Map as M
import qualified Data.Text as T
import Data.Text (Text)
import Text.Pandoc.XML.Compact.Element

-- | Namespace prefixes and their URIs.
type NameSpaces = M.Map B.ByteString B.ByteString

-- | English Metric Units per inch
-- 1 inch = 914400 EMUs (used in OOXML for dimensions)
emusPerInch :: Integer
emusPerInch = 914400

-- | Convert EMUs to inches
emuToInches :: Integer -> Double
emuToInches n = fromIntegral n / fromIntegral emusPerInch

-- | Convert inches to EMUs
inchesToEmu :: Double -> Integer
inchesToEmu n = round (n * fromIntegral emusPerInch)

-- | The namespaces declared (with prefixes) on an element.
elemToNameSpaces :: Element -> NameSpaces
elemToNameSpaces = elDeclared

-- | Create a qualified name from namespace map, prefix, and local name
elemName :: NameSpaces -> B.ByteString -> B.ByteString -> QName
elemName ns prefix name =
  QName name
        (M.lookup prefix ns)
        (if B.null prefix then Nothing else Just prefix)

-- | Check if element matches namespace prefix and local name
isElem :: NameSpaces -> B.ByteString -> B.ByteString -> Element -> Bool
isElem ns prefix name element =
  qName (elName element) == name &&
  qURI (elName element) == M.lookup prefix (ns <> elemToNameSpaces element)

-- | Does an element have this name? The prefix is looked up in the
-- namespace map and the namespaces declared on the element given
-- first, but only if the local names are the same.
hasElemName :: NameSpaces -> B.ByteString -> B.ByteString -> Element
            -> Element -> Bool
hasElemName ns pref name el e =
  name == qName (elName e) &&
  elName e == elemName (ns <> elemToNameSpaces el) pref name
{-# INLINE hasElemName #-}

-- | Find first child element matching namespace and name
findChildByName :: NameSpaces -> B.ByteString -> B.ByteString -> Element
                -> Maybe Element
findChildByName ns pref name el = go (elContent el)
  where
    go [] = Nothing
    go (Elem e : _) | hasElemName ns pref name el e = Just e
    go (_ : cs) = go cs

-- | Find all children matching namespace and name
findChildrenByName :: NameSpaces -> B.ByteString -> B.ByteString -> Element
                   -> [Element]
findChildrenByName ns pref name el =
  [ e | Elem e <- elContent el, hasElemName ns pref name el e ]

-- | Find element anywhere in descendants matching namespace and name
findElementByName :: NameSpaces -> B.ByteString -> B.ByteString -> Element
                  -> Maybe Element
findElementByName ns pref name el =
  filterElement (hasElemName ns pref name el) el

-- | Find attribute value by namespace prefix and name
findAttrByName :: NameSpaces -> B.ByteString -> B.ByteString -> Element
               -> Maybe Text
findAttrByName ns pref name el =
  let ns' = ns <> elemToNameSpaces el
  in  findAttr (elemName ns' pref name) el

-- | The text of a DrawingML paragraph (@a:p@), one item per line: line
-- breaks (@a:br@) split it. The text of runs (@a:r@) and fields
-- (@a:fld@) is concatenated as written, without adding spaces between
-- them, since a run boundary can fall anywhere, even inside a word.
drawingMLParagraphLines :: Element -> [Text]
drawingMLParagraphLines = T.splitOn "\n" . T.concat . map piece . elChildren
  where
    piece el = case qName (elName el) of
      "r"   -> runText el
      "fld" -> runText el
      "br"  -> "\n"
      _     -> ""
    runText = T.concat . map strContent .
              filter ((== "t") . qName . elName) . elChildren

-- | The text of all DrawingML paragraphs (@a:p@) in an element, with a
-- space between paragraphs and in place of line breaks.
drawingMLText :: Element -> Text
drawingMLText = T.unwords . filter (not . T.null) . map T.strip .
                concatMap drawingMLParagraphLines .
                filterElementsName ((== "p") . qName)
