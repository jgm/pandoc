{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.XML.Compact
   Copyright   : Copyright (C) 2026 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Helpers for readers that work directly on fast-xml's compact DOM.
A 'Node' is an index into an array that holds the whole parsed
document, so nothing is converted up front: names, attributes and
text are read from the input as they are needed.

Names are compared by their local part, ignoring any namespace
prefix, as the readers did with xml-light's 'qName'.
-}
module Text.Pandoc.XML.Compact
  ( Node
  , NodeKind(..)
  , kind
  , isElement
  , parseXMLContents
  , parseXMLElement
  , parseXMLElementFromBytes
  , localName
  , elName
  , named
  , attrValue
  , attributes
  , findAttr
  , findAttrLocal
  , children
  , childElements
  , filterChild
  , filterChildren
  , filterElement
  , filterElements
  , strContent
  , strContentRecursive
  , textT
  , piTarget
  , piAttr
  , renderNode
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import Data.List (find, isPrefixOf)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Text.XML.Fast as X
import Text.XML.Fast.Compact (Node, NodeKind(..), kind, isElement, children,
                              childElements, textT)
import qualified Text.XML.Fast.Compact as C

-- | Parse XML, with a map of entities to use in addition to those the
-- document declares. The input need not have a single root element:
-- if it does not, it is parsed as the content of an element, and
-- may contain several elements and text. If the content is a single
-- element surrounded by whitespace, only the element is returned.
-- Comments and processing instructions are kept.
parseXMLContents :: M.Map Text Text -> Text -> Either Text [Node]
parseXMLContents entityMap t =
  case C.parseWith opts input of
    Right doc -> Right [C.root doc]
    Left err ->
      -- Not a document with one root element: parse it as the
      -- content of an element.
      case C.parseWith opts (wrapStart <> input <> "</w>") of
        Right doc -> Right (normalizeTop (children (C.root doc)))
        Left err'
          -- report the error of the parse that got further
          | X.errorOffset err' - wrapLen > X.errorOffset err ->
              Left (renderError (unwrapError err'))
          | otherwise -> Left (renderError err)
 where
  opts = parseOptions entityMap
  input = prepareInput t
  wrapStart = "<w>"
  wrapLen = B.length wrapStart
  unwrapError e
    | X.errorLine e == 1 = e{ X.errorColumn = X.errorColumn e - wrapLen }
    | otherwise = e

-- | Parse an XML document, which must have a single root element,
-- and return the root element.
parseXMLElement :: Text -> Either Text Node
parseXMLElement t =
  case C.parseWith (parseOptions mempty) (prepareInput t) of
    Right doc -> Right (C.root doc)
    Left err -> Left (renderError err)

-- | Like 'parseXMLElement', but for the bytes of an XML file, as
-- stored in a zip archive. The parser decodes them itself, honouring a
-- byte order mark and the encoding in the XML declaration (UTF-8,
-- UTF-16, US-ASCII or ISO-8859-1), and reports invalid input as an
-- error. A document that declares another encoding, or one that
-- contradicts its bytes, is read as UTF-8 instead, with invalid bytes
-- replaced.
parseXMLElementFromBytes :: BL.ByteString -> Either Text Node
parseXMLElementFromBytes bytes =
  case C.parseWith (parseOptions mempty) (BL.toStrict bytes) of
    Right doc -> Right (C.root doc)
    Left err
      | X.errorOffset err == 0
      , any (`isPrefixOf` X.errorMessage err) encodingErrors ->
          parseXMLElement (TL.toStrict (TLE.decodeUtf8With TEE.lenientDecode bytes))
      | otherwise -> Left (renderError err)
 where
  encodingErrors = [ "unsupported encoding"
                   , "document declares UTF-16"
                   , "byte order or encoding contradicts" ]

parseOptions :: M.Map Text Text -> X.ParseOptions
parseOptions entityMap =
  X.defaultParseOptions
    { X.optExtraEntities =
        M.fromDistinctAscList [ (TE.encodeUtf8 k, TE.encodeUtf8 v)
                              | (k, v) <- M.toAscList entityMap ] }

-- | The input as UTF-8. The text has already been decoded, so an
-- encoding named in the XML declaration no longer applies: the
-- declaration is replaced by spaces, which keeps error positions.
prepareInput :: Text -> B.ByteString
prepareInput t = blankDecl (TE.encodeUtf8 t)
 where
  blankDecl bs =
    let (bom, rest) = if "\xEF\xBB\xBF" `B.isPrefixOf` bs
                         then B.splitAt 3 bs
                         else (B.empty, bs)
    in if "<?xml" `B.isPrefixOf` rest
          && maybe False isSpace (BC.indexMaybe rest 5)
          then case B.breakSubstring "?>" rest of
                 (decl, after) | not (B.null after) ->
                   bom <> BC.replicate (B.length decl + 2) ' ' <> B.drop 2 after
                 _ -> bs
          else bs

renderError :: X.XmlError -> Text
renderError = T.pack . X.renderError

-- If the content is a single element surrounded only by whitespace,
-- comments and processing instructions, return just the element.
normalizeTop :: [Node] -> [Node]
normalizeTop ns =
  case filter significant ns of
    ns'@[n] | isElement n -> ns'
    _ -> ns
 where
  significant n = case kind n of
    ElementNode -> True
    TextNode -> not (BC.all isSpace (C.text n))
    CDataNode -> True
    _ -> False

-- | The part of a qualified name after the colon.
localName :: B.ByteString -> B.ByteString
localName = X.localName

-- | The local name of an element.
elName :: Node -> B.ByteString
elName = localName . C.name

-- | Does the element have this local name?
named :: B.ByteString -> Node -> Bool
named s e = elName e == s

-- | The attributes of an element: their names, as written, and values.
attributes :: Node -> [(B.ByteString, Text)]
attributes e = [ (X.attrName a, TE.decodeUtf8 (X.attrValue a))
               | a <- C.attributes e ]

-- | The value of the attribute with this name, as written
-- (with its prefix, if any).
findAttr :: B.ByteString -> Node -> Maybe Text
findAttr n e = TE.decodeUtf8 <$> C.attr n e

-- | The value of the first attribute with this local name, whatever
-- its prefix: for attributes in a namespace, like @xlink:href@.
findAttrLocal :: B.ByteString -> Node -> Maybe Text
findAttrLocal n e =
  case find ((== n) . localName . X.attrName) (C.attributes e) of
    Just a -> Just (TE.decodeUtf8 (X.attrValue a))
    Nothing -> Nothing

-- | The value of the first attribute with this local name, or the
-- empty string.
attrValue :: B.ByteString -> Node -> Text
attrValue n e = fromMaybe "" (findAttrLocal n e)

-- | The first child element satisfying the predicate.
filterChild :: (Node -> Bool) -> Node -> Maybe Node
filterChild p = find p . childElements

-- | The child elements satisfying the predicate.
filterChildren :: (Node -> Bool) -> Node -> [Node]
filterChildren p = filter p . childElements

-- | The first element satisfying the predicate, in document order,
-- starting with the element itself.
filterElement :: (Node -> Bool) -> Node -> Maybe Node
filterElement p e
  | p e = Just e
  | otherwise = find p (C.descendants e)

-- | The elements satisfying the predicate, in document order,
-- starting with the element itself, but not those inside an element
-- already found.
filterElements :: (Node -> Bool) -> Node -> [Node]
filterElements p e
  | p e = [e]
  | otherwise = concatMap (filterElements p) (childElements e)

-- | The text directly inside an element.
strContent :: Node -> Text
strContent e = T.concat [ textT c | c <- children e, isText c ]
 where
  isText c = case kind c of
    TextNode -> True
    CDataNode -> True
    _ -> False

-- | All the text inside an element, including that of descendants.
strContentRecursive :: Node -> Text
strContentRecursive = C.textContentT

-- | The target of a processing instruction.
piTarget :: Node -> B.ByteString
piTarget = C.name

-- | The value of a pseudo-attribute in the data of a processing
-- instruction, like @table-width@ in @<?dbfo table-width="50%"?>@.
piAttr :: B.ByteString -> Node -> Maybe Text
piAttr n pi' = go (C.text pi')
 where
  go s = case B.breakSubstring n s of
    (before, rest)
      | B.null rest -> Nothing
      | atStart before
      , Just (q, val) <- BC.uncons (BC.dropWhile isSpace (B.drop (B.length n) rest))
                           >>= equals
      , q == '"' || q == '\'' ->
          Just (TE.decodeUtf8 (BC.takeWhile (/= q) val))
      | otherwise -> go (B.drop (B.length n) rest)
  atStart before = B.null before || isSpace (BC.last before)
  equals ('=', s) = BC.uncons (BC.dropWhile isSpace s)
  equals _ = Nothing

-- | Render a node as XML, without namespace prefixes or
-- declarations.
renderNode :: Node -> Text
renderNode =
  TE.decodeUtf8 . BL.toStrict . BB.toLazyByteString . X.renderNode
    . stripNode . C.toNode
 where
  stripNode (X.NodeElement el) = X.NodeElement (stripElement el)
  stripNode x = x
  stripElement (X.Element n as cs) =
    X.Element (localName n)
              [ X.Attribute (localName k) v
              | X.Attribute k v <- as
              , k /= "xmlns", not ("xmlns:" `B.isPrefixOf` k) ]
              (map stripNode cs)
