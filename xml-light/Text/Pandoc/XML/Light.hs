{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{- |
   Module      : Text.Pandoc.XML.Light
   Copyright   : Copyright (C) 2021-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

xml-light, which we used in pandoc's the XML-based readers, has
some limitations: in particular, it produces nodes with String
instead of Text, and the parser falls over on processing instructions
(see #7091).

This module exports much of the API of xml-light, but using Text instead
of String. The xml-light parsers are replaced by fast-xml's parser,
whose trees are mapped to types isomorphic to xml-light's, to avoid
the need for massive code modifications elsewhere. Bridge functions to
map xml-light types to this module's types are also provided (since
libraries like texmath still use xml-light).
-}
module Text.Pandoc.XML.Light
  ( module Text.Pandoc.XML.Light.Types
  , module Text.Pandoc.XML.Light.Proc
  , module Text.Pandoc.XML.Light.Output
    -- * Replacement for xml-light's Text.XML.Input
  , parseXMLElement
  , parseXMLElementFromBytes
  , parseXMLContents
    --  * Versions that allow passing in a custom entity table
  , parseXMLElementWithEntities
  , parseXMLContentsWithEntities
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Text.XML.Fast as X
import qualified Text.XML.Fast.SAX as X.SAX
import Text.Pandoc.XML.Light.Types
import Text.Pandoc.XML.Light.Proc
import Text.Pandoc.XML.Light.Output

-- Drop in replacement for parseXMLDoc in xml-light.
parseXMLElement :: TL.Text -> Either T.Text Element
parseXMLElement = parseXMLElementWithEntities mempty

-- Drop in replacement for parseXMLDoc in xml-light.
-- Like 'parseXMLContentsWithEntities', but requires the document to
-- consist of a single root element.
parseXMLElementWithEntities :: M.Map T.Text T.Text
                            -> TL.Text -> Either T.Text Element
parseXMLElementWithEntities entityMap t =
  case parseDocument (parseOptions entityMap) (prepareInput t) of
    Left err  -> Left (renderError err)
    Right e   -> Right e

-- | Like 'parseXMLElement', but for the bytes of an XML file, as
-- stored in a zip archive. The parser decodes them itself, honouring a
-- byte order mark and the encoding in the XML declaration (UTF-8,
-- UTF-16, US-ASCII or ISO-8859-1), and reports invalid input as an
-- error. A document that declares another encoding, or one that
-- contradicts its bytes, is read as UTF-8 instead, with invalid bytes
-- replaced.
parseXMLElementFromBytes :: BL.ByteString -> Either T.Text Element
parseXMLElementFromBytes bytes =
  case parseDocument (parseOptions mempty) (BL.toStrict bytes) of
    Right e -> Right e
    Left err
      | X.errorOffset err == 0
      , any (`isPrefixOf` X.errorMessage err) encodingErrors ->
          parseXMLElement (TLE.decodeUtf8With TEE.lenientDecode bytes)
      | otherwise -> Left (renderError err)
 where
  encodingErrors = [ "unsupported encoding"
                   , "document declares UTF-16"
                   , "byte order or encoding contradicts" ]

parseXMLContents :: TL.Text -> Either T.Text [Content]
parseXMLContents = parseXMLContentsWithEntities mempty

-- | Parse a list of XML contents.  Unlike 'parseXMLElementWithEntities',
-- this does not require a single root element: multiple sibling
-- elements and top-level text are accepted.  An XML declaration,
-- DOCTYPE, comments, and processing instructions are skipped.
parseXMLContentsWithEntities :: M.Map T.Text T.Text
                             -> TL.Text -> Either T.Text [Content]
parseXMLContentsWithEntities entityMap t =
  case parseDocument opts input of
    Right e -> Right [Elem e]
    Left err ->
      -- Not a document with one root element: parse it as the
      -- content of an element.
      case parseDocument opts (wrapStart <> input <> "</w>") of
        Right e -> Right (normalizeTop (elContent e))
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

-- An element that is being built: its name, attributes, the namespaces
-- in scope, its children so far in reverse order, and, if it declares
-- namespaces, the name cache of its parent.
data Frame = Frame !QName ![Attr] !Scope ![Content] !(Maybe NameCache)

-- Element and attribute names seen so far, so that repeated names
-- share one 'QName'. Valid only for the namespaces in scope.
data NameCache = NameCache !(M.Map B.ByteString QName)
                           !(M.Map B.ByteString QName)

emptyCache :: NameCache
emptyCache = NameCache M.empty M.empty

-- The finished root element, or the name cache and the stack of open
-- elements.
data BuildState = Done !Element | Open !NameCache ![Frame]

-- | Parse a document into its root element, building the tree from
-- the parser's events.
parseDocument :: X.ParseOptions -> B.ByteString -> Either X.XmlError Element
parseDocument opts input =
  X.SAX.foldWith opts handler (Open emptyCache []) input >>= \case
    Done e -> Right e
    Open _ _ -> Left (X.XmlError 0 1 1 "no root element")
 where
  handler = X.SAX.defaultHandler
    { X.SAX.onStartElement = start
    , X.SAX.onEndElement = end
    , X.SAX.onText = text
    , X.SAX.onCData = text
    }
  start (Open cache0 stack) name attrs =
    let outer = case stack of
                  Frame _ _ sc _ _ : _ -> sc
                  [] -> rootScope
        (scope, saved, cache1)
          | any (isNamespaceDecl . X.attrName) attrs =
              (foldr declare outer attrs, Just cache0, emptyCache)
          | otherwise = (outer, Nothing, cache0)
        NameCache elems1 attrNames1 = cache1
        (elems2, !qname) = intern elems1 name (elementQName scope (splitName name))
        (attrNames2, !attrs') = convertAttrs scope attrNames1 attrs
        cache3 = NameCache elems2 attrNames2
    in Open cache3 (Frame qname attrs' scope [] saved : stack)
  start st _ _ = st
  end (Open cache (Frame qname attrs _ children saved : stack)) _ =
    let !e = Element qname attrs (mergeText (reverse children)) Nothing
        cache' = maybe cache id saved
    in case stack of
         [] -> Done e
         _  -> Open cache' (addChild (Elem e) stack)
  end st _ = st
  text (Open cache stack@(_ : _)) txt =
    let !t' = toText txt
    in Open cache (addChild (Text (CData CDataText t' Nothing)) stack)
  text st _ = st
  addChild c (Frame qname attrs scope cs saved : stack) =
    Frame qname attrs scope (c : cs) saved : stack
  addChild _ [] = []

-- Look a name up in the cache, or add it with the given 'QName'.
intern :: M.Map B.ByteString QName -> B.ByteString -> QName
       -> (M.Map B.ByteString QName, QName)
intern cache key qname =
  case M.lookup key cache of
    Just q  -> (cache, q)
    Nothing -> (M.insert key qname cache, qname)

isNamespaceDecl :: B.ByteString -> Bool
isNamespaceDecl n = n == "xmlns" || "xmlns:" `B.isPrefixOf` n

parseOptions :: M.Map T.Text T.Text -> X.ParseOptions
parseOptions entityMap =
  X.defaultParseOptions
    { X.optExtraEntities =
        M.fromDistinctAscList [ (TE.encodeUtf8 k, TE.encodeUtf8 v)
                              | (k, v) <- M.toAscList entityMap ] }

-- | The input as UTF-8. The text has already been decoded, so an
-- encoding named in the XML declaration no longer applies: the
-- declaration is replaced by spaces, which keeps error positions.
prepareInput :: TL.Text -> B.ByteString
prepareInput t = blankDecl (BL.toStrict (TLE.encodeUtf8 t))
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

renderError :: X.XmlError -> T.Text
renderError e = T.pack (show (X.errorLine e) <> ":" <> show (X.errorColumn e)
                         <> ": " <> X.errorMessage e)

-- The namespaces in scope: the default namespace, and the prefixes.
data Scope = Scope !(Maybe T.Text) !(M.Map T.Text T.Text)

rootScope :: Scope
rootScope = Scope Nothing M.empty

-- Add the namespace declarations among an element's attributes.
declare :: X.Attribute -> Scope -> Scope
declare (X.Attribute n v) sc@(Scope d ps)
  | n == "xmlns" = Scope (if B.null v then Nothing else Just (toText v)) ps
  | "xmlns:" `B.isPrefixOf` n =
      Scope d (M.insert (toText (B.drop 6 n)) (toText v) ps)
  | otherwise = sc

elementQName :: Scope -> (Maybe T.Text, T.Text) -> QName
elementQName (Scope def _) (Nothing, local) = QName local def Nothing
elementQName scope (Just pre, local) = prefixedQName scope pre local

prefixedQName :: Scope -> T.Text -> T.Text -> QName
prefixedQName _ "xml" local =
  QName local (Just "http://www.w3.org/XML/1998/namespace") (Just "xml")
prefixedQName (Scope _ prefixes) pre local =
  QName local (M.lookup pre prefixes) (Just pre)

-- The attributes, with names and values evaluated.
convertAttrs :: Scope -> M.Map B.ByteString QName -> [X.Attribute]
             -> (M.Map B.ByteString QName, [Attr])
convertAttrs scope = go
 where
  go cache [] = (cache, [])
  go cache (X.Attribute n v : rest) =
    case intern cache n (attrQName (splitName n)) of
      (cache', key) ->
        let !val = toText v
        in case go cache' rest of
             (cache'', rest') -> key `seq` (cache'', Attr key val : rest')
  attrQName (Nothing, local) = QName local Nothing Nothing
  attrQName (Just "xmlns", local) = QName local Nothing (Just "xmlns")
  attrQName (Just pre, local) = prefixedQName scope pre local

splitName :: B.ByteString -> (Maybe T.Text, T.Text)
splitName n = case BC.elemIndex ':' n of
  Just i  -> (Just (toText (B.take i n)), toText (B.drop (i + 1) n))
  Nothing -> (Nothing, toText n)

toText :: B.ByteString -> T.Text
toText = TE.decodeUtf8

-- Merge adjacent text nodes (CDATA sections, and text on either side
-- of a skipped comment, are separate nodes).
mergeText :: [Content] -> [Content]
mergeText (Text cd : cs) =
  case span isText cs of
    ([], _)    -> Text cd : mergeText cs
    (ts, rest) -> Text cd{ cdData = T.concat (cdData cd :
                                      [d | Text (CData _ d _) <- ts]) }
                  : mergeText rest
 where
  isText Text{} = True
  isText _      = False
mergeText (c : cs) = c : mergeText cs
mergeText [] = []

-- If the content is a single element surrounded only by whitespace,
-- drop the whitespace.
normalizeTop :: [Content] -> [Content]
normalizeTop cs =
  case filter (not . isWhitespaceText) (mergeText cs) of
    cs'@[Elem _] -> cs'
    _            -> mergeText cs
 where
  isWhitespaceText (Text cd) = T.all isSpace (cdData cd)
  isWhitespaceText _         = False
