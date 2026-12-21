{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{- |
   Module      : Text.Pandoc.XML.Tree
   Copyright   : Copyright (C) 2021-2026 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

XML trees for the writers, which build them and render them as text,
and may read parts of a reference document into them and modify
them. (The readers work on fast-xml's compact DOM: see
"Text.Pandoc.XML.Compact".)

The API is based on that of the xml-light library, but uses Text
instead of String. Documents are parsed with fast-xml's parser, and
its compact DOM is converted to these trees. Bridge functions to
convert xml-light's types to these are also provided, since libraries
like texmath still use xml-light.
-}
module Text.Pandoc.XML.Tree
  ( module Text.Pandoc.XML.Tree.Types
  , module Text.Pandoc.XML.Tree.Proc
  , module Text.Pandoc.XML.Tree.Output
    -- * Parsing
  , parseXMLElementFromBytes
  , parseXMLContents
  , fromCompactElement
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Text.XML.Fast as X
import qualified Text.XML.Fast.Compact as C
import qualified Text.Pandoc.XML.Compact as XC
import qualified Text.Pandoc.XML.Compact.Element as CE
import Text.Pandoc.XML.Tree.Types
import Text.Pandoc.XML.Tree.Proc
import Text.Pandoc.XML.Tree.Output

-- | Parse the bytes of an XML file, as stored in a zip archive, into its
-- root element (see 'XC.parseXMLElementFromBytes').
parseXMLElementFromBytes :: BL.ByteString -> Either T.Text Element
parseXMLElementFromBytes = fmap toElement . XC.parseXMLElementFromBytes

-- | Parse a list of XML contents.  The input need not have a single
-- root element: multiple sibling elements and top-level text are
-- accepted.  An XML declaration, DOCTYPE, comments, and processing
-- instructions are skipped.
parseXMLContents :: T.Text -> Either T.Text [Content]
parseXMLContents t =
  normalizeTop . snd . contents emptyCache rootScope <$>
    XC.parseXMLContents mempty t

-- | Convert an element of the compact DOM, parsed as a document, in
-- full, so that the input can be freed.
toElement :: C.Node -> Element
toElement n = case fromNode emptyCache rootScope n of
                (_, !e) -> e

-- | Convert an element of "Text.Pandoc.XML.Compact.Element", with the
-- namespaces in scope there, in full. Only the element is converted,
-- not the document it is part of.
fromCompactElement :: CE.Element -> Element
fromCompactElement e =
  case fromNode emptyCache scope (CE.elNode e) of
    (_, !e') -> e'
 where
  (def, prefixes) = CE.elNamespaces e
  scope = Scope (toText <$> def)
                (M.fromList [ (toText k, toText v) | (k, v) <- M.toList prefixes ])

-- Element and attribute names seen so far, so that repeated names
-- share one 'QName'. Valid only for the namespaces in scope.
data NameCache = NameCache !(M.Map B.ByteString QName)
                           !(M.Map B.ByteString QName)

emptyCache :: NameCache
emptyCache = NameCache M.empty M.empty

-- | Convert an element of the compact DOM, in the namespaces in scope
-- around it.  As with the parser's events, comments and processing
-- instructions are dropped, and CDATA sections become text.
fromNode :: NameCache -> Scope -> C.Node -> (NameCache, Element)
fromNode cache0 outer nd =
  let rawAttrs = C.attributes nd
      declares = any (isNamespaceDecl . X.attrName) rawAttrs
      (scope, cache1)
        | declares = (foldr declare outer rawAttrs, emptyCache)
        | otherwise = (outer, cache0)
      NameCache elems1 attrNames1 = cache1
      name = C.name nd
      (elems2, !qname) = intern elems1 name (elementQName scope (splitName name))
      (attrNames2, !attrs) = convertAttrs scope attrNames1 rawAttrs
      (cache3, !content) = contents (NameCache elems2 attrNames2) scope
                             (C.children nd)
      !e = Element qname attrs content Nothing
  in (if declares then cache0 else cache3, e)

-- | Convert the children of an element.
contents :: NameCache -> Scope -> [C.Node] -> (NameCache, [Content])
contents cache0 scope = go cache0 []
 where
  go cache acc [] = (cache, mergeText (reverse acc))
  go cache acc (n : ns) =
    case C.kind n of
      C.ElementNode -> case fromNode cache scope n of
                         (cache', !e) -> go cache' (Elem e : acc) ns
      C.TextNode    -> text cache acc n ns
      C.CDataNode   -> text cache acc n ns
      _             -> go cache acc ns
  text cache acc n ns =
    let !t = C.textT n
    in go cache (Text (CData CDataText t Nothing) : acc) ns

-- Look a name up in the cache, or add it with the given 'QName'.
intern :: M.Map B.ByteString QName -> B.ByteString -> QName
       -> (M.Map B.ByteString QName, QName)
intern cache key qname =
  case M.lookup key cache of
    Just q  -> (cache, q)
    Nothing -> (M.insert key qname cache, qname)

isNamespaceDecl :: B.ByteString -> Bool
isNamespaceDecl n = n == "xmlns" || "xmlns:" `B.isPrefixOf` n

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
