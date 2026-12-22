{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.XML.Compact.Element
   Copyright   : Copyright (C) 2026 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

A view of the elements of fast-xml's compact DOM with namespaces
resolved, for readers that match names by namespace URI rather than
by prefix (the OOXML readers, say).

An 'Element' is an element of the compact DOM with the namespaces in
scope there. Its name is resolved, and its children computed, only
when they are needed. Since 'elContent' is an ordinary field, a
reader can replace the children of an element (to unwrap some
elements, say) without copying the rest of the document. Comments
and processing instructions are not included in the content.

The functions here follow xml-light's, which the readers used before.
-}
module Text.Pandoc.XML.Compact.Element
  ( Element(..)
  , Content(..)
  , QName(..)
  , Attr(..)
  , unqual
  , elAttribs
  , elNamespaces
  , Scope
  , fromNode
  , findElementIn
  , parseXMLElementFromBytes
  , elChildren
  , onlyElems
  , strContent
  , findAttr
  , findAttrBy
  , findChild
  , findChildren
  , findElement
  , filterChild
  , filterChildren
  , filterChildrenName
  , filterElement
  , filterElementName
  , filterElements
  , filterElementsName
  , showElement
  , showElementInNamespace
  , parseXMLElement
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.List as L
import qualified Data.Map.Lazy as ML
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Text.XML.Fast as X
import Text.XML.Fast.Compact (Node, NodeKind(..))
import qualified Text.XML.Fast.Compact as C
import qualified Text.Pandoc.XML.Compact as XC

-- | A resolved name: the local name, the namespace URI and the
-- prefix. As in xml-light, names are equal if their local names
-- and namespaces are; names without a namespace are compared by
-- their prefixes.
data QName = QName { qName   :: !B.ByteString
                   , qURI    :: !(Maybe B.ByteString)
                   , qPrefix :: !(Maybe B.ByteString)
                   }
  deriving Show

instance Eq QName where
  QName n1 u1 p1 == QName n2 u2 p2 =
    n1 == n2 &&
    case (u1, u2) of
      (Nothing, Nothing) -> p1 == p2
      _                  -> u1 == u2

instance Ord QName where
  compare q1 q2 =
    case compare (qName q1) (qName q2) of
      EQ -> case (qURI q1, qURI q2) of
              (Nothing, Nothing) -> compare (qPrefix q1) (qPrefix q2)
              (u1, u2)           -> compare u1 u2
      x  -> x

-- | A name without a namespace or prefix.
unqual :: B.ByteString -> QName
unqual n = QName n Nothing Nothing

-- | An attribute, with its name resolved.
data Attr = Attr { attrKey :: !QName
                 , attrVal :: !Text
                 }
  deriving Show

-- | The attributes of an element, in document order.
elAttribs :: Element -> [Attr]
elAttribs e = [ Attr (attrName e k) (TE.decodeUtf8 v)
              | X.Attribute k v <- C.attributes (elNode e) ]

-- | The namespaces in scope at an element, including those declared
-- on it: the default namespace, and the prefixes with their namespaces.
elNamespaces :: Element
             -> (Maybe B.ByteString, M.Map B.ByteString B.ByteString)
elNamespaces e = (scDefault (elScope e), scPrefixes (elScope e))

-- | The namespaces in scope, with the element names used in the
-- document resolved in them. Each name is resolved once per scope, when
-- it is first needed, so elements with the same name share one 'QName',
-- as they did in xml-light's trees.
data Scope = Scope
  { scDefault    :: !(Maybe B.ByteString)
    -- ^ The default namespace.
  , scPrefixes   :: !(M.Map B.ByteString B.ByteString)
    -- ^ The prefixes and their namespaces.
  , scNames      :: S.Set B.ByteString
    -- ^ The names of the elements in the document, as written.
  , scElemNames  :: ML.Map B.ByteString QName
  }

mkScope :: Maybe B.ByteString -> M.Map B.ByteString B.ByteString
        -> S.Set B.ByteString -> Scope
mkScope def prefixes names = sc
 where
  sc = Scope { scDefault = def
             , scPrefixes = prefixes
             , scNames = names
             , scElemNames = ML.fromSet (elementQName sc) names
             }

-- Only the content is lazy: the other fields are computed when the
-- element is, so that they don't keep thunks for every element.
data Element = Element
  { elName     :: !QName
    -- ^ The resolved name.
  , elNode     :: {-# UNPACK #-} !Node
    -- ^ The element in the compact DOM, which has the attributes.
  , elScope    :: !Scope
    -- ^ The namespaces in scope, including those declared here.
  , elDeclared :: !(M.Map B.ByteString B.ByteString)
    -- ^ The prefixes declared on the element, with their namespaces.
  , elContent  :: [Content]
    -- ^ The child elements and text.
  }

instance Show Element where
  showsPrec d e = showParen (d > 10) $
    showString "Element " . shows (showElement e)

-- | A child element, or text (character data or CDATA).
data Content = Elem Element
             | Text Node

-- | The element of the compact DOM as the root of a document.
fromNode :: Node -> Element
fromNode n = element (mkScope Nothing M.empty (documentNames n)) n

-- | The names of the elements in the subtree.
documentNames :: Node -> S.Set B.ByteString
documentNames n = L.foldl' add S.empty (n : C.descendants n)
 where
  add names e
    | nm `S.member` names = names
    | otherwise = S.insert nm names
   where nm = C.name e

element :: Scope -> Node -> Element
element outer n =
  Element { elName = lookupName scope (C.name n)
          , elNode = n
          , elScope = scope
          , elDeclared = prefixed
          , elContent = [ c | ch <- C.children n, Just c <- [content ch] ]
          }
 where
  (scope, prefixed) = enter outer n
  content ch = case C.kind ch of
    ElementNode -> Just (Elem (element scope ch))
    TextNode -> Just (Text ch)
    CDataNode -> Just (Text ch)
    _ -> Nothing

-- | The scope inside an element, given the scope around it, and the
-- prefixes declared on the element.
enter :: Scope -> Node -> (Scope, M.Map B.ByteString B.ByteString)
enter outer n
  | null decls = (outer, M.empty)
  | otherwise = (mkScope def prefixes (scNames outer), prefixed)
 where
  decls = [ a | a <- C.attributes n, isDecl (X.attrName a) ]
  prefixed = M.fromList [ (B.drop 6 k, v) | X.Attribute k v <- decls
                                          , k /= "xmlns" ]
  (def, prefixes) = foldr declare (scDefault outer, scPrefixes outer) decls
  declare (X.Attribute k v) (d, ps)
    | k == "xmlns" = (if B.null v then Nothing else Just v, ps)
    | "xmlns:" `B.isPrefixOf` k = (d, M.insert (B.drop 6 k) v ps)
    | otherwise = (d, ps)

-- | The first element whose name satisfies the predicate, in document
-- order, starting with the root of a document. Unlike
-- @'filterElementName' p . 'fromNode'@, this neither collects the
-- names of the document first nor makes an 'Element' of each element
-- it passes, so it is much cheaper for finding one element in a large
-- document. Only the element found is made an 'Element', and its names
-- are not shared with the rest of the document.
findElementIn :: (QName -> Bool) -> Node -> Maybe Element
findElementIn p = go (mkScope Nothing M.empty S.empty)
 where
  go outer n =
    let (scope, _) = enter outer n
    in  if p (elementQName scope (C.name n))
           then Just (element outer n)
           else firstJust (go scope) (C.childElements n)
  firstJust _ [] = Nothing
  firstJust f (x:xs) = maybe (firstJust f xs) Just (f x)

-- | Look up the resolved name in the scope's table, or resolve it.
lookupName :: Scope -> B.ByteString -> QName
lookupName sc n =
  case ML.lookup n (scElemNames sc) of
    Just q -> q
    Nothing -> elementQName sc n

isDecl :: B.ByteString -> Bool
isDecl k = k == "xmlns" || "xmlns:" `B.isPrefixOf` k

elementQName :: Scope -> B.ByteString -> QName
elementQName sc n =
  case splitName n of
    (Nothing, local) -> QName local (scDefault sc) Nothing
    (Just pre, local) -> prefixedQName sc pre local

attrQName :: Scope -> B.ByteString -> QName
attrQName sc n =
  case splitName n of
    (Nothing, local) -> QName local Nothing Nothing
    (Just "xmlns", local) -> QName local Nothing (Just "xmlns")
    (Just pre, local) -> prefixedQName sc pre local

prefixedQName :: Scope -> B.ByteString -> B.ByteString -> QName
prefixedQName _ "xml" local =
  QName local (Just "http://www.w3.org/XML/1998/namespace") (Just "xml")
prefixedQName sc pre local =
  QName local (M.lookup pre (scPrefixes sc)) (Just pre)

-- | Is this the local part of a name, as written?
isLocalPartOf :: B.ByteString -> B.ByteString -> Bool
isLocalPartOf local n =
  case B.stripSuffix local n of
    Nothing  -> False
    Just pre -> B.null pre || BC.last pre == ':'
{-# INLINE isLocalPartOf #-}

splitName :: B.ByteString -> (Maybe B.ByteString, B.ByteString)
splitName n = case BC.elemIndex ':' n of
  Just i  -> (Just (B.take i n), B.drop (i + 1) n)
  Nothing -> (Nothing, n)

-- | Parse the bytes of an XML file (see
-- 'XC.parseXMLElementFromBytes') into its root element.
parseXMLElementFromBytes :: BL.ByteString -> Either Text Element
parseXMLElementFromBytes = fmap fromNode . XC.parseXMLElementFromBytes

-- | Parse an XML document (see 'XC.parseXMLElement') into its root
-- element.
parseXMLElement :: Text -> Either Text Element
parseXMLElement = fmap fromNode . XC.parseXMLElement

-- | The child elements.
elChildren :: Element -> [Element]
elChildren e = [ x | Elem x <- elContent e ]

onlyElems :: [Content] -> [Element]
onlyElems cs = [ x | Elem x <- cs ]

-- | The text directly inside the element.
strContent :: Element -> Text
strContent e = T.concat [ C.textT n | Text n <- elContent e ]

-- | The value of the attribute with this name. The names of the
-- attributes are resolved only if their local part is the same.
findAttr :: QName -> Element -> Maybe Text
findAttr q e = go (C.attributes (elNode e))
 where
  go [] = Nothing
  go (X.Attribute k v : as)
    | qName q `isLocalPartOf` k, attrName e k == q = Just (TE.decodeUtf8 v)
    | otherwise = go as

-- | The value of the first attribute whose name satisfies the
-- predicate.
findAttrBy :: (QName -> Bool) -> Element -> Maybe Text
findAttrBy p e = go (C.attributes (elNode e))
 where
  go [] = Nothing
  go (X.Attribute k v : as)
    | p (attrName e k) = Just (TE.decodeUtf8 v)
    | otherwise = go as

-- | The resolved name of an attribute of the element.
attrName :: Element -> B.ByteString -> QName
attrName e = attrQName (elScope e)

findChild :: QName -> Element -> Maybe Element
findChild q = filterChild ((== q) . elName)

findChildren :: QName -> Element -> [Element]
findChildren q = filterChildren ((== q) . elName)

filterChild :: (Element -> Bool) -> Element -> Maybe Element
filterChild p = listToMaybe . filterChildren p

filterChildren :: (Element -> Bool) -> Element -> [Element]
filterChildren p = filter p . elChildren

filterChildrenName :: (QName -> Bool) -> Element -> [Element]
filterChildrenName p = filterChildren (p . elName)

-- | The first element with this name, starting with the element
-- itself, in document order.
findElement :: QName -> Element -> Maybe Element
findElement q = filterElementName (== q)

filterElement :: (Element -> Bool) -> Element -> Maybe Element
filterElement p = listToMaybe . filterElements p

filterElementName :: (QName -> Bool) -> Element -> Maybe Element
filterElementName p = filterElement (p . elName)

-- | The elements satisfying the predicate, starting with the element
-- itself, but not those inside an element already found.
filterElements :: (Element -> Bool) -> Element -> [Element]
filterElements p e
  | p e = [e]
  | otherwise = concatMap (filterElements p) (elChildren e)

filterElementsName :: (QName -> Bool) -> Element -> [Element]
filterElementsName p = filterElements (p . elName)

-- | Render the element as XML, with its names as written. Namespace
-- declarations outside the element are not added.
showElement :: Element -> Text
showElement = renderDOM . toDOM

-- | Like 'showElement', but declare the given namespace as the
-- default namespace of the element, replacing any declaration of it
-- there.
showElementInNamespace :: B.ByteString -> Element -> Text
showElementInNamespace uri e =
  case toDOM e of
    X.Element name attrs kids ->
      renderDOM $ X.Element name
        (X.Attribute "xmlns" uri : filter ((/= "xmlns") . X.attrName) attrs)
        kids

renderDOM :: X.Element -> Text
renderDOM =
  TE.decodeUtf8 . BL.toStrict . BB.toLazyByteString . X.renderElementBuilder

-- | The element in fast-xml's ordinary DOM, with its names as written.
toDOM :: Element -> X.Element
toDOM e =
  let q = elName e
      name = maybe (qName q) (\p -> p <> ":" <> qName q) (qPrefix q)
  in  X.Element name (C.attributes (elNode e)) (map node (elContent e))
 where
  node (Elem e') = X.NodeElement (toDOM e')
  node (Text n) = X.NodeText (C.text n)
