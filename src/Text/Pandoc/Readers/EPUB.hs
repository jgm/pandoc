{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE ViewPatterns      #-}
{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Readers.EPUB
   Copyright   : Copyright (C) 2014-2020 Matthew Pickering
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Conversion of EPUB to 'Pandoc' document.
-}

module Text.Pandoc.Readers.EPUB
  (readEPUB)
  where

import Codec.Archive.Zip (Archive (..), Entry(..), findEntryByPath, fromEntry,
                          isEncryptedEntry, toArchiveOrFail)
import Control.DeepSeq (NFData, deepseq)
import Control.Monad (guard, liftM, liftM2, mplus)
import Control.Monad.Except (throwError)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import qualified Data.Text as T
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Data.Map as M (Map, elems, fromList, lookup)
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TL
import Network.URI (unEscapeString, parseRelativeReference, URI(..))
import System.FilePath (dropFileName, dropFileName, normalise, splitFileName,
                        takeFileName, (</>))
import qualified Text.Pandoc.Builder as B
import Text.Pandoc.Class.PandocMonad (PandocMonad, insertMedia, report)
import Text.Pandoc.Definition hiding (Attr)
import Text.Pandoc.Error
import Text.Pandoc.Extensions (Extension (Ext_raw_html), enableExtension)
import Text.Pandoc.Logging (LogMessage (CouldNotFetchResource))
import Text.Pandoc.MIME (MimeType)
import Text.Pandoc.Options (ReaderOptions (..))
import Text.Pandoc.Readers.HTML (readHtml)
import Text.Pandoc.Shared (addMetaField, collapseFilePath, tshow)
import Text.Pandoc.URI (escapeURI)
import Text.Pandoc.Walk (query, walk)
import Text.Pandoc.XML.Compact.Element

type Items = M.Map Text (FilePath, MimeType)

readEPUB :: PandocMonad m => ReaderOptions -> BL.ByteString -> m Pandoc
readEPUB opts bytes = case toArchiveOrFail bytes of
  Right archive -> archiveToEPUB opts archive
  Left  e       -> throwError $ PandocParseError $
                     "Couldn't extract ePub file: " <> T.pack e

-- | Return the uncompressed contents of an entry, rejecting ZIP encryption,
-- which is not supported by the EPUB reader.
entryContents :: PandocMonad m => Entry -> m BL.ByteString
entryContents entry
  | isEncryptedEntry entry =
      throwError . PandocParseError $
        "Unsupported encrypted ZIP entry: " <> T.pack (eRelativePath entry)
  | otherwise = return $ fromEntry' entry

-- runEPUB :: Except PandocError a -> Either PandocError a
-- runEPUB = runExcept

-- Note that internal reference are aggressively normalised so that all ids
-- are of the form "filename#id"
--
archiveToEPUB :: (PandocMonad m) => ReaderOptions -> Archive -> m Pandoc
archiveToEPUB os archive = do
  -- root is path to folder with manifest file in
  (root, content) <- getManifest archive
  (coverId, meta) <- parseMeta content
  (cover, items)  <- parseManifest content coverId
  -- No need to collapse here as the image path is from the manifest file
  let coverDoc = maybe mempty imageToPandoc cover
  spine <- parseSpine items content
  let escapedSpine = map (escapeURI . T.pack . takeFileName . fst) spine
  Pandoc _ bs <-
      foldM' (\a b -> ((a <>) . walk (prependHash escapedSpine))
        `liftM` parseSpineElem root b) mempty spine
  let ast = coverDoc <> Pandoc meta bs
  fetchImages (M.elems items) root archive ast
  return ast
  where
    os' = os {readerExtensions = enableExtension Ext_raw_html (readerExtensions os)}
    parseSpineElem :: PandocMonad m => FilePath -> (FilePath, MimeType) -> m Pandoc
    parseSpineElem (normalise -> r) (normalise -> path, mime) = do
      doc <- mimeToReader mime r path
      let docSpan = B.doc $ B.para $ B.spanWith (T.pack $ takeFileName path, [], []) mempty
      return $ docSpan <> doc
    mimeToReader :: PandocMonad m => MimeType -> FilePath -> FilePath -> m Pandoc
    mimeToReader mime (unEscapeString -> root)
                      (unEscapeString -> path)
      -- text/x-oeb1-document is the deprecated OPS 2.0.1 media type for
      -- XHTML content documents; treat it like application/xhtml+xml.
      | mime `elem` ["application/xhtml+xml", "text/x-oeb1-document"] = do
      fname <- findEntryByPathE (root </> path) archive
      chapter <- entryContents fname
      html <- readHtml os' . TL.toStrict . TL.decodeUtf8 $ chapter
      return $ fixInternalReferences path html
    mimeToReader s _ (unEscapeString -> path)
      | s `elem` imageMimes = return $ imageToPandoc path
      | otherwise = return mempty

-- paths should be absolute when this function is called
-- renameImages should do this
fetchImages :: PandocMonad m
            => [(FilePath, MimeType)]
            -> FilePath -- ^ Root
            -> Archive
            -> Pandoc
            -> m ()
fetchImages mimes root arc (query iq -> links) =
    mapM_ insertEntry links
  where
    insertEntry link = do
        let abslink = normalise (unEscapeString (root </> link))
        case findEntryByPath abslink arc of
          Just entry | isEncryptedEntry entry ->
              report $ CouldNotFetchResource (T.pack abslink)
                "encrypted ZIP entry is not supported"
          Just entry ->
              insertMedia link (lookup link mimes) (fromEntry' entry)
          Nothing -> return ()

iq :: Inline -> [FilePath]
iq (Image _ _ (url, _)) = [T.unpack url]
iq _                    = []

-- Remove relative paths
renameImages :: FilePath -> Inline -> Inline
renameImages root img@(Image attr a (url, b))
  | "data:" `T.isPrefixOf` url = img
  | otherwise                  = Image attr a ( T.pack $ collapseFilePath (root </> T.unpack url)
                                              , b)
renameImages _ x = x

imageToPandoc :: FilePath -> Pandoc
imageToPandoc s = B.doc . B.para $ B.image (T.pack s) "" mempty

imageMimes :: [MimeType]
imageMimes = ["image/gif", "image/jpeg", "image/png"]

type CoverId = Text

type CoverImage = FilePath

parseManifest :: (PandocMonad m)
              => Element -> Maybe CoverId -> m (Maybe CoverImage, Items)
parseManifest content coverId = do
  manifest <- findElementE (dfName "manifest") content
  let items = findChildren (dfName "item") manifest
  r <- mapM parseItem items
  let cover = findAttr (emptyName "href") =<< filterChild findCover manifest
  return (T.unpack <$> (cover `mplus` coverId), M.fromList r)
  where
    findCover e = maybe False (T.isInfixOf "cover-image")
                  (findAttr (emptyName "properties") e)
               || Just True == liftM2 (==) coverId (findAttr (emptyName "id") e)
    parseItem e = do
      uid <- findAttrE (emptyName "id") e
      href <- findAttrE (emptyName "href") e
      mime <- findAttrE (emptyName "media-type") e
      return (uid, (T.unpack href, mime))

parseSpine :: PandocMonad m => Items -> Element -> m [(FilePath, MimeType)]
parseSpine is e = do
  spine <- findElementE (dfName "spine") e
  let itemRefs = findChildren (dfName "itemref") spine
  mapM (mkE "parseSpine" . flip M.lookup is) $ mapMaybe parseItemRef itemRefs
  where
    parseItemRef ref = do
      let linear = maybe True (== "yes") (findAttr (emptyName "linear") ref)
      guard linear
      findAttr (emptyName "idref") ref

parseMeta :: PandocMonad m => Element -> m (Maybe CoverId, Meta)
parseMeta content = do
  meta <- findElementE (dfName "metadata") content
  let dcspace (QName _ (Just "http://purl.org/dc/elements/1.1/") (Just "dc")) = True
      dcspace _ = False
  let dcs = filterChildrenName dcspace meta
  let r = foldr parseMetaItem nullMeta dcs
  let coverId = findAttr (emptyName "content") =<< filterChild findCover meta
  return (coverId, r)
  where
    findCover e = findAttr (emptyName "name") e == Just "cover"

-- http://www.idpf.org/epub/30/spec/epub30-publications.html#sec-metadata-elem
parseMetaItem :: Element -> Meta -> Meta
parseMetaItem e@(stripNamespace . elName -> field) meta =
  addMetaField (renameMeta field) (B.str $ strContent e) meta

renameMeta :: Text -> Text
renameMeta "creator" = "author"
renameMeta s         = s

getManifest :: PandocMonad m => Archive -> m (String, Element)
getManifest archive = do
  metaEntry <- findEntryByPathE ("META-INF" </> "container.xml") archive
  docElem <- parseXMLDocE metaEntry
  let namespaces = mapMaybe attrToNSPair (elAttribs docElem)
  ns <- mkE "xmlns not in namespaces" (lookup "xmlns" namespaces)
  let rootfileQName = QName "rootfile" (Just (encodeUtf8 ns)) Nothing
      rootfiles = filterElementsName (== rootfileQName) docElem
      isPackageRootfile e =
        fmap (T.toLower . T.strip) (findAttr (emptyName "media-type") e) ==
          Just "application/oebps-package+xml"
  as <- fmap (map attrToPair . elAttribs) $
    mkE "Root not found" $
      find isPackageRootfile rootfiles `mplus` listToMaybe rootfiles
  manifestFile <- T.unpack <$>
    mkE "Root file has no full-path attribute" (lookup "full-path" as)
  let rootdir = dropFileName manifestFile
  manifest <- findEntryByPathE manifestFile archive
  (rootdir,) <$> parseXMLDocE manifest

-- Fixup

fixInternalReferences :: FilePath -> Pandoc -> Pandoc
fixInternalReferences pathToFile =
   walk (renameImages root)
  . walk (fixBlockIRs filename)
  . walk (fixInlineIRs filename)
  where
    (root, T.unpack . escapeURI . T.pack -> filename) =
      splitFileName pathToFile

fixInlineIRs :: String -> Inline -> Inline
fixInlineIRs s (Span as v) =
  Span (fixAttrs s as) v
fixInlineIRs s (Code as code) =
  Code (fixAttrs s as) code
fixInlineIRs s (Link as is (url, tit)) =
  case parseRelativeReference (T.unpack url) of
    Just URI{ uriScheme = ""
            , uriAuthority = Nothing
            , uriPath = upath
            , uriQuery = ""
            , uriFragment = '#':ufrag } ->
         Link (fixAttrs s as) is (addHash (if null upath
                                              then s
                                              else upath) (T.pack ufrag), tit)
    _ -> Link (fixAttrs s as) is (url, tit)
fixInlineIRs _ v = v

prependHash :: [Text] -> Inline -> Inline
prependHash ps l@(Link attr is (url, tit))
  | or [s `T.isPrefixOf` url | s <- ps] =
    Link attr is ("#" <> url, tit)
  | otherwise = l
prependHash _ i = i

fixBlockIRs :: String -> Block -> Block
fixBlockIRs s (Div as b) =
  Div (fixAttrs s as) b
fixBlockIRs s (Header i as b) =
  Header i (fixAttrs s as) b
fixBlockIRs s (CodeBlock as code) =
  CodeBlock (fixAttrs s as) code
fixBlockIRs _ b = b

fixAttrs :: FilePath -> B.Attr -> B.Attr
fixAttrs s (ident, cs, kvs) =
  (addHash s ident, filter (not . T.null) cs, removeEPUBAttrs kvs)

addHash :: FilePath -> Text -> Text
addHash _ ""    = ""
addHash s ident = T.pack (takeFileName s) <> "_" <> ident

removeEPUBAttrs :: [(Text, Text)] -> [(Text, Text)]
removeEPUBAttrs kvs = filter (not . isEPUBAttr) kvs

isEPUBAttr :: (Text, a) -> Bool
isEPUBAttr (k, _) = "epub:" `T.isPrefixOf` k

-- Library

-- Strict version of foldM
foldM' :: (Monad m, NFData a) => (a -> b -> m a) -> a -> [b] -> m a
foldM' _ z [] = return z
foldM' f z (x:xs) = do
  z' <- f z x
  z' `deepseq` foldM' f z' xs

-- Utility

stripNamespace :: QName -> Text
stripNamespace (QName v _ _) = decodeUtf8 v

attrToNSPair :: Attr -> Maybe (Text, Text)
attrToNSPair (Attr (QName "xmlns" _ _) val) = Just ("xmlns", val)
attrToNSPair _                              = Nothing

attrToPair :: Attr -> (BS.ByteString, Text)
attrToPair (Attr (QName name _ _) val) = (name, val)

defaultNameSpace :: Maybe BS.ByteString
defaultNameSpace = Just "http://www.idpf.org/2007/opf"

dfName :: BS.ByteString -> QName
dfName s = QName s defaultNameSpace Nothing

emptyName :: BS.ByteString -> QName
emptyName s = QName s Nothing Nothing

-- Convert Maybe interface to Either

findAttrE :: PandocMonad m => QName -> Element -> m Text
findAttrE q e = mkE "findAttr" $ findAttr q e

findEntryByPathE :: PandocMonad m => FilePath -> Archive -> m Entry
findEntryByPathE (normalise . unEscapeString -> path) a =
  mkE ("No entry on path: " <> T.pack path) $ findEntryByPath path a

parseXMLDocE :: PandocMonad m => Entry -> m Element
parseXMLDocE entry = do
  contents <- entryContents entry
  either (throwError . PandocXMLError fp) return $
    parseXMLElementFromBytes contents
 where
  fp  = T.pack $ eRelativePath entry

findElementE :: PandocMonad m => QName -> Element -> m Element
findElementE e x =
  mkE ("Unable to find element: " <> tshow e) $ findElement e x

mkE :: PandocMonad m => Text -> Maybe a -> m a
mkE s = maybe (throwError . PandocParseError $ s) return

-- | Like 'fromEntry', but re-encodes UTF-16 as UTF-8 if the content
-- begins with a UTF-16 BOM (FF FE, little-endian, or FE FF, big-endian).
fromEntry' :: Entry -> BL.ByteString
fromEntry' = reEncode . fromEntry
 where
   reEncode bs =
     case BL.unpack $ BL.take 2 bs of
       [0xFF, 0xFE] -> TL.encodeUtf8 . TL.decodeUtf16LE $ bs
       [0xFE, 0xFF] -> TL.encodeUtf8 . TL.decodeUtf16BE $ bs
       _ -> bs
