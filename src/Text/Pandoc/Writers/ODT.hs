{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings   #-}
{- |
   Module      : Text.Pandoc.Writers.ODT
   Copyright   : Copyright (C) 2008-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Conversion of 'Pandoc' documents to ODT.
-}
module Text.Pandoc.Writers.ODT ( writeODT, writeFODT ) where
import Text.Pandoc.Class.PandocIO (PandocIO)
import Codec.Archive.Zip
import Control.Monad.Except (catchError, throwError)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify, lift)
import Control.Monad (MonadPlus(mplus))
import Data.ByteString.Base64 (encode)
import qualified Data.ByteString.Lazy as B
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe, maybeToList)
import Data.Generics (everywhere', mkT)
import Data.List (isPrefixOf, partition)
import qualified Data.Map as Map
import qualified Text.Pandoc.MetaFields as MF
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Time
import System.FilePath (takeDirectory, takeExtension, (<.>), (</>), isAbsolute)
import Text.Collate.Lang (Lang (..), renderLang)
import Text.Pandoc.Class.PandocMonad (PandocMonad, report, toLang)
import qualified Text.Pandoc.Class.PandocMonad as P
import Text.Pandoc.Data (readDataFile)
import Text.Pandoc.Definition
import Text.Pandoc.Error (PandocError(..))
import Text.Pandoc.ImageSize
import Text.Pandoc.Logging
import Text.Pandoc.MIME (extensionFromMimeType, getMimeType)
import Text.Pandoc.Options (WrapOption (..), WriterOptions (..),
                            HighlightMethod(Skylighting, DefaultHighlighting))
import Text.Pandoc.Highlighting (defaultStyle)
import Text.DocLayout
import Text.Pandoc.Shared (stringify, stringifyInlines, tshow)
import Text.Pandoc.Templates (compileDefaultTemplate)
import Text.Pandoc.Version (pandocVersionText)
import Text.Pandoc.Writers.Shared (lookupMetaString, lookupMetaBlocks,
                                   fixDisplayMath, getLang,
                                   ensureValidXmlIdentifiers)
import Text.Pandoc.UTF8 (fromStringLazy, fromTextLazy, toText, toTextLazy)
import Text.Pandoc.Walk
import Text.Pandoc.Writers.OpenDocument (writeOpenDocument)
import Text.Pandoc.XML
import Text.Pandoc.XML.Light
import qualified Text.Pandoc.XML.Light as XML
import Text.TeXMath
import qualified Text.XML.Light as XL
import Network.URI (parseRelativeReference, URI(uriPath), isURI)
import Skylighting

-- | ODF can be written either as a zip archive of several XML files or
-- as a single flat XML file.
data ODTVariant = Zipped | Flat deriving (Eq, Show)

data ODTState = ODTState { stEntries :: [Entry]
                         , stVariant :: ODTVariant
                         }

type O m = StateT ODTState m

-- | Produce an ODT file from a Pandoc document.
{-# SPECIALIZE writeODT :: WriterOptions -> Pandoc -> PandocIO B.ByteString #-}
writeODT :: PandocMonad m
         => WriterOptions  -- ^ Writer options
         -> Pandoc         -- ^ Document to convert
         -> m B.ByteString
writeODT  opts doc =
  let initState = ODTState{ stEntries = []
                          , stVariant = Zipped
                          }
      doc' = fixInternalLinks . ensureValidXmlIdentifiers $ doc
  in
    fromArchive <$> evalStateT (pandocToODT opts doc') initState

-- | ODT internal links are evaluated relative to an imaginary folder
-- structure that mirrors the zip structure.  The result is that relative
-- links in the document need to start with `..`.  See #3524.
-- This does not apply to flat ODF, which is a single file.
fixInternalLinks :: Pandoc -> Pandoc
fixInternalLinks = walk go
 where
  go (Link attr ils (src,tit)) =
    Link attr ils (fixRel src,tit)
  go x = x
  fixRel uri =
    case parseRelativeReference (T.unpack uri) of
      Just u
        | not (null (uriPath u)) -> tshow $ u{ uriPath = "../" <> uriPath u }
      _ -> uri

-- | Produce a flat OpenDocument text file (@.fodt@) from a Pandoc
-- document.  This is the same content as an ODT, but as a single XML
-- file instead of a zip archive.
writeFODT :: PandocMonad m
          => WriterOptions  -- ^ Writer options
          -> Pandoc         -- ^ Document to convert
          -> m T.Text
writeFODT opts doc = do
  let initState = ODTState{ stEntries = []
                          , stVariant = Flat
                          }
      -- note: no fixInternalLinks, since a flat file has no zip
      -- structure for relative references to be resolved against
      doc' = ensureValidXmlIdentifiers doc
  evalStateT (pandocToODT opts doc') initState >>= flattenODT

officeNS :: T.Text
officeNS = "urn:oasis:names:tc:opendocument:xmlns:office:1.0"

officeQName :: T.Text -> QName
officeQName n = QName n (Just officeNS) (Just "office")

-- | The top-level child of an ODF part, e.g. @office:body@ of
-- @content.xml@.  Only the local name is matched if the document gives
-- no namespace URI.
officeChild :: T.Text -> Element -> Maybe Element
officeChild name el = listToMaybe
  [ e | Elem e <- elContent el
      , qName (elName e) == name
      , maybe True (== officeNS) (qURI (elName e)) ]

-- | Convert an ODT archive into the equivalent flat OpenDocument file.
--
-- A flat ODF file is a single @office:document@ element whose children
-- are exactly the top-level elements that are otherwise distributed over
-- @content.xml@, @styles.xml@, @meta.xml@ and @settings.xml@, in this
-- order:
--
-- > office:meta? office:settings? office:scripts? office:font-face-decls?
-- > office:styles? office:automatic-styles? office:master-styles? office:body
--
-- Anything that would be a separate archive entry -- images and
-- formulas -- is embedded inline instead.
flattenODT :: forall m . PandocMonad m => Archive -> m T.Text
flattenODT archive = do
  contentRoot <- getRoot "content.xml"
  stylesRoot  <- getRoot "styles.xml"
  metaRoot    <- getRoot "meta.xml"
  -- the bundled reference.odt has no settings.xml, but a reference doc
  -- written by LibreOffice does
  settingsRoot <- traverse parseEntry (findEntryByPath "settings.xml" archive)
  let roots = [contentRoot, stylesRoot, metaRoot] ++ maybeToList settingsRoot
  -- only one of each of these is allowed in a document, so the ones
  -- from content.xml and styles.xml must be combined
  let (fontFaceDecls, _) = mergeParts (officeChild "font-face-decls" contentRoot)
                                      (officeChild "font-face-decls" stylesRoot)
  let (automaticStyles, dropped) =
        mergeParts (officeChild "automatic-styles" contentRoot)
                   (officeChild "automatic-styles" stylesRoot)
  mapM_ (\e -> report $ UnusualConversion $
                 "flat OpenDocument output: dropping the automatic style "
                 <> snd (partKey e) <> " from styles.xml, because content.xml "
                 <> "defines a style of the same name")
        dropped
  let children = catMaybes
        [ officeChild "meta" metaRoot
        , settingsRoot >>= officeChild "settings"
        , listToMaybe $ mapMaybe (officeChild "scripts") roots
        , fontFaceDecls
        , officeChild "styles" stylesRoot
        , automaticStyles
        , officeChild "master-styles" stylesRoot
        , officeChild "body" contentRoot
        ]
  let root = Element (officeQName "document")
               ( Attr (officeQName "mimetype")
                      "application/vnd.oasis.opendocument.text"
               : Attr (officeQName "version") "1.3"
               : nsDecls roots )
               (map (Elem . embedArchiveRefs archive) children)
               Nothing
  -- note: not prettyConfigPP, which would inject whitespace into text
  -- content and thereby change the document
  return $ showTopElement root
 where
  parseEntry :: Entry -> m Element
  parseEntry e =
    case parseXMLElement (toTextLazy (fromEntry e)) of
      Left msg -> throwError $ PandocXMLError (T.pack (eRelativePath e)) msg
      Right el -> return el
  getRoot :: FilePath -> m Element
  getRoot path =
    case findEntryByPath path archive of
      Nothing -> throwError $ PandocSomeError $
                   "Could not find " <> T.pack path <> " in the ODT archive"
      Just e  -> parseEntry e

-- | The union of the namespace declarations on the given elements.
-- Declarations survive parsing as ordinary attributes with the prefix
-- @xmlns@, and are not synthesised on output, so they must be carried
-- over to the flat file's root by hand.  Declarations on nested elements
-- are copied along with those elements.
nsDecls :: [Element] -> [XML.Attr]
nsDecls els = Map.elems $ Map.fromListWith (\_new old -> old)
  [ ((qPrefix (attrKey a), qName (attrKey a)), a)
  | el <- els
  , a <- elAttribs el
  , isNSDecl (attrKey a) ]
 where
  isNSDecl qn = qPrefix qn == Just "xmlns"
                || (qPrefix qn == Nothing && qName qn == "xmlns")

-- | Combine two @office:font-face-decls@ or @office:automatic-styles@
-- elements, preferring the first.  Returns the merged element and the
-- declarations of the second that were dropped as duplicates.
mergeParts :: Maybe Element -> Maybe Element -> (Maybe Element, [Element])
mergeParts Nothing  mbSecond = (mbSecond, [])
mergeParts mbFirst  Nothing  = (mbFirst, [])
mergeParts (Just first) (Just second) =
  (Just first{ elContent = elContent first ++ map Elem kept }, dropped)
 where
  keys = map partKey [ e | Elem e <- elContent first ]
  (dropped, kept) = partition ((`elem` keys) . partKey)
                              [ e | Elem e <- elContent second ]

-- | Identify a font face or automatic style by its element name and
-- @style:name@.
partKey :: Element -> (T.Text, T.Text)
partKey e = (qName (elName e), partStyleName e)

partStyleName :: Element -> T.Text
partStyleName e = T.concat [ attrVal a
                           | a <- elAttribs e
                           , qName (attrKey a) == "name"
                           , qPrefix (attrKey a) == Just "style" ]

-- | Replace references to other entries of the ODT archive by the
-- entries' contents, which is the only way a flat file can carry them:
-- images become base64 in an @office:binary-data@ child, formulas
-- become MathML inside the @draw:object@.
--
-- Note that this is applied to every copied part, not just the body, so
-- that images used by a reference document's headers, footers and master
-- styles are embedded too.  References that do not resolve to an archive
-- entry are left alone; in particular, this is what makes
-- @--link-images@ work, since it writes no @Pictures/@ entry.
embedArchiveRefs :: Archive -> Element -> Element
embedArchiveRefs archive = go
 where
  go el =
    case qName (elName el) of
      "image"
        | Just entry <- flip findEntryByPath archive . T.unpack =<< xlinkHref el
        -> embedImage entry el
      "object"
        | Just path <- formulaPath =<< xlinkHref el
        , Just entry <- findEntryByPath path archive
        , Right mathml <- parseXMLElement (toTextLazy (fromEntry entry))
        -> (dropXlinkAttrs el){ elContent = [Elem mathml] }
      _ -> el{ elContent = map goContent (elContent el) }
  goContent (Elem e) = Elem (go e)
  goContent c = c

  embedImage entry el =
    case dropXlinkAttrs el of
      el' -> el'{ elAttribs = mimeAttrs ++ elAttribs el'
                , elContent = elContent el' ++ [Elem binaryData] }
   where
    mimeAttrs = [ Attr (QName "mime-type" Nothing (Just "draw")) m
                | Just m <- [getMimeType (eRelativePath entry)] ]
    binaryData = Element (officeQName "binary-data") []
                   [XML.Text (CData CDataText (base64 (fromEntry entry)) Nothing)]
                   Nothing

  base64 = T.intercalate "\n" . T.chunksOf 76 . toText . encode . B.toStrict

  -- the formula's MathML lives in content.xml of the directory the
  -- reference names
  formulaPath href =
    case fromMaybe href (T.stripPrefix "./" href) of
      "" -> Nothing
      h  -> Just $ T.unpack $
              (if "/" `T.isSuffixOf` h then h else h <> "/") <> "content.xml"

xlinkHref :: Element -> Maybe T.Text
xlinkHref el = listToMaybe [ attrVal a
                           | a <- elAttribs el
                           , qName (attrKey a) == "href"
                           , qPrefix (attrKey a) == Just "xlink" ]

-- | Drop the attributes with which the ODT writer refers to an archive
-- entry; the content is about to be embedded instead.
dropXlinkAttrs :: Element -> Element
dropXlinkAttrs el = el{ elAttribs = filter (not . isRef . attrKey) (elAttribs el) }
 where
  isRef qn = qPrefix qn == Just "xlink"
             && qName qn `elem` ["href", "type", "show", "actuate"]

-- | Produce an ODT archive from a Pandoc document.
pandocToODT :: PandocMonad m
            => WriterOptions  -- ^ Writer options
            -> Pandoc         -- ^ Document to convert
            -> O m Archive
pandocToODT opts doc@(Pandoc meta _) = do
  let title = docTitle meta
  let authors = docAuthors meta
  utctime <- P.getTimestamp
  lang <- toLang (getLang opts meta)
  refArchive <-
       case writerReferenceDoc opts of
             Just f -> do
               arch <- lift $ toArchiveOrFail . B.fromStrict . fst <$>
                                (P.fetchItem (T.pack f))
               case arch of
                 Left err -> throwError $ PandocParseError $
                   "Could not parse reference-doc " <>
                     tshow f <> ": " <> T.pack err
                 Right x -> pure x
             Nothing -> do
               arch <- lift $ toArchiveOrFail . B.fromStrict <$>
                                readDataFile "reference.odt"
               case arch of
                 Left err -> throwError $ PandocParseError $
                   "Could not parse reference.odt: " <> T.pack err
                 Right x -> pure x
  -- handle formulas and pictures
  -- picEntriesRef <- P.newIORef ([] :: [Entry])
  let refTextWidth = referenceTextWidthPt opts refArchive
      -- Keep the description before the media walk replaces math with ODF
      -- markup. The original label still provides the missing-image fallback.
      rememberDescription (Image (ident, classes, attrs) label target) =
        Image (ident, classes, ("odt-description", stringifyInlines label) : attrs)
              label target
      rememberDescription inline = inline
  doc' <- walkM (transformPicMath opts refTextWidth) $
             walk rememberDescription $ walk fixDisplayMath doc
  tpl <- maybe (lift $ compileDefaultTemplate "opendocument") pure
           (writerTemplate opts)
  newContents <- lift $ writeOpenDocument
                   opts{ writerWrapText = WrapNone, writerTemplate = Just tpl } doc'
  epochtime <- floor `fmap` lift P.getPOSIXTime
  let contentEntry = toEntry "content.xml" epochtime
                     $ fromTextLazy $ TL.fromStrict newContents
  picEntries <- gets stEntries
  let archive = foldr addEntryToArchive refArchive
                $ contentEntry : picEntries
  -- construct META-INF/manifest.xml based on archive
  let toFileEntry fp = case getMimeType fp of
                        Nothing  -> empty
                        Just m   -> selfClosingTag "manifest:file-entry"
                                     [("manifest:media-type", m)
                                     ,("manifest:full-path", T.pack fp)
                                     ]
  let files = [ ent | ent <- filesInArchive archive,
                             not ("META-INF" `isPrefixOf` ent) ]
  let formulas = [ takeDirectory ent ++ "/" | ent <- filesInArchive archive,
                      "Formula-" `isPrefixOf` ent, takeExtension ent == ".xml" ]
  let manifestEntry = toEntry "META-INF/manifest.xml" epochtime
        $ fromStringLazy $ render Nothing
        $ text "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
        $$
         inTags True "manifest:manifest"
            [("xmlns:manifest","urn:oasis:names:tc:opendocument:xmlns:manifest:1.0")
            ,("manifest:version","1.3")] ( selfClosingTag "manifest:file-entry"
                 [("manifest:media-type","application/vnd.oasis.opendocument.text")
                 ,("manifest:full-path","/")
                 ,("manifest:version", "1.3")]
                $$ vcat ( map toFileEntry files )
                $$ vcat ( map toFileEntry formulas )
              )
  let archive' = addEntryToArchive manifestEntry archive
  -- create meta.xml
  let userDefinedMetaFields = [k | k <- map fst (MF.toList (unMeta meta))
                              , k `notElem` ["title", "lang", "author"
                                           , "description", "subject", "keywords"]]
  let escapedText = text . T.unpack . escapeStringForXML
  let keywords = case lookupMeta "keywords" meta of
                      Just (MetaList xs) -> map stringify xs
                      _                  -> []
  let userDefinedMeta =
        map (\k -> inTags False "meta:user-defined"
              [ ("meta:name", escapeStringForXML k)
              ,("meta:value-type", "string")
              ] (escapedText $ lookupMetaString k meta)) userDefinedMetaFields
  let metaTag metafield = inTagsSimple metafield . escapedText
  let metaEntry = toEntry "meta.xml" epochtime
       $ fromStringLazy $ render Nothing
       $ text "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
       $$
        inTags True "office:document-meta"
           [("xmlns:office","urn:oasis:names:tc:opendocument:xmlns:office:1.0")
           ,("xmlns:xlink","http://www.w3.org/1999/xlink")
           ,("xmlns:dc","http://purl.org/dc/elements/1.1/")
           ,("xmlns:meta","urn:oasis:names:tc:opendocument:xmlns:meta:1.0")
           ,("xmlns:ooo","http://openoffice.org/2004/office")
           ,("xmlns:grddl","http://www.w3.org/2003/g/data-view#")
           ,("office:version","1.3")] ( inTags True "office:meta" []
                 ( metaTag "meta:generator" ("Pandoc/" <> pandocVersionText)
                   $$
                   metaTag "dc:title" (stringifyInlines title)
                   $$
                   metaTag "dc:description"
                          (T.intercalate "\n" (map stringify $
                                         lookupMetaBlocks "description" meta))
                   $$
                   metaTag "dc:subject" (lookupMetaString "subject" meta)
                   $$
                   metaTag "meta:keyword" (T.intercalate ", " keywords)
                   $$
                   case lang of
                        Just l  -> metaTag "dc:language" (renderLang l)
                        Nothing -> empty
                   $$
                   (\d a -> metaTag "meta:initial-creator" a
                         $$ metaTag "dc:creator" a
                         $$ metaTag "meta:creation-date" d
                         $$ metaTag "dc:date" d
                   ) (T.pack $ formatTime defaultTimeLocale "%FT%XZ" utctime)
                     (T.intercalate "; " (map stringifyInlines authors))
                   $$
                   vcat userDefinedMeta
                 )
             )
  -- make sure mimetype is first
  let mimetypeEntry = toEntry "mimetype" epochtime
                      $ fromStringLazy "application/vnd.oasis.opendocument.text"
  archive'' <- updateStyle opts lang
                  $ addEntryToArchive mimetypeEntry
                  $ addEntryToArchive metaEntry archive'
  return archive''

updateStyle :: forall m . PandocMonad m
            => WriterOptions -> Maybe Lang -> Archive -> O m Archive
updateStyle opts mbLang arch = do
  epochtime <- floor `fmap` lift P.getPOSIXTime
  let goEntry :: Entry -> O m Entry
      goEntry e
        | eRelativePath e == "styles.xml"
          = case parseXMLElement (toTextLazy (fromEntry e)) of
              Left msg -> throwError $ PandocXMLError "styles.xml" msg
              Right d -> return $
                toEntry "styles.xml" epochtime
                ( fromTextLazy
                . TL.fromStrict
                . showTopElement
                . maybe id addLang mbLang
                . transformElement (\qn -> qName qn == "styles" &&
                                      qPrefix qn == Just "office" )
                     (addListItemStyles .
                      (case writerHighlightMethod opts of
                        Skylighting style -> addHlStyles style
                        DefaultHighlighting -> addHlStyles defaultStyle
                        _ -> id))
                $ d )
        | otherwise = pure e
  entries <- mapM goEntry (zEntries arch)
  return arch{ zEntries = entries }

addHlStyles :: Style -> Element -> Element
addHlStyles sty el =
  el{ elContent = filter (not . isHlStyle) (elContent el) ++
                styleToOpenDocument sty }
 where
   isHlStyle (Elem e) = "Tok" `T.isSuffixOf` (qName (elName e))
   isHlStyle _ = False

-- | Ensure the office:styles element contains paragraph styles for
-- list items used by the OpenDocument writer.  This injects only the
-- styles that are missing, so a user-supplied reference.odt may
-- override any of them.
addListItemStyles :: Element -> Element
addListItemStyles el =
  el{ elContent = elContent el ++ map Elem missingStyles }
 where
   existing = [ T.concat [ attrVal a
                         | a <- elAttribs e
                         , qName (attrKey a) == "name"
                         , qPrefix (attrKey a) == Just "style" ]
              | Elem e <- elContent el
              , qName (elName e) == "style"
              , qPrefix (elName e) == Just "style" ]
   missingStyles =
     [ s | s <- listItemStyleElements
         , styleNameOf s `notElem` existing ]
   styleNameOf e = T.concat [ attrVal a
                            | a <- elAttribs e
                            , qName (attrKey a) == "name"
                            , qPrefix (attrKey a) == Just "style" ]

listItemStyleElements :: [Element]
listItemStyleElements =
  [ mkParaStyle "List_20_Bullet" "List Bullet" Nothing
  , mkParaStyle "List_20_Bullet_20_Tight" "List Bullet Tight" (Just tightProps)
  , mkParaStyle "List_20_Number" "List Number" Nothing
  , mkParaStyle "List_20_Number_20_Tight" "List Number Tight" (Just tightProps)
  ]
 where
   styleQN n p = QName n Nothing (Just p)
   mkAttr p n v = Attr (styleQN n p) v
   tightProps =
     Element (styleQN "paragraph-properties" "style")
       [ mkAttr "fo" "margin-top" "0in"
       , mkAttr "fo" "margin-bottom" "0in"
       , mkAttr "style" "contextual-spacing" "false"
       ] [] Nothing
   mkParaStyle name display mbProps =
     Element (styleQN "style" "style")
       [ mkAttr "style" "name" name
       , mkAttr "style" "display-name" display
       , mkAttr "style" "family" "paragraph"
       , mkAttr "style" "parent-style-name" "List"
       , mkAttr "style" "class" "list"
       ]
       (maybe [] (\p -> [Elem p]) mbProps)
       Nothing

-- top-down search
transformElement :: (QName -> Bool)
                 -> (Element -> Element)
                 -> Element
                 -> Element
transformElement g f el
  | g (elName el)
    = f el
  | otherwise
    = el{ elContent = map go (elContent el) }
 where
   go (Elem e) = Elem (transformElement g f e)
   go x = x

-- TODO FIXME avoid this generic traversal!
addLang :: Lang -> Element -> Element
addLang lang = everywhere' (mkT updateLangAttr)
    where updateLangAttr (Attr n@(QName "language" _ (Just "fo")) _)
                           = Attr n (langLanguage lang)
          updateLangAttr (Attr n@(QName "country" _ (Just "fo")) _)
                           = Attr n (fromMaybe "" $ langRegion lang)
          updateLangAttr x = x

-- | transform both Image and Math elements
-- | Width of the text area in points, from the reference document's
-- page layout (page width minus horizontal margins).  This mirrors how
-- the docx writer derives its print width from the reference docx
-- section properties.
referenceTextWidthPt :: WriterOptions -> Archive -> Maybe Double
referenceTextWidthPt opts archive = do
  entry <- findEntryByPath "styles.xml" archive
  styles <- either (const Nothing) Just $
    parseXMLElement $ toTextLazy $ fromEntry entry
  layout <- listToMaybe $ filterElementsName
    ((== "page-layout-properties") . qName) styles
  let dim attrName = do
        v <- findAttrBy ((== attrName) . qName) layout
        d <- lengthToDim v
        Just $ 72 * inInch opts d
  pageWidth <- dim "page-width"
  let margin = fromMaybe 0 . dim
  Just $ pageWidth - margin "margin-left" - margin "margin-right"

transformPicMath :: PandocMonad m
                 => WriterOptions -> Maybe Double -> Inline -> O m Inline
transformPicMath opts mbTextWidthPt (Image attr@(id', cls, kvs) lab (src,t)) =
  catchError
   (do (img, mbMimeType) <- P.fetchItem src
       (ptX, ptY) <- case imageSize opts img of
                       Right s  -> return $ sizeInPoints s
                       Left msg -> do
                         report $ CouldNotDetermineImageSize src msg
                         return (100, 100)
       let textWidthPt = fromMaybe 420 mbTextWidthPt
       let dims =
             case (getDim Width, getDim Height) of
               -- Percent dimensions are not valid ODF lengths.  When both
               -- dimensions are given and the width is relative, resolve
               -- it against the reference document's text width (as the
               -- docx writer does) and let the height follow the image's
               -- aspect ratio.
               (Just (Percent wp), Just _) ->
                 let wIn = wp / 100 * textWidthPt / 72
                 in [ ("width", tshow (Inch wIn))
                    , ("height", tshow (Inch (wIn / ratio))) ]
               (Just w@(Inch i), Just (Percent _)) ->
                 [("width", tshow w), ("height", tshow (Inch (i / ratio)))]
               (Just w, Just h)              -> [("width", tshow w), ("height", tshow h)]
               (Just w@(Percent _), Nothing) -> [("rel-width", tshow w),("rel-height", "scale"),("width", tshow ptX <> "pt"),("height", tshow ptY <> "pt")]
               (Nothing, Just h@(Percent _)) -> [("rel-width", "scale"),("rel-height", tshow h),("width", tshow ptX <> "pt"),("height", tshow ptY <> "pt")]
               (Just w@(Inch i), Nothing)    -> [("width", tshow w), ("height", tshow (i / ratio) <> "in")]
               (Nothing, Just h@(Inch i))    -> [("width", tshow (i * ratio) <> "in"), ("height", tshow h)]
               _                             -> [("width", tshow ptX <> "pt"), ("height", tshow ptY <> "pt")]
             where
               ratio = ptX / ptY
               getDim dir = case dimension dir attr of
                              Just (Percent i) -> Just $ Percent i
                              Just dim         -> Just $ Inch $ inInch opts dim
                              Nothing          -> Nothing
       let  newattr = (id', cls, dims)
       src' <- if writerLinkImages opts
                  then
                    case T.unpack src of
                      s | isURI s -> return src
                        | isAbsolute s -> return src
                        | otherwise -> do
                            -- see fixInternalLinks: relative references
                            -- are resolved against the zip structure
                            variant <- gets stVariant
                            case variant of
                              Zipped -> return $ T.pack $ ".." </> s
                              Flat   -> return $ T.pack s
                  else do
                    entries <- gets stEntries
                    let extension = maybe (takeExtension $ takeWhile (/='?') $ T.unpack src) T.unpack
                                        (mbMimeType >>= extensionFromMimeType)
                    let newsrc = "Pictures/" ++ show (length entries) <.> extension
                    let toLazy = B.fromChunks . (:[])
                    epochtime <- floor `fmap` lift P.getPOSIXTime
                    let entry = toEntry newsrc epochtime $ toLazy img
                    modify $ \st -> st{ stEntries = entry : entries }
                    return $ T.pack newsrc
       let description = maybe lab (pure . Str) $ lookup "odt-description" kvs
       return $ Image newattr description (src', t))
   (\e -> do
       report $ CouldNotFetchResource src $ T.pack (show e)
       return $ Emph lab)

transformPicMath _ _ (Math t math) = do
  entries <- gets stEntries
  let dt = if t == InlineMath then DisplayInline else DisplayBlock
  case readTeX math of
       Left  _ -> return $ Math t math
       Right exps -> do
         let conf = XL.useShortEmptyTags (const False) XL.defaultConfigPP
         let starMath =
               writeStarMath dt exps <> "\n" <> starMathCommentFromTeX math
         let mathmlElement =
               addStarMathAnnotation starMath (writeMathML dt exps)
         let mathml = XL.ppcTopElement conf mathmlElement
         epochtime <- floor `fmap` lift P.getPOSIXTime
         let dirname = "Formula-" ++ show (length entries) ++ "/"
         let fname = dirname ++ "content.xml"
         let entry = toEntry fname epochtime (fromStringLazy mathml)
         let fname' = dirname ++ "settings.xml"
         let entry' = toEntry fname' epochtime $ documentSettings (t == InlineMath)
         modify $ \st -> st{ stEntries = entry' : (entry : entries) }
         return $ RawInline (Format "opendocument") $ render Nothing $
           inTags False "draw:frame" (if t == DisplayMath
                                      then [("draw:style-name","fr2")
                                           -- `draw:frame` does not support either
                                           -- `style:vertical-pos` or `style:vertical-rel`,
                                           -- therefore those attributes must go into the
                                           -- `style:style` element
                                           ,("text:anchor-type","paragraph")]
                                      else [("draw:style-name","fr1")
                                           ,("text:anchor-type","as-char")]) $
             selfClosingTag "draw:object" [("xlink:href", T.pack dirname)
                                        , ("xlink:type", "simple")
                                        , ("xlink:show", "embed")
                                        , ("xlink:actuate", "onLoad")]

transformPicMath _ _ x = return x

starMathCommentFromTeX :: T.Text -> T.Text
starMathCommentFromTeX tex =
  case T.lines normalized of
    []       -> "%% TeX:"
    (l : ls) ->
      T.intercalate "\n" (("%% TeX: " <> l) : map ("%% " <>) ls)
 where
  normalized = T.replace "\r\n" "\n" (T.replace "\r" "\n" tex)

addStarMathAnnotation :: T.Text -> XL.Element -> XL.Element
addStarMathAnnotation starMath e =
  case XL.elContent e of
    [XL.Elem sem] | XL.qName (XL.elName sem) == "semantics" ->
      e { XL.elContent = [XL.Elem (withAnnotation sem)] }
    _ ->
      e { XL.elContent = [XL.Elem (mkSemantics (XL.elContent e))] }
 where
  mkSemantics cs =
    XL.Element (mkMathQName "semantics") [] (cs ++ [XL.Elem annotation]) Nothing

  withAnnotation sem =
    sem { XL.elContent =
            filter (not . isStarMathAnnotation) (XL.elContent sem)
            ++ [XL.Elem annotation] }

  annotation =
    XL.Element (mkMathQName "annotation")
      [XL.Attr (XL.QName "encoding" Nothing Nothing) "StarMath 5.0"]
      [XL.Text (XL.CData XL.CDataText (T.unpack starMath) Nothing)]
      Nothing

  isStarMathAnnotation (XL.Elem el) =
    XL.qName (XL.elName el) == "annotation" &&
    any (\a -> XL.qName (XL.attrKey a) == "encoding"
               && XL.attrVal a == "StarMath 5.0")
        (XL.elAttribs el)
  isStarMathAnnotation _ = False

  mkMathQName n =
    XL.QName n (XL.qURI $ XL.elName e) (XL.qPrefix $ XL.elName e)

documentSettings :: Bool -> B.ByteString
documentSettings isTextMode = fromStringLazy $ render Nothing
    $ text "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
    $$
    inTags True "office:document-settings"
      [("xmlns:office","urn:oasis:names:tc:opendocument:xmlns:office:1.0")
      ,("xmlns:xlink","http://www.w3.org/1999/xlink")
      ,("xmlns:config","urn:oasis:names:tc:opendocument:xmlns:config:1.0")
      ,("xmlns:ooo","http://openoffice.org/2004/office")
      ,("office:version","1.3")] (
       inTagsSimple "office:settings" $
         inTags False "config:config-item-set"
           [("config:name", "ooo:configuration-settings")] $
           inTags False "config:config-item" [("config:name", "IsTextMode")
                                             ,("config:type", "boolean")] $
                                              text $ if isTextMode then "true" else "false")

styleToOpenDocument :: Style -> [Content]
styleToOpenDocument style = map (Elem . toStyle) alltoktypes
  where alltoktypes = enumFromTo KeywordTok NormalTok
        styleName x =
          case T.break (== ':') x of
            (b, a) | T.null a  -> QName x Nothing (Just "style")
                   | otherwise -> QName (T.drop 1 a) Nothing (Just b)
        styleAttr (x, y) = Attr (styleName x) y
        styleAttrs = map styleAttr
        styleElement x attrs cs =
          Element (styleName x) (styleAttrs attrs) cs Nothing
        toStyle toktype =
          styleElement "style"
            [("name", tshow toktype), ("family", "text")]
            [Elem (styleElement "text-properties"
                      (tokColor toktype ++ tokBgColor toktype ++
                        [("fo:font-style", "italic") |
                           tokFeature tokenItalic toktype ] ++
                        [("fo:font-weight", "bold") |
                           tokFeature tokenBold toktype ] ++
                        [("style:text-underline-style", "solid") |
                           tokFeature tokenUnderline toktype ])
                        [])]
        tokStyles = tokenStyles style
        tokFeature f toktype = maybe False f $ Map.lookup toktype tokStyles
        tokColor toktype =
          maybe [] (\c -> [("fo:color", T.pack (fromColor c))])
                        ((tokenColor =<< Map.lookup toktype tokStyles)
                           `mplus` defaultColor style)
        tokBgColor toktype =
          maybe [] (\c -> [("fo:background-color", T.pack (fromColor c))])
                    (tokenBackground =<< Map.lookup toktype tokStyles)
