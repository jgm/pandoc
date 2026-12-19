{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE ViewPatterns          #-}
{- |
   Module      : Text.Pandoc.Readers.HTML
   Copyright   : Copyright (C) 2006-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Conversion of HTML to 'Pandoc' document.
-}
module Text.Pandoc.Readers.HTML ( readHtml
                                , htmlTag
                                , htmlInBalanced
                                , htmlElementInBalanced
                                , isInlineTag
                                , isBlockTag
                                , isTextTag
                                , isCommentTag
                                , toAttr
                                ) where

import Control.Applicative ((<|>))
import Control.Monad (guard, mzero, unless, void)
import Control.Monad.Except (throwError, catchError)
import Control.Monad.Reader (ask, asks, lift, local, runReaderT)
import Data.ByteString.Base64 (encode)
import Data.Char (isAlphaNum, isLetter)
import Data.Default (Default (..), def)
import Data.Foldable (for_)
import Data.List.Split (splitWhen)
import qualified Data.List as L
import qualified Data.Map as M
import Data.Either (partitionEithers)
import Data.Monoid (First (..))
import qualified Data.Set as Set
import qualified Data.IntSet as IntSet
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Unsafe as TU
import Network.URI (nonStrictRelativeTo, parseURIReference)
import Text.HTML.TagSoup
import Text.HTML.TagSoup.Match
import Text.Pandoc.Builder (Blocks, Inlines, trimInlines)
import qualified Text.Pandoc.Builder as B
import Text.Pandoc.Class.PandocMonad (PandocMonad (..))
import Text.Pandoc.CSS (pickStyleAttrProps)
import qualified Text.Pandoc.UTF8 as UTF8
import Text.Pandoc.Definition
import Text.Pandoc.Readers.HTML.Parsing
import Text.Pandoc.Readers.HTML.Table (pTable)
import Text.Pandoc.Readers.HTML.TagCategories
import Text.Pandoc.Readers.HTML.Types
import Text.Pandoc.Readers.LaTeX (rawLaTeXInline)
import Text.Pandoc.Error
import Text.Pandoc.Logging
import Text.Pandoc.Options (
    Extension (Ext_epub_html_exts, Ext_empty_paragraphs, Ext_native_divs,
               Ext_native_spans, Ext_raw_html, Ext_line_blocks, Ext_raw_tex,
               Ext_smart, Ext_tex_math_dollars,
               Ext_tex_math_single_backslash, Ext_tex_math_double_backslash),
    ReaderOptions (readerExtensions, readerStripComments),
    extensionEnabled)
import Text.Pandoc.Parsing hiding ((<|>))
import Text.Pandoc.Shared (
    addMetaField, extractSpaces, htmlSpanLikeElements, renderTags',
    safeRead, tshow, formatCode, plainToPara)
import Text.Pandoc.URI (escapeURI)
import Text.Pandoc.Walk
import Text.TeXMath (readMathML, writeTeX)
import qualified Data.Sequence as Seq
import Data.Maybe (fromMaybe, isJust)

-- | Convert HTML-formatted string to 'Pandoc' document.
readHtml :: (PandocMonad m, ToSources a)
         => ReaderOptions -- ^ Reader options
         -> a             -- ^ Input to parse
         -> m Pandoc
readHtml = readHtmlWithDepth 0

-- Like 'readHtml', but starting at the given iframe nesting depth.
-- Used to limit recursion when the contents of iframes are fetched
-- and parsed (see pIframe).
readHtmlWithDepth :: (PandocMonad m, ToSources a)
                  => Int
                  -> ReaderOptions
                  -> a
                  -> m Pandoc
readHtmlWithDepth depth opts inp = do
  let tags = forceTags $ stripPrefixes $ canonicalizeTags $
             parseTagsOptions parseOptions{ optTagPosition = True }
             (sourcesToText $ toSources inp)
      parseDoc = do
        blocks <- fixPlains False . mconcat <$> manyTill block eof
        meta <- stateMeta . parserState <$> getState
        bs' <- replaceNotes (B.toList blocks)
        reportLogMessages
        return $ Pandoc meta $ extractMain bs'
      getError (errorMessages -> ms) = case ms of
                                         []    -> ""
                                         (m:_) -> messageString m
  result <- flip runReaderT def $
       runParserT parseDoc
       (HTMLState def{ stateOptions = opts }
         M.empty M.empty Nothing Set.empty [] M.empty opts False False depth)
       "source" tags
  case result of
    Right doc -> return doc
    Left  err -> throwError $ PandocParseError $ T.pack $ getError err

-- Extract contents of main element if exactly one is present; otherwise
-- return all blocks.
extractMain :: [Block] -> [Block]
extractMain bs =
  case query getMain bs of
    [] -> bs
    [Div ("",[],_) bs'] -> bs'
    bs' -> bs'
 where
   getMain :: Block -> [Block]
   getMain b@(Div (_,_,kvs) _)
     | Just "main" <- lookup "role" kvs = [b]
   getMain _ = []

-- | Evaluate the list of tags, and each tag's fields, before parsing.
-- tagsoup builds the fields lazily from its own intermediate data,
-- which would otherwise stay alive until the whole document has been
-- converted.  And if the list were evaluated as the parser consumes
-- it, each of its cells would be created after the one before it had
-- been promoted to the old generation of the garbage collector, so
-- the cells and tags would be promoted too, making GC much more
-- expensive.
forceTags :: [Tag Text] -> [Tag Text]
forceTags ts = go ts `seq` ts
 where
  -- Each tag must be evaluated before the rest of the list, so that
  -- tagsoup's intermediate data can be freed as we go.  (With
  -- @foldr (\t r -> forceTag t `seq` r)@, GHC may evaluate the rest
  -- of the list first, since 'seq' doesn't fix the order; some
  -- optimizations of the reader made it do so.)
  go [] = ()
  go (t:rest) = case forceTag t of () -> go rest
  forceTag t = case t of
    TagOpen n as   -> n `seq` foldr (\(k, v) r -> k `seq` v `seq` r) () as
    TagClose n     -> n `seq` ()
    TagText x      -> x `seq` ()
    TagComment x   -> x `seq` ()
    TagWarning x   -> x `seq` ()
    TagPosition r c -> r `seq` c `seq` ()

-- Strip namespace prefixes on tags (not attributes)
stripPrefixes :: [Tag Text] -> [Tag Text]
stripPrefixes = map stripPrefix

stripPrefix :: Tag Text -> Tag Text
stripPrefix (TagOpen s as) = TagOpen (T.takeWhileEnd (/=':') s) as
stripPrefix (TagClose s)   = TagClose (T.takeWhileEnd (/=':') s)
stripPrefix x = x

-- A pure walk, since a monadic walk in the parser monad is costly
-- for large documents.
replaceNotes :: PandocMonad m => [Block] -> TagParser m [Block]
replaceNotes bs = do
  st <- getState
  let notes = noteTable st
  let refPos = noteRefPos st
  let missingRef (RawInline (Format "noteref") ref)
        | ref `M.notMember` notes = [ref]
      missingRef _ = []
  -- eNoteref records the position of every note reference, so if
  -- none was recorded, there is nothing to replace:
  if M.null refPos
     then return bs
     else do
       unless (M.null (refPos `M.difference` notes)) $
         for_ (query missingRef bs) $ \ref -> do
           -- the current position is at the end of the document by now:
           pos <- maybe getPosition pure $ M.lookup ref refPos
           logMessage $ ReferenceNotFound ref pos
       return $ walk (replaceNote notes) bs

replaceNote :: M.Map Text Blocks -> Inline -> Inline
replaceNote noteTbl (RawInline (Format "noteref") ref) =
  Note $ maybe [] B.toList $ M.lookup ref noteTbl
replaceNote _ x = x

setInChapter :: PandocMonad m => HTMLParser m s a -> HTMLParser m s a
setInChapter = local (\s -> s {inChapter = True})

setInPlain :: PandocMonad m => HTMLParser m s a -> HTMLParser m s a
setInPlain = local (\s -> s {inPlain = True})

-- Some items should be handled differently when in a list item tag, e.g. checkbox
setInListItem :: PandocMonad m => HTMLParser m s a -> HTMLParser m s a
setInListItem = local (\s -> s {inListItem = True})

pHtml :: PandocMonad m => TagParser m Blocks
pHtml = pDocumentElement "html"

pBody :: PandocMonad m => TagParser m Blocks
pBody = pDocumentElement "body"

-- | Parses an @html@ or @body@ element.  Unlike 'pInTags', this
-- doesn't use 'try', which would keep all the tags of the document
-- alive (for backtracking) until the element has been parsed.
-- Backtracking isn't needed, since 'block' doesn't fail on any tag.
pDocumentElement :: PandocMonad m => Text -> TagParser m Blocks
pDocumentElement name = do
  TagOpen _ attr <- pSatisfy (matchTagOpen name [])
  for_ (lookup "lang" attr <|> lookup "xml:lang" attr) $
    updateState . B.setMeta "lang" . B.text
  mconcat <$> manyTill block (pCloses name <|> eof)

pHead :: PandocMonad m => TagParser m Blocks
pHead = pInTags "head" $ pTitle <|> pMetaTag <|> pBaseTag <|> (mempty <$ pAny)
  where pTitle = pInTags "title" inline >>= setTitle . trimInlines
        setTitle t = mempty <$ updateState (B.setMeta "title" t)
        pMetaTag = do
          mt <- pSatisfy (matchTagOpen "meta" [])
          let name = fromAttrib "name" mt
          if T.null name
             then return mempty
             else do
               let content = fromAttrib "content" mt
               updateState $ \s ->
                 let ps = parserState s in
                 s{ parserState = ps{
                      stateMeta = addMetaField name (B.text content)
                                   (stateMeta ps) } }
               return mempty
        pBaseTag = do
          bt <- pSatisfy (matchTagOpen "base" [])
          updateState $ \st -> st{ baseHref =
               parseURIReference $ T.unpack $ fromAttrib "href" bt }
          return mempty

block :: PandocMonad m => TagParser m Blocks
block = ((do
  tag <- lookAhead (pSatisfy isBlockTag)
  exts <- getOption readerExtensions
  case tag of
    TagOpen name attr ->
      let type' = fromMaybe "" $
                     lookup "type" attr <|> lookup "epub:type" attr
          role = fromMaybe "" $ lookup "role" attr
          epubExts = extensionEnabled Ext_epub_html_exts exts
      in
      case name of
        _ | name `elem` sectioningContent
          , epubExts
          , "chapter" `T.isInfixOf` type'
          -> eSection
        _ | epubExts
          , type' `elem` ["footnotes", "rearnotes"]
          -> eFootnotes
        _ | epubExts
          , type' `elem` ["footnote", "rearnote"]
          -> mempty <$ eFootnote
        _ | epubExts
          , type' == "toc"
          -> mempty <$ eTOC
        _ | "titlepage" `T.isInfixOf` type'
          , name `elem` ("section" : groupingContent)
          -> mempty <$ eTitlePage
        _ | role == "doc-endnotes"
          -> eFootnotes
        "p" -> pPara
        "h1" -> pHeader
        "h2" -> pHeader
        "h3" -> pHeader
        "h4" -> pHeader
        "h5" -> pHeader
        "h6" -> pHeader
        "blockquote" -> pBlockQuote
        "pre" -> pCodeBlock <|> pPreBlock
        "ul" -> pBulletList
        "ol" -> pOrderedList
        "dl" -> pDefinitionList
        "table" -> pTable block
        "hr" -> pHrule
        "html" -> pHtml
        "head" -> pHead
        "body" -> pBody
        "div"
          | extensionEnabled Ext_line_blocks exts
          , Just "line-block" <- lookup "class" attr
          -> pLineBlock
          | otherwise
          -> pDiv
        "aside" -> pDiv
        "section" -> pDiv
        "header" -> pDiv
        "main" -> pDiv
        "figure" -> pFigure
        "iframe" -> pIframe
        "style" -> pRawHtmlBlock
        "textarea" -> pRawHtmlBlock
        "switch"
          | epubExts
          -> eSwitch B.para block
        _ -> mzero
    _ -> mzero) <|> pPlain <|> pRawHtmlBlock) >>= \res ->
        res <$ trace (T.take 60 $ tshow $ B.toList res)

namespaces :: PandocMonad m => [(Text, TagParser m Inlines)]
namespaces = [(mathMLNamespace, pMath True)]

mathMLNamespace :: Text
mathMLNamespace = "http://www.w3.org/1998/Math/MathML"

eSwitch :: (PandocMonad m, Monoid a)
        => (Inlines -> a)
        -> TagParser m a
        -> TagParser m a
eSwitch constructor parser = try $ do
  guardEnabled Ext_epub_html_exts
  pSatisfy (matchTagOpen "switch" [])
  cases <- getFirst . mconcat <$>
            manyTill (First <$> (eCase <* skipMany pBlank) )
              (lookAhead $ try $ pSatisfy (matchTagOpen "default" []))
  skipMany pBlank
  fallback <- pInTags "default" (skipMany pBlank *> parser <* skipMany pBlank)
  skipMany pBlank
  pSatisfy (matchTagClose "switch")
  return $ maybe fallback constructor cases

eCase :: PandocMonad m => TagParser m (Maybe Inlines)
eCase = do
  skipMany pBlank
  TagOpen _ attr' <- lookAhead $ pSatisfy (matchTagOpen "case" [])
  let attr = toStringAttr attr'
  case flip lookup namespaces =<< lookup "required-namespace" attr of
    Just p -> Just <$> pInTags "case" (skipMany pBlank *> p <* skipMany pBlank)
    Nothing -> Nothing <$ manyTill pAny (pSatisfy (matchTagClose "case"))

eFootnote :: PandocMonad m => TagParser m ()
eFootnote = do
  inNotes <- inFootnotes <$> getState
  TagOpen tag attr' <- lookAhead $ pSatisfy
    (\case
       TagOpen _ attr'
         -> case lookup "type" attr' <|> lookup "epub:type" attr' of
              Just "footnote" -> True
              Just "rearnote" -> True
              _ -> inNotes
       _ -> False)
  let attr = toStringAttr attr'
  let ident = fromMaybe "" (lookup "id" attr)
  content <- local (\s -> s{ inNoteBody = True }) $ pInTags tag block
  updateState $ \s ->
    s {noteTable = M.insert ident content (noteTable s)}

eFootnotes :: PandocMonad m => TagParser m Blocks
eFootnotes = try $ do
  let notes = ["footnotes", "rearnotes"]
  (TagOpen tag attr') <- lookAhead pAny
  let attr = toStringAttr attr'
  guard (lookup "role" attr == Just "doc-endnotes") <|>
    (guardEnabled Ext_epub_html_exts >>
     guard (maybe False (`elem` notes)
             (lookup "type" attr <|> lookup "epub:type" attr)))
  updateState $ \s -> s{ inFootnotes = True }
  result <- pInTags tag block
  updateState $ \s -> s{ inFootnotes = False }
  if null result
     -- if it just contains notes, we don't need the container:
     then return result
     -- but there might be content other than notes, in which case
     -- we want a div:
     else return $ B.divWith (toAttr attr') result

eNoteref :: PandocMonad m => TagParser m Inlines
eNoteref = try $ do
  TagOpen tag attr <-
    pSatisfy (\case
                 TagOpen _ as
                    -> (lookup "type" as <|> lookup "epub:type" as)
                        == Just "noteref" ||
                        lookup "role" as == Just "doc-noteref"
                 _  -> False)
  ident <- case lookup "href" attr >>= T.uncons of
             Just ('#', rest) -> return rest
             _ -> mzero
  pos <- getPosition
  updateState $ \s ->
    s{ noteRefPos = M.insertWith (\_new old -> old) ident pos (noteRefPos s) }
  _ <- manyTill pAny (pSatisfy (\case
                                   TagClose t -> t == tag
                                   _          -> False))
  return $ B.rawInline "noteref" ident

-- Strip TOC if there is one, better to generate again
eTOC :: PandocMonad m => TagParser m ()
eTOC = try $ do
  guardEnabled Ext_epub_html_exts
  (TagOpen tag attr) <- lookAhead pAny
  guard $ (lookup "type" attr <|> lookup "epub:type" attr) == Just "toc"
  void (pInTags tag block)

pBulletList :: PandocMonad m => TagParser m Blocks
pBulletList = try $ do
  pSatisfy (matchTagOpen "ul" [])
  -- note: if they have an <ol> or <ul> not in scope of a <li>,
  -- treat it as a list item, though it's not valid xhtml...
  skipMany pBlank
  orphans <- many (do notFollowedBy (pSatisfy (matchTagOpen "li" []))
                      notFollowedBy (pSatisfy isTagClose)
                      block) -- e.g. <ul>, see #9187
  items <- manyTill pListItem (pCloses "ul")
  let items' = case orphans of
                 [] -> items
                 xs -> mconcat xs : items
  return $ B.bulletList $ map (fixPlains True) items'

pListItem :: PandocMonad m => TagParser m Blocks
pListItem = setInListItem $ do
  TagOpen _ attr' <- lookAhead $ pSatisfy (matchTagOpen "li" [])
  let attr = toStringAttr attr'
  let addId ident bs = case B.toList bs of
                           (Plain ils:xs) -> B.fromList (Plain
                                [Span (ident, [], []) ils] : xs)
                           _ -> B.divWith (ident, [], []) bs
  item <- pInTags "li" block
  skipMany pBlank
  orphans <- many (do notFollowedBy (pSatisfy (matchTagOpen "li" []))
                      notFollowedBy (pSatisfy isTagClose)
                      block) -- e.g. <ul>, see #9187
  skipMany pBlank
  return $ maybe id addId (lookup "id" attr) $ item <> mconcat orphans

pCheckbox :: PandocMonad m => TagParser m Inlines
pCheckbox = do
  -- <input> is a void element, so the closing tag is optional
  TagOpen _ attr' <- pSelfClosing (=="input")
                       (\as -> lookup "type" as == Just "checkbox")
  let attr = toStringAttr attr'
  let isChecked = isJust $ lookup "checked" attr
  let escapeSequence = B.str $ if isChecked then "\9746" else "\9744"
  return $ escapeSequence <> B.space


parseListStyleType :: Text -> ListNumberStyle
parseListStyleType "lower-roman" = LowerRoman
parseListStyleType "upper-roman" = UpperRoman
parseListStyleType "lower-alpha" = LowerAlpha
parseListStyleType "upper-alpha" = UpperAlpha
parseListStyleType "decimal"     = Decimal
parseListStyleType _             = DefaultStyle

parseTypeAttr :: Text -> ListNumberStyle
parseTypeAttr "i" = LowerRoman
parseTypeAttr "I" = UpperRoman
parseTypeAttr "a" = LowerAlpha
parseTypeAttr "A" = UpperAlpha
parseTypeAttr "1" = Decimal
parseTypeAttr _   = DefaultStyle

pOrderedList :: PandocMonad m => TagParser m Blocks
pOrderedList = try $ do
  TagOpen _ attribs' <- pSatisfy (matchTagOpen "ol" [])
  -- an <ol> inside the body of a note is an ordered list, not the
  -- list of notes (#11852):
  inNotes <- inFootnotes <$> getState
  inBody <- asks inNoteBody
  let isNoteList = inNotes && not inBody
  let attribs = toStringAttr attribs'
  let start = fromMaybe 1 $ lookup "start" attribs >>= safeRead
  let style = fromMaybe DefaultStyle
         $  (parseTypeAttr      <$> lookup "type" attribs)
        <|> (lookup "class" attribs >>= pickClassStyle)
        <|> (parseListStyleType <$> (lookup "style" attribs >>= pickListStyle))
        where
          pickListStyle = pickStyleAttrProps ["list-style-type", "list-style"]
          -- the list style may be one of several words in the class
          -- attribute:
          pickClassStyle = L.find (/= DefaultStyle)
                             . map parseListStyleType . T.words

  -- note: if they have an <ol> or <ul> not in scope of a <li>,
  -- treat it as a list item, though it's not valid xhtml...
  skipMany pBlank
  orphans <- many (do notFollowedBy (pSatisfy (matchTagOpen "li" []))
                      notFollowedBy (pSatisfy isTagClose)
                      block) -- e.g. <ul>, see #9187
  if isNoteList
     then do
       _ <- manyTill (eFootnote <|> pBlank) (pCloses "ol")
       return mempty
     else do
       items <- manyTill pListItem (pCloses "ol")
       let items' = case orphans of
                      [] -> items
                      xs -> mconcat xs : items
       return $ B.orderedListWith (start, style, DefaultDelim) $
                map (fixPlains True) items'

pDefinitionList :: PandocMonad m => TagParser m Blocks
pDefinitionList = try $ do
  pSatisfy (matchTagOpen "dl" [])
  items <- manyTill pDefListItem (pCloses "dl")
  return $ B.definitionList items

pDefListItem :: PandocMonad m => TagParser m (Inlines, [Blocks])
pDefListItem = try $ do
  let nonItem = pSatisfy (\t -> not (matchTagOpen "dt" [] t) &&
                  not (matchTagOpen "dd" [] t) && not (matchTagClose "dl" t))
  terms <- many1 (try $ skipMany nonItem >> pInTags "dt" inline)
  defs  <- many1 (try $ skipMany nonItem >> pInTags "dd" block)
  skipMany nonItem
  let term = L.foldl' (\x y -> if null x
                                  then trimInlines y
                                  else x <> B.linebreak <> trimInlines y)
                    mempty terms
  return (term, map (fixPlains True) defs)

fixPlains :: Bool -> Blocks -> Blocks
fixPlains inList bs = if any isParaish bs'
                         then B.fromList $ map plainToPara bs'
                         else bs
  where isParaish Para{}           = True
        isParaish CodeBlock{}      = True
        isParaish Header{}         = True
        isParaish BlockQuote{}     = True
        isParaish BulletList{}     = not inList
        isParaish OrderedList{}    = not inList
        isParaish DefinitionList{} = not inList
        isParaish _                = False
        bs' = B.toList bs

pRawTag :: PandocMonad m => TagParser m Text
pRawTag = do
  tag <- pAny
  let ignorable x = x `elem` ["html","head","body","!DOCTYPE","?xml"]
  if tagOpen ignorable (const True) tag || tagClose ignorable tag
     then return mempty
     else return $ renderTags' [tag]

pLineBlock :: PandocMonad m => TagParser m Blocks
pLineBlock = try $ do
  guardEnabled Ext_line_blocks
  _ <- pSatisfy $ tagOpen (=="div") (== [("class","line-block")])
  ils <- trimInlines . mconcat <$> manyTill inline (pSatisfy (tagClose (=="div")))
  let lns = map B.fromList $
            splitWhen (== LineBreak) $ filter (/= SoftBreak) $
            B.toList ils
  return $ B.lineBlock lns

isDivLike :: Text -> Bool
isDivLike "div"     = True
isDivLike "section" = True
isDivLike "header"  = True
isDivLike "main"    = True
isDivLike "aside"   = True
isDivLike _         = False

pDiv :: PandocMonad m => TagParser m Blocks
pDiv = do
  guardEnabled Ext_native_divs
  TagOpen tag attr' <- pSatisfy $ tagOpen isDivLike (const True)
  let (ident, classes, kvs) = toAttr attr'
  -- no 'try' here, since a div may contain the whole document
  -- (see 'pDocumentElement'):
  contents <- mconcat <$> manyTill block (pCloses tag <|> eof)
  let contents' = case B.unMany contents of
                    Header lev (hident,hclasses,hkvs) ils Seq.:<| rest
                        | hident == ident ->
                          B.Many $ Header lev ("",hclasses,hkvs) ils Seq.<| rest
                    _ -> contents
  let (classes', kvs') =
        case tag of
          "section" -> ("section":classes, kvs)
          "aside" -> ("aside":classes, kvs)
          "header" -> ("header":classes, kvs)
          "main" | Nothing <- lookup "role" kvs -> (classes, ("role", "main"):kvs)
          _ -> (classes, kvs)
  return $ B.divWith (ident, classes', kvs') contents'

pIframe :: PandocMonad m => TagParser m Blocks
pIframe = try $ do
  guardDisabled Ext_raw_html
  tag <- pSatisfy (tagOpen (=="iframe") (isJust . lookup "src"))
  skipMany pBlank
  pCloses "iframe" <|> eof
  url <- canonicalizeUrl $ fromAttrib "src" tag
  depth <- iframeDepth <$> getState
  -- limit nesting depth, since iframes that (indirectly) embed
  -- themselves would otherwise cause infinite recursion:
  if T.null url || depth >= maxIframeDepth
     then ignore $ renderTags' [tag, TagClose "iframe"]
     else catchError
       (do (bs, mbMime) <- openURL url
           case mbMime of
             Just mt
               | "text/html" `T.isPrefixOf` mt -> do
                    let inp = UTF8.toText bs
                    opts <- readerOpts <$> getState
                    Pandoc _ contents <- readHtmlWithDepth (depth + 1) opts inp
                    return $ B.divWith ("",["iframe"],[]) $ B.fromList contents
               | "image/" `T.isPrefixOf` mt -> do
                    return $ B.divWith ("",["iframe"],[]) $
                      B.plain $ B.image url "" mempty
             _ -> return $ B.divWith ("",["iframe"],[("src", url)]) mempty)
       (\e -> do
         logMessage $ CouldNotFetchResource url (renderError e)
         ignore $ renderTags' [tag, TagClose "iframe"])

maxIframeDepth :: Int
maxIframeDepth = 5

pRawHtmlBlock :: PandocMonad m => TagParser m Blocks
pRawHtmlBlock = do
  raw <- pHtmlBlock "script" <|> pHtmlBlock "style" <|> pHtmlBlock "textarea"
          <|> pRawTag
  exts <- getOption readerExtensions
  if extensionEnabled Ext_raw_html exts && not (T.null raw)
     then return $ B.rawBlock "html" raw
     else ignore raw

ignore :: (Monoid a, PandocMonad m) => Text -> TagParser m a
ignore raw = do
  pos <- getPosition
  -- raw can be null for tags like <!DOCTYPE>; see paRawTag
  -- in this case we don't want a warning:
  unless (T.null raw) $
    logMessage $ SkippedContent raw pos
  return mempty

pHtmlBlock :: PandocMonad m => Text -> TagParser m Text
pHtmlBlock t = try $ do
  open <- pSatisfy (matchTagOpen t [])
  contents <- manyTill pAny (pSatisfy (matchTagClose t))
  return $ renderTags' $ [open] <> contents <> [TagClose t]

-- Sets chapter context
eSection :: PandocMonad m => TagParser m Blocks
eSection = try $ do
  let matchChapter as = maybe False (T.isInfixOf "chapter")
                        (lookup "type" as <|> lookup "epub:type" as)
  let sectTag = tagOpen (`elem` sectioningContent) matchChapter
  TagOpen tag _ <- lookAhead $ pSatisfy sectTag
  setInChapter (pInTags tag block)

headerLevel :: Text -> TagParser m Int
headerLevel tagtype =
  case safeRead (T.drop 1 tagtype) of
        Just level ->
--          try (do
--            guardEnabled Ext_epub_html_exts
--            asks inChapter >>= guard
--            return (level - 1))
--            <|>
              return level
        Nothing -> Prelude.fail "Could not retrieve header level"

eTitlePage :: PandocMonad m => TagParser m ()
eTitlePage = try $ do
  let isTitlePage as = maybe False (T.isInfixOf "titlepage")
       (lookup "type" as <|> lookup "epub:type" as)
  let groupTag = tagOpen (\x -> x `elem` groupingContent || x == "section")
                          isTitlePage
  TagOpen tag _ <- lookAhead $ pSatisfy groupTag
  () <$ pInTags tag block

pHeader :: PandocMonad m => TagParser m Blocks
pHeader = try $ do
  TagOpen tagtype attr' <- pSatisfy $
                           tagOpen (`elem` ["h1","h2","h3","h4","h5","h6"])
                           (const True)
  let attr = toStringAttr attr'
  level <- headerLevel tagtype
  contents <- trimInlines . mconcat <$> manyTill inline (pCloses tagtype <|> eof)
  let ident = fromMaybe "" $ lookup "id" attr
  let classes = maybe [] T.words $ lookup "class" attr
  let keyvals = [(k,v) | (k,v) <- attr, k /= "class", k /= "id"]
  attr'' <- registerHeader (ident, classes, keyvals) contents
  return $ B.headerWith attr'' level contents

pHrule :: PandocMonad m => TagParser m Blocks
pHrule = do
  pSelfClosing (=="hr") (const True)
  inNotes <- inFootnotes <$> getState
  inBody <- asks inNoteBody
  return $ if inNotes && not inBody
              then mempty
              else B.horizontalRule

pBlockQuote :: PandocMonad m => TagParser m Blocks
pBlockQuote = do
  contents <- pInTags "blockquote" block
  return $ B.blockQuote $ fixPlains False contents

pPlain :: PandocMonad m => TagParser m Blocks
pPlain = do
  contents <- setInPlain $ trimInlines . mconcat <$> many1 inline
  if null contents
     then return mempty
     else return $ B.plain contents

pPara :: PandocMonad m => TagParser m Blocks
pPara = do
  contents <- trimInlines <$> pInTags "p" inline
  (do guardDisabled Ext_empty_paragraphs
      guard (null contents)
      return mempty)
    <|> return (B.para contents)

pFigure :: PandocMonad m => TagParser m Blocks
pFigure = do
  TagOpen tag attrList <- pSatisfy $ matchTagOpen "figure" []
  let parser = Left <$> pInTags "figcaption" block <|>
             (Right <$> block)
  (captions, rest) <- partitionEithers <$> manyTill parser (pCloses tag <|> eof)
  -- Concatenate all captions together
  return $ B.figureWith (toAttr attrList)
                        (B.simpleCaption (mconcat captions))
                        (mconcat rest)

pPreBlock :: PandocMonad m => TagParser m Blocks
pPreBlock = try $ do
  pSatisfy (matchTagOpen "pre" [])
  oldInPre <- inPre <$> getState
  updateState $ \st -> st{ inPre = True }
  contents <- mconcat <$> manyTill block (pCloses "pre" <|> eof)
  updateState $ \st -> st{ inPre = oldInPre }
  return contents

pCodeBlock :: PandocMonad m => TagParser m Blocks
pCodeBlock = try $ do
  TagOpen _ attr' <- pSatisfy (matchTagOpen "pre" [])
  -- merge attributes of `pre` and `code` tags
  TagOpen _ codeAttr <- pSatisfy (matchTagOpen "code" [])
  let stripLanguagePrefix x = fromMaybe x (T.stripPrefix "language-" x)
  let modifyClasses f ("class",v) =
        ("class", T.unwords . map f . T.words $ v)
      modifyClasses _ (k,v) = (k,v)
  -- pre's attributes take precedence (toAttr keeps the first of
  -- duplicate attributes):
  let attr = toAttr $ map (modifyClasses stripLanguagePrefix) $ attr' <> codeAttr
  contents <- manyTill pAny (pCloses "pre" <|> eof)
  let rawText = T.concat $ map tagToText contents
  -- drop trailing newline if any
  let result = case T.unsnoc rawText of
                    Just (result'', '\n') -> result''
                    _                     -> rawText
  return $ B.codeBlockWith attr result

tagToText :: Tag Text -> Text
tagToText (TagText s)      = s
tagToText (TagOpen "br" _) = "\n"
tagToText _                = ""

inline :: PandocMonad m => TagParser m Inlines
inline = pTagText <|> do
  tag <- lookAhead (pSatisfy isInlineTag)
  exts <- getOption readerExtensions
  case tag of
    TagOpen name attr ->
      case name of
        "a" | extensionEnabled Ext_epub_html_exts exts
          , Just "noteref" <- lookup "type" attr <|> lookup "epub:type" attr
          , Just ('#',_) <- lookup "href" attr >>= T.uncons
            -> eNoteref
          | Just "doc-noteref" <- lookup "role" attr
          , Just ('#',_) <- lookup "href" attr >>= T.uncons
            -> eNoteref
            | otherwise -> pLink
        "switch" -> eSwitch id inline
        "q" -> pQ
        "em" -> pEmph
        "i"  -> pEmph
        "strong" -> pStrong
        "b" -> pStrong
        "sup" -> pSuperscript
        "sub" -> pSubscript
        "small" -> pSmall
        "s" -> pStrikeout
        "strike" -> pStrikeout
        "del" -> pStrikeout
        "u" -> pUnderline
        "ins" -> pUnderline
        "br" -> pLineBreak
        "img" -> pImage
        "svg" -> pSvg
        "bdo" -> pBdo
        "tt" -> pCode
        "code" -> pCode
        "samp" -> pCodeWithClass "samp" "sample"
        "var" -> pCodeWithClass "var" "variable"
        "span" -> pSpan
        "math" -> pMath False
        "input"
          | lookup "type" attr == Just "checkbox"
          -> asks inListItem >>= guard >> pCheckbox
        "style"
          | extensionEnabled Ext_raw_html exts
          -> B.rawInline "html" <$> pHtmlBlock "style"
          | otherwise -> pHtmlBlock "style" >>= ignore
        "script"
          | Just x <- lookup "type" attr
          , "math/tex" `T.isPrefixOf` x -> pScriptMath
        _ | name `Set.member` htmlSpanLikeElements -> pSpanLike name
        _ -> pRawHtmlInline
    TagText _ -> pTagText
    _ -> pRawHtmlInline

pSelfClosing :: PandocMonad m
             => (Text -> Bool) -> ([Attribute Text] -> Bool)
             -> TagParser m (Tag Text)
pSelfClosing f g = do
  open <- pSatisfy (tagOpen f g)
  optional $ pSatisfy (tagClose f)
  return open

pQ :: PandocMonad m => TagParser m Inlines
pQ = try $ do
  TagOpen _ attrs <- pSatisfy $ tagOpenLit "q" (const True)
  case lookup "cite" attrs of
    Just url -> do
      let uid = fromMaybe mempty $
                   lookup "name" attrs <|> lookup "id" attrs
      let cls = maybe [] T.words $ lookup "class" attrs
      url' <- canonicalizeUrl url
      makeQuote $ B.spanWith (uid, cls, [("cite", escapeURI url')])
    Nothing -> makeQuote id
 where
  makeQuote wrapper = do
    ctx <- asks quoteContext
    let (constructor, innerContext) = case ctx of
                  InDoubleQuote -> (B.singleQuoted, InSingleQuote)
                  _             -> (B.doubleQuoted, InDoubleQuote)
    content <- withQuoteContext innerContext
                  (mconcat <$> manyTill inline (pCloses "q"))
    return $ extractSpaces (constructor . wrapper) content

pEmph :: PandocMonad m => TagParser m Inlines
pEmph = pInlinesInTags "em" B.emph <|> pInlinesInTags "i" B.emph

pStrong :: PandocMonad m => TagParser m Inlines
pStrong = pInlinesInTags "strong" B.strong <|> pInlinesInTags "b" B.strong

pSuperscript :: PandocMonad m => TagParser m Inlines
pSuperscript = pInlinesInTags "sup" B.superscript

pSubscript :: PandocMonad m => TagParser m Inlines
pSubscript = pInlinesInTags "sub" B.subscript

pSpanLike :: PandocMonad m => Text -> TagParser m Inlines
pSpanLike tagName = try $ do
  TagOpen _ attrs <- pSatisfy $ tagOpenLit tagName (const True)
  let (ids, cs, kvs) = toAttr attrs
  content <- mconcat <$> manyTill inline (pCloses tagName <|> eof)
  return $ B.spanWith (ids, tagName : cs, kvs) content

pSmall :: PandocMonad m => TagParser m Inlines
pSmall = pInlinesInTags "small" (B.spanWith ("",["small"],[]))

pStrikeout :: PandocMonad m => TagParser m Inlines
pStrikeout =
  pInlinesInTags "s" B.strikeout <|>
    pInlinesInTags "strike" B.strikeout <|>
    pInlinesInTags "del" B.strikeout <|>
    try (do pSatisfy (matchTagOpen "span" [("class","strikeout")])
            contents <- mconcat <$> manyTill inline (pCloses "span")
            return $ B.strikeout contents)

pUnderline :: PandocMonad m => TagParser m Inlines
pUnderline = pInlinesInTags "u" B.underline <|> pInlinesInTags "ins" B.underline

pLineBreak :: PandocMonad m => TagParser m Inlines
pLineBreak = do
  pSelfClosing (=="br") (const True)
  return B.linebreak

pLink :: PandocMonad m => TagParser m Inlines
pLink = try $ do
  tag@(TagOpen _ attr') <- pSatisfy $ tagOpenLit "a" (const True)
  let title = fromAttrib "title" tag
  let attr = toAttr $ filter (\(k,_) -> k /= "title" && k /= "href") attr'
  lab <- mconcat <$> manyTill inline (pCloses "a")
  st <- getState
  if inFootnotes st && maybeFromAttrib "role" tag == Just "doc-backlink"
     then return mempty
     else do
       -- check for href; if href, then a link, otherwise a span
       case maybeFromAttrib "href" tag of
            Nothing   ->
              return $ extractSpaces (B.spanWith attr) lab
            Just url' -> do
              url <- canonicalizeUrl url'
              return $ extractSpaces
                        (B.linkWith attr (escapeURI url) title) lab

pImage :: PandocMonad m => TagParser m Inlines
pImage = do
  tag@(TagOpen _ attr') <- pSelfClosing (=="img") (isJust . lookup "src")
  url <- canonicalizeUrl $ fromAttrib "src" tag
  let title = fromAttrib "title" tag
  let alt = fromAttrib "alt" tag
  let attr = toAttr $ filter (\(k,_) -> k /= "alt" && k /= "title" && k /= "src") attr'
  return $ B.imageWith attr (escapeURI url) title (B.text alt)

pSvg :: PandocMonad m => TagParser m Inlines
pSvg = do
  guardDisabled Ext_raw_html
  -- if raw_html enabled, parse svg tag as raw
  opent@(TagOpen _ attr') <- pSatisfy (matchTagOpen "svg" [])
  let (ident,cls,_) = toAttr attr'
  contents <- many (notFollowedBy (pCloses "svg") >> pAny)
  closet <- TagClose "svg" <$ (pCloses "svg" <|> eof)
  let rawText = T.strip $ renderTags' (opent : contents ++ [closet])
  let svgData = "data:image/svg+xml;base64," <>
                   UTF8.toText (encode $ UTF8.fromText rawText)
  let kvs = [("width", "1em") | "fa-w-14" `elem` cls ||
                                "fa-w-16" `elem` cls ||
                                "fa-fw" `elem` cls] -- #10134
  return $ B.imageWith (ident,cls,kvs) svgData mempty mempty

pCodeWithClass :: PandocMonad m => Text -> Text -> TagParser m Inlines
pCodeWithClass name class' = try $ do
  TagOpen open attr' <- pSatisfy $ tagOpen (== name) (const True)
  let (ids,cs,kvs) = toAttr attr'
      cs'          = class' : cs
  code open (ids,cs',kvs)

pCode :: PandocMonad m => TagParser m Inlines
pCode = try $ do
  (TagOpen open attr') <- pSatisfy $ tagOpen (`elem` ["code","tt"]) (const True)
  let attr = toAttr attr'
  code open attr

code :: PandocMonad m => Text -> Attr -> TagParser m Inlines
code open attr = do
  result <- mconcat <$> manyTill inline (pCloses open)
  return $ formatCode attr result

-- https://developer.mozilla.org/en-US/docs/Web/HTML/Element/bdo
-- Bidirectional Text Override
pBdo :: PandocMonad m => TagParser m Inlines
pBdo = try $ do
  TagOpen _ attr' <- lookAhead $ pSatisfy $ tagOpen (=="bdo") (const True)
  let attr = toStringAttr attr'
  contents <- pInTags "bdo" inline
  return $ case lookup "dir" attr of
    -- Only bdo with a direction matters
    Just dir -> B.spanWith ("", [], [("dir",T.toLower dir)]) contents
    Nothing  -> contents

pSpan :: PandocMonad m => TagParser m Inlines
pSpan = do
  (TagOpen _ attr') <- lookAhead (pSatisfy $ tagOpen (=="span") (const True))
  exts <- getOption readerExtensions
  let attr = toAttr attr'
  case attr of
     (_,cls,_) -- skip MathJaX-generated HTML; see #10673
       | "mjx-chtml" `elem` cls -> mempty <$ pInTags "span" inline
       | "MathJax_CHTML" `elem` cls -> mempty <$ pInTags "span" inline
       | "MathJax_Preview" `elem` cls -> mempty <$ pInTags "span" inline
       | "MJX_Assistive_MathML" `elem` cls -> pInTags "span" inline
     (_,["katex-html"],_) -> mempty <$ pInTags "span" inline
       -- skip HTML generated by KaTeX, since we get
       -- the math by parsing mathml (#9971)
     _ | extensionEnabled Ext_native_spans exts -> do
           contents <- pInTags "span" inline
           let classes = maybe [] T.words $ lookup "class" attr'
           let styleAttr   = fromMaybe "" $ lookup "style" attr'
           let fontVariant = fromMaybe "" $
                              pickStyleAttrProps ["font-variant"] styleAttr
           let isSmallCaps = fontVariant == "small-caps" ||
                               "smallcaps" `elem` classes
           let tag = if isSmallCaps then B.smallcaps else B.spanWith attr
           return $ tag contents
       | extensionEnabled Ext_raw_html exts -> do
            tag <- pSatisfy $ tagOpen (=="span") (const True)
            return $ B.rawInline "html" $ renderTags' [tag]
       | otherwise  -> pInTags "span" inline -- just contents

pRawHtmlInline :: PandocMonad m => TagParser m Inlines
pRawHtmlInline = do
  inplain <- asks inPlain
  result <- pSatisfy (tagComment (const True))
            <|> if inplain
                   then pSatisfy (not . isBlockTag)
                   else pSatisfy isInlineTag
  exts <- getOption readerExtensions
  let raw = renderTags' [result]
  if extensionEnabled Ext_raw_html exts
     then return $ B.rawInline "html" raw
     else ignore raw

mathMLToTeXMath :: Text -> Either Text Text
mathMLToTeXMath s = writeTeX <$> readMathML s

pScriptMath :: PandocMonad m => TagParser m Inlines
pScriptMath = try $ do
  TagOpen _ attr' <- pSatisfy $ tagOpen (=="script") (const True)
  isdisplay <- case lookup "type" attr' of
                    Just x | "math/tex" `T.isPrefixOf` x
                      -> return $ "display" `T.isSuffixOf` x
                    _ -> mzero
  contents <- innerText <$> manyTill pAny (pSatisfy (matchTagClose "script"))
  return $ (if isdisplay then B.displayMath else B.math) contents

pMath :: PandocMonad m => Bool -> TagParser m Inlines
pMath inCase = try $ do
  open@(TagOpen _ attr') <- pSatisfy $ tagOpen (=="math") (const True)
  -- we'll assume math tags are MathML unless specially marked
  -- otherwise...
  let attr = toStringAttr attr'
  unless inCase $
    guard (maybe True (== mathMLNamespace) (lookup "xmlns" attr))
  let constructor = case lookup "display" attr of
                       Just "block" -> B.displayMath
                       _ -> B.math
  contents <- manyTill pAny (pSatisfy (matchTagClose "math"))
  -- KaTeX and others include original TeX in annotation tag;
  -- just use this if present rather than parsing MathML:
  case extractTeXAnnotation contents of
    Just x -> return $ constructor x
    Nothing ->
      case mathMLToTeXMath (renderTags $
              [open] <> contents <> [TagClose "math"]) of
           Left _   -> return $ B.spanWith ("",["math"],attr) $ B.text $
                                 innerText contents
           Right "" -> return mempty
           Right x  -> return $ constructor x

extractTeXAnnotation :: [Tag Text] -> Maybe Text
extractTeXAnnotation [] = Nothing
extractTeXAnnotation (TagOpen "annotation" [("encoding","application/x-tex")]
                       : ts) =
  Just $ innerText $ takeWhile (~/= TagClose ("annotation" :: Text)) ts
extractTeXAnnotation (_:ts) = extractTeXAnnotation ts


pInlinesInTags :: PandocMonad m => Text -> (Inlines -> Inlines)
               -> TagParser m Inlines
pInlinesInTags tagtype f = extractSpaces f <$> pInTags tagtype inline

pTagText :: PandocMonad m => TagParser m Inlines
pTagText = try $ do
  pos <- getPosition
  (TagText str) <- pSatisfy isTagText
  st <- getState
  exts <- getOption readerExtensions
  let smart = extensionEnabled Ext_smart exts
  let mathDollars = extensionEnabled Ext_tex_math_dollars exts
  let backslashSpecial = extensionEnabled Ext_raw_tex exts ||
                         extensionEnabled Ext_tex_math_single_backslash exts ||
                         extensionEnabled Ext_tex_math_double_backslash exts
  -- Chars that could make pTagContents yield something different from
  -- a plain B.text decomposition into Str, Space, and SoftBreak:
  let needsParsing c =
        isBad c ||                    -- gets remapped (see pBad)
        (c == '$' && mathDollars) ||  -- may start tex math
        (c == '\\' && backslashSpecial) ||  -- raw tex or tex math
        (smart && (c == '\'' || c == '"' || c == '.' || c == '-'))
  if not (inPre st) && not (T.any needsParsing str)
     -- fast path: the result is a plain decomposition of the text into
     -- Str, Space, and SoftBreak, which is exactly what B.text gives us
     -- (adjacent Strs produced by pTagContents are merged by the
     -- Inlines Semigroup instance, so the results coincide):
     then return $ B.text str
     else do
       qu <- ask
       parsed <- lift $ lift $
                 flip runReaderT qu $ runParserT (many pTagContents) st "text"
                    (Sources [(pos, str)])
       case parsed of
            Left _        -> throwError $ PandocParseError $
                             "Could not parse `" <> str <> "'"
            Right result  -> return $ mconcat result

type InlinesParser m = HTMLParser m Sources

pTagContents :: PandocMonad m => InlinesParser m Inlines
pTagContents =
      pStr    -- can't consume the special chars that start the other
  <|> pSpace  -- parsers, so it is safe to try these two first
  <|> B.displayMath <$> mathDisplay
  <|> B.math        <$> mathInline
  <|> smartPunctuation pTagContents
  <|> pRawTeX
  <|> pSymbol
  <|> pBad

pRawTeX :: PandocMonad m => InlinesParser m Inlines
pRawTeX = do
  lookAhead $ try $ do
    char '\\'
    choice $ map (try . string) ["begin", "eqref", "ref"]
  guardEnabled Ext_raw_tex
  inp <- getInput
  st <- getState
  res <- lift $ runParserT (withRaw rawLaTeXInline) st "chunk" inp
  case res of
       Left _                -> mzero
       Right (contents, raw) -> do
         _ <- count (T.length raw) anyChar
         return $ B.rawInline "tex" contents

pStr :: PandocMonad m => InlinesParser m Inlines
pStr = do
  result <- many1 $ satisfy $ \c ->
                     not (isSpace c) && not (isSpecial c) && not (isBad c)
  updateLastStrPos
  return $ B.str $ T.pack result

isSpecial :: Char -> Bool
isSpecial '"'     = True
isSpecial '\''    = True
isSpecial '.'     = True
isSpecial '-'     = True
isSpecial '$'     = True
isSpecial '\\'    = True
isSpecial '\8216' = True
isSpecial '\8217' = True
isSpecial '\8220' = True
isSpecial '\8221' = True
isSpecial _       = False

pSymbol :: PandocMonad m => InlinesParser m Inlines
pSymbol = B.str . T.singleton <$> satisfy isSpecial

isBad :: Char -> Bool
isBad c = c >= '\128' && c <= '\159' -- not allowed in HTML

pBad :: PandocMonad m => InlinesParser m Inlines
pBad = do
  c <- satisfy isBad
  let c' = case c of
                '\128' -> '\8364'
                '\130' -> '\8218'
                '\131' -> '\402'
                '\132' -> '\8222'
                '\133' -> '\8230'
                '\134' -> '\8224'
                '\135' -> '\8225'
                '\136' -> '\710'
                '\137' -> '\8240'
                '\138' -> '\352'
                '\139' -> '\8249'
                '\140' -> '\338'
                '\142' -> '\381'
                '\145' -> '\8216'
                '\146' -> '\8217'
                '\147' -> '\8220'
                '\148' -> '\8221'
                '\149' -> '\8226'
                '\150' -> '\8211'
                '\151' -> '\8212'
                '\152' -> '\732'
                '\153' -> '\8482'
                '\154' -> '\353'
                '\155' -> '\8250'
                '\156' -> '\339'
                '\158' -> '\382'
                '\159' -> '\376'
                _      -> '?'
  return $ B.str $ T.singleton c'

pSpace :: PandocMonad m => InlinesParser m Inlines
pSpace = do
  inpre <- inPre <$> getState
  xs <- many1 (satisfy isSpace)
  if inpre
     then return $ makePreInlines xs
     else if '\n' `elem` xs
             then return B.softbreak
             else return B.space
 where
  makePreInlines cs =
    let chunks = splitWhen (=='\n') cs
        tostr = B.str . T.pack . map (\c -> if c == ' ' then '\160' else c)
    in  mconcat $ filter (/= B.str "")
                $ L.intersperse B.linebreak (map tostr chunks)

getTagName :: Tag Text -> Maybe Text
getTagName (TagOpen t _) = Just t
getTagName (TagClose t)  = Just t
getTagName _             = Nothing

isInlineTag :: Tag Text -> Bool
isInlineTag t = isCommentTag t || case t of
  TagOpen "script" _ -> "math/tex" `T.isPrefixOf` fromAttrib "type" t
  TagClose "script"  -> True
  TagOpen "style" _  -> True -- see #10643, invalid but it happens
  TagClose "style"   -> True
  TagOpen name _     -> isInlineTagName name
  TagClose name      -> isInlineTagName name
  _                  -> False
 where isInlineTagName x =
         x `Set.notMember` blockTags ||
         T.take 1 x == "?" -- processing instr.

isBlockTag :: Tag Text -> Bool
isBlockTag t = isBlockTagName || isTagComment t
                 where isBlockTagName =
                         case getTagName t of
                              Just x
                                | "?" `T.isPrefixOf` x -> True
                                | "!" `T.isPrefixOf` x -> True
                                | otherwise -> x `Set.member` blockTags
                                    || x `Set.member` eitherBlockOrInline
                              Nothing -> False

isTextTag :: Tag Text -> Bool
isTextTag = tagText (const True)

isCommentTag :: Tag Text -> Bool
isCommentTag = tagComment (const True)

--- parsers for use in markdown, textile readers

-- | The remaining input as lazy Text, without copying it into one
-- strict Text (which costs as much as the rest of the input when it
-- spans several chunks, e.g. several input files).
sourcesToLazyText :: Sources -> TL.Text
sourcesToLazyText = TL.fromChunks . map snd . unSources

-- | Tags (with positions) of the remaining input, with or without
-- warnings.
sourcesToTags :: Bool -> Sources -> [Tag Text]
sourcesToTags warn (Sources [(_, t)]) =
  canonicalizeTags $ parseTagsOptions
    parseOptions{ optTagWarning = warn, optTagPosition = True } t
sourcesToTags warn sources =
  map (fmap TL.toStrict) $ canonicalizeTags $ parseTagsOptions
    parseOptions{ optTagWarning = warn, optTagPosition = True }
    (sourcesToLazyText sources)

-- | Matches a stretch of HTML in balanced tags.
htmlInBalanced :: Monad m
               => (Tag Text -> Bool)
               -> ParsecT Sources st m Text
htmlInBalanced f =
  htmlInBalancedWith Nothing matchTags f >>= either (const mzero) return
  where matchTags tn ts = case htmlInBalanced' tn ts of
                            [] -> Left []
                            xs -> Right xs

-- | Matches an HTML element ending with an explicit closing tag.
-- Unlike 'htmlInBalanced', this uses HTML's rules for implicitly
-- closed elements (e.g. a @p@ is closed by another @p@ or a @div@)
-- to determine the element's extent.  It fails if the element is
-- implicitly closed.  If the element is not closed at all, it
-- returns 'Left' without consuming input, with the elements known
-- never to be closed; passing these back in avoids scanning to the
-- end of the input again for each of them.
htmlElementInBalanced :: Monad m
                      => Maybe UnclosedHtml
                      -> (Tag Text -> Bool)
                      -> ParsecT Sources st m (Either UnclosedHtml Text)
htmlElementInBalanced known = htmlInBalancedWith known htmlElementTags

htmlInBalancedWith :: Monad m
                   => Maybe UnclosedHtml
                   -> (Text -> [Tag Text] -> Either [(Int, Int)] [Tag Text])
                   -> (Tag Text -> Bool)
                   -> ParsecT Sources st m (Either UnclosedHtml Text)
htmlInBalancedWith known matchTags f = try $ do
  lookAhead (char '<')
  sources <- getInput
  let ts = sourcesToTags True sources
  let inp = sourcesToText sources
  case ts of
    (TagPosition sr sc : t@(TagOpen tn _) : rest) -> do
       guard $ f t
       -- void elements have no closing tag; without this check we'd
       -- scan to the end of the input looking for one (quadratic).
       guard $ not $ tn `Set.member` voidTags
       guard $ not $ hasTagWarning (t : take 1 rest)
       case known of
         Just u | isKnownUnclosed u sources -> return (Left u)
         _ -> case matchTags tn (t:rest) of
           Left [] -> mzero
           Left open -> return $ Left $
             UnclosedHtml inp (offsetsAt inp ((sr, sc) : open))
           Right xs -> case reverse xs of
                        (TagClose _ : TagPosition er ec : _) -> do
                          let ls = er - sr
                          let cs = ec - sc
                          lscontents <- T.unlines <$> count ls anyLine
                          cscontents <- count cs anyChar
                          closetag <- do
                            x <- many (satisfy (/='>'))
                            char '>'
                            return (x <> ">")
                          return $ Right $
                            lscontents <> T.pack cscontents <> T.pack closetag
                        _ -> mzero
    _ -> mzero

isKnownUnclosed :: UnclosedHtml -> Sources -> Bool
isKnownUnclosed (UnclosedHtml t offsets) sources@(Sources xs) =
  off `IntSet.member` offsets &&
    TL.fromStrict (TU.dropWord8 off t) == sourcesToLazyText sources
  where off = TU.lengthWord8 t - sum (map (TU.lengthWord8 . snd) xs)

-- | The byte offsets in the text of the given tagsoup positions.
offsetsAt :: Text -> [(Int, Int)] -> IntSet.IntSet
offsetsAt txt = IntSet.fromList . go 1 1 txt . L.sort
  where
    go _ _ _ [] = []
    go r c s ps@(p:ps')
      | (r, c) >= p = (if (r, c) == p then (offset s :) else id)
                        (go r c s ps')
      | otherwise = case T.uncons s of
          Nothing -> []
          Just ('\n', s') -> go (r + 1) 1 s' ps
          Just ('\t', s') -> go r (c + 8 - (c - 1) `mod` 8) s' ps
          Just (_, s') -> go r (c + 1) s' ps
    offset s = TU.lengthWord8 txt - TU.lengthWord8 s

htmlInBalanced' :: Text
                -> [Tag Text]
                -> [Tag Text]
htmlInBalanced' tagname ts = fromMaybe [] $ go 0 ts
  where go :: Int -> [Tag Text] -> Maybe [Tag Text]
        go n (t@(TagOpen tn' _):rest) | tn' == tagname =
              (t :) <$> go (n + 1) rest
        go 1 (t@(TagClose tn'):_) | tn' == tagname =
              return [t]
        go n (t@(TagClose tn'):rest)  | tn' == tagname =
              (t :) <$> go (n - 1) rest
        go n (t:ts') = (t :) <$> go n ts'
        go _ [] = mzero

-- | Given a list of tags starting with an open tag @tagname@,
-- returns the tags up to and including the explicit closing tag
-- for this element.  A stack of open elements is maintained, so
-- that elements implicitly closed by a start tag (according to
-- 'closes') are popped, and an end tag closes any open elements
-- above the matching one.  If the element itself is implicitly
-- closed, we stop scanning and return @Left []@.  If the input ends
-- first, we return the positions of the elements still open.
htmlElementTags :: Text
                -> [Tag Text]
                -> Either [(Int, Int)] [Tag Text]
htmlElementTags tagname ts =
  case ts of
    (t@TagOpen{} : rest) -> (t :) <$> go (0, 0) [(tagname, Nothing)] rest
    _ -> Left []
  where go :: (Int, Int) -> [(Text, Maybe (Int, Int))] -> [Tag Text]
           -> Either [(Int, Int)] [Tag Text]
        go _ stack (t@(TagPosition r c):rest) = (t :) <$> go (r, c) stack rest
        go pos stack (t@(TagOpen tn' _):rest) =
          case dropWhile ((tn' `closes`) . fst) stack of
            [] -> Left [] -- element implicitly closed
            stack'
              | tn' `Set.member` voidTags -> (t :) <$> go pos stack' rest
              | otherwise -> (t :) <$> go pos ((tn', Just pos) : stack') rest
        go pos stack (t@(TagClose tn'):rest) =
          case break ((== tn') . fst) stack of
            (_, [_]) -> Right [t] -- closes the element
            (_, _:stack') -> (t :) <$> go pos stack' rest
            (_, []) -> (t :) <$> go pos stack rest -- unmatched; ignore
        go pos stack (t:rest) = (t :) <$> go pos stack rest
        go _ stack [] = Left [p | (_, Just p) <- stack]

hasTagWarning :: [Tag Text] -> Bool
hasTagWarning (TagWarning _:_) = True
hasTagWarning _                = False

-- | Matches a tag meeting a certain condition.
htmlTag :: (HasReaderOptions st, Monad m)
        => (Tag Text -> Bool)
        -> ParsecT Sources st m (Tag Text, Text)
htmlTag f = try $ do
  lookAhead (char '<')
  startpos <- getPosition
  sources <- getInput
  let inp = sourcesToLazyText sources
  let ts = sourcesToTags False sources
  -- if the tag is the last token, there is no TagPosition after it;
  -- in that case its end is the end of the input (positions are 1-based).
  -- (Note: only computed when needed, to avoid a scan of the input.)
  let endOfInput = (fromIntegral (TL.count "\n" inp) + 1,
                    fromIntegral (TL.length (TL.takeWhileEnd (/= '\n') inp)) + 1)
  (next, ln, col) <- case ts of
                      (TagPosition{} : next : rest)
                        | f next ->
                           case dropWhile (not . isTagPosition) rest of
                             TagPosition ln col : _ -> return (next, ln, col)
                             _ -> let (ln, col) = endOfInput
                                  in return (next, ln, col)
                      _ -> mzero

  -- <www.boe.es/buscar/act.php?id=BOE-A-1996-8930#a66>
  -- should NOT be parsed as an HTML tag, see #2277,
  -- so we exclude . even though it's a valid character
  -- in XML element names
  let isNameChar c = isAlphaNum c || c == ':' || c == '-' || c == '_'
  let isName s = case T.uncons s of
                   Nothing      -> False
                   Just (c, cs) -> isLetter c && T.all isNameChar cs
  let isPI s = case T.uncons s of
                 Just ('?', _) -> True -- processing instruction
                 _             -> False
  let endpos = if ln == 1
                  then setSourceColumn startpos
                         (sourceColumn startpos + (col - 1))
                  else setSourceColumn (setSourceLine startpos
                                        (sourceLine startpos + (ln - 1)))
                         col
  let endAngle = try $
        do char '>'
           pos <- getPosition
           guard $ pos >= endpos

  let handleTag tagname = do
       -- basic sanity check, since the parser is very forgiving
       -- and finds tags in stuff like x<y)
       guard $ isName tagname || isPI tagname
       guard $ not $ T.null tagname
       -- <https://example.org> should NOT be a tag either.
       -- tagsoup will parse it as TagOpen "https:" [("example.org","")]
       guard $ T.last tagname /= ':'
       char '<'
       rendered <- manyTill anyChar endAngle
       return (next, T.pack $ "<" ++ rendered ++ ">")
  case next of
       TagComment s
         | "<!--" `TL.isPrefixOf` inp -> do
          string "<!--"
          count (T.length s) anyChar
          string "-->"
          stripComments <- getOption readerStripComments
          if stripComments
             then return (next, "")
             else return (next, "<!--" <> s <> "-->")
         | otherwise -> Prelude.fail "bogus comment mode, HTML5 parse error"
       TagOpen tagname attr -> do
         guard $ isPI tagname || all (isName . fst) attr
         handleTag tagname
       TagClose tagname ->
         handleTag tagname
       _ -> mzero

-- Utilities

-- | Adjusts a url according to the document's base URL.
canonicalizeUrl :: PandocMonad m => Text -> TagParser m Text
canonicalizeUrl url
  | "data:" `T.isPrefixOf` url = return url
  | otherwise = do
     mbBaseHref <- baseHref <$> getState
     return $ case (parseURIReference (T.unpack url), mbBaseHref) of
                   (Just rel, Just bs) -> tshow (rel `nonStrictRelativeTo` bs)
                   _                   -> url
