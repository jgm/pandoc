{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
--   Module      : Text.Pandoc.Readers.XML
--   Copyright   : Copyright (C) 2025- Massimiliano Farinella and John MacFarlane
--   License     : GNU GPL, version 2 or above
--
--   Maintainer  : Massimiliano Farinella <massifrg@gmail.com>
--   Stability   : WIP
--   Portability : portable
--
-- Conversion of (Pandoc specific) xml to 'Pandoc' document.
module Text.Pandoc.Readers.XML (readXML) where

import Control.Monad (msum)
import Control.Monad.Except (throwError)
import Control.Monad.State.Strict (StateT (runStateT), modify)
import Data.Char (isSpace)
import Data.Default (Default (..))
import qualified Data.List as L
import qualified Text.Pandoc.MetaFields as MF
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as S (Set, fromList, member)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Data.Text.Read as TR
import Data.Version (Version, makeVersion)
import Text.Pandoc.Builder
import Text.Pandoc.Class.PandocMonad
import Text.Pandoc.Error (PandocError (..))
import Text.Pandoc.Options
import Text.Pandoc.Parsing (ToSources, toSources)
import Text.Pandoc.Sources (sourcesToText)
import Text.Pandoc.Version (pandocVersion)
import Text.Pandoc.XML.Compact hiding (attrValue)
import Text.Pandoc.XMLFormat

-- TODO: use xmlPath state to give better context when an error occurs

type XMLReader m = StateT XMLReaderState m

data XMLReaderState = XMLReaderState
  { xmlApiVersion :: Version,
    xmlMeta :: Meta,
    xmlPath :: [Text]
  }
  deriving (Show)

instance Default XMLReaderState where
  def =
    XMLReaderState
      { xmlApiVersion = pandocVersion,
        xmlMeta = mempty,
        xmlPath = ["root"]
      }

readXML :: (PandocMonad m, ToSources a) => ReaderOptions -> a -> m Pandoc
readXML _ inp = do
  let sources = toSources inp
  tree <-
    either (throwError . PandocXMLError "") return $
      parseXMLContents mempty (sourcesToText sources)
  (bs, st') <- flip runStateT def $ mapM parseBlock tree
  let blockList = toList $ concatMany bs
  return $ Pandoc (xmlMeta st') blockList

concatMany :: [Many a] -> Many a
concatMany = Many . mconcat . map unMany

parseBlocks :: (PandocMonad m) => [Node] -> XMLReader m Blocks
parseBlocks contents = concatMany <$> mapM parseBlock contents

getBlocks :: (PandocMonad m) => Node -> XMLReader m Blocks
getBlocks e = parseBlocks (children e)

-- | The name of an element, for error messages.
elementName :: Node -> Text
elementName = decodeUtf8 . elName

-- | A tag or attribute name from "Text.Pandoc.XMLFormat", for
-- comparing with names in the input.
xmlName :: Text -> ByteString
xmlName = encodeUtf8

attrValue :: Text -> Node -> Text
attrValue attr =
  fromMaybe "" . maybeAttrValue attr

maybeAttrValue :: Text -> Node -> Maybe Text
maybeAttrValue attr = findAttrLocal (xmlName attr)

parseBlock :: (PandocMonad m) => Node -> XMLReader m Blocks
parseBlock n = case kind n of
  ElementNode -> parseBlockElement n
  TextNode -> textBlock
  CDataNode -> textBlock
  _ -> return mempty -- comments and processing instructions
  where
    textBlock =
      if T.all isSpace (textT n)
        then return mempty
        else throwError $ PandocXMLError "" "non-space characters out of inline context"

parseBlockElement :: (PandocMonad m) => Node -> XMLReader m Blocks
parseBlockElement e = do
  case elName e of
        "Pandoc" -> parsePandoc
        "blocks" -> getBlocks e
        "meta" ->
          let entry_els = childrenNamed (xmlName tgNameMetaMapEntry) e
           in do
                entries <- catMaybes <$> mapM parseMetaMapEntry entry_els
                mapM_ (uncurry addMeta) entries
                return mempty
        "Para" -> para <$> getInlines (children e)
        "Plain" -> do
          ils <- getInlines (children e)
          return $ singleton . Plain . toList $ ils
        "Header" -> (headerWith attr level) <$> getInlines (children e)
          where
            level = textToInt (attrValue atNameLevel e) 1
            attr = attrFromElementExcept [atNameLevel] e
        "HorizontalRule" -> return horizontalRule
        "BlockQuote" -> do
          contents <- getBlocks e
          return $ blockQuote contents
        "Div" -> do
          contents <- getBlocks e
          return $ divWith (attrFromElement e) contents
        "BulletList" -> do
          items <- getListItems e
          return $ bulletList items
        "OrderedList" -> do
          items <- getListItems e
          return $ orderedListWith (getListAttributes e) items
        "DefinitionList" -> do
          let items_contents = getContentsOfElements (isElementNamed (xmlName tgNameDefListItem)) (children e)
          items <- mapM parseDefinitionListItem items_contents
          return $ definitionList items
        "Figure" -> do
          let attr = attrFromElement e
              (maybe_caption_el, contents) = partitionFirstChildNamed "Caption" $ children e
          figure_caption <- case (maybe_caption_el) of
            Just (caption_el) -> parseCaption $ children caption_el
            Nothing -> pure emptyCaption
          blocks <- parseBlocks contents
          return $ figureWith attr figure_caption blocks
        "CodeBlock" -> do
          let attr = attrFromElement e
          return $ codeBlockWith attr $ strContentRecursive e
        "RawBlock" -> do
          let format = (attrValue atNameFormat e)
          return $ rawBlock format $ strContentRecursive e
        "LineBlock" -> do
          lins <- mapM getInlines (contentsOfChildren (xmlName tgNameLineItem) (children e))
          return $ lineBlock lins
        "Table" -> do
          -- TODO: check unexpected items
          let attr = attrFromElement e
              (maybe_caption_el, after_caption) = partitionFirstChildNamed "Caption" $ children e
              table_children = elementsWithNames (S.fromList [xmlName tgNameColspecs, "TableHead", "TableBody", "TableFoot"]) after_caption
          colspecs <- getColspecs $ L.find (named (xmlName tgNameColspecs)) table_children
          tbs <- getTableBodies $ filter (named "TableBody") table_children
          th <- getTableHead $ L.find (named "TableHead") table_children
          tf <- getTableFoot $ L.find (named "TableFoot") table_children
          capt <- parseMaybeCaptionElement maybe_caption_el
          case colspecs of
            Nothing -> return mempty
            Just cs -> return $ fromList [Table attr capt cs th tbs tf]
        _ -> do
          throwError $ PandocXMLError "" ("unexpected element \"" <> elementName e <> "\" in blocks context")
  where
    parsePandoc = do
      let version = maybeAttrValue atNameApiVersion e
          apiversion = case (version) of
            Just (v) -> makeVersion $ map (read . T.unpack) $ T.splitOn "," v
            Nothing -> pandocVersion
       in modify $ \st -> st {xmlApiVersion = apiversion}
      getBlocks e

getListItems :: (PandocMonad m) => Node -> XMLReader m [Blocks]
getListItems e =
  let items_els = childrenNamed (xmlName tgNameListItem) e
   in do
        mapM getBlocks items_els

getContentsOfElements :: (Node -> Bool) -> [Node] -> [[Node]]
getContentsOfElements filter_element contents =
  map children $ filter (\c -> isElement c && filter_element c) contents

textToInt :: Text -> Int -> Int
textToInt t deflt = case TR.signed TR.decimal (T.strip t) of
  Right (n, rest) | T.null rest -> n
  _ -> deflt

-- | Split text into 'Str', 'Space' and 'SoftBreak' inlines.  This is
-- 'Text.Pandoc.Builder.text', but it builds a list instead of a 'Seq'.
textToInlines :: Text -> [Inline]
textToInlines t
  | T.null t = []
  | isSpaceChar (T.head t) =
      case T.span isSpaceChar t of
        (spaces, rest) ->
          (if T.any isNewlineChar spaces then SoftBreak else Space)
            : textToInlines rest
  | otherwise =
      case T.break isSpaceChar t of
        (word, rest) -> Str word : textToInlines rest
  where
    isSpaceChar c = c == ' ' || c == '\n' || c == '\r' || c == '\t'
    isNewlineChar c = c == '\n' || c == '\r'

parseInline :: (PandocMonad m) => Node -> XMLReader m Inlines
parseInline n = case kind n of
  ElementNode -> parseInlineElement n
  TextNode -> return $ fromList $ textToInlines $ textT n
  CDataNode -> return $ fromList $ textToInlines $ textT n
  _ -> return mempty -- comments and processing instructions

parseInlineElement :: (PandocMonad m) => Node -> XMLReader m Inlines
parseInlineElement e =
  case elName e of
        "Space" ->
          let count = textToInt (attrValue atNameSpaceCount e) 1
           in return $ fromList $ replicate count Space
        "Str" -> return $ fromList [Str $ attrValue atNameStrContent e]
        "Emph" -> innerInlines emph
        "Strong" -> innerInlines strong
        "Strikeout" -> innerInlines strikeout
        "Subscript" -> innerInlines subscript
        "Superscript" -> innerInlines superscript
        "Underline" -> innerInlines underline
        "SoftBreak" -> return softbreak
        "LineBreak" -> return linebreak
        "SmallCaps" -> innerInlines smallcaps
        "Quoted" -> case (attrValue atNameQuoteType e) of
          "SingleQuote" -> innerInlines singleQuoted
          _ -> innerInlines doubleQuoted
        "Math" -> case (attrValue atNameMathType e) of
          "DisplayMath" -> pure $ displayMath $ strContentRecursive e
          _ -> pure $ math $ strContentRecursive e
        "Span" -> innerInlines $ spanWith (attrFromElement e)
        "Code" -> do
          let attr = attrFromElement e
          return $ codeWith attr $ strContentRecursive e
        "Link" -> innerInlines $ linkWith attr url title
          where
            url = attrValue atNameLinkUrl e
            title = attrValue atNameTitle e
            attr = attrFromElementExcept [atNameLinkUrl, atNameTitle] e
        "Image" -> innerInlines $ imageWith attr url title
          where
            url = attrValue atNameImageUrl e
            title = attrValue atNameTitle e
            attr = attrFromElementExcept [atNameImageUrl, atNameTitle] e
        "RawInline" -> do
          let format = (attrValue atNameFormat e)
          return $ rawInline format $ strContentRecursive e
        "Note" -> do
          contents <- getBlocks e
          return $ note contents
        "Cite" ->
          let (maybe_citations_el, contents) = partitionFirstChildNamed (xmlName tgNameCitations) $ children e
           in case (maybe_citations_el) of
                Just citations_el -> do
                  citations <- parseCitations $ children citations_el
                  (innerInlines' contents) $ cite citations
                Nothing -> getInlines contents
        _ -> do
          throwError $ PandocXMLError "" ("unexpected element \"" <> elementName e <> "\" in inline context")
  where
    innerInlines' contents f =
      f . concatMany
        <$> mapM parseInline contents
    innerInlines f = innerInlines' (children e) f

getInlines :: (PandocMonad m) => [Node] -> XMLReader m Inlines
getInlines contents = concatMany <$> mapM parseInline contents

getListAttributes :: Node -> ListAttributes
getListAttributes e = (start, style, delim)
  where
    start = textToInt (attrValue atNameStart e) 1
    style = case (attrValue atNameNumberStyle e) of
      "Example" -> Example
      "Decimal" -> Decimal
      "LowerRoman" -> LowerRoman
      "UpperRoman" -> UpperRoman
      "LowerAlpha" -> LowerAlpha
      "UpperAlpha" -> UpperAlpha
      _ -> DefaultStyle
    delim = case (attrValue atNameNumberDelim e) of
      "Period" -> Period
      "OneParen" -> OneParen
      "TwoParens" -> TwoParens
      _ -> DefaultDelim

contentsOfChildren :: ByteString -> [Node] -> [[Node]]
contentsOfChildren tag = getContentsOfElements (named tag)

alignmentFromText :: Text -> Alignment
alignmentFromText t = case t of
  "AlignLeft" -> AlignLeft
  "AlignRight" -> AlignRight
  "AlignCenter" -> AlignCenter
  _ -> AlignDefault

-- NB. 'reads' is used rather than 'Data.Text.Read.double', which is
-- not correctly rounded and so would not round-trip column widths.
getColWidth :: Text -> ColWidth
getColWidth txt = case reads (T.unpack txt) of
  [(value, "")] -> if value == 0.0 then ColWidthDefault else ColWidth value
  _ -> ColWidthDefault

getColspecs :: (PandocMonad m) => Maybe Node -> XMLReader m (Maybe [ColSpec])
getColspecs Nothing = pure Nothing
getColspecs (Just cs) = do
  return $ Just $ map elementToColSpec (childrenNamed "ColSpec" cs)
  where
    elementToColSpec e = (alignmentFromText $ attrValue atNameAlignment e, getColWidth $ attrValue atNameColWidth e)

getTableBody :: (PandocMonad m) => Node -> XMLReader m (Maybe TableBody)
getTableBody body_el = do
  let attr = attrFromElementExcept [atNameRowHeadColumns] body_el
      bh = childrenNamed (xmlName tgNameBodyHeader) body_el
      bb = childrenNamed (xmlName tgNameBodyBody) body_el
      headcols = textToInt (attrValue atNameRowHeadColumns body_el) 0
  hrows <- mconcat <$> mapM getRows bh
  brows <- mconcat <$> mapM getRows bb
  return $ Just $ TableBody attr (RowHeadColumns headcols) hrows brows

getTableBodies :: (PandocMonad m) => [Node] -> XMLReader m [TableBody]
getTableBodies body_elements = do
  catMaybes <$> mapM getTableBody body_elements

getTableHead :: (PandocMonad m) => Maybe Node -> XMLReader m TableHead
getTableHead maybe_e = case maybe_e of
  Just e -> do
    let attr = attrFromElement e
    rows <- getRows e
    return $ TableHead attr rows
  Nothing -> return $ TableHead nullAttr []

getTableFoot :: (PandocMonad m) => Maybe Node -> XMLReader m TableFoot
getTableFoot maybe_e = case maybe_e of
  Just e -> do
    let attr = attrFromElement e
    rows <- getRows e
    return $ TableFoot attr rows
  Nothing -> return $ TableFoot nullAttr []

getCell :: (PandocMonad m) => Node -> XMLReader m Cell
getCell c = do
  let alignment = alignmentFromText $ attrValue atNameAlignment c
      rowspan = RowSpan $ textToInt (attrValue atNameRowspan c) 1
      colspan = ColSpan $ textToInt (attrValue atNameColspan c) 1
      attr = attrFromElementExcept [atNameAlignment, atNameRowspan, atNameColspan] c
  blocks <- getBlocks c
  return $ Cell attr alignment rowspan colspan (toList blocks)

getRows :: (PandocMonad m) => Node -> XMLReader m [Row]
getRows e = mapM getRow $ childrenNamed "Row" e
  where
    getRow r = do
      cells <- mapM getCell (childrenNamed "Cell" r)
      return $ Row (attrFromElement r) cells

parseCitations :: (PandocMonad m) => [Node] -> XMLReader m [Citation]
parseCitations contents = do
  maybecitations <- mapM getCitation contents
  return $ catMaybes maybecitations
  where
    getCitation :: (PandocMonad m) => Node -> XMLReader m (Maybe Citation)
    getCitation e
      | isElement e =
        if named "Citation" e
          then do
            p <- inlinesOfChildrenNamed (xmlName tgNameCitationPrefix) e
            s <- inlinesOfChildrenNamed (xmlName tgNameCitationSuffix) e
            return $
              Just
                ( Citation
                    { citationId = attrValue "id" e,
                      citationPrefix = toList p,
                      citationSuffix = toList s,
                      citationMode = case (attrValue atNameCitationMode e) of
                        "AuthorInText" -> AuthorInText
                        "SuppressAuthor" -> SuppressAuthor
                        _ -> NormalCitation,
                      citationNoteNum = textToInt (attrValue atNameCitationNoteNum e) 0,
                      citationHash = textToInt (attrValue atNameCitationHash e) 0
                    }
                )
          else do
            return Nothing
      | otherwise = return Nothing
      where
        inlinesOfChildrenNamed tag el = getInlines $ concatMap children (childrenNamed tag el)

parseMaybeCaptionElement :: (PandocMonad m) => Maybe Node -> XMLReader m Caption
parseMaybeCaptionElement Nothing = pure emptyCaption
parseMaybeCaptionElement (Just e) = parseCaption $ children e

parseCaption :: (PandocMonad m) => [Node] -> XMLReader m Caption
parseCaption contents =
  let (maybe_shortcaption_el, caption_contents) = partitionFirstChildNamed (xmlName tgNameShortCaption) contents
   in do
        blocks <- parseBlocks caption_contents
        case (maybe_shortcaption_el) of
          Just shortcaption_el -> do
            short_caption <- getInlines (children shortcaption_el)
            return $ caption (Just $ toList short_caption) blocks
          Nothing -> return $ caption Nothing blocks

parseDefinitionListItem :: (PandocMonad m) => [Node] -> XMLReader m (Inlines, [Blocks])
parseDefinitionListItem contents = do
  let term_contents = getContentsOfElements (isElementNamed (xmlName tgNameDefListTerm)) contents
      defs_elements = filter (isElementNamed (xmlName tgNameDefListDef)) contents
  term_inlines <- getInlines (concat term_contents)
  defs <- mapM getBlocks defs_elements
  return (term_inlines, defs)

isElementNamed :: ByteString -> Node -> Bool
isElementNamed t c = isElement c && named t c

childrenNamed :: ByteString -> Node -> [Node]
childrenNamed tag = filterChildren (named tag)

elementsWithNames :: S.Set ByteString -> [Node] -> [Node]
elementsWithNames tags =
  filter (\c -> isElement c && elName c `S.member` tags)

-- | The first element, if it has this name and only whitespace,
-- comments and processing instructions come before it, and what
-- follows it.
partitionFirstChildNamed :: ByteString -> [Node] -> (Maybe Node, [Node])
partitionFirstChildNamed tag contents = case (contents) of
  (c : rest) -> case kind c of
    ElementNode
      | named tag c -> (Just c, rest)
      | otherwise -> (Nothing, contents)
    CommentNode -> partitionFirstChildNamed tag rest
    InstructionNode -> partitionFirstChildNamed tag rest
    _ | T.all isSpace (textT c) -> partitionFirstChildNamed tag rest
      | otherwise -> (Nothing, contents)
  [] -> (Nothing, contents)

type PandocAttr = (Text, [Text], [(Text, Text)])

attrFromElement :: Node -> PandocAttr
attrFromElement = attrFromElementExcept []

-- | Build a pandoc 'Attr' from an element's XML attributes, skipping
-- the attributes whose (decoded) names are listed in the first argument
-- in addition to @id@ and @class@, which become the identifier and the
-- classes of the 'Attr'.
attrFromElementExcept :: [Text] -> Node -> PandocAttr
attrFromElementExcept skip e = go (attributes e) "" "" []
  where
    go [] idn classes kvs = (idn, T.words classes, reverse kvs)
    go ((k, v) : as) idn classes kvs =
      case localName k of
        "id" -> go as v classes kvs
        "class" -> go as idn v kvs
        name ->
          let name' = decodeAttrName (decodeUtf8 name)
           in if name' `elem` skip
                then go as idn classes kvs
                else go as idn classes ((name', v) : kvs)

addMeta :: (PandocMonad m) => (ToMetaValue a) => Text -> a -> XMLReader m ()
addMeta field val = modify (setMeta field val)

instance HasMeta XMLReaderState where
  setMeta field v s = s {xmlMeta = setMeta field v (xmlMeta s)}

  deleteMeta field s = s {xmlMeta = deleteMeta field (xmlMeta s)}

parseMetaMapEntry :: (PandocMonad m) => Node -> XMLReader m (Maybe (Text, MetaValue))
parseMetaMapEntry e =
  let key = attrValue atNameMetaMapEntryKey e
   in case (key) of
        "" -> pure Nothing
        k -> do
          maybe_value <- parseMetaMapEntryContents $ children e
          case (maybe_value) of
            Nothing -> return Nothing
            Just v -> return $ Just (k, v)

parseMetaMapEntryContents :: (PandocMonad m) => [Node] -> XMLReader m (Maybe MetaValue)
parseMetaMapEntryContents cs = msum <$> mapM parseMeta cs

getElementText :: Node -> T.Text
getElementText = strContent

parseMeta :: (PandocMonad m) => Node -> XMLReader m (Maybe MetaValue)
parseMeta n = case kind n of
  ElementNode -> parseMetaElement n
  TextNode -> textMeta
  CDataNode -> textMeta
  _ -> return Nothing -- comments and processing instructions
  where
    textMeta =
      if T.all isSpace (textT n)
        then return Nothing
        else throwError $ PandocXMLError "" "non-space characters out of inline context in metadata"

parseMetaElement :: (PandocMonad m) => Node -> XMLReader m (Maybe MetaValue)
parseMetaElement e =
  case elName e of
        "MetaBool" -> case (attrValue atNameMetaBoolValue e) of
          "true" -> return $ Just $ MetaBool True
          _ -> return $ Just $ MetaBool False
        "MetaString" -> return $ Just $ MetaString (getElementText e)
        "MetaInlines" -> do
          inlines <- getInlines (children e)
          return $ Just $ MetaInlines $ toList inlines
        "MetaBlocks" -> do
          blocks <- getBlocks e
          return $ Just $ MetaBlocks $ toList blocks
        "MetaList" -> do
          maybe_items <- mapM parseMeta $ children e
          let items = catMaybes maybe_items
           in -- TODO: report empty MetaList?
              return $ Just $ MetaList items
        "MetaMap" ->
          let entry_els = childrenNamed (xmlName tgNameMetaMapEntry) e
           in do
                entries <- catMaybes <$> mapM parseMetaMapEntry entry_els
                if null entries
                  then
                    -- TODO: report empty MetaMap
                    return Nothing
                  else return $ Just $ MetaMap $ MF.fromList entries
        _ -> do
          throwError $ PandocXMLError "" ("unexpected element \"" <> elementName e <> "\" in metadata")
