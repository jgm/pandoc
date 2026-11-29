{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns      #-}
{- |
   Module      : Text.Pandoc.Writers.Man
   Copyright   : Copyright (C) 2007-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Conversion of 'Pandoc' documents to roff man page format.

-}
module Text.Pandoc.Writers.Man ( writeMan ) where
import Control.Monad ( liftM, zipWithM, unless )
import Control.Monad.State.Strict ( StateT, gets, modify, evalStateT )
import Control.Monad.Trans (MonadTrans(lift))
import Data.List (intersperse)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe, catMaybes)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Text.Pandoc.Builder (deleteMeta)
import Text.Pandoc.Class.PandocMonad (PandocMonad, report)
import Text.Pandoc.Definition
import Text.Pandoc.Logging
import Text.Pandoc.Options
import Text.DocLayout
import Text.Pandoc.Shared
import Text.Pandoc.URI
import Text.Pandoc.Walk (walk)
import qualified Text.Pandoc.Writers.AnnotatedTable as Ann
import Text.Pandoc.Writers.Math
import Text.Pandoc.Writers.Shared
import Text.Pandoc.Writers.Roff
import Text.Pandoc.Highlighting
import Text.Printf (printf)
import Skylighting (TokenType(..), SourceLine, FormatOptions, defaultFormatOpts,
                    defStyle, TokenStyle(..), Style(..))

-- | Convert Pandoc to Man.
writeMan :: PandocMonad m => WriterOptions -> Pandoc -> m Text
writeMan opts document =
  evalStateT (pandocToMan opts document) defaultWriterState

-- | Return roff man representation of document.
pandocToMan :: PandocMonad m => WriterOptions -> Pandoc -> StateT WriterState m Text
pandocToMan opts (Pandoc meta blocks) = do
  titleText <- inlineListToMan opts $ docTitle meta
  let title' = render Nothing titleText
  let setFieldsFromTitle =
       case T.break (== ' ') title' of
           (cmdName, rest) -> case T.break (=='(') cmdName of
                                   (xs, ys) | "(" `T.isPrefixOf` ys
                                                && ")" `T.isSuffixOf` ys ->
                                     defField "title" xs .
                                     defField "section" (T.init $ T.drop 1 ys) .
                                     case T.splitOn "|" rest of
                                          (ft:hds) ->
                                            defField "footer" (T.strip ft) .
                                            defField "header"
                                               (T.strip $ mconcat hds)
                                          [] -> id
                                   _  -> defField "title" title'
  metadata <- metaToContext opts
              (blockListToMan opts)
              (fmap chomp . inlineListToMan opts)
              $ deleteMeta "title" meta
  body <- blockListToMan opts blocks
  notes <- gets stNotes
  notes' <- notesToMan opts (reverse notes)
  let main = body $$ notes' $$ text ""
  hasTables <- gets stHasTables
  let context = defField "body" main
              $ setFieldsFromTitle
              $ defField "has-tables" hasTables
                metadata
  return $ renderWithTemplate opts context main

escString :: WriterOptions -> Text -> Text
escString opts = escapeString True (if writerPreferAscii opts
                                       then AsciiOnly
                                       else AllowUTF8)

-- | Return man representation of notes.
notesToMan :: PandocMonad m => WriterOptions -> [[Block]] -> StateT WriterState m (Doc Text)
notesToMan opts notes =
  if null notes
     then return empty
     else (text ".SH NOTES" $$) . vcat <$> zipWithM (noteToMan opts) [1..] notes

-- | Return man representation of a note.
noteToMan :: PandocMonad m => WriterOptions -> Int -> [Block] -> StateT WriterState m (Doc Text)
noteToMan opts num note = do
  contents <- blockListToMan opts note
  let marker = cr <> text ".SS " <> brackets (text (show num))
  return $ marker $$ contents

-- We split inline lists into sentences, and print one sentence per
-- line.  roff treats the line-ending period differently.
-- See http://code.google.com/p/pandoc/issues/detail?id=148.

-- | Convert Pandoc block element to man.
blockToMan :: PandocMonad m
           => WriterOptions -- ^ Options
           -> Block         -- ^ Block element
           -> StateT WriterState m (Doc Text)
blockToMan opts (Div _ bs) = blockListToMan opts bs
blockToMan opts (Plain inlines) =
  splitSentences <$> inlineListToMan opts inlines
blockToMan opts (Para inlines) = do
  contents <- inlineListToMan opts inlines
  return $ text ".PP" $$ splitSentences contents
blockToMan opts (LineBlock lns) =
  blockToMan opts $ linesToPara lns
blockToMan _ b@(RawBlock f str)
  | f == Format "man" = return $ literal str
  | otherwise         = do
      report $ BlockNotRendered b
      return empty
blockToMan _ HorizontalRule = return $ literal ".PP" $$ literal "   *   *   *   *   *"
blockToMan opts (Header level _ inlines) = do
  -- headings are bold, so font changes in them need to keep bold:
  modify $ \st -> st{ stInHeader = True }
  contents <- inlineListToMan opts (singleLine inlines)
  modify $ \st -> st{ stInHeader = False }
  let heading = case level of
                  1 -> ".SH "
                  _ -> ".SS "
  return $ nowrap $ literal heading <> contents
blockToMan opts (CodeBlock attr str) = do
  hlCode <- case highlight (writerSyntaxMap opts) (formatSource opts)
                  attr str of
              Right d -> pure d
              Left msg -> do
                unless (T.null msg) $ report $ CouldNotHighlight msg
                pure $ formatSource opts defaultFormatOpts
                          (map (\t -> [(NormalTok,t)]) $ T.lines str)
  pure $ literal ".IP" $$
         literal ".EX" $$
         hlCode $$
         literal ".EE"
blockToMan opts (BlockQuote blocks) = do
  contents <- blockListToMan opts blocks
  return $ literal ".RS" $$ contents $$ literal ".RE"
blockToMan opts (Table attr blkCapt specs thead tbody tfoot) =
  let (caption, alignments, widths, _, _) =
        toLegacyTable blkCapt specs thead tbody tfoot
      Ann.Table _ _ _ (Ann.TableHead _ headRows) bodies
                (Ann.TableFoot _ footRows) =
        Ann.toTable attr blkCapt specs thead tbody tfoot
      headerCells (Ann.HeaderRow _ _ cs) = cs
      bodyCells (Ann.BodyRow _ _ rh rb) = rh <> rb
      headers = map headerCells headRows
      rows = concatMap (\(Ann.TableBody _ _ ih rs) ->
                          map headerCells ih <> map bodyCells rs) bodies
             <> map headerCells footRows
      aligncode AlignLeft    = "l"
      aligncode AlignRight   = "r"
      aligncode AlignCenter  = "c"
      aligncode AlignDefault = "l"
  in do
  caption' <- inlineListToMan opts caption
  modify $ \st -> st{ stHasTables = True }
  let iwidths = if all (== 0) widths
                   then repeat ""
                   else map (T.pack . printf "w(%0.1fn)" . (70 *)) widths
  -- 78n default width - 8n indent = 70n
  let colformats = zipWith (\align width -> aligncode align <> width)
                     alignments iwidths
  -- header cells are bold:
  let headerColformats = zipWith (\align width -> aligncode align <> "b" <> width)
                           alignments iwidths
  -- as before, a header row with only empty cells is omitted:
  let isEmptyCell (Ann.Cell _ _ (Cell _ _ _ _ bs)) = null bs
  let headerGrid = if all (all isEmptyCell) headers
                      then []
                      else tableGrid (length specs) headers
  let bodyGrid = tableGrid (length specs) rows
  -- tbl uses one format line per row, the last applying to all
  -- remaining rows; a row in which a cell starts uses the column
  -- format, a column spanned from the left 's', and from above '^':
  let formatLine fs = T.unwords . zipWith formatEntry fs
      formatEntry f TblCell{} = f
      formatEntry f TblEmpty  = f
      formatEntry _ TblHSpan  = "s"
      formatEntry _ TblVSpan  = "^"
  -- Since the last format line applies to all remaining rows, we
  -- can omit trailing lines that are the same as the one before;
  -- in particular, a table without spans needs only one line:
  let dropRepeats (x:y:zs) | x == y = dropRepeats (y:zs)
      dropRepeats zs = zs
  let formatLines =
        case dropRepeats (reverse (map (formatLine headerColformats) headerGrid <>
                                   map (formatLine colformats) bodyGrid)) of
          []     -> [T.unwords colformats <> "."]
          (l:ls) -> reverse ((l <> ".") : ls)
  let coldescriptions = vcat (map literal formatLines)
  -- Vertical space at the beginning of a cell misaligns the cells
  -- in a row.  So we render paragraphs as Plain, separated by .sp
  -- (.PP would also reset the indentation), and if a cell starts
  -- with another kind of block (e.g. a list, which uses .IP), we
  -- suppress paragraph spacing in the cell with .PD 0:
  let cellToMan bs = do
        d <- vcat <$> zipWithM cellBlockToMan (Nothing : map Just bs) bs
        pure $ case bs of
                 (Para{}:_)  -> d
                 (Plain{}:_) -> d
                 []          -> d
                 _           -> literal ".PD 0" $$ d $$ literal ".PD"
      cellBlockToMan prev (Para ils) =
        (case prev of
           Nothing        -> id
           Just Header{}  -> id -- see blockListToMan
           Just Para{}    -> (literal ".sp" $$)
           Just Plain{}   -> (literal ".sp" $$)
           Just _         -> (literal ".PP" $$))
        <$> blockToMan opts (Plain ils)
      cellBlockToMan _ b = blockToMan opts b
  -- in the data, a column spanned from the left has no entry, and
  -- a column spanned from above has an empty entry:
  let entryToMan (TblCell bs) = Just . textBlock <$> cellToMan bs
      entryToMan TblEmpty     = pure $ Just $ textBlock empty
      entryToMan TblVSpan     = pure $ Just empty
      entryToMan TblHSpan     = pure Nothing
      textBlock d = literal "T{" $$ d $$ literal "T}"
  let rowToMan entries =
        hcat . intersperse (char '@') . catMaybes <$> mapM entryToMan entries
  -- font changes in header cells need to keep bold:
  modify $ \st -> st{ stInHeader = True }
  colheadings <- mapM rowToMan headerGrid
  modify $ \st -> st{ stInHeader = False }
  let colheadings' = if null colheadings
                        then empty
                        else vcat colheadings $$ char '_'
  body <- mapM rowToMan bodyGrid
  return $ literal ".PP" $$ caption' $$
           literal ".TS" $$ literal "tab(@);" $$ coldescriptions $$
           colheadings' $$ vcat body $$ literal ".TE"
blockToMan opts (BulletList items) = do
  contents <- mapM (bulletListItemToMan opts) items
  return (vcat contents)
blockToMan opts (OrderedList attribs items) = do
  let markers = take (length items) $ orderedListMarkers attribs
  let indent = 1 + maybe 0 maximum (nonEmpty (map T.length markers))
  contents <- mapM (\(num, item) -> orderedListItemToMan opts num indent item) $
              zip markers items
  return (vcat contents)
blockToMan opts (DefinitionList items) = do
  contents <- mapM (definitionListItemToMan opts) items
  return (vcat contents)
blockToMan opts (Figure attr capt body) = do
  blockToMan opts (figureDiv attr capt body)

-- | An entry in a row of a tbl table.
data TblEntry = TblCell [Block] -- ^ a cell starts here
              | TblHSpan        -- ^ spanned by a cell to the left
              | TblVSpan        -- ^ spanned by a cell above
              | TblEmpty        -- ^ no cell

-- | Lay out rows of cells on a grid with the given number of columns,
-- taking row and column spans into account.
tableGrid :: Int -> [[Ann.Cell]] -> [[TblEntry]]
tableGrid numcols rows =
  [ [ M.findWithDefault TblEmpty (r, c) grid | c <- [0 .. numcols - 1] ]
  | r <- [0 .. length rows - 1] ]
  where
    -- M.unions is left-biased, so earlier cells take precedence:
    grid = M.unions
      [ M.fromList [ ((r + dr, c + dc), entry dr dc)
                   | dr <- [0 .. rs - 1], dc <- [0 .. cs - 1] ]
      | (r, row) <- zip [0 :: Int ..] rows
      , Ann.Cell _ (Ann.ColNumber c) (Cell _ _ (RowSpan rs) (ColSpan cs) bs)
          <- row
      , let entry 0 0 = TblCell bs
            entry 0 _ = TblHSpan
            entry _ 0 = TblVSpan
            entry _ _ = TblHSpan ]

-- | Convert bullet list item (list of blocks) to man.
bulletListItemToMan :: PandocMonad m => WriterOptions -> [Block] -> StateT WriterState m (Doc Text)
bulletListItemToMan _ [] = return empty
bulletListItemToMan opts (Para first:rest) =
  bulletListItemToMan opts (Plain first:rest)
bulletListItemToMan opts (Plain first:rest) = do
  first' <- blockToMan opts (Plain first)
  rest' <- blockListToMan opts rest
  let first'' = literal ".IP \\(bu 2" $$ first'
  let rest''  = if null rest
                   then empty
                   else literal ".RS 2" $$ rest' $$ literal ".RE"
  return (first'' $$ rest'')
bulletListItemToMan opts blocks = do
  contents <- blockListToMan opts blocks
  return $ literal ".IP \\(bu 2" $$ literal ".RS 2" $$ contents $$ literal ".RE"

-- | Convert ordered list item (a list of blocks) to man.
orderedListItemToMan :: PandocMonad m
                     => WriterOptions -- ^ options
                     -> Text   -- ^ order marker for list item
                     -> Int      -- ^ number of spaces to indent
                     -> [Block]  -- ^ list item (list of blocks)
                     -> StateT WriterState m (Doc Text)
orderedListItemToMan _ _ _ [] = return empty
orderedListItemToMan opts num indent (Para first:rest) =
  orderedListItemToMan opts num indent (Plain first:rest)
orderedListItemToMan opts num indent (first:rest) = do
  first' <- blockToMan opts first
  rest' <- blockListToMan opts rest
  let num' = printf ("%" ++ show (indent - 1) ++ "s") num
  let first'' = literal (".IP \"" <> T.pack num' <> "\" " <> tshow indent) $$ first'
  let rest''  = if null rest
                   then empty
                   else literal (".RS " <> tshow indent) $$ rest' $$
                        literal ".RE"
  return $ first'' $$ rest''

-- | Convert definition list item (label, list of blocks) to man.
definitionListItemToMan :: PandocMonad m
                        => WriterOptions
                        -> ([Inline],[[Block]])
                        -> StateT WriterState m (Doc Text)
definitionListItemToMan opts (label, defs) = do
  -- in most man pages, option and other code in option lists is boldface,
  -- but not other things, so we try to reproduce this style:
  -- the tag of .TP must be a single line:
  labelText <- inlineListToMan opts (singleLine label)
  contents <- if null defs
                 then return empty
                 else case mconcat defs of
                          (x:xs) -> do
                            first' <- blockToMan opts $
                                      case x of
                                           Para y -> Plain y
                                           _      -> x
                            rest' <- liftM vcat $ mapM
                                        (\item -> blockToMan opts item) xs
                            return $ first' $$
                                     if null xs
                                        then empty
                                        else literal ".RS" $$ rest' $$ literal ".RE"
                          [] -> return empty
  return $ literal ".TP" $$ nowrap labelText $$ contents

-- | Convert list of Pandoc block elements to man.
blockListToMan :: PandocMonad m
               => WriterOptions -- ^ Options
               -> [Block]       -- ^ List of block elements
               -> StateT WriterState m (Doc Text)
blockListToMan opts blocks =
  vcat <$> mapM (blockToMan opts) (go blocks)
 where
   -- Avoid .PP right after .SH; this is a no-op in groff man and mandoc
   -- but may cause unwanted extra space in some renderers (see #9020)
   go [] = []
   go (h@Header{} : Para ils : rest) = h : Plain ils : go rest
   go (x : xs) = x : go xs

-- | Simplify inlines for a context where the output must be a
-- single line, such as a heading: links and images are replaced
-- by their text, since they are rendered using macros on separate
-- lines, and line breaks are replaced by spaces.
singleLine :: [Inline] -> [Inline]
singleLine = walk go
  where
    go (Link _ txt _)       = Span nullAttr txt
    go (Image _ alt _)      = Span nullAttr alt
    go LineBreak            = Space
    go (Math DisplayMath m) = Math InlineMath m
    go x                    = x

-- | Convert list of Pandoc inline elements to man.
inlineListToMan :: PandocMonad m => WriterOptions -> [Inline] -> StateT WriterState m (Doc Text)
inlineListToMan opts lst = hcat <$> mapM (inlineToMan opts) lst

-- | Convert Pandoc inline element to man.
inlineToMan :: PandocMonad m => WriterOptions -> Inline -> StateT WriterState m (Doc Text)
inlineToMan opts (Span _ ils) = inlineListToMan opts ils
inlineToMan opts (Emph lst) =
  withFontFeature 'I' (inlineListToMan opts lst)
-- Underline is not supported, so treat the same as Emph
inlineToMan opts (Underline lst) =
  withFontFeature 'I' (inlineListToMan opts lst)
inlineToMan opts (Strong lst) =
  withFontFeature 'B' (inlineListToMan opts lst)
inlineToMan opts (Strikeout lst) = do
  contents <- inlineListToMan opts lst
  return $ literal "[STRIKEOUT:" <> contents <> char ']'
inlineToMan opts (Superscript lst) = do
  contents <- inlineListToMan opts lst
  return $ char '^' <> contents <> char '^'
inlineToMan opts (Subscript lst) = do
  contents <- inlineListToMan opts lst
  return $ char '~' <> contents <> char '~'
inlineToMan opts (SmallCaps lst) = inlineListToMan opts lst -- not supported
inlineToMan opts (Quoted SingleQuote lst) = do
  contents <- inlineListToMan opts lst
  return $ char '`' <> contents <> char '\''
inlineToMan opts (Quoted DoubleQuote lst) = do
  contents <- inlineListToMan opts lst
  return $ literal "\\(lq" <> contents <> literal "\\(rq"
inlineToMan opts (Cite _ lst) =
  inlineListToMan opts lst
inlineToMan opts (Code _ str) =
  withFontFeature 'C' (return (literal $ escString opts str))
inlineToMan opts (Str str@(T.uncons -> Just ('.',_))) =
  return $ afterBreak "\\&" <> literal (escString opts str)
-- T} at the beginning of a line would end a text block in a table:
inlineToMan opts (Str str)
  | "T}" `T.isPrefixOf` str =
  return $ afterBreak "\\&" <> literal (escString opts str)
inlineToMan opts (Str str) = return $ literal $ escString opts str
inlineToMan opts (Math InlineMath str) =
  lift (texMathToInlines InlineMath str) >>= inlineListToMan opts
inlineToMan opts (Math DisplayMath str) = do
  contents <- lift (texMathToInlines DisplayMath str) >>= inlineListToMan opts
  return $ cr <> literal ".RS" $$ contents $$ literal ".RE"
inlineToMan _ il@(RawInline f str)
  | f == Format "man" = return $ literal str
  | otherwise         = do
      report $ InlineNotRendered il
      return empty
-- Note: we don't use .P here, because it would end an
-- indented paragraph (e.g. a list item).
inlineToMan _ LineBreak = return $ cr <> literal ".br" <> cr
inlineToMan _ SoftBreak = return $ afterBreak "\\" <> space
inlineToMan _ Space = return $ afterBreak "\\" <> space
inlineToMan opts (Link _ txt (src, _))
  | not (isURI src) = inlineListToMan opts txt -- skip relative links
  | otherwise       = do
  let srcSuffix = fromMaybe src (T.stripPrefix "mailto:" src)
  linktext <- case txt of
                [Str s] | escapeURI s == srcSuffix -> pure mempty
                _ -> inlineListToMan opts txt
  let (start, end) = if "mailto:" `T.isPrefixOf` src
                        then (".MT", ".ME")
                        else (".UR", ".UE")
  return $ "\\c" <> cr -- \c avoids extra space
        $$ nowrap (start <+> literal srcSuffix)
        $$ linktext
        $$ (end <+> "\\c" <> cr)  -- \c avoids space after
inlineToMan opts (Image attr alternate (source, tit)) = do
  let txt = if null alternate || (alternate == [Str ""]) ||
               (alternate == [Str source]) -- to prevent autolinks
               then [Str "image"]
               else alternate
  linkPart <- inlineToMan opts (Link attr txt (source, tit))
  return $ char '[' <> literal "IMAGE: " <> linkPart <> char ']'
inlineToMan _ (Note contents) = do
  -- add to notes in state
  modify $ \st -> st{ stNotes = contents : stNotes st }
  notes <- gets stNotes
  let ref = tshow (length notes)
  return $ char '[' <> literal ref <> char ']'

formatSource :: WriterOptions -> FormatOptions -> [SourceLine] -> Doc Text
formatSource wopts fopts = vcat . map (formatSourceLine wopts fopts)

formatSourceLine :: WriterOptions -> FormatOptions -> SourceLine -> Doc Text
-- note: we don't use blankline here, since consecutive blanklines
-- are collapsed:
formatSourceLine _wopts _fopts [] = literal "\n"
formatSourceLine wopts fopts ts@((_,firstTxt):_) =
  (case T.uncons firstTxt of
     Just ('.',_) -> literal "\\&"
     _ -> mempty) <> mconcat (map (formatTok wopts fopts) ts) <> literal "\n"

formatTok :: WriterOptions -> FormatOptions -> (TokenType, Text) -> Doc Text
formatTok wopts _fopts (toktype, t) =
  let txt = literal (escString wopts t)
      styleMap = case writerHighlightMethod wopts of
        Skylighting style   -> Just $ tokenStyles style
        DefaultHighlighting -> Just $ tokenStyles defaultStyle
        _ -> Nothing
      tokStyle = fromMaybe defStyle $ styleMap >>= M.lookup toktype
  in  if toktype == NormalTok
         then txt
         else
           let fonts = ['B' | tokenBold tokStyle] ++
                       ['I' | tokenItalic tokStyle || tokenUnderline tokStyle]
            in if null fonts
                  then txt
                  else literal ("\\f[" <> T.pack fonts <> "]") <>
                       txt <>
                       literal "\\f[R]"
