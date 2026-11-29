{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE ViewPatterns      #-}
{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Readers.Man
   Copyright   : Copyright (C) 2018-2020 Yan Pashkovsky and John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : Yan Pashkovsky <yanp.bugz@gmail.com>
   Stability   : WIP
   Portability : portable

Conversion of man to 'Pandoc' document.
-}
module Text.Pandoc.Readers.Man (readMan) where

import Data.Char (toLower)
import Data.Default (Default)
import Control.Monad (mzero, guard, void)
import Control.Monad.Trans (lift)
import Control.Monad.Except (throwError)
import Data.Maybe (catMaybes)
import Data.List (intersperse, mapAccumL)
import qualified Data.Text as T
import Text.Pandoc.Builder as B
import Text.Pandoc.Class.PandocMonad (PandocMonad(..), report)
import Text.Pandoc.Logging (LogMessage(..))
import Text.Pandoc.Options
import Text.Pandoc.Parsing.Capabilities
import Text.Pandoc.Parsing
import Text.Pandoc.Walk (query)
import Text.Pandoc.Readers.Roff  -- TODO explicit imports
import qualified Text.Pandoc.Parsing as P
import qualified Data.Foldable as Foldable
import qualified Data.Set as Set
import Text.Pandoc.Shared (extractSpaces, compactifyTable)

data ManState = ManState { readerOptions   :: ReaderOptions
                         , manLogMessages  :: []LogMessage
                         , manIdentifiers  :: Set.Set T.Text
                         , metadata        :: Meta
                         , tableCellsPlain :: Bool
                         } deriving Show

instance Default ManState where
  def = ManState { readerOptions   = def
                 , manLogMessages  = []
                 , manIdentifiers  = Set.empty
                 , metadata        = nullMeta
                 , tableCellsPlain = True }

instance HasReaderOptions ManState where
  extractReaderOptions = readerOptions

instance HasLogMessages ManState where
  addLogMessage msg st = st{ manLogMessages = msg : manLogMessages st }
  getLogMessages st = reverse $ manLogMessages st

instance HasIdentifierList ManState where
  extractIdentifierList = manIdentifiers
  updateIdentifierList f st = st{ manIdentifiers = f $ manIdentifiers st }

type ManParser m = P.ParsecT [RoffToken] ManState m


-- | Read man (troff) from an input string and return a Pandoc document.
readMan :: (PandocMonad m, ToSources a)
        => ReaderOptions
        -> a
        -> m Pandoc
readMan opts s = do
  let Sources inps = toSources s
  tokenz <- lexRoffInputs inps
  let state = def {readerOptions = opts} :: ManState
  eitherdoc <- readWithMTokens parseMan state
     (Foldable.toList . unRoffTokens $ tokenz)
  either (throwError . fromParsecError (Sources inps)) return eitherdoc


readWithMTokens :: PandocMonad m
        => ParsecT [RoffToken] ManState m a  -- ^ parser
        -> ManState                         -- ^ initial state
        -> [RoffToken]                       -- ^ input
        -> m (Either ParseError a)
readWithMTokens parser state input =
  runParserT parser state "source" input


parseMan :: PandocMonad m => ManParser m Pandoc
parseMan = do
  bs <- many parseBlock <* eof
  meta <- metadata <$> getState
  let (Pandoc _ blocks) = doc $ mconcat bs
  reportLogMessages
  return $ Pandoc meta blocks

parseBlock :: PandocMonad m => ManParser m Blocks
parseBlock = choice [ parseList
                    , parseDefinitionList
                    , parseHeader
                    , parseTable
                    , parseTitle
                    , parseCodeBlock
                    , parseBlockQuote
                    , parseNewParagraph
                    , parsePara
                    , skipUnknownMacro
                    ]

parseTable :: PandocMonad m => ManParser m Blocks
parseTable = do
  updateState $ \st -> st { tableCellsPlain = True }
  let isTbl Tbl{} = True
      isTbl _     = False
  Tbl _opts rows _pos <- msatisfy isTbl
  case rows of
    (_:_) -> do
      let numcols = maximum $ map (length . fst) rows
      -- the alignment of a column is determined by the first format
      -- row that gives it one (so, e.g., spans are skipped):
      let colAlignment i =
            case [al | (fs, _) <- rows
                     , f <- take 1 (drop i fs)
                     , Just al <- [columnTypeToAlignment (columnType f)]] of
              (al:_) -> al
              []     -> AlignDefault
      let alignments = map colAlignment [0 .. numcols - 1]
      let (headerRows', bodyRows') =
            case rows of
              (h:x:bs)
               | isHrule x -> ([h], filter (not . isHrule) bs)
              _ -> ([], filter (not . isHrule) rows)
      let parseRow (fs, cells) = rowEntries fs <$> mapM parseTableCell cells
      headerRows <- mapM parseRow headerRows'
      bodyRows <- mapM parseRow bodyRows'
      isPlainTable <- tableCellsPlain <$> getState
      let widths = if isPlainTable
                      then repeat ColWidthDefault
                      else repeat $ ColWidth (1.0 / fromIntegral numcols)
      return $ compactifyTable
             $ B.table B.emptyCaption (zip alignments widths)
                  (TableHead nullAttr $ toRows headerRows)
                  [TableBody nullAttr 0 [] $ toRows bodyRows]
                  (TableFoot nullAttr [])
    [] -> do -- empty table
      return $ B.table B.emptyCaption [] (TableHead nullAttr []) [] (TableFoot nullAttr [])

 where

  parseTableCell ts = do
    st <- getState
    let ts' = Foldable.toList $ unRoffTokens ts
    let plaintcell = try $ do
          skipMany memptyLine
          plain . trimInlines <$> (parseInlines <* eof)
    let blockstcell = try $ do
          skipMany memptyLine
          mconcat <$> many parseBlock <* eof
    -- a cell can only be parsed as plain if it has no blank lines
    -- (except at the start) or tables, so don't try otherwise:
    let isBlockToken EmptyLine = True
        isBlockToken Tbl{}     = True
        isBlockToken _         = False
    let mightBePlain = not $ any isBlockToken $
                         dropWhile isEmptyLine ts'
    res <- if null ts'
              then return $ Just mempty
              else if mightBePlain
                      then either (const Nothing) Just <$>
                             lift (readWithMTokens plaintcell st ts')
                      else return Nothing
    case res of
      Nothing -> do
        res' <- lift $ readWithMTokens blockstcell st ts'
        case res' of
          Left _  -> Prelude.fail "Could not parse table cell"
          Right x -> do
            updateState $ \s -> s{ tableCellsPlain = False }
            return x
      Just x -> return x

  isHrule :: TableRow -> Bool
  isHrule (fs@(_:_), _)
    | all ((`elem` ['_','-','=']) . columnType) fs = True
  isHrule (_, [RoffTokens ss]) =
    case Foldable.toList ss of
      [TextLine [RoffStr (T.unpack -> [c])]] -> c `elem` ['_','-','=']
      _                     -> False
  isHrule _ = False

  columnTypeToAlignment :: Char -> Maybe Alignment
  columnTypeToAlignment c =
    case toLower c of
      'a' -> Just AlignLeft
      'c' -> Just AlignCenter
      'l' -> Just AlignLeft
      'n' -> Just AlignRight
      'r' -> Just AlignRight
      _   -> Nothing

  -- Match up the data cells in a row with the column formats,
  -- handling horizontal (@s@) and vertical (@^@) spans.
  rowEntries :: [CellFormat] -> [Blocks] -> [TblEntry]
  rowEntries = go []
    where
      go acc [] xs = reverse acc ++ map (TblCell 1) xs
      go acc (f:fs) xs =
        case columnType f of
          c | toLower c == 's' ->
              case acc of
                (TblCell n b : acc') -> go (TblCell (n + 1) b : acc') fs xs
                (TblVSpan n : acc')  -> go (TblVSpan (n + 1) : acc') fs xs
                []                   -> go [TblCell 1 mempty] fs xs
          '^' -> go (TblVSpan 1 : acc) fs (drop 1 xs)
          _   -> case xs of
                   (x:xs') -> go (TblCell 1 x : acc) fs xs'
                   []      -> go (TblCell 1 mempty : acc) fs []

  -- Convert rows of entries to pandoc rows, computing row spans.
  toRows :: [[TblEntry]] -> [Row]
  toRows rs = zipWith mkRow [1..] withCols
    where
      withCols = map (snd . mapAccumL (\c e -> (c + entryWidth e, (c, e))) 0) rs
      entryWidth (TblCell n _) = n
      entryWidth (TblVSpan n)  = n
      isVSpanAt c = any (\(c', e) -> c' == c && isVSpan e)
      isVSpan TblVSpan{} = True
      isVSpan _          = False
      mkRow i row = Row nullAttr
        [ B.cell AlignDefault
            (RowSpan (1 + length (takeWhile (isVSpanAt c) (drop i withCols))))
            (ColSpan n) b
        | (c, TblCell n b) <- row ]

-- | An entry in a table row: either a cell with a column span,
-- or a continuation of the cell above (with a column span).
data TblEntry = TblCell Int Blocks
              | TblVSpan Int

parseNewParagraph :: PandocMonad m => ManParser m Blocks
parseNewParagraph = do
  mmacro "P" <|> mmacro "PP" <|> mmacro "LP" <|> memptyLine
  return mempty

--
-- Parser: [RoffToken] -> Pandoc
--

msatisfy :: Monad m
         => (RoffToken -> Bool) -> P.ParsecT [RoffToken] st m RoffToken
msatisfy predic = P.tokenPrim show nextPos testTok
  where
    testTok t     = if predic t then Just t else Nothing
    nextPos _pos _x (ControlLine _ _ pos':_) = pos'
    nextPos pos _x _xs  = P.updatePosString
                             (P.setSourceColumn
                               (P.setSourceLine pos $
                                 P.sourceLine pos + 1) 1) ""

mtoken :: PandocMonad m => ManParser m RoffToken
mtoken = msatisfy (const True)

mline :: PandocMonad m => ManParser m RoffToken
mline = msatisfy isTextLine where
  isTextLine (TextLine _) = True
  isTextLine _ = False

memptyLine :: PandocMonad m => ManParser m RoffToken
memptyLine = msatisfy isEmptyLine

isEmptyLine :: RoffToken -> Bool
isEmptyLine EmptyLine = True
isEmptyLine _ = False

mmacro :: PandocMonad m => T.Text -> ManParser m RoffToken
mmacro mk = mmacroMatching (== mk)

mmacroMatching :: PandocMonad m => (T.Text -> Bool) -> ManParser m RoffToken
mmacroMatching f = msatisfy isControlLine where
  isControlLine (ControlLine mk _ _) = f mk
  isControlLine _ = False

mmacroAny :: PandocMonad m => ManParser m RoffToken
mmacroAny = msatisfy isControlLine where
  isControlLine ControlLine{} = True
  isControlLine _ = False

--
-- RoffToken -> Block functions
--

parseTitle :: PandocMonad m => ManParser m Blocks
parseTitle = do
  (ControlLine _ args _) <- mmacro "TH"
  let adjustMeta =
       case args of
         (x:y:z:a:b:_) -> setMeta "title" (linePartsToInlines x) .
                          setMeta "section" (linePartsToInlines y) .
                          setMeta "date" (linePartsToInlines z) .
                          setMeta "footer" (linePartsToInlines a) .
                          setMeta "header" (linePartsToInlines b)
         [x,y,z,a] -> setMeta "title" (linePartsToInlines x) .
                      setMeta "section" (linePartsToInlines y) .
                      setMeta "date" (linePartsToInlines z) .
                      setMeta "footer" (linePartsToInlines a)
         [x,y,z]   -> setMeta "title" (linePartsToInlines x) .
                      setMeta "section" (linePartsToInlines y) .
                      setMeta "date" (linePartsToInlines z)
         [x,y]     -> setMeta "title" (linePartsToInlines x) .
                      setMeta "section" (linePartsToInlines y)
         [x]       -> setMeta "title" (linePartsToInlines x)
         []        -> id
  updateState $ \st -> st{ metadata = adjustMeta $ metadata st }
  return mempty

linePartsToInlines :: [LinePart] -> Inlines
linePartsToInlines = go False

  where
  go :: Bool -> [LinePart] -> Inlines
  go _ [] = mempty
  go mono (MacroArg _:xs) = go mono xs -- shouldn't happen
  go mono (AllMacroArgs _:xs) = go mono xs -- shouldn't happen
  go mono (RoffStr s : RoffStr t : xs) = go mono (RoffStr (s <> t):xs)
  go mono (RoffStr s : xs)
    | mono      = code s <> go mono xs
    | otherwise = text s <> go mono xs
  go mono (Font fs: xs)
    | litals > 0 && litals >= lbolds && litals >= lmonos
       = extractSpaces emph (go mono (Font fs{ fontItalic = False } :
                   map (adjustFontSpec (\s -> s{ fontItalic = False }))
                   itals)) <>
            go mono italsrest
    | lbolds > 0 && lbolds >= lmonos
       = extractSpaces strong (go mono (Font fs{ fontBold = False } :
              map (adjustFontSpec (\s -> s{ fontBold = False }))
              bolds)) <>
            go mono boldsrest
    | lmonos > 0
       = go True (Font fs{ fontMonospace = False } :
          map (adjustFontSpec (\s -> s { fontMonospace = False }))
          monos) <> go mono monosrest
    | otherwise = go mono xs
    where
      adjustFontSpec f (Font fspec) = Font (f fspec)
      adjustFontSpec _ x            = x
      withFont f (Font fspec) = f fspec
      withFont _ _            = False
      litals = length itals
      lbolds = length bolds
      lmonos = length monos
      (itals, italsrest) =
        if fontItalic fs
           then break (withFont (not . fontItalic)) xs
           else ([], xs)
      (bolds, boldsrest) =
        if fontBold fs
           then break (withFont (not . fontBold)) xs
           else ([], xs)
      (monos, monosrest) =
        if fontMonospace fs
           then break (withFont (not . fontMonospace)) xs
           else ([], xs)

parsePara :: PandocMonad m => ManParser m Blocks
parsePara = para . trimInlines <$> parseInlines

parseInlines :: PandocMonad m => ManParser m Inlines
parseInlines = mconcat . intersperse B.space <$> many1 parseInline

parseInline :: PandocMonad m => ManParser m Inlines
parseInline = try $ do
  tok <- mtoken
  case tok of
    TextLine lparts -> return $ linePartsToInlines lparts
    ControlLine mname args pos -> handleInlineMacro mname args pos
    _ -> mzero

handleInlineMacro :: PandocMonad m
                  => T.Text -> [Arg] -> SourcePos -> ManParser m Inlines
handleInlineMacro mname args _pos =
  case mname of
    "UR" -> parseLink args
    "MT" -> parseEmailLink args
    "B"  -> parseBold args
    "I"  -> parseItalic args
    "SB" -> parseBold args -- small bold
    "SM" -> parseWithFont id args -- small
    "MR" -> parseManRef args
    "br" -> return linebreak
    "BI" -> parseAlternatingFonts [strong, emph] args
    "IB" -> parseAlternatingFonts [emph, strong] args
    "IR" -> parseAlternatingFonts [emph, id] args
    "RI" -> parseAlternatingFonts [id, emph] args
    "BR" -> parseAlternatingFonts [strong, id] args
    "RB" -> parseAlternatingFonts [id, strong] args
    "SY" -> return $ extractSpaces strong $ mconcat $ intersperse B.space
                   $ map linePartsToInlines args
    "YS" -> return mempty
    "OP" -> case args of
              -- option name in bold, arguments in italics:
              (x:ys) -> return $ str "[" <>
                         extractSpaces strong (linePartsToInlines x) <>
                         mconcat (map ((B.space <>) . extractSpaces emph .
                                        linePartsToInlines) ys)
                         <> str "]"
              []     -> return mempty
    _ -> mzero

-- | Apply a font to the arguments, or to the next text line if
-- there are no arguments.
parseWithFont :: PandocMonad m
              => (Inlines -> Inlines) -> [Arg] -> ManParser m Inlines
parseWithFont f [] = do
  TextLine lparts <- mline
  return $ extractSpaces f $ linePartsToInlines lparts
parseWithFont f args = return $
  extractSpaces f $
  mconcat $ intersperse B.space $ map linePartsToInlines args

parseBold :: PandocMonad m => [Arg] -> ManParser m Inlines
parseBold = parseWithFont strong

parseItalic :: PandocMonad m => [Arg] -> ManParser m Inlines
parseItalic = parseWithFont emph

-- | Parse a man page reference: @.MR topic section [trailing-text]@.
parseManRef :: PandocMonad m => [Arg] -> ManParser m Inlines
parseManRef [] = return mempty
parseManRef (topic:rest) = return $
  emph (linePartsToInlines topic) <>
  case rest of
    []           -> mempty
    (sec:trail) -> str ("(" <> linePartsToText sec <> ")") <>
                   mconcat (map linePartsToInlines (take 1 trail))

parseAlternatingFonts :: [Inlines -> Inlines]
                      -> [Arg]
                      -> ManParser m Inlines
parseAlternatingFonts constructors args = return $ mconcat $
  zipWith (\f arg -> f (linePartsToInlines arg)) (cycle constructors) args

lineInl :: PandocMonad m => ManParser m Inlines
lineInl = do
  (TextLine fragments) <- mline
  return $ linePartsToInlines fragments

bareIP :: PandocMonad m => ManParser m RoffToken
bareIP = msatisfy isBareIP where
  isBareIP (ControlLine "IP" [] _) = True
  isBareIP _                  = False

endmacro :: PandocMonad m => T.Text -> ManParser m ()
endmacro name = void (mmacro name)
             <|> lookAhead (void newBlockMacro)
             <|> lookAhead eof
  where
    newBlockMacro = msatisfy isNewBlockMacro
    isNewBlockMacro (ControlLine "SH" _ _) = True
    isNewBlockMacro (ControlLine "SS" _ _) = True
    isNewBlockMacro _ = False

parseCodeBlock :: PandocMonad m => ManParser m Blocks
parseCodeBlock = try $ do
  optional bareIP
  optional (mmacro "in") -- some people indent their code
  toks <- (mmacro "nf" *> manyTill codeline (endmacro "fi"))
      <|> (mmacro "EX" *> manyTill codeline (endmacro "EE"))
  optional (mmacro "in")
  return $ codeBlock (T.intercalate "\n" $ catMaybes toks)

  where

  codeline = do
    tok <- mtoken
    case tok of
      ControlLine "PP" _ _ -> return $ Just "" -- .PP sometimes used for blank line
      ControlLine "br" _ _ -> return Nothing -- no-op in no-fill mode
      ControlLine mname args pos ->
        (Just . query getText <$> handleInlineMacro mname args pos) <|>
          do report $ SkippedContent ("." <> mname) pos
             return Nothing
      Tbl _ _ pos     -> do
        report $ SkippedContent "TABLE" pos
        return $ Just "TABLE"
      EmptyLine -> return $ Just ""
      TextLine ss
        | not (null ss)
        , all isFontToken ss -> return Nothing
        | otherwise -> return $ Just $ linePartsToText ss

  isFontToken Font{}     = True
  isFontToken _            = False

  getText :: Inline -> T.Text
  getText (Str s)    = s
  getText Space      = " "
  getText (Code _ s) = s
  getText SoftBreak  = "\n"
  getText LineBreak  = "\n"
  getText _          = ""

parseHeader :: PandocMonad m => ManParser m Blocks
parseHeader = do
  ControlLine name args _ <- mmacro "SH" <|> mmacro "SS"
  contents <- if null args
                 then option mempty lineInl
                 else return $ mconcat $ intersperse B.space
                             $ map linePartsToInlines args
  let lvl = if name == "SH" then 1 else 2
  attr <- registerHeader nullAttr contents

  return $ B.headerWith attr lvl contents

parseBlockQuote :: PandocMonad m => ManParser m Blocks
parseBlockQuote = blockQuote <$>
   (  (mmacro "RS" *> (mconcat <$> manyTill parseBlock (endmacro "RE")))
  <|> parseIndentedParagraphs
   )
 where
  parseIndentedParagraphs = try $ do
    bareIP
    first <- parsePara <|> parseCodeBlock
    rest <- many $ try (memptyLine *> (parsePara <|> parseCodeBlock))
    pure (first <> mconcat rest)

data ListType = Ordered ListAttributes
              | Bullet
              | Definition T.Text

listTypeMatches :: Maybe ListType -> ListType -> Bool
listTypeMatches Nothing _            = True
listTypeMatches (Just Bullet) Bullet = True
listTypeMatches (Just (Ordered (_,x,y))) (Ordered (_,x',y'))
                                     = x == x' && y == y'
listTypeMatches (Just (Definition _)) (Definition _) = True
listTypeMatches (Just _) _           = False

listItem :: PandocMonad m => Maybe ListType -> ManParser m (ListType, Blocks)
listItem mbListType = try $ do
  (ControlLine _ args _) <- mmacro "IP"
  case args of
    (arg1 : _)  -> do
      let cs = linePartsToText arg1
      let cs' = if not (T.any (== '.') cs || T.any (== ')') cs) then cs <> "." else cs
      let isBullet = cs == "\183" || cs == "-" || cs == "*" || cs == "+"
      let lt = case P.runParser (anyOrderedListMarker <* P.eof)
                     defaultParserState "list marker" cs' of
                  Right (start, listtype, listdelim)
                    | cs == cs' -> Ordered (start, listtype, listdelim)
                    -- without a delimiter, only treat numbers as
                    -- list markers; a single letter is more likely
                    -- to be a term:
                    | listtype == Decimal
                                -> Ordered (start, listtype, DefaultDelim)
                  _ | isBullet  -> Bullet
                    | otherwise -> Definition cs
      guard $ listTypeMatches mbListType lt
      skipMany memptyLine
      inls <- option mempty parseInlines
      skipMany memptyLine
      continuations <- mconcat <$> many continuation
      return (lt, para inls <> continuations)
    []          -> mzero

parseList :: PandocMonad m => ManParser m Blocks
parseList = try $ do
  x@(lt, _) <- listItem Nothing
  xs <- many (listItem (Just lt))
  let toDefItem (Definition t, bs) = (B.text t, [bs])
      toDefItem _ = mempty
  return $ case lt of
             Bullet        -> bulletList $ map snd (x:xs)
             Ordered lattr -> orderedListWith lattr $ map snd (x:xs)
             Definition _  -> definitionList $ map toDefItem (x:xs)

continuation :: PandocMonad m => ManParser m Blocks
continuation =
      (mmacro "RS" *> (mconcat <$> manyTill parseBlock (endmacro "RE")))
  <|> (bareIP *> parsePara)
  <|> (notFollowedBy (mmacroMatching
                      (`elem` ["TP","IP","LP","P","PP","HP",
                               "RE","RS","SH","SS","SV","YS","TH",
                               "TQ","AT","DT","OP","PD","UC"]))
                                *> parseBlock)

definitionListItem :: PandocMonad m
                   => ManParser m (Inlines, [Blocks])
definitionListItem = try $ do
  mmacro "TP"  -- args specify indent level, can ignore
  skipMany memptyLine
  term <- parseInline
  skipMany memptyLine
  moreterms <- many $ try $ do
                 mmacro "TQ"
                 parseInline
  skipMany memptyLine
  firstBlock <- parseBlock
  otherBlocks <- mconcat <$> many continuation
  return ( mconcat (intersperse B.linebreak (term:moreterms))
         , [firstBlock <> otherBlocks])

parseDefinitionList :: PandocMonad m => ManParser m Blocks
parseDefinitionList = definitionList <$> many1 definitionListItem

parseLink :: PandocMonad m => [Arg] -> ManParser m Inlines
parseLink args = do
  contents <- mconcat <$> many lineInl
  ControlLine _ endargs _ <- mmacro "UE"
  let url = case args of
              [] -> ""
              (x:_) -> linePartsToText x
  -- if there is no link text, the URL is displayed:
  let contents' = if null contents then str url else contents
  return $ link url "" contents' <>
    case endargs of
      []    -> mempty
      (x:_) -> linePartsToInlines x

parseEmailLink :: PandocMonad m => [Arg] -> ManParser m Inlines
parseEmailLink args = do
  contents <- mconcat <$> many lineInl
  ControlLine _ endargs _ <- mmacro "ME"
  let address = case args of
                  [] -> ""
                  (x:_) -> linePartsToText x
  -- if there is no link text, the address is displayed:
  let contents' = if null contents then str address else contents
  let url = if T.null address then "" else "mailto:" <> address
  return $ link url "" contents' <>
    case endargs of
      []    -> mempty
      (x:_) -> linePartsToInlines x

skipUnknownMacro :: PandocMonad m => ManParser m Blocks
skipUnknownMacro = do
  tok <- mmacroAny
  case tok of
    ControlLine mkind _ pos -> do
      report $ SkippedContent ("." <> mkind) pos
      return mempty
    _                 -> Prelude.fail "the impossible happened"
