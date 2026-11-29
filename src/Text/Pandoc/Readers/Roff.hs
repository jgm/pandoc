{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TypeFamilies #-}
{- |
   Module      : Text.Pandoc.Readers.Roff
   Copyright   : Copyright (C) 2018-2020 Yan Pashkovsky and John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : Yan Pashkovsky <yanp.bugz@gmail.com>
   Stability   : WIP
   Portability : portable

Tokenizer for roff formats (man, ms).
-}
module Text.Pandoc.Readers.Roff
  ( FontSpec(..)
  , defaultFontSpec
  , LinePart(..)
  , Arg
  , TableOption
  , CellFormat(..)
  , TableRow
  , RoffToken(..)
  , RoffTokens(..)
  , linePartsToText
  , lexRoff
  , lexRoffInputs
  )
where

import Safe (lastDef)
import Control.Monad (void, guard, when)
import Control.Monad.Except (throwError)
import Control.Monad.Trans (lift)
import Text.Pandoc.Class.PandocMonad
       (getResourcePath, readFileFromDirs, PandocMonad(..), report)
import Data.Char (isLetter, isLower, toLower, toUpper)
import Data.Default (Default)
import qualified Data.Map as M
import Data.List (intercalate)
import qualified Data.Text as T
import Text.Pandoc.Logging (LogMessage(..))
import Text.Pandoc.Options
import Text.Pandoc.Parsing
import Text.Pandoc.Shared (safeRead)
import Text.Pandoc.Readers.Roff.Escape
import qualified Data.Sequence as Seq
import qualified Data.Foldable as Foldable

-- import Debug.Trace (traceShowId)

--
-- Data Types
--
data FontSpec = FontSpec{ fontBold      :: Bool
                        , fontItalic    :: Bool
                        , fontMonospace :: Bool
                        } deriving (Show, Eq, Ord)

defaultFontSpec :: FontSpec
defaultFontSpec = FontSpec False False False

data LinePart = RoffStr T.Text
              | Font FontSpec
              | MacroArg Int
              | AllMacroArgs Bool -- ^ @\\$*@ (False) or @\\$\@@ (True)
              deriving Show

instance RoffLikeLexer RoffTokens where
  -- The token stream is a list of 'LinePart's
  type Token RoffTokens = [LinePart]
  type State RoffTokens = RoffState
  emit t = [RoffStr t]
  expandString = try $ do
    pos <- getPosition
    char '\\'
    char '*'
    cs <- escapeArg <|> countChar 1 anyChar
    s <- linePartsToText <$> resolveText cs pos
    addToInput s
  escString = try $ do
    pos <- getPosition
    (do cs <- escapeArg <|> countChar 1 anyChar
        resolveText cs pos)
      <|> mempty <$ char 'S'
  backslash = do
    char '\\'
    mode <- roffMode <$> getState
    case mode of
      -- experimentally, it seems you don't always need to double
      -- the backslash in macro defs.  It's essential with \\$1,
      -- but not with \\f[I].  So we make the second one optional.
      CopyMode   -> optional $ char '\\'
      NormalMode -> return ()
  checkDefined name = do
    macros <- customMacros <$> getState
    case M.lookup name macros of
      Just _  -> return [RoffStr "1"]
      Nothing -> return [RoffStr "0"]
  -- \E is ignored in copy mode
  escE = do
      mode <- roffMode <$> getState
      case mode of
        CopyMode   -> return mempty
        NormalMode -> return [RoffStr "\\"]
  escFont = do
    font <- escapeArg <|> countChar 1 alphaNum
    font' <- if T.null font || font == "P"
                then prevFont <$> getState
                else return $ foldr processFontLetter defaultFontSpec $
                       T.unpack $ fromNumericFont font
    updateState $ \st -> st{ prevFont = currentFont st
                           , currentFont = font' }
    return [Font font']
    where
      processFontLetter c fs
                | isLower c    = processFontLetter (toUpper c) fs
      processFontLetter 'B' fs = fs{ fontBold = True }
      processFontLetter 'I' fs = fs{ fontItalic = True }
      processFontLetter 'C' fs = fs{ fontMonospace = True }
      processFontLetter _   fs = fs -- do nothing
      -- the traditional font positions:
      fromNumericFont "1" = "R"
      fromNumericFont "2" = "I"
      fromNumericFont "3" = "B"
      fromNumericFont "4" = "BI"
      fromNumericFont f   = f

type Arg = [LinePart]

type TableOption = (T.Text, T.Text)

data CellFormat =
  CellFormat
  { columnType     :: Char
  , pipePrefix     :: Bool
  , pipeSuffix     :: Bool
  , columnSuffixes :: [T.Text]
  } deriving (Show, Eq, Ord)

type TableRow = ([CellFormat], [RoffTokens])

data RoffToken = TextLine [LinePart]
               | EmptyLine
               | ControlLine T.Text [Arg] SourcePos
               | Tbl [TableOption] [TableRow] SourcePos
               deriving Show

newtype RoffTokens = RoffTokens { unRoffTokens :: Seq.Seq RoffToken }
        deriving (Show, Semigroup, Monoid)

singleTok :: RoffToken -> RoffTokens
singleTok t = RoffTokens (Seq.singleton t)

data RoffMode = NormalMode
              | CopyMode
              deriving Show

data RoffState = RoffState { customMacros     :: M.Map T.Text RoffTokens
                           , prevFont         :: FontSpec
                           , currentFont      :: FontSpec
                           , tableTabChar     :: Char
                           , roffMode         :: RoffMode
                           , lastIeCondition  :: Maybe Bool -- ^ for .el
                           , afterConditional :: Bool
                           , includeStack     :: [T.Text]
                           } deriving Show

instance Default RoffState where
  def = RoffState { customMacros = M.fromList
                       $ map (\(n, s) ->
                                (n, singleTok
                                  (TextLine [RoffStr s])))
                       [ ("Tm", "\x2122")
                       , ("lq", "\x201C")
                       , ("rq", "\x201D")
                       , ("R",  "\x00AE") ]
                  , prevFont = defaultFontSpec
                  , currentFont = defaultFontSpec
                  , tableTabChar = '\t'
                  , roffMode = NormalMode
                  , lastIeCondition = Nothing
                  , afterConditional = False
                  , includeStack = []
                  }

type RoffLexer m = ParsecT Sources RoffState m

--
-- Lexer: T.Text -> RoffToken
--

eofline :: (Stream s m Char, UpdateSourcePos s Char) => ParsecT s u m ()
eofline = void newline <|> eof <|> () <$ lookAhead (string "\\}")

spacetab :: (Stream s m Char, UpdateSourcePos s Char) => ParsecT s u m Char
spacetab = char ' ' <|> char '\t'

-- separate function from lexMacro since real man files sometimes do not
-- follow the rules
lexComment :: PandocMonad m => RoffLexer m RoffTokens
lexComment = do
  try $ string ".\\\""
  skipMany $ noneOf "\n"
  eofline
  return mempty

lexMacro :: PandocMonad m => RoffLexer m RoffTokens
lexMacro = do
  pos <- getPosition
  st <- getState
  guard $ sourceColumn pos == 1 || afterConditional st
  char '.' <|> char '\''
  skipMany spacetab
  -- macro names may contain any characters except spaces;
  -- we also stop at escapes:
  macroName <- takeWhileP (\c -> c /= ' ' && c /= '\t' && c /= '\n' &&
                                 c /= '\r' && c /= '\\')
  case macroName of
    "nop" -> return mempty
    "."   -> mempty <$ lexArgs -- stray end of macro definition
    "ie"  -> lexConditional "ie"
    "if"  -> lexConditional "if"
    "el"  -> lexConditional "el"
    "while" -> lexConditional "while"
               -- this doesn't get the semantics right but
               -- avoids parse errors
    "ds"  -> lexStringDef macroName pos
    "ds1" -> lexStringDef macroName pos

    _ -> do
       args <- lexArgs
       case macroName of
         ""     -> return mempty
         "TS"   -> lexTable pos
         "de"   -> lexMacroDef macroName args pos
         "de1"  -> lexMacroDef macroName args pos
         "sp"   -> return $ singleTok EmptyLine
         "so"   -> lexIncludeFile args pos
         _      -> resolveMacro macroName args pos

lexTable :: PandocMonad m => SourcePos -> RoffLexer m RoffTokens
lexTable pos = do
  skipMany lexComment
  spaces
  opts <- try tableOptions <|> [] <$ optional (char ';')
  case lookup "tab" opts of
    Just (T.uncons -> Just (c, _)) -> updateState $ \st -> st{ tableTabChar = c }
    _                              -> updateState $ \st -> st{ tableTabChar = '\t' }
  spaces
  skipMany lexComment
  spaces
  rows <- lexTableRows
  morerows <- many $ do
    try (string ".T&")
    skipMany spacetab
    newline
    lexTableRows
  optional (string ".TE" *> skipMany spacetab *> eofline)
  -- optional because groff allows a table to end with eof
  return $ singleTok $ Tbl opts (rows <> concat morerows) pos

lexTableRows :: PandocMonad m => RoffLexer m [TableRow]
lexTableRows = do
  aligns <- tableFormatSpec
  spaces
  skipMany $ lexComment
          <|> try (mempty <$ (string ".sp" >> skipMany spaceChar >> newline))
  spaces
  rows <- many (notFollowedBy (try (string ".TE") <|> try (string ".T&")) >>
                  tableRow)
  return $ zip aligns rows

tableCell :: PandocMonad m => RoffLexer m RoffTokens
tableCell = do
  pos <- getPosition
  -- lex the cell using the current state, so that strings and
  -- macros defined earlier are available:
  st <- getState
  (enclosedCell <|> simpleCell) >>= lift . lexRoffWith st pos
  where
  enclosedCell = do
    try (string "T{")
    firstLine <- takeWhileP (/= '\n')
    -- the closing T} must be at the beginning of a line:
    otherLines <- manyTill (newline *> takeWhileP (/= '\n'))
                           (try (newline *> string "T}"))
    return $ T.intercalate "\n" (firstLine : otherLines)
  simpleCell = do
    tabChar <- tableTabChar <$> getState
    T.concat <$> many
      (takeWhile1P (\c -> c /= '\\' && c /= tabChar && c /= '\n')
       <|> (T.cons '\\' . T.singleton) <$> (char '\\' *> anyChar))

tableRow :: PandocMonad m => RoffLexer m [RoffTokens]
tableRow = do
  tabChar <- tableTabChar <$> getState
  void $ lookAhead anyChar
  cells <- ([] <$ lexEmptyLine)
          <|> do c <- tableCell
                 cs <- many $ try (char tabChar >> tableCell)
                 skipMany spacetab
                 eofline
                 pure (c:cs)
  skipMany lexComment
  return cells

tableOptions :: PandocMonad m => RoffLexer m [TableOption]
tableOptions = many1 tableOption <* spaces <* char ';'

tableOption :: PandocMonad m => RoffLexer m TableOption
tableOption = do
  k <- takeWhile1P isLetter
  v <- option "" $ try $ do
         skipMany spacetab
         char '('
         manyTillChar anyChar (char ')')
  skipMany spacetab
  optional (char ',' >> skipMany spacetab)
  return (k,v)

tableFormatSpec :: PandocMonad m => RoffLexer m [[CellFormat]]
tableFormatSpec = do
  first <- tableFormatSpecLine
  rest <- many $ try $ (newline <|> char ',') *> tableFormatSpecLine
  let speclines = first:rest
  spaces
  char '.'
  return $ speclines <> repeat (lastDef [] speclines) -- last line is default

tableFormatSpecLine :: PandocMonad m => RoffLexer m [CellFormat]
tableFormatSpecLine =
  many1 $ skipMany spacetab *> tableColFormat <* skipMany spacetab

tableColFormat :: PandocMonad m => RoffLexer m CellFormat
tableColFormat = do
    pipePrefix' <- option False
                   $ True <$ try (string "|" <* notFollowedBy spacetab)
    c <- oneOf ['a','A','c','C','l','L','n','N','r','R','s','S','^','_','-',
                '=','|']
    suffixes <- many $ try (skipMany spacetab *> countChar 1 digit) <|>
      (do x <- oneOf ['b','B','d','D','e','E','f','F','i','I','m','M',
                  'p','P','t','T','u','U','v','V','w','W','x','X', 'z','Z']
          num <- case toLower x of
                   'w' -> many1 digit <|>
                           (do char '('
                               xs <- manyTill anyChar (char ')')
                               return ("(" <> xs <> ")")) <|>
                           return ""
                   'f' -> count 1 alphaNum <* skipMany spacetab
                   'm' -> count 1 alphaNum <* skipMany spacetab
                   _   -> return ""
          return $ T.pack $ x : num)
    pipeSuffix' <- option False $ True <$ string "|"
    return $ CellFormat
             { columnType     = c
             , pipePrefix     = pipePrefix'
             , pipeSuffix     = pipeSuffix'
             , columnSuffixes = suffixes }

-- We don't fully handle the conditional.  But we do
-- include everything under '.ie n', which occurs commonly
-- in man pages.
--
-- An '.el' takes the opposite of the condition of the most
-- recent '.ie' (not '.if' or '.while').  The '.ie' records its
-- condition only after its body has been lexed, so that an
-- '.ie'/'.el' pair inside the body is handled first.
lexConditional :: PandocMonad m => T.Text -> RoffLexer m RoffTokens
lexConditional mname = do
  pos <- getPosition
  skipMany spacetab
  mbtest <- if mname == "el"
               then fmap not . lastIeCondition <$> getState
               else expression
  skipMany spacetab
  st <- getState -- save state, so we can reset it
  ifPart <- do
      optional $ try $ char '\\' >> newline
      lexGroup
       <|> do updateState $ \s -> s{ afterConditional = True }
              t <- manToken
              updateState $ \s -> s{ afterConditional = False }
              return t
  result <- case mbtest of
    Nothing    -> do
      setState st  -- reset state, so we don't record macros in skipped section
      report $ SkippedContent (T.cons '.' mname) pos
      return mempty
    Just True  -> return ifPart
    Just False -> do
      setState st
      return mempty
  when (mname == "ie") $
    updateState $ \s -> s{ lastIeCondition = mbtest }
  return result

expression :: PandocMonad m => RoffLexer m (Maybe Bool)
expression = do
  negated <- option False (True <$ char '!')
  v <- definedTest <|> simpleTest
  return $ if negated then not <$> v else v
 where
  notSpace c = c /= ' ' && c /= '\t' && c /= '\n' && c /= '\r'
  definedTest = try $ do
    char 'd'
    skipMany spacetab
    name <- takeWhile1P notSpace
    Just . M.member name . customMacros <$> getState
  simpleTest = do
    raw <- charsInBalanced '(' ')' (T.singleton <$> (satisfy (/= '\n')))
        <|> takeWhile1P notSpace
    -- in copy mode, backslashes may be doubled:
    return $
      case T.replace "\\\\" "\\" raw of
        "1"  -> Just True
        "0"  -> Just False
        "n"  -> Just True  -- nroff mode
        "t"  -> Just False -- troff mode
        "\\n(.g" -> Just True -- groff
        "\\n[.g]" -> Just True -- groff
        _    -> Nothing

lexGroup :: PandocMonad m => RoffLexer m RoffTokens
lexGroup = do
  groupstart
  mconcat <$> manyTill manToken groupend
  where
    groupstart = try $ string "\\{" <* optional (try (string "\\\n"))
    groupend   = try $ string "\\}"

lexIncludeFile :: PandocMonad m
               => [Arg] -> SourcePos -> RoffLexer m RoffTokens
lexIncludeFile args pos =
  case args of
    (f:_) -> do
      let fp = linePartsToText f
      stack <- includeStack <$> getState
      if fp `elem` stack
         then do
           report $ CircularReference fp pos
           return mempty
         else do
           dirs <- getResourcePath
           result <- readFileFromDirs dirs $ T.unpack fp
           case result of
             Nothing  -> do
               report $ CouldNotLoadIncludeFile fp pos
               return mempty
             Just s   -> do
               st <- getState
               (ts, st') <- lift $
                 lexRoffWithState st{ includeStack = fp : stack }
                   (initialPos (T.unpack fp)) s
               setState st'{ includeStack = stack }
               return ts
    []    -> return mempty

resolveMacro :: PandocMonad m
             => T.Text -> [Arg] -> SourcePos -> RoffLexer m RoffTokens
resolveMacro macroName args pos = do
  macros <- customMacros <$> getState
  case M.lookup macroName macros of
    Nothing -> return $ singleTok $ ControlLine macroName args pos
    Just ts -> do
      let quoted arg = RoffStr "\"" : arg <> [RoffStr "\""]
          fillLP (MacroArg 0) zs = RoffStr macroName : zs
          fillLP (MacroArg i) zs =
            case drop (i - 1) args of
              []     -> zs
              (ys:_) -> ys <> zs
          fillLP (AllMacroArgs q) zs =
            intercalate [RoffStr " "] (map (if q then quoted else id) args)
              <> zs
          fillLP z zs = z : zs
      -- in a control line, an argument consisting of just \$* or \$@
      -- expands to all of the arguments:
      let fillArg [AllMacroArgs _] = args
          fillArg arg = [foldr fillLP [] arg]
      let fillMacroArg (TextLine lineparts) =
            TextLine (foldr fillLP [] lineparts)
          fillMacroArg (ControlLine n margs p) =
            ControlLine n (concatMap fillArg margs) p
          fillMacroArg x = x
      return $ RoffTokens . fmap fillMacroArg . unRoffTokens $ ts

lexStringDef :: PandocMonad m
             => T.Text -> SourcePos -> RoffLexer m RoffTokens
lexStringDef mname pos = do -- string definition
   skipMany spacetab
   stringName <- linePartsToText . mconcat <$>
                   many (escape <|> regularText <|> quoteChar)
   if T.null stringName
      then do
        _ <- lexArgs
        report $ SkippedContent ("." <> mname) pos
      else do
        skipMany spacetab
        -- the value is the rest of the line, minus an optional
        -- leading quote:
        optional (char '"')
        lparts <- coalesce . mconcat <$> many linePart
        eofline
        let ts = singleTok $ TextLine lparts
        updateState $ \st ->
          st{ customMacros = M.insert stringName ts (customMacros st) }
   return mempty

lexMacroDef :: PandocMonad m
            => T.Text -> [Arg] -> SourcePos -> RoffLexer m RoffTokens
lexMacroDef mname args pos = do -- macro definition
   case args of
     []     -> report $ SkippedContent ("." <> mname) pos
     (x:ys) -> do
       let macroName = linePartsToText x
       let stopMacro = case ys of
                         (y:_) -> linePartsToText y -- optional second arg
                         []    -> "."
       let stop = try $ do
             char '.' <|> char '\''
             skipMany spacetab
             textStr stopMacro
             _ <- lexArgs
             return ()
       updateState $ \st -> st{ roffMode = CopyMode }
       -- an unterminated definition extends to the end of input:
       ts <- mconcat <$> manyTill manToken (stop <|> eof)
       updateState $ \st ->
         st{ customMacros = M.insert macroName ts (customMacros st)
           , roffMode = NormalMode }
   return mempty

lexArgs :: PandocMonad m => RoffLexer m [Arg]
lexArgs = do
  args <- map coalesce <$> many (try oneArg)
  skipMany spacetab
  eofline
  return args

  where

  oneArg :: PandocMonad m => RoffLexer m [LinePart]
  oneArg = do
    skipMany $ try $ string "\\\n"  -- continuation line
    try quotedArg <|> plainArg
    -- try, because there are some erroneous files, e.g. linux/bpf.2

  plainArg :: PandocMonad m => RoffLexer m [LinePart]
  plainArg = do
    skipMany spacetab
    mconcat <$> many1 (macroArg <|> escape <|> regularText <|> unescapedQuote)
    where
      unescapedQuote = char '"' >> return [RoffStr "\""]

  quotedArg :: PandocMonad m => RoffLexer m [LinePart]
  quotedArg = do
    skipMany spacetab
    char '"'
    xs <- mconcat <$>
           many (macroArg <|> escape <|> regularText
                 <|> spaceTabChar <|> escapedQuote)
    char '"'
    return xs
    where
      escapedQuote = try $ do
        char '"'
        char '"'
        return [RoffStr "\""]

-- strings and macros share namespace
resolveText :: PandocMonad m
              => T.Text -> SourcePos -> RoffLexer m [LinePart]
resolveText stringname pos = do
  RoffTokens ts <- resolveMacro stringname [] pos
  case Foldable.toList ts of
    [TextLine xs] -> return xs
    _          -> do
      report $ SkippedContent ("unknown string " <> stringname) pos
      return mempty

lexLine :: PandocMonad m => RoffLexer m RoffTokens
lexLine = do
  mode <- roffMode <$> getState
  case mode of
    CopyMode   -> optional $ try $ string "\\&"
    NormalMode -> return ()
  lnparts <- coalesce . mconcat <$> many1 linePart
  eofline
  go lnparts
  where  -- return empty line if we only have empty strings;
         -- this can happen if the line just contains \f[C], for example.
    go [] = return mempty
    go (RoffStr "" : xs) = go xs
    go xs = return $ singleTok $ TextLine xs

-- | Merge adjacent 'RoffStr's.
coalesce :: [LinePart] -> [LinePart]
coalesce (RoffStr s : xs@(RoffStr _ : _)) =
  RoffStr (T.concat (s : [t | RoffStr t <- strs])) : coalesce rest
  where
    (strs, rest) = span isRoffStr xs
    isRoffStr RoffStr{} = True
    isRoffStr _         = False
coalesce (x:xs) = x : coalesce xs
coalesce [] = []

linePart :: PandocMonad m => RoffLexer m [LinePart]
linePart = macroArg <|> escape <|>
           regularText <|> quoteChar <|> spaceTabChar

macroArg :: PandocMonad m => RoffLexer m [LinePart]
macroArg = try $ do
  pos <- getPosition
  backslash
  char '$'
  ([AllMacroArgs False] <$ char '*') <|> ([AllMacroArgs True] <$ char '@') <|> do
    x <- escapeArg <|> countChar 1 digit
    case safeRead x of
      Just i  -> return [MacroArg i]
      Nothing -> do
        report $ SkippedContent ("illegal macro argument " <> x) pos
        return []

regularText :: PandocMonad m => RoffLexer m [LinePart]
regularText = do
  s <- takeWhile1P (\c -> not (c == '\n' || c == '\r' || c == '\t' ||
                               c == ' ' || c == '\\' || c == '"'))
  return [RoffStr s]

quoteChar :: PandocMonad m => RoffLexer m [LinePart]
quoteChar = do
  char '"'
  return [RoffStr "\""]

spaceTabChar :: PandocMonad m => RoffLexer m [LinePart]
spaceTabChar = do
  c <- spacetab
  return [RoffStr $ T.singleton c]

lexEmptyLine :: PandocMonad m => RoffLexer m RoffTokens
lexEmptyLine = newline >> return (singleTok EmptyLine)

manToken :: PandocMonad m => RoffLexer m RoffTokens
manToken = lexComment <|> lexMacro <|> lexLine <|> lexEmptyLine

linePartsToText :: [LinePart] -> T.Text
linePartsToText = mconcat . map go
  where
  go (RoffStr s) = s
  go _ = mempty

-- | Tokenize a string as a sequence of roff tokens.
lexRoff :: PandocMonad m => SourcePos -> T.Text -> m RoffTokens
lexRoff = lexRoffWith def

-- | Tokenize several inputs in sequence, so that strings and macros
-- defined in one are available in those that follow.
lexRoffInputs :: PandocMonad m => [(SourcePos, T.Text)] -> m RoffTokens
lexRoffInputs = go def
  where
    go _ [] = return mempty
    go st ((pos, txt):rest) = do
      (ts, st') <- lexRoffWithState st pos txt
      (ts <>) <$> go st' rest

-- | Tokenize a string as a sequence of roff tokens, starting with
-- the given state.
lexRoffWith :: PandocMonad m
            => RoffState -> SourcePos -> T.Text -> m RoffTokens
lexRoffWith st pos txt = fst <$> lexRoffWithState st pos txt

-- | Like 'lexRoffWith', but also return the final state.
lexRoffWithState :: PandocMonad m
                 => RoffState -> SourcePos -> T.Text
                 -> m (RoffTokens, RoffState)
lexRoffWithState st pos txt = do
  eithertokens <- readWithM (do setPosition pos
                                ts <- mconcat <$> many manToken
                                st' <- getState
                                return (ts, st')) st txt
  case eithertokens of
    Left e       -> throwError e
    Right result -> return result
