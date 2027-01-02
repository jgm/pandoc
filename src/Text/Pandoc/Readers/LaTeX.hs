{-# OPTIONS_GHC -fspecialise-aggressively #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE PatternGuards         #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE ViewPatterns          #-}
{- |
   Module      : Text.Pandoc.Readers.LaTeX
   Copyright   : Copyright (C) 2006-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Conversion of LaTeX to 'Pandoc' document.

-}
module Text.Pandoc.Readers.LaTeX ( readLaTeX,
                                   applyMacros,
                                   rawLaTeXInline,
                                   rawLaTeXBlock,
                                   inlineCommand
                                 ) where

import Control.Applicative (many, optional, (<|>))
import Control.Monad
import Control.Monad.Except (throwError)
import Data.Containers.ListUtils (nubOrd)
import Data.Char (isDigit, isLetter, isAlphaNum, toUpper, chr)
import Data.Default
import Data.List (intercalate)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Either (partitionEithers)
import Skylighting (defaultSyntaxMap)
import System.FilePath (addExtension, normalise, replaceExtension,
                         takeExtension)
import Text.Collate.Lang (renderLang)
import Text.Pandoc.Builder as B
import Text.Pandoc.Class (PandocIO, PandocPure, PandocMonad (..), getResourcePath,
                          readFileFromDirs, report,
                          setResourcePath, getZonedTime)
import Data.Time (ZonedTime(..), LocalTime(..), showGregorian)
import Text.Pandoc.Error (PandocError (PandocParseError))
import Text.Pandoc.Highlighting (languagesByExtension)
import Text.Pandoc.ImageSize (numUnit, showFl)
import Text.Pandoc.Logging
import Text.Pandoc.Options
import Text.Pandoc.Parsing hiding (blankline, many, mathDisplay, mathInline,
                            optional, space, spaces, withRaw, (<|>))
import Text.Pandoc.TeX (Tok (..), TokType (..))
import Text.Pandoc.Readers.LaTeX.Parsing
import Text.Pandoc.Readers.LaTeX.Citation (citationCommands, cites)
import Text.Pandoc.Readers.LaTeX.Math (withMathMode, dollarsMath,
                                       inlineEnvironments, inlineEnvironment,
                                       mathDisplay, mathInline,
                                       newtheorem, theoremstyle, proof,
                                       theoremEnvironment)
import Text.Pandoc.Readers.LaTeX.Table (tableEnvironments)
import Text.Pandoc.Readers.LaTeX.Macro (macroDef)
import Text.Pandoc.Readers.LaTeX.Lang (inlineLanguageCommands,
                                       enquoteCommands,
                                       babelLangToBCP47,
                                       setDefaultLanguage)
import Text.Pandoc.Readers.LaTeX.SIunitx (siunitxCommands)
import Text.Pandoc.Readers.LaTeX.Inline (acronymCommands, refCommands,
                                         nameCommands, charCommands,
                                         accentCommands,
                                         miscCommands,
                                         biblatexInlineCommands,
                                         verbCommands, rawInlineOr,
                                         listingsLanguage)
import Text.Pandoc.Shared
import Text.Pandoc.Walk
import Data.List.NonEmpty (nonEmpty, NonEmpty((:|)))

-- for debugging:
-- import Text.Pandoc.Extensions (getDefaultExtensions)
-- import Text.Pandoc.Class.PandocIO (runIOorExplode, PandocIO)
-- import Debug.Trace (traceShowId)

-- | Parse LaTeX from string and return 'Pandoc' document.
readLaTeX :: (PandocMonad m, ToSources a)
          => ReaderOptions -- ^ Reader options
          -> a             -- ^ Input to parse
          -> m Pandoc
{-# SPECIALIZE readLaTeX :: ToSources a => ReaderOptions -> a -> PandocIO Pandoc #-}
readLaTeX opts ltx = do
  let sources = toSources ltx
  parsed <- flip runEnvT latexEnv $
               runParserT parseLaTeX def{ sOptions = opts } "source"
               (TokStream False (tokenizeSources sources))
  case parsed of
    Right result -> return result
    Left e       -> throwError $ fromParsecError sources e

-- | The command dispatch tables, built once per parse and shared
-- through the reader environment (see 'LaTeXEnv').
latexEnv :: PandocMonad m => LaTeXEnv m
latexEnv = LaTeXEnv
  { envInlineCommands = inlineCommands
  , envBlockCommands  = blockCommands
  , envEnvironments   = environments
  }

parseLaTeX :: PandocMonad m => LP m Pandoc
parseLaTeX = do
  bs <- blocks
  eof
  st <- getState
  let meta = sMeta st
  let doc' = doc bs
  let headerLevel (Header n _ _) = [n]
      headerLevel _              = []
  let bottomLevel = maybe 1 minimum $ nonEmpty $ query headerLevel doc'
  let adjustHeaders m (Header n attr ils) = Header (n+m) attr ils
      adjustHeaders _ x                   = x
  let (Pandoc _ bs') =
       -- handle the case where you have \part or \chapter
       (if bottomLevel < 1
           then walk (adjustHeaders (1 - bottomLevel))
           else id) $
       walk (resolveFootnoteMarks (sFootnoteTexts st)) $
       walk (resolveRefs (sLabels st)) doc'
  return $ Pandoc meta bs'

resolveRefs :: M.Map Text [Inline] -> Inline -> Inline
resolveRefs labels x@(Link (ident,classes,kvs) _ _) =
  case (T.takeWhile (/='+') <$> lookup "reference-type" kvs,
        lookup "reference" kvs) of
        (Just "ref", Just lab) -> -- TODO special treatment of ref+label
          case M.lookup lab labels of
               Just txt -> Link (ident,classes,kvs) txt ("#" <> lab, "")
               Nothing  -> x
        _ -> x
resolveRefs _ x = x

-- | Resolve footnote marks (\footnotemark) to actual notes using
-- the footnote texts collected from \footnotetext commands.
-- Marks inside the resolved note texts are resolved too (each text
-- is used at most once, so this terminates).
resolveFootnoteMarks :: M.Map Text Blocks -> Inline -> Inline
resolveFootnoteMarks fnTexts (Span (_, classes, kvs) _)
  | "footnote-mark" `elem` classes
  , Just key <- lookup "note-key" kvs
  = case M.lookup key fnTexts of
      Just contents -> Note $ walk (resolveFootnoteMarks (M.delete key fnTexts))
                            $ toList contents
      Nothing       -> Str ""  -- No matching footnotetext found
resolveFootnoteMarks _ x = x


-- testParser :: LP PandocIO a -> Text -> IO a
-- testParser p t = do
--   res <- runIOorExplode (runParserT p defaultLaTeXState{
--             sOptions = def{ readerExtensions =
--               enableExtension Ext_raw_tex $
--                 getDefaultExtensions "latex" }} "source"
--                   (tokenize (initialPos "source") t))
--   case res of
--        Left e  -> error (show e)
--        Right r -> return r


rawLaTeXBlock :: (PandocMonad m, HasMacros s, HasReaderOptions s)
              => ParsecT Sources s m Text
rawLaTeXBlock = do
  lookAhead (try (char '\\' >> letter))
  toks <- getInputTokens
  snd <$> (
          rawLaTeXParser latexEnv toks
             (makeAtLetterSection <|>
              macroDef (const mempty) <|>
              do choice (map controlSeq
                   ["include", "input", "subfile", "usepackage"])
                 skipMany opt
                 braced
                 return mempty) blocks
      <|> rawLaTeXParser latexEnv toks
           (void (environment <|> blockCommand))
           (mconcat <$> many (block <|> beginOrEndCommand)))

makeAtLetterSection :: PandocMonad m => LP m ()
makeAtLetterSection = try $ do
  controlSeq "makeatletter"
  void $ manyTill
    (   whitespace
    <|> newlineTok
    <|> macroDef (const ())
    <|> void environment
    <|> void blockCommand
    ) (controlSeq "makeatother")

-- See #4667 for motivation; sometimes people write macros
-- that just evaluate to a begin or end command, which blockCommand
-- won't accept.
beginOrEndCommand :: PandocMonad m => LP m Blocks
beginOrEndCommand = try $ do
  Tok _ (CtrlSeq name) txt <- anyControlSeq
  guard $ name == "begin" || name == "end"
  (envname, rawargs) <- withRaw braced
  if M.member (untokenize envname)
      (inlineEnvironments :: M.Map Text (LP PandocPure Inlines))
     then mzero
     else return $ rawBlock "latex"
                    (txt <> untokenize rawargs)

rawLaTeXInline :: (PandocMonad m, HasMacros s, HasReaderOptions s)
               => ParsecT Sources s m Text
rawLaTeXInline = do
  lookAhead (try (char '\\' >> letter))
  toks <- getInputTokens
  raw <- snd <$>
          (   rawLaTeXParser latexEnv toks
              (mempty <$ (controlSeq "input" >> skipMany rawopt >> braced))
              inlines
          <|> rawLaTeXParser latexEnv toks (void inline) inlines
          )
  finalbraces <- mconcat <$> many (try (string "{}")) -- see #5439
  return $ raw <> T.pack finalbraces

inlineCommand :: PandocMonad m => ParsecT Sources ParserState m Inlines
inlineCommand = do
  lookAhead (try (char '\\' >> letter))
  toks <- getInputTokens
  fst <$> rawLaTeXParser latexEnv toks
          (void (inlineEnvironment <|> inlineCommand'))
          inlines

-- inline elements:

inlineGroup :: PandocMonad m => LP m Inlines
inlineGroup = do
  ils <- grouped inline
  if null ils
     then return mempty
     else return $ spanWith nullAttr ils
          -- we need the span so we can detitlecase bibtex entries;
          -- we need to know when something is {C}apitalized

doLHSverb :: PandocMonad m => LP m Inlines
doLHSverb =
  codeWith ("",["haskell"],[]) . untokenize
    <$> manyTill (satisfyTok (not . isNewlineTok)) (symbol '|')

mkImage :: PandocMonad m => [(Text, Text)] -> Text -> LP m Inlines
mkImage options (T.unpack -> src) = do
   let replaceRelative (k,v) =
         case numUnit v of
              Just (num, "\\textwidth") -> (k, showFl (num * 100) <> "%")
              Just (num, "\\linewidth") -> (k, showFl (num * 100) <> "%")
              Just (num, "\\textheight") -> (k, showFl (num * 100) <> "%")
              _                         -> (k, v)
   let kvs = map replaceRelative
             $ filter (\(k,_) -> k `elem` ["width", "height"]) options
   let attr = ("",[], kvs)
   let alt = maybe (str "image") str $ lookup "alt" options
   defaultExt <- getOption readerDefaultImageExtension
   let exts' = [".pdf", ".png", ".jpg", ".mps", ".jpeg", ".jbig2", ".jb2"]
   let exts  = exts' ++ map (map toUpper) exts'
   let findFile s [] = return s
       findFile s (e:es) = do
         let s' = addExtension s e
         exists <- fileExists s'
         if exists
            then return s'
            else findFile s es
   src' <- case takeExtension src of
               "" | not (T.null defaultExt) -> return $ addExtension src $ T.unpack defaultExt
                  | otherwise -> findFile src exts
               _  -> return src
   return $ imageWith attr (T.pack src') "" alt

removeDoubleQuotes :: Text -> Text
removeDoubleQuotes t =
  Data.Maybe.fromMaybe t $ T.stripPrefix "\"" t >>= T.stripSuffix "\""

doubleQuote :: PandocMonad m => LP m Inlines
doubleQuote =
       quoted' doubleQuoted (try $ count 2 $ symbol '`')
                     (void $ try $ count 2 $ symbol '\'')
   <|> quoted' doubleQuoted ((:[]) <$> symbol '“') (void $ symbol '”')
   -- the following is used by babel for localized quotes:
   <|> quoted' doubleQuoted (try $ sequence [symbol '"', symbol '`'])
                            (void $ try $ sequence [symbol '"', symbol '\''])

singleQuote :: PandocMonad m => LP m Inlines
singleQuote =
       quoted' singleQuoted ((:[]) <$> symbol '`')
                     (try $ symbol '\'' >>
                           notFollowedBy (satisfyTok startsWithLetter))
   <|> quoted' singleQuoted ((:[]) <$> symbol '‘')
                            (try $ symbol '’' >>
                                  notFollowedBy (satisfyTok startsWithLetter))
  where startsWithLetter (Tok _ Word t) =
          case T.uncons t of
               Just (c, _) | isLetter c -> True
               _           -> False
        startsWithLetter _ = False

quoted' :: PandocMonad m
        => (Inlines -> Inlines)
        -> LP m [Tok]
        -> LP m ()
        -> LP m Inlines
quoted' f starter ender = do
  startchs <- untokenize <$> starter
  smart <- extensionEnabled Ext_smart <$> getOption readerExtensions
  if smart
     then do
       ils <- many (notFollowedBy ender >> inline)
       (ender >> return (f (mconcat ils))) <|>
            (<> mconcat ils) <$>
                    lit (case startchs of
                              "``" -> "“"
                              "`"  -> "‘"
                              cs   -> cs)
     else lit startchs

lit :: Text -> LP m Inlines
lit = pure . str

blockquote :: PandocMonad m => Bool -> Maybe Text -> LP m Blocks
blockquote cvariant mblang = do
  citepar <- if cvariant
                then (\xs -> para (cite xs mempty))
                       <$> cites inline NormalCitation False
                else option mempty $ para <$> bracketed inline
  let lang = mblang >>= babelLangToBCP47
  let langdiv = case lang of
                      Nothing -> id
                      Just l  -> divWith ("",[],[("lang", renderLang l)])
  _closingPunct <- option mempty $ bracketed inline -- currently ignored
  bs <- grouped block
  optional $ symbolIn (".:;?!" :: [Char])  -- currently ignored
  return $ blockQuote . langdiv $ (bs <> citepar)

inlineCommand' :: PandocMonad m => LP m Inlines
inlineCommand' = try $ do
  Tok _ (CtrlSeq name) cmd <- anyControlSeq
  guard $ name /= "begin" && name /= "end" && name /= "and"
  guard $ not (isGroupDelimiter name)
  star <- if T.all isAlphaNum name
             then option "" ("*" <$ symbol '*' <* sp)
             else pure ""
  overlay <- option "" overlaySpecification
  let name' = name <> star <> overlay
  let names = nubOrd [name', name] -- check non-starred as fallback
  let raw = do
       guard $ isInlineCommand name || not (isBlockCommand name)
       rawcommand <- getRawCommand name (cmd <> star)
       (guardEnabled Ext_raw_tex >> return (rawInline "latex" rawcommand))
         <|> ignore rawcommand
  commandMap <- envInlineCommands <$> askEnv
  lookupListDefault raw names commandMap

-- | Skip the arguments of a plain TeX font setup command, or keep the
-- command as raw LaTeX if @raw_tex@ is enabled.
fontSetup :: PandocMonad m => Text -> LP m () -> LP m Inlines
fontSetup name args = do
  (_, toks) <- withRaw args
  parseRaw <- extensionEnabled Ext_raw_tex <$> getOption readerExtensions
  return $ if parseRaw
              then rawInline "latex" ("\\" <> name <> untokenize toks)
              else mempty

-- | Parse the rest of a font declaration, @\\font\\name=file@, which
-- may be followed by @at@ a size or @scaled@ a factor.
fontDeclaration :: PandocMonad m => LP m ()
fontDeclaration = do
  sp
  void anyControlSeq
  sp
  void $ optional (symbol '=')
  sp
  skipMany1 (satisfyTok isFileNameTok)
  void $ optional $ try $ do
    sp
    Tok _ Word keyword <- satisfyTok isWordTok
    guard $ keyword == "at" || keyword == "scaled"
    sp
    magnification <|> skipMany1 (satisfyTok isSizeTok)
 where
  isFileNameTok (Tok _ toktype t) =
    toktype == Word ||
    (toktype == Symbol && t /= "{" && t /= "}" && t /= "\\")
  isSizeTok (Tok _ toktype t) =
    toktype == Word || (toktype == Symbol && t == ".")
  magnification =
    (controlSeq "magstep" *> sp *> void (satisfyTok isWordTok))
    <|> void (controlSeq "magstephalf")

-- | Parse the rest of a math family assignment such as
-- @\\textfont\\Bbbfam=\\tenBbb@ or @\\scriptfont1=\\seveni@.
familyFont :: PandocMonad m => LP m ()
familyFont = do
  sp
  void anyControlSeq <|> void (satisfyTok isWordTok)
  sp
  void $ optional (symbol '=')
  sp
  void anyControlSeq
-- | Fail on a rule as wide as the line, such as
-- @\\noindent\\rule{\\linewidth}{0.4pt}@, so that the paragraph ends
-- there and the block parser makes it a horizontal rule.
notLineWidthRule :: PandocMonad m => LP m ()
notLineWidthRule = do
  width <- lookAhead (skipopts *> braced)
  guard $ not (any isLineLength width)
 where
  isLineLength (Tok _ (CtrlSeq n) _) =
    n `elem` ["linewidth", "textwidth", "columnwidth", "hsize"]
  isLineLength _ = False

tok :: PandocMonad m => LP m Inlines
tok = tokWith inline

unescapeURL :: Text -> Text
unescapeURL t =
  let (xs, ys) = T.break (== '\\') t
  in case T.uncons ys of
       Nothing -> xs
       Just (_, rest) ->
         case T.uncons rest of
           Just (c, rest')
             | isEscapable c -> xs <> T.cons c (unescapeURL rest')
           _ -> xs <> "\\" <> unescapeURL rest
  where isEscapable c = T.any (== c) "#$%&~_^\\{}"

-- | Text font commands such as @\\textit@, with the formatting of
-- their contents.
textFontCommands :: [(Text, Inlines -> Inlines)]
textFontCommands =
  [ ("emph", emph)
  , ("textit", emph)
  , ("textsl", emph)
  , ("textsc", smallcaps)
  , ("textsf", spanWith ("",["sans-serif"],[]))
  , ("textmd", spanWith ("",["medium"],[]))
  , ("textrm", spanWith ("",["roman"],[]))
  , ("textup", spanWith ("",["upright"],[]))
  , ("textbf", strong)
  , ("textnormal", spanWith ("",["nodecor"],[]))
  ]

inlineCommands :: PandocMonad m => M.Map Text (LP m Inlines)
inlineCommands = M.unions
  [ accentCommands tok
  , M.fromList [ (name, mempty <$ messageArgs n)
               | (name, n) <- messageCommands ]
  , miscCommands
  , citationCommands inline
  , siunitxCommands tok
  , acronymCommands
  , refCommands
  , nameCommands
  , verbCommands
  , charCommands
  , enquoteCommands tok
  , inlineLanguageCommands tok
  , biblatexInlineCommands tok
  , rest ]
 where
  disableLigatures p = do
    oldLigatures <- sLigatures <$> getState
    updateState (\s -> s{ sLigatures = False })
    res <- p
    updateState (\s -> s{ sLigatures = oldLigatures })
    pure res
  rest = M.fromList $
    [ (name, extractSpaces f <$> tok) | (name, f) <- textFontCommands ] ++
    [ ("texttt", formatCode nullAttr <$> disableLigatures tok)
    , ("alert", skipopts >> spanWith ("",["alert"],[]) <$> tok) -- beamer
    , ("textsuperscript", extractSpaces superscript <$> tok)
    , ("textsubscript", extractSpaces subscript <$> tok)
    , ("underline", underline <$> tok)
    , ("mbox", rawInlineOr "mbox" $ processHBox <$> tok)
    , ("hbox", rawInlineOr "hbox" $ processHBox <$> tok)
    , ("vbox", rawInlineOr "vbox" vboxInlines)
    , ("vrule", rawInlineOr "vrule" (mempty <$ ruleSpecs))
    -- plain TeX font setup, which produces no output
    , ("font", fontSetup "font" fontDeclaration)
    , ("newfam", fontSetup "newfam" (void (sp *> anyControlSeq)))
    , ("textfont", fontSetup "textfont" familyFont)
    , ("scriptfont", fontSetup "scriptfont" familyFont)
    , ("scriptscriptfont", fontSetup "scriptscriptfont" familyFont)
    , ("strut", pure mempty)
    -- \rule and \centerline are block commands at the start of a
    -- paragraph, but they can also occur in inline contexts, e.g. a
    -- colored \rule as a legend swatch in a caption:
    , ("rule", notLineWidthRule *>
               rawInlineOr "rule" (mempty <$ (skipopts *> tok *> tok)))
    , ("centerline", trimInlines <$> (skipopts *> tok))
    -- graphicx and adjustbox boxes: keep the contents
    , ("resizebox", rawInlineOr "resizebox" $ boxArg *> boxArg *> boxContents)
    , ("resizebox*", rawInlineOr "resizebox*" $
        boxArg *> boxArg *> boxContents)
    , ("scalebox", rawInlineOr "scalebox" $ boxArg *> skipopts *> boxContents)
    , ("rotatebox", rawInlineOr "rotatebox" $
        skipopts *> boxArg *> boxContents)
    , ("reflectbox", rawInlineOr "reflectbox" boxContents)
    , ("adjustbox", rawInlineOr "adjustbox" $ boxArg *> boxContents)
    , ("lettrine", rawInlineOr "lettrine" lettrine)
    , ("(", withMathMode
        (mathInline . untokenize <$> manyTill anyTok (controlSeq ")")))
    , ("[", withMathMode
        (mathDisplay . untokenize <$> manyTill anyTok (controlSeq "]")))
    , ("ensuremath", withMathMode (mathInline . untokenize <$> braced))
    , ("texorpdfstring", const <$> tok <*> tok)
    -- old TeX commands
    , ("em", extractSpaces emph <$> inlines)
    , ("it", extractSpaces emph <$> inlines)
    , ("sl", extractSpaces emph <$> inlines)
    , ("bf", extractSpaces strong <$> inlines)
    , ("tt", formatCode nullAttr <$> inlines)
    , ("ttfamily", extractSpaces (formatCode nullAttr) <$> inlines)
    , ("rm", inlines)
    , ("itshape", extractSpaces emph <$> inlines)
    , ("slshape", extractSpaces emph <$> inlines)
    , ("scshape", extractSpaces smallcaps <$> inlines)
    , ("bfseries", extractSpaces strong <$> inlines)
    , ("MakeUppercase", caseTransform "upper" T.toUpper)
    , ("MakeTextUppercase", caseTransform "upper" T.toUpper) -- textcase
    , ("uppercase", caseTransform "upper" T.toUpper)
    , ("MakeLowercase", caseTransform "lower" T.toLower)
    , ("MakeTextLowercase", caseTransform "lower" T.toLower)
    , ("lowercase", caseTransform "lower" T.toLower)
    , ("MakeTitlecase", makeTitlecaseCommand)
    , ("NoCaseChange", spanWith ("",["nocasechange"],[]) <$> tok)
    , ("CaseSwitch", tok <* tok <* tok <* tok)
    , ("thanks", skipopts >> note <$> grouped block)
    , ("footnote", skipopts >> footnote)
    , ("footnotemark", footnotemark)
    , ("footnotetext", footnotetext)
    , ("pandocfootnotemark", pandocfootnotemark)
    , ("pandocfootnotetext", pandocfootnotetext)
    , ("newline", pure B.linebreak)
    -- xparse argument markers, in case they leak into the document:
    , ("NoValue", pure (B.str "-NoValue-"))
    , ("BooleanTrue", pure mempty)
    , ("BooleanFalse", pure mempty)
    , ("passthrough", fixPassthroughEscapes <$> tok)
    -- \passthrough macro used by latex writer
                           -- for listings
    , ("includegraphics", do options <- option [] keyvals
                             src <- bracedFilename
                             mkImage options . unescapeURL $ src)
    -- svg
    , ("includesvg",      do options <- option [] keyvals
                             src <- bracedFilename
                             mkImage options . unescapeURL $ src)
    -- hyperref
    , ("url", (\url -> linkWith ("",["uri"],[]) url "" (str url))
                        . unescapeURL . untokenize <$> bracedUrl)
    , ("nolinkurl", code . unescapeURL . untokenize <$> bracedUrl)
    -- url
    , ("path", code . unescapeURL . untokenize <$> bracedUrl)
    , ("href", do url <- bracedUrl
                  sp
                  link (unescapeURL $ untokenize url) "" <$> tok)
    , ("hyperlink", hyperlink)
    , ("hyperref", hyperref)
    , ("hypertarget", hypertargetInline)
    -- hyphenat
    , ("nohyphens", tok)
    , ("textnhtt", formatCode nullAttr <$> tok)
    , ("nhttfamily", formatCode nullAttr <$> tok)
    -- LaTeX colors
    , ("textcolor", coloredInline "color")
    , ("colorbox", coloredInline "background-color")
    -- etoolbox
    , ("newtoggle", braced >>= newToggle)
    , ("toggletrue", braced >>= setToggle True)
    , ("togglefalse", braced >>= setToggle False)
    , ("iftoggle", try $ ifToggle >> inline)
    -- include
    , ("input", rawInlineOr "input" $ include "input")
    , ("expandableinput", rawInlineOr "expandableinput" $ include "input")
    -- soul package
    , ("st", extractSpaces strikeout <$> tok)
    , ("ul", underline <$> tok)
    , ("hl", extractSpaces (spanWith ("",["mark"],[])) <$> tok)
    -- ulem package
    , ("sout", extractSpaces strikeout <$> tok)
    , ("uline", underline <$> tok)
    -- plain tex stuff that should just be passed through as raw tex
    , ("ifdim", ifdim)
    -- generally only used in \date
    , ("today", today)
    -- this is used internally by pandoc but the definition is too complicated
    -- for pandoc to handle (see #11140):
    , ("pandocbounded", tok)
    -- LaTeX3 constants
    , ("c_ampersand_str", pure (str "&"))
    , ("c_atsign_str", pure (str "@"))
    , ("c_backslash_str", pure (str "\\"))
    , ("c_left_brace_str", pure (str "{"))
    , ("c_right_brace_str", pure (str "}"))
    , ("c_circumflex_str", pure (str "^"))
    , ("c_colon_str", pure (str ":"))
    , ("c_dollar_str", pure (str "$"))
    , ("c_hash_str", pure (str "#"))
    , ("c_percent_str", pure (str "%"))
    , ("c_tilde_str", pure (str "~"))
    , ("c_underscore_str", pure (str "_"))
    ]

bracedFilename :: PandocMonad m => LP m Text
bracedFilename =
  removeDoubleQuotes . T.strip . untokenize . filter (not . isComment) <$> braced

isComment :: Tok -> Bool
isComment (Tok _ Comment _) = True
isComment _ = False

today :: PandocMonad m => LP m Inlines
today =
  text . T.pack . showGregorian . localDay . zonedTimeToLocalTime
    <$> getZonedTime

footnote :: PandocMonad m => LP m Inlines
footnote = do
  updateState $ \st -> st{ sLastNoteNum = sLastNoteNum st + 1 }
  contents <- grouped block >>= walkM resolveNoteLabel
  return $ note contents

-- | Parse \footnotemark[n]. If n is not given, increment the counter.
-- Returns a span marker that will be resolved to a Note later.
footnotemark :: PandocMonad m => LP m Inlines
footnotemark = do
  mbNum <- optionalFootnoteNum
  noteNum <- case mbNum of
    Just n  -> return n
    Nothing -> do
      updateState $ \st -> st{ sLastNoteNum = sLastNoteNum st + 1 }
      sLastNoteNum <$> getState
  return $ footnoteMarkSpan (tshow noteNum)

-- | Parse \footnotetext[n]{text}. If n is not given, use current counter.
-- Stores the text in state to be resolved later.
footnotetext :: PandocMonad m => LP m Inlines
footnotetext = do
  mbNum <- optionalFootnoteNum
  noteNum <- case mbNum of
    Just n  -> return n
    Nothing -> sLastNoteNum <$> getState
  storeFootnoteText (tshow noteNum)

-- | Parse \pandocfootnotemark{id}, which is produced by the LaTeX writer
-- for notes in tables, captions, etc. It is paired with
-- \pandocfootnotetext{id}{text}.
pandocfootnotemark :: PandocMonad m => LP m Inlines
pandocfootnotemark = do
  key <- untokenize <$> braced
  updateState $ \st -> st{ sLastNoteNum = sLastNoteNum st + 1 }
  return $ footnoteMarkSpan ("pandoc:" <> key)

-- | Parse \pandocfootnotetext{id}{text}.
pandocfootnotetext :: PandocMonad m => LP m Inlines
pandocfootnotetext = do
  key <- untokenize <$> braced
  storeFootnoteText ("pandoc:" <> key)

-- | A placeholder for a footnote mark, to be resolved later
-- (see 'resolveFootnoteMarks').
footnoteMarkSpan :: Text -> Inlines
footnoteMarkSpan key = B.spanWith ("", ["footnote-mark"], [("note-key", key)]) mempty

storeFootnoteText :: PandocMonad m => Text -> LP m Inlines
storeFootnoteText key = do
  contents <- grouped block >>= walkM resolveNoteLabel
  updateState $ \st -> st{
    sFootnoteTexts = M.insert key contents (sFootnoteTexts st) }
  return mempty

-- | Parse \addtocounter{ctr}{n}. Adjustments to the footnote counter
-- are tracked, so that \footnotetext gets the right number;
-- otherwise the command is treated as raw LaTeX.
addtocounter :: PandocMonad m => LP m Blocks
addtocounter = do
  (ctrAndNum, toks) <- withRaw $ (,) <$> (untokenize <$> braced)
                                     <*> (untokenize <$> braced)
  case ctrAndNum of
    ("footnote", num) | Just n <- safeRead (T.strip num) -> do
      updateState $ \st -> st{ sLastNoteNum = sLastNoteNum st + n }
      return mempty
    _ -> do
      let raw = "\\addtocounter" <> untokenize toks
      (guardEnabled Ext_raw_tex >> return (rawBlock "latex" raw))
        <|> ignore raw

-- | Parse optional footnote number argument [n]
optionalFootnoteNum :: PandocMonad m => LP m (Maybe Int)
optionalFootnoteNum = option Nothing $ do
  t <- bracketedToks
  case reads (T.unpack $ untokenize t) of
    [(n, "")] -> return $ Just n
    _         -> return Nothing

resolveNoteLabel :: PandocMonad m => Inline -> LP m Inline
resolveNoteLabel (Span (_,cls,kvs) _)
  | Just lab <- lookup "label" kvs = do
      updateState $ \st -> st{
        sLabels = M.insert lab (toList . text . tshow $ sLastNoteNum st)
                      $ sLabels st }
      return $ Span (lab,cls,kvs) []
resolveNoteLabel il = return il


lettrine :: PandocMonad m => LP m Inlines
lettrine = do
  optional rawopt
  x <- tok
  y <- tok
  return $ extractSpaces (spanWith ("",["lettrine"],[])) x <> smallcaps y

ifdim :: PandocMonad m => LP m Inlines
ifdim = do
  contents <- manyTill anyTok (controlSeq "fi")
  return $ rawInline "latex" $ "\\ifdim" <> untokenize contents <> "\\fi"

-- | Parse the argument of a case-changing command (\MakeUppercase,
-- \MakeLowercase) and apply the case transformation, honoring
-- exclusions declared with \Declare*caseExclusions.
caseTransform :: PandocMonad m => Text -> (Text -> Text) -> LP m Inlines
caseTransform kind f = do
  void $ option [] keyvals -- locale options, ignored
  excl <- M.findWithDefault Set.empty kind . sCaseExclusions <$> getState
  caseTransformWith excl f <$> tok

-- | Apply a case transformation to text, leaving math, code and
-- citations untouched, unwrapping (and skipping) \NoCaseChange
-- content, and skipping excluded words.
caseTransformWith :: Set.Set Text -> (Text -> Text) -> Inlines -> Inlines
caseTransformWith excl f = fromList . go . toList
  where
    go = concatMap goInline
    goInline (Span ("",["nocasechange"],[]) ils) = ils
    goInline (Str t)
      | t `Set.member` excl = [Str t]
      | otherwise = [Str (f t)]
    goInline (Emph ils) = [Emph (go ils)]
    goInline (Strong ils) = [Strong (go ils)]
    goInline (Underline ils) = [Underline (go ils)]
    goInline (Strikeout ils) = [Strikeout (go ils)]
    goInline (Superscript ils) = [Superscript (go ils)]
    goInline (Subscript ils) = [Subscript (go ils)]
    goInline (SmallCaps ils) = [SmallCaps (go ils)]
    goInline (Quoted qt ils) = [Quoted qt (go ils)]
    goInline (Span attr ils) = [Span attr (go ils)]
    goInline (Link attr ils target) = [Link attr (go ils) target]
    goInline x = [x] -- Math, Code, Cite, Space, etc.

-- | Parse the arguments of \MakeTitlecase, supporting the
-- @words=all@ option and title-case exclusions.
makeTitlecaseCommand :: PandocMonad m => LP m Inlines
makeTitlecaseCommand = do
  options <- option [] keyvals
  excl <- M.findWithDefault Set.empty "title" . sCaseExclusions <$> getState
  (if lookup "words" options == Just "all"
      then makeTitlecaseAll excl
      else makeTitlecase) <$> tok

-- | Titlecase the first letter of each word (\MakeTitlecase with
-- @words=all@), skipping excluded words.
makeTitlecaseAll :: Set.Set Text -> Inlines -> Inlines
makeTitlecaseAll excl = fromList . go . toList
  where
    go [] = []
    go xs =
      let (w, rest) = break isSep xs
          (seps, rest') = span isSep rest
       in tcWord w ++ seps ++ go rest'
    isSep Space = True
    isSep SoftBreak = True
    isSep LineBreak = True
    isSep _ = False
    tcWord w
      | stringify w `Set.member` excl = w
      | otherwise = toList (makeTitlecase (fromList w))

-- | Handle \DeclareUppercaseExclusions and friends: store a
-- comma-separated list of words excluded from case changing.
declareCaseExclusions :: PandocMonad m => Text -> LP m Blocks
declareCaseExclusions kind = do
  ws <- map T.strip . T.splitOn "," . untokenize <$> braced
  updateState $ \st -> st{ sCaseExclusions =
      M.insertWith Set.union kind (Set.fromList ws) (sCaseExclusions st) }
  return mempty

-- | Uppercase the first character of the first string (LaTeX3
-- \MakeTitlecase, which title-cases only the first word by default).
makeTitlecase :: Inlines -> Inlines
makeTitlecase = fromList . snd . go . toList
  where
    go :: [Inline] -> (Bool, [Inline])
    go (x : xs) =
      case goInline x of
        (True, x')  -> (True, x' : xs)
        (False, x') -> (x' :) <$> go xs
    go [] = (False, [])
    goInline (Str t) | not (T.null t) =
      (True, Str (T.toTitle (T.take 1 t) <> T.drop 1 t))
    goInline (Emph ils) = Emph <$> go ils
    goInline (Strong ils) = Strong <$> go ils
    goInline (Underline ils) = Underline <$> go ils
    goInline (SmallCaps ils) = SmallCaps <$> go ils
    goInline (Span attr ils) = Span attr <$> go ils
    goInline (Link attr ils target) =
      (\ils' -> Link attr ils' target) <$> go ils
    goInline (Quoted qt ils) = Quoted qt <$> go ils
    goInline x = (False, x)

fixPassthroughEscapes :: Inlines -> Inlines
fixPassthroughEscapes = walk go
 where
  go (Code attr txt) = Code attr (T.pack $ unescapePassthrough $ T.unpack txt)
  go x = x
  unescapePassthrough [] = []
  unescapePassthrough ('\\':c:cs)
    | c `elem` ['%','{','}','\\'] = c : unescapePassthrough cs
  unescapePassthrough (c:cs) = c : unescapePassthrough cs

hyperlink :: PandocMonad m => LP m Inlines
hyperlink = try $ do
  src <- untokenize <$> braced
  lab <- tok
  return $ link ("#" <> src) "" lab

hyperref :: PandocMonad m => LP m Inlines
hyperref = try $ do
  url <- (("#" <>) . untokenize <$> try (bracketedToks <* sp))
       <|> untokenize <$> (bracedUrl <* bracedUrl <* bracedUrl)
  link url "" <$> tok

hypertargetBlock :: PandocMonad m => LP m Blocks
hypertargetBlock = try $ do
  ref <- untokenize <$> braced
  bs <- grouped block
  case toList bs of
       [Header 1 (ident,_,_) _] | ident == ref -> return bs
       _                        -> return $ divWith (ref, [], []) bs

hypertargetInline :: PandocMonad m => LP m Inlines
hypertargetInline = try $ do
  ref <- untokenize <$> braced
  ils <- tok
  return $ spanWith (ref, [], []) ils

newToggle :: (Monoid a, PandocMonad m) => [Tok] -> LP m a
newToggle name = do
  updateState $ \st ->
    st{ sToggles = M.insert (untokenize name) False (sToggles st) }
  return mempty

setToggle :: (Monoid a, PandocMonad m) => Bool -> [Tok] -> LP m a
setToggle on name = do
  updateState $ \st ->
    st{ sToggles = M.adjust (const on) (untokenize name) (sToggles st) }
  return mempty

ifToggle :: PandocMonad m => LP m ()
ifToggle = do
  name <- braced
  spaces
  yes <- withVerbatimMode braced
  spaces
  no <- withVerbatimMode braced
  toggles <- sToggles <$> getState
  TokStream _ inp <- getInput
  let name' = untokenize name
  case M.lookup name' toggles of
                Just True  -> setInput $ TokStream False (yes ++ inp)
                Just False -> setInput $ TokStream False (no  ++ inp)
                Nothing    -> do
                  pos <- getPosition
                  report $ UndefinedToggle name' pos
  return ()

coloredInline :: PandocMonad m => Text -> LP m Inlines
coloredInline stylename = do
  skipopts
  color <- braced
  spanWith ("",[],[("style",stylename <> ": " <> untokenize color)]) <$> tok

processHBox :: Inlines -> Inlines
processHBox = walk convert
  where
    convert Space     = Str $ T.singleton $ chr 160 -- non-breakable space
    convert SoftBreak = Str $ T.singleton $ chr 160 -- non-breakable space
    convert LineBreak = Str ""
    convert x         = x

-- | The contents of a @\\vbox@ read as inlines.  A rule drawn in it
-- with @\\hrule@, as in a box drawn as an end-of-proof mark, is
-- skipped.
vboxInlines :: PandocMonad m => LP m Inlines
vboxInlines = tokWith (inline <|> (mempty <$ (controlSeq "hrule" *> ruleSpecs)))

isBlockCommand :: Text -> Bool
isBlockCommand s =
  s `M.member` (blockCommands :: M.Map Text (LP PandocPure Blocks))
  || s `Set.member` treatAsBlock

treatAsBlock :: Set.Set Text
treatAsBlock = Set.fromList
   [ "special", "pdfannot", "pdfstringdef"
   , "bibliographystyle"
   , "maketitle", "makeindex", "makeglossary"
   , "addcontentsline", "addtocontents"
      -- \ignore{} is used conventionally in literate haskell for definitions
      -- that are to be processed by the compiler but not printed.
   , "ignore"
   , "hyperdef"
   , "markboth", "markright", "markleft"
   , "hspace", "vspace"
   , "newpage"
   , "clearpage"
   , "pagebreak"
   , "titleformat"
   , "listoffigures"
   , "listoftables"
   , "write"
   ]

isInlineCommand :: Text -> Bool
isInlineCommand s =
  s `M.member` (inlineCommands :: M.Map Text (LP PandocPure Inlines))
  || s `Set.member` treatAsInline

treatAsInline :: Set.Set Text
treatAsInline = Set.fromList
  [ "index"
  , "hspace"
  , "vspace"
  , "noindent"
  , "newpage"
  , "clearpage"
  , "pagebreak"
  , "markboth", "markright", "markleft"
  ]

lookupListDefault :: (Ord k) => v -> [k] -> M.Map k v -> v
lookupListDefault d = (fromMaybe d .) . lookupList
  where lookupList l m = msum $ map (`M.lookup` m) l

inline :: PandocMonad m => LP m Inlines
inline = do
  Tok pos toktype t <- peekTok
  let eatOneToken = satisfyTok (const True)
  let symbolAsString = str t <$ eatOneToken
  let unescapedSymbolAsString =
        do eatOneToken
           report $ ParsingUnescaped t pos
           return $ str t
  ligatures <- sLigatures <$> getState
  case toktype of
    Comment     -> mempty <$ eatOneToken
    Spaces      -> space <$ eatOneToken
    Newline     -> softbreak <$ endline
    Word        -> str t <$ eatOneToken
    Symbol      ->
      case t of
        "-" | ligatures
                -> eatOneToken *>
                    option (str "-") (symbol '-' *>
                      option (str "–") (str "—" <$ symbol '-'))
        "'" | ligatures
                -> eatOneToken *>
                    option (str "’") (str "”" <$ symbol '\'')
            | otherwise
                -> symbolAsString
        "~"     -> str "\160" <$ eatOneToken
        "`" | ligatures
                -> doubleQuote <|> singleQuote <|> (str "‘" <$ symbol '`')
            | otherwise
                -> symbolAsString
        "\"" | ligatures
                -> doubleQuote <|> singleQuote <|> symbolAsString
        "“"     -> doubleQuote <|> symbolAsString
        "‘"     -> singleQuote <|> symbolAsString
        "$"     -> dollarsMath <|> unescapedSymbolAsString
        "|"     -> (guardEnabled Ext_literate_haskell *>
                    eatOneToken *> doLHSverb) <|> symbolAsString
        "{"     -> inlineGroup
        "#"     -> unescapedSymbolAsString
        "&"     -> unescapedSymbolAsString
        "_"     -> unescapedSymbolAsString
        "^"     -> unescapedSymbolAsString
        "\\"    -> mzero
        "}"     -> mzero
        _       -> symbolAsString
    CtrlSeq _   -> macroDef (rawInline "latex")
                  <|> inlineGroup
                  <|> inlineCommand'
                  <|> inlineEnvironment
    Esc1        -> str . T.singleton <$> primEscape
    Esc2        -> str . T.singleton <$> primEscape
    _           -> mzero

inlines :: PandocMonad m => LP m Inlines
inlines = mconcat <$> many inline

opt :: PandocMonad m => LP m Inlines
opt = do
  toks <- try (bracketedToks <* sp)
  -- now parse the toks as inlines; parseFromToks preserves any
  -- state changes (e.g. macro definitions), since an optional
  -- argument is not a TeX group
  parseFromToks (mconcat <$> many inline) toks

-- block elements:

preamble :: PandocMonad m => LP m Blocks
preamble = mconcat <$> many preambleBlock
  where preambleBlock =  (mempty <$ spaces1)
                     <|> macroDef (rawBlock "latex")
                     <|> filecontents
                     <|> (mempty <$ blockCommand)
                     -- a group left open runs on into the document,
                     -- so its opening brace is skipped like any token
                     <|> (mempty <$ try braced)
                     <|> (do notFollowedBy (begin_ "document")
                             anyTok
                             return mempty)

rule :: PandocMonad m => LP m Blocks
rule = do
  skipopts
  width <- T.takeWhile (\c -> isDigit c || c == '.') . stringifyInlines <$> tok
  _thickness <- tok
  -- 0-width rules are used to fix spacing issues:
  case safeRead width of
    Just (0 :: Double) -> return mempty
    _ -> return horizontalRule

paragraph :: PandocMonad m => LP m Blocks
paragraph = do
  x <- trimInlines . mconcat <$> many1 inline
  if x == mempty
     then return mempty
     else return $ para x

rawBlockOr :: PandocMonad m => Text -> LP m Blocks -> LP m Blocks
rawBlockOr name fallback = do
  -- if raw_tex allowed, don't process
  parseRaw <- extensionEnabled Ext_raw_tex <$> getOption readerExtensions
  if parseRaw
     then rawBlock "latex" <$> getRawCommand name ("\\" <> name)
     else fallback

doSubfile :: PandocMonad m => LP m Blocks
doSubfile = do
  skipMany opt
  f <- T.unpack <$> bracedFilename
  oldToks <- getInput
  setInput $ TokStream False []
  insertIncluded (ensureExtension (/= "") ".tex" f)
  bs <- blocks
  eof
  setInput oldToks
  return bs

include :: (PandocMonad m, Monoid a) => Text -> LP m a
include name = do
  let isAllowed =
        case name of
          "include" -> (== ".tex")
          "input" -> (/= "")
          _ -> const False
  skipMany opt
  fs <- map (T.unpack . removeDoubleQuotes . T.strip) . T.splitOn "," .
         untokenize . filter (not . isComment) <$> braced
  mapM_ (insertIncluded . ensureExtension isAllowed ".tex") fs
  return mempty

usepackage :: (PandocMonad m, Monoid a) => LP m a
usepackage = do
  skipMany opt
  fs <- map (T.unpack . removeDoubleQuotes . T.strip) . T.splitOn "," .
           untokenize . filter (not . isComment) <$> braced
  let parsePackage f = do
        TokStream _ ts <- getIncludedToks (ensureExtension (== ".sty") ".sty" f)
        parseFromToks (do _ <- blocks
                          eof <|>
                            do pos <- getPosition
                               report $ CouldNotParseIncludeFile (T.pack f) pos)
                      ts
  mapM_ parsePackage fs
  return mempty

readFileFromTexinputs :: PandocMonad m => FilePath -> LP m (Maybe Text)
readFileFromTexinputs fp = do
  fileContentsMap <- sFileContents <$> getState
  case M.lookup (T.pack fp) fileContentsMap of
    Just t -> return (Just t)
    Nothing -> do
      dirs <- map (\t -> if T.null t
                            then "."
                            else T.unpack t)
               . T.split (==':') . fromMaybe ""
              <$> lookupEnv "TEXINPUTS"
      readFileFromDirs dirs fp

ensureExtension :: (FilePath -> Bool) -> FilePath -> FilePath -> FilePath
ensureExtension isAllowed defaultExt fp =
  let ext = takeExtension fp
   in if isAllowed ext
         then fp
         else addExtension fp defaultExt

getIncludedToks :: PandocMonad m
                => FilePath
                -> LP m TokStream
getIncludedToks f = do
  pos <- getPosition
  TokStream _ inputToks <- getInput
  let fp = normalise f
      fpText = T.pack fp
      current = T.pack $ sourceName pos
      includeChain =
        case [chain | Tok _ (IncludeEnd chain@(inc:_)) _ <- inputToks,
                      inc == current] of
          chain:_ -> chain
          []      -> [current | not (T.null current)]
  when (fpText `elem` includeChain) $
    throwError $ PandocParseError $ T.pack $ "Include file loop at " ++ show pos
  mbcontents <- readFileFromTexinputs fp
  contents <- case mbcontents of
                   Just s -> return s
                   Nothing -> do
                     report $ CouldNotLoadIncludeFile fpText pos
                     return ""
  -- Included tokens are spliced into the surrounding input, so parser
  -- state cannot track the include's dynamic extent.  The end marker
  -- remains in the input until the include has been fully parsed.
  let endPos = initialPos fp
  return $ TokStream False $
    tokenize endPos contents ++
      [Tok endPos (IncludeEnd (fpText : includeChain)) ""]

insertIncluded :: PandocMonad m
               => FilePath
               -> LP m ()
insertIncluded f = do
  contents <- getIncludedToks f
  ts <- getInput
  setInput $ contents <> ts

authors :: PandocMonad m => LP m ()
authors = andList "author"

-- | A group whose parts, separated by @\\and@, are added to the
-- metadata field as a list.
andList :: PandocMonad m => Text -> LP m ()
andList field = try $ do
  bgroup
  let onePart = blocksToInlines' . B.toList . mconcat <$>
                  many1 (notFollowedBy (controlSeq "and") *> block)
  parts <- sepBy onePart (controlSeq "and")
  egroup
  addMeta field (map trimInlines parts)

looseItem :: PandocMonad m => LP m Blocks
looseItem = do
  inListItem <- sInListItem <$> getState
  guard $ not inListItem
  skipopts
  return mempty

epigraph :: PandocMonad m => LP m Blocks
epigraph = do
  p1 <- grouped block
  p2 <- grouped block
  return $ divWith ("", ["epigraph"], []) (p1 <> p2)

section :: PandocMonad m => Attr -> Int -> LP m Blocks
section (ident, classes, kvs) lvl = do
  skipopts
  contents <- grouped inline
  lab <- option ident $
          try (spaces >> controlSeq "label"
               >> skipopts >> spaces >> untokenize <$> braced)
  when (lvl == 0) $
    updateState $ \st -> st{ sHasChapters = True }
  unless ("unnumbered" `elem` classes) $ do
    hn <- sLastHeaderNum <$> getState
    hasChapters <- sHasChapters <$> getState
    let lvl' = lvl + if hasChapters then 1 else 0
    let num = incrementDottedNum lvl' hn
    updateState $ \st -> st{ sLastHeaderNum = num
                           , sLabels = M.insert lab
                              [Str (renderDottedNum num)]
                              (sLabels st) }
  attr' <- registerHeader (lab, classes, kvs) contents
  return $ headerWith attr' lvl contents

-- | \begingroup, \endgroup, \bgroup and \egroup are handled by
-- 'grouped' (see 'bgroup' and 'egroup'), so they must not be skipped
-- as unknown commands: otherwise a skipped \begingroup or \bgroup
-- leaves its \endgroup or \egroup to close an enclosing group.
-- (Environments defined with \newenvironment are wrapped in
-- \bgroup ... \egroup.)
isGroupDelimiter :: Text -> Bool
isGroupDelimiter name = isGroupOpener name || isGroupCloser name

isGroupOpener :: Text -> Bool
isGroupOpener name = name == "begingroup" || name == "bgroup"

isGroupCloser :: Text -> Bool
isGroupCloser name = name == "endgroup" || name == "egroup"

-- | Fail if the next token is a \begingroup or \bgroup with no
-- matching \endgroup or \egroup in the rest of the input.  Without
-- this check, 'grouped' would parse the rest of the document once for
-- every unclosed group, and again for each one nested in it.
-- Since the rest of the input has not been macro-expanded yet, the
-- \begin{name} and \end{name} of an environment defined with
-- \newenvironment (which expand to a \bgroup and an \egroup) count as
-- group delimiters too.
closedGroupAhead :: PandocMonad m => LP m ()
closedGroupAhead = do
  TokStream _ toks <- getInput
  (macros :| _) <- sMacros <$> getState
  let isMacroEnv name = M.member name macros &&
                        M.member ("end" <> name) macros
  let closes :: Int -> [Tok] -> Bool
      closes 0 _  = True
      closes _ [] = False
      closes n (Tok _ (CtrlSeq name) _ : ts)
        | isGroupOpener name = closes (n + 1) ts
        | isGroupCloser name = closes (n - 1) ts
      closes n (Tok _ (CtrlSeq "begin") _ : Tok _ Symbol "{" :
                  Tok _ Word name : Tok _ Symbol "}" : ts)
        | isMacroEnv name = closes (n + 1) ts
      closes n (Tok _ (CtrlSeq "end") _ : Tok _ Symbol "{" :
                  Tok _ Word name : Tok _ Symbol "}" : ts)
        | isMacroEnv name = closes (n - 1) ts
      closes n (_ : ts) = closes n ts
  case toks of
    Tok _ (CtrlSeq name) _ : rest
      | isGroupOpener name -> guard $ closes 1 rest
    _                      -> pure ()

-- | Skip a group delimiter that 'grouped' could not pair, as TeX
-- would report an error but go on.
unmatchedGroupDelimiter :: PandocMonad m => LP m Blocks
unmatchedGroupDelimiter = mempty <$ satisfyTok isDelim
 where
  isDelim (Tok _ (CtrlSeq name) _) = isGroupDelimiter name
  isDelim _                        = False

blockCommand :: PandocMonad m => LP m Blocks
blockCommand = try $ do
  Tok _ (CtrlSeq name) txt <- anyControlSeq
  guard $ name /= "begin" && name /= "end"
  guard $ not (isGroupDelimiter name)
  star <- option "" ("*" <$ symbol '*' <* sp)
  let name' = name <> star
  let names = nubOrd [name', name]
  let rawDefiniteBlock = do
        guard $ isBlockCommand name
        rawcontents <- getRawCommand name (txt <> star)
        (guardEnabled Ext_raw_tex >> return (rawBlock "latex" rawcontents))
          <|> ignore rawcontents
  -- heuristic:  if it could be either block or inline, we
  -- treat it if block if we have a sequence of block
  -- commands followed by a newline.  But we stop if we
  -- hit a \startXXX, since this might start a raw ConTeXt
  -- environment (this is important because this parser is
  -- used by the Markdown reader).
  let startCommand = try $ do
        Tok _ (CtrlSeq n) _ <- anyControlSeq
        guard $ "start" `T.isPrefixOf` n
  let rawMaybeBlock = try $ do
        guard $ not $ isInlineCommand name
        rawcontents <- getRawCommand name (txt <> star)
        curr <- (guardEnabled Ext_raw_tex >>
                    return (rawBlock "latex" rawcontents))
                   <|> ignore rawcontents
        rest <- many $ notFollowedBy startCommand *> blockCommand
        lookAhead $ blankline <|> startCommand
        return $ curr <> mconcat rest
  let raw = rawDefiniteBlock <|> rawMaybeBlock
  commandMap <- envBlockCommands <$> askEnv
  lookupListDefault raw names commandMap

closing :: PandocMonad m => LP m Blocks
closing = do
  contents <- tok
  st <- getState
  let extractInlines (MetaBlocks [Plain ys]) = ys
      extractInlines (MetaBlocks [Para ys ]) = ys
      extractInlines _                       = []
  let sigs = case lookupMeta "author" (sMeta st) of
                  Just (MetaList xs) ->
                    para $ trimInlines $ fromList $
                      intercalate [LineBreak] $ map extractInlines xs
                  _ -> mempty
  return $ para (trimInlines contents) <> sigs

parbox :: PandocMonad m => LP m Blocks
parbox = try $ do
  skipopts
  braced -- size
  blockGroup

-- | A group read as blocks, as the contents of a box.  @\\@ in it is a
-- line break even inside a table cell (see #5711).
blockGroup :: PandocMonad m => LP m Blocks
blockGroup = do
  oldInTableCell <- sInTableCell <$> getState
  updateState $ \st -> st{ sInTableCell = False }
  res <- grouped block
  updateState $ \st -> st{ sInTableCell = oldInTableCell }
  return res

-- | The contents of a box such as an @\\hbox@, @\\mbox@ or
-- @\\centerline@ that cannot be read as inlines, such as a
-- @\\parbox@ or a table, read as blocks.  Contents that can be
-- read as inlines, and any box with @raw_tex@, are left to the inline
-- command.
hboxBlocks :: PandocMonad m => LP m Blocks
hboxBlocks = try $ do
  parseRaw <- extensionEnabled Ext_raw_tex <$> getOption readerExtensions
  guard $ not parseRaw
  notFollowedBy (void tok)
  blockGroup

-- | The contents of a text font command such as @\\textit@ that
-- cannot be read as inlines, such as a list, read as blocks with the
-- formatting applied to their text.
fontBlocks :: PandocMonad m => (Inlines -> Inlines) -> LP m Blocks
fontBlocks f = walk format <$> hboxBlocks
  where
    format (Para ils) = Para $ toList $ f $ fromList ils
    format (Plain ils) = Plain $ toList $ f $ fromList ils
    format b = b

-- | A package's definition command, such as @\\newcolumntype@, which
-- produces no output.  With @raw_tex@ it is kept as raw LaTeX.
packageDefinition :: PandocMonad m => Text -> LP m () -> LP m Blocks
packageDefinition name args = do
  (_, toks) <- withRaw args
  parseRaw <- extensionEnabled Ext_raw_tex <$> getOption readerExtensions
  return $ if parseRaw
              then rawBlock "latex" ("\\" <> name <> untokenize toks)
              else mempty

-- | The arguments of tcolorbox's @\\newtcolorbox@ and the commands like it:
-- @[init options]{name}[number of arguments][default]{options}@.
tcolorboxDefinition :: PandocMonad m => LP m ()
tcolorboxDefinition = skipopts *> definitionArg *> skipopts *> definitionArg

definitionArg :: PandocMonad m => LP m ()
definitionArg = void (spaces *> braced)

-- | Package and class messages, such as
-- @\\PackageError{package}{message}{help}@, with their numbers of
-- arguments.  They produce no output, and may occur in inline contexts,
-- e.g. in a macro that reports a missing value.  Between paragraphs they
-- give a paragraph with no content, which is dropped.
messageCommands :: [(Text, Int)]
messageCommands =
  [ ("PackageError", 3), ("PackageWarning", 2)
  , ("PackageWarningNoLine", 2), ("PackageInfo", 2)
  , ("ClassError", 3), ("ClassWarning", 2)
  , ("ClassWarningNoLine", 2), ("ClassInfo", 2) ]

-- | Skip the arguments of a message command.
messageArgs :: PandocMonad m => Int -> LP m ()
messageArgs n = void $ count n braced

-- | Skip an argument of a box command, such as the width of
-- @\\resizebox@.
boxArg :: PandocMonad m => LP m ()
boxArg = void braced

-- | The contents of a box command such as @\\scalebox@ in an inline
-- context.  A box is set in horizontal mode, where a paragraph break
-- does nothing, so blank lines are read as spaces.  Contents that are
-- not inline, such as a @tikzpicture@, are skipped.
boxContents :: PandocMonad m => LP m Inlines
boxContents = boxInlines <|> (mempty <$ braced)

-- | The contents of a box command read as inlines, with blank lines
-- read as spaces.
boxInlines :: PandocMonad m => LP m Inlines
boxInlines = try (tokWith (inline <|> paragraphBreak))
  where paragraphBreak = space <$ try (newlineTok *> skipMany1 blankline)

-- | Parse the contents of a box command such as @\\resizebox@ as
-- blocks when they cannot be read as inlines, e.g. a table or a
-- @\\parbox@.  Contents that can be read as inlines are left to the
-- inline command, so that a box at the start of a paragraph does not
-- end the paragraph.
boxBlocks :: PandocMonad m => LP m Blocks
boxBlocks = try $ notFollowedBy (void boxInlines) *> blockGroup

blockCommands :: PandocMonad m => M.Map Text (LP m Blocks)
blockCommands = M.fromList $
   [ ("newcolumntype", packageDefinition "newcolumntype" $
        definitionArg *> skipopts *> definitionArg)
   ] ++
   [ (name, fontBlocks f)
   | (name, f) <- ("texttt", formatCode nullAttr) : ("underline", underline)
                  : textFontCommands ] ++
   [ (name, packageDefinition name tcolorboxDefinition)
   | name <- [ "newtcolorbox", "renewtcolorbox", "newtcbox", "renewtcbox"
             , "newtcblisting", "renewtcblisting"
             , "newtcbinputlisting", "renewtcbinputlisting" ]
   ] ++
   [ ("par", mempty <$ skipopts)
   , ("addtocounter", addtocounter)
   , ("parbox",  parbox)
   , ("vbox", notFollowedBy (void vboxInlines) *> hboxBlocks)
   , ("hbox", hboxBlocks)
   , ("mbox", hboxBlocks)
   , ("resizebox", boxArg *> boxArg *> boxBlocks)
   , ("scalebox", boxArg *> skipopts *> boxBlocks)
   , ("rotatebox", skipopts *> boxArg *> boxBlocks)
   , ("reflectbox", boxBlocks)
   , ("adjustbox", boxArg *> boxBlocks)
   , ("title", mempty <$ (skipopts *>
                             (grouped inline >>= addMeta "title")
                         <|> (grouped block >>= addMeta "title")))
   , ("subtitle", mempty <$ (skipopts *> tok >>= addMeta "subtitle"))
   , ("author", mempty <$ (skipopts *> authors))
   -- \and separates institutes, as in the aa and llncs classes:
   , ("institute", mempty <$ (skipopts *> andList "institute"))
   -- -- in letter class, temp. store address & sig as title, author
   -- \and may separate affiliations in an address, which may also
   -- hold block content such as several paragraphs:
   , ("address", mempty <$ (skipopts *>
        (tokWith (inline <|> (linebreak <$ controlSeq "and"))
           >>= addMeta "address")
        <|> (grouped block >>= addMeta "address")))
   , ("signature", mempty <$ (skipopts *> authors))
   , ("date", mempty <$ (skipopts *> (tok >>= addMeta "date")
                          <|> (grouped block >>= addMeta "date")))
   , ("newtheorem", newtheorem True)
   , ("newtheorem*", newtheorem False)
   , ("theoremstyle", theoremstyle)
   -- KOMA-Script metadata commands
   , ("extratitle", mempty <$ (skipopts *> tok >>= addMeta "extratitle"))
   , ("frontispiece", mempty <$ (skipopts *> tok >>= addMeta "frontispiece"))
   , ("titlehead", mempty <$ (skipopts *> tok >>= addMeta "titlehead"))
   , ("subject", mempty <$ (skipopts *> tok >>= addMeta "subject"))
   , ("publishers", mempty <$ (skipopts *> tok >>= addMeta "publishers"))
   , ("uppertitleback", mempty <$ (skipopts *> tok >>= addMeta "uppertitleback"))
   , ("lowertitleback", mempty <$ (skipopts *> tok >>= addMeta "lowertitleback"))
   , ("dedication", mempty <$ (skipopts *> tok >>= addMeta "dedication"))
   -- sectioning
   , ("part", section nullAttr (-1))
   , ("part*", section ("",["unnumbered"],[]) (-1))
   , ("chapter", section nullAttr 0)
   , ("chapter*", section ("",["unnumbered"],[]) 0)
   , ("section", section nullAttr 1)
   , ("section*", section ("",["unnumbered"],[]) 1)
   , ("subsection", section nullAttr 2)
   , ("subsection*", section ("",["unnumbered"],[]) 2)
   , ("subsubsection", section nullAttr 3)
   , ("subsubsection*", section ("",["unnumbered"],[]) 3)
   , ("paragraph", section nullAttr 4)
   , ("paragraph*", section ("",["unnumbered"],[]) 4)
   , ("subparagraph", section nullAttr 5)
   , ("subparagraph*", section ("",["unnumbered"],[]) 5)
   , ("minisec", section ("",["unnumbered","unlisted"],[]) 6) -- from KOMA
   -- beamer slides
   , ("frametitle", section nullAttr 3)
   , ("framesubtitle", section nullAttr 4)
   -- letters
   , ("opening", para . trimInlines <$> (skipopts *> tok))
   , ("closing", skipopts *> closing)
   -- memoir
   , ("plainbreak", braced >> pure horizontalRule)
   , ("plainbreak*", braced >> pure horizontalRule)
   , ("fancybreak", braced >> pure horizontalRule)
   , ("fancybreak*", braced >> pure horizontalRule)
   , ("plainfancybreak", braced >> braced >> braced >> pure horizontalRule)
   , ("plainfancybreak*", braced >> braced >> braced >> pure horizontalRule)
   , ("pfbreak", pure horizontalRule)
   , ("pfbreak*", pure horizontalRule)
   --
   , ("hrule", horizontalRule <$ ruleSpecs)
   , ("rule", rule)
   , ("item", looseItem)
   , ("documentclass", skipopts *> braced *> preamble)
   , ("centerline", skipopts *>
        ((divWith ("", ["center"], []) <$> hboxBlocks)
          <|> (para . trimInlines <$> tok)))
   , ("caption", mempty <$ setCaption block inline)
   , ("bibliography", mempty <$ (skipopts *> braced >>=
         addMeta "bibliography" . splitBibs . untokenize))
   , ("addbibresource", mempty <$ (skipopts *> braced >>=
         addMeta "bibliography" . splitBibs . untokenize))
   , ("endinput", mempty <$ skipSameFileToks)
   -- includes
   , ("lstinputlisting", inputListing)
   , ("inputminted", inputMinted)
   , ("graphicspath", graphicsPath)
   -- polyglossia
   , ("setdefaultlanguage", setDefaultLanguage)
   , ("setmainlanguage", setDefaultLanguage)
   -- hyperlink
   , ("hypertarget", hypertargetBlock)
   -- LaTeX colors
   , ("textcolor", coloredBlock "color")
   , ("colorbox", coloredBlock "background-color")
   -- csquotes
   , ("blockquote", blockquote False Nothing)
   , ("blockcquote", blockquote True Nothing)
   , ("foreignblockquote", braced >>= blockquote False . Just . untokenize)
   , ("foreignblockcquote", braced >>= blockquote True . Just . untokenize)
   , ("hyphenblockquote", braced >>= blockquote False . Just . untokenize)
   , ("hyphenblockcquote", braced >>= blockquote True . Just . untokenize)
   -- include
   , ("include", rawBlockOr "include" $ include "include")
   , ("input", rawBlockOr "input" $ include "input")
   , ("expandableinput", rawBlockOr "expandableinput" $ include "input")
   , ("subfile", rawBlockOr "subfile" doSubfile)
   , ("usepackage", rawBlockOr "usepackage" usepackage)
   -- LaTeX3 conveniences, parsed and ignored:
   , ("ExplSyntaxOn", pure mempty)
   , ("ExplSyntaxOff", pure mempty)
   , ("ShowCommand", mempty <$ withVerbatimMode (spaces *> anyControlSeq))
   , ("ShowEnvironment", mempty <$ braced)
   , ("DeclareKeys", mempty <$ (skipopts *> braced))
   , ("DeclareUnknownKeyHandler", mempty <$ (skipopts *> braced))
   , ("ProcessKeyOptions", mempty <$ skipopts)
   , ("SetKeys", mempty <$ (skipopts *> braced))
   -- LaTeX3 case changing
   , ("DeclareUppercaseExclusions", declareCaseExclusions "upper")
   , ("DeclareLowercaseExclusions", declareCaseExclusions "lower")
   , ("DeclareTitlecaseExclusions", declareCaseExclusions "title")
   , ("AddToNoCaseChangeList", mempty <$ braced)
   , ("DeclareCaseChangeEquivalent", mempty <$
        (withVerbatimMode (spaces *> anyControlSeq) *> braced))
   , ("DeclareUppercaseMapping", mempty <$ (skipopts *> braced *> braced))
   , ("DeclareLowercaseMapping", mempty <$ (skipopts *> braced *> braced))
   , ("DeclareTitlecaseMapping", mempty <$ (skipopts *> braced *> braced))
   -- epigraph package
   , ("epigraph", epigraph)
   -- alignment
   , ("raggedright", pure mempty)
   -- etoolbox
   , ("newtoggle", braced >>= newToggle)
   , ("toggletrue", braced >>= setToggle True)
   , ("togglefalse", braced >>= setToggle False)
   , ("iftoggle", try $ ifToggle >> block)
   ]

skipSameFileToks :: PandocMonad m => LP m ()
skipSameFileToks = do
    pos <- getPosition
    skipMany $ infile (sourceName pos)

environments :: PandocMonad m => M.Map Text (LP m Blocks)
environments = M.union (tableEnvironments block inline) $
   M.fromList
   [ ("document", env "document" blocks <* skipMany anyTok)
   , ("abstract", mempty <$ (env "abstract" blocks >>= addMeta "abstract"))
   , ("sloppypar", env "sloppypar" blocks)
   , ("letter", env "letter" letterContents)
   , ("minipage", divWith ("",["minipage"],[]) <$>
       env "minipage" (skipopts *> spaces *> optional braced *> spaces *> blocks))
   , ("adjustbox", divWith ("",["adjustbox"],[]) <$>
       env "adjustbox" (boxArg *> blocks))
   , ("figure", env "figure" figure')
   , ("figure*", env "figure*" figure')
   , ("subfigure", env "subfigure" $ skipopts *> tok *> figure')
   , ("center", divWith ("", ["center"], []) <$> env "center" blocks)
   , ("quote", blockQuote <$> env "quote" blocks)
   , ("quotation", blockQuote <$> env "quotation" blocks)
   , ("verse", blockQuote <$> env "verse" blocks)
   , ("itemize", bulletList <$> listenv "itemize" (many item))
   , ("description", definitionList <$> listenv "description" (many descItem))
   , ("enumerate", orderedList')
   , ("alltt", alltt <$> env "alltt" blocks)
   , ("code", guardEnabled Ext_literate_haskell *>
       (codeBlockWith ("",["haskell","literate"],[]) <$> verbEnv "code"))
   , ("comment", mempty <$ verbEnv "comment")
   , ("verbatim", codeBlock <$> verbEnv "verbatim")
   , ("Verbatim", fancyverbEnv "Verbatim")
   , ("BVerbatim", fancyverbEnv "BVerbatim")
   , ("lstlisting", do attr <- parseListingsOptions <$> option [] keyvals
                       codeBlockWith attr <$> verbEnv "lstlisting")
   , ("minted", minted)
   , ("obeylines", obeylines)
   , ("tikzpicture", rawVerbEnv "tikzpicture")
   , ("tikzcd", rawVerbEnv "tikzcd")
   , ("lilypond", rawVerbEnv "lilypond")
   , ("ly", rawVerbEnv "ly")
   -- amsthm
   , ("proof", proof blocks opt)
   -- other
   , ("CSLReferences", braced >> braced >> env "CSLReferences" blocks)
   , ("otherlanguage", env "otherlanguage" otherlanguageEnv)
   ]

otherlanguageEnv :: PandocMonad m => LP m Blocks
otherlanguageEnv = do
  skipopts
  babelLang <- untokenize <$> braced
  case babelLangToBCP47 babelLang of
    Just lang -> divWith ("", [], [("lang", renderLang lang)]) <$> blocks
    Nothing -> blocks

langEnvironment :: PandocMonad m => Text -> LP m Blocks
langEnvironment name =
  case babelLangToBCP47 name of
    Just lang ->
      env name (divWith ("", [], [("lang", renderLang lang)]) <$> blocks)
    Nothing -> mzero -- fall through to raw environment

filecontents :: PandocMonad m => LP m Blocks
filecontents = try $ do
  controlSeq "begin"
  name <- untokenize <$> braced
  guard $ name == "filecontents" || name == "filecontents*"
  skipopts
  fp <- untokenize <$> braced
  txt <- verbEnv name
  updateState $ \st ->
    st{ sFileContents = M.insert fp txt (sFileContents st) }
  return mempty

environment :: PandocMonad m => LP m Blocks
environment = try $ do
  controlSeq "begin"
  name <- untokenize <$> braced
  envMap <- envEnvironments <$> askEnv
  M.findWithDefault mzero name envMap <|>
    langEnvironment name <|>
    theoremEnvironment blocks inlines opt name <|>
    if M.member name (inlineEnvironments
                       :: M.Map Text (LP PandocPure Inlines))
       then mzero
       else try (rawEnv name) <|> rawVerbEnv name

rawEnv :: PandocMonad m => Text -> LP m Blocks
rawEnv name = do
  exts <- getOption readerExtensions
  let parseRaw = extensionEnabled Ext_raw_tex exts
  rawOptions <- mconcat <$> many rawopt
  let beginCommand = "\\begin{" <> name <> "}" <> rawOptions
  pos1 <- getPosition
  if parseRaw
     then do
       (_, raw) <- withRaw $ env name blocks
       return $ rawBlock "latex"
                 $ beginCommand <> untokenize raw
     else do
       bs <- env name blocks
       report $ SkippedContent beginCommand pos1
       pos2 <- getPosition
       report $ SkippedContent ("\\end{" <> name <> "}") pos2
       return $ divWith ("",[name],[]) bs

rawVerbEnv :: PandocMonad m => Text -> LP m Blocks
rawVerbEnv name = do
  pos <- getPosition
  (_, raw) <- withRaw $ withVerbatimMode body
  let raw' = "\\begin{" <> name <> "}" <> untokenize raw
  exts <- getOption readerExtensions
  let parseRaw = extensionEnabled Ext_raw_tex exts
  if parseRaw
     then return $ rawBlock "latex" raw'
     else do
       report $ SkippedContent raw' pos
       return mempty
 where
  -- Unlike verbatim, the environment may contain a nested environment
  -- of the same name (e.g. a tikzpicture in a tikz node), whose \end
  -- does not end the outer one.
  body = manyTill (void (begin_ name *> body) <|> void anyTok) (end_ name)

fancyverbEnv :: PandocMonad m => Text -> LP m Blocks
fancyverbEnv name = do
  options <- option [] keyvals
  let kvs = [ (if k == "firstnumber"
                  then "startFrom"
                  else k, v) | (k,v) <- options ]
  let classes = [ "numberLines" |
                  lookup "numbers" options == Just "left" ]
  let attr = ("",classes,kvs)
  codeBlockWith attr <$> verbEnv name

obeylines :: PandocMonad m => LP m Blocks
obeylines =
  para . fromList . removeLeadingTrailingBreaks .
   walk softBreakToHard . toList <$> env "obeylines" inlines
  where softBreakToHard SoftBreak = LineBreak
        softBreakToHard x         = x
        removeLeadingTrailingBreaks = reverse . dropWhile isLineBreak .
                                      reverse . dropWhile isLineBreak
        isLineBreak LineBreak = True
        isLineBreak _         = False

minted :: PandocMonad m => LP m Blocks
minted = do
  attr <- mintedAttr
  codeBlockWith attr <$> verbEnv "minted"

mintedAttr :: PandocMonad m => LP m Attr
mintedAttr = do
  options <- option [] keyvals
  lang <- untokenize <$> braced
  let kvs = [ (if k == "firstnumber"
                  then "startFrom"
                  else k, v) | (k,v) <- options ]
  let classes = [ lang | not (T.null lang) ] ++
                [ "numberLines" |
                  lookup "linenos" options == Just "true" ]
  return ("",classes,kvs)

inputMinted :: PandocMonad m => LP m Blocks
inputMinted = do
  pos <- getPosition
  attr <- mintedAttr
  f <- T.filter (/='"') . untokenize <$> braced
  mbCode <- readFileFromTexinputs (T.unpack f)
  rawcode <- case mbCode of
                  Just s -> return s
                  Nothing -> do
                    report $ CouldNotLoadIncludeFile f pos
                    return ""
  return $ B.codeBlockWith attr rawcode

letterContents :: PandocMonad m => LP m Blocks
letterContents = do
  bs <- blocks
  st <- getState
  -- add signature (author) and address (title)
  let addr = case lookupMeta "address" (sMeta st) of
                  Just (MetaBlocks [Plain xs]) ->
                     para $ trimInlines $ fromList xs
                  Just (MetaBlocks addrBlocks) -> fromList addrBlocks
                  _ -> mempty
  return $ addr <> bs -- sig added by \closing

figure' :: PandocMonad m => LP m Blocks
figure' = try $ do
  poshint <- option "" $ untokenize <$> bracketedToks
  sp
  resetCaption
  innerContent <- many $ try (Left <$> label) <|> (Right <$> block)
  let content = walk go $ mconcat $ snd $ partitionEithers innerContent
  st <- getState
  let caption' = fromMaybe B.emptyCaption $ sCaption st
  let mblabel  = sLastLabel st
  let kvs = [("latex-placement", poshint) | not (T.null poshint)]
  let ident = fromMaybe "" mblabel
  let attr  = (ident, [], kvs)
  case mblabel of
    Nothing   -> pure ()
    Just lab  -> do
      num <- getNextNumber sLastFigureNum
      setState
        st { sLastFigureNum = num
           , sLabels = M.insert lab [Str (renderDottedNum num)] (sLabels st)
           }
  return $ B.figureWith attr caption' content

  where
  -- Remove the `Image` caption b.c. it's on the `Figure`
  go (Para [Image attr [Str "image"] target]) = Plain [Image attr [] target]
  go x = x

coloredBlock :: PandocMonad m => Text -> LP m Blocks
coloredBlock stylename = try $ do
  skipopts
  color <- braced
  notFollowedBy (grouped inline)
  let constructor = divWith ("",[],[("style",stylename <> ": " <> untokenize color)])
  constructor <$> grouped block

graphicsPath :: PandocMonad m => LP m Blocks
graphicsPath = do
  ps <- map (T.unpack . untokenize) <$>
          (bgroup *> spaces *> manyTill (braced <* spaces) egroup)
  getResourcePath >>= setResourcePath . (<> ps)
  return mempty

splitBibs :: Text -> [Inlines]
splitBibs = map (str . T.pack . flip replaceExtension "bib" . T.unpack . trim) . splitTextBy (==',')

alltt :: Blocks -> Blocks
alltt = walk strToCode
  where strToCode (Str s)   = Code nullAttr s
        strToCode Space     = RawInline (Format "latex") "\\ "
        strToCode SoftBreak = LineBreak
        strToCode x         = x

parseListingsOptions :: [(Text, Text)] -> Attr
parseListingsOptions options =
  let kvs = [ (if k == "firstnumber"
                  then "startFrom"
                  else k, v) | (k,v) <- options ]
      classes = [ "numberLines" |
                  lookup "numbers" options == Just "left" ]
             ++ maybeToList (listingsLanguage options)
  in  (fromMaybe "" (lookup "label" options), classes, kvs)

inputListing :: PandocMonad m => LP m Blocks
inputListing = do
  pos <- getPosition
  options <- option [] keyvals
  f <- T.filter (/='"') . untokenize <$> braced
  mbCode <- readFileFromTexinputs (T.unpack f)
  codeLines <- case mbCode of
                      Just s -> return $ T.lines s
                      Nothing -> do
                        report $ CouldNotLoadIncludeFile f pos
                        return []
  let (ident,classes,kvs) = parseListingsOptions options
  let classes' =
        (case listingsLanguage options of
           Nothing -> (take 1 (languagesByExtension defaultSyntaxMap
                                (T.pack $ takeExtension $ T.unpack f)) <>)
           Just _  -> id) classes
  let firstline = fromMaybe 1 $ lookup "firstline" options >>= safeRead
  let lastline = fromMaybe (length codeLines) $
                       lookup "lastline" options >>= safeRead
  let codeContents = T.intercalate "\n" $ take (1 + lastline - firstline) $
                       drop (firstline - 1) codeLines
  return $ codeBlockWith (ident,classes',kvs) codeContents

-- lists

item :: PandocMonad m => LP m Blocks
item = void blocks *> controlSeq "item" *> skipopts *> blocks

descItem :: PandocMonad m => LP m (Inlines, [Blocks])
descItem = do
  optional spaces1
  controlSeq "item"
  ils <- opt
  bs <- blocks
  return (ils, [bs])

listenv :: PandocMonad m => Text -> LP m a -> LP m a
listenv name p = try $ do
  oldInListItem <- sInListItem `fmap` getState
  updateState $ \st -> st{ sInListItem = True }
  res <- env name p
  updateState $ \st -> st{ sInListItem = oldInListItem }
  return res

orderedList' :: PandocMonad m => LP m Blocks
orderedList' = try $ do
  spaces
  let markerSpec = do
        symbol '['
        ts <- untokenize <$> manyTill anyTok (symbol ']')
        case runParser anyOrderedListMarker def "option" ts of
             Right r -> return r
             Left _  -> do
               pos <- getPosition
               report $ SkippedContent ("[" <> ts <> "]") pos
               return (1, DefaultStyle, DefaultDelim)
  (_, style, delim) <- option (1, DefaultStyle, DefaultDelim) markerSpec
  spaces
  optional $ try $ controlSeq "setlength"
                   *> grouped (count 1 $ controlSeq "itemindent")
                   *> braced
  spaces
  start <- option 1 $ try $ do pos <- getPosition
                               controlSeq "setcounter"
                               ctr <- untokenize <$> braced
                               guard $ "enum" `T.isPrefixOf` ctr
                               guard $ T.all (`elem` ['i','v']) (T.drop 4 ctr)
                               num <- untokenize <$> braced
                               case safeRead num of
                                    Just i -> return (i + 1 :: Int)
                                    Nothing -> do
                                      report $ SkippedContent
                                        ("\\setcounter{" <> ctr <>
                                         "}{" <> num <> "}") pos
                                      return 1
  bs <- listenv "enumerate" (many item)
  return $ orderedListWith (start, style, delim) bs

block :: PandocMonad m => LP m Blocks
block = do
  Tok _ toktype _ <- peekTok
  res <- (case toktype of
            Newline           -> mempty <$ spaces1
            Spaces            -> mempty <$ spaces1
            Comment           -> mempty <$ spaces1
            Word              -> paragraph
            CtrlSeq "begin"   -> environment
            CtrlSeq _         -> macroDef (rawBlock "latex")
                               <|> blockCommand
            _                 -> mzero)
          <|> paragraph
          <|> (closedGroupAhead *> groupedBlocks)
          <|> unmatchedGroupDelimiter
  trace (T.take 60 $ tshow $ B.toList res)
  return res

blocks :: PandocMonad m => LP m Blocks
blocks = mconcat <$> many block

-- | A group read as blocks.  A group still open at @\\end{document}@
-- is closed there, as TeX does (with only a warning).
groupedBlocks :: PandocMonad m => LP m Blocks
groupedBlocks = try $ do
  bgroup
  mconcat <$> manyTill block (void egroup <|> endOfDocument)
 where
  endOfDocument = lookAhead (end_ "document") *> popGroupMacros
