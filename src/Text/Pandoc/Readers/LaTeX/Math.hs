{-# LANGUAGE OverloadedStrings #-}
module Text.Pandoc.Readers.LaTeX.Math
  ( withMathMode
  , dollarsMath
  , inlineEnvironments
  , inlineEnvironmentNames
  , inlineEnvironment
  , mathInline
  , mathDisplay
  , theoremstyle
  , theoremEnvironment
  , newtheorem
  , proof
  )
where
import Data.Maybe (fromMaybe, mapMaybe, listToMaybe)
import qualified Data.List as L
import Text.Pandoc.Walk (walk)
import Text.Pandoc.Builder as B
import qualified Data.Sequence as Seq
import Text.Pandoc.Readers.LaTeX.Parsing
import Text.Pandoc.TeX
import Text.Pandoc.Class
import Text.Pandoc.Shared (trimMath, trimr)
import Text.Pandoc.Parsing hiding (blankline, mathDisplay, mathInline,
                            optional, space, spaces, withRaw, (<|>))
import Control.Applicative ((<|>), optional)
import Control.Monad (guard, mzero)
import qualified Data.Map as M
import Data.Text (Text)

withMathMode :: PandocMonad m => LP m a -> LP m a
withMathMode p = do
  oldMathMode <- sMathMode <$> getState
  updateState $ \s -> s{ sMathMode = True }
  result <- p
  updateState $ \s -> s{ sMathMode = oldMathMode }
  return result

dollarsMath :: PandocMonad m => LP m Inlines
dollarsMath = do
  symbol '$'
  -- math mode starts here: a macro after the $ is expanded in math
  -- mode, so that e.g. \ifmmode in it is true
  withMathMode $ do
    display <- option False (True <$ symbol '$')
    (do contents <- try $ untokenize <$> pDollarsMath 0
        if display
           then mathDisplay contents <$ symbol '$'
           else return $ mathInline contents)
     <|> (guard display >> return (mathInline ""))

-- Int is number of embedded groupings: braces, or environments in
-- whose cells a $ starts or ends math of the cell's own (see
-- cellMathEnvironments), so that it does not end the outer math
pDollarsMath :: PandocMonad m => Int -> LP m [Tok]
pDollarsMath n = do
  tk@(Tok _ toktype t) <- anyTok
  case toktype of
       CtrlSeq name | name == "begin" || name == "end" -> do
         textMode <- option False $ try $ lookAhead $ do
           symbol '{'
           envName <- untokenize <$> manyTill anyTok (symbol '}')
           return $ envName `elem` cellMathEnvironments
         let n' | not textMode = n
                | name == "begin" = n + 1
                | otherwise = max 0 (n - 1)
         (tk :) <$> pDollarsMath n'
       Symbol | t == "$"
              , n == 0 -> return []
              | t == "\\" -> do
                  tk' <- anyTok
                  (tk :) . (tk' :) <$> pDollarsMath n
              | t == "{" -> (tk :) <$> pDollarsMath (n+1)
              | t == "}" ->
                if n > 0
                then (tk :) <$> pDollarsMath (n-1)
                else mzero
       _ -> (tk :) <$> pDollarsMath n

-- | Environments in math whose cells may contain a $: those set in
-- text mode, such as a tabular, and those whose cells TeX sets as math
-- of their own, such as an array, where a $ in a cell switches to
-- text.  In others, such as aligned or split, a $ is an error.
cellMathEnvironments :: [Text]
cellMathEnvironments =
  [ "tabular", "tabular*", "tabularx", "tabulary", "minipage"
  , "array", "subarray", "cases", "gathered"
  , "matrix", "pmatrix", "bmatrix", "Bmatrix", "vmatrix", "Vmatrix"
  , "smallmatrix" ]

mathDisplay :: Text -> Inlines
mathDisplay = displayMath . trimMath

mathInline :: Text -> Inlines
mathInline = math . trimMath

mathEnvWith :: PandocMonad m
            => (Inlines -> a) -> Maybe Text -> Text -> LP m a
mathEnvWith f innerEnv name = f . mathDisplay . inner <$> mathEnv name
   where inner x = case innerEnv of
                        Nothing -> x
                        Just y  -> "\\begin{" <> y <> "}\n" <> x <>
                                   "\n\\end{" <> y <> "}"

mathEnv :: PandocMonad m => Text -> LP m Text
mathEnv name = withMathMode $ do
  optional blankline
  res <- manyTill anyTok (end_ name)
  return $ trimr $ untokenize res

inlineEnvironment :: PandocMonad m => LP m Inlines
inlineEnvironment = try $ do
  controlSeq "begin"
  name <- untokenize <$> braced
  M.findWithDefault mzero name inlineEnvironments

inlineEnvironmentNames :: [Text]
inlineEnvironmentNames =
  M.keys (inlineEnvironments :: M.Map Text (LP PandocPure Inlines))

inlineEnvironments :: PandocMonad m => M.Map Text (LP m Inlines)
inlineEnvironments = M.fromList [
    ("displaymath", mathEnvWith id Nothing "displaymath")
  , ("math", math <$> mathEnv "math")
  , ("equation", mathEnvWith id (Just "equation") "equation")
  , ("equation*", mathEnvWith id (Just "equation*") "equation*")
  , ("gather", mathEnvWith id (Just "gather") "gather")
  , ("gather*", mathEnvWith id (Just "gather*") "gather*")
  , ("multline", mathEnvWith id (Just "multline") "multline")
  , ("multline*", mathEnvWith id (Just "multline*") "multline*")
  , ("eqnarray", mathEnvWith id (Just "eqnarray") "eqnarray")
  , ("eqnarray*", mathEnvWith id (Just "eqnarray*") "eqnarray*")
  , ("align", mathEnvWith id (Just "align") "align")
  , ("align*", mathEnvWith id (Just "align*") "align*")
  , ("alignat", mathEnvWith id (Just "alignat") "alignat")
  , ("alignat*", mathEnvWith id (Just "alignat*") "alignat*")
  , ("flalign", mathEnvWith id (Just "flalign") "flalign")
  , ("flalign*", mathEnvWith id (Just "flalign*") "flalign*")
  -- the following are not yet handled by texmath, so we use substitutes:
  , ("dmath", mathEnvWith id Nothing "dmath")
  , ("dmath*", mathEnvWith id Nothing "dmath*")
  , ("dgroup", mathEnvWith id (Just "aligned") "dgroup")
  , ("dgroup*", mathEnvWith id (Just "aligned") "dgroup*")
  , ("darray", mathEnvWith id (Just "aligned") "darray")
  , ("darray*", mathEnvWith id (Just "aligned") "darray*")
  , ("subequations", mathEnvWith id Nothing "subequations")
  ]

theoremstyle :: PandocMonad m => LP m Blocks
theoremstyle = do
  stylename <- untokenize <$> braced
  let mbstyle = case stylename of
                  "plain"      -> Just PlainStyle
                  "definition" -> Just DefinitionStyle
                  "remark"     -> Just RemarkStyle
                  _            -> Nothing
  case mbstyle of
    Nothing  -> return ()
    Just sty -> updateState $ \s -> s{ sLastTheoremStyle = sty }
  return mempty

newtheorem :: PandocMonad m => LP m Blocks
newtheorem = do
  number <- option True (False <$ symbol '*')
  name <- untokenize <$> braced
  series <- option Nothing $ Just . untokenize <$> bracketedToks
  sp
  showName <- braced <|> ((:[]) <$> anyTok)
  syncTo <- option Nothing $ Just . untokenize <$> bracketedToks
  sty <- sLastTheoremStyle <$> getState
  let spec = TheoremSpec { theoremName = showName
                         , theoremStyle = sty
                         , theoremSeries = series
                         , theoremSyncTo = syncTo
                         , theoremNumber = number
                         , theoremLastNum = DottedNum [0] }
  tmap <- sTheoremMap <$> getState
  updateState $ \s -> s{ sTheoremMap =
                            M.insert name spec tmap }
  return mempty

extractLabelFromBlock :: Block -> Maybe Text
extractLabelFromBlock (Para inlines) = extractLabel Nothing inlines
  where
    extractLabel = L.foldl' go
    go :: Maybe Text -> Inline -> Maybe Text
    go (Just t) _ = Just t
    go Nothing (Span (_, _, attrs) _) = lookup "label" attrs
    go Nothing _ = Nothing
extractLabelFromBlock _ = Nothing

theoremEnvironment :: PandocMonad m
                   => LP m Blocks
                   -> LP m Inlines
                   -> LP m Inlines
                   -> Text
                   -> LP m Blocks
theoremEnvironment blocks inlines opt name = do
  resetCaption
  tmap <- sTheoremMap <$> getState
  case M.lookup name tmap of
    Nothing -> mzero
    Just tspec -> do
       optTitle <- option mempty $ (\x -> space <> "(" <> x <> ")") <$> opt
       bs <- env name blocks
       let mblabel = listToMaybe $ mapMaybe extractLabelFromBlock (toList bs)

       number <-
         if theoremNumber tspec
            then do
               let name' = fromMaybe name $ theoremSeries tspec
               num <- getNextNumber
                   (maybe (DottedNum [0]) theoremLastNum .
                    M.lookup name' . sTheoremMap)
               updateState $ \s ->
                 s{ sTheoremMap =
                       M.adjust
                       (\spec -> spec{ theoremLastNum = num })
                       name'
                       (sTheoremMap s)
                  }

               case mblabel of
                 Just ident ->
                   updateState $ \s ->
                     s{ sLabels = M.insert ident
                         (B.toList $ str (renderDottedNum num)) (sLabels s) }
                 Nothing -> return ()
               return $ space <> B.text (renderDottedNum num)
            else return mempty
       let titleEmph = case theoremStyle tspec of
                         PlainStyle      -> B.strong
                         DefinitionStyle -> B.strong
                         RemarkStyle     -> B.emph
       tname <- parseFromToks inlines (theoremName tspec)
       let title = titleEmph (tname <> number)
                      <> optTitle <> "." <> space
       return $ divWith (fromMaybe "" mblabel, [name], [])
              $ addTitle title
              $ maybe id removeLabel mblabel
              $ case theoremStyle tspec of
                  PlainStyle -> walk italicize bs
                  _          -> bs


proof :: PandocMonad m => LP m Blocks -> LP m Inlines -> LP m Blocks
proof blocks opt = do
  title <- option (B.text "Proof") opt
  bs <- env "proof" blocks
  return $
    B.divWith ("", ["proof"], []) $
      addQed $ addTitle (B.emph (title <> ".")) bs

addTitle :: Inlines -> Blocks -> Blocks
addTitle ils bs =
  case B.toList bs of
    (Para xs : rest)
      -> B.fromList (Para (B.toList ils ++ (Space : xs)) : rest)
    _ -> B.para ils <> bs

addQed :: Blocks -> Blocks
addQed bs =
  case Seq.viewr (B.unMany bs) of
    s Seq.:> Para ils
      -> B.Many (s Seq.|> Para (ils ++ B.toList qedSign))
    _ -> bs <> B.para qedSign
 where
  qedSign = B.str "\xa0\x25FB"

italicize :: Block -> Block
italicize x@(Para [Image{}])  = x -- see #6925
italicize x@(Plain [Image{}]) = x -- ditto
italicize (Para ils) = Para [Emph ils]
italicize (Plain ils) = Plain [Emph ils]
italicize x = x
