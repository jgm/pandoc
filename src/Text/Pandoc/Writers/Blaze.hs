{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Writers.Blaze
   Copyright   : Copyright (C) 2021-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Render blaze-html Html to DocLayout document (so it can be wrapped).
-}
module Text.Pandoc.Writers.Blaze ( layoutMarkup )
where
import Text.Blaze
import qualified Data.ByteString as S
import Data.List (isInfixOf)
import Data.Text.Encoding (decodeUtf8)
import qualified Data.Text as T
import Data.Text (Text)
import Text.DocLayout hiding (Text, Empty)
import qualified Text.DocLayout as DL
import Text.Blaze.Internal (ChoiceString(..), getText, MarkupM(..))

layoutMarkup :: Markup -> Doc T.Text
layoutMarkup = go True mempty
  where
    go :: Bool -> Doc T.Text -> MarkupM b -> Doc T.Text
    go wrap attrs (Parent _ open close content) =
      let open' = getText open
       in Concat (if isEmpty attrs
              then literal (open' <> ">")
              else literal open' <> attrs <> gt)
            $ Concat (case open' of
                  "<code" -> go False mempty content
                  t | t == "<pre" ||
                      t == "<style" ||
                      t == "<script" ||
                      t == "<textarea" -> flush $ go False mempty content
                    | otherwise -> go wrap mempty content)
            (literal (getText close))
    go wrap attrs (CustomParent tag content) =
        lt
            <> fromChoiceString wrap tag
            <> attrs
            <> gt
            <> go wrap mempty content
            <> ltSlash
            <> fromChoiceString wrap tag
            <> gt
    go _wrap attrs (Leaf _ begin end _) =
        literal (getText begin)
            <> attrs
            <> literal (getText end)
    go wrap attrs (CustomLeaf tag close _) =
        lt
            <> fromChoiceString wrap tag
            <> attrs
            <> (if close then literal " />" else gt)
    go wrap attrs (AddAttribute rawkey _ value h) =
        go wrap
          (space' wrap
            <> literal (getText rawkey)
            <> equalsQuote
            <> fromChoiceString False value
            <> quote
            <> attrs) h
    go wrap attrs (AddCustomAttribute key value h) =
        go wrap
          (space' wrap
            <> fromChoiceString wrap key
            <> equalsQuote
            <> fromChoiceString False value
            <> quote
            <> attrs) h
    go wrap _ (Content content _) = fromChoiceString wrap content
    go wrap _ (Comment comment _) =
        literal "<!--"
            <> space' wrap
            <> fromChoiceString False comment
            <> space' wrap
            <> "-->"
    go wrap attrs (Append h1 h2) = Concat (go wrap attrs h1) (go wrap attrs h2)
    go _ _ (Empty _) = mempty
    space' wrap = if wrap then space else literal " "

lt, gt, ltSlash, equalsQuote, quote :: Doc Text
lt = literal "<"
gt = literal ">"
ltSlash = literal "</"
equalsQuote = literal "=\""
quote = literal "\""


fromChoiceString :: Bool                  -- ^ Allow wrapping
                 -> ChoiceString          -- ^ String to render
                 -> Doc Text              -- ^ Resulting builder
fromChoiceString wrap (Static s)     = withWrap wrap $ getText s
fromChoiceString wrap (String s)     = withWrap wrap $
                                         escapeMarkupEntities $ T.pack s
fromChoiceString wrap (Text s)       = withWrap wrap $ escapeMarkupEntities s
fromChoiceString wrap (ByteString s) = withWrap wrap $ decodeUtf8 s
fromChoiceString _wrap (PreEscaped x) = -- don't wrap!
  case x of
    String s -> literal $ T.pack s
    Text   s -> literal s
    s        -> fromChoiceString False s
fromChoiceString wrap (External x) = case x of
    -- Check that the sequence "</" is *not* in the external data.
    String s     -> if "</" `isInfixOf` s then mempty else withWrap wrap (T.pack s)
    Text   s     -> if "</" `T.isInfixOf` s then mempty else withWrap wrap s
    ByteString s -> if "</" `S.isInfixOf` s then mempty else withWrap wrap (decodeUtf8 s)
    s            -> fromChoiceString wrap s
fromChoiceString wrap (AppendChoiceString x y) =
    fromChoiceString wrap x <> fromChoiceString wrap y
fromChoiceString _ EmptyChoiceString = mempty

withWrap :: Bool -> Text -> Doc Text
withWrap wrap
  | wrap = mconcat . toChunks
  | otherwise = literal

toChunks :: Text -> [Doc Text]
toChunks t = case T.uncons t of
  Nothing -> []
  Just (' ', _) ->
    let (sp, rest) = T.span (== ' ') t
     in (if T.length sp == 1 then space else literal sp) : toChunks rest
  Just ('\n', _) ->
    let (nl, rest) = T.span (== '\n') t
     in (if T.length nl == 1 then cr else literal nl) : toChunks rest
  Just _ ->
    let (w, rest) = T.break (\c -> c == ' ' || c == '\n') t
        wd = if T.all (\c -> c >= ' ' && c <= '~') w
                then T.length w
                else realLength w
     in DL.Text wd w : toChunks rest


-- | Escape predefined XML entities in a text value
--
escapeMarkupEntities :: Text     -- ^ Text to escape
                     -> Text -- ^ Resulting Doc
escapeMarkupEntities t
  | T.any needsEscape t = T.concat (go t)
  | otherwise = t
  where
    needsEscape c = c == '<' || c == '>' || c == '&' || c == '"' || c == '\''
    go s = case T.break needsEscape s of
             (a, b) -> case T.uncons b of
                         Nothing -> [a]
                         Just (c, rest) -> a : escape c : go rest
    escape :: Char -> Text
    escape '<'  = "&lt;"
    escape '>'  = "&gt;"
    escape '&'  = "&amp;"
    escape '"'  = "&quot;"
    escape '\'' = "&#39;"
    escape x    = T.singleton x
