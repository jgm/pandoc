{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Writers.Roff
   Copyright   : Copyright (C) 2007-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Common functions for roff writers (man, ms).
-}

module Text.Pandoc.Writers.Roff (
      WriterState(..)
    , defaultWriterState
    , MS
    , Note
    , EscapeMode(..)
    , escapeString
    , withFontFeature
    , TblEntry(..)
    , tblGrids
    , tblFormatLines
    ) where
import Data.Char (ord, isAscii)
import Control.Monad.State.Strict
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.String
import Data.Maybe (fromMaybe)
import Text.Pandoc.Class.PandocMonad (PandocMonad)
import Text.Pandoc.Definition
import Text.DocLayout
import Text.Printf (printf)
import Text.Pandoc.RoffChar (standardEscapes, characterCodes)
import qualified Text.Pandoc.Writers.AnnotatedTable as Ann

data WriterState = WriterState { stHasInlineMath :: Bool
                               , stFirstPara     :: Bool
                               , stNotes         :: [Note]
                               , stSmallCaps     :: Bool
                               , stHighlighting  :: Bool
                               , stInHeader      :: Bool
                               , stFontFeatures  :: Map.Map Char Bool
                               , stHasTables     :: Bool
                               }

defaultWriterState :: WriterState
defaultWriterState = WriterState{ stHasInlineMath = False
                                , stFirstPara     = True
                                , stNotes         = []
                                , stSmallCaps     = False
                                , stHighlighting  = False
                                , stInHeader      = False
                                , stFontFeatures  = Map.fromList [
                                                       ('I',False)
                                                     , ('B',False)
                                                     , ('C',False)
                                                     , ('V',False)
                                                     ]
                                , stHasTables     = False
                                }

type Note = [Block]

type MS = StateT WriterState

data EscapeMode = AllowUTF8        -- ^ use preferred man escapes
                | AsciiOnly        -- ^ escape everything
                deriving Show

essentialEscapes :: Map.Map Char Text
essentialEscapes = Map.fromList standardEscapes

-- | Escape special characters for roff. If the first parameter is
-- True, escape @-@ as @\-@, as required by current versions of groff man;
-- otherwise leave it unescaped, as neededfor ms.
escapeString :: Bool -> EscapeMode -> Text -> Text
escapeString escapeHyphen e = Text.concat . escapeString' e . Text.unpack
  where
    escapeString' _ [] = []
    escapeString' escapeMode ('\n':'.':xs) =
      "\n\\&." : escapeString' escapeMode xs
    -- see #10533; we need to escape hyphens as \- in man but not in ms:
    escapeString' escapeMode ('-':xs) | escapeHyphen =
      "\\-" : escapeString' escapeMode xs
    escapeString' escapeMode (x:xs) =
      case Map.lookup x essentialEscapes of
        Just s  -> s : escapeString' escapeMode xs
        Nothing
          | isAscii x -> Text.singleton x : escapeString' escapeMode xs
          | otherwise ->
              (case escapeMode of
                AllowUTF8 -> Text.singleton x
                AsciiOnly ->
                   case Map.lookup x characterCodeMap of
                      Just t
                        | Text.length t == 2 -> "\\(" <> t -- see #10716
                        | otherwise -> "\\C'" <> t <> "'"
                      Nothing ->
                        "\\C'" <> Text.pack (printf "u%04X" (ord x)) <> "'")
               : escapeString' escapeMode xs

characterCodeMap :: Map.Map Char Text
characterCodeMap = Map.fromList characterCodes

fontChange :: (HasChars a, IsString a, PandocMonad m) => MS m (Doc a)
fontChange = do
  features <- gets stFontFeatures
  inHeader <- gets stInHeader
  let filling = ['C' | fromMaybe False $ Map.lookup 'C' features] ++
                ['V' | fromMaybe False $ Map.lookup 'V' features] ++
                ['B' | inHeader ||
                       fromMaybe False (Map.lookup 'B' features)] ++
                ['I' | fromMaybe False $ Map.lookup 'I' features]
  return $
    case filling of
      [] -> text "\\f[R]"
      -- see #9020. C is not a font, use CR.
      ['C'] -> text "\\f[CR]"
      _ -> text $ "\\f[" ++ filling ++ "]"

withFontFeature :: (HasChars a, IsString a, PandocMonad m)
                => Char -> MS m (Doc a) -> MS m (Doc a)
withFontFeature c action = do
  modify $ \st -> st{ stFontFeatures = Map.adjust not c $ stFontFeatures st }
  begin <- fontChange
  d <- action
  modify $ \st -> st{ stFontFeatures = Map.adjust not c $ stFontFeatures st }
  end <- fontChange
  return $ begin <> d <> end

-- | An entry in a row of a tbl table.
data TblEntry = TblCell [Block] -- ^ a cell starts here
              | TblHSpan        -- ^ spanned by a cell to the left
              | TblVSpan        -- ^ spanned by a cell above
              | TblEmpty        -- ^ no cell

-- | Lay out the header rows and the other rows of a table on grids,
-- taking row and column spans into account.  A header with only
-- empty cells is omitted.
tblGrids :: Attr -> Caption -> [ColSpec] -> TableHead -> [TableBody]
         -> TableFoot -> ([[TblEntry]], [[TblEntry]])
tblGrids attr capt specs thead tbodies tfoot = (headerGrid, bodyGrid)
  where
    Ann.Table _ _ _ (Ann.TableHead _ headRows) bodies
              (Ann.TableFoot _ footRows) =
      Ann.toTable attr capt specs thead tbodies tfoot
    headerCells (Ann.HeaderRow _ _ cs) = cs
    bodyCells (Ann.BodyRow _ _ rh rb) = rh <> rb
    headers = map headerCells headRows
    rows = concatMap (\(Ann.TableBody _ _ ih rs) ->
                        map headerCells ih <> map bodyCells rs) bodies
           <> map headerCells footRows
    isEmptyCell (Ann.Cell _ _ (Cell _ _ _ _ bs)) = null bs
    headerGrid = if all (all isEmptyCell) headers
                    then []
                    else tableGrid (length specs) headers
    bodyGrid = tableGrid (length specs) rows

-- | Lay out rows of cells on a grid with the given number of columns,
-- taking row and column spans into account.
tableGrid :: Int -> [[Ann.Cell]] -> [[TblEntry]]
tableGrid numcols rows =
  [ [ Map.findWithDefault TblEmpty (r, c) grid | c <- [0 .. numcols - 1] ]
  | r <- [0 .. length rows - 1] ]
  where
    -- Map.unions is left-biased, so earlier cells take precedence:
    grid = Map.unions
      [ Map.fromList [ ((r + dr, c + dc), entry dr dc)
                     | dr <- [0 .. rs - 1], dc <- [0 .. cs - 1] ]
      | (r, row) <- zip [0 :: Int ..] rows
      , Ann.Cell _ (Ann.ColNumber c) (Cell _ _ (RowSpan rs) (ColSpan cs) bs)
          <- row
      , let entry 0 0 = TblCell bs
            entry 0 _ = TblHSpan
            entry _ 0 = TblVSpan
            entry _ _ = TblHSpan ]

-- | The format lines of a tbl table, given the key letter and
-- modifiers for each column (e.g. @("l", "w(5n)")@), and the header
-- and body grids.  Header cells are bold.
tblFormatLines :: [(Text, Text)] -> [[TblEntry]] -> [[TblEntry]] -> [Text]
tblFormatLines colformats headerGrid bodyGrid =
  -- Since the last format line applies to all remaining rows, we
  -- can omit trailing lines that are the same as the one before;
  -- in particular, a table without spans or header needs only one
  -- line:
  case dropRepeats (reverse (map (formatLine True) headerGrid <>
                             map (formatLine False) bodyGrid)) of
    []     -> [Text.unwords (map (formatCol False) colformats) <> "."]
    (l:ls) -> reverse ((l <> ".") : ls)
  where
    -- tbl uses one format line per row, the last applying to all
    -- remaining rows; a row in which a cell starts uses the column
    -- format, a column spanned from the left 's', and from above '^':
    formatLine isHeader =
      Text.unwords . zipWith (formatEntry isHeader) colformats
    formatEntry isHeader f TblCell{} = formatCol isHeader f
    formatEntry isHeader f TblEmpty  = formatCol isHeader f
    formatEntry _ _ TblHSpan         = "s"
    formatEntry _ _ TblVSpan         = "^"
    formatCol isHeader (key, mods) =
      key <> (if isHeader then "b" else "") <> mods
    dropRepeats (x:y:zs) | x == y = dropRepeats (y:zs)
    dropRepeats zs = zs
