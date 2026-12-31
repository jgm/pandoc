{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Conversion of legacy Word 97–2003 binary (@.doc@) files to 'Pandoc'
document.  See [MS-DOC] for the file format.

Older formats are also read: Word 6.0 and Word 95, which differ mainly in
the layout of the FIB, 8-bit text, 1-byte sprms, and autonumbering (ANLD)
instead of list tables; and, with less formatting, Word for Windows 1.x
and 2.0, which are not compound files and whose stylesheets (including
character formatting from styles) are not read.  Their structures are
normalized to the Word 97 ones as they are read ("Text.Pandoc.Readers.Doc.Fib",
"Text.Pandoc.Readers.Doc.Sprm").  Word for DOS files, which have a
different structure, are read by "Text.Pandoc.Readers.Doc.Dos", and Word
for Macintosh 4 and 5 files by "Text.Pandoc.Readers.Doc.Mac".

The file is converted to the intermediate representation used by the
docx reader ("Text.Pandoc.Readers.Docx.Parse"), which is then converted
to Pandoc by 'docxToOutput', so that @.doc@ and @.docx@ files are
handled the same way.
-}
module Text.Pandoc.Readers.Doc ( readDoc ) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, guard, replicateM, when)
import Control.Monad.Except (throwError)
import Crypto.Hash (SHA1 (..), hashWith)
import Data.Binary.Get
import Data.Bits (shiftR, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, isDigit, ord, toLower, toUpper)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as L
import Data.List (mapAccumL, zip4)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import System.FilePath (hasExtension, takeDirectory, (</>))
import Text.Pandoc.Builder (setMeta, text)
import Text.Pandoc.Class.PandocMonad (PandocMonad (fileExists, readFileStrict),
                                      getInputFiles, getResourcePath, report)
import Text.Pandoc.Definition (Pandoc (..))
import Text.Pandoc.Error (PandocError (..))
import Text.Pandoc.Logging (LogMessage (CouldNotFetchResource,
                                        UnsupportedCodePage))
import Text.Pandoc.Options (ReaderOptions)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.CFB
import Text.Pandoc.Readers.Doc.Dos
import Text.Pandoc.Readers.Doc.Fib
import Text.Pandoc.Readers.Doc.Fkp
import Text.Pandoc.Readers.Doc.Lists
import Text.Pandoc.Readers.Doc.Mac
import Text.Pandoc.Readers.Doc.Pieces
import Text.Pandoc.Readers.Doc.Picture
import Text.Pandoc.Readers.Doc.Props
import Text.Pandoc.Readers.Docx.Output (docxToOutput)
import Text.Pandoc.Readers.Docx.Fields (parseFieldInfo)
import Text.Pandoc.Readers.Docx.Symbols (Font, symbolMap, textToFont)
import Text.Pandoc.Readers.Docx.Parse
import Text.Pandoc.Readers.Docx.Parse.Styles

-- | Read a legacy Word (@.doc@) file into a 'Pandoc' document.
readDoc :: PandocMonad m => ReaderOptions -> BL.ByteString -> m Pandoc
readDoc opts bs
  | isDosWord strict = do
      dos <- orThrow (readDosDoc strict) >>= addStyleSheet
      when (dosCodePage dos `notElem` [0, 437, 850]) $
        report $ UnsupportedCodePage (dosCodePage dos)
      addSummary (dosTitle dos) (dosAuthor dos)
        <$> toPandoc (rangeToBodyParts (dosEnv dos) (0, dosCcpText dos))
  | isMacWord strict = do
      mac <- orThrow (readMacDoc strict)
      addSummary (macTitle mac) (macAuthor mac)
        <$> toPandoc (rangeToBodyParts (macEnv strict mac) (0, macCcpText mac))
  | otherwise = orThrow (parseDoc strict) >>= toPandoc
  where
    strict = BL.toStrict bs
    addSummary title author = addField "title" title . addField "author" author
    addField _ "" = id
    addField name val = setMeta name (text val)
    orThrow = either (throwError . PandocParseError . ("doc: " <>)) return
    toPandoc parts = uncurry Pandoc <$>
      docxToOutput opts (Docx (Document mempty (Body parts)))

-- | Add the styles from a Word for DOS document's style sheet, if it is in
-- the directory of an input file or in the resource path.  The document
-- gives a path on the original computer, of which we only use the file
-- name.  This may differ in case from the actual name, as DOS names are
-- case-insensitive.
addStyleSheet :: PandocMonad m => DosDoc -> m DosDoc
addStyleSheet dos
  | T.null (dosStyleSheet dos) = return dos
  | otherwise = do
      inputDirs <- map takeDirectory <$> getInputFiles
      resourcePath <- getResourcePath
      let name = T.unpack (dosStyleSheet dos)
          file = if hasExtension name then name else name <> ".STY"
          candidates = [ dir </> f | dir <- L.nub (inputDirs ++ resourcePath)
                                   , f <- L.nub [ file, map toLower file
                                                , map toUpper file ] ]
      found <- filterM fileExists candidates
      case found of
        [] -> do
          when (dosNeedsStyles dos) $
            couldNotUse file "formatting from styles will be missing"
          return dos
        fp : _ -> do
          contents <- readFileStrict fp
          case readDosStyleSheet (dosCodePage dos) contents of
            Right styles -> return dos{ dosStyles = styles }
            Left err -> dos <$ couldNotUse fp err
  where
    couldNotUse fp = report . CouldNotFetchResource (T.pack fp)

-- | Everything needed to interpret the main document text.
data DocEnv = DocEnv
  { envWordDoc :: B.ByteString
  , envVersion :: WordVersion
  , envCharset :: Charset       -- ^ character set of 8-bit text
  , envData    :: B.ByteString  -- ^ the Data stream (pictures), if any
  , envDrawings :: Drawings     -- ^ pictures for floating shapes
  , envShapes  :: IM.IntMap (Int, Int, Int)
    -- ^ floating shapes: CP of anchor -> shape id, width, height (twips)
  , envTextboxes :: IM.IntMap (Int, Int)
    -- ^ text boxes: shape id -> CP range of the text
  , envFonts   :: IM.IntMap Text  -- ^ font names, by index (SttbfFfn)
  , envTextWidth :: Int          -- ^ width of the text area, twips
  , envNested  :: Bool
    -- ^ converting a note, comment, or text box, in which references to
    -- other notes, comments, and text boxes are not followed (they are
    -- only valid in the main document; following them in corrupt files
    -- could recurse forever)
  , envClx     :: Clx
  , envStyles  :: Stylesheet
  , envChpx    :: FcRuns ChpxRun
  , envPapx    :: FcRuns PapxRun
  , envLists   :: Lists
  , envNotes   :: IM.IntMap (NoteKind, (Int, Int))
    -- ^ note references: CP of reference -> kind and CP range of the text
  , envEvents  :: IM.IntMap [Tok]
    -- ^ tokens to insert before the character at a CP (bookmarks etc.)
  , envComments :: IM.IntMap (Text, Maybe Text, (Int, Int))
    -- ^ comments by index: author, date, CP range of the text
  , envRMarkAuthors :: [Text]
    -- ^ authors of revisions
  }

data NoteKind = FootnoteKind | EndnoteKind
  deriving (Show, Eq)

parseDoc :: B.ByteString -> Either Text [BodyPart]
parseDoc strict = do
  checkOldFormats strict
  -- Word for Windows 1.x and 2.0 files are not compound files; Word 6
  -- and 95 files have everything in the WordDocument stream; Word 97
  -- files have separate table and data streams.
  (wordDoc, table, dataStream, fib) <-
    if isWord2 strict
       then do fib <- readOldFib strict
               return (strict, strict, strict, fib)
       else do
         cfb <- readCFB strict
         wordDoc <- getStream cfb "WordDocument"
         fib <- readFib wordDoc
         if fibVersion fib == Word8
            then do
              table <- getStream cfb (if fibTable1 fib then "1Table" else "0Table")
              let dataStream = either (const B.empty) id (getStream cfb "Data")
              return (wordDoc, table, dataStream, fib)
            else return (wordDoc, wordDoc, wordDoc, fib)
  when (fibEncrypted fib) $ Left "encrypted documents are not supported"
  let version = fibVersion fib
  clx <- readPieces fib table
  styles <- readStylesheet fib table (fcLcb fib FcStshf)
  let env = DocEnv { envWordDoc = wordDoc
                   , envVersion = version
                   , envCharset = textCharset fib
                   , envData = dataStream
                   , envDrawings = readDrawings table wordDoc
                                     (fcLcb fib FcDggInfo)
                   , envShapes = readShapeAnchors table
                                   (fcLcb fib FcPlcSpaMom)
                   , envTextboxes = readTextboxes table
                       (fibCcpText fib + fibCcpFtn fib + fibCcpHdd fib +
                        fibCcpMcr fib + fibCcpAtn fib + fibCcpEdn fib)
                       (fcLcb fib FcPlcftxbxTxt)
                   , envFonts = readFonts version table (fcLcb fib FcSttbfFfn)
                   , envTextWidth = readTextWidth version wordDoc table
                                      (fcLcb fib FcPlcfSed)
                   , envNested = False
                   , envClx = clx
                   , envStyles = styles
                   , envChpx = readChpxRuns fib wordDoc table
                   , envPapx = readPapxRuns fib wordDoc table
                   , envLists = readLists table (fcLcb fib FcPlfLst)
                                  (fcLcb fib FcPlfLfo)
                   , envNotes = IM.union
                       (readNotes table FootnoteKind (fibCcpText fib)
                          (fcLcb fib FcPlcffndRef) (fcLcb fib FcPlcffndTxt))
                       (readNotes table EndnoteKind
                          (fibCcpText fib + fibCcpFtn fib + fibCcpHdd fib +
                           fibCcpMcr fib + fibCcpAtn fib)
                          (fcLcb fib FcPlcfendRef) (fcLcb fib FcPlcfendTxt))
                   , envEvents = IM.fromListWith (flip (++))
                       (readBookmarks decodeName table (fcLcb fib FcSttbfBkmk)
                          (fcLcb fib FcPlcfBkf) ++ commentEvents)
                   , envComments = comments
                   , envRMarkAuthors = map fst
                       (readSttb decodeName table (fcLcb fib FcSttbfRMark)) }
      decodeName = decodeCharset (tableCharset fib)
      (comments, commentEvents) = readComments table fib
  return $ rangeToBodyParts env (0, fibCcpText fib)

-- | An environment for a file of the given version with the given contents,
-- without any text.
emptyEnv :: WordVersion -> B.ByteString -> DocEnv
emptyEnv version contents = DocEnv
  { envWordDoc = contents
  , envVersion = version
  , envCharset = Cp1252
  , envData = B.empty
  , envDrawings = readDrawings B.empty B.empty (0, 0)
  , envShapes = IM.empty
  , envTextboxes = IM.empty
  , envFonts = IM.empty
  , envTextWidth = 9360
  , envNested = False
  , envClx = Clx { clxGrpprls = [], clxPieces = [] }
  , envStyles = Stylesheet IM.empty
  , envChpx = mempty
  , envPapx = mempty
  , envLists = readLists B.empty (0, 0) (0, 0)
  , envNotes = IM.empty
  , envEvents = IM.empty
  , envComments = IM.empty
  , envRMarkAuthors = [] }

-- | The environment for a Word for Macintosh 4 or 5 file.
macEnv :: B.ByteString -> MacDoc -> DocEnv
macEnv contents mac = (emptyEnv WordMac contents)
  { envCharset = MacWord
  , envFonts = macFonts mac
  , envTextWidth = macTextWidth mac
  , envClx = macClx mac
  , envStyles = macStyles mac
  , envChpx = macChpxRuns mac
  , envPapx = macPapxRuns mac
  , envNotes = IM.fromList [ (ref, (FootnoteKind, range))
                           | (ref, range) <- macNotes mac ] }

-- | The environment for a Word for DOS file.
dosEnv :: DosDoc -> DocEnv
dosEnv dos = (emptyEnv WordDos (dosWordDoc dos))
  { envClx = dosClx dos
  , envStyles = dosStyles dos
  , envChpx = dosChpx dos
  , envPapx = dosPapx dos
  , envNotes = IM.fromList [ (dnRef n, (FootnoteKind, dnRange n))
                           | n <- dosNotes dos, not (dnAnnotation n) ]
    -- annotations become comments, without an author or range
  , envEvents = IM.fromList [ (dnRef n, [TCommentStart i, TCommentEnd i])
                            | (i, n) <- annotations ]
  , envComments = IM.fromList [ (i, ("", Nothing, dnRange n))
                              | (i, n) <- annotations ] }
  where
    annotations = zip [0 ..] (filter dnAnnotation (dosNotes dos))

-- | Note references and the text ranges of the notes.  The text PLC has
-- two more CPs than there are notes; CPs are relative to the start of the
-- subdocument.
readNotes :: B.ByteString -> NoteKind -> Int -> (Int, Int) -> (Int, Int)
          -> IM.IntMap (NoteKind, (Int, Int))
readNotes table kind base refPlc txtPlc =
  let (refCps, _) = readPlc table refPlc 2
      (txtCps, _) = readPlc table txtPlc 0
  in IM.fromList [ (ref, (kind, (base + s, base + e)))
                 | (ref, (s, e)) <- zip (take (length refCps - 1) refCps)
                                        (zip txtCps (drop 1 txtCps))
                 , e > s ]

-- | Bookmark starts, as tokens keyed by CP.  (Bookmark ends are not
-- needed: the docx representation only records the start.)
readBookmarks :: (B.ByteString -> Text) -> B.ByteString -> (Int, Int)
              -> (Int, Int) -> [(Int, [Tok])]
readBookmarks decode table sttb plcfBkf =
  let names = map fst (readSttb decode table sttb)
      (starts, _) = readPlc table plcfBkf 4
  in [ (cp, [TBookmark name]) | (cp, name) <- zip starts names
                              , not (T.null name) ]

-- | Comments, and the tokens marking the start and end of the commented
-- ranges.  A comment's range is given by an annotation bookmark matched
-- through lTagBkmk; comments without one are placed at the reference.
readComments :: B.ByteString -> Fib
             -> (IM.IntMap (Text, Maybe Text, (Int, Int)), [(Int, [Tok])])
readComments table fib =
  (IM.fromList [ (i, (author, date, range))
               | (i, author, date, range, _) <- comments ],
   concat [ [(s, [TCommentStart i]), (e, [TCommentEnd i])]
          | (i, _, _, _, (s, e)) <- comments ])
  where
    -- dates are in a parallel array of 18-byte ATRDPost10 (Word 2002+)
    (fcExtra, lcbExtra) = fcLcb fib FcAtrdExtra
    dateFor i
      | 18 * (i + 1) <= lcbExtra
      , Right dttm <- u32 table (fcExtra + 18 * i) = dttmToText (fromIntegral dttm)
      | otherwise = Nothing
    -- ATRDs are 30 bytes, or 20 before Word 97 (with 10-byte initials)
    old = fibVersion fib < Word8
    (refCps, atrds) = readPlc table (fcLcb fib FcPlcfandRef) (if old then 20 else 30)
    (txtCps, _) = readPlc table (fcLcb fib FcPlcfandTxt) 0
    base = fibCcpText fib + fibCcpFtn fib + fibCcpHdd fib + fibCcpMcr fib
    decodeName = decodeCharset (tableCharset fib)
    owners = if old
                then readPascalStrings decodeName table (fcLcb fib FcGrpXstAtnOwners)
                else readXsts table (fcLcb fib FcGrpXstAtnOwners)
    tags = [ fromIntegral t | (_, extra) <- readSttb decodeName table
                                                  (fcLcb fib FcSttbfAtnBkmk)
                            , Right t <- [i32 extra 2] ] :: [Int]
    (bkfCps, fbkfs) = readPlc table (fcLcb fib FcPlcfAtnBkf) 4
    (bklCps, _) = readPlc table (fcLcb fib FcPlcfAtnBkl) 0
    ranges = IM.fromList
      [ (tag, (s, e))
      | (tag, s, fbkf) <- zip3 tags bkfCps fbkfs
      , Right ibkl <- [u16 fbkf 0]
      , e <- take 1 (drop (fromIntegral ibkl) bklCps) ]
    comments =
      [ (i, author, dateFor i, (base + s, base + e), commented)
      | (i, ref, atrd, (s, e)) <- zip4 [0 ..] refCps atrds
                                        (zip txtCps (drop 1 txtCps))
      , let author = case u16 atrd (if old then 10 else 20) of
                       Right ibst -> fromMaybe "" (listToMaybe
                                       (drop (fromIntegral ibst) owners))
                       Left _ -> ""
            commented = case i32 atrd (if old then 16 else 26) of
                          Right tag | Just r <- IM.lookup (fromIntegral tag) ranges
                                    -> r
                          _ -> (ref, ref) ]

-- | Floating shape anchors (PlcSpaMom): for each anchor CP, the shape id
-- and the size of the shape's rectangle (an SPA has the id, then left,
-- top, right, and bottom, in twips).
readShapeAnchors :: B.ByteString -> (Int, Int) -> IM.IntMap (Int, Int, Int)
readShapeAnchors table plc =
  let (cps, spas) = readPlc table plc 26
  in IM.fromList [ (cp, shape) | (cp, spa) <- zip cps spas
                               , Right shape <- [runGetStrict getSpa spa] ]
  where
    getSpa = do
      [lid, l, t, r, b] <- replicateM 5 (fromIntegral <$> getInt32le)
      return (lid, r - l, b - t)

-- | Font names from the SttbfFfn, whose entries are FFN records with the
-- name as a null-terminated UTF-16 string at offset 39.
readFonts :: WordVersion -> B.ByteString -> (Int, Int) -> IM.IntMap Text
readFonts Word8 table plc =
  IM.fromList [ (i, T.takeWhile (/= '\0')
                      (decodeUtf16LEWith lenientDecode (B.drop 39 ffn)))
              | (i, (_, ffn, _)) <- zip [0 ..] (readSttbRaw table plc) ]
-- Before Word 97, the font table is a 2-byte total size, then FFNs, each
-- starting with its size minus one and with an 8-bit null-terminated name
-- at offset 6 (Word 6), 3 (Word 2), or 2 (Word 1).  Word 1 also has three
-- implicit fonts, numbered 0-2, before those in the table.
readFonts version table (fc, lcb) =
  IM.fromList $ zip [0 ..] $ implicit ++
    case slice fc lcb table of
      Left _ -> []
      Right bs -> go (B.drop 2 bs)
  where
    implicit = if version == Word1 then ["Tms Rmn", "Symbol", "Helv"] else []
    nameOffset = case version of
                   Word6 -> 6
                   Word2 -> 3
                   _ -> 2
    go bs = case B.uncons bs of
      Just (cbFfnM1, _) ->
        let (ffn, rest) = B.splitAt (fromIntegral cbFfnM1 + 1) bs
        in decodeLatin1 (B.takeWhile (/= 0) (B.drop nameOffset ffn)) : go rest
      Nothing -> []

-- | The width of the text area (page width minus margins) of the last
-- section, as docx uses the final section properties.  Each Sed in the
-- PlcfSed points to a Sepx (a 2-byte size and section sprms) in the
-- WordDocument stream.  Defaults are Word's: 8.5in pages with 1.25in
-- margins; without section properties, docx's default (6.5in).
readTextWidth :: WordVersion -> B.ByteString -> B.ByteString -> (Int, Int)
              -> Int
readTextWidth version wordDoc table plc =
  -- in Word 1 and 2, Seds are 6 bytes and the Sepx size is one byte
  case reverse (snd (readPlc table plc (if version <= Word2 then 6 else 12))) of
    sed : _ | Right fcSepx <- i32 sed 2, fcSepx >= 0
            , Right cb <- if version <= Word2
                             then fromIntegral <$> u8 wordDoc (fromIntegral fcSepx)
                             else fromIntegral <$> i16 wordDoc (fromIntegral fcSepx)
            , Right grpprl <- slice (fromIntegral fcSepx +
                                       (if version <= Word2 then 1 else 2))
                                (cb :: Int) wordDoc ->
      let sprms = parseGrpprlFor version grpprl
          get op def = fromMaybe def $ listToMaybe $ reverse
                         [ sprmOperandInt sp `mod` 0x10000
                         | sp <- sprms, sprmOp sp == op ]
          width = get 0xB01F 12240 - get 0xB021 1800 - get 0xB022 1800
      in if width > 0 then width else 9360
    _ -> 9360

-- | Text boxes of the main document (PlcftxbxTxt): for each shape id, the
-- range of its text in the textbox subdocument.  Each FTXBXS has
-- fReusable at offset 8 and the shape id at 14; reusable entries and the
-- last entry are spares.
readTextboxes :: B.ByteString -> Int -> (Int, Int) -> IM.IntMap (Int, Int)
readTextboxes table base plc =
  let (cps, ftxbxss) = readPlc table plc 22
      entries = zip3 cps (drop 1 cps) ftxbxss
  in IM.fromList
       [ (fromIntegral lid, (base + s, base + e))
       | (s, e, ftxbxs) <- take (length entries - 1) entries
       , Right reusable <- [u16 ftxbxs 8], reusable == 0
       , Right lid <- [i32 ftxbxs 14] ]

-- | An array of 8-bit strings, each with a one-byte count, filling the
-- given range (the comment authors before Word 97).
readPascalStrings :: (B.ByteString -> Text) -> B.ByteString -> (Int, Int)
                  -> [Text]
readPascalStrings decode table (fc, lcb) =
  case slice fc lcb table of
    Left _ -> []
    Right bs -> go bs
  where
    go bs = case B.uncons bs of
      Just (cch, rest) ->
        let (str, rest') = B.splitAt (fromIntegral cch) rest
        in decode str : go rest'
      Nothing -> []

-- | Convert a nested range (a note, comment, or text box) to body parts.
subdocumentToBodyParts :: DocEnv -> (Int, Int) -> [BodyPart]
subdocumentToBodyParts env range
  | envNested env = []
  | otherwise = rangeToBodyParts env{ envNested = True } range

-- | Make table depths valid: a table is nested in a cell of the table
-- one level shallower, so a paragraph's depth can be at most one more
-- than the previous paragraph's (and we also impose an absolute limit).
-- Otherwise a corrupt depth would make us build millions of nested
-- tables.
limitDepths :: [Item] -> [Item]
limitDepths = snd . mapAccumL step 0
  where
    step prev item =
      let d = minimum [itemDepth item, prev + 1, 64]
      in (d, item{ itemDepth = d })

-- | Convert a CP range (the main document or a note) to body parts.
rangeToBodyParts :: DocEnv -> (Int, Int) -> [BodyPart]
rangeToBodyParts env range =
  addCaptioned $ buildBlocks env 0
         $ limitDepths
         $ snd $ mapAccumL (paragraphToItem env) (ListState IS.empty 0 False)
         $ splitParagraphs
         $ parseFields
         $ tokenize env range

-- | Give a helpful error for files in unsupported older formats: Windows
-- Write and Word for the Macintosh (before version 4).
checkOldFormats :: B.ByteString -> Either Text ()
checkOldFormats bs =
  case B.unpack (B.take 2 bs) of
    -- (Word for DOS has the same signature, but see 'isDosWord')
    [0x31, 0xBE] -> unsupported "Windows Write"
    [0x32, 0xBE] -> unsupported "Windows Write"        -- with OLE objects
    [0xFE, 0x32] -> unsupported "Word for Macintosh 1"
    [0xFE, 0x34] -> unsupported "Word for Macintosh 3"
    -- (we read versions 4 and 5, but this must be something else with the
    -- same signature; see 'isMacWord')
    [0xFE, 0x37] -> unsupported "Word for Macintosh"
    _ -> Right ()
  where
    unsupported fmt = Left $ fmt <> " documents are not supported; " <>
      "try opening the file in LibreOffice and saving it as .docx"

-- | Is this a Word for Windows 1.x or 2.0 file?  (These are not compound
-- files: the FIB is at the start of the file.)
isWord2 :: B.ByteString -> Bool
isWord2 bs = B.unpack (B.take 2 bs) `elem` [[0x9B, 0xA5], [0x9C, 0xA5], [0xDB, 0xA5]]

-- * Tokens

-- | Main-document text, split at the characters that delimit structure.
data Tok
  = TText !Int [Sprm] Text  -- ^ CP of first character, direct char sprms
  | TMark !Int !Char        -- ^ paragraph, cell, or row mark at CP
  | TNote NoteKind (Int, Int) [Sprm]  -- ^ note reference: text range
  | TBookmark Text                    -- ^ bookmark start
  | TShape Int                        -- ^ floating shape anchored at CP
  | TCommentStart Int                 -- ^ start of commented range
  | TCommentEnd Int                   -- ^ end of commented range
  | TFieldBegin
  | TFieldSep
  | TFieldEnd
  deriving (Show)

tokenize :: DocEnv -> (Int, Int) -> [Tok]
tokenize env (start, end) = concatMap pieceToks (clxPieces (envClx env))
  where
    pieceToks p
      | pcCpEnd p <= start || pcCpStart p >= end = []
      | otherwise =
          let s = max start (pcCpStart p)
              e = min end (pcCpEnd p)
              w = if pcCompressed p then 1 else 2
              fcS = pieceFc p s
              prmSprms = filter ((== 2) . sprmSgc . sprmOp) (pieceSprms env p)
          in concat
               [ withEvents cpA cpB (sprms ++ prmSprms)
                   (pieceText (envWordDoc env) p cpA cpB)
               | (fa, fb, sprms) <- runsInRange [] fcS (pieceFc p e)
                                      (envChpx env)
               , let cpA = s + (fa - fcS) `div` w
                     cpB = s + (fb - fcS) `div` w
               , cpB > cpA ]
    -- insert event tokens before the characters they belong to
    withEvents cpA cpB sprms t =
      let inRange = fst (IM.split cpB (snd (IM.split (cpA - 1) (envEvents env))))
          go cp txt [] = splitToks cp sprms txt
          go cp txt ((ecp, toks) : rest) =
            let (a, b) = T.splitAt (ecp - cp) txt
            in splitToks cp sprms a ++ toks ++ go ecp b rest
      in go cpA t (IM.toAscList inRange)
    splitToks cp sprms t
      | T.null t = []
      | otherwise =
          let (a, rest) = T.break isSpecial t
              cp' = cp + T.length a
              textTok = [TText cp sprms a | not (T.null a)]
          in case T.uncons rest of
               Nothing -> textTok
               Just (c, rest') ->
                 textTok ++ specialTok c cp' sprms ++
                   splitToks (cp' + 1) sprms rest'
    isSpecial c = c `elem` ['\r', '\x07', '\x0C', '\x13', '\x14', '\x15',
                            '\x02', '\x08']
    specialTok c cp sprms = case c of
      '\x13' -> [TFieldBegin]
      '\x14' -> [TFieldSep]
      '\x15' -> [TFieldEnd]
      '\x02' -> case IM.lookup cp (envNotes env) of
                  Just (kind, range) -> [TNote kind range sprms]
                  Nothing -> []  -- e.g. the number mark inside a note
      '\x08' -> [TShape cp | IM.member cp (envShapes env)]
      _      -> [TMark cp c]

-- | Sprms attached to a piece through its Prm.  Only Prm1 (an index into
-- the Clx grpprls) is supported for now.
pieceSprms :: DocEnv -> Piece -> [Sprm]
pieceSprms env p
  | testBit (pcPrm p) 0 =
      case drop (fromIntegral (pcPrm p `shiftR` 1))
                (clxGrpprls (envClx env)) of
        (g:_) -> parseGrpprlFor (envVersion env) g
        []    -> []
  | otherwise = []

-- * Fields

data Node
  = NTok Tok
  | NField Text [Node]  -- ^ field code, displayed result

-- | Group field delimiters into a tree.  Unbalanced delimiters are
-- dropped.
parseFields :: [Tok] -> [Node]
parseFields ts =
  let (nodes, rest) = parseSeq ts
  in nodes ++ case rest of
                _ : rest' -> parseFields rest'  -- stray field end
                []        -> []
  where
    -- parse until a field end (not consumed) or the end of input
    parseSeq :: [Tok] -> ([Node], [Tok])
    parseSeq [] = ([], [])
    parseSeq toks@(TFieldEnd : _) = ([], toks)
    parseSeq (TFieldSep : toks) = parseSeq toks
    parseSeq (TFieldBegin : toks) =
      let (code, afterCode) = parseCode (0 :: Int) toks
          (result, afterField) = case afterCode of
            TFieldSep : toks' -> case parseSeq toks' of
                                   (r, TFieldEnd : rest) -> (r, rest)
                                   (r, rest) -> (r, rest)
            TFieldEnd : rest -> ([], rest)
            rest -> ([], rest)
          (more, rest') = parseSeq afterField
      in (NField (T.strip code) result : more, rest')
    parseSeq (t : toks) =
      let (more, rest) = parseSeq toks in (NTok t : more, rest)

    -- collect the text of a field code, up to its separator or end
    parseCode :: Int -> [Tok] -> (Text, [Tok])
    parseCode _ [] = ("", [])
    parseCode 0 toks@(TFieldSep : _) = ("", toks)
    parseCode 0 toks@(TFieldEnd : _) = ("", toks)
    parseCode d (t : toks) =
      let d' = case t of
                 TFieldBegin -> d + 1
                 TFieldEnd   -> d - 1
                 _           -> d
          (rest, toks') = parseCode d' toks
      in case t of
           TText _ _ s | d == 0 -> (s <> rest, toks')
           _ -> (rest, toks')

-- * Paragraphs

-- | Content of a paragraph, with the CP and character of its mark (if
-- any).
data Para = Para [Node] (Maybe (Int, Char))

-- | Split nodes into paragraphs.  A field whose result contains
-- paragraph marks is split into one field per paragraph, each with the
-- same field code, so that the field's meaning (e.g. a bibliography or
-- hyperlink) applies to every paragraph of its result.
splitParagraphs :: [Node] -> [Para]
splitParagraphs = go [] . concatMap flatten
  where
    flatten n@(NField code result)
      | any hasMark result = distribute code (concatMap flatten result)
      | otherwise = [n]
    flatten n = [n]
    distribute code ns =
      case break isMark ns of
        (seg, m : rest) -> wrap code seg ++ m : distribute code rest
        (seg, []) -> wrap code seg
    wrap _ [] = []
    wrap code seg = [NField code seg]
    isMark (NTok (TMark _ _)) = True
    isMark _ = False
    hasMark (NTok (TMark _ _)) = True
    hasMark (NField _ r) = any hasMark r
    hasMark _ = False
    go acc [] = [Para (reverse acc) Nothing | not (null acc)]
    go acc (NTok (TMark cp c) : ns) =
      Para (reverse acc) (Just (cp, c)) : go [] ns
    go acc (n : ns) = go (n : acc) ns

-- | The paragraph style and direct paragraph sprms for the paragraph whose
-- mark is at the given CP.
paraSprms :: DocEnv -> Maybe Int -> (Int, [Sprm])
paraSprms env mbcp =
  case mbcp >>= \cp -> (,) cp <$> cpToFc pieces cp of
    Nothing -> (0, [])
    Just (cp, fc) ->
      let PapxRun istd sprms = fromMaybe (PapxRun 0 [])
                                 (lookupFc fc (envPapx env))
          prm = [ s | p <- pieces, pcCpStart p <= cp, cp < pcCpEnd p
                    , s <- pieceSprms env p, sprmSgc (sprmOp s) == 1 ]
      in (istd, sprms ++ prm)
  where pieces = clxPieces (envClx env)

-- | A converted paragraph, with what we need to know to build tables.
data Item = Item
  { itemDepth :: !Int          -- ^ table depth (0 = not in a table)
  , itemKind  :: !ItemKind
  , itemBody  :: [BodyPart]
  }

data ItemKind = PlainItem | CellEnd | RowEnd RowDef

-- | What we need to remember about lists from paragraph to paragraph.
data ListState = ListState
  { lsSeenLfos :: IS.IntSet
    -- ^ the lists (iLfo values) seen so far, so that a start-at override
    -- restarts only the first item
  , lsAnldRun  :: !Int
    -- ^ the number of the current run of Word 6 autonumbered paragraphs
  , lsInAnld   :: !Bool
    -- ^ whether the previous paragraph was autonumbered
  }

-- | Convert a paragraph.
paragraphToItem :: DocEnv -> ListState -> Para -> (ListState, Item)
paragraphToItem env lstate (Para nodes mbmark) =
  (lstate', Item { itemDepth = depth, itemKind = kind, itemBody = body })
  where
    depth | ppItap pp > 0 = ppItap pp
          | ppInTable pp = 1
          | otherwise = 0
    markChar = maybe '\r' snd mbmark
    kind | depth == 1, ppTtp pp = RowEnd (rowDef direct)
         | depth > 1, ppInnerTtp pp = RowEnd (rowDef direct)
         | depth == 1, markChar == '\x07' = CellEnd
         | depth > 1, ppInnerCell pp = CellEnd
         | otherwise = PlainItem
    body = case kind of
      _ | ppRunningHead pp -> []
      RowEnd _ -> []   -- row marks have no content
      _ -> case splitAtTextboxes env nodes of
        -- no text boxes: one paragraph, even if empty
        [Left ns] -> [mkPara (concatMap (nodeToParParts env istd) ns)]
        -- as in the docx reader, the paragraph is split around its text
        -- boxes, whose contents become sibling body parts
        segments -> concatMap segment segments
    segment (Left ns) = [ mkPara ps | let ps = concatMap (nodeToParParts env istd) ns
                                    , not (null ps) ]
    -- trailing empty paragraphs of a text box carry no content
    segment (Right range) =
      L.dropWhileEnd isEmptyPara (subdocumentToBodyParts env range)
    isEmptyPara (Paragraph _ []) = True
    isEmptyPara _ = False
    mkPara parts = case (headingLevel ss istd, listInfo) of
        (Just n, _) ->
          Heading n (fromString (T.unpack name))
             pPr{ numbered = isJust listInfo } numId lvl
             (fmap snd listInfo) parts
        (Nothing, Just (restart, level)) ->
          ListItem pPr{ numbered = True } numId lvl restart
             (Just level) parts
        (Nothing, Nothing) -> Paragraph pPr parts
    ss = envStyles env
    (istd, direct) = paraSprms env (fst <$> mbmark)
    styleProps = styleParaProps ss istd
    pp0 = applyPapx styleProps direct
    ilfo = ppIlfo pp0
    ilvl = ppIlvl pp0
    -- list level formatting comes between the style and direct formatting
    mbListLevel = case lookupListLevel (envLists env) ilfo ilvl of
      Just (lsid, lv, restart)
        | lvNfc lv /= 0xFF || not (T.null (lvText lv)) ->
            Just (lsid, lv, restart)
      _ -> Nothing
    pp = case mbListLevel of
           Just (_, lv, _) -> applyPapx (applyPapx styleProps (lvPapx lv)) direct
           Nothing -> pp0
    seenLfos = lsSeenLfos lstate
    -- Word 6 autonumbering: each unbroken run of autonumbered paragraphs
    -- is treated as one list
    mbAnld = anldLevel env pp0
    anldRun = if lsInAnld lstate then lsAnldRun lstate else lsAnldRun lstate + 1
    lstate' = ListState
      { lsSeenLfos = if isJust mbListLevel then IS.insert ilfo seenLfos
                                           else seenLfos
      , lsAnldRun = if isJust mbAnld then anldRun else lsAnldRun lstate
      , lsInAnld = isJust mbAnld }
    listInfo = case (mbListLevel, mbAnld) of
      (Just (_, lv, restart), _) ->
        Just ( restart && not (IS.member ilfo seenLfos)
             , Level lvl (nfcToFormat (lvNfc lv)) (lvText lv)
                 (Just (fromIntegral (lvStartAt lv)))
                 (fromIntegral <$> ppDxaLeft
                    (applyPapx defaultParaProps (lvPapx lv))) )
      (Nothing, Just (_, level)) -> Just (False, level)
      (Nothing, Nothing) -> Nothing
    numId = case (mbListLevel, mbAnld) of
      (Just (lsid, _, _), _) -> T.pack (show lsid)
      (Nothing, Just _) -> "anld" <> T.pack (show anldRun)
      (Nothing, Nothing) -> ""
    lvl = T.pack (show (maybe ilvl fst mbAnld))
    name = maybe "" stName (lookupStyle ss istd)
    -- 'docxToOutput' makes block quotes of paragraphs that are indented
    -- more than their style.  In Word for DOS, where most formatting comes
    -- from styles, we count the style's indentation as the paragraph's.
    (baseProps, adjustStyle)
      | envVersion env == WordDos = (styleProps, \st -> st{ indent = Nothing })
      | otherwise = (defaultParaProps, id)
    pPr = defaultParagraphStyle
            { pStyle = maybe [] (pure . adjustStyle) (parStyle ss istd)
            , indentation = toIndentation (applyPapx baseProps direct)
            , justification = case ppJc pp of
                                1 -> Just JustifyCenter
                                2 -> Just JustifyRight
                                3 -> Just JustifyBoth
                                _ -> Nothing
            }

-- * Tables

-- | Row properties from the table sprms of a row mark.
data RowDef = RowDef
  { rdBounds :: [Int]         -- ^ cell boundaries, n+1 for n cells (twips)
  , rdMerges :: [(Int, Int)]  -- ^ per cell: horizontal, vertical merge flags
  , rdHeader :: Bool
  , rdStyle  :: Maybe Int     -- ^ table style (istd)
  }

rowDef :: [Sprm] -> RowDef
rowDef = L.foldl' step (RowDef [] [] False Nothing)
  where
    step rd s = case sprmOp s of
      0xD608 -> -- sprmTDefTable
        case runGetStrict tdefTable (sprmOperand s) of
          Right (bounds, merges) -> rd { rdBounds = bounds, rdMerges = merges }
          Left _ -> rd
      0xD62B -> -- sprmTVertMerge: cell index, merge flag
        case B.unpack (sprmOperand s) of
          (itc : flag : _) ->
            let i = fromIntegral itc
                ms = rdMerges rd ++ replicate (i + 1 - length (rdMerges rd)) (0, 0)
            in rd { rdMerges = [ if j == i then (h, fromIntegral flag) else m
                               | (j, m@(h, _)) <- zip [0 ..] ms ] }
          _ -> rd
      0x3404 -> rd { rdHeader = sprmOperandInt s /= 0 }
      0x563A -> rd { rdStyle = Just (sprmOperandInt s) }  -- sprmTIstd
      _ -> rd
    -- the number of cells, n+1 cell boundaries, then a TC80 (20 bytes,
    -- starting with the TCGRF merge flags) for each cell; the TC80s may
    -- be missing or cut short
    tdefTable = do
      n <- fromIntegral <$> getWord8
      bounds <- replicateM (n + 1) (fromIntegral <$> getInt16le)
      merges <- upTo n $ do
        grf <- getWord16le
        skip 18 <|> return ()
        -- [MS-DOC] says horzMerge 1 marks a cell merged into the previous
        -- one, and 2 or 3 the first cell of a merged set; but the original
        -- Word 97 documentation and LibreOffice treat bit 0 as fFirstMerged
        -- and bit 1 as fMerged, so we follow them
        return ( if testBit grf 1 then 1 else 0
               , fromIntegral ((grf `shiftR` 5) .&. 0x3) )
      return (bounds, merges ++ replicate (n - length merges) (0, 0))

-- | Group items into body parts, building tables from items deeper than
-- the given table depth.
buildBlocks :: DocEnv -> Int -> [Item] -> [BodyPart]
buildBlocks _ _ [] = []
buildBlocks env d items@(item : rest)
  | itemDepth item > d =
      let (tableItems, rest') = span ((> d) . itemDepth) items
      in buildTable env (d + 1) tableItems ++ buildBlocks env d rest'
  | otherwise = itemBody item ++ buildBlocks env d rest

buildTable :: DocEnv -> Int -> [Item] -> [BodyPart]
buildTable env d items
  | null rows = []
  | otherwise = [Tbl tableStyle "" grid defaultTblLook (map mkRow rowSpecs)]
  where
    rows = splitRows items
    -- (cells, row properties); each cell is its content
    splitRows [] = []
    splitRows is =
      let (rowItems, rest) = break isRowEnd is
          (rd, rest') = case rest of
            (Item { itemKind = RowEnd r } : r') -> (r, r')
            _ -> (RowDef [] [] False Nothing, [])
      in (splitCells rowItems, rd) : splitRows rest'
    isRowEnd it = itemDepth it == d && case itemKind it of
                                         RowEnd _ -> True
                                         _ -> False
    splitCells [] = []
    splitCells is =
      let (cellItems, rest) = break isCellEnd is
      in case rest of
           (end : rest') -> (cellItems ++ [end]) : splitCells rest'
           [] -> [cellItems]
    isCellEnd it = itemDepth it == d && case itemKind it of
                                          CellEnd -> True
                                          _ -> False
    -- cells with their boundaries and merge flags, horizontal merges applied
    rowSpecs = [ (mergeCells (zip3 cells (spans rd (length cells))
                                          (rdMerges rd ++ repeat (0, 0))),
                  rdHeader rd)
               | (cells, rd) <- rows ]
    spans rd n
      | length (rdBounds rd) == n + 1 =
          map Just (zip (rdBounds rd) (drop 1 (rdBounds rd)))
      | otherwise = replicate n Nothing
    mergeCells ((c, b, (_, v)) : (_, b', (1, _)) : rest) =
      mergeCells ((c, (\(l, _) (_, r) -> (l, r)) <$> b <*> b', (0, v)) : rest)
    mergeCells (x : rest) = x : mergeCells rest
    mergeCells [] = []
    bounds = IS.toAscList $ IS.fromList
               [ x | (cells, _) <- rowSpecs, (_, Just (l, r), _) <- cells
                   , x <- [l, r] ]
    numCols = maximum (0 : map (length . fst) rowSpecs)
    -- as in docx, columns are fractions of the text width, less 10 twips
    -- of space between columns
    tw = envTextWidth env
    tableStyle = listToMaybe
      [ stName st | (_, rd) <- rows, Just istd <- [rdStyle rd]
                  , Just st <- [lookupStyle (envStyles env) istd] ]
    grid | length bounds >= 2 =
             normalize [ fromIntegral (r - l) /
                           fromIntegral (max 1 (tw - 10 * (length bounds - 2)))
                       | (l, r) <- zip bounds (drop 1 bounds) ]
         | otherwise = replicate numCols 0
    normalize xs = if sum xs > 1 then map (/ sum xs) xs else xs
    gridSpan (Just (l, r)) | length bounds >= 2 =
      max 1 (length (filter (\x -> x > l && x <= r) bounds))
    gridSpan _ = 1
    mkRow (cells, header) =
      Row (if header then HasTblHeader else NoTblHeader)
          [ Cell (cellAlign content) (fromIntegral (gridSpan b))
                 (if v == 1 then Continue else Restart) content
          | (cellItems, b, (_, v)) <- cells
          , let content = buildBlocks env d cellItems ]
    cellAlign content = case content of
      Paragraph pstyle _ : _ -> case justification pstyle of
        Just JustifyRight -> AlignRight
        Just JustifyCenter -> AlignCenter
        Just _ -> AlignLeft
        Nothing -> AlignDefault
      _ -> AlignDefault

-- | Split a paragraph's nodes at the anchors of text boxes, giving the
-- text ranges of the boxes.
splitAtTextboxes :: DocEnv -> [Node] -> [Either [Node] (Int, Int)]
splitAtTextboxes env = go []
  where
    go acc [] = [Left (reverse acc)]
    go acc (NTok (TShape cp) : ns)
      | Just (spid, _, _) <- IM.lookup cp (envShapes env)
      , Just range <- IM.lookup spid (envTextboxes env)
      = Left (reverse acc) : Right range : go [] ns
    go acc (n : ns) = go (n : acc) ns

-- | The list level of a paragraph with Word 6 autonumbering: the level
-- (sprmPNLvlAnm: 1-9 outline levels, 10 numbered, 11 bulleted) and the
-- formatting of the number, from the ANLD (sprmPAnld).  An ANLD starts
-- with an ANLV: the number format (nfc), the lengths of the text before
-- and after the number, ..., and the start value at offset 10; the text
-- itself is at offset 20.
anldLevel :: DocEnv -> ParaProps -> Maybe (Int, Level)
anldLevel env pp = do
  guard (envVersion env < Word8)
  let n = ppNLvlAnm pp
  guard (n >= 1 && n <= 11)
  anld <- ppAnld pp
  nfc <- B.indexMaybe anld 0
  let before = maybe 0 fromIntegral (B.indexMaybe anld 1)
      after = maybe 0 fromIntegral (B.indexMaybe anld 2)
      start = either (const 1) fromIntegral (u16 anld 10)
      rgch = B.drop 20 anld
      chars = decodeCharset (envCharset env) . B.take 32
      ilvl = if n <= 9 then n - 1 else 0
      isBullet = nfc == 23 || n == 11
      number = if isBullet || nfc == 0xFF
                  then ""
                  else "%" <> T.pack (show (ilvl + 1))
      numText = chars (B.take before rgch) <> number <>
                chars (B.take after (B.drop before rgch))
  return ( ilvl
         , Level (T.pack (show ilvl))
             (if isBullet then "bullet" else nfcToFormat (fromIntegral nfc))
             numText (Just start) Nothing )

-- | The docx numbering format for an MSONFC value.
nfcToFormat :: Int -> Text
nfcToFormat nfc = case nfc of
  0    -> "decimal"
  1    -> "upperRoman"
  2    -> "lowerRoman"
  3    -> "upperLetter"
  4    -> "lowerLetter"
  5    -> "ordinal"
  22   -> "decimalZero"
  23   -> "bullet"
  0xFF -> "none"
  _    -> "decimal"

-- | Indentation set by the given properties, if any.
toIndentation :: ParaProps -> Maybe ParIndentation
toIndentation pp
  | Nothing <- ppDxaLeft pp, Nothing <- ppDxaLeft1 pp = Nothing
  | otherwise = Just ParIndentation
      { leftParIndent = fromIntegral <$> ppDxaLeft pp
      , rightParIndent = Nothing
      , hangingParIndent = (\fl -> fromIntegral (max 0 (negate fl)))
                             <$> ppDxaLeft1 pp }

-- | Heading level of a paragraph style: built-in heading styles (sti 1-9),
-- styles named "Heading N", or styles with an outline level.
headingLevel :: Stylesheet -> Int -> Maybe Int
headingLevel ss istd = do
  st <- lookupStyle ss istd
  case () of
    _ | stSti st >= 1 && stSti st <= 9 -> Just (stSti st)
      | Just n <- headingNumber (stName st) -> Just n
      | ppOutLvl (styleParaProps ss istd) <= 8 ->
          Just (ppOutLvl (styleParaProps ss istd) + 1)
      | otherwise -> Nothing
  where
    headingNumber nm =
      case T.stripPrefix "heading " (T.toLower nm) of
        Just ds | not (T.null ds), T.all isDigit ds
                , n <- read (T.unpack ds), n >= 1, n <= 9 -> Just n
        _ -> Nothing

-- | The docx representation of a paragraph style and its base styles.
parStyle :: Stylesheet -> Int -> Maybe ParStyle
parStyle ss istd =
  fst $ foldl mk (Nothing, defaultParaProps) (styleChain ss istd)
  where
    mk (parent, props) st =
      let props' = applyPapx props (stPapx st)
      in (Just ParStyle
      { headingLev = Nothing
      , indent = toIndentation props'
      , numInfo = Nothing
      , psParentStyle = parent
      , pStyleName = fromString (T.unpack (stName st))
      , pStyleId = ParaStyleId (T.filter (/= ' ') (stName st))
      }, props')

-- * Runs

nodeToParParts :: DocEnv -> Int -> Node -> [ParPart]
nodeToParParts env paraIstd node = case node of
  NTok (TText cp sprms t) -> textToParParts env cp paraIstd sprms t
  NTok (TNote kind range _) ->
    let bps = subdocumentToBodyParts env range
    in [PlainRun $ case kind of
                     FootnoteKind -> Footnote bps
                     EndnoteKind  -> Endnote bps]
  NTok (TBookmark name) -> [BookMark name name]
  NTok (TShape cp)
    | Just (spid, w, h) <- IM.lookup cp (envShapes env)
    , Just pic <- floatingPicture (envDrawings env) spid w h ->
        [pictureToDrawing pic]
  NTok (TCommentStart i)
    | Just (author, date, range) <- IM.lookup i (envComments env) ->
        [CommentStart (T.pack (show i)) author date
           (subdocumentToBodyParts env range)]
  NTok (TCommentEnd i) -> [CommentEnd (T.pack (show i))]
  NTok _ -> []
  NField code result ->
    let info = either (const UnknownField) id (parseFieldInfo code)
    in [Field info (concatMap (nodeToParParts env paraIstd) result)]

textToParParts :: DocEnv -> Int -> Int -> [Sprm] -> Text -> [ParPart]
textToParParts env cp paraIstd sprms t
  | cpVanish final = []
  | isPicture =
      -- 0x01 characters stand for the picture at the picture location
      map trackChanges $ L.intercalate picture
        [ [PlainRun (Run runStyle es) | not (null es)]
        | seg <- T.split (== '\x01') t
        , let es = textToRunElems seg ]
  | null elems = []
  | otherwise = [trackChanges (PlainRun (Run runStyle elems))]
  where
    -- (0x01 with sprmCFData is field data, not a picture)
    isPicture = cpSpec final && not (cpData final) && T.any (== '\x01') t
    picture = maybe [] (pure . pictureToDrawing) $
      cpPicLoc final >>= if envVersion env == WordMac
                            then readMacPicture (envWordDoc env)
                            else readPicture (envData env) (envWordDoc env)
    ss = envStyles env
    trackChanges = deletion . insertion
    insertion part
      | cpRMarkIns final = ChangedRuns (TrackedChange Insertion
          (changeInfo "ins" (cpRMarkInsAuthor final) (cpRMarkInsDate final)))
          [part]
      | otherwise = part
    deletion part
      | cpRMarkDel final = ChangedRuns (TrackedChange Deletion
          (changeInfo "del" (cpRMarkDelAuthor final) (cpRMarkDelDate final)))
          [part]
      | otherwise = part
    changeInfo prefix author date =
      ChangeInfo (prefix <> T.pack (show cp))
        (fromMaybe "" (listToMaybe (drop author (envRMarkAuthors env))))
        (dttmToText date)
    paraCp = styleCharProps ss defaultCharProps paraIstd
    final = charPropsFor ss paraIstd sprms
    cistd = cpIstd final
    charStyle = case lookupStyle ss cistd of
      Just st | cistd /= 10, stStk st == 2 -> Just st
      _ -> Nothing
    styleCp = maybe paraCp (const (styleCharProps ss paraCp cistd)) charStyle
    runStyle = (diffRunStyle styleCp final)
      { rParentStyle = fmap (\st -> CharStyle
          { cStyleId = CharStyleId (T.filter (/= ' ') (stName st))
          , cStyleName = fromString (T.unpack (stName st))
          , cStyleData = diffRunStyle paraCp styleCp }) charStyle }
    -- symbols (sprmCSymbol) and text in symbol fonts are mapped to
    -- Unicode, as in the docx reader
    fontOf ftc = IM.lookup ftc (envFonts env) >>= textToFont
    text' = case cpSymbol final of
              Just (ftc, c) | cpSpec final || T.length t == 1 ->
                T.singleton (maybe c (\f -> fromMaybe c (symbolChar f c))
                                     (fontOf ftc))
              _ -> case fontOf (cpFtc final) of
                     Just f -> T.map (\c -> fromMaybe c
                                              (symbolChar f (symbolCode c))) t
                     Nothing -> t
    symbolCode = if envCharset env `elem` [MacRoman, MacWord]
                    then macRomanCode
                    else id
    elems = textToRunElems text'

-- | The Unicode character for a character in a symbol font.  The
-- character may be in the private use area (0xF000 added).
symbolChar :: Font -> Char -> Maybe Char
symbolChar font c = chr <$> M.lookup (font, point) symbolMap
  where point | c >= '\xF000' = ord c - 0xF000
              | otherwise = ord c

-- | A picture as a docx drawing.  Media files are named by the SHA1 hash
-- of their contents.
pictureToDrawing :: Picture -> ParPart
pictureToDrawing pic =
  Drawing (T.unpack ("media/" <> T.pack (show (hashWith SHA1 (picContents pic)))
                     <> picExtension pic))
          "" (picDescription pic) (BL.fromStrict (picContents pic))
          (Just (twipsToEmu (picWidth pic), twipsToEmu (picHeight pic)))
  where twipsToEmu x = fromIntegral x * 635

-- | Format a DTTM ([MS-DOC] 2.9.68) as an ISO 8601 date.
dttmToText :: Int -> Maybe Text
dttmToText 0 = Nothing
dttmToText dttm =
  let field shift bits = (dttm `div` (2 ^ (shift :: Int))) `mod` (2 ^ (bits :: Int))
      pad2 n = T.justifyRight 2 '0' (T.pack (show n))
  in Just $ T.pack (show (1900 + field 20 9)) <> "-" <> pad2 (field 16 4) <> "-" <>
            pad2 (field 11 5) <> "T" <> pad2 (field 6 5) <> ":" <>
            pad2 (field 0 6) <> ":00Z"

-- | The formatting of the second properties relative to the first.
diffRunStyle :: CharProps -> CharProps -> RunStyle
diffRunStyle base cp = defaultRunStyle
  { isBold = d cpBold
  , isItalic = d cpItalic
  , isSmallCaps = d cpSmallCaps
  , isStrike = d cpStrike
  , isDoubleStrike = d cpDStrike
  , rVertAlign = if cpIss cp /= cpIss base
                    then Just (case cpIss cp of
                                 1 -> SupScrpt
                                 2 -> SubScrpt
                                 _ -> BaseLn)
                    else Nothing
  , rUnderline = if cpUnderline cp /= cpUnderline base
                    then Just (if cpUnderline cp then "single" else "none")
                    else Nothing
  }
  where d f = if f cp /= f base then Just (f cp) else Nothing

textToRunElems :: Text -> [RunElem]
textToRunElems t
  | T.null t = []
  | otherwise =
      let (a, rest) = T.break (< ' ') t
          textElem = [TextRun a | not (T.null a)]
      in case T.uncons rest of
           Nothing -> textElem
           Just (c, rest') -> textElem ++ ctrl c ++ textToRunElems rest'
  where
    ctrl c = case c of
      '\t'   -> [Tab]
      '\x0B' -> [LnBrk]
      '\x0E' -> [TextRun " "]   -- column break
      '\x1E' -> [NoBreakHyphen]
      '\x1F' -> [SoftHyphen]
      _      -> []              -- other special characters (TODO)
