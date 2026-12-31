{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Tests.Readers.Doc
   Copyright   : © 2026 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Tests for the legacy Word (.doc) reader.
-}
module Tests.Readers.Doc (tests) where

import Control.Exception (evaluate)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as B
import qualified Data.List as L
import qualified Data.Text as T
import Data.Word (Word8)
import Test.Tasty
import Test.Tasty.Golden.Advanced
import Test.Tasty.HUnit
import Tests.Helpers
import Text.Pandoc
import qualified Text.Pandoc.Class as P
import qualified Text.Pandoc.MediaBag as MB
import Text.Pandoc.UTF8 as UTF8

defopts :: ReaderOptions
defopts = def{ readerExtensions = getDefaultExtensions "doc" }

testCompare :: String -> FilePath -> FilePath -> TestTree
testCompare = testCompareWithOpts defopts

testCompareWithOpts :: ReaderOptions -> String -> FilePath -> FilePath
                    -> TestTree
testCompareWithOpts opts testName docFP nativeFP =
  goldenTest
  testName
  (do nf <- UTF8.toText <$> BS.readFile nativeFP
      runIOorExplode (readNative def nf))
  (do df <- B.readFile docFP
      -- (a Word for DOS file gives a warning if its style sheet is missing)
      runIOorExplode (P.setVerbosity ERROR >> readDoc opts df))
  (nativeDiff nativeFP)
  (\a -> runIOorExplode (writeNative def{ writerTemplate = Just mempty} a)
            >>= BS.writeFile nativeFP . UTF8.fromText)

-- | Malformed input must produce a parse error, not an exception.
testParseError :: String -> IO B.ByteString -> TestTree
testParseError name getInput = testCase name $ do
  input <- getInput
  res <- runIO (readDoc defopts input)
  case res of
    Left (PandocParseError _) -> return ()
    Left e -> assertFailure $ "wrong error: " ++ show e
    Right _ -> assertFailure "expected a parse error"

-- | Old Word formats must produce a parse error naming the format.
testOldFormat :: String -> T.Text -> IO B.ByteString -> TestTree
testOldFormat name format getInput = testCase name $ do
  input <- getInput
  res <- runIO (readDoc defopts input)
  case res of
    Left (PandocParseError msg)
      | format `T.isInfixOf` msg -> return ()
    Left e -> assertFailure $ "wrong error: " ++ show e
    Right _ -> assertFailure "expected a parse error"

tests :: [TestTree]
tests =
  [ testGroup "documents"
    [ testCompare "headings, emphasis, links, unicode"
        "doc/all.doc" "doc/all.native"
    , testCompare "lists" "doc/lists.doc" "doc/lists.native"
    , testCompare "tables" "doc/tables.doc" "doc/tables.native"
    , testCompare "footnotes, endnotes, bookmarks"
        "doc/notes.doc" "doc/notes.native"
    , testCompare "tracked changes and comments (accept)"
        "doc/changes.doc" "doc/changes.native"
    , testCompareWithOpts defopts{ readerTrackChanges = AllChanges }
        "tracked changes and comments (all)"
        "doc/changes.doc" "doc/changes-all.native"
    , testCompare "fields: citations, multi-paragraph results"
        "doc/fields.doc" "doc/fields.native"
    , testCompareWithOpts
        defopts{ readerExtensions = enableExtension Ext_citations
                                      (readerExtensions defopts) }
        "fields: citations (+citations)"
        "doc/fields.doc" "doc/fields-citations.native"
    , testCompare "inline pictures" "doc/images.doc" "doc/images.native"
    , testCompare "floating pictures" "doc/float.doc" "doc/float.native"
    , testCompare "text boxes" "doc/textbox.doc" "doc/textbox.native"
    , testCompare "symbol fonts" "doc/symbols.doc" "doc/symbols.native"
    , testCompare "Word for Windows 1.x, fast-saved"
        "doc/word1.doc" "doc/word1.native"
    , testCompare "Word 95, autonumbered lists"
        "doc/word95-lists.doc" "doc/word95-lists.native"
    , testCase "Word 6 for Macintosh, MacRoman text" $ do
        -- the FIB of word95-lists.doc is at 512, with the character sets of
        -- the text and of other strings at offset 20; the text, "Test for
        -- tested outline numbers", is at 1280
        input <- B.readFile "doc/word95-lists.doc"
        let withText = L.foldl' (\bs (i, b) -> setByte i b bs) input
              (zip [1280 ..] [0x8E, 0xD2, 0xD3, 0xD5])
            macText = setByte 533 1 (setByte 535 1 withText)
            firstWord inp = do
              Pandoc _ blocks <- runIOorExplode $ readDoc defopts inp
              return [ x | Para (Str x : _) <- take 1 blocks ]
        firstWord macText >>= (@?= ["\233\8220\8221\8217"])
        -- the same bytes as Windows-1252
        firstWord withText >>= (@?= ["\381\210\211\213"])
    , testCompare "Word for DOS" "doc/dos-recipes.doc" "doc/dos-recipes.native"
    , testCompareWithOpts
        defopts{ readerExtensions = enableExtension Ext_styles
                                      (readerExtensions defopts)
               , readerTrackChanges = AllChanges }
        "Word for DOS, formatting, notes, styles"
        "doc/dos-formatting.doc" "doc/dos-formatting.native"
    , goldenTest "Word for DOS with style sheet"
        (UTF8.toText <$> BS.readFile "doc/dos-formatting-sty.native" >>=
           runIOorExplode . readNative def)
        (B.readFile "doc/dos-formatting.doc" >>= \input ->
           runIOorExplode (P.setResourcePath ["doc"] >> readDoc defopts input))
        (nativeDiff "doc/dos-formatting-sty.native")
        (\a -> runIOorExplode (writeNative def{ writerTemplate = Just mempty} a)
                 >>= BS.writeFile "doc/dos-formatting-sty.native" .
                       UTF8.fromText)
    , testCase "Word for DOS, warning if a style sheet is needed but missing" $ do
        let getWarnings path fp = do
              input <- B.readFile fp
              runIOorExplode $ do
                P.setVerbosity ERROR
                P.setResourcePath [path]
                _ <- readDoc defopts input
                P.getLog
        missing <- getWarnings "." "doc/dos-formatting.doc"
        [ f | CouldNotFetchResource f _ <- missing ] @?= ["DOSFMT.STY"]
        found <- getWarnings "doc" "doc/dos-formatting.doc"
        found @?= []
        notNeeded <- getWarnings "." "doc/dos-recipes.doc"
        notNeeded @?= []
    , testCase "Word for DOS summary information" $ do
        input <- B.readFile "doc/dos-formatting.doc"
        Pandoc meta _ <- runIOorExplode $
                           P.setVerbosity ERROR >> readDoc defopts input
        (docTitle meta, docAuthors meta) @?=
          ( [Str "Word", Space, Str "for", Space, Str "DOS", Space, Str "test"]
          , [[Str "A.", Space, Str "N.", Space, Str "Author"]] )
    , testCompare "Word for Macintosh 5" "doc/mac5.doc" "doc/mac5.native"
    , testCompareWithOpts
        defopts{ readerExtensions = enableExtension Ext_styles
                                      (readerExtensions defopts) }
        "Word for Macintosh 4, fast-saved, styles"
        "doc/mac4-fast.doc" "doc/mac4-fast.native"
    , testCase "Word for Macintosh 5 summary information" $ do
        input <- B.readFile "doc/mac5.doc"
        Pandoc meta _ <- runIOorExplode $ readDoc defopts input
        (docTitle meta, docAuthors meta) @?=
          ( [Str "Mac", Space, Str "Word", Space, Str "test"]
          , [[Str "A.", Space, Str "N.", Space, Str "Author"]] )
    , testCase "pictures are added to the media bag" $ do
        input <- B.readFile "doc/images.doc"
        jpeg <- BS.readFile "lalune.jpg"
        mediaBag <- runIOorExplode $ do
          _ <- readDoc defopts input
          P.getMediaBag
        let items = MB.mediaItems mediaBag
        length items @?= 2  -- the PNG is used twice but stored once
        assertBool "JPEG contents differ from lalune.jpg" $
          any (\(_, mime, contents) -> mime == "image/jpeg" &&
                                       B.toStrict contents == jpeg) items
    ]
  , testGroup "malformed input"
    [ testParseError "empty input" (return B.empty)
    , testParseError "not a compound file"
        (return "This is not a Word document.")
    , testParseError "docx input" (B.readFile "docx/lists.docx")
    , testParseError "truncated file"
        (B.take 1000 <$> B.readFile "doc/all.doc")
    , testParseError "compound file header only"
        (B.take 512 <$> B.readFile "doc/all.doc")
    ]
  , testGroup "old formats"
    [ testOldFormat "Word for DOS style sheet" "style sheet" $
        setByte 2 2 <$> B.readFile "doc/dos-recipes.doc"
    , testOldFormat "Word for DOS, autosaved" "autosaved" $
        setByte 0x75 2 <$> B.readFile "doc/dos-recipes.doc"
    , testParseError "Word for DOS, header only" $
        return (B.pack [0x31, 0xBE, 0, 0, 0, 0xAB] <> B.replicate 512 0)
    , testOldFormat "Windows Write" "Windows Write" $
        -- like Word for DOS, but with a nonzero page count at offset 96
        return (setByte 96 5
                 (B.pack [0x31, 0xBE, 0, 0, 0, 0xAB] <> B.replicate 512 0))
    , testOldFormat "Windows Write with OLE objects" "Windows Write" $
        return (B.pack [0x32, 0xBE, 0, 0, 0, 0xAB] <> B.replicate 512 0)
    , testOldFormat "Word for Macintosh 1" "Word for Macintosh 1" $
        return (B.pack [0xFE, 0x32, 0, 0] <> B.replicate 512 0)
    , testOldFormat "Word for Macintosh 3" "Word for Macintosh 3" $
        return (B.pack [0xFE, 0x34, 0, 0] <> B.replicate 512 0)
    , testOldFormat "Word for Macintosh 4, header only" "Word for Macintosh" $
        return (B.pack [0xFE, 0x37, 0, 0x1C] <> B.replicate 512 0)
    , testOldFormat "Word for Macintosh, unknown version" "Word for Macintosh" $
        setByte 3 0x30 <$> B.readFile "doc/mac5.doc"
    ]
  , testGroup "robustness"
    [ testCase "truncated files give a document or a parse error" $
        mapM_ (\fp -> do
                 input <- B.readFile fp
                 mapM_ (checkTotal fp . flip B.take input)
                       [0, 509 .. B.length input])
              testFiles
    , testCase "Word 97 file labelled as Word 6" $ do
        -- all.doc with the FIB's wIdent changed to Word 6's 0xA5DC, so
        -- that Word 97 structures are read as Word 6 ones
        input <- B.readFile "doc/all.doc"
        checkTotal "doc/all.doc" (setByte 14336 0xDC input)
    , testCase "corrupt table depth" $ do
        -- one byte changes a paragraph's sprmPItap from 1 to 8585217,
        -- which used to make the reader build millions of nested tables
        input <- B.readFile "doc/all.doc"
        checkTotal "doc/all.doc" (setByte 0x4B33 131 input)
    , testCase "corrupted files give a document or a parse error" $
        mapM_ (\fp -> do
                 input <- B.readFile fp
                 -- overwrite a run of bytes past the CFB header with 0xFF
                 mapM_ (\n -> checkTotal fp
                                 (B.take n input <> B.replicate 64 0xFF <>
                                  B.drop (n + 64) input))
                       [512, 1024 + 37 .. B.length input])
              testFiles
    ]
  ]

-- | Replace the byte at the given offset.
setByte :: Int -> Word8 -> B.ByteString -> B.ByteString
setByte offset byte input =
  let (front, back) = B.splitAt (fromIntegral offset) input
  in front <> B.cons byte (B.drop 1 back)

testFiles :: [FilePath]
testFiles = [ "doc/" ++ f ++ ".doc"
            | f <- ["all", "lists", "tables", "notes", "changes", "fields",
                    "images", "float", "textbox", "symbols", "word1",
                    "word95-lists", "dos-recipes", "dos-formatting",
                    "mac5", "mac4-fast"] ]

-- | Reading must give a document or a parse error, never an exception.
checkTotal :: FilePath -> B.ByteString -> IO ()
checkTotal fp input = do
  res <- runIO (P.setVerbosity ERROR >>
                readDoc defopts{ readerTrackChanges = AllChanges } input)
  case res of
    Left (PandocParseError _) -> return ()
    Left e -> assertFailure $ fp ++ ": " ++ show e
    -- force the result, so lazy errors show up here
    Right d -> () <$ evaluate (length (show d))
