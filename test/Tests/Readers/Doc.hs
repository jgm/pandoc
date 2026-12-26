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
      runIOorExplode (readDoc opts df))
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
    [ testOldFormat "Word for DOS" "Word for DOS" $
        return (B.pack [0x31, 0xBE, 0, 0, 0, 0xAB] <> B.replicate 512 0)
    , testOldFormat "Word for Macintosh" "Word for Macintosh" $
        return (B.pack [0xFE, 0x37, 0, 0x1C] <> B.replicate 512 0)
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
                    "word95-lists"] ]

-- | Reading must give a document or a parse error, never an exception.
checkTotal :: FilePath -> B.ByteString -> IO ()
checkTotal fp input = do
  res <- runIO (readDoc defopts{ readerTrackChanges = AllChanges } input)
  case res of
    Left (PandocParseError _) -> return ()
    Left e -> assertFailure $ fp ++ ": " ++ show e
    -- force the result, so lazy errors show up here
    Right d -> () <$ evaluate (length (show d))
