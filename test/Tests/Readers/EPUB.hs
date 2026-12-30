{- |
   Module      : Tests.Readers.EPUB
   Copyright   : © 2006-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.eu>
   Stability   : alpha
   Portability : portable

Tests for the EPUB mediabag.
-}
module Tests.Readers.EPUB (tests) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import System.FilePath ((</>), normalise)
import Test.Tasty
import Test.Tasty.HUnit
import qualified Text.Pandoc.Class as P
import Text.Pandoc.Error (PandocError (PandocParseError))
import Text.Pandoc.Logging (LogMessage (CouldNotFetchResource))
import Text.Pandoc.MediaBag (MediaBag, mediaDirectory)
import Text.Pandoc.Options
import Text.Pandoc.Readers.EPUB
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Logging (Verbosity(..))

getMediaBag :: FilePath -> IO MediaBag
getMediaBag fp = do
  bs <- BL.readFile fp
  P.runIOorExplode $ do
    readEPUB def bs
    P.getMediaBag

testMediaBag :: FilePath -> [(String, String, Int)] -> IO ()
testMediaBag fp bag = do
  actBag <- mediaDirectory <$> getMediaBag fp
  assertBool (show "MediaBag did not match:\nExpected: "
             ++ show bag
             ++ "\nActual: "
             ++ show actBag)
             (actBag == packBag bag)
  where
    packBag = map $ \(x, y, z) -> (x, T.pack y, z)

featuresBag :: [(String, String, Int)]
featuresBag = [("img/check.gif","image/gif",1340)
              ,("img/check.jpg","image/jpeg",2661)
              ,("img/check.png","image/png",2815)
              ,("img/multiscripts_and_greek_alphabet.png","image/png",10060)
              ]

-- with additional meta tag for cover in EPUB2 format
epub3CoverBag :: [(String, String, Int)]
epub3CoverBag = [("wasteland-cover.jpg","image/jpeg", 16586)]

epub3NoCoverBag :: [(String, String, Int)]
epub3NoCoverBag = [("img/check.gif","image/gif",1340)
                  ,("img/check.jpg","image/jpeg",2661)
                  ,("img/check.png","image/png",2815)
                  ]

-- content.opf uses the word `picture` to refer to the cover as much as validly possible
-- to check if references are resolved correctly
epub2PictureBag :: [(String, String, Int)]
epub2PictureBag = [("image/image.jpg","image/jpeg",9713)]

-- content.opf contains the word `cover` as much as possible, to check if possible multiple matches cause errors
epub2CoverBag :: [(String, String, Int)]
epub2CoverBag = [("image/cover.jpg","image/jpeg",9713)]

epub2NoCoverBag :: [(String, String, Int)]
epub2NoCoverBag = []

testRootfileSelection :: TestTree
testRootfileSelection = testCase "PDF rootfile before OPF rootfile" $ do
  bs <- BL.readFile "epub/rootfile-pdf-first.epub"
  doc <- P.runIOorExplode $ readEPUB def bs
  let text = stringify doc
  assertBool "package title not read" $
    T.pack "Pandoc EPUB Test" `T.isInfixOf` text
  assertBool "spine content not read" $
    T.pack "Pandoc EPUB2 Test" `T.isInfixOf` text

testOeb1DocumentChapter :: TestTree
testOeb1DocumentChapter = testCase "text/x-oeb1-document chapter is read" $ do
  bs <- BL.readFile "epub/oeb1-document.epub"
  doc <- P.runIOorExplode $ readEPUB def bs
  let text = stringify doc
  assertBool "oeb1 chapter content not read" $
    T.pack "OEB1 chapter text" `T.isInfixOf` text

testEncryptedChapter :: TestTree
testEncryptedChapter = testCase "encrypted chapter produces reader error" $ do
  bs <- BL.readFile "epub/encrypted-chapter.epub"
  result <- P.runIO $ readEPUB def bs
  case result of
    Left (PandocParseError msg) -> do
      assertBool "error mentions unsupported encrypted ZIP entry" $
        T.pack "Unsupported encrypted ZIP entry" `T.isInfixOf` msg
      assertBool "error names the encrypted entry" $
        T.pack "OEBPS/content.xhtml" `T.isInfixOf` msg
    Left e -> assertFailure $ "unexpected reader error: " ++ show e
    Right _ -> assertFailure "expected a reader error for encrypted chapter"

testEncryptedImage :: TestTree
testEncryptedImage = testCase "encrypted image is skipped with a warning" $ do
  bs <- BL.readFile "epub/encrypted-image.epub"
  outcome <- P.runIO $ do
    P.setVerbosity ERROR
    doc <- readEPUB def bs
    logs <- P.getLog
    return (doc, logs)
  case outcome of
    Right (_, logs) -> do
      let imagePath = T.pack $ normalise ("OEBPS" </> "image.png")
          warnings = [msg | CouldNotFetchResource fp msg <- logs
                           , imagePath `T.isInfixOf` fp]
      assertBool "expected warning about encrypted image" $
        any (T.pack "encrypted ZIP entry" `T.isInfixOf`) warnings
    Left e -> assertFailure $ "unexpected reader error: " ++ show e

tests :: [TestTree]
tests =
  [ testGroup "EPUB Mediabag"
    [ testCase "features bag"
      (testMediaBag "epub/img.epub" featuresBag),
      testCase "EPUB3 cover bag"
      (testMediaBag "epub/wasteland.epub" epub3CoverBag),
      testCase "EPUB3 no cover bag"
      (testMediaBag "epub/img_no_cover.epub" epub3NoCoverBag),
      testCase "EPUB2 picture bag"
      (testMediaBag "epub/epub2_picture.epub" epub2PictureBag),
      testCase "EPUB2 cover bag"
      (testMediaBag "epub/epub2_cover.epub" epub2CoverBag),
      testCase "EPUB2 no cover bag"
      (testMediaBag "epub/epub2_no_cover.epub" epub2NoCoverBag)
    ]
  , testGroup "EPUB rootfile selection"
    [ testRootfileSelection
    ]
  , testGroup "EPUB oeb1 document"
    [ testOeb1DocumentChapter
    ]
  , testGroup "EPUB encrypted entries"
    [ testEncryptedChapter
    , testEncryptedImage
    ]
  ]
