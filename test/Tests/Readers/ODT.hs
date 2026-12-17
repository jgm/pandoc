{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Tests.Readers.ODT
   Copyright   : © 2015-2024 John MacFarlane
                   2015 Martin Linnemann
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Tests for the ODT reader.
-}
module Tests.Readers.ODT (tests) where

import Codec.Archive.Zip (addEntryToArchive, emptyArchive, fromArchive, toEntry)
import Control.Monad (liftM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as B
import Data.Text (unpack)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty
import Test.Tasty.HUnit
import Tests.Helpers
import Text.Pandoc
import qualified Text.Pandoc.Builder as Bld
import qualified Text.Pandoc.UTF8 as UTF8

defopts :: ReaderOptions
defopts = def{ readerExtensions = getDefaultExtensions "odt" }

tests :: [TestTree]
tests = testsComparingToMarkdown ++ testsComparingToNative ++
        [ testGroup "fodt" (fodtTestsComparingToMarkdown ++
                            fodtTestsComparingToNative ++
                            fodtTestsComparingToOwnNative)
        , testGroup "styles extension"
          [ unsafePerformIO $ liftM (test id "enabled")
              (compareFODTToNative stylesopts "odt/fodt/styles.fodt"
                                              "odt/fodt-native/styles.native")
          , unsafePerformIO $ liftM (test id "disabled")
              (compareFODTToNative defopts "odt/fodt/styles.fodt"
                                           "odt/fodt-native/styles-off.native")
          ]
        , testCase "inline image descriptions (#12228)" $ do
            actual <- runIOorExplode $ readODT defopts imageDescriptionsODT
            actual @?= Bld.doc
              ( Bld.figure (Caption Nothing [Plain []])
                           (Bld.plain (Bld.image "dot.png" "" mempty))
             <> Bld.para ("See " <> Bld.image "dot.png" "image-title"
                                         "Café & <tag>" <> ".")
             <> Bld.para (Bld.image "dot.png" "" "Legacy text") )
        , testCase "locally declared image description namespace (#12228)" $ do
            actual <- runIOorExplode $ readODT defopts $ imageODT ""
              [ "<text:p><draw:frame><draw:image xlink:href=\"dot.png\"/>"
              , "<desc xmlns=\"urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0\">"
                <> "Local description</desc></draw:frame></text:p>"
              ]
            actual @?= Bld.doc (Bld.para (Bld.image "dot.png" "" "Local description"))
        ]
  where
    stylesopts = defopts{ readerExtensions = enableExtension Ext_styles
                                               (readerExtensions defopts) }

-- The input is independent of the Pandoc writer. Use a different prefix
-- for the SVG-compatible namespace to check URI-based matching.
imageDescriptionsODT :: B.ByteString
imageDescriptionsODT =
  imageODT " xmlns:description=\"urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0\""
    [ "<text:p><draw:frame><draw:text-box><text:p><draw:frame>"
    , "<draw:image xlink:href=\"dot.png\"/>"
    , "<description:desc>Image in a text box</description:desc>"
    , "</draw:frame></text:p></draw:text-box></draw:frame></text:p>"
    , "<text:p>See <draw:frame text:anchor-type=\"as-char\">"
    , "<draw:image xlink:href=\"dot.png\"/>"
    , "<description:title>Image Title</description:title>"
    , "<description:desc> Caf&#233; &amp; &lt;tag&gt; </description:desc>"
    , "</draw:frame>.</text:p>"
    , "<text:p><draw:frame><draw:image xlink:href=\"dot.png\"/>"
    , " Legacy text </draw:frame></text:p>"
    ]

imageODT :: B.ByteString -> [B.ByteString] -> B.ByteString
imageODT namespaces paragraphs =
  fromArchive $ addEntryToArchive (toEntry "content.xml" 0 content) $
                addEntryToArchive (toEntry "styles.xml" 0 styles) emptyArchive
 where
  officeNS = " xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\""
  styles = "<office:document-styles" <> officeNS <>
           "><office:styles/></office:document-styles>"
  content = B.intercalate "\n" $
    [ "<office:document-content" <> officeNS
    , " xmlns:text=\"urn:oasis:names:tc:opendocument:xmlns:text:1.0\""
    , " xmlns:draw=\"urn:oasis:names:tc:opendocument:xmlns:drawing:1.0\""
    , " xmlns:xlink=\"http://www.w3.org/1999/xlink\"" <> namespaces <> ">"
    , "<office:body><office:text>"
    ] ++ paragraphs ++ ["</office:text></office:body></office:document-content>"]

testsComparingToMarkdown :: [TestTree]
testsComparingToMarkdown    = map nameToTest namesOfTestsComparingToMarkdown
  where nameToTest     name = createTest
                                compareODTToMarkdown
                                name
                                (toODTPath      name)
                                (toMarkdownPath name)
        toODTPath      name = "odt/odt/"      ++ name ++ ".odt"
        toMarkdownPath name = "odt/markdown/" ++ name ++ ".md"

testsComparingToNative   :: [TestTree]
testsComparingToNative      = map nameToTest namesOfTestsComparingToNative
  where nameToTest     name = createTest
                                compareODTToNative
                                name
                                (toODTPath      name)
                                (toNativePath   name)
        toODTPath      name = "odt/odt/"      ++ name ++ ".odt"
        toNativePath   name = "odt/native/"   ++ name ++ ".native"

-- The flat files are LibreOffice's conversions of the zipped files, and are
-- compared against the very same expectations, so that flat and zipped input
-- are asserted to converge on identical documents.  office:settings,
-- office:scripts and office:master-styles have been removed from them: they
-- are view state that the reader never looks at, and they were a quarter of
-- the bytes.
--
-- Four fixtures are enough, because a flat file shares nearly all of the
-- reader with a zipped one: once readFODT has handed the root element over,
-- the converter is the very same code.  Only two paths are reached by a flat
-- file alone, and each has a fixture that reaches it:
--
--   * "image"   -- an image with no xlink:href, so the data must be decoded
--                  from office:binary-data and the type taken from
--                  draw:mime-type rather than found in the archive
--   * "formula" -- a draw:object with no xlink:href, so the MathML is read
--                  from the element itself rather than from a sub-document
--
-- The other two guard against whitespace, which is the one hazard that is
-- peculiar to this format without being a separate branch of the reader:
-- LibreOffice pretty-prints a flat file, and that indentation is in the XML
-- the reader sees.  It has already been read as content once, as the alt text
-- of an image.  "preformattedText" is a CodeBlock, whose whitespace is
-- significant and therefore compared exactly, and "textMixedStyles" is a run
-- of nested emphasis, where stray indentation would show up between inlines.
--
-- Three of the zipped fixtures *cannot* be used, rather than merely being
-- surplus: LibreOffice's flat export renames the automatic style that marks
-- inlined code (inlinedCode), drops the cached text of a chapter reference
-- field (referenceToChapter), and resolves a relative reference to a
-- non-embedded image against the local filesystem (imageRelative).

fodtTestsComparingToMarkdown :: [TestTree]
fodtTestsComparingToMarkdown = map nameToTest namesOfFODTTestsComparingToMarkdown
  where nameToTest     name = createTest
                                compareFODTToMarkdown
                                name
                                (toFODTPath     name)
                                (toMarkdownPath name)
        toFODTPath     name = "odt/fodt/"     ++ name ++ ".fodt"
        toMarkdownPath name = "odt/markdown/" ++ name ++ ".md"

fodtTestsComparingToNative :: [TestTree]
fodtTestsComparingToNative = map nameToTest namesOfFODTTestsComparingToNative
  where nameToTest     name = createTest
                                compareFODTToNative
                                name
                                (toFODTPath     name)
                                (toNativePath   name)
        toFODTPath     name = "odt/fodt/"     ++ name ++ ".fodt"
        toNativePath   name = "odt/native/"   ++ name ++ ".native"

-- Images need their own expectations, because the media bag paths are
-- pandoc's own when the image data is embedded, and because LibreOffice
-- converts the frame dimensions to inches on export.

fodtTestsComparingToOwnNative :: [TestTree]
fodtTestsComparingToOwnNative = map nameToTest namesOfFODTTestsComparingToOwnNative
  where nameToTest     name = createTest
                                compareFODTToNative
                                name
                                (toFODTPath     name)
                                (toNativePath   name)
        toFODTPath     name = "odt/fodt/"        ++ name ++ ".fodt"
        toNativePath   name = "odt/fodt-native/" ++ name ++ ".native"


newtype NoNormPandoc = NoNormPandoc {unNoNorm :: Pandoc}
  deriving ( Show )

instance ToString NoNormPandoc where
  toString d = unpack $
               purely (writeNative def{ writerTemplate = s }) $ toPandoc d
   where s = case d of
                  NoNormPandoc (Pandoc m _)
                    | isNullMeta m -> Nothing
                    | otherwise -> Just mempty -- need this for Meta output

instance ToPandoc NoNormPandoc where
  toPandoc = unNoNorm

getNoNormVia :: (a -> Pandoc) -> String -> Either PandocError a -> NoNormPandoc
getNoNormVia _ readerName (Left  _) = error (readerName ++ " reader failed")
getNoNormVia f _          (Right a) = NoNormPandoc (f a)

type TestCreator =  ReaderOptions
                 -> FilePath -> FilePath
                 -> IO (NoNormPandoc, NoNormPandoc)

compareODTToNative   :: TestCreator
compareODTToNative opts odtPath nativePath = do
   nativeFile   <- UTF8.toText <$> BS.readFile nativePath
   odtFile      <- B.readFile       odtPath
   native       <- getNoNormVia id  "native" <$> runIO (readNative def nativeFile)
   odt          <- getNoNormVia id  "odt"    <$> runIO (readODT  opts odtFile)
   return (odt,native)

compareODTToMarkdown :: TestCreator
compareODTToMarkdown opts odtPath markdownPath = do
   markdownFile <- UTF8.toText <$> BS.readFile markdownPath
   odtFile      <- B.readFile       odtPath
   markdown     <- getNoNormVia id "markdown" <$>
                      runIO (readMarkdown def{ readerExtensions = pandocExtensions }
                              markdownFile)
   odt          <- getNoNormVia id "odt"      <$> runIO (readODT      opts odtFile)
   return (odt,markdown)

compareFODTToNative :: TestCreator
compareFODTToNative opts fodtPath nativePath = do
   nativeFile   <- UTF8.toText <$> BS.readFile nativePath
   fodtFile     <- UTF8.toText <$> BS.readFile fodtPath
   native       <- getNoNormVia id "native" <$> runIO (readNative def nativeFile)
   fodt         <- getNoNormVia id "fodt"   <$> runIO (readFODT opts fodtFile)
   return (fodt,native)

compareFODTToMarkdown :: TestCreator
compareFODTToMarkdown opts fodtPath markdownPath = do
   markdownFile <- UTF8.toText <$> BS.readFile markdownPath
   fodtFile     <- UTF8.toText <$> BS.readFile fodtPath
   markdown     <- getNoNormVia id "markdown" <$>
                      runIO (readMarkdown def{ readerExtensions = pandocExtensions }
                              markdownFile)
   fodt         <- getNoNormVia id "fodt"     <$> runIO (readFODT opts fodtFile)
   return (fodt,markdown)


createTest :: TestCreator
           -> TestName
           -> FilePath -> FilePath
           -> TestTree
createTest   creator name path1 path2 =
  unsafePerformIO $ liftM (test id name) (creator defopts path1 path2)

{-
--

getMedia :: FilePath -> FilePath -> IO (Maybe B.ByteString)
getMedia archivePath mediaPath = do
  zf <- B.readFile archivePath >>= return . toArchive
  return $ findEntryByPath ("Pictures/" ++ mediaPath) zf >>= (Just . fromEntry)

compareMediaPathIO :: FilePath -> MediaBag -> FilePath -> IO Bool
compareMediaPathIO mediaPath mediaBag odtPath = do
  odtMedia <- getMedia odtPath mediaPath
  let mbBS   = case lookupMedia mediaPath mediaBag of
                 Just (_, bs) -> bs
                 Nothing      -> error ("couldn't find " ++
                                        mediaPath ++
                                        " in media bag")
      odtBS = case odtMedia of
                 Just bs -> bs
                 Nothing -> error ("couldn't find " ++
                                   mediaPath ++
                                   " in media bag")
  return $ mbBS == odtBS

compareMediaBagIO :: FilePath -> IO Bool
compareMediaBagIO odtFile = do
    df <- B.readFile odtFile
    let (_, mb) = readODT def df
    bools <- mapM
             (\(fp, _, _) -> compareMediaPathIO fp mb odtFile)
             (mediaDirectory mb)
    return $ and bools

testMediaBagIO :: String -> FilePath -> IO TestTree
testMediaBagIO name odtFile = do
  outcome <- compareMediaBagIO odtFile
  return $ testCase name (assertBool
                          ("Media didn't match media bag in file " ++ odtFile)
                          outcome)

testMediaBag :: String -> FilePath -> TestTree
testMediaBag name odtFile = buildTest $ testMediaBagIO name odtFile
-}
--



namesOfTestsComparingToMarkdown :: [ String ]
namesOfTestsComparingToMarkdown  = [ "blockquote2"
                                   , "bold"
--                                 , "citation"
                                   , "endnote"
                                   , "externalLink"
                                   , "footnote"
                                   , "formula"
                                   , "headers"
--                                 , "horizontalRule"
                                   , "italic"
--                                 , "listBlocks"
                                   , "paragraph"
                                   , "strikeout"
--                                 , "trackedChanges"
                                   , "underlined"
                                   ]

namesOfTestsComparingToNative  :: [ String ]
namesOfTestsComparingToNative   = [ "blockquote"
                                  , "image"
                                  , "imageIndex"
                                  , "imageRelative"
                                  , "imageWithCaption"
                                  , "inlinedCode"
                                  , "listContinueNumbering"
                                  , "listContinueNumbering2"
                                  , "listContinueNumbering3"
                                  , "orderedListMixed"
                                  , "orderedListRoman"
                                  , "orderedListSimple"
                                  , "orderedListHeader"
                                  , "preformattedText"
                                  , "preformattedTextParentStyle"
                                  , "referenceToChapter"
                                  , "referenceToListItem"
                                  , "referenceToText"
                                  , "simpleTable"
                                  , "spacesInCode"
                                  , "simpleTableWithCaption"
                                  , "simpleTableWithHeader"
                                  , "simpleTableWithMultipleHeaderRows"
                                  , "tab"
--                                , "table"
                                  , "textMixedStyles"
                                  , "tableWithContents"
                                  , "tableWithSpans"
                                  , "unicode"
                                  , "unorderedList"
                                  , "unorderedListHeader"
                                  ]

namesOfFODTTestsComparingToMarkdown :: [ String ]
namesOfFODTTestsComparingToMarkdown = [ "formula" ]

namesOfFODTTestsComparingToNative :: [ String ]
namesOfFODTTestsComparingToNative = [ "preformattedText"
                                    , "textMixedStyles"
                                    ]

namesOfFODTTestsComparingToOwnNative :: [ String ]
namesOfFODTTestsComparingToOwnNative = [ "image" ]
