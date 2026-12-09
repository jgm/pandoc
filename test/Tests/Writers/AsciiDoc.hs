{-# LANGUAGE OverloadedStrings #-}
module Tests.Writers.AsciiDoc (tests) where

import Data.Text (unpack)
import Test.Tasty
import Tests.Helpers
import Text.Pandoc
import Text.Pandoc.Arbitrary ()
import Text.Pandoc.Builder

asciidoc :: (ToPandoc a) => a -> String
asciidoc = unpack . purely (writeAsciiDocLegacy def) . toPandoc

asciidoctor :: (ToPandoc a) => a -> String
asciidoctor = unpack . purely (writeAsciiDoc def) . toPandoc

testAsciidoc :: (ToString a, ToPandoc a)
             => String
             -> (a, String)
             -> TestTree
testAsciidoc = test asciidoc

testAsciidoctor :: (ToString a, ToPandoc a)
             => String
             -> (a, String)
             -> TestTree
testAsciidoctor = test asciidoctor

tests :: [TestTree]
tests = [ testGroup "emphasis"
          [ testAsciidoc "emph word before" $
               para (text "foo" <> emph (text "bar")) =?>
                 "foo__bar__"
          , testAsciidoc "emph word after" $
               para (emph (text "foo") <> text "bar") =?>
                 "__foo__bar"
          , testAsciidoc "emph quoted" $
               para (doubleQuoted (emph (text "foo"))) =?>
                 "``_foo_''"
          , testAsciidoc "strong word before" $
               para (text "foo" <> strong (text "bar")) =?>
                 "foo**bar**"
          , testAsciidoc "strong word after" $
               para (strong (text "foo") <> text "bar") =?>
                 "**foo**bar"
          , testAsciidoc "strong quoted" $
               para (singleQuoted (strong (text "foo"))) =?>
                 "`*foo*'"
          , testAsciidoctor "emph between words" $
               para (emph "E" <> "a" <> emph "F") =?>
                 "__E__a__F__"
          , testAsciidoctor "emph after word following punctuation" $
               para (emph "E" <> ".a" <> emph "F") =?>
                 "_E_.a__F__"
          , testAsciidoctor "emph after two adjacent Str" $
               Pandoc nullMeta [Para [Str "a", Str "b", Emph [Str "F"]]] =?>
                 "ab__F__"
          , testAsciidoctor "emph after semicolon" $
               para ("a;" <> emph "F") =?>
                 "a;__F__"
          , testAsciidoctor "emph after colon" $
               para ("a:" <> emph "F") =?>
                 "a:__F__"
          , testAsciidoctor "emph after closing brace" $
               para ("a}" <> emph "F") =?>
                 "a}__F__"
          , testAsciidoctor "emph after ampersand" $
               para ("a&" <> emph "F") =?>
                 "a&__F__"
          , testAsciidoctor "strong after semicolon" $
               para ("a;" <> strong "F") =?>
                 "a;**F**"
          , testAsciidoctor "span after semicolon" $
               para ("a;" <> spanWith ("q",[],[]) "F") =?>
                 "a;[#q]##F##"
          , testAsciidoctor "emph after period" $
               para ("a." <> emph "F") =?>
                 "a._F_"
          , testAsciidoctor "emph after double quote" $
               para ("a\"" <> emph "F") =?>
                 "a\"_F_"
          , testAsciidoctor "strong before emph" $
               para (strong "E" <> emph "F") =?>
                 "**E**_F_"
          , testAsciidoctor "emph before strong" $
               para (emph "E" <> strong "F") =?>
                 "_E_**F**"
          , testAsciidoctor "strong inside emph before word" $
               para (emph (strong "x" <> "y")) =?>
                 "_**x**y_"
          , testAsciidoctor "strong at start of emph" $
               para (emph (strong "x" <> space <> "y")) =?>
                 "_**x** y_"
          , testAsciidoctor "strong at end of emph" $
               para (emph ("y" <> space <> strong "x")) =?>
                 "_y **x**_"
          , testAsciidoctor "emph inside plain span after word" $
               para ("a" <> spanWith nullAttr (emph "F")) =?>
                 "a__F__"
          , testAsciidoctor "strikeout between words" $
               para ("a" <> strikeout "x" <> "b") =?>
                 "a[line-through]##x##b"
          , testAsciidoctor "strikeout after word, before space" $
               para ("x" <> strikeout "a" <> space <> "y") =?>
                 "x[line-through]##a## y"
          , testAsciidoctor "strikeout between spaces" $
               para ("x" <> space <> strikeout "a" <> space <> "y") =?>
                 "x [line-through]#a# y"
          , testAsciidoctor "underline between words" $
               para ("x" <> underline "a" <> "y") =?>
                 "x[.underline]##a##y"
          , testAsciidoctor "underline after word, before space" $
               para ("x" <> underline "a" <> space <> "y") =?>
                 "x[.underline]##a## y"
          , testAsciidoctor "small caps between words" $
               para ("x" <> smallcaps "a" <> "y") =?>
                 "x[smallcaps]##a##y"
          , testAsciidoctor "small caps after word, before space" $
               para ("x" <> smallcaps "a" <> space <> "y") =?>
                 "x[smallcaps]##a## y"
          ]
        , testGroup "blocks"
          [ testAsciidoc "code block without line numbers" $
               codeBlockWith ("", [ "haskell" ], []) "foo" =?> unlines
                                           [ "[source,haskell]"
                                           , "----"
                                           , "foo"
                                           , "----"
                                           ]
          , testAsciidoc "code block with line numbers" $
               codeBlockWith ("", [ "haskell", "numberLines" ], []) "foo" =?> unlines
                                           [ "[source%linesnum,haskell]"
                                           , "----"
                                           , "foo"
                                           , "----"
                                           ]
          , testAsciidoc "sidebar block" $
               divWith ("sidebar_id", ["sidebar"], [])
                                           (divWith ("", ["title"], [])
                                           (plain "Sidebar Title")
                                           <> para "Sidebar paragraph"
                                           ) =?> unlines
                                           [ "[[sidebar_id]]"
                                           , "[SIDEBAR]"
                                           , ".Sidebar Title"
                                           , "****"
                                           , "Sidebar paragraph"
                                           , "****"
                                           ]
          ]
        , testGroup "tables"
          [ testAsciidoc "empty cells" $
               simpleTable [] [[mempty],[mempty]] =?> unlines
                                           [ "[cols=\"\",]"
                                           , "|==="
                                           , "|"
                                           , "|"
                                           , "|==="
                                           ]
          , test asciidoc "multiblock cells" $
               simpleTable [] [[para (text "Para 1") <> para (text "Para 2")]]
                                           =?> unlines
                                           [ "[cols=\"\",]"
                                           , "|==="
                                           , "a|"
                                           , "Para 1"
                                           , ""
                                           , "Para 2"
                                           , ""
                                           , "|==="
                                           ]
          ]
        , testGroup "lists"
          [ testAsciidoctor "bullet task list" $
               bulletList [plain "☐ a", plain "☒ b"] =?> unlines
                                           [ "* [ ] a"
                                           , "* [x] b"
                                           ]
          ]
        ]
