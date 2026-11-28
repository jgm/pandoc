{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Tests.Readers.Man
   Copyright   : © 2018-2019 Yan Pas <yanp.bugz@gmail.com>,
                   2018-2024 John MacFarlane
   License     : GNU GPL, version 2 or above

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Tests for the Man reader.
-}
module Tests.Readers.Man (tests) where

import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit (HasCallStack)
import Tests.Helpers
import Text.Pandoc
import Text.Pandoc.Arbitrary ()
import Text.Pandoc.Builder

man :: Text -> Pandoc
man = purely $ readMan def

infix 4 =:
(=:) :: (ToString c, HasCallStack)
     => String -> (Text, c) -> TestTree
(=:) = test man

toRow :: [Blocks] -> Row
toRow = Row nullAttr . map simpleCell

tests :: [TestTree]
tests = [
  -- .SH "HEllo bbb" "aaa"" as"
  testGroup "Macros" [
      "Bold" =:
      ".B foo"
      =?> para (strong "foo")
    , "Italic" =:
      ".I bar\n"
      =?> para (emph "bar")
    , "BoldItalic" =:
      ".BI foo bar"
      =?> para (strong (str "foo") <> emph (str "bar"))
    , "H1" =:
      ".SH The header\n"
      =?> header 1 (text "The header")
    , "H2" =:
      ".SS \"The header 2\""
      =?> header 2 (text "The header 2")
    , "Macro args" =:
      ".B \"single arg with \"\"Q\"\"\""
      =?>para (strong $ text "single arg with \"Q\"")
    , "Argument from next line" =:
      ".B\nsingle arg with \"Q\""
      =?>para (strong $ text "single arg with \"Q\"")
    , "comment" =:
      ".\\\"bla\naaa"
      =?>para (str "aaa")
    , "link" =:
      ".BR aa (1)"
      =?> para (strong (str "aa") <> str "(1)")
    , "SB" =:
      ".SB small bold"
      =?> para (strong (text "small bold"))
    , "SM" =:
      "a\n.SM\nsmall text"
      =?> para (text "a small text")
    , "MR" =:
      "See\n.MR ls 1 ,\nfor details."
      =?> para (str "See" <> space <> emph (str "ls") <> str "(1)," <>
                space <> text "for details.")
    , "OP" =:
      ".SY cmd\n.OP \\-f file\n.OP \\-v\n.YS"
      =?> para (strong (str "cmd") <> space <>
                str "[" <> strong (str "-f") <> space <> emph (str "file") <>
                str "]" <> space <> str "[" <> strong (str "-v") <> str "]")
    , "URL link" =:
      ".UR http://example.com\nsome text\n.UE ."
      =?> para (link "http://example.com" "" (text "some text") <> str ".")
    , "URL link without text" =:
      ".UR http://example.com\n.UE"
      =?> para (link "http://example.com" "" (str "http://example.com"))
    , "email link without text" =:
      ".MT me@example.com\n.ME"
      =?> para (link "mailto:me@example.com" "" (str "me@example.com"))
    , "macro argument in control line" =:
      ".de XX\n.B \\\\$1\n..\n.XX hello"
      =?> para (strong (str "hello"))
    , "macro argument \\$*" =:
      ".de XX\nsay \\\\$*\n..\n.XX a b"
      =?> para (text "say a b")
    , "macro argument \\$@" =:
      ".de XX\nsay \\\\$@\n..\n.XX a b"
      =?> para (text "say \"a\" \"b\"")
    , "macro argument \\$@ in control line" =:
      ".de XX\n.BI \\\\$@\n..\n.XX a b"
      =?> para (strong (str "a") <> emph (str "b"))
    , "macro argument \\$0" =:
      ".de XX\nin \\\\$0\n..\n.XX"
      =?> para (text "in XX")
    , "macro name with punctuation" =:
      ".de }1\nfoo\n..\n.}1"
      =?> para (str "foo")
    , "stray .." =:
      "foo\n..\nbar"
      =?> para (text "foo bar")
    , ".ds value is rest of line" =:
      ".ds X \"a  b\"\n.ds Y  c d \n.nf\n\\*X\n\\*Y|\n.fi"
      =?> codeBlock "a  b\"\nc d |"
    , ".ds without arguments" =:
      ".ds\nhello"
      =?> para (str "hello")
    , ".de without arguments" =:
      ".de\nhello"
      =?> para (str "hello")
    , "unterminated .de" =:
      "hello\n.de XX\nfoo"
      =?> para (str "hello")
    , "conditional with negation" =:
      ".if !t yes\n.if !n no"
      =?> para (str "yes")
    , "conditional 0" =:
      ".ie 0 no\n.el yes"
      =?> para (str "yes")
    , "conditional with \\n(.g" =:
      ".ie \\n(.g .ds Aq \\(aq\n.el .ds Aq '\n\\*(Aq"
      =?> para (str "'")
    , "conditional with d" =:
      ".ds Zz x\n.if d Zz yes\n.if dYy no\n.if !d Yy yes"
      =?> para (text "yes yes")
    , ".if doesn't affect .el" =:
      ".ie t no\n.if n yes\n.el yes"
      =?> para (text "yes yes")
    , "nested .if doesn't affect .el" =:
      ".ie n \\{\\\n.if t foo\nyes\n.\\}\n.el no"
      =?> para (str "yes")
    , "nested .ie/.el" =:
      ".ie n \\{\\\n.ie t no\n.el yes\n.\\}\n.el no"
      =?> para (str "yes")
    ],
  testGroup "Escapes" [
      "fonts" =:
      "aa\\fIbb\\fRcc"
      =?>para (str "aa" <> emph (str "bb") <> str "cc")
    , "nested fonts" =:
      "\\f[BI]hi\\f[I] there\\f[R]"
      =?> para (emph (strong (text "hi") <> text " there"))
    , "nested fonts 2" =:
      "\\f[R]hi \\f[I]there \\f[BI]bold\\f[R] ok"
      =?> para (text "hi " <> emph (text "there " <> strong (text "bold")) <>
                                   text " ok")
    , "numeric fonts" =:
      "\\f2it\\f1 \\f3bold\\fP \\f4both\\f1"
      =?> para (emph (str "it") <> space <> strong (str "bold") <> space <>
                emph (strong (str "both")))
    , "skip" =:
      "a\\%\\\n\\:b\\0"
      =?>para (str "ab\8199")
    , "replace" =:
      "\\-\\ \\\\\\[lq]\\[rq]\\[em]\\[en]\\*(lq\\*(rq"
      =?>para (text "- \\“”—–“”")
    , "replace2" =:
      "\\t\\e\\`\\^\\|\\'" =?>para (text "\\`\8202\8198'")
    , "comment  with \\\"" =:
      "Foo \\\" bar\n" =?>para (text "Foo")
    , "comment with \\#" =:
      "Foo\\#\nbar\n" =?>para (text "Foobar")
    , "two letter escapes" =:
      "\\(oA\\(~O" =?>para (text "ÅÕ")
    , "bracketed escapes" =:
      "\\[oA]\\[~O]\\[Do]\\[Ye]\\[product]\\[ul]" =?>para (text "ÅÕ$¥∏_")
    , "unicode escapes" =:
      "\\[u2020]" =?>para (text "†")
    , "unicode escapes (combined)" =:
      "\\[u0075_u0301]" =?>para (text "\250")
    , "unknown escape (#5034)" =:
       "\\9" =?>para (text "9")
    ],
  testGroup "Lists" [
      "bullet" =:
      ".IP \"\\[bu]\"\nfirst\n.IP \"\\[bu]\"\nsecond"
      =?> bulletList [para $ str "first", para $ str "second"]
    , "ordered" =:
      ".IP 2 a\nfirst\n.IP 3 a\nsecond"
      =?> orderedListWith (2,Decimal,DefaultDelim) [para $ str "first", para $ str "second"]
    , "upper" =:
      ".IP A) a\nfirst\n.IP B) a\nsecond"
      =?> orderedListWith (1,UpperAlpha,OneParen) [para $ str "first", para $ str "second"]
    , "letter without delimiter is a term" =:
      ".IP a\nfirst\n.IP b\nsecond"
      =?> definitionList [(str "a", [para $ str "first"]),
                          (str "b", [para $ str "second"])]
    , "letter with delimiter" =:
      ".IP a.\nfirst\n.IP b.\nsecond"
      =?> orderedListWith (1,LowerAlpha,Period)
            [para $ str "first", para $ str "second"]
    , "number followed by other text is a term" =:
      ".IP 3.14\npi"
      =?> definitionList [(str "3.14", [para $ str "pi"])]
    , "nested" =:
      ".IP \"\\[bu]\"\nfirst\n.RS\n.IP \"\\[bu]\"\n1a\n.IP \"\\[bu]\"\n1b\n.RE"
      =?> bulletList [para (str "first") <> bulletList [para $ str "1a", para $ str "1b"]]
    , "change in list style" =:
      ".IP \\[bu]\nfirst\n.IP 1\nsecond"
      =?> bulletList [para (str "first")] <>
            orderedListWith (1,Decimal,DefaultDelim) [para (str "second")]
    ],
  testGroup "CodeBlocks" [
      "cb1"=:
      ".nf\naa\n\tbb\n.fi"
      =?> codeBlock "aa\n\tbb"
    , ".br in code block" =:
      ".nf\naa\n.br\nbb\n.fi"
      =?> codeBlock "aa\nbb"
    ],
  testGroup "Tables" [
      "t1" =:
      ".TS\nallbox;\nl l l.\na\tb\tc\nd\te\tf\n.TE"
      =?> table
            emptyCaption
            (replicate 3 (AlignLeft, ColWidthDefault))
            (TableHead nullAttr [])
            [TableBody nullAttr 0 [] $ map toRow
              [map (plain . str ) ["a", "b", "c"],
               map (plain . str ) ["d", "e", "f"]]]
            (TableFoot nullAttr []),
      "longcell" =:
      ".TS\n;\nr.\nT{\na\nb\nc d\nT}\nf\n.TE"
      =?> table
            emptyCaption
            [(AlignRight, ColWidthDefault)]
            (TableHead nullAttr [])
            [TableBody nullAttr 0 [] $ map toRow [[plain $ text "a b c d"], [plain $ str "f"]]]
            (TableFoot nullAttr [])
    , "T} not at start of line" =:
      ".TS\nl l.\nT{\na T} b\nT}\tc\n.TE"
      =?> table
            emptyCaption
            (replicate 2 (AlignLeft, ColWidthDefault))
            (TableHead nullAttr [])
            [TableBody nullAttr 0 [] $ map toRow
              [[plain (text "a T} b"), plain (str "c")]]]
            (TableFoot nullAttr [])
    , "escapes in simple cell" =:
      ".TS\nl l.\na\\fBb\\fR\t\\(lq\n.TE"
      =?> table
            emptyCaption
            (replicate 2 (AlignLeft, ColWidthDefault))
            (TableHead nullAttr [])
            [TableBody nullAttr 0 [] $ map toRow
              [[plain (str "a" <> strong (str "b")), plain (str "\8220")]]]
            (TableFoot nullAttr [])
    , "user-defined string in cell" =:
      ".ds Q zork\n.TS\nl.\n\\*Q\nT{\n\\*Q\nT}\n.TE"
      =?> table
            emptyCaption
            [(AlignLeft, ColWidthDefault)]
            (TableHead nullAttr [])
            [TableBody nullAttr 0 [] $ map toRow
              [[plain (str "zork")], [plain (str "zork")]]]
            (TableFoot nullAttr [])
    , "horizontal span" =:
      ".TS\nl s\nl r.\nTitle\na\tb\n.TE"
      =?> table
            emptyCaption
            [(AlignLeft, ColWidthDefault), (AlignRight, ColWidthDefault)]
            (TableHead nullAttr [])
            [TableBody nullAttr 0 []
              [ Row nullAttr [cell AlignDefault 1 2 (plain (str "Title"))]
              , toRow [plain (str "a"), plain (str "b")] ]]
            (TableFoot nullAttr [])
    , "vertical span" =:
      ".TS\nl l\n^ l.\na\tb\n\tc\n.TE"
      =?> table
            emptyCaption
            (replicate 2 (AlignLeft, ColWidthDefault))
            (TableHead nullAttr [])
            [TableBody nullAttr 0 []
              [ Row nullAttr [ cell AlignDefault 2 1 (plain (str "a"))
                             , simpleCell (plain (str "b")) ]
              , toRow [plain (str "c")] ]]
            (TableFoot nullAttr [])
    , "horizontal rules in body" =:
      ".TS\nl l.\na\tb\nc\td\n_\ne\tf\n=\n.TE"
      =?> table
            emptyCaption
            (replicate 2 (AlignLeft, ColWidthDefault))
            (TableHead nullAttr [])
            [TableBody nullAttr 0 [] $ map toRow
              [ [plain (str "a"), plain (str "b")]
              , [plain (str "c"), plain (str "d")]
              , [plain (str "e"), plain (str "f")] ]]
            (TableFoot nullAttr [])
    ]
  ]
