{-# LANGUAGE OverloadedStrings #-}
{- |
 Module : Text.Pandoc.Readers.Doc.Sprm
 Copyright : Copyright (C) 2026 John MacFarlane
 License : GNU GPL, version 2 or above

 Maintainer : John MacFarlane <jgm@berkeley.edu>
 Stability : alpha
 Portability : portable

Property modifiers (sprms) of legacy Word (@.doc@) files.

Word 97 and later use 2-byte sprms ([MS-DOC] 2.2.5.1).  Word 6.0/95 and
Word for Windows 1.x/2.0 use 1-byte sprms with their own numbering and
operand sizes; these are translated to the equivalent Word 97 sprms, so
that the rest of the reader only deals with one kind.  Word 1.x/2.0
character properties are not sprms but a prefix of a CHP structure,
which 'word2Chpx' also translates.  (The tables of old sprm sizes are
taken from LibreOffice's Word import filter.)
-}
module Text.Pandoc.Readers.Doc.Sprm
  ( Sprm(..)
  , parseGrpprl
  , parseGrpprlFor
  , word2Chpx
  , word1Chpx
  , macChpx
  , anldSprm
  , nLvlAnmSprm
  , runningHeadSprm
  , sprmSgc
  , sprmOperandInt
  ) where

import Data.Binary.Get
import Data.Bits (shiftR, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
import Data.Maybe (mapMaybe)
import Data.Word (Word16, Word8)
import Text.Pandoc.Readers.Doc.Bytes
import Text.Pandoc.Readers.Doc.Fib (WordVersion (..))

-- | A property modifier with its operand.
data Sprm = Sprm
  { sprmOp      :: !Word16
  , sprmOperand :: !B.ByteString
  } deriving (Show, Eq)

-- | The kind of property a sprm modifies: 1 paragraph, 2 character,
-- 3 picture, 4 section, 5 table.
sprmSgc :: Word16 -> Int
sprmSgc op = fromIntegral ((op `shiftR` 10) .&. 7)

-- | Parse an array of Prls.  Parsing stops at the first malformed Prl.
parseGrpprl :: B.ByteString -> [Sprm]
parseGrpprl = either (const []) id . runGetStrict (untilEnd getPrl)

-- | A Prl: a sprm, then an operand whose size depends on the sprm's spra
-- (bits 13-15).
getPrl :: Get Sprm
getPrl = do
  op <- getWord16le
  Sprm op <$> case op `shiftR` 13 of
    0 -> getByteString 1     -- toggle
    1 -> getByteString 1
    2 -> getByteString 2
    3 -> getByteString 4
    4 -> getByteString 2
    5 -> getByteString 2
    7 -> getByteString 3
    _ | op == 0xD608 -> do   -- sprmTDefTable: u16 size, plus one
          cb <- fromIntegral <$> getWord16le
          getByteString (max 0 (cb - 1))
      | op == 0xC615 -> do   -- sprmPChgTabs
          cb <- fromIntegral <$> getWord8
          if cb /= 255
             then getByteString cb
             else do
               -- the size is computed from the tab counts
               size <- lookAhead $ do
                 cDel <- fromIntegral <$> getWord8
                 skip (4 * cDel)
                 cAdd <- fromIntegral <$> getWord8
                 return (1 + 4 * cDel + 1 + 3 * cAdd)
               getByteString size
      | otherwise -> do      -- variable: a one-byte size
          cb <- fromIntegral <$> getWord8
          getByteString cb

-- | Interpret the start of an operand as a little-endian unsigned integer.
sprmOperandInt :: Sprm -> Int
sprmOperandInt (Sprm _ arg) =
  foldr (\w acc -> acc * 256 + fromIntegral w) 0 (B.unpack (B.take 4 arg))

-- | Parse an array of Prls in the format of the given version, giving
-- Word 97 sprms.  Old sprms without a Word 97 equivalent that we use are
-- dropped.
parseGrpprlFor :: WordVersion -> B.ByteString -> [Sprm]
parseGrpprlFor Word8 = parseGrpprl
parseGrpprlFor WordMac =
  mapMaybe (uncurry translateMac) .
    either (const []) id .
      runGetStrict (untilEnd (getOldPrl getWord16be macLengths))
parseGrpprlFor version =
  mapMaybe (uncurry (translate version)) .
    either (const []) id .
      runGetStrict (untilEnd (getOldPrl getWord16le lengths))
  where
    lengths = if version <= Word2 then word2Lengths else word6Lengths

-- | How the operand size of an old sprm is given: fixed, a one-byte size
-- (to which the given number is added), or a two-byte size plus one (to
-- which the given number is added).
data OldLength = Fixed Int | Var Int | Var2 Int

-- | An old Prl: a one-byte sprm and its operand.  Sprms not in the table
-- are assumed to have a one-byte size, as LibreOffice does.  The first
-- argument reads a two-byte size.
getOldPrl :: Get Word16 -> IM.IntMap OldLength -> Get (Word8, B.ByteString)
getOldPrl getSize lengths = do
  sprm <- getWord8
  operand <- case IM.findWithDefault (Var 0) (fromIntegral sprm) lengths of
    _ | sprm == 23 -> do   -- sprmPChgTabs
          cb <- fromIntegral <$> getWord8
          if cb /= 255
             then getByteString cb
             else do
               size <- lookAhead $ do
                 cDel <- fromIntegral <$> getWord8
                 skip (4 * cDel)
                 cAdd <- fromIntegral <$> getWord8
                 return (2 + 4 * cDel + 3 * cAdd)
               getByteString size
    Fixed n -> getByteString n
    Var n -> do
      cb <- fromIntegral <$> getWord8
      getByteString (cb + n)
    Var2 n -> do
      cb <- fromIntegral <$> getSize
      getByteString (max 0 (cb - 1) + n)
  return (sprm, operand)

-- | The Word 97 equivalent of an old sprm.
translate :: WordVersion -> Word8 -> B.ByteString -> Maybe Sprm
translate version op arg
  | version <= Word2 = case op of
      2   -> Just (Sprm 0x4600 (B.take 1 arg <> "\0"))  -- sprmPIstd: an stc
      5   -> same 0x2403
      17  -> same 0x840F
      19  -> same 0x8411
      24  -> same 0x2416
      25  -> same 0x2417
      53  -> same 0x0800
      54  -> same 0x0801
      60  -> same 0x0835
      61  -> same 0x0836
      62  -> same 0x0837
      65  -> same 0x083A
      66  -> same 0x083B
      67  -> same 0x083C
      68  -> same 0x4A4F
      69  -> same 0x2A3E
      76  -> hpsPos                                    -- sprmCHpsPos
      139 -> same 0xB01F
      141 -> same 0xB021
      142 -> same 0xB022
      154 -> tdefTable
      _   -> Nothing
  | otherwise = case op of
      2   -> same 0x4600
      5   -> same 0x2403
      12  -> same anldSprm
      13  -> same nLvlAnmSprm
      17  -> same 0x840F
      19  -> same 0x8411
      24  -> same 0x2416
      25  -> same 0x2417
      65  -> same 0x0800
      66  -> same 0x0801
      68  -> same 0x6A03                               -- sprmCPicLocation
      69  -> same 0x4804
      70  -> same 0x6805
      71  -> same 0x0806
      74  -> case B.unpack arg of                      -- sprmCSymbol
               (f0 : f1 : c : _) -> Just (Sprm 0x6A09 (B.pack [f0, f1, c, 0]))
               _ -> Nothing
      75  -> same 0x080A
      80  -> same 0x4A30
      85  -> same 0x0835
      86  -> same 0x0836
      87  -> same 0x0837
      90  -> same 0x083A
      91  -> same 0x083B
      92  -> same 0x083C
      93  -> same 0x4A4F
      94  -> same 0x2A3E
      104 -> same 0x2A48
      117 -> same 0x0855
      164 -> same 0xB01F
      166 -> same 0xB021
      167 -> same 0xB022
      186 -> same 0x3404
      190 -> tdefTable
      _   -> Nothing
  where
    same op' = Just (Sprm op' arg)
    -- a raised (positive) or lowered (negative) position
    hpsPos = case B.unpack arg of
      (p : _) | p == 0 -> Just (Sprm 0x2A48 "\0")
              | p < 128 -> Just (Sprm 0x2A48 "\1")
              | otherwise -> Just (Sprm 0x2A48 "\2")
      [] -> Nothing
    -- the count, n+1 boundaries, then 10-byte TCs, whose first byte has
    -- the merge flags; widen these to the 20-byte TC80s of Word 97
    tdefTable = case B.uncons arg of
      Just (n, rest) ->
        let boundsLen = 2 * (fromIntegral n + 1)
            (bounds, tcs) = B.splitAt boundsLen rest
            tc80 tc = B.take 1 tc <> B.replicate 19 0
        in Just $ Sprm 0xD608 $ B.concat $
             B.singleton n : bounds : map tc80 (chunks 10 tcs)
      Nothing -> Nothing
    chunks k bs
      | B.length bs < k = []
      | otherwise = B.take k bs : chunks k (B.drop k bs)

-- | The Word 97 equivalent of a sprm of Word for Macintosh 4 or 5.  Those
-- we use are numbered as in Word 2, except for the position (77) and the
-- table definition (152), but operands are big-endian.
translateMac :: Word8 -> B.ByteString -> Maybe Sprm
translateMac op arg
  | op `elem` [2, 5, 24, 25, 60, 61, 62, 65, 66, 67, 69] = translate Word2 op arg
  | op `elem` [17, 19, 68] = translate Word2 op (B.reverse arg)
  | op == 77 = translate Word2 76 arg
  | op == 152 = do
      -- like the Word 2 table definition, but the merge flags are the
      -- high bits of the first byte of a TC, not the low ones
      (n, rest) <- B.uncons arg
      let (bounds, tcs) = B.splitAt (2 * (fromIntegral n + 1)) rest
          swap bs = B.concat [ B.reverse (B.take 2 (B.drop i bs))
                             | i <- [0, 2 .. B.length bs - 2] ]
          mergeFlags b = (if testBit b 7 then 1 else 0) +
                         (if testBit b 6 then 2 else 0)
          tc80 i = B.cons (maybe 0 mergeFlags (B.indexMaybe tcs i))
                          (B.replicate 19 0)
      Just $ Sprm 0xD608 $ B.concat $
        B.singleton n : swap bounds : map tc80 [0, 10 .. B.length tcs - 10]
  | otherwise = Nothing

-- | Pseudo-sprms (not real Word 97 opcodes) for Word 6 autonumbering,
-- sprmPAnld and sprmPNLvlAnm.
anldSprm, nLvlAnmSprm :: Word16
anldSprm = 0xFF0C
nLvlAnmSprm = 0xFF0D

-- | Pseudo-sprm for a paragraph that is a header or footer in Word for
-- DOS, where these are part of the main text.
runningHeadSprm :: Word16
runningHeadSprm = 0xFF0E

-- | Translate a Word 1.x/2.0 CHPX, a prefix of a CHP structure, into
-- Word 97 sprms.  The flags are relative to the style (like toggle
-- operands 0x80 and 0x81); bytes beyond the prefix are zero.
word2Chpx :: B.ByteString -> [Sprm]
word2Chpx chpx =
  [ toggle 0x0835 b0 0, toggle 0x0836 b0 1, toggle 0x0837 b1 2
  , toggle 0x083A b0 5, toggle 0x083B b0 6, toggle 0x083C b0 7 ] ++
  [ Sprm 0x0800 "\1" | testBit b0 2 ] ++
  [ Sprm 0x0801 "\1" | testBit b1 0 ] ++
  [ Sprm 0x0855 "\1" | testBit b1 1 ] ++
  [ Sprm 0x4A4F (bytesAt 4 2) | testBit b2 1 ] ++
  [ Sprm 0x2A3E (B.singleton (byteAt 9 `shiftR` 5)) | testBit b2 3 ] ++
  [ s | testBit b2 4, Just s <- [translate Word2 76 (bytesAt 10 1)] ] ++
  [ Sprm 0x6A03 (bytesAt 20 4) | testBit b1 1, B.length chpx >= 24 ]
  where
    byteAt i = if i < B.length chpx then B.index chpx i else 0
    bytesAt i n = B.pack [ byteAt j | j <- [i .. i + n - 1] ]
    b0 = byteAt 0
    b1 = byteAt 1
    b2 = byteAt 2
    toggle op b bit = Sprm op (B.singleton (if testBit b bit then 0x81 else 0x80))

-- | Translate a Word for Windows 1.x CHPX into Word 97 sprms.  This is
-- not the Word 2 layout (the two are often said to be the same, but
-- they aren't; antiword describes this one): a 16-bit word of flags
-- (bold, italic, strike, -, -, small caps, caps, hidden; then special,
-- -, color set, font set, size set, underline set, position set), the
-- font (2 bytes), the size (1 byte), the position (1 signed byte), and a
-- word with the color (bits 8-11) and underline (bits 12-14).  The flags
-- are relative to the style; bytes beyond the prefix are zero.
word1Chpx :: B.ByteString -> [Sprm]
word1Chpx chpx =
  [ toggle 0x0835 b0 0, toggle 0x0836 b0 1, toggle 0x0837 b0 2
  , toggle 0x083A b0 5, toggle 0x083B b0 6, toggle 0x083C b0 7 ] ++
  [ Sprm 0x0855 "\1" | testBit b1 1 ] ++
  [ Sprm 0x4A4F (bytesAt 2 2) | testBit b1 3 ] ++
  [ Sprm 0x2A3E (B.singleton ((byteAt 7 `shiftR` 4) .&. 0x7)) | testBit b1 5 ] ++
  [ s | testBit b1 6 || byteAt 5 /= 0
      , Just s <- [translate Word2 76 (bytesAt 5 1)] ]
  where
    byteAt i = if i < B.length chpx then B.index chpx i else 0
    bytesAt i n = B.pack [ byteAt j | j <- [i .. i + n - 1] ]
    b0 = byteAt 0
    b1 = byteAt 1
    toggle op b bit = Sprm op (B.singleton (if testBit b bit then 0x81 else 0x80))

-- | Translate a CHPX of Word for Macintosh 4 or 5 into Word 97 sprms.  The
-- layout is that of Word for Windows 1.x (see 'word1Chpx'), but
-- big-endian and with the order of the bits in each byte reversed; it is
-- followed by an unknown byte and the 3-byte offset of a picture.  Bytes
-- beyond the prefix are zero.
macChpx :: B.ByteString -> [Sprm]
macChpx chpx =
  [ Sprm op (B.singleton (if testBit (byteAt 0) bit then 0x81 else 0x80))
  | (op, bit) <- [ (0x0835, 7), (0x0836, 6), (0x0837, 5)
                 , (0x083A, 2), (0x083B, 1), (0x083C, 0) ] ] ++
  [ Sprm 0x4A4F (B.pack [byteAt 3, byteAt 2]) | testBit (byteAt 1) 4 ] ++
  [ Sprm 0x2A3E (B.singleton ((byteAt 7 `shiftR` 1) .&. 0x7))
  | testBit (byteAt 1) 2 ] ++
  [ s | testBit (byteAt 1) 1 || byteAt 5 /= 0
      , Just s <- [translateMac 77 (B.singleton (byteAt 5))] ] ++
  (if B.any (/= 0) (B.drop 9 chpx)
      then [ Sprm 0x0855 "\1"
           , Sprm 0x6A03 (B.pack [byteAt 11, byteAt 10, byteAt 9, 0]) ]
      else [])
  where
    byteAt i = if i < B.length chpx then B.index chpx i else 0

-- | Operand sizes of Word 6.0/95 sprms.
word6Lengths :: IM.IntMap OldLength
word6Lengths = IM.fromList
  [ (0, Fixed 0)
  , (2, Fixed 2)
  , (3, Var 3)
  , (4, Fixed 1)
  , (5, Fixed 1)
  , (6, Fixed 1)
  , (7, Fixed 1)
  , (8, Fixed 1)
  , (9, Fixed 1)
  , (10, Fixed 1)
  , (11, Fixed 1)
  , (12, Var 0)
  , (13, Fixed 1)
  , (14, Fixed 1)
  , (15, Var 0)
  , (16, Fixed 2)
  , (17, Fixed 2)
  , (18, Fixed 2)
  , (19, Fixed 2)
  , (20, Fixed 4)
  , (21, Fixed 2)
  , (22, Fixed 2)
  , (23, Var 0)
  , (24, Fixed 1)
  , (25, Fixed 1)
  , (26, Fixed 2)
  , (27, Fixed 2)
  , (28, Fixed 2)
  , (29, Fixed 1)
  , (30, Fixed 2)
  , (31, Fixed 2)
  , (32, Fixed 2)
  , (33, Fixed 2)
  , (34, Fixed 2)
  , (35, Fixed 2)
  , (36, Fixed 2)
  , (37, Fixed 1)
  , (38, Fixed 2)
  , (39, Fixed 2)
  , (40, Fixed 2)
  , (41, Fixed 2)
  , (42, Fixed 2)
  , (43, Fixed 2)
  , (44, Fixed 1)
  , (45, Fixed 2)
  , (46, Fixed 2)
  , (47, Fixed 2)
  , (48, Fixed 2)
  , (49, Fixed 2)
  , (50, Fixed 1)
  , (51, Fixed 1)
  , (52, Fixed 0)
  , (64, Var 0)
  , (65, Fixed 1)
  , (66, Fixed 1)
  , (67, Fixed 1)
  , (68, Var 0)
  , (69, Fixed 2)
  , (70, Fixed 4)
  , (71, Fixed 1)
  , (72, Fixed 2)
  , (73, Fixed 3)
  , (74, Var 0)
  , (75, Fixed 1)
  , (77, Var 0)
  , (79, Var 0)
  , (80, Fixed 2)
  , (81, Var 0)
  , (82, Var 0)
  , (83, Fixed 0)
  , (85, Fixed 1)
  , (86, Fixed 1)
  , (87, Fixed 1)
  , (88, Fixed 1)
  , (89, Fixed 1)
  , (90, Fixed 1)
  , (91, Fixed 1)
  , (92, Fixed 1)
  , (93, Fixed 2)
  , (94, Fixed 1)
  , (95, Fixed 3)
  , (96, Fixed 2)
  , (97, Fixed 2)
  , (98, Fixed 1)
  , (99, Fixed 2)
  , (100, Fixed 1)
  , (101, Fixed 2)
  , (102, Fixed 1)
  , (103, Var 0)
  , (104, Fixed 1)
  , (105, Var 0)
  , (106, Var 0)
  , (107, Fixed 2)
  , (108, Var 0)
  , (109, Fixed 2)
  , (110, Fixed 2)
  , (111, Var 0)
  , (112, Var 0)
  , (113, Var 0)
  , (114, Var 0)
  , (115, Var 0)
  , (116, Var 0)
  , (117, Fixed 1)
  , (118, Fixed 1)
  , (119, Fixed 1)
  , (120, Var 12)
  , (121, Fixed 2)
  , (122, Fixed 2)
  , (123, Fixed 2)
  , (124, Fixed 2)
  , (131, Fixed 1)
  , (132, Fixed 1)
  , (133, Var 0)
  , (136, Fixed 3)
  , (137, Fixed 3)
  , (138, Fixed 1)
  , (139, Fixed 1)
  , (140, Fixed 2)
  , (141, Fixed 2)
  , (142, Fixed 1)
  , (143, Fixed 1)
  , (144, Fixed 2)
  , (145, Fixed 2)
  , (146, Fixed 1)
  , (147, Fixed 1)
  , (148, Fixed 2)
  , (149, Fixed 2)
  , (150, Fixed 1)
  , (151, Fixed 1)
  , (152, Fixed 1)
  , (153, Fixed 1)
  , (154, Fixed 2)
  , (155, Fixed 2)
  , (156, Fixed 2)
  , (157, Fixed 2)
  , (158, Fixed 1)
  , (159, Fixed 1)
  , (160, Fixed 2)
  , (161, Fixed 2)
  , (162, Fixed 1)
  , (163, Fixed 0)
  , (164, Fixed 2)
  , (165, Fixed 2)
  , (166, Fixed 2)
  , (167, Fixed 2)
  , (168, Fixed 2)
  , (169, Fixed 2)
  , (170, Fixed 2)
  , (171, Fixed 2)
  , (179, Var 0)
  , (181, Var 0)
  , (182, Fixed 2)
  , (183, Fixed 2)
  , (184, Fixed 2)
  , (185, Fixed 1)
  , (186, Fixed 1)
  , (187, Fixed 12)
  , (188, Var2 0)
  , (189, Fixed 2)
  , (190, Var2 0)
  , (191, Var 1)
  , (192, Fixed 4)
  , (193, Fixed 5)
  , (194, Fixed 4)
  , (195, Fixed 2)
  , (196, Fixed 4)
  , (197, Fixed 2)
  , (198, Fixed 2)
  , (199, Fixed 5)
  , (200, Fixed 4)
  , (207, Var 0)
  ]

-- | Operand sizes of Word for Macintosh 4 and 5 sprms: those of Word 2,
-- with the differences found in libmwaw's import filter.
macLengths :: IM.IntMap OldLength
macLengths = IM.union differences word2Lengths
  where
    differences = IM.fromList
      [ (52, Fixed 1)
      , (56, Fixed 3)
      , (57, Fixed 1)
      , (71, Fixed 1)
      , (79, Fixed 3)
      , (80, Fixed 3)
      , (83, Var 0)
      , (95, Var 0)
      , (154, Var 0)
      ]

-- | Operand sizes of Word for Windows 1.x/2.0 sprms.
word2Lengths :: IM.IntMap OldLength
word2Lengths = IM.fromList
  [ (0, Fixed 0)
  , (2, Fixed 1)
  , (3, Var 0)
  , (4, Fixed 1)
  , (5, Fixed 1)
  , (6, Fixed 1)
  , (7, Fixed 1)
  , (8, Fixed 1)
  , (9, Fixed 1)
  , (10, Fixed 1)
  , (11, Fixed 1)
  , (12, Fixed 1)
  , (13, Fixed 1)
  , (14, Fixed 1)
  , (15, Var 0)
  , (16, Fixed 2)
  , (17, Fixed 2)
  , (18, Fixed 2)
  , (19, Fixed 2)
  , (20, Fixed 2)
  , (21, Fixed 2)
  , (22, Fixed 2)
  , (23, Var 0)
  , (24, Fixed 1)
  , (25, Fixed 1)
  , (26, Fixed 2)
  , (27, Fixed 2)
  , (28, Fixed 2)
  , (29, Fixed 1)
  , (30, Fixed 2)
  , (31, Fixed 2)
  , (32, Fixed 2)
  , (33, Fixed 2)
  , (34, Fixed 2)
  , (35, Fixed 2)
  , (36, Fixed 2)
  , (37, Fixed 1)
  , (38, Fixed 2)
  , (39, Fixed 2)
  , (40, Fixed 2)
  , (41, Fixed 2)
  , (42, Fixed 2)
  , (43, Fixed 2)
  , (44, Fixed 1)
  , (45, Fixed 2)
  , (46, Fixed 2)
  , (47, Fixed 2)
  , (48, Fixed 2)
  , (49, Fixed 2)
  , (50, Fixed 1)
  , (51, Fixed 1)
  , (52, Fixed 0)
  , (53, Fixed 1)
  , (54, Fixed 1)
  , (55, Fixed 1)
  , (57, Var 0)
  , (58, Fixed 0)
  , (60, Fixed 1)
  , (61, Fixed 1)
  , (62, Fixed 1)
  , (63, Fixed 1)
  , (64, Fixed 1)
  , (65, Fixed 1)
  , (66, Fixed 1)
  , (67, Fixed 1)
  , (68, Fixed 2)
  , (69, Fixed 1)
  , (70, Fixed 3)
  , (71, Fixed 2)
  , (72, Fixed 2)
  , (73, Fixed 1)
  , (74, Fixed 1)
  , (75, Fixed 1)
  , (76, Fixed 1)
  , (77, Fixed 1)
  , (78, Var 0)
  , (80, Fixed 1)
  , (81, Fixed 1)
  , (82, Fixed 2)
  , (83, Fixed 2)
  , (84, Fixed 1)
  , (85, Fixed 1)
  , (86, Fixed 1)
  , (87, Fixed 1)
  , (94, Fixed 1)
  , (95, Var 12)
  , (96, Fixed 2)
  , (97, Fixed 2)
  , (98, Fixed 2)
  , (99, Fixed 2)
  , (112, Fixed 1)
  , (114, Fixed 1)
  , (115, Fixed 2)
  , (116, Fixed 2)
  , (117, Fixed 1)
  , (118, Fixed 1)
  , (119, Fixed 2)
  , (120, Fixed 2)
  , (121, Fixed 1)
  , (122, Fixed 1)
  , (123, Fixed 2)
  , (124, Fixed 2)
  , (125, Fixed 1)
  , (126, Fixed 1)
  , (127, Fixed 1)
  , (128, Fixed 1)
  , (129, Fixed 2)
  , (130, Fixed 2)
  , (131, Fixed 2)
  , (132, Fixed 2)
  , (133, Fixed 1)
  , (134, Fixed 1)
  , (135, Fixed 2)
  , (136, Fixed 2)
  , (137, Fixed 1)
  , (138, Fixed 1)
  , (139, Fixed 2)
  , (140, Fixed 2)
  , (141, Fixed 2)
  , (142, Fixed 2)
  , (143, Fixed 2)
  , (144, Fixed 2)
  , (145, Fixed 2)
  , (146, Fixed 2)
  , (147, Fixed 2)
  , (148, Fixed 2)
  , (149, Fixed 1)
  , (152, Var2 0)
  , (153, Fixed 2)
  , (154, Var2 0)
  , (155, Var 1)
  , (157, Fixed 5)
  , (158, Fixed 4)
  , (159, Fixed 2)
  , (160, Fixed 4)
  , (161, Fixed 2)
  , (162, Fixed 2)
  , (163, Fixed 5)
  , (164, Fixed 4)
  ]
