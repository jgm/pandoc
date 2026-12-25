{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.Pandoc.Readers.Docx
   Copyright   : Copyright (C) 2014-2020 Jesse Rosenthal
   License     : GNU GPL, version 2 or above

   Maintainer  : Jesse Rosenthal <jrosenthal@jhu.edu>
   Stability   : alpha
   Portability : portable

Conversion of Docx files to 'Pandoc' document.  The archive is parsed
into the intermediate representation of "Text.Pandoc.Readers.Docx.Parse",
which "Text.Pandoc.Readers.Docx.Output" converts to Pandoc.
-}
module Text.Pandoc.Readers.Docx
       ( readDocx
       ) where

import Codec.Archive.Zip
import Control.Monad.Except (throwError)
import qualified Data.ByteString.Lazy as B
import qualified Data.Text as T
import Text.Pandoc.Class.PandocIO (PandocIO)
import Text.Pandoc.Class.PandocMonad (PandocMonad)
import qualified Text.Pandoc.Class.PandocMonad as P
import Text.Pandoc.Definition (Pandoc (..))
import Text.Pandoc.Error
import Text.Pandoc.Options (ReaderOptions)
import Text.Pandoc.Readers.Docx.Output (docxToOutput)
import Text.Pandoc.Readers.Docx.Parse (archiveToDocxWithWarnings)

readDocx :: PandocMonad m
         => ReaderOptions
         -> B.ByteString
         -> m Pandoc
{-# SPECIALIZE readDocx :: ReaderOptions -> B.ByteString -> PandocIO Pandoc #-}
readDocx opts bytes =
  case toArchiveOrFail bytes of
    Right archive ->
      case archiveToDocxWithWarnings archive of
        Right (docx, parserWarnings) -> do
          mapM_ P.report parserWarnings
          (meta, blks) <- docxToOutput opts docx
          return $ Pandoc meta blks
        Left docxerr -> throwError $ PandocSomeError $
                         "couldn't parse docx file: " <> T.pack (show docxerr)
    Left err -> throwError $ PandocSomeError $
                  "couldn't unpack docx container: " <> T.pack err
