{-# LANGUAGE TypeApplications #-}

-- | Paths as the bytes the file system holds.
-- GHC decodes a path with its file system encoding, which turns a byte that
-- is not valid UTF-8 into a lone surrogate.
-- Text cannot hold a lone surrogate, so a path converted to Text without
-- going through its bytes loses that byte.
module Licensure.Records.FileName
  ( rawFilePath,
    absDirOfRaw,
    dirText,
    nameOf,
  )
where

import qualified Data.ByteString as SB
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import qualified GHC.Foreign as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import Path
import System.Posix.ByteString (RawFilePath)

-- | The bytes of a path that GHC decoded from the file system.
-- [allow:HsNoFilePath] This takes any path the file system has, such as one
-- joined from the name of a file in a record, which the path library's
-- parsers may reject.
rawFilePath :: FilePath -> IO RawFilePath
rawFilePath path = do
  encoding <- getFileSystemEncoding
  Foreign.withCStringLen encoding path SB.packCStringLen

-- | A directory from the bytes of its path, as GHC decodes one from the file
-- system.
absDirOfRaw :: RawFilePath -> IO (Path Abs Dir)
absDirOfRaw raw = do
  encoding <- getFileSystemEncoding
  SB.useAsCStringLen raw (Foreign.peekCStringLen encoding) >>= parseAbsDir

-- | The path of a directory without the slash that Path ends it with, for
-- joining with another by a slash, or to compare with one named elsewhere.
-- It loses what a byte that is not valid UTF-8 was, so a path to read or
-- write goes through its raw bytes instead.
dirText :: Path b Dir -> Text
dirText = Text.dropWhileEnd (== '/') . Text.pack . toFilePath

-- | The name of a file in a record, which fails for one that is not valid
-- UTF-8, because the records name files in JSON text, in which two such names
-- could not be told apart.
nameOf :: RawFilePath -> IO Text
nameOf raw = case TE.decodeUtf8' raw of
  Right name -> pure name
  Left _ -> ioError (userError (unwords ["licensure-records: the name of", show @RawFilePath raw, "is not valid UTF-8, which a record of changes cannot name."]))
