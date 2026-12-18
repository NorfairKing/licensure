-- | Paths as the bytes the file system has them.
-- GHC decodes a path with its file system encoding, which takes a byte that
-- is no UTF-8 to a lone surrogate, which Text cannot hold, so a path turned
-- into Text without going through its bytes loses what that byte was.
module Licensure.Records.FileName
  ( rawFilePath,
    filePathOfRaw,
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
rawFilePath :: FilePath -> IO RawFilePath
rawFilePath path = do
  encoding <- getFileSystemEncoding
  Foreign.withCStringLen encoding path SB.packCStringLen

-- | A path from its bytes, as GHC decodes one from the file system.
filePathOfRaw :: RawFilePath -> IO FilePath
filePathOfRaw raw = do
  encoding <- getFileSystemEncoding
  SB.useAsCStringLen raw (Foreign.peekCStringLen encoding)

-- | The path of a directory without the slash that Path ends it with, for
-- joining with another by a slash, or to compare with one named elsewhere.
-- It loses what a byte that is no UTF-8 was, so a path to read or write
-- goes through rawFilePath instead.
dirText :: Path b Dir -> Text
dirText = Text.dropWhileEnd (== '/') . Text.pack . toFilePath

-- | The name of a file in a record, which fails for one that is no UTF-8,
-- because the records name files in JSON text, in which two such names could
-- not be told apart.
nameOf :: RawFilePath -> IO Text
nameOf raw = case TE.decodeUtf8' raw of
  Right name -> pure name
  Left _ -> ioError (userError (unwords ["licensure-records: the name of", show raw, "is no UTF-8, which a record of changes cannot name."]))
