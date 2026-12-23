-- | Symbolic links that lead to no file a store path or a source holds.
module Licensure.Store.Link
  ( forgivingUnresolved,
  )
where

import Control.Exception (catchJust)
import Control.Monad (guard)
import Foreign.C.Error (Errno (..), eLOOP)
import GHC.IO.Exception (IOException (..))
import System.IO.Error (isDoesNotExistError)

-- | Nothing for reading a link that leads to nothing, or one that loops, such
-- as a link to itself, which is no file either and cannot be read.
-- A link that loops fails with ELOOP, which GHC reports as an invalid
-- argument, as it does other failures, so it is told apart by its errno.
forgivingUnresolved :: IO a -> IO (Maybe a)
forgivingUnresolved action =
  catchJust
    (\err -> guard (isDoesNotExistError err || fmap Errno (ioe_errno err) == Just eLOOP))
    (Just <$> action)
    (\() -> pure Nothing)
