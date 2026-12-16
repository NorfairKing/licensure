{-# LANGUAGE OverloadedStrings #-}

-- | Generators of what licensure-records reads.
module Licensure.Records.Gen (genInstalledFile) where

import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records.LateChanges
import Test.QuickCheck (Gen, elements, listOf1)

-- | A file as a package installs it: a script or not, naming a path in
-- /nix/store or not.
genInstalledFile :: Gen InstalledFile
genInstalledFile = do
  output <- elements ["out", "bin", "lib"]
  name <- listOf1 (elements ['a' .. 'z'])
  interpreter <- elements ["#!/bin/sh", "#!/nix/store/0123456789abcdefghijklmnopqrstuv-bash/bin/sh", "\DELELF"]
  body <- elements ["echo hi", "exec /nix/store/0123456789abcdefghijklmnopqrstuv-hello/bin/hello", "/usr/bin/env true"]
  pure
    InstalledFile
      { installedFilePath = Text.pack (concat ["$", output, "/bin/", name]),
        installedFileContents = TE.encodeUtf8 (Text.pack (unlines [interpreter, body]))
      }
