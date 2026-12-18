{-# LANGUAGE OverloadedStrings #-}

-- | Checks what licensure makes of the real programs of nix/e2e/programs with
-- each one's known file as licensure's own: that where it refuses one, none
-- of what it says is wrong is that an entry of that file can go, because
-- every entry is about something the program holds.
-- It reads where nix put that from the environment, because sydtest takes
-- the command line.
module Licensure.E2EKnown (runE2EKnown) where

import Control.Monad (forM_)
import qualified Data.ByteString as SB
import Data.List (sort)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Path
import Path.IO (listDirRecurRel, resolveDir')
import System.Environment (getEnv)
import Test.Syd

runE2EKnown :: IO ()
runE2EKnown = do
  resultsDir <- getEnv "LICENSURE_E2E_KNOWN_RESULTS" >>= resolveDir'
  (_, files) <- listDirRecurRel resultsDir
  sydTest $
    forM_ (sort [file | file <- files, toFilePath (filename file) == "refused.log"]) $ \file ->
      it (unwords [fromRelFile file, "says no entry of its known file can go"]) $ do
        logged <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> file))
        [line | line <- Text.lines logged, "can go" `Text.isInfixOf` line] `shouldBe` []
