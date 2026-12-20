{-# LANGUAGE OverloadedStrings #-}

-- | Checks that where licensure refuses one of the real programs of
-- nix/e2e/programs, with that program's known file as the user's own
-- overrides, it never says that an entry of that file can go.
-- Every entry is about something the program holds.
-- Where licensure accepts a program, nix only builds its licenses page, and
-- that it builds at all is the check.
-- It reads where nix put the results from the environment, because sydtest
-- takes the command line.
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
  let refusals = sort [file | file <- files, toFilePath (filename file) == "refused.log"]
  sydTest $ do
    it "has only refusals and licenses pages" $
      sort [file | file <- files, toFilePath (filename file) `notElem` ["refused.log", "licenses.json"]] `shouldBe` []
    it "has a refusal to check, as licensure refuses some of the programs" $
      refusals `shouldNotBe` []
    forM_ refusals $ \file ->
      it (unwords [fromRelFile file, "says no entry of its known file can go"]) $ do
        logged <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> file))
        [line | line <- Text.lines logged, "can go" `Text.isInfixOf` line] `shouldBe` []
