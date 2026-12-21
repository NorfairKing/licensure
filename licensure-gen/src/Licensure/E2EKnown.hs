{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Checks that where licensure refuses one of the real programs of
-- nix/e2e/programs, with that program's known file as the user's own
-- overrides, it never says that an entry of that file can go.
-- Every entry is about something the program holds.
-- Where licensure accepts a program, nix only builds its licenses page, and
-- that it builds at all is the check.
-- It reads where nix put the results from the environment, because sydtest
-- takes the command line.
module Licensure.E2EKnown (runE2EKnown) where

import qualified Data.ByteString as SB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.E2EEnvironment (requireEnv)
import Path
import Path.IO (listDirRecurRel, resolveDir')
import Test.Syd

runE2EKnown :: IO ()
runE2EKnown = do
  resultsDir <- requireEnv "LICENSURE_E2E_KNOWN_RESULTS" >>= resolveDir'
  sydTest $ do
    it "has a refusal to check, as licensure refuses some of the programs" $ do
      (_, files) <- listDirRecurRel resultsDir
      [file | file <- files, filename file == [relfile|refused.log|]] `shouldNotBe` []
    scenarioDirRecur resultsDir $ \file ->
      if filename file == [relfile|refused.log|]
        then it "says no entry of its known file can go" $ do
          logged <- TE.decodeUtf8Lenient <$> SB.readFile (fromAbsFile (resultsDir </> file))
          [line | line <- Text.lines logged, "can go" `Text.isInfixOf` line] `shouldBe` []
        else
          it "is a refusal or a licenses page" $
            filename file `shouldBe` [relfile|licenses.json|]
