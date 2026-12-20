-- | Compares what licensure made of real programs, as nix built it, with
-- golden files: what each owes and what its licenses page lists, or what
-- licensure says is wrong with it.
-- It reads both directories from the environment, because sydtest takes the
-- command line.
-- Run it with --golden-start or --golden-reset to write the golden files from
-- what nix built.
-- Neither removes a golden file, so remove by hand those of a result that is
-- no longer made.
module Licensure.E2EGolden (runE2EGolden) where

import Data.Aeson (Value, decodeStrict)
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (sort)
import Path
import Path.IO (listDirRecurRel, resolveDir')
import System.Environment (getEnv)
import Test.Syd

runE2EGolden :: IO ()
runE2EGolden = do
  resultsDir <- getEnv "LICENSURE_E2E_RESULTS" >>= resolveDir'
  goldenDir <- getEnv "LICENSURE_E2E_GOLDEN" >>= resolveDir'
  sydTest $ do
    -- Each result is compared with its golden file, so a golden file without
    -- a result, such as one of a program no longer run, would go unnoticed.
    it "has a golden file for every result and a result for every golden file" $ do
      (_, files) <- listDirRecurRel resultsDir
      (_, goldenFiles) <- listDirRecurRel goldenDir
      sort goldenFiles `shouldBe` sort files
    scenarioDirRecur resultsDir $ \file ->
      it "is as its golden file holds it" $
        goldenByteStringFile (fromAbsFile (goldenDir </> file)) (readResult (resultsDir </> file))

-- | A result as its golden file holds it: JSON laid out to be read and
-- diffed, and anything else as it is.
readResult :: Path Abs File -> IO SB.ByteString
readResult file = do
  contents <- SB.readFile (fromAbsFile file)
  case fileExtension file of
    Just ".json" -> case decodeStrict contents :: Maybe Value of
      Nothing -> expectationFailure (unwords [fromAbsFile file, "holds no JSON."])
      Just value -> pure (LB.toStrict (encodePretty value))
    _ -> pure contents
