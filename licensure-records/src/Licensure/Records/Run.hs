{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.Run (runLicensureRecords) where

import Autodocodec (encodeJSONViaCodec)
import Control.Monad (forM, forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Maybe (catMaybes)
import qualified Data.Text as Text
import Licensure.Records.LateChanges
import Licensure.Records.OptParse
import Path
import Path.IO (ensureDir, executable, getPermissions, isSymlink, listDirRecur)
import System.Exit (die)

runLicensureRecords :: IO ()
runLicensureRecords =
  getInstructions >>= \case
    InstructionsLate settings -> runLate settings

-- | Writes the record of what nixpkgs edited after building a package in what
-- it installs: changes.json, and the diff of the n-th file it lists in
-- diffs/n.
-- [check:ref ChangesRecordFormat]
runLate :: LateSettings -> IO ()
runLate settings = do
  outputLines <- lines <$> readFile (fromAbsFile (lateSettingsOutputsFile settings))
  files <- fmap concat $ forM outputLines $ \outputLine ->
    case break (== '\t') outputLine of
      (outputName, '\t' : outputPath) -> do
        root <- parseAbsDir outputPath
        (_, installed) <- listDirRecur root
        fmap catMaybes $ forM installed $ \file -> do
          isLink <- isSymlink file
          isExecutable <- executable <$> getPermissions file
          if isLink || not isExecutable
            then pure Nothing
            else do
              contents <- SB.readFile (fromAbsFile file)
              relative <- stripProperPrefix root file
              pure (Just (InstalledFile (Text.pack (concat ["$", outputName, "/", fromRelFile relative])) contents))
      _ -> die (unwords ["Not an output name, a tab and a store path:", outputLine])
  let (record, diffs) = lateChanges (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir (lateSettingsStoreDir settings)))) files
  let outDir = lateSettingsOutDir settings
  let diffsDir = outDir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (outDir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) ->
    SB.writeFile (fromAbsDir diffsDir ++ show index) diff
