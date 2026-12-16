{-# LANGUAGE ApplicativeDo #-}

module Licensure.Records.OptParse
  ( getInstructions,
    Instructions (..),
    LateSettings (..),
  )
where

import OptEnvConf
import Path
import Paths_licensure_records (version)

{-# ANN module ("DisableMutations" :: String) #-}

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Write records of how nixpkgs changes what it builds, for licensure."

newtype Instructions
  = InstructionsLate LateSettings

instance HasParser Instructions where
  settingsParser =
    withoutConfig $
      commands
        [ command "late" "Record what nixpkgs edits in what a package installs after building it." $
            InstructionsLate <$> parseLateSettings
        ]

data LateSettings = LateSettings
  { lateSettingsOutputsFile :: !(Path Abs File),
    lateSettingsStoreDir :: !(Path Abs Dir),
    lateSettingsOutDir :: !(Path Abs Dir)
  }

parseLateSettings :: Parser LateSettings
parseLateSettings = do
  outputsFile <-
    filePathSetting
      [ help "The outputs of the package, one per line, each as its name, a tab, and its store path",
        name "outputs-file"
      ]
  storeDir <-
    directoryPathSetting
      [ help "The directory of the Nix store",
        name "store-dir"
      ]
  outDir <-
    directoryPathSetting
      [ help "Where to write the record",
        name "out-dir"
      ]
  pure
    LateSettings
      { lateSettingsOutputsFile = outputsFile,
        lateSettingsStoreDir = storeDir,
        lateSettingsOutDir = outDir
      }
