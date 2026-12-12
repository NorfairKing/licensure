{-# LANGUAGE ApplicativeDo #-}

module Licensure.OptParse
  ( getInstructions,
    Instructions (..),
    ObligationsSettings (..),
    FulfilSettings (..),
  )
where

import OptEnvConf
import Path
import Paths_licensure (version)

{-# ANN module ("DisableMutations" :: String) #-}

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Check the licenses of what a set of Nix packages distributes, in two stages: what we owe, and whether we pay it."

data Instructions
  = InstructionsObligations !ObligationsSettings
  | InstructionsFulfil !FulfilSettings

instance HasParser Instructions where
  settingsParser =
    withoutConfig $
      commands
        [ command "obligations" "Find what is distributed, how, under which licenses, and so what we owe for it." $
            InstructionsObligations <$> parseObligationsSettings,
          command "fulfil" "Find what fulfils every obligation, and write what a licenses page lists." $
            InstructionsFulfil <$> parseFulfilSettings
        ]

data ObligationsSettings = ObligationsSettings
  { obligationsSettingsManifestFile :: !(Path Abs File),
    obligationsSettingsClosureFile :: !(Path Abs File),
    obligationsSettingsLinkedFile :: !(Path Abs File),
    obligationsSettingsSharedFile :: !(Path Abs File),
    obligationsSettingsStaticFile :: !(Path Abs File),
    obligationsSettingsObjectFile :: !(Path Abs File),
    obligationsSettingsScriptFile :: !(Path Abs File),
    obligationsSettingsSourcesDir :: !(Path Abs Dir),
    obligationsSettingsOutFile :: !(Path Abs File)
  }

parseObligationsSettings :: Parser ObligationsSettings
parseObligationsSettings = do
  manifestFile <-
    filePathSetting
      [ help "What the nix build knows: the packages, their licenses, the policy and the overrides",
        name "manifest-file"
      ]
  closureFile <-
    filePathSetting
      [ help "The store paths of the runtime closure of what is distributed, one per line",
        name "closure-file"
      ]
  linkedFile <-
    filePathSetting
      [ help "The store paths that are loaded into what is distributed or ours, one per line",
        name "linked-file"
      ]
  sharedFile <-
    filePathSetting
      [ help "The store paths of the runtime closure that hold a shared library, one per line",
        name "shared-file"
      ]
  staticFile <-
    filePathSetting
      [ help "The store paths of what is linked against that hold a static archive, one per line",
        name "static-file"
      ]
  objectFile <-
    filePathSetting
      [ help "The store paths of the runtime closure that hold object code, one per line",
        name "object-file"
      ]
  scriptFile <-
    filePathSetting
      [ help "The store paths of the runtime closure that hold scripts, one per line",
        name "script-file"
      ]
  sourcesDir <- sourcesDirSetting
  outFile <-
    filePathSetting
      [ help "Where to write what we owe",
        name "out-file"
      ]
  pure
    ObligationsSettings
      { obligationsSettingsManifestFile = manifestFile,
        obligationsSettingsClosureFile = closureFile,
        obligationsSettingsLinkedFile = linkedFile,
        obligationsSettingsSharedFile = sharedFile,
        obligationsSettingsStaticFile = staticFile,
        obligationsSettingsObjectFile = objectFile,
        obligationsSettingsScriptFile = scriptFile,
        obligationsSettingsSourcesDir = sourcesDir,
        obligationsSettingsOutFile = outFile
      }

data FulfilSettings = FulfilSettings
  { fulfilSettingsObligationsFile :: !(Path Abs File),
    fulfilSettingsFulfilmentsFile :: !(Path Abs File),
    fulfilSettingsSourcesDir :: !(Path Abs Dir),
    fulfilSettingsOutFile :: !(Path Abs File)
  }

parseFulfilSettings :: Parser FulfilSettings
parseFulfilSettings = do
  obligationsFile <-
    filePathSetting
      [ help "What we owe, as the obligations command wrote it",
        name "obligations-file"
      ]
  fulfilmentsFile <-
    filePathSetting
      [ help "How the user says obligations are fulfilled",
        name "fulfilments-file"
      ]
  sourcesDir <- sourcesDirSetting
  outFile <-
    filePathSetting
      [ help "Where to write what a licenses page lists",
        name "out-file"
      ]
  pure
    FulfilSettings
      { fulfilSettingsObligationsFile = obligationsFile,
        fulfilSettingsFulfilmentsFile = fulfilmentsFile,
        fulfilSettingsSourcesDir = sourcesDir,
        fulfilSettingsOutFile = outFile
      }

sourcesDirSetting :: Parser (Path Abs Dir)
sourcesDirSetting =
  directoryPathSetting
    [ help "The unpacked sources, each in a directory named for its store path",
      name "sources-dir"
    ]
