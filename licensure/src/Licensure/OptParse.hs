{-# LANGUAGE ApplicativeDo #-}

module Licensure.OptParse
  ( getInstructions,
    Instructions (..),
    ObligationsSettings (..),
    FulfilSettings (..),
    GeneratedSettings (..),
    NoticeSettings (..),
  )
where

import Data.Text (Text)
import OptEnvConf
import Path
import Paths_licensure (version)

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Check the licenses of what a set of Nix packages distributes, in two stages: what we owe, and whether we pay it."

data Instructions
  = InstructionsObligations !ObligationsSettings
  | InstructionsFulfil !FulfilSettings
  | InstructionsGenerated !GeneratedSettings
  | InstructionsNotice !NoticeSettings

instance HasParser Instructions where
  settingsParser = parseInstructions

-- [check:ref GoldenDocumentation]
{-# ANN parseInstructions ("DisableMutations" :: String) #-}
parseInstructions :: Parser Instructions
parseInstructions =
  withoutConfig $
    commands
      [ command "obligations" "Find what is distributed, how, under which licenses, and so what we owe for it." $
          InstructionsObligations <$> parseObligationsSettings,
        command "fulfil" "Find what fulfils every obligation, and write what a licenses page lists." $
          InstructionsFulfil <$> parseFulfilSettings,
        command "generated" "Find the store paths NixOS made of its modules, rather than built of a source, among what a system is built from." $
          InstructionsGenerated <$> parseGeneratedSettings,
        command "notice" "Make the notice of a part whose source holds none of a license whose SPDX text begins with a copyright, of that text with the part's copyright." $
          InstructionsNotice <$> parseNoticeSettings
      ]

data ObligationsSettings = ObligationsSettings
  { obligationsSettingsManifestFile :: !(Path Abs File),
    obligationsSettingsClosureFile :: !(Path Abs File),
    obligationsSettingsScansFile :: !(Path Abs File),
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
  scansFile <-
    filePathSetting
      [ help "The scans of store paths that licensure-store scan wrote, one directory per line",
        name "scans-file"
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
        obligationsSettingsScansFile = scansFile,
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

-- [check:ref GoldenDocumentation]
{-# ANN sourcesDirSetting ("DisableMutations" :: String) #-}
sourcesDirSetting :: Parser (Path Abs Dir)
sourcesDirSetting =
  directoryPathSetting
    [ help "The unpacked sources, each in a directory, or a link to one, named for its store path",
      name "sources-dir"
    ]

data GeneratedSettings = GeneratedSettings
  { generatedSettingsDerivationsFile :: !(Path Abs File),
    generatedSettingsMadeFile :: !(Path Abs File),
    generatedSettingsOutFile :: !(Path Abs File)
  }

parseGeneratedSettings :: Parser GeneratedSettings
parseGeneratedSettings = do
  derivationsFile <-
    filePathSetting
      [ help "The derivations to look through, by the paths of their .drv files, one per line",
        name "derivations-file"
      ]
  madeFile <-
    filePathSetting
      [ help "The store paths known already to be made of modules, one per line, which it writes first",
        name "made-file"
      ]
  outFile <-
    filePathSetting
      [ help "Where to write the store paths NixOS made of its modules, one per line",
        name "out-file"
      ]
  pure
    GeneratedSettings
      { generatedSettingsDerivationsFile = derivationsFile,
        generatedSettingsMadeFile = madeFile,
        generatedSettingsOutFile = outFile
      }

data NoticeSettings = NoticeSettings
  { noticeSettingsLicense :: !Text,
    noticeSettingsTextDir :: !(Path Abs Dir),
    noticeSettingsTemplateDir :: !(Path Abs Dir),
    noticeSettingsCopyrightFile :: !(Path Abs File),
    noticeSettingsOutFile :: !(Path Abs File)
  }

parseNoticeSettings :: Parser NoticeSettings
parseNoticeSettings = do
  license <-
    setting
      [ help "The SPDX identifier of the license",
        reader str,
        name "license",
        metavar "IDENTIFIER"
      ]
  textDir <-
    directoryPathSetting
      [ help "The license texts as SPDX lists them, each named for its identifier",
        name "text-dir"
      ]
  templateDir <-
    directoryPathSetting
      [ help "The templates SPDX matches license texts with, each named for the identifier of its license",
        name "template-dir"
      ]
  copyrightFile <-
    filePathSetting
      [ help "The copyright the notice begins with",
        name "copyright-file"
      ]
  outFile <-
    filePathSetting
      [ help "Where to write the notice",
        name "out-file"
      ]
  pure
    NoticeSettings
      { noticeSettingsLicense = license,
        noticeSettingsTextDir = textDir,
        noticeSettingsTemplateDir = templateDir,
        noticeSettingsCopyrightFile = copyrightFile,
        noticeSettingsOutFile = outFile
      }
