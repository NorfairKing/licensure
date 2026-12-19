{-# LANGUAGE ApplicativeDo #-}

module Licensure.OptParse
  ( getInstructions,
    Instructions (..),
    ObligationsSettings (..),
    FulfilSettings (..),
    UnpackSettings (..),
    ExtractSettings (..),
    GeneratedSettings (..),
  )
where

import OptEnvConf
import Path
import Paths_licensure (version)

-- Only --help shows this description, and no test runs the program.
{-# ANN getInstructions ("DisableMutations" :: String) #-}
getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Check the licenses of what a set of Nix packages distributes, in two stages: what we owe, and whether we pay it."

data Instructions
  = InstructionsObligations !ObligationsSettings
  | InstructionsFulfil !FulfilSettings
  | InstructionsUnpack !UnpackSettings
  | InstructionsExtract !ExtractSettings
  | InstructionsGenerated !GeneratedSettings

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
        command "unpack" "Unpack the sources of the packages that can be parts, for both stages to read." $
          InstructionsUnpack <$> parseUnpackSettings,
        command "extract" "Unpack the files that fulfilments name, beside what is unpacked of each source already." $
          InstructionsExtract <$> parseExtractSettings,
        command "generated" "Find the store paths NixOS made of its modules, rather than built of a source, among what a system is built from." $
          InstructionsGenerated <$> parseGeneratedSettings
      ]

data ObligationsSettings = ObligationsSettings
  { obligationsSettingsManifestFile :: !(Path Abs File),
    obligationsSettingsClosureFile :: !(Path Abs File),
    obligationsSettingsSourcesDir :: !(Path Abs Dir),
    obligationsSettingsOutFile :: !(Path Abs File)
  }

-- [check:ref GoldenDocumentation]
{-# ANN parseObligationsSettings ("DisableMutations" :: String) #-}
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
        obligationsSettingsSourcesDir = sourcesDir,
        obligationsSettingsOutFile = outFile
      }

data FulfilSettings = FulfilSettings
  { fulfilSettingsObligationsFile :: !(Path Abs File),
    fulfilSettingsFulfilmentsFile :: !(Path Abs File),
    fulfilSettingsSourcesDir :: !(Path Abs Dir),
    fulfilSettingsOutFile :: !(Path Abs File)
  }

-- [check:ref GoldenDocumentation]
{-# ANN parseFulfilSettings ("DisableMutations" :: String) #-}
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
    [ help "The unpacked sources, each in a directory named for its store path",
      name "sources-dir"
    ]

data UnpackSettings = UnpackSettings
  { unpackSettingsManifestFile :: !(Path Abs File),
    unpackSettingsClosureFile :: !(Path Abs File),
    unpackSettingsCodeKeysFile :: !(Path Abs File),
    unpackSettingsUsedFile :: !(Path Abs File),
    unpackSettingsOutDir :: !(Path Abs Dir)
  }

-- [check:ref GoldenDocumentation]
{-# ANN parseUnpackSettings ("DisableMutations" :: String) #-}
parseUnpackSettings :: Parser UnpackSettings
parseUnpackSettings = do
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
  codeKeysFile <-
    filePathSetting
      [ help "The keys of the packages found as code, whose code can be shipped, as a JSON list",
        name "code-keys-file"
      ]
  usedFile <-
    filePathSetting
      [ help "The names of the parts that an override says are used, as a JSON list",
        name "used-file"
      ]
  outDir <-
    directoryPathSetting
      [ help "Where to unpack each source, in a directory named for its store path",
        name "out-dir"
      ]
  pure
    UnpackSettings
      { unpackSettingsManifestFile = manifestFile,
        unpackSettingsClosureFile = closureFile,
        unpackSettingsCodeKeysFile = codeKeysFile,
        unpackSettingsUsedFile = usedFile,
        unpackSettingsOutDir = outDir
      }

data ExtractSettings = ExtractSettings
  { extractSettingsSourcesDir :: !(Path Abs Dir),
    extractSettingsExtractionsFile :: !(Path Abs File),
    extractSettingsOutDir :: !(Path Abs Dir)
  }

-- [check:ref GoldenDocumentation]
{-# ANN parseExtractSettings ("DisableMutations" :: String) #-}
parseExtractSettings :: Parser ExtractSettings
parseExtractSettings = do
  sourcesDir <- sourcesDirSetting
  extractionsFile <-
    filePathSetting
      [ help "The files to unpack of each source, as a JSON list of objects with its src and files",
        name "extractions-file"
      ]
  outDir <-
    directoryPathSetting
      [ help "Where to put the unpacked sources with the files that fulfilments name beside them",
        name "out-dir"
      ]
  pure
    ExtractSettings
      { extractSettingsSourcesDir = sourcesDir,
        extractSettingsExtractionsFile = extractionsFile,
        extractSettingsOutDir = outDir
      }

data GeneratedSettings = GeneratedSettings
  { generatedSettingsDerivationsFile :: !(Path Abs File),
    generatedSettingsOutFile :: !(Path Abs File)
  }

-- [check:ref GoldenDocumentation]
{-# ANN parseGeneratedSettings ("DisableMutations" :: String) #-}
parseGeneratedSettings :: Parser GeneratedSettings
parseGeneratedSettings = do
  derivationsFile <-
    filePathSetting
      [ help "The derivations to look through, by the paths of their .drv files, one per line",
        name "derivations-file"
      ]
  outFile <-
    filePathSetting
      [ help "Where to write the store paths NixOS made of its modules, one per line",
        name "out-file"
      ]
  pure
    GeneratedSettings
      { generatedSettingsDerivationsFile = derivationsFile,
        generatedSettingsOutFile = outFile
      }
