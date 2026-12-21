{-# LANGUAGE ApplicativeDo #-}

module Licensure.OptParse
  ( getInstructions,
    Instructions (..),
    ObligationsSettings (..),
    FulfilSettings (..),
    UnpackSettings (..),
    ExtractSettings (..),
    GeneratedSettings (..),
    ScanSettings (..),
  )
where

import qualified Data.Text as Text
import Licensure.Manifest (StorePath (..))
import Licensure.SourcePath (SourcePath, parseSourcePath)
import Licensure.Unpack (Extent (..))
import OptEnvConf
import Path
import Paths_licensure (version)

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Check the licenses of what a set of Nix packages distributes, in two stages: what we owe, and whether we pay it."

data Instructions
  = InstructionsObligations !ObligationsSettings
  | InstructionsFulfil !FulfilSettings
  | InstructionsUnpack !UnpackSettings
  | InstructionsExtract !ExtractSettings
  | InstructionsGenerated !GeneratedSettings
  | InstructionsScan !ScanSettings
  deriving (Show, Eq)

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
        command "unpack" "Unpack a source, or the files at its top alone, for both stages to read." $
          InstructionsUnpack <$> parseUnpackSettings,
        command "extract" "Unpack the files of a source that fulfilments name, beside what the unpack command unpacked of it." $
          InstructionsExtract <$> parseExtractSettings,
        command "generated" "Find the store paths NixOS made of its modules, rather than built of a source, among what a system is built from." $
          InstructionsGenerated <$> parseGeneratedSettings,
        command "scan" "Scan what a store path holds that the obligations command needs, which depends on that store path alone." $
          InstructionsScan <$> parseScanSettings
      ]

data ObligationsSettings = ObligationsSettings
  { obligationsSettingsManifestFile :: !(Path Abs File),
    obligationsSettingsClosureFile :: !(Path Abs File),
    obligationsSettingsScansFile :: !(Path Abs File),
    obligationsSettingsSourcesDir :: !(Path Abs Dir),
    obligationsSettingsOutFile :: !(Path Abs File)
  }
  deriving (Show, Eq)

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
      [ help "The scans of store paths that the scan command wrote, one directory per line",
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
  deriving (Show, Eq)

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

-- [check:tag UnpackCommands] nix/unpack.nix runs the unpack and extract
-- commands with these options, so the two must stay in step.
data UnpackSettings = UnpackSettings
  { unpackSettingsSource :: !StorePath,
    unpackSettingsExtent :: !Extent,
    unpackSettingsOutDir :: !(Path Abs Dir)
  }
  deriving (Show, Eq)

parseUnpackSettings :: Parser UnpackSettings
parseUnpackSettings = do
  source <- sourceSetting
  extent <-
    setting
      [ help "Unpack all of the source, rather than the files at its top alone",
        switch ExtentWhole,
        long "whole",
        valueWithShown (const "the files at its top alone") ExtentTop
      ]
  outDir <-
    directoryPathSetting
      [ help "Where to unpack the source",
        name "out-dir"
      ]
  pure
    UnpackSettings
      { unpackSettingsSource = source,
        unpackSettingsExtent = extent,
        unpackSettingsOutDir = outDir
      }

-- [check:ref GoldenDocumentation]
{-# ANN sourceSetting ("DisableMutations" :: String) #-}
sourceSetting :: Parser StorePath
sourceSetting =
  StorePath . Text.pack
    <$> setting
      [ help "The source, by its store path: a directory, or an archive such as a tarball",
        reader str,
        metavar "STORE_PATH",
        name "src"
      ]

data ExtractSettings = ExtractSettings
  { extractSettingsSource :: !StorePath,
    extractSettingsFiles :: ![SourcePath],
    extractSettingsUnpackedDir :: !(Maybe (Path Abs Dir)),
    extractSettingsOutDir :: !(Path Abs Dir)
  }
  deriving (Show, Eq)

parseExtractSettings :: Parser ExtractSettings
parseExtractSettings = do
  source <- sourceSetting
  files <-
    many $
      setting
        [ help "A file to unpack, by its path inside the root of the source",
          reader (eitherReader (parseSourcePath . Text.pack)),
          option,
          long "file",
          metavar "PATH"
        ]
  unpackedDir <-
    optional $
      directoryPathSetting
        [ help "What the unpack command unpacked of the source, to link beside the files",
          name "unpacked-dir"
        ]
  outDir <-
    directoryPathSetting
      [ help "Where to put the files, beside links to what was unpacked of the source",
        name "out-dir"
      ]
  pure
    ExtractSettings
      { extractSettingsSource = source,
        extractSettingsFiles = files,
        extractSettingsUnpackedDir = unpackedDir,
        extractSettingsOutDir = outDir
      }

data GeneratedSettings = GeneratedSettings
  { generatedSettingsDerivationsFile :: !(Path Abs File),
    generatedSettingsOutFile :: !(Path Abs File)
  }
  deriving (Show, Eq)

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

-- [check:tag ScanCommand] nix/obligations.nix runs the scan command with
-- these options, so the two must stay in step.
data ScanSettings = ScanSettings
  { scanSettingsStorePath :: !StorePath,
    scanSettingsOutDir :: !(Path Abs Dir)
  }
  deriving (Show, Eq)

parseScanSettings :: Parser ScanSettings
parseScanSettings = do
  storePath <-
    StorePath . Text.pack
      <$> setting
        [ help "The store path to scan",
          reader str,
          metavar "STORE_PATH",
          name "store-path"
        ]
  outDir <-
    directoryPathSetting
      [ help "Where to write what it holds",
        name "out-dir"
      ]
  pure
    ScanSettings
      { scanSettingsStorePath = storePath,
        scanSettingsOutDir = outDir
      }
