{-# LANGUAGE ApplicativeDo #-}

module Licensure.Store.OptParse
  ( getInstructions,
    Instructions (..),
    UnpackSettings (..),
    ExtractSettings (..),
    ScanSettings (..),
  )
where

import qualified Data.Text as Text
import Licensure.Store.SourcePath (SourcePath, parseSourcePath)
import Licensure.Store.StorePath (StorePath (..))
import Licensure.Store.Unpack (Extent (..))
import OptEnvConf
import Path
import Paths_licensure_store (version)

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Unpack the sources and scan the package outputs that licensure reads."

data Instructions
  = InstructionsUnpack !UnpackSettings
  | InstructionsExtract !ExtractSettings
  | InstructionsScan !ScanSettings
  deriving (Show, Eq)

instance HasParser Instructions where
  settingsParser = parseInstructions

-- [check:ref GoldenStoreDocumentation]
{-# ANN parseInstructions ("DisableMutations" :: String) #-}
parseInstructions :: Parser Instructions
parseInstructions =
  withoutConfig $
    commands
      [ command "unpack" "Unpack a source, or the files at its top alone, for both stages of licensure to read." $
          InstructionsUnpack <$> parseUnpackSettings,
        command "extract" "Unpack the files of a source that fulfilments name, beside what the unpack command unpacked of it." $
          InstructionsExtract <$> parseExtractSettings,
        command "scan" "Scan what a store path holds that the obligations command of licensure needs, which depends on that store path alone." $
          InstructionsScan <$> parseScanSettings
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

-- [check:ref GoldenStoreDocumentation]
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
