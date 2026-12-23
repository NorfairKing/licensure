{-# LANGUAGE ApplicativeDo #-}

module Licensure.Records.OptParse
  ( getInstructions,
    Instructions (..),
    LateSettings (..),
    PatchedSettings (..),
    CargoSourcesSettings (..),
    BootSettings (..),
    FingerprintSettings (..),
    PristineSettings (..),
    PrepareSettings (..),
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Licensure.Records.CargoSources (DefaultFeatures, defaultFeaturesOf, nixWords)
import OptEnvConf
import Path
import Paths_licensure_records (version)

-- [check:ref GoldenRecordsDocumentation]
{-# ANN module ("DisableMutations" :: String) #-}

getInstructions :: IO Instructions
getInstructions = runSettingsParser version "Write records of how nixpkgs changes what it builds, for licensure."

data Instructions
  = InstructionsLate !LateSettings
  | InstructionsPatched !PatchedSettings
  | InstructionsCargoSources !CargoSourcesSettings
  | InstructionsBoot !BootSettings
  | InstructionsFingerprint !FingerprintSettings
  | InstructionsPristine !PristineSettings
  | InstructionsPrepare !PrepareSettings

instance HasParser Instructions where
  settingsParser =
    withoutConfig $
      commands
        [ command "late" "Record what nixpkgs edits in what a package installs after building it." $
            InstructionsLate <$> parseLateSettings,
          command "patched" "Record how the patch phase of a package changed its source, from the fingerprints taken of it." $
            InstructionsPatched <$> parsePatchedSettings,
          command "cargo-metadata" "Ask cargo metadata about the crates of a Rust package, as its build builds them, and say where the source of each is in the store." $
            InstructionsCargoSources <$> parseCargoSourcesSettings,
          command "boot" "Lay out the boot libraries of a GHC, their sources and the records of how its build changes them." $
            InstructionsBoot <$> parseBootSettings,
          command "fingerprint" "Fingerprint every file of the source of a build, from the top of what unpacking created, to tell what it changes in it." $
            InstructionsFingerprint <$> parseFingerprintSettings,
          command "prepare" "Make the directories that unpacking alone runs in and unpacks into, in place of the top of the build and its outputs." $
            InstructionsPrepare <$> parsePrepareSettings,
          command "pristine" "Note the source root that unpacking alone leaves, in a build directory of its own, and fingerprint the source from the top of what unpacking created." $
            InstructionsPristine <$> parsePristineSettings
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

-- | Where the records of a package's build keep what they find as it goes:
-- the source root that unpacking leaves, and the fingerprints of it.
workDirSetting :: Parser (Path Abs Dir)
workDirSetting =
  directoryPathSetting
    [ help "Where to keep what is found of the build as it goes",
      name "work-dir"
    ]

sourceRootSetting :: Parser (Path Abs Dir)
sourceRootSetting =
  directoryPathSetting
    [ help "The source root, which the build unpacked its src to",
      name "source-root"
    ]

sourceRootNameSetting :: Parser Text
sourceRootNameSetting =
  setting
    [ help "The source root, as stdenv's sourceRoot names it once unpacking is done",
      reader str,
      option,
      long "source-root-name",
      metavar "PATH"
    ]

data PrepareSettings = PrepareSettings
  { prepareSettingsPristineTop :: !(Path Abs Dir),
    prepareSettingsOutputDirs :: ![Path Abs Dir]
  }

parsePrepareSettings :: Parser PrepareSettings
parsePrepareSettings = do
  pristineTop <-
    directoryPathSetting
      [ help "The directory that unpacking alone runs in, in place of the top of the build",
        name "pristine-top"
      ]
  outputDirs <-
    many $
      directoryPathSetting
        [ help "A directory that unpacking alone takes for an output of the build",
          option,
          long "output-dir",
          metavar "DIR"
        ]
  pure
    PrepareSettings
      { prepareSettingsPristineTop = pristineTop,
        prepareSettingsOutputDirs = outputDirs
      }

data PristineSettings = PristineSettings
  { pristineSettingsWorkDir :: !(Path Abs Dir),
    pristineSettingsSourceRoot :: !(Path Abs Dir),
    pristineSettingsSourceRootName :: !Text,
    pristineSettingsBuildTop :: !(Path Abs Dir)
  }

parsePristineSettings :: Parser PristineSettings
parsePristineSettings = do
  workDir <- workDirSetting
  sourceRoot <- sourceRootSetting
  sourceRootName <- sourceRootNameSetting
  buildTop <-
    directoryPathSetting
      [ help "The top of the build, before it unpacks anything there",
        name "build-top"
      ]
  pure
    PristineSettings
      { pristineSettingsWorkDir = workDir,
        pristineSettingsSourceRoot = sourceRoot,
        pristineSettingsSourceRootName = sourceRootName,
        pristineSettingsBuildTop = buildTop
      }

data FingerprintSettings = FingerprintSettings
  { fingerprintSettingsWorkDir :: !(Path Abs Dir),
    fingerprintSettingsSourceRoot :: !(Path Abs Dir),
    fingerprintSettingsSourceRootName :: !Text,
    fingerprintSettingsName :: !Text
  }

parseFingerprintSettings :: Parser FingerprintSettings
parseFingerprintSettings = do
  workDir <- workDirSetting
  sourceRoot <- sourceRootSetting
  sourceRootName <- sourceRootNameSetting
  fingerprintName <-
    setting
      [ help "What to call these fingerprints, by when they are taken",
        reader str,
        option,
        long "name",
        metavar "NAME"
      ]
  pure
    FingerprintSettings
      { fingerprintSettingsWorkDir = workDir,
        fingerprintSettingsSourceRoot = sourceRoot,
        fingerprintSettingsSourceRootName = sourceRootName,
        fingerprintSettingsName = fingerprintName
      }

data PatchedSettings = PatchedSettings
  { patchedSettingsWorkDir :: !(Path Abs Dir),
    patchedSettingsSourceRoot :: !(Path Abs Dir),
    patchedSettingsSourceRootName :: !Text,
    patchedSettingsPatches :: ![Text],
    patchedSettingsStoreDir :: !(Path Abs Dir),
    patchedSettingsOutputDirs :: ![Path Abs Dir],
    patchedSettingsOutDir :: !(Path Abs Dir)
  }

parsePatchedSettings :: Parser PatchedSettings
parsePatchedSettings = do
  workDir <- workDirSetting
  sourceRoot <- sourceRootSetting
  sourceRootName <- sourceRootNameSetting
  patches <-
    many $
      setting
        [ help "The name of a patch applied, in the order they are applied",
          reader str,
          option,
          long "patch",
          metavar "NAME"
        ]
  storeDir <-
    directoryPathSetting
      [ help "The directory of the Nix store",
        name "store-dir"
      ]
  outputDirs <-
    many $
      directoryPathSetting
        [ help "An output of the build, which Nix requires to exist, left empty but for the one the record goes to, --out-dir",
          option,
          long "output-dir",
          metavar "DIR"
        ]
  outDir <-
    directoryPathSetting
      [ help "Where to write the record",
        name "out-dir"
      ]
  pure
    PatchedSettings
      { patchedSettingsWorkDir = workDir,
        patchedSettingsSourceRoot = sourceRoot,
        patchedSettingsSourceRootName = sourceRootName,
        patchedSettingsPatches = patches,
        patchedSettingsStoreDir = storeDir,
        patchedSettingsOutputDirs = outputDirs,
        patchedSettingsOutDir = outDir
      }

data CargoSourcesSettings = CargoSourcesSettings
  { cargoSourcesSettingsTarget :: !Text,
    cargoSourcesSettingsSubdir :: !(Maybe Text),
    cargoSourcesSettingsBuildFeatures :: !(Maybe [Text]),
    cargoSourcesSettingsDefaultFeatures :: !DefaultFeatures,
    cargoSourcesSettingsExtraArgs :: ![Text],
    cargoSourcesSettingsBuildFlags :: ![Text],
    cargoSourcesSettingsBuildTop :: !Text,
    cargoSourcesSettingsCargoDeps :: !(Maybe Text),
    cargoSourcesSettingsOutDir :: !(Path Abs Dir)
  }

parseCargoSourcesSettings :: Parser CargoSourcesSettings
parseCargoSourcesSettings = do
  target <-
    setting
      [ help "The platform the package is built for, as rustc names it",
        reader str,
        option,
        long "target",
        metavar "TRIPLE"
      ]
  subdir <- optionalText "subdir" "The directory of the build that cargo is run in, as buildAndTestSubdir says"
  buildFeatures <- nixWords <$> optionalText "cargo-build-features" "The cargoBuildFeatures of the package, as nixpkgs' buildRustPackage sets it"
  defaultFeatures <- defaultFeaturesOf <$> optionalText "cargo-build-no-default-features" "The cargoBuildNoDefaultFeatures of the package, as nixpkgs' buildRustPackage sets it"
  extraArgs <- fromMaybe [] . nixWords <$> optionalText "cargo-extra-args" "The cargoExtraArgs of the package, as crane sets it"
  buildFlags <- fromMaybe [] . nixWords <$> optionalText "cargo-build-flags" "The cargoBuildFlags of the package, as nixpkgs' buildRustPackage sets it"
  buildTop <-
    setting
      [ help "The top of the build",
        reader str,
        option,
        long "build-top",
        metavar "PATH"
      ]
  cargoDeps <-
    optional $
      setting
        [ help "The cargoDeps of the package, as nixpkgs' buildRustPackage sets it",
          reader str,
          option,
          long "cargo-deps",
          metavar "PATH"
        ]
  outDir <-
    directoryPathSetting
      [ help "Where to write what cargo metadata says, with the source of each crate, and the records of how the build changed them",
        name "out-dir"
      ]
  pure
    CargoSourcesSettings
      { cargoSourcesSettingsTarget = target,
        cargoSourcesSettingsSubdir = subdir,
        cargoSourcesSettingsBuildFeatures = buildFeatures,
        cargoSourcesSettingsDefaultFeatures = defaultFeatures,
        cargoSourcesSettingsExtraArgs = extraArgs,
        cargoSourcesSettingsBuildFlags = buildFlags,
        cargoSourcesSettingsBuildTop = buildTop,
        cargoSourcesSettingsCargoDeps = cargoDeps,
        cargoSourcesSettingsOutDir = outDir
      }

data BootSettings = BootSettings
  { bootSettingsGhcDir :: !(Path Abs Dir),
    bootSettingsSource :: !Text,
    bootSettingsRecordsFile :: !(Path Abs File),
    bootSettingsWorkDir :: !(Path Abs Dir),
    bootSettingsOutDir :: !(Path Abs Dir)
  }

parseBootSettings :: Parser BootSettings
parseBootSettings = do
  ghcDir <-
    directoryPathSetting
      [ help "The GHC, whose package database lists its boot libraries",
        name "ghc-dir"
      ]
  source <-
    setting
      [ help "The source of the GHC: a directory, or a tarball",
        reader str,
        option,
        long "source",
        metavar "PATH"
      ]
  recordsFile <-
    filePathSetting
      [ help "A file listing the directories of the records of how the GHC's build changes its source, one per line",
        name "records-file"
      ]
  workDir <-
    directoryPathSetting
      [ help "Where to unpack the source, if it is a tarball",
        name "work-dir"
      ]
  outDir <-
    directoryPathSetting
      [ help "Where to lay out the boot libraries",
        name "out-dir"
      ]
  pure
    BootSettings
      { bootSettingsGhcDir = ghcDir,
        bootSettingsSource = source,
        bootSettingsRecordsFile = recordsFile,
        bootSettingsWorkDir = workDir,
        bootSettingsOutDir = outDir
      }

optionalText :: String -> String -> Parser (Maybe Text)
optionalText longName description =
  optional $
    setting
      [ help description,
        reader str,
        option,
        long longName,
        metavar "STR"
      ]
