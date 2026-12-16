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
  )
where

import Data.Text (Text)
import OptEnvConf
import Path
import Paths_licensure_records (version)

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
          command "fingerprint" "Fingerprint every file of the source root of a build, to tell what it changes in it." $
            InstructionsFingerprint <$> parseFingerprintSettings,
          command "pristine" "Note the source root that unpacking alone leaves, in a build directory of its own, and fingerprint it." $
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

buildDirSetting :: Parser (Path Abs Dir)
buildDirSetting =
  directoryPathSetting
    [ help "The build directory, that the source root is in",
      name "build-dir"
    ]

data PristineSettings = PristineSettings
  { pristineSettingsWorkDir :: !(Path Abs Dir),
    pristineSettingsSourceRoot :: !(Path Abs Dir)
  }

parsePristineSettings :: Parser PristineSettings
parsePristineSettings = do
  workDir <- workDirSetting
  sourceRoot <-
    directoryPathSetting
      [ help "The source root that unpacking left, in the directory pristine of the work directory",
        name "source-root"
      ]
  pure
    PristineSettings
      { pristineSettingsWorkDir = workDir,
        pristineSettingsSourceRoot = sourceRoot
      }

data FingerprintSettings = FingerprintSettings
  { fingerprintSettingsWorkDir :: !(Path Abs Dir),
    fingerprintSettingsBuildDir :: !(Path Abs Dir),
    fingerprintSettingsName :: !Text
  }

parseFingerprintSettings :: Parser FingerprintSettings
parseFingerprintSettings = do
  workDir <- workDirSetting
  buildDir <- buildDirSetting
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
        fingerprintSettingsBuildDir = buildDir,
        fingerprintSettingsName = fingerprintName
      }

data PatchedSettings = PatchedSettings
  { patchedSettingsWorkDir :: !(Path Abs Dir),
    patchedSettingsBuildDir :: !(Path Abs Dir),
    patchedSettingsPackage :: !Text,
    patchedSettingsPatches :: ![Text],
    patchedSettingsStoreDir :: !(Path Abs Dir),
    patchedSettingsOutputDirs :: ![Path Abs Dir],
    patchedSettingsOutDir :: !(Path Abs Dir)
  }

parsePatchedSettings :: Parser PatchedSettings
parsePatchedSettings = do
  workDir <- workDirSetting
  buildDir <- buildDirSetting
  package <-
    setting
      [ help "The name of the package, to say which one a problem is with",
        reader str,
        option,
        long "package",
        metavar "NAME"
      ]
  patches <-
    many $
      setting
        [ help "The name of a patch applied, in the order they are",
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
        [ help "An output of the build, which is to be made, though the record is written to one of them alone",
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
        patchedSettingsBuildDir = buildDir,
        patchedSettingsPackage = package,
        patchedSettingsPatches = patches,
        patchedSettingsStoreDir = storeDir,
        patchedSettingsOutputDirs = outputDirs,
        patchedSettingsOutDir = outDir
      }

data CargoSourcesSettings = CargoSourcesSettings
  { cargoSourcesSettingsTarget :: !Text,
    cargoSourcesSettingsSubdir :: !(Maybe Text),
    cargoSourcesSettingsBuildFeatures :: !(Maybe Text),
    cargoSourcesSettingsNoDefaultFeatures :: !(Maybe Text),
    cargoSourcesSettingsExtraArgs :: !(Maybe Text),
    cargoSourcesSettingsBuildTop :: !Text,
    cargoSourcesSettingsCargoDeps :: !(Maybe Text),
    cargoSourcesSettingsCargoVendorDir :: !(Maybe Text),
    cargoSourcesSettingsOutFile :: !(Path Abs File)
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
  buildFeatures <- optionalText "cargo-build-features" "The cargoBuildFeatures of the package, as nixpkgs' buildRustPackage sets it"
  noDefaultFeatures <- optionalText "cargo-build-no-default-features" "The cargoBuildNoDefaultFeatures of the package, as nixpkgs' buildRustPackage sets it"
  extraArgs <- optionalText "cargo-extra-args" "The cargoExtraArgs of the package, as crane sets it"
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
  cargoVendorDir <-
    optional $
      setting
        [ help "The cargoVendorDir of the package, as crane sets it",
          reader str,
          option,
          long "cargo-vendor-dir",
          metavar "PATH"
        ]
  outFile <-
    filePathSetting
      [ help "Where to write what cargo metadata says, with the store path of the source of each crate as src",
        name "out-file"
      ]
  pure
    CargoSourcesSettings
      { cargoSourcesSettingsTarget = target,
        cargoSourcesSettingsSubdir = subdir,
        cargoSourcesSettingsBuildFeatures = buildFeatures,
        cargoSourcesSettingsNoDefaultFeatures = noDefaultFeatures,
        cargoSourcesSettingsExtraArgs = extraArgs,
        cargoSourcesSettingsBuildTop = buildTop,
        cargoSourcesSettingsCargoDeps = cargoDeps,
        cargoSourcesSettingsCargoVendorDir = cargoVendorDir,
        cargoSourcesSettingsOutFile = outFile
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
      [ help "The records of how the build of the GHC changes its source, one per line",
        name "records-file"
      ]
  workDir <-
    directoryPathSetting
      [ help "Where to unpack the source, if it is a tarball",
        name "work-dir"
      ]
  outDir <-
    directoryPathSetting
      [ help "Where to lay them out",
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
