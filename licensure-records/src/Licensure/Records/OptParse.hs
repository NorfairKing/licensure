{-# LANGUAGE ApplicativeDo #-}

module Licensure.Records.OptParse
  ( getInstructions,
    Instructions (..),
    LateSettings (..),
    PatchedSettings (..),
    CargoSourcesSettings (..),
    BootSettings (..),
    FingerprintSettings (..),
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

instance HasParser Instructions where
  settingsParser =
    withoutConfig $
      commands
        [ command "late" "Record what nixpkgs edits in what a package installs after building it." $
            InstructionsLate <$> parseLateSettings,
          command "patched" "Record how the patch phase of a package changed its source, from fingerprints of it." $
            InstructionsPatched <$> parsePatchedSettings,
          command "cargo-metadata" "Ask cargo metadata about the crates of a Rust package, as its build builds them, and say where the source of each is in the store." $
            InstructionsCargoSources <$> parseCargoSourcesSettings,
          command "boot" "Lay out the boot libraries of a GHC, their sources and the records of how its build changes them." $
            InstructionsBoot <$> parseBootSettings,
          command "fingerprint" "Fingerprint every file of a source root, to tell what a build changes in it." $
            InstructionsFingerprint <$> parseFingerprintSettings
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

data PatchedSettings = PatchedSettings
  { patchedSettingsUnpackedFile :: !(Path Abs File),
    patchedSettingsBeforePatchesFile :: !(Path Abs File),
    patchedSettingsAfterPatchesFile :: !(Path Abs File),
    patchedSettingsPatchedFile :: !(Path Abs File),
    patchedSettingsPatchesFile :: !(Path Abs File),
    patchedSettingsPristineDir :: !(Path Abs Dir),
    patchedSettingsRootDir :: !(Path Abs Dir),
    patchedSettingsStoreDir :: !(Path Abs Dir),
    patchedSettingsOutDir :: !(Path Abs Dir)
  }

parsePatchedSettings :: Parser PatchedSettings
parsePatchedSettings = do
  unpackedFile <-
    filePathSetting
      [ help "The fingerprints of the source root as unpacking alone leaves it",
        name "unpacked-file"
      ]
  beforePatchesFile <-
    filePathSetting
      [ help "The fingerprints of the source root right before the patches are applied, if they were taken",
        name "before-patches-file"
      ]
  afterPatchesFile <-
    filePathSetting
      [ help "The fingerprints of the source root right after the patches are applied, if they were taken",
        name "after-patches-file"
      ]
  patchedFile <-
    filePathSetting
      [ help "The fingerprints of the source root after the patch phase",
        name "patched-file"
      ]
  patchesFile <-
    filePathSetting
      [ help "The names of the patches applied, one per line",
        name "patches-file"
      ]
  pristineDir <-
    directoryPathSetting
      [ help "The source root as unpacking alone leaves it",
        name "pristine-dir"
      ]
  rootDir <-
    directoryPathSetting
      [ help "The source root after the patch phase",
        name "root-dir"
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
    PatchedSettings
      { patchedSettingsUnpackedFile = unpackedFile,
        patchedSettingsBeforePatchesFile = beforePatchesFile,
        patchedSettingsAfterPatchesFile = afterPatchesFile,
        patchedSettingsPatchedFile = patchedFile,
        patchedSettingsPatchesFile = patchesFile,
        patchedSettingsPristineDir = pristineDir,
        patchedSettingsRootDir = rootDir,
        patchedSettingsStoreDir = storeDir,
        patchedSettingsOutDir = outDir
      }

data CargoSourcesSettings = CargoSourcesSettings
  { cargoSourcesSettingsTarget :: !Text,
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

data FingerprintSettings = FingerprintSettings
  { fingerprintSettingsDir :: !Text,
    fingerprintSettingsTopsFrom :: !(Maybe Text),
    fingerprintSettingsOutFile :: !(Path Abs File)
  }

parseFingerprintSettings :: Parser FingerprintSettings
parseFingerprintSettings = do
  dir <-
    setting
      [ help "The source root",
        reader str,
        option,
        long "dir",
        metavar "PATH"
      ]
  topsFrom <-
    optional $
      setting
        [ help "A directory whose entries name the only tops of the source root to fingerprint, where it is the build directory itself, so that the files of the build are left out",
          reader str,
          option,
          long "tops-from",
          metavar "PATH"
        ]
  outFile <-
    filePathSetting
      [ help "Where to write the fingerprints",
        name "out-file"
      ]
  pure
    FingerprintSettings
      { fingerprintSettingsDir = dir,
        fingerprintSettingsTopsFrom = topsFrom,
        fingerprintSettingsOutFile = outFile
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
