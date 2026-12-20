{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.CargoSourcesSpec (spec) where

import Control.Monad (forM_)
import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records (ChangedFile (..), ContentsChange (..), Executable (..), ModeChange (..), Record (..), readRecord)
import Licensure.Records.CargoSources
import Licensure.Records.Store
import Path
import Path.IO (canonicalizePath, createDirLink, createFileLink, ensureDir, listDirRecurRel, withSystemTempDir)
import qualified System.Posix.Files as Files
import Test.Syd

spec :: Spec
spec = do
  describe "nixWords" $
    it "takes the words of an attribute that is set, and none of one that is not given or empty" $
      map nixWords [Nothing, Just "", Just "1", Just "a  b"]
        `shouldBe` [Nothing, Nothing, Just ["1"], Just ["a", "b"]]

  describe "defaultFeaturesOf" $
    it "leaves out the default features where cargoBuildNoDefaultFeatures is set, as true is, and not where it is not given or empty, as false is" $
      map
        ( \value ->
            cargoFeatureFlags
              CargoFeatures
                { cargoFeaturesBuildFeatures = Nothing,
                  cargoFeaturesDefaultFeatures = defaultFeaturesOf value,
                  cargoFeaturesExtraArgs = [],
                  cargoFeaturesBuildFlags = []
                }
        )
        [Nothing, Just "", Just "1"]
        `shouldBe` [[], [], ["--no-default-features"]]

  describe "cargoFeatureFlags" $ do
    it "asks for the features that nixpkgs' buildRustPackage builds with" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Just ["a", "b"],
            cargoFeaturesDefaultFeatures = DefaultFeaturesLeftOut,
            cargoFeaturesExtraArgs = [],
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` ["--features=a,b", "--no-default-features"]

    it "takes from crane's extra arguments those that choose features, and no others" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "--locked -F x --features y --features=z --all-features --no-default-features --release",
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` ["--features", "x", "--features", "y", "--features=z", "--all-features", "--no-default-features"]

    it "takes the features of crane's extra arguments where they follow the short flag in the same argument" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "-Fx -F=y,z",
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` ["--features", "x", "--features", "y,z"]

    it "takes a short flag for features with nothing after it for no features" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "--locked -F",
            cargoFeaturesBuildFlags = []
          }
        `shouldBe` []

    it "asks for nothing where nothing is set, or set to nothing" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = nixWords (Just ""),
            cargoFeaturesDefaultFeatures = defaultFeaturesOf (Just ""),
            cargoFeaturesExtraArgs = fromMaybe [] (nixWords (Just "")),
            cargoFeaturesBuildFlags = fromMaybe [] (nixWords (Just ""))
          }
        `shouldBe` []

    it "takes from the build flags of nixpkgs' buildRustPackage those that choose features, and no others" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = [],
            cargoFeaturesBuildFlags = Text.words "--bin=dotenvy --features=cli --features x -F y --all-features --no-default-features -p z"
          }
        `shouldBe` ["--features=cli", "--features", "x", "--features", "y", "--all-features", "--no-default-features"]

    it "asks for the features of both crane's extra arguments and the build flags of nixpkgs' buildRustPackage" $
      cargoFeatureFlags
        CargoFeatures
          { cargoFeaturesBuildFeatures = Nothing,
            cargoFeaturesDefaultFeatures = DefaultFeaturesBuilt,
            cargoFeaturesExtraArgs = Text.words "--features=a",
            cargoFeaturesBuildFlags = Text.words "--features=b"
          }
        `shouldBe` ["--features=a", "--features=b"]

  describe "withCrateSources" $ do
    it "takes the source of a crate in the copy of cargoDeps at the top of the build, or named as one in it, to be where cargoDeps links it to, and that of a crate of the package or of one in the store to be itself" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        dir <- canonicalizePath tmp
        let store = dir </> [reldir|store|]
        let crate = store </> [reldir|00000000000000000000000000000000-crate-1.0|]
        let other = store </> [reldir|44444444444444444444444444444444-other-1.0|]
        let deps = store </> [reldir|11111111111111111111111111111111-vendor|]
        let buildTop = dir </> [reldir|build|]
        ensureDir (crate </> [reldir|inner|])
        ensureDir other
        ensureDir deps
        createDirLink crate (deps </> [reldir|crate-1.0|])
        -- A crate in the store is its own source, whatever a vendor
        -- directory holds of its name.
        createDirLink crate (deps </> [reldir|44444444444444444444444444444444-other-1.0|])
        ensureDir (buildTop </> [reldir|vendor/crate-1.0/inner|])
        ensureDir (buildTop </> [reldir|source|])
        let text :: Path Abs t -> Text
            text = Text.dropWhileEnd (== '/') . Text.pack . toFilePath
        let package :: Text -> Path Abs File -> JSON.Value
            package name manifest = JSON.object ["name" JSON..= name, "manifest_path" JSON..= text manifest]
        let withSource :: Text -> Path Abs File -> JSON.Value -> JSON.Value
            withSource name manifest src = JSON.object ["name" JSON..= name, "manifest_path" JSON..= text manifest, "src" JSON..= src, "changes" JSON..= JSON.Null]
        let vendoredManifest = buildTop </> [relfile|vendor/crate-1.0/Cargo.toml|]
        let innerManifest = buildTop </> [relfile|vendor/crate-1.0/inner/Cargo.toml|]
        let fetchedManifest = dir </> [relfile|registry/crate-1.0/Cargo.toml|]
        let ownManifest = buildTop </> [relfile|source/Cargo.toml|]
        let storeManifest = other </> [relfile|Cargo.toml|]
        let unnamed = JSON.object ["name" JSON..= ("no-manifest" :: Text)]
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = StoreDir (text store),
              cargoLayoutBuildTop = text buildTop,
              cargoLayoutCargoDeps = Just (text deps),
              cargoLayoutCargoVendorDir = Nothing
            }
          (dir </> [reldir|records|])
          ( JSON.object
              [ "packages" JSON..= [package "crate" vendoredManifest, package "inner" innerManifest, package "fetched" fetchedManifest, package "own" ownManifest, package "in-store" storeManifest, unnamed, JSON.Number 3],
                "version" JSON..= (1 :: Int)
              ]
          )
          `shouldReturn` JSON.object
            [ "packages"
                JSON..= [ withSource "crate" vendoredManifest (JSON.String (text crate)),
                          withSource "inner" innerManifest (JSON.String (text (crate </> [reldir|inner|]))),
                          withSource "fetched" fetchedManifest (JSON.String (text crate)),
                          withSource "own" ownManifest JSON.Null,
                          withSource "in-store" storeManifest (JSON.String (text other)),
                          unnamed,
                          JSON.Number 3
                        ],
              "version" JSON..= (1 :: Int)
            ]

    it "records how the build changed the copy of a crate that it compiles, by each file that differs from its source, whose symbolic links the copy follows, and records nothing of a copy that it did not change" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        dir <- canonicalizePath tmp
        let store = dir </> [reldir|store|]
        let edited = store </> [reldir|00000000000000000000000000000000-edited-1.0|]
        let untouched = store </> [reldir|55555555555555555555555555555555-untouched-1.0|]
        let deps = store </> [reldir|11111111111111111111111111111111-vendor|]
        let buildTop = dir </> [reldir|build|]
        let records = dir </> [reldir|records|]
        let editedCopy = buildTop </> [reldir|vendor/registry/edited-1.0|]
        let untouchedCopy = buildTop </> [reldir|vendor/registry/untouched-1.0|]
        let write :: Path Abs Dir -> Path Rel File -> SB.ByteString -> IO ()
            write root path contents = do
              let file = root </> path
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let text :: Path Abs t -> Text
            text = Text.dropWhileEnd (== '/') . Text.pack . toFilePath
        let dependency = TE.encodeUtf8 (text (store </> [reldir|33333333333333333333333333333333-dependency|]))
        ensureDir (deps </> [reldir|registry|])
        createDirLink edited (deps </> [reldir|registry/edited-1.0|])
        createDirLink untouched (deps </> [reldir|registry/untouched-1.0|])
        forM_ [edited, editedCopy] $ \root -> do
          write root [relfile|same.rs|] "same\n"
          write root [relfile|target.rs|] "target\n"
        write edited [relfile|linked.rs|] "same\n"
        createFileLink [relfile|same.rs|] (editedCopy </> [relfile|linked.rs|])
        write edited [relfile|src/lib.rs|] "a\n"
        write editedCopy [relfile|src/lib.rs|] (SB.concat ["a\n", dependency, "\n"])
        write edited [relfile|removed.rs|] "removed\n"
        write editedCopy [relfile|added.rs|] "added\n"
        forM_ [edited, editedCopy] $ \root -> write root [relfile|build.sh|] "build\n"
        Files.setFileMode (fromAbsFile (editedCopy </> [relfile|build.sh|])) 0o755
        createFileLink [relfile|target.rs|] (edited </> [relfile|alias.rs|])
        write editedCopy [relfile|alias.rs|] "target\n"
        createFileLink [relfile|target.rs|] (edited </> [relfile|edited-alias.rs|])
        write editedCopy [relfile|edited-alias.rs|] "target\nedited\n"
        forM_ [untouched, untouchedCopy] $ \root -> write root [relfile|src/lib.rs|] "untouched\n"
        let package :: Text -> Path Abs Dir -> JSON.Value
            package name crate = JSON.object ["name" JSON..= name, "manifest_path" JSON..= text (crate </> [relfile|Cargo.toml|])]
        let withChanges :: Text -> Path Abs Dir -> Path Abs Dir -> JSON.Value -> JSON.Value
            withChanges name crate src changes = JSON.object ["name" JSON..= name, "manifest_path" JSON..= text (crate </> [relfile|Cargo.toml|]), "src" JSON..= text src, "changes" JSON..= changes]
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = StoreDir (text store),
              cargoLayoutBuildTop = text buildTop,
              cargoLayoutCargoDeps = Just (text deps),
              cargoLayoutCargoVendorDir = Nothing
            }
          records
          (JSON.object ["packages" JSON..= [package "edited" editedCopy, package "untouched" untouchedCopy]])
          `shouldReturn` JSON.object
            [ "packages"
                JSON..= [ withChanges "edited" editedCopy edited (JSON.String (text (records </> [reldir|registry/edited-1.0|]))),
                          withChanges "untouched" untouchedCopy untouched JSON.Null
                        ]
            ]
        let changed :: Text -> ContentsChange -> ModeChange -> ChangedFile
            changed path contents mode =
              ChangedFile
                { changedFilePath = path,
                  changedFileContents = contents,
                  changedFileMode = mode
                }
        readRecord (records </> [reldir|registry/edited-1.0|])
          `shouldReturn` ( Record
                             { recordPatches = Just [],
                               recordFiles =
                                 [ changed "added.rs" ContentsChangeDiffed (ModeChangeCreated ExecutableForbidden),
                                   changed "build.sh" ContentsChangeNone (ModeChangeSwitched ExecutableForbidden ExecutableAllowed),
                                   changed "edited-alias.rs" ContentsChangeDiffed ModeChangeNone,
                                   changed "linked.rs" ContentsChangeDiffed ModeChangeNone,
                                   changed "removed.rs" ContentsChangeDiffed (ModeChangeRemoved ExecutableForbidden),
                                   changed "src/lib.rs" ContentsChangeDiffed ModeChangeNone
                                 ],
                               recordEditedFiles = Just ["added.rs", "build.sh", "edited-alias.rs", "linked.rs", "removed.rs", "src/lib.rs"],
                               recordSourceSubdir = Nothing
                             },
                           [ "diff --git a/added.rs b/added.rs\nnew file mode 100644\n--- a/added.rs\n+++ b/added.rs\n@@ -0,0 +1 @@\n+added\n",
                             "diff --git a/build.sh b/build.sh\nold mode 100644\nnew mode 100755\n",
                             "--- a/edited-alias.rs\n+++ b/edited-alias.rs\n@@ -1 +1,2 @@\n target\n+edited\n",
                             "--- a/linked.rs\n+++ b/linked.rs\n@@ -1 +1 @@\n-same\n+symbolic link to same.rs\n",
                             "diff --git a/removed.rs b/removed.rs\ndeleted file mode 100644\n--- a/removed.rs\n+++ b/removed.rs\n@@ -1 +0,0 @@\n-removed\n",
                             SB.concat ["--- a/src/lib.rs\n+++ b/src/lib.rs\n@@ -1 +1,2 @@\n a\n+", TE.encodeUtf8 (text store), "/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-dependency\n"]
                           ]
                         )
        fmap fst (listDirRecurRel records)
          `shouldReturn` [[reldir|registry/|], [reldir|registry/edited-1.0/|], [reldir|registry/edited-1.0/diffs/|]]

    it "takes the source of a crate to be where crane's vendor directory links its name to, and takes nothing at the top of the build for a copy of cargoDeps where that is no directory" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        dir <- canonicalizePath tmp
        let store = dir </> [reldir|store|]
        let crate = store </> [reldir|00000000000000000000000000000000-crate-1.0|]
        let vendorDir = store </> [reldir|22222222222222222222222222222222-vendor-cargo-deps|]
        let tarball = store </> [relfile|33333333333333333333333333333333-cargo-deps.tar.gz|]
        ensureDir crate
        ensureDir vendorDir
        createDirLink crate (vendorDir </> [reldir|crate-1.0|])
        SB.writeFile (fromAbsFile tarball) ""
        let text :: Path Abs t -> Text
            text = Text.dropWhileEnd (== '/') . Text.pack . toFilePath
        let manifest = text (dir </> [relfile|build/cargo-deps.tar.gz/crate-1.0/Cargo.toml|])
        let withSrc :: Maybe JSON.Value -> JSON.Value
            withSrc src = JSON.object ["packages" JSON..= [JSON.object (("manifest_path" JSON..= manifest) : maybe [] (\value -> ["src" JSON..= value, "changes" JSON..= JSON.Null]) src)]]
        let layout =
              CargoLayout
                { cargoLayoutStoreDir = StoreDir (text store),
                  cargoLayoutBuildTop = text (dir </> [reldir|build|]),
                  cargoLayoutCargoDeps = Nothing,
                  cargoLayoutCargoVendorDir = Nothing
                }
        mapM
          (\cargoLayout -> withCrateSources cargoLayout (dir </> [reldir|records|]) (withSrc Nothing))
          [ layout {cargoLayoutCargoVendorDir = Just (text vendorDir)},
            layout {cargoLayoutCargoDeps = Just (text tarball)}
          ]
          `shouldReturn` [withSrc (Just (JSON.String (text crate))), withSrc (Just JSON.Null)]

    it "leaves what is not cargo metadata with packages as it is" $
      withSystemTempDir "cargo-sources" $ \tmp -> do
        let layout =
              CargoLayout
                { cargoLayoutStoreDir = StoreDir (Text.pack (fromAbsDir tmp)),
                  cargoLayoutBuildTop = Text.pack (fromAbsDir tmp),
                  cargoLayoutCargoDeps = Nothing,
                  cargoLayoutCargoVendorDir = Nothing
                }
        let notMetadata = [JSON.String "metadata", JSON.object ["version" JSON..= (1 :: Int)], JSON.object ["packages" JSON..= JSON.Null]]
        mapM (withCrateSources layout tmp) notMetadata `shouldReturn` notMetadata

    it "fails on a vendor directory whose path is not absolute, as no path in the store is" $
      withSystemTempDir "cargo-sources" $ \tmp ->
        withCrateSources
          CargoLayout
            { cargoLayoutStoreDir = StoreDir (Text.pack (fromAbsDir tmp)),
              cargoLayoutBuildTop = Text.pack (fromAbsDir tmp),
              cargoLayoutCargoDeps = Nothing,
              cargoLayoutCargoVendorDir = Just "vendor"
            }
          tmp
          (JSON.object ["packages" JSON..= [JSON.object ["manifest_path" JSON..= ("/build/crate-1.0/Cargo.toml" :: Text)]]])
          `shouldThrow` (== userError "licensure-records: the vendored path vendor/crate-1.0 is not absolute.")
