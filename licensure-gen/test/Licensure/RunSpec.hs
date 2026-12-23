{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.RunSpec (spec) where

import Autodocodec
import Control.Exception (try)
import Control.Monad (forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List (stripPrefix)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure
import Licensure.Cargo
import Licensure.Changes
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Gen ()
import Licensure.Ghc (Boot (..))
import Licensure.License (Attested (..), Form (..), Obligation (..), Shown (..), Sourced (..))
import Licensure.Loader (LoadProblem (..))
import Licensure.Manifest
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Owe
import Licensure.Policy (Claim (..), Delivery (..), Setting (..))
import Licensure.Run
import Licensure.Scan (ClosureScan (..))
import Licensure.SourcePath (SourcePath (..))
import Licensure.TestUtils
import Path
import Path.IO (copyDirRecur', copyFile, createDirLink, createFileLink, ensureDir, removeFile, renameDir)
import Test.Syd
import Test.Syd.Path
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "renderLicensureFailure" $ do
    it "says what the problems of the runtime closure are, and then what is owed that cannot be, one a line" $
      pureGoldenStringFile "test_resources/run/failures/obligations.txt" $
        renderLicensureFailure $
          LicensureFailureObligations
            [ ClosureProblemSystemLibraryUnneeded "libcuda.so.1",
              ClosureProblemLoad (LoadProblemNotLoadable [absfile|/nix/store/h-a/lib/liba.so|]),
              ClosureProblemExtraRootUnneeded "release" "/nix/store/h-tool-1.drv"
            ]
            [OweProblemOpaque "vendoring"]

    it "says what is not a derivation" $
      pureGoldenStringFile "test_resources/run/failures/not-a-derivation.txt" $
        renderLicensureFailure (LicensureFailureNotADerivation (StorePath "/nix/store/h-a.drv"))

  describe "obligationsOutcome" $
    it "gives the obligations only where nothing is wrong, and otherwise every problem of the runtime closure and every problem of what is owed together" $
      let closureProblem = ClosureProblemSystemLibraryUnneeded "libcuda.so.1"
          oweProblem = OweProblemOpaque "vendoring"
          obligations = Obligations []
       in [ obligationsOutcome [] (Right obligations),
            obligationsOutcome [closureProblem] (Right obligations),
            obligationsOutcome [] (Left [oweProblem]),
            obligationsOutcome [closureProblem] (Left [oweProblem])
          ]
            `shouldBe` [ Right obligations,
                         Left (LicensureFailureObligations [closureProblem] []),
                         Left (LicensureFailureObligations [] [oweProblem]),
                         Left (LicensureFailureObligations [closureProblem] [oweProblem])
                       ]

  describe "unneededExtraRoots" $
    it "finds the extra roots of an act no output of which is in its runtime closure, and those that are no package found" $
      let package :: Text -> [Text] -> Package
          package name outputs =
            Package
              { packageKey = PackageKey (Text.concat ["/nix/store/h-", name, ".drv"]),
                packageName = PartName name,
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [Output output (StorePath (Text.concat ["/nix/store/h-", name, "-", output])) | output <- outputs],
                packageLinkedIn = LinkageLinkedIn,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindNix,
                packageCompiler = Nothing,
                packageCompilers = [],
                packageTools = [],
                packageBuiltFrom = BuiltFromSource,
                packageDefinedBy = DefinedByNixpkgs,
                packageDirect = DirectnessIndirect
              }
          act =
            Act
              { actRoots = [],
                actDelivery = DeliveryCopies,
                actTo = "recipients" :| [],
                actFound = [],
                actExtraRoots = ["/nix/store/h-spliced.drv", "/nix/store/h-split.drv", "/nix/store/h-unused.drv", "/nix/store/h-unknown.drv"],
                actParts = Map.empty,
                actClosure = StorePath "/nix/store/h-closure",
                actGenerated = [],
                actHandsOn = HandsOnClosure
              }
       in unneededExtraRoots
            [package "spliced" ["out"], package "split" ["dev", "lib"], package "unused" ["out"]]
            "release"
            act
            [StorePath "/nix/store/h-spliced-out", StorePath "/nix/store/h-split-lib"]
            `shouldBe` [ ClosureProblemExtraRootUnneeded "release" "/nix/store/h-unused.drv",
                         ClosureProblemExtraRootUnneeded "release" "/nix/store/h-unknown.drv"
                       ]

  describe "closureProblems" $
    it "finds what the dynamic loader cannot load, and the system libraries nothing needs from the system" $
      closureProblems
        emptyManifest {manifestSystemLibraries = Map.fromList [("libGL.so.1", "The system provides its driver."), ("libcuda.so.1", "The system provides its driver.")]}
        ClosureScan
          { closureScanLoads = Map.empty,
            closureScanShared = Set.empty,
            closureScanStatic = Set.empty,
            closureScanObject = Set.empty,
            closureScanScripts = Set.empty,
            closureScanUsedSystemLibraries = Set.singleton "libGL.so.1",
            closureScanProblems = [LoadProblemNotLoadable [absfile|/nix/store/h-a/lib/liba.so|]]
          }
        `shouldBe` [ ClosureProblemLoad (LoadProblemNotLoadable [absfile|/nix/store/h-a/lib/liba.so|]),
                     ClosureProblemSystemLibraryUnneeded "libcuda.so.1"
                   ]

  tempDirSpec "licensure" $ do
    describe "gatherOweInputs" $ do
      it "reads the foreign files of every unpacked Haskell package from its one cabal file, of its executables too where its programs are distributed or in the closure, with what those include beside themselves, and why it cannot where it cannot, those of every crate with a build script, and the root files of every source, and which of the records of how their sources change list a changed file" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/gather-owe-inputs|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        let crateWithBuildScript = tmp </> [reldir|store/h-k|]
        let changedRecord = tmp </> [reldir|store/h-a-changes|]
        let unchangedRecord = tmp </> [reldir|store/h-b-changes|]
        let crateWithout = tmp </> [reldir|store/h-l|]
        let storePathOf :: Path Abs Dir -> Text
            storePathOf = Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let package :: Text -> Text -> Package
            package name src =
              Package
                { packageKey = PackageKey name,
                  packageName = PartName name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just (StorePath src),
                  packageSourceSubdir = Nothing,
                  packageSources = [],
                  packageChanges = [],
                  packageOutputs = [],
                  packageLinkedIn = LinkageLinkedIn,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = PackageKindHaskell,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        let manifest =
              emptyManifest
                { manifestPackages =
                    [ (package "a" "/nix/store/h-a-1.tar.gz") {packageChanges = [StorePath (storePathOf changedRecord)]},
                      (package "b" "/nix/store/h-b-src") {packageChanges = [StorePath (storePathOf unchangedRecord)]},
                      package "n" "/nix/store/h-n-src",
                      package "u" "/nix/store/h-u-src",
                      (package "c" "/nix/store/h-c-src") {packageKind = PackageKindNix},
                      package "unpacked-nowhere" "/nix/store/h-gone",
                      (package "distributed-program" "/nix/store/h-p-src") {packageDistributed = DistributionGiven},
                      (package "shipped-program" "/nix/store/h-q-src") {packageOutputs = [Output "out" (StorePath "/nix/store/h-x")]},
                      (package "library-only" "/nix/store/h-r-src") {packageOutputs = [Output "out" (StorePath "/nix/store/h-not-in-closure")]},
                      (package "k" (storePathOf crateWithBuildScript)) {packageKind = PackageKindCrate},
                      (package "l" (storePathOf crateWithout)) {packageKind = PackageKindCrate}
                    ]
                }
        let scan =
              StoreScan
                { storeScanLoads = Map.fromList [(StorePath "/nix/store/h-p", Set.singleton (StorePath "/nix/store/h-x")), (StorePath "/nix/store/h-q", Set.singleton (StorePath "/nix/store/h-w"))],
                  storeScanShared = Set.singleton (StorePath "/nix/store/h-y"),
                  storeScanStatic = Set.singleton (StorePath "/nix/store/h-z"),
                  storeScanObject = Set.singleton (StorePath "/nix/store/h-o"),
                  storeScanScripts = Set.singleton (StorePath "/nix/store/h-s")
                }
        inputs <- gatherOweInputs manifest (Set.singleton (StorePath (storePathOf crateWithBuildScript))) Set.empty sourcesDir [StorePath "/nix/store/h-x"] scan
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [StorePath "/nix/store/h-x"],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.singleton (StorePath "/nix/store/h-y"),
              oweInputsStatic = Set.singleton (StorePath "/nix/store/h-z"),
              oweInputsObject = Set.singleton (StorePath "/nix/store/h-o"),
              oweInputsScripts = Set.singleton (StorePath "/nix/store/h-s"),
              oweInputsForeignSources =
                Map.fromList
                  [ (StorePath "/nix/store/h-a-1.tar.gz", ForeignSourceFiles (map SourcePath (["cbits/a.c", "cbits/a.h", "cbits/gone.c", "cbits/odd.x", "cbits/sub/deeper.txt", "cbits/sub/rel.def"] ++ map (Text.append "include/kinds/a.") ["S", "asm", "c", "cc", "cmm", "cpp", "cxx", "def", "hh", "hpp", "hxx", "inc", "s"] ++ ["include/x/y.h", "other/w.inc", "top.h"]))),
                    (StorePath "/nix/store/h-b-src", ForeignSourceSeveralCabalFiles ["b.cabal", "c.cabal"]),
                    (StorePath "/nix/store/h-n-src", ForeignSourceNoCabalFile),
                    (StorePath "/nix/store/h-u-src", ForeignSourceUnparseableCabalFile),
                    (StorePath "/nix/store/h-p-src", ForeignSourceFiles ["p.c"]),
                    (StorePath "/nix/store/h-q-src", ForeignSourceFiles ["p.c"]),
                    (StorePath "/nix/store/h-r-src", ForeignSourceFiles []),
                    (StorePath (storePathOf crateWithBuildScript), ForeignSourceFiles ["csrc/k.c", "vendor/v.h"]),
                    (StorePath (storePathOf crateWithout), ForeignSourceFiles [])
                  ],
              oweInputsRootFiles =
                Map.fromList
                  [ (StorePath "/nix/store/h-a-1.tar.gz", ["a.cabal", "top.h"]),
                    (StorePath "/nix/store/h-b-src", ["b.cabal", "c.cabal"]),
                    (StorePath "/nix/store/h-c-src", ["c.cabal"]),
                    (StorePath "/nix/store/h-n-src", ["README"]),
                    (StorePath "/nix/store/h-u-src", ["u.cabal"]),
                    (StorePath "/nix/store/h-p-src", ["p.c", "p.cabal"]),
                    (StorePath "/nix/store/h-q-src", ["p.c", "p.cabal"]),
                    (StorePath "/nix/store/h-r-src", ["p.c", "p.cabal"]),
                    (StorePath (storePathOf crateWithBuildScript), ["Cargo.toml", "LICENSE-MIT"]),
                    (StorePath (storePathOf crateWithout), ["Cargo.toml", "l.c"])
                  ],
              oweInputsChanged = Map.singleton (StorePath (storePathOf changedRecord)) ["cbits/a.c"],
              oweInputsCratesUncompared = Set.empty
            }

      it "reads as foreign the headers, templates, Objective-C, CUDA, Fortran and preprocessed assembly that a build script can compile" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let crateDir = tmp </> [reldir|store/h-k|]
        let names = ["k.C", "k.F", "k.F90", "k.c++", "k.cu", "k.cuh", "k.f", "k.f03", "k.f08", "k.f90", "k.f95", "k.for", "k.h++", "k.inl", "k.ipp", "k.m", "k.mm", "k.sx", "k.tcc", "k.tpp"]
        ensureDir (crateDir </> [reldir|csrc|])
        mapM_ (\name -> SB.writeFile (concat [fromAbsDir crateDir, "csrc/", name]) "") ("notes.txt" : names)
        let source = StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir crateDir)))
        let manifest =
              emptyManifest
                { manifestPackages =
                    [ Package
                        { packageKey = "k",
                          packageName = "k",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Just source,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [],
                          packageLinkedIn = LinkageLinkedIn,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOthers,
                          packageDistributed = DistributionNotGiven,
                          packageKind = PackageKindCrate,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ]
                }
        let scan =
              StoreScan
                { storeScanLoads = Map.empty,
                  storeScanShared = Set.empty,
                  storeScanStatic = Set.empty,
                  storeScanObject = Set.empty,
                  storeScanScripts = Set.empty
                }
        inputs <- gatherOweInputs manifest (Set.singleton source) Set.empty sourcesDir [] scan
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsForeignSources = Map.singleton source (ForeignSourceFiles (map (SourcePath . Text.append "csrc/" . Text.pack) names)),
              oweInputsRootFiles = Map.singleton source [],
              oweInputsChanged = Map.empty,
              oweInputsCratesUncompared = Set.empty
            }

      it "reads the foreign files of a Haskell package from the cabal file of the directory inside its source that its build builds, apart from those of another package built from the root of the same source" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/gather-owe-inputs-subdir|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        let package :: Text -> Maybe Text -> Package
            package name subdir =
              Package
                { packageKey = PackageKey name,
                  packageName = PartName name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just (StorePath "/nix/store/h-mono-src"),
                  packageSourceSubdir = subdir,
                  packageSources = [],
                  packageChanges = [],
                  packageOutputs = [],
                  packageLinkedIn = LinkageLinkedIn,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = PackageKindHaskell,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        let scan =
              StoreScan
                { storeScanLoads = Map.empty,
                  storeScanShared = Set.empty,
                  storeScanStatic = Set.empty,
                  storeScanObject = Set.empty,
                  storeScanScripts = Set.empty
                }
        inputs <- gatherOweInputs emptyManifest {manifestPackages = [package "root" Nothing, package "sub" (Just "sub")]} Set.empty Set.empty sourcesDir [] scan
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsForeignSources =
                Map.fromList
                  [ (StorePath "/nix/store/h-mono-src", ForeignSourceFiles []),
                    (StorePath "/nix/store/h-mono-src/sub", ForeignSourceFiles ["cbits/zlib.c"])
                  ],
              oweInputsRootFiles = Map.singleton (StorePath "/nix/store/h-mono-src") ["root.cabal"],
              oweInputsChanged = Map.empty,
              oweInputsCratesUncompared = Set.empty
            }

      it "reads a source through the link that the directory of sources holds to where it was unpacked" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/gather-owe-inputs-linked|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        createDirLink (tmp </> [reldir|unpacked/mono-src-whole|]) (sourcesDir </> [reldir|h-mono-src|])
        let package :: Text -> Maybe Text -> Package
            package name subdir =
              Package
                { packageKey = PackageKey name,
                  packageName = PartName name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just (StorePath "/nix/store/h-mono-src"),
                  packageSourceSubdir = subdir,
                  packageSources = [],
                  packageChanges = [],
                  packageOutputs = [],
                  packageLinkedIn = LinkageLinkedIn,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = PackageKindHaskell,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        let scan =
              StoreScan
                { storeScanLoads = Map.empty,
                  storeScanShared = Set.empty,
                  storeScanStatic = Set.empty,
                  storeScanObject = Set.empty,
                  storeScanScripts = Set.empty
                }
        inputs <- gatherOweInputs emptyManifest {manifestPackages = [package "root" Nothing, package "sub" (Just "sub")]} Set.empty Set.empty sourcesDir [] scan
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsForeignSources =
                Map.fromList
                  [ (StorePath "/nix/store/h-mono-src", ForeignSourceFiles []),
                    (StorePath "/nix/store/h-mono-src/sub", ForeignSourceFiles ["cbits/zlib.c"])
                  ],
              oweInputsRootFiles = Map.singleton (StorePath "/nix/store/h-mono-src") ["root.cabal"],
              oweInputsChanged = Map.empty,
              oweInputsCratesUncompared = Set.empty
            }

      it "reads the foreign files of a Haskell package from the directory inside its source that its build builds, where its source is a directory that holds that directory alone, which is copied as it is" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/gather-owe-inputs-copied|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        let storeSource = tmp </> [reldir|store/h-mono|]
        let source = StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storeSource)))
        -- The source is not in the store, so its entry is named for its whole
        -- path, in the temporary directory of the test.
        entry <- parseRelDir (Text.unpack (sourceEntryName source))
        renameDir (sourcesDir </> [reldir|h-mono|]) (sourcesDir </> entry)
        let built = StorePath (Text.concat [unStorePath source, "/mypkg"])
        let package =
              Package
                { packageKey = "mypkg",
                  packageName = "mypkg",
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just source,
                  packageSourceSubdir = Just "mypkg",
                  packageSources = [],
                  packageChanges = [],
                  packageOutputs = [],
                  packageLinkedIn = LinkageLinkedIn,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = PackageKindHaskell,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        let scan =
              StoreScan
                { storeScanLoads = Map.empty,
                  storeScanShared = Set.empty,
                  storeScanStatic = Set.empty,
                  storeScanObject = Set.empty,
                  storeScanScripts = Set.empty
                }
        inputs <- gatherOweInputs emptyManifest {manifestPackages = [package]} Set.empty Set.empty sourcesDir [] scan
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [],
              oweInputsLinked = Set.empty,
              oweInputsShared = Set.empty,
              oweInputsStatic = Set.empty,
              oweInputsObject = Set.empty,
              oweInputsScripts = Set.empty,
              oweInputsForeignSources = Map.singleton built (ForeignSourceFiles ["cbits/my.c"]),
              oweInputsRootFiles = Map.singleton source [],
              oweInputsChanged = Map.empty,
              oweInputsCratesUncompared = Set.empty
            }

    describe "withSourceSubdirs" $
      it "takes the directory inside its source that a package's build builds from the records of how its source is changed" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/with-source-subdirs|] tmp
        let record = tmp </> [reldir|store/h-sub-changes|]
        let lateRecord = tmp </> [reldir|store/h-sub-late-changes|]
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let package :: Text -> [StorePath] -> Package
            package name changes =
              Package
                { packageKey = PackageKey name,
                  packageName = PartName name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just (StorePath "/nix/store/h-mono-src"),
                  packageSourceSubdir = Nothing,
                  packageSources = [],
                  packageChanges = changes,
                  packageOutputs = [],
                  packageLinkedIn = LinkageNone,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = PackageKindHaskell,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        withSourceSubdirs [package "sub" [storePathOf lateRecord, storePathOf record], package "root" [storePathOf lateRecord], package "none" []]
          `shouldReturn` [ (package "sub" [storePathOf lateRecord, storePathOf record]) {packageSourceSubdir = Just "sub"},
                           package "root" [storePathOf lateRecord],
                           package "none" []
                         ]

    describe "gatherFulfilInputs" $ do
      it "reads the license files at the root of every unpacked source and those there that fulfilments name or exclude, but no other, and named files below it, of the code of others it holds and of the part itself below its root, the standard texts and the notices given outright, for the fulfilments of the parts there are, and the records of the changes made to them with their diffs" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/gather-fulfil-inputs|] tmp
        let record = tmp </> [reldir|store/h-a-changes|]
        let recordPath = StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir record)))
        let sourcesDir = tmp </> [reldir|sources|]
        -- Git keeps no empty directory, so this one is made here.
        ensureDir (sourcesDir </> [reldir|h-c-src/sub|])
        -- A license file at the root that links to a file the source does not
        -- hold.
        createFileLink [relfile|doc/LICENSE|] (sourcesDir </> [relfile|h-b-src/LICENSE|])
        let spdxDir = tmp </> [reldir|spdx|]
        let givenFile = tmp </> [relfile|bulma-LICENSE|]
        let givenOtherFile = tmp </> [relfile|other-LICENSE|]
        let givenVendoredFile = tmp </> [relfile|v-NOTICE|]
        let storePath :: Path Abs File -> StorePath
            storePath path = StorePath (Text.pack (fromAbsFile path))
        let part :: Text -> Text -> OwedPart
            part name src =
              OwedPart
                { owedPartName = PartName name,
                  owedPartKind = PartKindHaskell,
                  owedPartActs = ["release"],
                  owedPartVersion = "1",
                  owedPartUse = SectionStatic,
                  owedPartForm = FormObject,
                  owedPartLicenses = [LicenseNameMIT],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath src),
                  owedPartSources = [],
                  owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                  owedPartChanges = [],
                  owedPartVendored = [],
                  owedPartLaterVersions = [],
                  owedPartOverridden = []
                }
        let obligations =
              Obligations
                [ part "a" "/nix/store/h-a-1.tar.gz",
                  (part "a-again" "/nix/store/h-a-1.tar.gz") {owedPartChanges = [recordPath]},
                  part "b" "/nix/store/h-b-src",
                  part "c" "/nix/store/h-c-src",
                  part "unpacked-nowhere" "/nix/store/h-gone",
                  (part "bulma" "/nix/store/h-bulma-src") {owedPartSource = Nothing},
                  (part "elsewhere" "/nix/store/h-elsewhere-src") {owedPartSource = Nothing}
                ]
        let fulfilments =
              Fulfilments
                { fulfilmentsSpdxDir = spdxDir,
                  fulfilmentsModificationDate = Nothing,
                  fulfilmentsMirrors = Map.empty,
                  fulfilmentsPatchNormalisation = "",
                  fulfilmentsActs = Map.empty,
                  fulfilmentsParts =
                    Map.fromList
                      [ ("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("v", VendoredFulfilment [[relfile|v/LICENSE|], [relfile|v/missing|]] [[relfile|v/v.c|]] [LicenseNameMIT, LicenseNameApache2, LicenseNameOther "NOT-SPDX"] [storePath givenVendoredFile] VendoredNoticeSeparate)]}),
                        ("b", emptyFulfilment {fulfilmentLicenseFiles = Just ["COPYING", "AUTHORS", "doc/COPYING.LGPL", "doc/missing"]}),
                        ("c", emptyFulfilment {fulfilmentExcludedLicenseFiles = ["HISTORY"]}),
                        ("bulma", emptyFulfilment {fulfilmentText = Just (storePath givenFile)}),
                        ("elsewhere", emptyFulfilment {fulfilmentText = Just (StorePath "/nowhere")}),
                        ("owes-nothing", emptyFulfilment {fulfilmentText = Just (storePath givenOtherFile)})
                      ],
                  fulfilmentsKnown =
                    Map.fromList
                      [ ("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("shadowed", VendoredFulfilment [] [[relfile|w.c|]] [LicenseNameISC] [] VendoredNoticeSeparate)]}),
                        ("a-again", emptyFulfilment {fulfilmentVendored = Map.fromList [("w", VendoredFulfilment [] [[relfile|w.c|]] [] [] VendoredNoticeSeparate)]}),
                        ("absent", emptyFulfilment {fulfilmentText = Just (storePath givenOtherFile)})
                      ]
                }
        inputs <- gatherFulfilInputs obligations fulfilments sourcesDir
        inputs
          `shouldBe` FulfilInputs
            { fulfilInputsSources =
                Map.fromList
                  [ ( StorePath "/nix/store/h-a-1.tar.gz",
                      SourceFiles
                        { sourceFilesAtRoot = Map.singleton "LICENSE" "a license",
                          sourceFilesNamed =
                            Map.fromList
                              [ ([relfile|v/LICENSE|], "v license"),
                                ([relfile|v/v.c|], "/* Copyright v */"),
                                ([relfile|w.c|], "/* Copyright w */")
                              ]
                        }
                    ),
                    ( StorePath "/nix/store/h-c-src",
                      SourceFiles
                        { sourceFilesAtRoot = Map.fromList [("COPYING", "c license"), ("HISTORY", "history")],
                          sourceFilesNamed = Map.empty
                        }
                    ),
                    ( StorePath "/nix/store/h-b-src",
                      SourceFiles
                        { sourceFilesAtRoot = Map.fromList [("AUTHORS", "authors"), ("COPYING", "b license")],
                          sourceFilesNamed = Map.singleton [relfile|doc/COPYING.LGPL|] "b lgpl"
                        }
                    )
                  ],
              fulfilInputsSpdxTexts = Map.fromList [(LicenseNameApache2, "Apache text"), (LicenseNameMIT, "MIT text")],
              fulfilInputsTexts = Map.fromList [(storePath givenFile, "bulma license"), (storePath givenVendoredFile, "v notice")],
              fulfilInputsChanges =
                Map.singleton
                  recordPath
                  RecordedChanges
                    { recordedChangesRecord =
                        ChangesRecord
                          { changesRecordPatches = Just ["a.patch"],
                            changesRecordFiles =
                              [ ChangedFile
                                  { changedFilePath = "a.c",
                                    changedFileContents = ContentsChangeDiffed
                                  },
                                ChangedFile
                                  { changedFilePath = "b.c",
                                    changedFileContents = ContentsChangeIncomparable
                                  }
                              ],
                            changesRecordEditedFiles = Just ["b.c"],
                            changesRecordSourceSubdir = Nothing
                          },
                      recordedChangesDiffs = ["a diff", "b diff"]
                    },
              fulfilInputsOrigins = Map.empty
            }

      it "reads each source that is a directory inside a store path from an entry of its own, though another of the same name is inside another store path" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        let laidOut :: [(Path Rel Dir, SB.ByteString)]
            laidOut =
              [ ([reldir|h-a%2Fsub|], "a license"),
                ([reldir|h-b%2Fsub|], "b license"),
                ([reldir|h-c%2Fx%252Fy|], "c license")
              ]
        forM_ laidOut $ \(entry, license) -> do
          ensureDir (sourcesDir </> entry)
          SB.writeFile (fromAbsFile (sourcesDir </> entry </> [relfile|COPYING|])) license
        let part :: Text -> Text -> OwedPart
            part name src =
              OwedPart
                { owedPartName = PartName name,
                  owedPartKind = PartKindHaskell,
                  owedPartActs = ["release"],
                  owedPartVersion = "1",
                  owedPartUse = SectionStatic,
                  owedPartForm = FormObject,
                  owedPartLicenses = [LicenseNameMIT],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath src),
                  owedPartSources = [],
                  owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                  owedPartChanges = [],
                  owedPartVendored = [],
                  owedPartLaterVersions = [],
                  owedPartOverridden = []
                }
        let fulfilments =
              Fulfilments
                { fulfilmentsSpdxDir = tmp </> [reldir|spdx|],
                  fulfilmentsModificationDate = Nothing,
                  fulfilmentsMirrors = Map.empty,
                  fulfilmentsPatchNormalisation = "",
                  fulfilmentsActs = Map.empty,
                  fulfilmentsParts = Map.empty,
                  fulfilmentsKnown = Map.empty
                }
        inputs <- gatherFulfilInputs (Obligations [part "a" "/nix/store/h-a/sub", part "b" "/nix/store/h-b/sub", part "c" "/nix/store/h-c/x%2Fy"]) fulfilments sourcesDir
        let sourceOf :: SB.ByteString -> SourceFiles
            sourceOf license =
              SourceFiles
                { sourceFilesAtRoot = Map.singleton "COPYING" license,
                  sourceFilesNamed = Map.empty
                }
        inputs
          `shouldBe` FulfilInputs
            { fulfilInputsSources =
                Map.fromList
                  [ (StorePath "/nix/store/h-a/sub", sourceOf "a license"),
                    (StorePath "/nix/store/h-b/sub", sourceOf "b license"),
                    (StorePath "/nix/store/h-c/x%2Fy", sourceOf "c license")
                  ],
              fulfilInputsSpdxTexts = Map.empty,
              fulfilInputsTexts = Map.empty,
              fulfilInputsChanges = Map.empty,
              fulfilInputsOrigins = Map.empty
            }

      it "reads where each source inside the output of a derivation, of a part or that a fulfilment gives, can be fetched from in the .drv file of that derivation, where nothing else says, with every mirror it names" $ \tmp -> do
        let fetching = tmp </> [relfile|h-source.drv|]
        let built = tmp </> [relfile|h-built.drv|]
        SB.readFile "test_resources/origin/fetchzip.drv" >>= SB.writeFile (fromAbsFile fetching)
        SB.readFile "test_resources/origin/built.drv" >>= SB.writeFile (fromAbsFile built)
        let within :: Path Abs File -> Maybe Within
            within drv = Just (Within (StorePath (Text.pack (fromAbsFile drv))) "out")
        let known = SourceOriginFetched (Fetched (SourceUrl "https://example.org/known.tar.gz" :| []) Nothing Nothing Nothing)
        let part :: Text -> [StoreSource] -> OwedPart
            part name sources =
              OwedPart
                { owedPartName = PartName name,
                  owedPartKind = PartKindHaskell,
                  owedPartActs = ["release"],
                  owedPartVersion = "1",
                  owedPartUse = SectionStatic,
                  owedPartForm = FormObject,
                  owedPartLicenses = [LicenseNameGPL3Only],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Nothing,
                  owedPartSources = sources,
                  owedPartOwedTo = Map.singleton "recipients" [ObligationSourced SourcedSource],
                  owedPartChanges = [],
                  owedPartVendored = [],
                  owedPartLaterVersions = [],
                  owedPartOverridden = []
                }
        let fulfilments =
              Fulfilments
                { fulfilmentsSpdxDir = tmp </> [reldir|spdx|],
                  fulfilmentsModificationDate = Nothing,
                  fulfilmentsMirrors = Map.singleton "hackage" [SourceUrl "https://hackage.haskell.org/package/"],
                  fulfilmentsPatchNormalisation = "",
                  fulfilmentsActs = Map.singleton "release" (Map.singleton "given" emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-source/given") Nothing (within fetching)]) Map.empty "It is built from this.")}),
                  fulfilmentsParts = Map.empty,
                  fulfilmentsKnown = Map.singleton "known-given" emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [StoreSource (StorePath "/nix/store/h-source/known") Nothing (within fetching)]) Map.empty "It is built from this.")}
                }
        inputs <-
          gatherFulfilInputs
            ( Obligations
                [ part "inside" [StoreSource (StorePath "/nix/store/h-source/lib/inside") Nothing (within fetching)],
                  part "known" [StoreSource (StorePath "/nix/store/h-source/lib/known") (Just known) (within fetching)],
                  part "built" [StoreSource (StorePath "/nix/store/h-built/sub") Nothing (within built)]
                ]
            )
            fulfilments
            (tmp </> [reldir|sources|])
        let fetchedFrom :: Text -> SourceOrigin
            fetchedFrom subpath =
              SourceOriginFetched
                Fetched
                  { fetchedUrls = SourceUrl "https://hackage.haskell.org/package/tree-1.0.tar.gz" :| [SourceUrl "https://example.org/tree-1.0.tar.gz"],
                    fetchedHash = Just (SourceHash "sha256-HzqCyXHP3RIVnDj8bKV+Txr9uIrkSb4m7mWFrolAkzw="),
                    fetchedSubpath = Just (SourcePath subpath),
                    fetchedPostFetch = Nothing
                  }
        fulfilInputsOrigins inputs
          `shouldBe` Map.fromList
            [ (StorePath "/nix/store/h-source/given", fetchedFrom "given"),
              (StorePath "/nix/store/h-source/known", fetchedFrom "known"),
              (StorePath "/nix/store/h-source/lib/inside", fetchedFrom "lib/inside")
            ]

      it "refuses a source inside the output of a derivation whose .drv file it cannot read as one" $ \tmp -> do
        let unreadable = tmp </> [relfile|h-unreadable.drv|]
        SB.writeFile (fromAbsFile unreadable) "Derive(["
        let source = StoreSource (StorePath "/nix/store/h-unreadable/sub") Nothing (Just (Within (StorePath (Text.pack (fromAbsFile unreadable))) "out"))
        gatherFulfilInputs (Obligations []) emptyFulfilments {fulfilmentsParts = Map.singleton "a" emptyFulfilment {fulfilmentSources = Just (SourcesFulfilment (Just [source]) Map.empty "It is built from this.")}} (tmp </> [reldir|sources|])
          `shouldThrow` (== LicensureFailureNotADerivation (StorePath (Text.pack (fromAbsFile unreadable))))

    describe "tracedStorePaths" $
      it "traces our files and the outputs of what is ours and of what an act gives, and of nothing else" $ \_ ->
        forAllValid $ \(given, ours, neither) ->
          tracedStorePaths
            emptyManifest
              { manifestOurPaths = [StorePath "/nix/store/h-our-file"],
                manifestPackages =
                  [ given
                      { packageDistributed = DistributionGiven,
                        packageOurs = OwnershipOthers
                      },
                    ours
                      { packageDistributed = DistributionNotGiven,
                        packageOurs = OwnershipOurs
                      },
                    neither
                      { packageDistributed = DistributionNotGiven,
                        packageOurs = OwnershipOthers
                      }
                  ]
              }
            `shouldBe` Set.fromList (StorePath "/nix/store/h-our-file" : map outputPath (packageOutputs given ++ packageOutputs ours))

    describe "writeObligations" $ do
      it "writes what is owed for what is distributed, from what is loaded, what holds shared libraries, static archives, object code and scripts" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let cPackage :: Text -> Package
            cPackage name =
              Package
                { packageKey = PackageKey name,
                  packageName = PartName name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [ExpressionLeaf LicenseNameMIT],
                  packageSource = Nothing,
                  packageSourceSubdir = Nothing,
                  packageSources = [],
                  packageChanges = [],
                  packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name, "-1"]))],
                  packageLinkedIn = LinkageNone,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = PackageKindNix,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        -- The closure holds what NixOS generates from its modules, which
        -- belongs to no package.
        copyDirRecur' [reldir|test_resources/run/write-obligations|] tmp
        let closureFile = tmp </> [relfile|closure|]
        let generatedFile = tmp </> [relfile|generated|]
        let otherGeneratedFile = tmp </> [relfile|generated-other|]
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app", "loaded", "compiled", "shared", "tool"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile closureFile)),
                          actGenerated = [StorePath (Text.pack (fromAbsFile generatedFile)), StorePath (Text.pack (fromAbsFile otherGeneratedFile))],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ (cPackage "app")
                        { packageLinksAgainst = ["loaded", "compiled", "shared"],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven
                        },
                      cPackage "loaded",
                      cPackage "compiled",
                      cPackage "shared",
                      (cPackage "tool") {packageLicenses = [ExpressionLeaf LicenseNameLGPL21Only]}
                    ],
                  manifestKnown =
                    Map.fromList
                      [ (name, emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})
                      | name <- ["app", "loaded", "compiled", "shared", "tool"]
                      ]
                }
        let outFile = tmp </> [relfile|obligations.json|]
        let storePaths :: [Text] -> Set StorePath
            storePaths = Set.fromList . map (\name -> StorePath (Text.concat ["/nix/store/h-", name, "-1"]))
        defaults <-
          writeObligations
            []
            manifest
            sourcesDir
            outFile
            (Set.toList (storePaths ["app", "loaded", "shared", "tool"]))
            StoreScan
              { storeScanLoads = Map.singleton (StorePath "/nix/store/h-app-1") (storePaths ["loaded"]),
                storeScanShared = storePaths ["shared"],
                storeScanStatic = storePaths ["loaded", "compiled"],
                storeScanObject = storePaths ["loaded", "shared", "tool"],
                storeScanScripts = storePaths ["shared"]
              }
        written <- LB.readFile (fromAbsFile outFile)
        let overridden = [Overridden OverriddenWhatVendored (Just "It holds nothing else.")]
        let toolDefaults =
              [ MetByDefault "tool" Nothing "recipients" (ObligationAttested AttestedNoFurtherRestrictions) (SettingClaim ClaimImposesFurtherRestrictions),
                MetByDefault "tool" Nothing "recipients" (ObligationAttested AttestedNoConflictingObligations) (SettingClaim ClaimIsBoundByConflictingObligations),
                MetByDefault "tool" Nothing "recipients" (ObligationAttested AttestedBuildScripts) (SettingClaim ClaimPublishesBuildScripts)
              ]
        defaults `shouldBe` toolDefaults
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Written
                ( Obligations
                    [ OwedPart
                        { owedPartName = "compiled",
                          owedPartKind = PartKindOther,
                          owedPartActs = ["release"],
                          owedPartVersion = "1",
                          owedPartUse = SectionStatic,
                          owedPartForm = FormObject,
                          owedPartLicenses = [LicenseNameMIT],
                          owedPartChosenFrom = Nothing,
                          owedPartSource = Nothing,
                          owedPartSources = [],
                          owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                          owedPartChanges = [],
                          owedPartVendored = [],
                          owedPartLaterVersions = [],
                          owedPartOverridden = overridden
                        },
                      OwedPart
                        { owedPartName = "loaded",
                          owedPartKind = PartKindOther,
                          owedPartActs = ["release"],
                          owedPartVersion = "1",
                          owedPartUse = SectionDynamic,
                          owedPartForm = FormObject,
                          owedPartLicenses = [LicenseNameMIT],
                          owedPartChosenFrom = Nothing,
                          owedPartSource = Nothing,
                          owedPartSources = [],
                          owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                          owedPartChanges = [],
                          owedPartVendored = [],
                          owedPartLaterVersions = [],
                          owedPartOverridden = overridden
                        },
                      OwedPart
                        { owedPartName = "shared",
                          owedPartKind = PartKindOther,
                          owedPartActs = ["release"],
                          owedPartVersion = "1",
                          owedPartUse = SectionDynamic,
                          owedPartForm = FormBoth,
                          owedPartLicenses = [LicenseNameMIT],
                          owedPartChosenFrom = Nothing,
                          owedPartSource = Nothing,
                          owedPartSources = [],
                          owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                          owedPartChanges = [],
                          owedPartVendored = [],
                          owedPartLaterVersions = [],
                          owedPartOverridden = overridden
                        },
                      OwedPart
                        { owedPartName = "tool",
                          owedPartKind = PartKindOther,
                          owedPartActs = ["release"],
                          owedPartVersion = "1",
                          owedPartUse = SectionShipped,
                          owedPartForm = FormObject,
                          owedPartLicenses = [LicenseNameLGPL21Only],
                          owedPartChosenFrom = Nothing,
                          owedPartSource = Nothing,
                          owedPartSources = [],
                          owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice, ObligationSourced SourcedSource, ObligationAttested AttestedNoFurtherRestrictions, ObligationAttested AttestedNoConflictingObligations, ObligationAttested AttestedBuildScripts],
                          owedPartChanges = [],
                          owedPartVendored = [],
                          owedPartLaterVersions = [],
                          owedPartOverridden = overridden
                        }
                    ]
                )
                toolDefaults
            )

      it "compiles in the crates cargo metadata says a distributed Rust package compiles in, and asks whose the foreign files of those with a build script are" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/crates-scripted|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let scripted = tmp </> [reldir|store/h-scripted|]
        let plain = tmp </> [reldir|store/h-plain|]
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let crate :: Text -> Text -> [[Text]] -> Path Abs Dir -> MetadataPackage
            crate crateId license kinds dir =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = PartName crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just license,
                  metadataPackageTargetKinds = kinds,
                  metadataPackageOrigin = Just "registry+https://github.com/rust-lang/crates.io-index",
                  metadataPackageSource = Just (storePathOf dir),
                  metadataPackageChanges = Nothing
                }
        let metadataFile = tmp </> [relfile|metadata.json|]
        LB.writeFile (fromAbsFile metadataFile) $
          encodeJSONViaCodec
            Metadata
              { metadataPackages =
                  [ crate "scripted" "MIT" [["lib"], ["custom-build"]] scripted,
                    crate "plain" "MIT OR Apache-2.0" [["lib"]] plain
                  ],
                metadataWorkspaceMembers = ["app"],
                metadataNodes = [MetadataNode "app" [MetadataDep "scripted" [Nothing], MetadataDep "plain" [Nothing]]]
              }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ Package
                        { packageKey = "app",
                          packageName = "app",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              sourcesDir
              (tmp </> [relfile|obligations.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/crates-scripted.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "asks how the crates that only a build script depends on are used, where their sources hold foreign files, and those whose sources it cannot look in" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/crates-build-scripts|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let sys = tmp </> [reldir|store/h-mlua-sys|]
        let luaSrc = tmp </> [reldir|store/h-lua-src|]
        let cc = tmp </> [reldir|store/h-cc|]
        let pkgConfig = tmp </> [reldir|store/h-pkg-config|]
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let crate :: Text -> [[Text]] -> Path Abs Dir -> MetadataPackage
            crate crateId kinds dir =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = PartName crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just "MIT",
                  metadataPackageTargetKinds = kinds,
                  metadataPackageOrigin = Just "registry+https://github.com/rust-lang/crates.io-index",
                  metadataPackageSource = Just (storePathOf dir),
                  metadataPackageChanges = Nothing
                }
        let metadataFile = tmp </> [relfile|metadata.json|]
        LB.writeFile (fromAbsFile metadataFile) $
          encodeJSONViaCodec
            Metadata
              { metadataPackages =
                  [ crate "mlua-sys" [["lib"], ["custom-build"]] sys,
                    crate "lua-src" [["lib"]] luaSrc,
                    crate "cc" [["lib"]] cc,
                    crate "pkg-config" [["lib"]] pkgConfig,
                    crate "missing-src" [["lib"]] (tmp </> [reldir|store/h-missing-src|])
                  ],
                metadataWorkspaceMembers = ["app"],
                metadataNodes =
                  [ MetadataNode "app" [MetadataDep "mlua-sys" [Nothing]],
                    MetadataNode "mlua-sys" [MetadataDep "lua-src" [Just "build"], MetadataDep "pkg-config" [Just "build"], MetadataDep "missing-src" [Just "build"]],
                    MetadataNode "lua-src" [MetadataDep "cc" [Nothing]]
                  ]
              }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ Package
                        { packageKey = "app",
                          packageName = "app",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              sourcesDir
              (tmp </> [relfile|obligations.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/crates-build-scripts.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "reports a Rust package with a vendored crate whose source licensure's build did not find, rather than any of its crates" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/crates-uncompared|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let crate :: Text -> Maybe StorePath -> MetadataPackage
            crate crateId source =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = PartName crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just "MIT",
                  metadataPackageTargetKinds = [["lib"]],
                  metadataPackageOrigin = Just "registry+https://github.com/rust-lang/crates.io-index",
                  metadataPackageSource = source,
                  metadataPackageChanges = Nothing
                }
        let metadataFile = tmp </> [relfile|metadata.json|]
        LB.writeFile (fromAbsFile metadataFile) $
          encodeJSONViaCodec
            Metadata
              { metadataPackages =
                  [ crate "compared" (Just (StorePath (Text.pack (fromAbsDir (tmp </> [reldir|store/h-compared|]))))),
                    crate "uncompared" Nothing
                  ],
                metadataWorkspaceMembers = ["app"],
                metadataNodes = [MetadataNode "app" [MetadataDep "compared" [Nothing], MetadataDep "uncompared" [Nothing]]]
              }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ Package
                        { packageKey = "app",
                          packageName = "app",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        writeObligations
          []
          manifest
          sourcesDir
          (tmp </> [relfile|obligations.json|])
          closure
          scan
          `shouldThrow` (== LicensureFailureObligations [] [OweProblemCratesUncompared "app"])

      it "reports a Rust package with a vendored crate that only a build script depends on whose source licensure's build did not find, rather than any of its crates" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/crates-uncompared|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let crate :: Text -> [[Text]] -> Maybe StorePath -> MetadataPackage
            crate crateId kinds source =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = PartName crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just "MIT",
                  metadataPackageTargetKinds = kinds,
                  metadataPackageOrigin = Just "registry+https://github.com/rust-lang/crates.io-index",
                  metadataPackageSource = source,
                  metadataPackageChanges = Nothing
                }
        let metadataFile = tmp </> [relfile|metadata.json|]
        LB.writeFile (fromAbsFile metadataFile) $
          encodeJSONViaCodec
            Metadata
              { metadataPackages =
                  [ crate "compared" [["lib"], ["custom-build"]] (Just (StorePath (Text.pack (fromAbsDir (tmp </> [reldir|store/h-compared|]))))),
                    crate "uncompared" [["lib"]] Nothing
                  ],
                metadataWorkspaceMembers = ["app"],
                metadataNodes =
                  [ MetadataNode "app" [MetadataDep "compared" [Nothing]],
                    MetadataNode "compared" [MetadataDep "uncompared" [Just "build"]]
                  ]
              }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ Package
                        { packageKey = "app",
                          packageName = "app",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        writeObligations
          []
          manifest
          sourcesDir
          (tmp </> [relfile|obligations.json|])
          closure
          scan
          `shouldThrow` (== LicensureFailureObligations [] [OweProblemCratesUncompared "app"])

      it "lists a crate that only a build script depends on as an entry says it is used" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/crates-build-script-entry|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let sys = tmp </> [reldir|store/h-mlua-sys|]
        let luaSrc = tmp </> [reldir|store/h-lua-src|]
        let cc = tmp </> [reldir|store/h-cc|]
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let crate :: Text -> [[Text]] -> Path Abs Dir -> MetadataPackage
            crate crateId kinds dir =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = PartName crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just "MIT",
                  metadataPackageTargetKinds = kinds,
                  metadataPackageOrigin = Just "registry+https://github.com/rust-lang/crates.io-index",
                  metadataPackageSource = Just (storePathOf dir),
                  metadataPackageChanges = Nothing
                }
        let metadataFile = tmp </> [relfile|metadata.json|]
        LB.writeFile (fromAbsFile metadataFile) $
          encodeJSONViaCodec
            Metadata
              { metadataPackages =
                  [ crate "mlua-sys" [["lib"], ["custom-build"]] sys,
                    crate "lua-src" [["lib"]] luaSrc,
                    crate "cc" [["lib"]] cc
                  ],
                metadataWorkspaceMembers = ["app"],
                metadataNodes =
                  [ MetadataNode "app" [MetadataDep "mlua-sys" [Nothing]],
                    MetadataNode "mlua-sys" [MetadataDep "lua-src" [Just "build"], MetadataDep "cc" [Just "build"]],
                    MetadataNode "lua-src" [MetadataDep "cc" [Nothing]]
                  ]
              }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ Package
                        { packageKey = "app",
                          packageName = "app",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown =
                    Map.fromList
                      [ ("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")}),
                        ("cc", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "It only runs the compiler.")}),
                        ( "lua-src",
                          emptyPartOverride
                            { partOverrideUse = Just (UseOverride UseStatic "Its build script compiles Lua in."),
                              partOverrideCSources =
                                Just
                                  CSources
                                    { cSourcesOwn = [],
                                      cSourcesVendored = [VendoredSources "Lua" [LicenseNameMIT] ["lua-5.4/"]],
                                      cSourcesUnused = []
                                    }
                            }
                        )
                      ],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        let outFile = tmp </> [relfile|obligations.json|]
        _ <- writeObligations [] manifest sourcesDir outFile closure scan
        written <- LB.readFile (fromAbsFile outFile)
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart
                    { owedPartName = "lua-src",
                      owedPartKind = PartKindRust,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf luaSrc),
                      owedPartSources = [StoreSource (storePathOf luaSrc) (Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/lua-src/lua-src-1.crate" :| []) Nothing Nothing Nothing))) Nothing],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored =
                        [ OwedVendored
                            { owedVendoredName = "Lua",
                              owedVendoredLicenses = [LicenseNameMIT],
                              owedVendoredLaterVersions = [],
                              owedVendoredOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice]
                            }
                        ],
                      owedPartLaterVersions = [],
                      owedPartOverridden = [Overridden OverriddenWhatCSources Nothing, Overridden OverriddenWhatUse (Just "Its build script compiles Lua in.")]
                    },
                  OwedPart
                    { owedPartName = "mlua-sys",
                      owedPartKind = PartKindRust,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf sys),
                      owedPartSources = [StoreSource (storePathOf sys) (Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/mlua-sys/mlua-sys-1.crate" :| []) Nothing Nothing Nothing))) Nothing],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    }
                ]
            )

      it "lists a crate that only a build script of a Rust program of others depends on as shipped in it, where an entry says it is compiled in" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/crates-program-of-others|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let sys = tmp </> [reldir|store/h-mlua-sys|]
        let luaSrc = tmp </> [reldir|store/h-lua-src|]
        let cc = tmp </> [reldir|store/h-cc|]
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let crate :: Text -> [[Text]] -> Path Abs Dir -> MetadataPackage
            crate crateId kinds dir =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = PartName crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just "MIT",
                  metadataPackageTargetKinds = kinds,
                  metadataPackageOrigin = Just "registry+https://github.com/rust-lang/crates.io-index",
                  metadataPackageSource = Just (storePathOf dir),
                  metadataPackageChanges = Nothing
                }
        let metadataFile = tmp </> [relfile|metadata.json|]
        LB.writeFile (fromAbsFile metadataFile) $
          encodeJSONViaCodec
            Metadata
              { metadataPackages =
                  [ crate "mlua-sys" [["lib"], ["custom-build"]] sys,
                    crate "lua-src" [["lib"]] luaSrc,
                    crate "cc" [["lib"]] cc
                  ],
                metadataWorkspaceMembers = ["tool"],
                metadataNodes =
                  [ MetadataNode "tool" [MetadataDep "mlua-sys" [Nothing]],
                    MetadataNode "mlua-sys" [MetadataDep "lua-src" [Just "build"], MetadataDep "cc" [Just "build"]],
                    MetadataNode "lua-src" [MetadataDep "cc" [Nothing]]
                  ]
              }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app", "tool"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ Package
                        { packageKey = "app",
                          packageName = "app",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        },
                      Package
                        { packageKey = "tool",
                          packageName = "tool",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [ExpressionLeaf LicenseNameMIT],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-tool-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOthers,
                          packageDistributed = DistributionNotGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown =
                    Map.fromList
                      [ ("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")}),
                        ("tool", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")}),
                        ("cc", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "It only runs the compiler.")}),
                        ( "lua-src",
                          emptyPartOverride
                            { partOverrideUse = Just (UseOverride UseStatic "Its build script compiles Lua in."),
                              partOverrideCSources =
                                Just
                                  CSources
                                    { cSourcesOwn = [],
                                      cSourcesVendored = [VendoredSources "Lua" [LicenseNameMIT] ["lua-5.4/"]],
                                      cSourcesUnused = []
                                    }
                            }
                        )
                      ],
                  manifestCargoMetadata = [CargoMetadata "tool" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        let outFile = tmp </> [relfile|obligations.json|]
        _ <- writeObligations [] manifest sourcesDir outFile closure scan
        written <- LB.readFile (fromAbsFile outFile)
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart
                    { owedPartName = "lua-src",
                      owedPartKind = PartKindRust,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf luaSrc),
                      owedPartSources = [StoreSource (storePathOf luaSrc) (Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/lua-src/lua-src-1.crate" :| []) Nothing Nothing Nothing))) Nothing],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored =
                        [ OwedVendored
                            { owedVendoredName = "Lua",
                              owedVendoredLicenses = [LicenseNameMIT],
                              owedVendoredLaterVersions = [],
                              owedVendoredOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice]
                            }
                        ],
                      owedPartLaterVersions = [],
                      owedPartOverridden = [Overridden OverriddenWhatCSources Nothing, Overridden OverriddenWhatUse (Just "Its build script compiles Lua in.")]
                    },
                  OwedPart
                    { owedPartName = "mlua-sys",
                      owedPartKind = PartKindRust,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf sys),
                      owedPartSources = [StoreSource (storePathOf sys) (Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/mlua-sys/mlua-sys-1.crate" :| []) Nothing Nothing Nothing))) Nothing],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    },
                  OwedPart
                    { owedPartName = "tool",
                      owedPartKind = PartKindOther,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormSource,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Nothing,
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = [Overridden OverriddenWhatVendored (Just "It holds nothing else.")]
                    }
                ]
            )

      it "compiles in the boot libraries of GHC that a distributed Haskell package and the Haskell libraries it links depend on, with what GHC hands on that those link against, and of the Haskell libraries nixpkgs hands on only those their package databases say GHC links" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/boot-libraries|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let boot = tmp </> [reldir|store/h-ghc-boot|]
        let libffi = tmp </> [reldir|store/h-libffi-1|]
        let ncurses = tmp </> [reldir|store/h-ncurses-1|]
        let lib = tmp </> [reldir|store/h-lib-1|]
        let lib2 = tmp </> [reldir|store/h-lib2-1|]
        let testonly = tmp </> [reldir|store/h-testonly-1|]
        let notlib = tmp </> [reldir|store/h-notlib-1|]
        let unitsFile = tmp </> [relfile|store/h-app-units|]
        let libUnitsFile = tmp </> [relfile|store/h-lib-units|]
        let package :: Text -> PackageKind -> [Path Abs Dir] -> Package
            package name kind outputs =
              Package
                { packageKey = PackageKey name,
                  packageName = PartName name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [ExpressionLeaf LicenseNameMIT],
                  packageSource = Nothing,
                  packageSourceSubdir = Nothing,
                  packageSources = [],
                  packageChanges = [],
                  packageOutputs = [Output "out" (storePathOf output) | output <- outputs],
                  packageLinkedIn = LinkageNone,
                  packageCompiledInto = [],
                  packageOurs = OwnershipOthers,
                  packageDistributed = DistributionNotGiven,
                  packageKind = kind,
                  packageCompiler = Nothing,
                  packageCompilers = [],
                  packageTools = [],
                  packageBuiltFrom = BuiltFromSource,
                  packageDefinedBy = DefinedByNixpkgs,
                  packageDirect = DirectnessIndirect
                }
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = ["app"],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["app", "lib", "lib2", "testonly", "notlib", "libffi", "ncurses"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ (package "app" PackageKindNix [tmp </> [reldir|store/h-app-1|]])
                        { packageLinksAgainst = ["lib", "lib2", "notlib"],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven
                        },
                      (package "lib" PackageKindHaskell [lib]) {packageSource = Just (StorePath "/nix/store/h-lib-src")},
                      -- nixpkgs hands on a library that only its tests
                      -- depend on.
                      (package "lib2" PackageKindHaskell [lib2])
                        { packageSource = Just (StorePath "/nix/store/h-lib2-src"),
                          packagePropagates = ["testonly"]
                        },
                      package "testonly" PackageKindHaskell [testonly],
                      package "notlib" PackageKindNix [notlib],
                      package "libffi" PackageKindNix [libffi],
                      package "ncurses" PackageKindNix [ncurses]
                    ],
                  manifestKnown =
                    Map.fromList
                      [ (name, emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})
                      | name <- ["app", "libffi", "ncurses", "notlib"]
                      ],
                  manifestHaskellUnits =
                    [ HaskellUnits "app" (StorePath (Text.pack (fromAbsFile unitsFile))),
                      HaskellUnits "lib" (StorePath (Text.pack (fromAbsFile libUnitsFile)))
                    ],
                  manifestGhcs = [Ghc "ghc" (storePathOf boot) ["libffi", "ncurses", "absent"] [StoreSource (StorePath "/nix/store/h-ghc-src") Nothing Nothing] DefinedByNixpkgs]
                }
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) (TE.encodeUtf8 (unStorePath (storePathOf (tmp </> [reldir|store/h-app-1|]))))
        let staticFile = tmp </> [relfile|static|]
        SB.writeFile (fromAbsFile staticFile) (TE.encodeUtf8 (Text.pack (unlines (map (Text.unpack . unStorePath . storePathOf) [lib, lib2, testonly, libffi, ncurses, notlib]))))
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        let outFile = tmp </> [relfile|obligations.json|]
        scan <- readStoreScan emptyFile staticFile staticFile staticFile
        closure <- readStorePaths closureFile
        _ <-
          writeObligations
            []
            manifest
            sourcesDir
            outFile
            closure
            scan
        written <- LB.readFile (fromAbsFile outFile)
        let bootPart :: PartName -> Path Rel Dir -> OwedPart
            bootPart name dir =
              OwedPart name PartKindHaskell "1" SectionStatic FormObject [LicenseNameBSD3Clause] [] Nothing (Just (storePathOf (boot </> [reldir|sources|] </> dir))) [StoreSource (StorePath "/nix/store/h-ghc-src") Nothing Nothing] (Map.singleton "recipients" [ObligationShown ShownNotice]) [] [] [] ["release"]
        let overridden = [Overridden OverriddenWhatVendored (Just "It holds nothing else.")]
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ (bootPart "base" [reldir|base|]) {owedPartChanges = [storePathOf (boot </> [reldir|changes/base|])]},
                  bootPart "exeonly" [reldir|exeonly|],
                  OwedPart
                    { owedPartName = "lib",
                      owedPartKind = PartKindHaskell,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (StorePath "/nix/store/h-lib-src"),
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    },
                  OwedPart
                    { owedPartName = "lib2",
                      owedPartKind = PartKindHaskell,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (StorePath "/nix/store/h-lib2-src"),
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    },
                  OwedPart
                    { owedPartName = "libffi",
                      owedPartKind = PartKindOther,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Nothing,
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = overridden
                    },
                  OwedPart
                    { owedPartName = "ncurses",
                      owedPartKind = PartKindOther,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Nothing,
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = overridden
                    },
                  OwedPart
                    { owedPartName = "notlib",
                      owedPartKind = PartKindOther,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Nothing,
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = overridden
                    },
                  bootPart "rts" [reldir|rts|],
                  bootPart "terminfo" [reldir|terminfo|]
                ]
            )

      it "reads what the programs of a Haskell package in the runtime closure compile besides Haskell, as they are shipped" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/program-foreign|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        let closureFile = tmp </> [relfile|closure|]
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = [],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["program"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile closureFile)),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestPackages =
                    [ Package
                        { packageKey = "program",
                          packageName = "program",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [ExpressionLeaf LicenseNameMIT],
                          packageSource = Just (StorePath "/nix/store/h-program-src"),
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-program-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOthers,
                          packageDistributed = DistributionNotGiven,
                          packageKind = PackageKindHaskell,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ]
                }
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              sourcesDir
              (tmp </> [relfile|obligations.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/program-foreign.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "fails on a GHC whose package database is not at an absolute path" $ \tmp -> do
        let manifest =
              emptyManifest {manifestGhcs = [Ghc "ghc" (StorePath "relative") [] [] DefinedByNixpkgs]}
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths emptyFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              tmp
              (tmp </> [relfile|obligations.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/ghc-relative.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "fails on a unit of GHC's package database it cannot read" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/unit-unreadable|] tmp
        let boot = tmp </> [reldir|store/h-ghc-boot|]
        let confFile = boot </> [relfile|package.conf.d/broken.conf|]
        let manifest =
              emptyManifest {manifestGhcs = [Ghc "ghc" (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir boot)))) [] [] DefinedByNixpkgs]}
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths emptyFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              tmp
              (tmp </> [relfile|obligations.json|])
              closure
              scan
        -- The failure names the unit by where it is in the temporary
        -- directory, so only what follows that is golden.
        let prefix = unwords ["Could not read the unit in", concat [fromAbsFile confFile, ": "]]
        case result of
          Left failure -> case stripPrefix prefix (renderLicensureFailure failure) of
            Just reasons -> pure (pureGoldenStringFile "test_resources/run/failures/unit-unreadable.txt" reasons)
            Nothing -> expectationFailure (unlines ["Expected a failure that starts with", prefix, "but got", renderLicensureFailure failure])
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "fails on cargo metadata that is not at an absolute path" $ \tmp -> do
        let manifest =
              emptyManifest {manifestCargoMetadata = [CargoMetadata "app" (StorePath "relative")]}
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths emptyFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              tmp
              (tmp </> [relfile|obligations.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/cargo-relative.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "fails on a problem of an act, in the runtime closure of that act alone" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/act-problem|] tmp
        let closureFile = tmp </> [relfile|closure|]
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        let act :: Path Abs File -> Act
            act closure =
              Act
                { actRoots = [],
                  actDelivery = DeliveryCopies,
                  actTo = "recipients" :| [],
                  actFound = [],
                  actExtraRoots = [],
                  actParts = Map.empty,
                  actClosure = StorePath (Text.pack (fromAbsFile closure)),
                  actGenerated = [],
                  actHandsOn = HandsOnClosure
                }
        let manifest = emptyManifest {manifestActs = Map.fromList [("unknown", act closureFile), ("empty", act emptyFile)]}
        scan <- readStoreScan closureFile closureFile closureFile closureFile
        closure <- readStorePaths closureFile
        result <-
          try @LicensureFailure $
            writeObligations
              []
              manifest
              tmp
              (tmp </> [relfile|out.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/act-problem.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

      it "fails on every problem at once: those of the runtime closure given, the extra roots of each act that change nothing for it, and what is owed that cannot be" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/every-problem|] tmp
        let closureFile = tmp </> [relfile|closure|]
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = [],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = ["/nix/store/h-used.drv"],
                          actExtraRoots = ["/nix/store/h-unused.drv", "/nix/store/h-used.drv"],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile closureFile)),
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        },
                  manifestPackages =
                    [ Package
                        { packageKey = "/nix/store/h-used.drv",
                          packageName = "used",
                          packageLinksAgainst = [],
                          packagePropagates = [],
                          packageCompiledInWith = [],
                          packageBuiltWith = [],
                          packageVersion = "1",
                          packageLicenses = [ExpressionLeaf LicenseNameMIT],
                          packageSource = Nothing,
                          packageSourceSubdir = Nothing,
                          packageSources = [],
                          packageChanges = [],
                          packageOutputs = [Output "out" (StorePath "/nix/store/h-used-1")],
                          packageLinkedIn = LinkageNone,
                          packageCompiledInto = [],
                          packageOurs = OwnershipOthers,
                          packageDistributed = DistributionNotGiven,
                          packageKind = PackageKindNix,
                          packageCompiler = Nothing,
                          packageCompilers = [],
                          packageTools = [],
                          packageBuiltFrom = BuiltFromSource,
                          packageDefinedBy = DefinedByNixpkgs,
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("used", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})]
                }
        scan <- readStoreScan closureFile closureFile closureFile closureFile
        closure <- readStorePaths closureFile
        result <-
          try @LicensureFailure $
            writeObligations
              [ClosureProblemSystemLibraryUnneeded "libcuda.so.1"]
              manifest
              tmp
              (tmp </> [relfile|out.json|])
              closure
              scan
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/every-problem.txt" (renderLicensureFailure failure))
          Right _ -> expectationFailure "Expected it to fail, but it wrote the obligations."

    describe "readBoot" $
      it "takes the boot libraries of GHC to be nixpkgs' own exactly where GHC is" $ \tmp -> do
        let ghcOf :: DefinedBy -> Ghc
            ghcOf = Ghc "ghc" (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir tmp)))) [] []
        definedBy <- mapM (fmap bootDefinedBy . readBoot [] . ghcOf) [DefinedByNixpkgs, DefinedByElsewhere]
        definedBy `shouldBe` [DefinedByNixpkgs, DefinedByElsewhere]

    describe "runGenerated" $ do
      it "writes what it is told NixOS made, and then the outputs and the files of what NixOS made of its modules, walking into what those are made of, and no further into what a package is built with than telling it is a package" $ \tmp -> do
        let drv :: Path Rel File -> Path Abs File
            drv name = tmp </> name
        let pathOf :: Path Rel File -> String
            pathOf = fromAbsFile . drv
        let write :: Path Rel File -> String -> IO ()
            write name = SB.writeFile (pathOf name) . TE.encodeUtf8 . Text.pack
        write [relfile|etc.drv|] $
          concat
            [ "Derive([(\"out\",\"/nix/store/h-etc\",\"\",\"\")],[(\"",
              pathOf [relfile|module.drv|],
              "\",[\"out\"]),(\"",
              pathOf [relfile|package.drv|],
              "\",[\"out\"])],[\"/nix/store/h-configuration.nix\"],\"x86_64-linux\",\"/bin/sh\",[\"-e\"],[(\"name\",\"etc\")])"
            ]
        write [relfile|module.drv|] $
          concat
            [ "Derive([(\"out\",\"/nix/store/h-module\",\"\",\"\")],[(\"",
              pathOf [relfile|submodule.drv|],
              "\",[\"out\"])],[],\"x86_64-linux\",\"/bin/sh\",[\"-e\"],[(\"name\",\"module\")])"
            ]
        write [relfile|submodule.drv|] "Derive([(\"out\",\"/nix/store/h-submodule\",\"\",\"\")],[],[],\"x86_64-linux\",\"/bin/sh\",[\"-e\"],[(\"name\",\"submodule\")])"
        write [relfile|package.drv|] $
          concat
            [ "Derive([(\"out\",\"/nix/store/h-package\",\"\",\"\")],[(\"",
              pathOf [relfile|built-with.drv|],
              "\",[\"out\"])],[],\"x86_64-linux\",\"/bin/sh\",[\"-e\",\"/nix/store/h-default-builder.sh\"],[(\"src\",\"/nix/store/h-package-src\")])"
            ]
        -- What the package is built with is built with what is not there, so
        -- walking into it fails.
        write [relfile|built-with.drv|] $
          concat
            [ "Derive([(\"out\",\"/nix/store/h-built-with\",\"\",\"\")],[(\"",
              pathOf [relfile|missing.drv|],
              "\",[\"out\"])],[],\"x86_64-linux\",\"/bin/sh\",[\"-e\"],[(\"name\",\"built-with\")])"
            ]
        let derivationsFile = tmp </> [relfile|derivations|]
        let madeFile = tmp </> [relfile|made|]
        write [relfile|made|] (unlines ["/nix/store/h-made-output", "/nix/store/h-made-file.nix"])
        write [relfile|derivations|] (unlines [pathOf [relfile|etc.drv|]])
        let outFile = tmp </> [relfile|generated|]
        runGenerated
          GeneratedSettings
            { generatedSettingsDerivationsFile = derivationsFile,
              generatedSettingsMadeFile = madeFile,
              generatedSettingsOutFile = outFile
            }
        SB.readFile (fromAbsFile outFile)
          `shouldReturn` TE.encodeUtf8 (Text.pack (unlines ["/nix/store/h-made-output", "/nix/store/h-made-file.nix", "/nix/store/h-etc", "/nix/store/h-configuration.nix", "/nix/store/h-module", "/nix/store/h-submodule"]))

      it "fails on a derivation it cannot read" $ \tmp -> do
        let derivationsFile = tmp </> [relfile|derivations|]
        let unreadable = tmp </> [relfile|unreadable.drv|]
        SB.writeFile (fromAbsFile unreadable) "Other()"
        SB.writeFile (fromAbsFile derivationsFile) (TE.encodeUtf8 (Text.pack (unlines [fromAbsFile unreadable])))
        let madeFile = tmp </> [relfile|made|]
        SB.writeFile (fromAbsFile madeFile) ""
        runGenerated
          GeneratedSettings
            { generatedSettingsDerivationsFile = derivationsFile,
              generatedSettingsMadeFile = madeFile,
              generatedSettingsOutFile = tmp </> [relfile|generated|]
            }
          `shouldThrow` ((== unwords [fromAbsFile unreadable, "is not a derivation licensure can read."]) . renderLicensureFailure)

    describe "runNotice" $ do
      let noticeSettingsIn :: Path Abs Dir -> Text -> NoticeSettings
          noticeSettingsIn tmp license =
            NoticeSettings
              { noticeSettingsLicense = license,
                noticeSettingsTextDir = tmp </> [reldir|text|],
                noticeSettingsTemplateDir = tmp </> [reldir|template|],
                noticeSettingsCopyrightFile = tmp </> [relfile|copyright|],
                noticeSettingsOutFile = tmp </> [relfile|notice|]
              }
      let spdxIn :: Path Abs Dir -> IO ()
          spdxIn tmp = do
            copyDirRecur' [reldir|test_resources/notice/text|] (tmp </> [reldir|text|])
            copyDirRecur' [reldir|test_resources/notice/template|] (tmp </> [reldir|template|])
            SB.writeFile (fromAbsFile (tmp </> [relfile|copyright|])) "Copyright (c) 2025 Jane Doe"
      it "writes the SPDX text of the license with the copyright in the file given in it" $ \tmp -> do
        spdxIn tmp
        runNotice (noticeSettingsIn tmp "MIT")
        notice <- SB.readFile (fromAbsFile (tmp </> [relfile|notice|]))
        SB.readFile "test_resources/notice/MIT.notice" `shouldReturn` notice

      it "fails on a license SPDX has no text of" $ \tmp -> do
        spdxIn tmp
        SB.writeFile (fromAbsFile (tmp </> [relfile|template/Untexted.template.txt|])) ""
        runNotice (noticeSettingsIn tmp "Untexted")
          `shouldThrow` ((== "SPDX lists no text and template of the license Untexted, so no notice can be made of them; give the part's notice as notice.text instead.") . renderLicensureFailure)

      it "fails on a license SPDX has no template of" $ \tmp -> do
        spdxIn tmp
        SB.writeFile (fromAbsFile (tmp </> [relfile|text/Untemplated.txt|])) ""
        runNotice (noticeSettingsIn tmp "Untemplated")
          `shouldThrow` ((== "SPDX lists no text and template of the license Untemplated, so no notice can be made of them; give the part's notice as notice.text instead.") . renderLicensureFailure)

      it "fails on a license whose name goes up from where SPDX lists them" $ \tmp -> do
        spdxIn tmp
        copyFile [relfile|test_resources/notice/text/MIT.txt|] (tmp </> [relfile|MIT.txt|])
        copyFile [relfile|test_resources/notice/template/MIT.template.txt|] (tmp </> [relfile|MIT.template.txt|])
        runNotice (noticeSettingsIn tmp "../MIT")
          `shouldThrow` ((== "SPDX lists no text and template of the license ../MIT, so no notice can be made of them; give the part's notice as notice.text instead.") . renderLicensureFailure)

      it "fails on a license it makes no notice of, though SPDX has its text and template" $ \tmp -> do
        spdxIn tmp
        runNotice (noticeSettingsIn tmp "ISC")
          `shouldThrow` ((== "No notice can be made of the SPDX text of ISC: licensure makes notices only of the SPDX texts of licenses it knows hold nothing of any one licensor but the copyright it replaces, which are: 0BSD, BSD-2-Clause, BSD-3-Clause, MIT. Give the part's notice as notice.text instead.") . renderLicensureFailure)

      it "fails on a license it makes notices of whose SPDX template it cannot make one of, saying why" $ \tmp -> do
        spdxIn tmp
        removeFile (tmp </> [relfile|template/MIT.template.txt|])
        SB.writeFile (fromAbsFile (tmp </> [relfile|template/MIT.template.txt|])) "Permission is granted.\n"
        runNotice (noticeSettingsIn tmp "MIT")
          `shouldThrow` ((== "No notice can be made of the SPDX text of MIT: its SPDX template marks no copyright to fill in. Give the part's notice as notice.text instead.") . renderLicensureFailure)

    describe "runFulfil" $ do
      it "writes what a licenses page lists" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/run/run-fulfil|] tmp
        let sourcesDir = tmp </> [reldir|sources|]
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec
            ( Obligations
                [ OwedPart
                    { owedPartName = "s",
                      owedPartKind = PartKindHaskell,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (StorePath "/nix/store/h-s-src"),
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    }
                ]
            )
        let fulfilmentsFile = tmp </> [relfile|fulfilments.json|]
        LB.writeFile (fromAbsFile fulfilmentsFile) (encodeJSONViaCodec emptyFulfilments)
        let outFile = tmp </> [relfile|licenses.json|]
        runFulfil
          FulfilSettings
            { fulfilSettingsObligationsFile = obligationsFile,
              fulfilSettingsFulfilmentsFile = fulfilmentsFile,
              fulfilSettingsSourcesDir = sourcesDir,
              fulfilSettingsOutFile = outFile
            }
        readLicenses outFile
          `shouldReturn` Right (Licenses [] [] [Part "s" PartKindHaskell [LicenseNameMIT] (Just "s license") [] [] Nothing] [] [])

      it "fails on an obligation nothing fulfils" $ \tmp -> do
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec
            ( Obligations
                [ OwedPart
                    { owedPartName = "s",
                      owedPartKind = PartKindHaskell,
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameGPL3Only],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Nothing,
                      owedPartSources = [],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationSourced SourcedSource],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    }
                ]
            )
        let fulfilmentsFile = tmp </> [relfile|fulfilments.json|]
        LB.writeFile (fromAbsFile fulfilmentsFile) (encodeJSONViaCodec emptyFulfilments)
        result <-
          try @LicensureFailure $
            runFulfil
              FulfilSettings
                { fulfilSettingsObligationsFile = obligationsFile,
                  fulfilSettingsFulfilmentsFile = fulfilmentsFile,
                  fulfilSettingsSourcesDir = tmp,
                  fulfilSettingsOutFile = tmp </> [relfile|licenses.json|]
                }
        case result of
          Left failure -> pure (pureGoldenStringFile "test_resources/run/failures/run-fulfil.txt" (renderLicensureFailure failure))
          Right () -> expectationFailure "Expected it to fail, but it wrote the licenses."

    describe "readJSONFile" $
      it "fails on a file it cannot parse, naming what it holds" $ \tmp -> do
        let manifestFile = tmp </> [relfile|manifest.json|]
        SB.writeFile (fromAbsFile manifestFile) "{}"
        (readJSONFile "manifest" manifestFile :: IO Manifest)
          `shouldThrow` ((== unwords ["Could not parse the manifest in", concat [fromAbsFile manifestFile, ":"], "Error in $: key \"policy\" not found"]) . renderLicensureFailure)

    describe "readStorePaths" $ do
      it "reads one store path per line as UTF-8, whatever the locale" $ \tmp -> do
        let file = tmp </> [relfile|paths|]
        SB.writeFile (fromAbsFile file) (TE.encodeUtf8 "/nix/store/a-caf\233\n/nix/store/b\n")
        readStorePaths file `shouldReturn` [StorePath "/nix/store/a-caf\233", StorePath "/nix/store/b"]

      it "fails on a file that is not UTF-8, naming it" $ \tmp -> do
        let file = tmp </> [relfile|paths|]
        SB.writeFile (fromAbsFile file) "/nix/store/a-\255\n"
        readStorePaths file `shouldThrow` ((== unwords [fromAbsFile file, "is not UTF-8."]) . renderLicensureFailure)

    describe "readFileIfExists" $ do
      it "reads a file, and takes what is not there or is a directory for no file" $ \tmp -> do
        let file = tmp </> [relfile|file|]
        SB.writeFile (fromAbsFile file) "contents"
        ensureDir (tmp </> [reldir|dir|])
        let dirAsFile = tmp </> [relfile|dir|]
        mapM readFileIfExists [file, tmp </> [relfile|missing|], dirAsFile]
          `shouldReturn` [Just "contents", Nothing, Nothing]

      it "fails on what it cannot read for another reason, such as a link that leads back to itself" $ \tmp -> do
        let loop = tmp </> [relfile|loop|]
        createFileLink loop loop
        readFileIfExists loop `shouldThrow` anyIOException
