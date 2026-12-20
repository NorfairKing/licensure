{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.RunSpec (spec) where

import Autodocodec
import Control.Monad (forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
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
import Licensure.License (Form (..), Obligation (..), Shown (..), Sourced (..))
import Licensure.Loader (LoadProblem (..))
import Licensure.Manifest
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Owe
import Licensure.Policy (Delivery (..))
import Licensure.Run
import Licensure.Scan (ClosureScan (..))
import Licensure.SourcePath (SourcePath (..))
import Licensure.TestUtils
import Path
import Path.IO (createFileLink, ensureDir)
import Test.Syd
import Test.Syd.Path
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "renderLicensureFailure" $
    it "says what the problems of the runtime closure are, and then what is owed that cannot be, one a line, and what is not a derivation" $
      map
        renderLicensureFailure
        [ LicensureFailureObligations
            [ ClosureProblemSystemLibraryUnneeded "libcuda.so.1",
              ClosureProblemLoad (LoadProblemNotLoadable [absfile|/nix/store/h-a/lib/liba.so|]),
              ClosureProblemExtraRootUnneeded "release" "/nix/store/h-tool-1.drv"
            ]
            [OweProblemOpaque "vendoring"],
          LicensureFailureNotADerivation (StorePath "/nix/store/h-a.drv")
        ]
        `shouldBe` [ unlines
                       [ "systemLibraries.\"libcuda.so.1\": nothing needs it from outside the search path of the dynamic loader any more, so it can go.",
                         "/nix/store/h-a/lib/liba.so is loaded, but is not an ELF file of the runtime closure that the dynamic loader can load.",
                         "acts.release.extraRoots: no output of /nix/store/h-tool-1.drv is in the runtime closure of the act any more, so it changes nothing for the act and can go.",
                         "vendoring: its dependencies are vendored in one derivation without their licenses, which licensure cannot see into, so say in its opaque how they are accounted for, such as by extraParts."
                       ],
                     "/nix/store/h-a.drv is not a derivation licensure can read."
                   ]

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
                actGenerated = Nothing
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
        let sourcesDir = tmp </> [reldir|sources|]
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let aRoot = sourcesDir </> [reldir|h-a-1.tar.gz/a-1|]
        write (aRoot </> [relfile|a.cabal|]) "cabal-version: 2.4\nname: a\nversion: 1\nlibrary\n  exposed-modules: A\n  c-sources: cbits/a.c cbits/odd.x\n  include-dirs: include missing\n  install-includes: top.h absent.h\n"
        write (aRoot </> [relfile|cbits/odd.x|]) ""
        write (aRoot </> [relfile|cbits/sub/z.c|]) ""
        write (aRoot </> [relfile|cbits/a.c|]) "#include <stdio.h>\n  #  include \"sub/rel.def\"\n#include \"../other/w.inc\"\n#include \"missing.h\"\n#include \"../../outside.h\"\n#include \"../other/z.c\n"
        write (aRoot </> [relfile|other/w.inc|]) ""
        write (aRoot </> [relfile|cbits/sub/rel.def|]) "#include \"deeper.txt\"\n"
        write (aRoot </> [relfile|cbits/sub/deeper.txt|]) "#include \"../a.c\"\n"
        write (aRoot </> [relfile|cbits/a.h|]) ""
        write (aRoot </> [relfile|cbits/README|]) ""
        write (aRoot </> [relfile|include/x/y.h|]) ""
        write (aRoot </> [relfile|include/LICENSE|]) ""
        write (aRoot </> [relfile|include/notes.txt|]) ""
        mapM_ (\name -> write (aRoot </> [reldir|include/kinds|] </> name) "") [[relfile|a.c|], [relfile|a.cc|], [relfile|a.cpp|], [relfile|a.cxx|], [relfile|a.hh|], [relfile|a.hpp|], [relfile|a.hxx|], [relfile|a.S|], [relfile|a.s|], [relfile|a.asm|], [relfile|a.cmm|], [relfile|a.inc|], [relfile|a.def|]]
        write (aRoot </> [relfile|top.h|]) ""
        write (aRoot </> [relfile|other/z.c|]) ""
        write (sourcesDir </> [relfile|h-b-src/b.cabal|]) "one"
        write (sourcesDir </> [relfile|h-b-src/c.cabal|]) "two"
        write (sourcesDir </> [relfile|h-n-src/README|]) "read me"
        write (sourcesDir </> [relfile|h-u-src/u.cabal|]) "\255"
        write (sourcesDir </> [relfile|h-c-src/c.cabal|]) "not read"
        let programCabal :: String -> SB.ByteString
            programCabal name = TE.encodeUtf8 (Text.pack (concat ["cabal-version: 2.4\nname: ", name, "\nversion: 1\nexecutable ", name, "\n  main-is: Main.hs\n  c-sources: ", name, ".c\n"]))
        mapM_ (\(dir, name) -> write (sourcesDir </> dir </> [relfile|p.cabal|]) (programCabal name) >> write (sourcesDir </> dir </> [relfile|p.c|]) "") [([reldir|h-p-src|], "p"), ([reldir|h-q-src|], "p"), ([reldir|h-r-src|], "p")]
        let crateWithBuildScript = tmp </> [reldir|store/h-k|]
        write (crateWithBuildScript </> [relfile|Cargo.toml|]) ""
        write (crateWithBuildScript </> [relfile|LICENSE-MIT|]) ""
        write (crateWithBuildScript </> [relfile|src/lib.rs|]) ""
        write (crateWithBuildScript </> [relfile|csrc/k.c|]) ""
        write (crateWithBuildScript </> [relfile|vendor/v.h|]) ""
        let changedRecord = tmp </> [reldir|store/h-a-changes|]
        write (changedRecord </> [relfile|changes.json|]) "{\"patches\": [\"a.patch\"], \"files\": [{\"path\": \"cbits/a.c\", \"contents\": \"diffed\"}], \"editedFiles\": []}"
        let unchangedRecord = tmp </> [reldir|store/h-b-changes|]
        write (unchangedRecord </> [relfile|changes.json|]) "{\"patches\": [], \"files\": [], \"editedFiles\": []}"
        let crateWithout = tmp </> [reldir|store/h-l|]
        write (crateWithout </> [relfile|Cargo.toml|]) ""
        write (crateWithout </> [relfile|l.c|]) ""
        let storePathOf :: Path Abs Dir -> Text.Text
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
                  [ (StorePath "/nix/store/h-a-1.tar.gz", ForeignSourceFiles (map SourcePath (["cbits/a.c", "cbits/a.h", "cbits/odd.x", "cbits/sub/deeper.txt", "cbits/sub/rel.def"] ++ map (Text.append "include/kinds/a.") ["S", "asm", "c", "cc", "cmm", "cpp", "cxx", "def", "hh", "hpp", "hxx", "inc", "s"] ++ ["include/x/y.h", "other/w.inc", "top.h"]))),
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
        let sourcesDir = tmp </> [reldir|sources|]
        let root = sourcesDir </> [reldir|h-mono-src|]
        ensureDir (root </> [reldir|sub/cbits|])
        SB.writeFile (fromAbsFile (root </> [relfile|root.cabal|])) "cabal-version: 2.4\nname: root\nversion: 1\nlibrary\n  exposed-modules: Root\n"
        SB.writeFile (fromAbsFile (root </> [relfile|sub/sub.cabal|])) "cabal-version: 2.4\nname: sub\nversion: 1\nlibrary\n  exposed-modules: Sub\n  c-sources: cbits/zlib.c\n"
        SB.writeFile (fromAbsFile (root </> [relfile|sub/cbits/zlib.c|])) ""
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
        let sourcesDir = tmp </> [reldir|sources|]
        let storeSource = tmp </> [reldir|store/h-mono|]
        let copied = sourcesDir </> [reldir|h-mono|]
        forM_ [storeSource, copied] $ \root -> do
          ensureDir (root </> [reldir|mypkg/cbits|])
          SB.writeFile (fromAbsFile (root </> [relfile|mypkg/mypkg.cabal|])) "cabal-version: 2.4\nname: mypkg\nversion: 1\nlibrary\n  exposed-modules: MyPkg\n  c-sources: cbits/my.c\n"
          SB.writeFile (fromAbsFile (root </> [relfile|mypkg/cbits/my.c|])) ""
        let source = StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir storeSource)))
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
        let record = tmp </> [reldir|store/h-sub-changes|]
        ensureDir record
        SB.writeFile (fromAbsFile (record </> [relfile|changes.json|])) "{\"patches\": [], \"files\": [], \"editedFiles\": [], \"sourceSubdir\": \"sub\"}"
        let lateRecord = tmp </> [reldir|store/h-sub-late-changes|]
        ensureDir lateRecord
        SB.writeFile (fromAbsFile (lateRecord </> [relfile|changes.json|])) "{\"patches\": [], \"files\": [], \"editedFiles\": []}"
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
                  packageDirect = DirectnessIndirect
                }
        withSourceSubdirs [package "sub" [storePathOf lateRecord, storePathOf record], package "root" [storePathOf lateRecord], package "none" []]
          `shouldReturn` [ (package "sub" [storePathOf lateRecord, storePathOf record]) {packageSourceSubdir = Just "sub"},
                           package "root" [storePathOf lateRecord],
                           package "none" []
                         ]

    describe "gatherFulfilInputs" $
      it "reads the license files at the root of every unpacked source and those there that fulfilments name or exclude, but no other, and named files below it, of the code of others it holds and of the part itself below its root, the standard texts and the notices given outright, for the fulfilments of the parts there are, and the records of the changes made to them with their diffs" $ \tmp -> do
        let record = tmp </> [reldir|store/h-a-changes|]
        ensureDir (record </> [reldir|diffs|])
        SB.writeFile (fromAbsFile (record </> [relfile|changes.json|])) "{\"patches\": [\"a.patch\"], \"files\": [{\"path\": \"a.c\", \"contents\": \"diffed\"}, {\"path\": \"b.c\", \"contents\": \"incomparable\", \"mode\": {\"before\": \"100644\", \"after\": \"100755\"}}], \"editedFiles\": [\"b.c\"]}"
        SB.writeFile (fromAbsFile (record </> [relfile|diffs/0|])) "a diff"
        SB.writeFile (fromAbsFile (record </> [relfile|diffs/1|])) "b diff"
        let recordPath = StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir record)))
        let sourcesDir = tmp </> [reldir|sources|]
        let unpackedTarball = sourcesDir </> [reldir|h-a-1.tar.gz/a-1|]
        ensureDir (unpackedTarball </> [reldir|v|])
        SB.writeFile (fromAbsFile (unpackedTarball </> [relfile|LICENSE|])) "a license"
        SB.writeFile (fromAbsFile (unpackedTarball </> [relfile|v/v.c|])) "/* Copyright v */"
        SB.writeFile (fromAbsFile (unpackedTarball </> [relfile|v/LICENSE|])) "v license"
        SB.writeFile (fromAbsFile (unpackedTarball </> [relfile|w.c|])) "/* Copyright w */"
        let notOneDirectory = sourcesDir </> [reldir|h-c-src|]
        ensureDir (notOneDirectory </> [reldir|sub|])
        SB.writeFile (fromAbsFile (notOneDirectory </> [relfile|COPYING|])) "c license"
        SB.writeFile (fromAbsFile (notOneDirectory </> [relfile|HISTORY|])) "history"
        SB.writeFile (fromAbsFile (notOneDirectory </> [relfile|c-1.deb|])) "a package too large to read whole"
        let unpackedDir = sourcesDir </> [reldir|h-b-src|]
        ensureDir unpackedDir
        SB.writeFile (fromAbsFile (unpackedDir </> [relfile|COPYING|])) "b license"
        SB.writeFile (fromAbsFile (unpackedDir </> [relfile|README|])) "read me"
        SB.writeFile (fromAbsFile (unpackedDir </> [relfile|AUTHORS|])) "authors"
        -- A license file at the root that links to a file the source does not
        -- hold.
        createFileLink [relfile|doc/LICENSE|] (unpackedDir </> [relfile|LICENSE|])
        ensureDir (unpackedDir </> [reldir|doc|])
        SB.writeFile (fromAbsFile (unpackedDir </> [relfile|doc/COPYING.LGPL|])) "b lgpl"
        let spdxDir = tmp </> [reldir|spdx|]
        ensureDir spdxDir
        SB.writeFile (fromAbsFile (spdxDir </> [relfile|MIT.txt|])) "MIT text"
        SB.writeFile (fromAbsFile (spdxDir </> [relfile|Apache-2.0.txt|])) "Apache text"
        let givenFile = tmp </> [relfile|bulma-LICENSE|]
        SB.writeFile (fromAbsFile givenFile) "bulma license"
        let givenOtherFile = tmp </> [relfile|other-LICENSE|]
        SB.writeFile (fromAbsFile givenOtherFile) "other license"
        let givenVendoredFile = tmp </> [relfile|v-NOTICE|]
        SB.writeFile (fromAbsFile givenVendoredFile) "v notice"
        SB.writeFile (fromAbsFile (spdxDir </> [relfile|ISC.txt|])) "ISC text"
        let storePath :: Path Abs File -> StorePath
            storePath path = StorePath (Text.pack (fromAbsFile path))
        let part :: Text -> Text -> OwedPart
            part name src =
              OwedPart
                { owedPartName = PartName name,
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
                      Source
                        { sourceRootFiles = Map.singleton "LICENSE" "a license",
                          sourceNamedFiles =
                            Map.fromList
                              [ ([relfile|v/LICENSE|], "v license"),
                                ([relfile|v/v.c|], "/* Copyright v */"),
                                ([relfile|w.c|], "/* Copyright w */")
                              ]
                        }
                    ),
                    ( StorePath "/nix/store/h-c-src",
                      Source
                        { sourceRootFiles = Map.fromList [("COPYING", "c license"), ("HISTORY", "history")],
                          sourceNamedFiles = Map.empty
                        }
                    ),
                    ( StorePath "/nix/store/h-b-src",
                      Source
                        { sourceRootFiles = Map.fromList [("AUTHORS", "authors"), ("COPYING", "b license")],
                          sourceNamedFiles = Map.singleton [relfile|doc/COPYING.LGPL|] "b lgpl"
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
                    }
            }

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
                  packageDirect = DirectnessIndirect
                }
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n/nix/store/h-loaded-1\n/nix/store/h-shared-1\n/nix/store/h-tool-1\n/nix/store/h-generated\n"
        -- The closure holds what NixOS generates from its modules, which
        -- belongs to no package.
        let generatedFile = tmp </> [relfile|generated|]
        SB.writeFile (fromAbsFile generatedFile) "/nix/store/h-generated\n"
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
                          actGenerated = Just (StorePath (Text.pack (fromAbsFile generatedFile)))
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
                      cPackage "tool"
                    ],
                  manifestKnown =
                    Map.fromList
                      [ (name, emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})
                      | name <- ["app", "loaded", "compiled", "shared", "tool"]
                      ]
                }
        let outFile = tmp </> [relfile|obligations.json|]
        let storePaths :: [Text.Text] -> Set.Set StorePath
            storePaths = Set.fromList . map (\name -> StorePath (Text.concat ["/nix/store/h-", name, "-1"]))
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
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart
                    { owedPartName = "compiled",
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
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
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
                    }
                ]
            )

      it "compiles in the crates cargo metadata says a distributed Rust package compiles in, and asks whose the foreign files of those with a build script are" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let scripted = tmp </> [reldir|store/h-scripted|]
        write (scripted </> [relfile|LICENSE|]) "scripted license"
        write (scripted </> [relfile|c/x.c|]) ""
        let plain = tmp </> [reldir|store/h-plain|]
        write (plain </> [relfile|LICENSE-MIT|]) "plain license"
        write (plain </> [relfile|x.c|]) ""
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
                          actGenerated = Nothing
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
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n"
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
          `shouldThrow` ((== "scripted: it compiles or includes foreign files, so say in its cSources which are its own and which are another project's: c/x.c\n") . renderLicensureFailure)

      it "asks how the crates that only a build script depends on are used, where their sources hold foreign files, and those whose sources it cannot look in" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let sys = tmp </> [reldir|store/h-mlua-sys|]
        write (sys </> [relfile|LICENSE|]) "mlua-sys license"
        write (sys </> [relfile|build/main.rs|]) ""
        let luaSrc = tmp </> [reldir|store/h-lua-src|]
        write (luaSrc </> [relfile|LICENSE|]) "lua-src license"
        write (luaSrc </> [relfile|lua-5.4/lapi.c|]) ""
        let cc = tmp </> [reldir|store/h-cc|]
        write (cc </> [relfile|LICENSE|]) "cc license"
        write (cc </> [relfile|src/detect_compiler_family.c|]) ""
        let pkgConfig = tmp </> [reldir|store/h-pkg-config|]
        write (pkgConfig </> [relfile|LICENSE|]) "pkg-config license"
        write (pkgConfig </> [relfile|src/lib.rs|]) ""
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
                          actGenerated = Nothing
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
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n"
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
          `shouldThrow` ( (==)
                            ( unlines
                                [ "lua-src: it is a crate that only build scripts depend on, whose source holds, or may hold, foreign files that a build script may compile into what it builds, so say in its use whether one does: static if so, none if it only runs while compiling, saying why.",
                                  "cc: it is a crate that only build scripts depend on, whose source holds, or may hold, foreign files that a build script may compile into what it builds, so say in its use whether one does: static if so, none if it only runs while compiling, saying why.",
                                  "missing-src: it is a crate that only build scripts depend on, whose source holds, or may hold, foreign files that a build script may compile into what it builds, so say in its use whether one does: static if so, none if it only runs while compiling, saying why."
                                ]
                            )
                            . renderLicensureFailure
                        )

      it "reports a Rust package with a vendored crate whose source licensure's build did not find, rather than any of its crates" $ \tmp -> do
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
                          actGenerated = Nothing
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
                          packageDirect = DirectnessIndirect
                        }
                    ],
                  manifestKnown = Map.fromList [("app", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})],
                  manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
                }
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n"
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
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let sys = tmp </> [reldir|store/h-mlua-sys|]
        write (sys </> [relfile|LICENSE|]) "mlua-sys license"
        write (sys </> [relfile|build/main.rs|]) ""
        let luaSrc = tmp </> [reldir|store/h-lua-src|]
        write (luaSrc </> [relfile|LICENSE|]) "lua-src license"
        write (luaSrc </> [relfile|lua-5.4/lapi.c|]) ""
        let cc = tmp </> [reldir|store/h-cc|]
        write (cc </> [relfile|LICENSE|]) "cc license"
        write (cc </> [relfile|src/detect_compiler_family.c|]) ""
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
                          actGenerated = Nothing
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
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n"
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        let outFile = tmp </> [relfile|obligations.json|]
        writeObligations [] manifest sourcesDir outFile closure scan
        written <- LB.readFile (fromAbsFile outFile)
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart
                    { owedPartName = "lua-src",
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf luaSrc),
                      owedPartSources = [storePathOf luaSrc],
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
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionStatic,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf sys),
                      owedPartSources = [storePathOf sys],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    }
                ]
            )

      it "lists a crate that only a build script of a Rust program of others depends on as shipped in it, where an entry says it is compiled in" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let sys = tmp </> [reldir|store/h-mlua-sys|]
        write (sys </> [relfile|LICENSE|]) "mlua-sys license"
        write (sys </> [relfile|build/main.rs|]) ""
        let luaSrc = tmp </> [reldir|store/h-lua-src|]
        write (luaSrc </> [relfile|LICENSE|]) "lua-src license"
        write (luaSrc </> [relfile|lua-5.4/lapi.c|]) ""
        let cc = tmp </> [reldir|store/h-cc|]
        write (cc </> [relfile|LICENSE|]) "cc license"
        write (cc </> [relfile|src/detect_compiler_family.c|]) ""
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
                          actGenerated = Nothing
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
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n/nix/store/h-tool-1\n"
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        let outFile = tmp </> [relfile|obligations.json|]
        writeObligations [] manifest sourcesDir outFile closure scan
        written <- LB.readFile (fromAbsFile outFile)
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart
                    { owedPartName = "lua-src",
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf luaSrc),
                      owedPartSources = [storePathOf luaSrc],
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
                      owedPartActs = ["release"],
                      owedPartVersion = "1",
                      owedPartUse = SectionShipped,
                      owedPartForm = FormObject,
                      owedPartLicenses = [LicenseNameMIT],
                      owedPartChosenFrom = Nothing,
                      owedPartSource = Just (storePathOf sys),
                      owedPartSources = [storePathOf sys],
                      owedPartOwedTo = Map.singleton "recipients" [ObligationShown ShownNotice],
                      owedPartChanges = [],
                      owedPartVendored = [],
                      owedPartLaterVersions = [],
                      owedPartOverridden = []
                    },
                  OwedPart
                    { owedPartName = "tool",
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

      it "compiles in the boot libraries of GHC that a distributed Haskell package and the Haskell libraries it links depend on, with what GHC hands on that those link against" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let conf :: String -> String -> [String] -> [String] -> SB.ByteString
            conf name license depends extra =
              TE.encodeUtf8 . Text.pack $
                unlines
                  [ concat ["name: ", name],
                    "version: 1",
                    concat ["id: ", name, "-1"],
                    concat ["key: ", name, "-1"],
                    concat ["license: ", license],
                    concat ["hs-libraries: HS", name, "-1"],
                    concat ["depends: ", unwords depends],
                    concat ["extra-libraries: ", unwords extra]
                  ]
        let boot = tmp </> [reldir|store/h-ghc-boot|]
        write (boot </> [relfile|package.conf.d/rts.conf|]) (conf "rts" "BSD-3-Clause" [] ["c", "ffi"])
        write (boot </> [relfile|package.conf.d/base.conf|]) (conf "base" "BSD-3-Clause" ["rts-1"] [])
        write (boot </> [relfile|package.conf.d/terminfo.conf|]) (conf "terminfo" "BSD-3-Clause" ["base-1"] ["tinfo"])
        write (boot </> [relfile|package.conf.d/unused.conf|]) (conf "unused" "GPL-3.0-only" ["base-1"] [])
        write (boot </> [relfile|package.conf.d/exeonly.conf|]) (conf "exeonly" "BSD-3-Clause" ["base-1"] [])
        write (boot </> [relfile|package.conf.d/README|]) "version: not a version\n"
        write (boot </> [relfile|package.conf.d/rts.conf.copy|]) "version: not a version\n"
        write (boot </> [relfile|changes/base/changes.json|]) "{\"files\": [{\"path\": \"GHC/Base.hs\", \"contents\": \"diffed\"}]}"
        mapM_
          ( \name -> do
              dir <- parseRelDir name
              write (boot </> [reldir|sources|] </> dir </> [relfile|LICENSE|]) "BSD-3-Clause"
              cabalFile <- parseRelFile (concat [name, ".cabal"])
              write (boot </> [reldir|sources|] </> dir </> cabalFile) (TE.encodeUtf8 (Text.pack (concat ["cabal-version: 2.4\nname: ", name, "\nversion: 1\nlibrary\n"])))
          )
          ["rts", "base", "terminfo", "unused", "exeonly"]
        let libffi = tmp </> [reldir|store/h-libffi-1|]
        write (libffi </> [relfile|lib/libffi.so.8|]) ""
        write (libffi </> [relfile|lib/libffi.la|]) ""
        let ncurses = tmp </> [reldir|store/h-ncurses-1|]
        write (ncurses </> [relfile|lib/libtinfo.a|]) ""
        let lib = tmp </> [reldir|store/h-lib-1|]
        write (lib </> [relfile|lib/ghc-9.10.3/lib/package.conf.d/lib-1.conf|]) (conf "lib" "MIT" ["terminfo-1", "elsewhere-1"] [])
        write (sourcesDir </> [relfile|h-lib-src/lib.cabal|]) "cabal-version: 2.4\nname: lib\nversion: 1\nlibrary\n"
        let notlib = tmp </> [reldir|store/h-notlib-1|]
        write (notlib </> [relfile|lib/ghc-9.10.3/lib/package.conf.d/notlib-1.conf|]) (conf "notlib" "MIT" ["unused-1"] [])
        let unitsFile = tmp </> [relfile|store/h-app-units|]
        write unitsFile "lib-1\n\n"
        let libUnitsFile = tmp </> [relfile|store/h-lib-units|]
        write libUnitsFile "exeonly-1\n"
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
                          actFound = ["app", "lib", "notlib", "libffi", "ncurses"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile (tmp </> [relfile|closure|]))),
                          actGenerated = Nothing
                        },
                  manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
                  manifestPackages =
                    [ (package "app" PackageKindNix [tmp </> [reldir|store/h-app-1|]])
                        { packageLinksAgainst = ["lib", "notlib"],
                          packageOurs = OwnershipOurs,
                          packageDistributed = DistributionGiven
                        },
                      (package "lib" PackageKindHaskell [lib]) {packageSource = Just (StorePath "/nix/store/h-lib-src")},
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
                  manifestGhcs = [Ghc "ghc" (storePathOf boot) ["libffi", "ncurses", "absent"] [StorePath "/nix/store/h-ghc-src"]]
                }
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) (TE.encodeUtf8 (unStorePath (storePathOf (tmp </> [reldir|store/h-app-1|]))))
        let staticFile = tmp </> [relfile|static|]
        SB.writeFile (fromAbsFile staticFile) (TE.encodeUtf8 (Text.pack (unlines (map (Text.unpack . unStorePath . storePathOf) [lib, libffi, ncurses, notlib]))))
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        let outFile = tmp </> [relfile|obligations.json|]
        scan <- readStoreScan emptyFile staticFile staticFile staticFile
        closure <- readStorePaths closureFile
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
              OwedPart name "1" SectionStatic FormObject [LicenseNameBSD3Clause] [] Nothing (Just (storePathOf (boot </> [reldir|sources|] </> dir))) [StorePath "/nix/store/h-ghc-src"] (Map.singleton "recipients" [ObligationShown ShownNotice]) [] [] [] ["release"]
        let overridden = [Overridden OverriddenWhatVendored (Just "It holds nothing else.")]
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ (bootPart "base" [reldir|base|]) {owedPartChanges = [storePathOf (boot </> [reldir|changes/base|])]},
                  bootPart "exeonly" [reldir|exeonly|],
                  OwedPart
                    { owedPartName = "lib",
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
                    { owedPartName = "libffi",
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
        let sourcesDir = tmp </> [reldir|sources|]
        let write :: Path Abs File -> SB.ByteString -> IO ()
            write file contents = do
              ensureDir (parent file)
              SB.writeFile (fromAbsFile file) contents
        write (sourcesDir </> [relfile|h-program-src/program.cabal|]) "cabal-version: 2.4\nname: program\nversion: 1\nexecutable program\n  main-is: Main.hs\n  c-sources: program.c\n"
        write (sourcesDir </> [relfile|h-program-src/program.c|]) ""
        let closureFile = tmp </> [relfile|closure|]
        write closureFile "/nix/store/h-program-1\n"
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
                          actGenerated = Nothing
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
                          packageDirect = DirectnessIndirect
                        }
                    ]
                }
        let emptyFile = tmp </> [relfile|empty|]
        write emptyFile ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths closureFile
        writeObligations
          []
          manifest
          sourcesDir
          (tmp </> [relfile|obligations.json|])
          closure
          scan
          `shouldThrow` ((== "program: it compiles or includes foreign files, so say in its cSources which are its own and which are another project's: program.c\n") . renderLicensureFailure)

      it "fails on a GHC whose package database is not at an absolute path" $ \tmp -> do
        let manifest =
              emptyManifest {manifestGhcs = [Ghc "ghc" (StorePath "relative") [] []]}
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths emptyFile
        writeObligations
          []
          manifest
          tmp
          (tmp </> [relfile|obligations.json|])
          closure
          scan
          `shouldThrow` ((== "Not a directory: relative") . renderLicensureFailure)

      it "fails on a unit of GHC's package database it cannot read" $ \tmp -> do
        let boot = tmp </> [reldir|store/h-ghc-boot|]
        let confFile = boot </> [relfile|package.conf.d/broken.conf|]
        ensureDir (parent confFile)
        SB.writeFile (fromAbsFile confFile) "version: not a version\n"
        let manifest =
              emptyManifest {manifestGhcs = [Ghc "ghc" (StorePath (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir boot)))) [] []]}
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths emptyFile
        writeObligations
          []
          manifest
          tmp
          (tmp </> [relfile|obligations.json|])
          closure
          scan
          `shouldThrow` ((== unwords ["Could not read the unit in", concat [fromAbsFile confFile, ":"], ".:1:10: \nunexpected \"n\"\nexpecting white space, \"\\\"\" or version digit (integral without leading zeroes)\n\n"]) . renderLicensureFailure)

      it "fails on cargo metadata that is not at an absolute path" $ \tmp -> do
        let manifest =
              emptyManifest {manifestCargoMetadata = [CargoMetadata "app" (StorePath "relative")]}
        let emptyFile = tmp </> [relfile|empty|]
        SB.writeFile (fromAbsFile emptyFile) ""
        scan <- readStoreScan emptyFile emptyFile emptyFile emptyFile
        closure <- readStorePaths emptyFile
        writeObligations
          []
          manifest
          tmp
          (tmp </> [relfile|obligations.json|])
          closure
          scan
          `shouldThrow` ((== "Not a file: relative") . renderLicensureFailure)

      it "fails on a problem of an act, in the runtime closure of that act alone" $ \tmp -> do
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-unknown-1\n"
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
                  actGenerated = Nothing
                }
        let manifest = emptyManifest {manifestActs = Map.fromList [("unknown", act closureFile), ("empty", act emptyFile)]}
        scan <- readStoreScan closureFile closureFile closureFile closureFile
        closure <- readStorePaths closureFile
        writeObligations
          []
          manifest
          tmp
          (tmp </> [relfile|out.json|])
          closure
          scan
          `shouldThrow` ((== "unknown: /nix/store/h-unknown-1 is in the runtime closure of what is distributed, but is not an output of any package found, so add its package to the extraRoots of the act that gives it, or to the runs.packages of the act that runs it, or, where no package of nixpkgs is it, say what it is in extraParts, by its name and version, or, if it is a file of our own, add it to ours.paths.\n") . renderLicensureFailure)

      it "fails on every problem at once: those of the runtime closure given, the extra roots of each act that change nothing for it, and what is owed that cannot be" $ \tmp -> do
        let closureFile = tmp </> [relfile|closure|]
        SB.writeFile (fromAbsFile closureFile) "/nix/store/h-unknown-1\n"
        let manifest =
              emptyManifest
                { manifestActs =
                    Map.singleton
                      "release"
                      Act
                        { actRoots = [],
                          actDelivery = DeliveryCopies,
                          actTo = "recipients" :| [],
                          actFound = [],
                          actExtraRoots = ["/nix/store/h-unused.drv"],
                          actParts = Map.empty,
                          actClosure = StorePath (Text.pack (fromAbsFile closureFile)),
                          actGenerated = Nothing
                        }
                }
        scan <- readStoreScan closureFile closureFile closureFile closureFile
        closure <- readStorePaths closureFile
        writeObligations
          [ClosureProblemSystemLibraryUnneeded "libcuda.so.1"]
          manifest
          tmp
          (tmp </> [relfile|out.json|])
          closure
          scan
          `shouldThrow` ( (==)
                            ( unlines
                                [ "systemLibraries.\"libcuda.so.1\": nothing needs it from outside the search path of the dynamic loader any more, so it can go.",
                                  "acts.release.extraRoots: no output of /nix/store/h-unused.drv is in the runtime closure of the act any more, so it changes nothing for the act and can go.",
                                  "/nix/store/h-unknown-1 is in the runtime closure of what is distributed, but is not an output of any package found, so add its package to the extraRoots of the act that gives it, or to the runs.packages of the act that runs it, or, where no package of nixpkgs is it, say what it is in extraParts, by its name and version, or, if it is a file of our own, add it to ours.paths."
                                ]
                            )
                            . renderLicensureFailure
                        )

    describe "runGenerated" $ do
      it "writes the outputs and the files of what NixOS made of its modules, walking into what those are made of, and no further into what a package is built with than telling it is a package" $ \tmp -> do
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
        write [relfile|derivations|] (unlines [pathOf [relfile|etc.drv|]])
        let outFile = tmp </> [relfile|generated|]
        runGenerated
          GeneratedSettings
            { generatedSettingsDerivationsFile = derivationsFile,
              generatedSettingsOutFile = outFile
            }
        readStorePaths outFile
          `shouldReturn` map StorePath ["/nix/store/h-etc", "/nix/store/h-configuration.nix", "/nix/store/h-module", "/nix/store/h-submodule"]

      it "fails on a derivation it cannot read" $ \tmp -> do
        let derivationsFile = tmp </> [relfile|derivations|]
        let unreadable = tmp </> [relfile|unreadable.drv|]
        SB.writeFile (fromAbsFile unreadable) "Other()"
        SB.writeFile (fromAbsFile derivationsFile) (TE.encodeUtf8 (Text.pack (unlines [fromAbsFile unreadable])))
        runGenerated
          GeneratedSettings
            { generatedSettingsDerivationsFile = derivationsFile,
              generatedSettingsOutFile = tmp </> [relfile|generated|]
            }
          `shouldThrow` ((== unwords [fromAbsFile unreadable, "is not a derivation licensure can read."]) . renderLicensureFailure)

    describe "runFulfil" $ do
      it "writes what a licenses page lists" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir (sourcesDir </> [reldir|h-s-src|])
        SB.writeFile (fromAbsFile (sourcesDir </> [relfile|h-s-src/LICENSE|])) "s license"
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec
            ( Obligations
                [ OwedPart
                    { owedPartName = "s",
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
          `shouldReturn` Right (Licenses [] [] [Part "s" "1" [LicenseNameMIT] (Just "s license") [] [] Nothing] [] [])

      it "fails on an obligation nothing fulfils" $ \tmp -> do
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec
            ( Obligations
                [ OwedPart
                    { owedPartName = "s",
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
        runFulfil
          FulfilSettings
            { fulfilSettingsObligationsFile = obligationsFile,
              fulfilSettingsFulfilmentsFile = fulfilmentsFile,
              fulfilSettingsSourcesDir = tmp,
              fulfilSettingsOutFile = tmp </> [relfile|licenses.json|]
            }
          `shouldThrow` ((== "s: it is a shipped part whose source must come along, but nixpkgs names none, so give its sources in its entry.\n") . renderLicensureFailure)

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
