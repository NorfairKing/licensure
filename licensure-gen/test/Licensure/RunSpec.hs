{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.RunSpec (spec) where

import Autodocodec
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure
import Licensure.Cargo
import Licensure.Fulfil
import Licensure.Fulfilments
import Licensure.Manifest
import Licensure.Obligations
import Licensure.OptParse
import Licensure.Owe
import Licensure.Run
import Licensure.TestUtils
import Path
import Path.IO (ensureDir)
import Test.Syd
import Test.Syd.Path

spec :: Spec
spec =
  tempDirSpec "licensure" $ do
    describe "gatherOweInputs" $
      it "reads the foreign files of every unpacked Haskell library from its one cabal file, and why it cannot where it cannot, those of every crate with a build script, and the root files of every source" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        let write :: Path Abs File -> String -> IO ()
            write file contents = do
              ensureDir (parent file)
              writeFile (fromAbsFile file) contents
        let aRoot = sourcesDir </> [reldir|h-a-1.tar.gz/a-1|]
        write (aRoot </> [relfile|a.cabal|]) "cabal-version: 2.4\nname: a\nversion: 1\nlibrary\n  exposed-modules: A\n  c-sources: cbits/a.c cbits/odd.x\n  include-dirs: include missing\n  install-includes: top.h absent.h\n"
        write (aRoot </> [relfile|cbits/odd.x|]) ""
        write (aRoot </> [relfile|cbits/sub/z.c|]) ""
        write (aRoot </> [relfile|cbits/a.c|]) ""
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
        let crateWithBuildScript = tmp </> [reldir|store/h-k|]
        write (crateWithBuildScript </> [relfile|Cargo.toml|]) ""
        write (crateWithBuildScript </> [relfile|LICENSE-MIT|]) ""
        write (crateWithBuildScript </> [relfile|src/lib.rs|]) ""
        write (crateWithBuildScript </> [relfile|csrc/k.c|]) ""
        write (crateWithBuildScript </> [relfile|vendor/v.h|]) ""
        let crateWithout = tmp </> [reldir|store/h-l|]
        write (crateWithout </> [relfile|Cargo.toml|]) ""
        write (crateWithout </> [relfile|l.c|]) ""
        let storePathOf :: Path Abs Dir -> Text.Text
            storePathOf = Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let package name src =
              Package
                { packageKey = name,
                  packageName = name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just (StorePath src),
                  packageSources = [],
                  packageOutputs = [],
                  packageLinkedIn = True,
                  packageOurs = False,
                  packageDistributed = False,
                  packageKind = PackageKindHaskell,
                  packageDirect = False
                }
        let manifest =
              emptyManifest
                { manifestPackages =
                    [ package "a" "/nix/store/h-a-1.tar.gz",
                      package "b" "/nix/store/h-b-src",
                      package "n" "/nix/store/h-n-src",
                      package "u" "/nix/store/h-u-src",
                      (package "c" "/nix/store/h-c-src") {packageKind = PackageKindNix},
                      package "unpacked-nowhere" "/nix/store/h-gone",
                      (package "k" (storePathOf crateWithBuildScript)) {packageKind = PackageKindCrate},
                      (package "l" (storePathOf crateWithout)) {packageKind = PackageKindCrate}
                    ]
                }
        inputs <- gatherOweInputs manifest (Set.singleton (StorePath (storePathOf crateWithBuildScript))) sourcesDir [StorePath "/nix/store/h-x"] (Set.singleton (StorePath "/nix/store/h-x")) (Set.singleton (StorePath "/nix/store/h-y")) (Set.singleton (StorePath "/nix/store/h-z"))
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [StorePath "/nix/store/h-x"],
              oweInputsLinked = Set.singleton (StorePath "/nix/store/h-x"),
              oweInputsShared = Set.singleton (StorePath "/nix/store/h-y"),
              oweInputsStatic = Set.singleton (StorePath "/nix/store/h-z"),
              oweInputsForeignSources =
                Map.fromList
                  [ (StorePath "/nix/store/h-a-1.tar.gz", ForeignSourceFiles (["cbits/a.c", "cbits/a.h", "cbits/odd.x"] ++ map (Text.append "include/kinds/a.") ["S", "asm", "c", "cc", "cmm", "cpp", "cxx", "def", "hh", "hpp", "hxx", "inc", "s"] ++ ["include/x/y.h", "top.h"])),
                    (StorePath "/nix/store/h-b-src", ForeignSourceSeveralCabalFiles ["b.cabal", "c.cabal"]),
                    (StorePath "/nix/store/h-n-src", ForeignSourceNoCabalFile),
                    (StorePath "/nix/store/h-u-src", ForeignSourceUnparseableCabalFile),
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
                    (StorePath (storePathOf crateWithBuildScript), ["Cargo.toml", "LICENSE-MIT"]),
                    (StorePath (storePathOf crateWithout), ["Cargo.toml", "l.c"])
                  ]
            }

    describe "gatherFulfilInputs" $
      it "reads the root files and named files of every unpacked source, the standard texts and the notices given outright, for the fulfilments of the parts there are" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        let unpackedTarball = sourcesDir </> [reldir|h-a-1.tar.gz/a-1|]
        ensureDir (unpackedTarball </> [reldir|v|])
        writeFile (fromAbsFile (unpackedTarball </> [relfile|LICENSE|])) "a license"
        writeFile (fromAbsFile (unpackedTarball </> [relfile|v/v.c|])) "/* Copyright v */"
        writeFile (fromAbsFile (unpackedTarball </> [relfile|v/LICENSE|])) "v license"
        writeFile (fromAbsFile (unpackedTarball </> [relfile|w.c|])) "/* Copyright w */"
        let notOneDirectory = sourcesDir </> [reldir|h-c-src|]
        ensureDir (notOneDirectory </> [reldir|sub|])
        writeFile (fromAbsFile (notOneDirectory </> [relfile|COPYING|])) "c license"
        let unpackedDir = sourcesDir </> [reldir|h-b-src|]
        ensureDir unpackedDir
        writeFile (fromAbsFile (unpackedDir </> [relfile|COPYING|])) "b license"
        writeFile (fromAbsFile (unpackedDir </> [relfile|README|])) "read me"
        let spdxDir = tmp </> [reldir|spdx|]
        ensureDir spdxDir
        writeFile (fromAbsFile (spdxDir </> [relfile|MIT.txt|])) "MIT text"
        writeFile (fromAbsFile (spdxDir </> [relfile|Apache-2.0.txt|])) "Apache text"
        let givenFile = tmp </> [relfile|bulma-LICENSE|]
        writeFile (fromAbsFile givenFile) "bulma license"
        let givenOtherFile = tmp </> [relfile|other-LICENSE|]
        writeFile (fromAbsFile givenOtherFile) "other license"
        writeFile (fromAbsFile (spdxDir </> [relfile|ISC.txt|])) "ISC text"
        let storePath path = StorePath (Text.pack (fromAbsFile path))
        let part name src =
              OwedPart
                { owedPartName = name,
                  owedPartVersion = "1",
                  owedPartUse = SectionStatic,
                  owedPartLicenses = [LicenseMIT],
                  owedPartChosenFrom = Nothing,
                  owedPartSource = Just (StorePath src),
                  owedPartSources = [],
                  owedPartOwed = Owed True False,
                  owedPartVendored = [],
                  owedPartOverridden = []
                }
        let obligations =
              Obligations
                [ part "a" "/nix/store/h-a-1.tar.gz",
                  part "a-again" "/nix/store/h-a-1.tar.gz",
                  part "b" "/nix/store/h-b-src",
                  part "c" "/nix/store/h-c-src",
                  part "unpacked-nowhere" "/nix/store/h-gone",
                  (part "bulma" "/nix/store/h-bulma-src") {owedPartSource = Nothing},
                  (part "elsewhere" "/nix/store/h-elsewhere-src") {owedPartSource = Nothing}
                ]
        let fulfilments =
              Fulfilments
                { fulfilmentsSpdxDir = spdxDir,
                  fulfilmentsParts =
                    Map.fromList
                      [ ("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("v", VendoredFulfilment [[relfile|v/LICENSE|], [relfile|v/missing|]] [[relfile|v/v.c|]] [LicenseMIT, LicenseApache2, LicenseOther "NOT-SPDX"] False)]}),
                        ("bulma", emptyFulfilment {fulfilmentText = Just (storePath givenFile)}),
                        ("elsewhere", emptyFulfilment {fulfilmentText = Just (StorePath "/nowhere")}),
                        ("owes-nothing", emptyFulfilment {fulfilmentText = Just (storePath givenOtherFile)})
                      ],
                  fulfilmentsKnown =
                    Map.fromList
                      [ ("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("shadowed", VendoredFulfilment [] [[relfile|w.c|]] [LicenseISC] False)]}),
                        ("a-again", emptyFulfilment {fulfilmentVendored = Map.fromList [("w", VendoredFulfilment [] [[relfile|w.c|]] [] False)]}),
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
                        { sourceRootFiles = [("LICENSE", "a license"), ("w.c", "/* Copyright w */")],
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
                        { sourceRootFiles = [("COPYING", "c license")],
                          sourceNamedFiles = Map.empty
                        }
                    ),
                    ( StorePath "/nix/store/h-b-src",
                      Source
                        { sourceRootFiles = [("COPYING", "b license"), ("README", "read me")],
                          sourceNamedFiles = Map.empty
                        }
                    )
                  ],
              fulfilInputsSpdxTexts = Map.fromList [(LicenseApache2, "Apache text"), (LicenseMIT, "MIT text")],
              fulfilInputsTexts = Map.fromList [(storePath givenFile, "bulma license")]
            }

    describe "runObligations" $ do
      it "writes what is owed for what is distributed, from what is loaded, what holds shared libraries and what holds static archives" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let manifestFile = tmp </> [relfile|manifest.json|]
        let cPackage name =
              Package
                { packageKey = name,
                  packageName = name,
                  packageLinksAgainst = [],
                  packagePropagates = [],
                  packageCompiledInWith = [],
                  packageBuiltWith = [],
                  packageVersion = "1",
                  packageLicenses = [ExpressionLeaf (PackageLicense LicenseMIT True)],
                  packageSource = Nothing,
                  packageSources = [],
                  packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name, "-1"]))],
                  packageLinkedIn = False,
                  packageOurs = False,
                  packageDistributed = False,
                  packageKind = PackageKindNix,
                  packageDirect = False
                }
        LB.writeFile (fromAbsFile manifestFile) $
          encodeJSONViaCodec
            emptyManifest
              { manifestPolicy = Policy [LicenseMIT] [],
                manifestPackages =
                  [ (cPackage "app")
                      { packageLinksAgainst = ["loaded", "compiled"],
                        packageOurs = True,
                        packageDistributed = True
                      },
                    cPackage "loaded",
                    cPackage "compiled",
                    cPackage "shared"
                  ],
                manifestKnown =
                  Map.fromList
                    [ (name, emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [] "It holds nothing else.")})
                    | name <- ["loaded", "compiled", "shared"]
                    ]
              }
        let closureFile = tmp </> [relfile|closure|]
        writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n/nix/store/h-loaded-1\n/nix/store/h-shared-1\n"
        let linkedFile = tmp </> [relfile|linked|]
        writeFile (fromAbsFile linkedFile) "/nix/store/h-loaded-1\n"
        let sharedFile = tmp </> [relfile|shared|]
        writeFile (fromAbsFile sharedFile) "/nix/store/h-shared-1\n"
        let staticFile = tmp </> [relfile|static|]
        writeFile (fromAbsFile staticFile) "/nix/store/h-loaded-1\n/nix/store/h-compiled-1\n"
        let outFile = tmp </> [relfile|obligations.json|]
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = closureFile,
              obligationsSettingsLinkedFile = linkedFile,
              obligationsSettingsSharedFile = sharedFile,
              obligationsSettingsStaticFile = staticFile,
              obligationsSettingsSourcesDir = sourcesDir,
              obligationsSettingsOutFile = outFile
            }
        written <- LB.readFile (fromAbsFile outFile)
        let overridden = [Overridden "vendored" (Just "It holds nothing else.")]
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart "compiled" "1" SectionStatic [LicenseMIT] Nothing Nothing [] (Owed True False) [] overridden,
                  OwedPart "loaded" "1" SectionDynamic [LicenseMIT] Nothing Nothing [] (Owed True False) [] overridden,
                  OwedPart "shared" "1" SectionDynamic [LicenseMIT] Nothing Nothing [] (Owed True False) [] overridden
                ]
            )

      it "compiles in the crates cargo metadata says a distributed Rust package compiles in, and asks whose the foreign files of those with a build script are" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let write :: Path Abs File -> String -> IO ()
            write file contents = do
              ensureDir (parent file)
              writeFile (fromAbsFile file) contents
        let scripted = tmp </> [reldir|store/h-scripted|]
        write (scripted </> [relfile|LICENSE|]) "scripted license"
        write (scripted </> [relfile|c/x.c|]) ""
        let plain = tmp </> [reldir|store/h-plain|]
        write (plain </> [relfile|LICENSE-MIT|]) "plain license"
        write (plain </> [relfile|x.c|]) ""
        let storePathOf :: Path Abs Dir -> StorePath
            storePathOf = StorePath . Text.dropWhileEnd (== '/') . Text.pack . fromAbsDir
        let crate crateId license kinds dir =
              MetadataPackage
                { metadataPackageId = crateId,
                  metadataPackageName = crateId,
                  metadataPackageVersion = "1",
                  metadataPackageLicense = Just license,
                  metadataPackageTargetKinds = kinds,
                  metadataPackageSource = Just (storePathOf dir)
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
        let manifestFile = tmp </> [relfile|manifest.json|]
        LB.writeFile (fromAbsFile manifestFile) $
          encodeJSONViaCodec
            emptyManifest
              { manifestPackages =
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
                        packageSources = [],
                        packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1")],
                        packageLinkedIn = False,
                        packageOurs = True,
                        packageDistributed = True,
                        packageKind = PackageKindNix,
                        packageDirect = False
                      }
                  ],
                manifestCargoMetadata = [CargoMetadata "app" (StorePath (Text.pack (fromAbsFile metadataFile)))]
              }
        let closureFile = tmp </> [relfile|closure|]
        writeFile (fromAbsFile closureFile) "/nix/store/h-app-1\n"
        let emptyFile = tmp </> [relfile|empty|]
        writeFile (fromAbsFile emptyFile) ""
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = closureFile,
              obligationsSettingsLinkedFile = emptyFile,
              obligationsSettingsSharedFile = emptyFile,
              obligationsSettingsStaticFile = emptyFile,
              obligationsSettingsSourcesDir = sourcesDir,
              obligationsSettingsOutFile = tmp </> [relfile|obligations.json|]
            }
          `shouldThrow` (== LicensureFailure "scripted: it compiles or includes foreign files, so say in its cSources which are its own and which are another project's: c/x.c\n")

      it "fails on cargo metadata that is not at an absolute path" $ \tmp -> do
        let manifestFile = tmp </> [relfile|manifest.json|]
        LB.writeFile (fromAbsFile manifestFile) $
          encodeJSONViaCodec emptyManifest {manifestCargoMetadata = [CargoMetadata "app" (StorePath "relative")]}
        let emptyFile = tmp </> [relfile|empty|]
        writeFile (fromAbsFile emptyFile) ""
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = emptyFile,
              obligationsSettingsLinkedFile = emptyFile,
              obligationsSettingsSharedFile = emptyFile,
              obligationsSettingsStaticFile = emptyFile,
              obligationsSettingsSourcesDir = tmp,
              obligationsSettingsOutFile = tmp </> [relfile|obligations.json|]
            }
          `shouldThrow` (== LicensureFailure "Not a file: relative")

      it "fails on a manifest it cannot read" $ \tmp -> do
        let manifestFile = tmp </> [relfile|manifest.json|]
        writeFile (fromAbsFile manifestFile) "{}"
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = manifestFile,
              obligationsSettingsLinkedFile = manifestFile,
              obligationsSettingsSharedFile = manifestFile,
              obligationsSettingsStaticFile = manifestFile,
              obligationsSettingsSourcesDir = tmp,
              obligationsSettingsOutFile = tmp </> [relfile|out.json|]
            }
          `shouldThrow` (== LicensureFailure (unwords ["Could not parse the manifest in", concat [fromAbsFile manifestFile, ":"], "Error in $: key \"policy\" not found"]))

      it "fails on a problem" $ \tmp -> do
        let manifestFile = tmp </> [relfile|manifest.json|]
        LB.writeFile (fromAbsFile manifestFile) (encodeJSONViaCodec emptyManifest)
        let closureFile = tmp </> [relfile|closure|]
        writeFile (fromAbsFile closureFile) "/nix/store/h-unknown-1\n"
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = closureFile,
              obligationsSettingsLinkedFile = closureFile,
              obligationsSettingsSharedFile = closureFile,
              obligationsSettingsStaticFile = closureFile,
              obligationsSettingsSourcesDir = tmp,
              obligationsSettingsOutFile = tmp </> [relfile|out.json|]
            }
          `shouldThrow` (== LicensureFailure "/nix/store/h-unknown-1 is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots, or, if it is a file of our own, to ourPaths.\n")

    describe "runFulfil" $ do
      it "writes what a licenses page lists" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir (sourcesDir </> [reldir|h-s-src|])
        writeFile (fromAbsFile (sourcesDir </> [relfile|h-s-src/LICENSE|])) "s license"
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec (Obligations [OwedPart "s" "1" SectionShipped [LicenseMIT] Nothing (Just (StorePath "/nix/store/h-s-src")) [] (Owed True False) [] []])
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
          `shouldReturn` Right (Licenses [] [] [Part "s" "1" [LicenseMIT] (Just "s license") [] []] [])

      it "fails on an obligation nothing fulfils" $ \tmp -> do
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec (Obligations [OwedPart "s" "1" SectionShipped [LicenseGPL3Only] Nothing Nothing [] (Owed False True) [] []])
        let fulfilmentsFile = tmp </> [relfile|fulfilments.json|]
        LB.writeFile (fromAbsFile fulfilmentsFile) (encodeJSONViaCodec emptyFulfilments)
        runFulfil
          FulfilSettings
            { fulfilSettingsObligationsFile = obligationsFile,
              fulfilSettingsFulfilmentsFile = fulfilmentsFile,
              fulfilSettingsSourcesDir = tmp,
              fulfilSettingsOutFile = tmp </> [relfile|licenses.json|]
            }
          `shouldThrow` (== LicensureFailure "s: it is a shipped part whose source must come along, and licensure only knows what nixpkgs builds it from, so say in its fulfilment's sources that that is all of it, or what is, saying why.\n")
