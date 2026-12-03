{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.RunSpec (spec) where

import Autodocodec
import qualified Data.ByteString.Lazy as LB
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Licensure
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
      it "reads the one cabal file at the root of every unpacked source" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        let haskellRoot = sourcesDir </> [reldir|h-a-1.tar.gz/a-1|]
        ensureDir haskellRoot
        writeFile (fromAbsFile (haskellRoot </> [relfile|a.cabal|])) "cabal file"
        writeFile (fromAbsFile (haskellRoot </> [relfile|LICENSE|])) "a license"
        let twoCabalFiles = sourcesDir </> [reldir|h-b-src|]
        ensureDir twoCabalFiles
        writeFile (fromAbsFile (twoCabalFiles </> [relfile|b.cabal|])) "one"
        writeFile (fromAbsFile (twoCabalFiles </> [relfile|c.cabal|])) "two"
        let package name src =
              Package
                { packageName = name,
                  packageVersion = "1",
                  packageLicenses = [],
                  packageSource = Just (StorePath src),
                  packageSources = [],
                  packageOutputs = [],
                  packageLinkedIn = True,
                  packageOurs = False
                }
        let manifest =
              emptyManifest
                { manifestPackages =
                    [ package "a" "/nix/store/h-a-1.tar.gz",
                      package "b" "/nix/store/h-b-src",
                      package "unpacked-nowhere" "/nix/store/h-gone"
                    ]
                }
        inputs <- gatherOweInputs manifest sourcesDir [StorePath "/nix/store/h-x"] (Set.singleton (StorePath "/nix/store/h-x"))
        inputs
          `shouldBe` OweInputs
            { oweInputsClosure = [StorePath "/nix/store/h-x"],
              oweInputsLinked = Set.singleton (StorePath "/nix/store/h-x"),
              oweInputsCabalFiles = Map.fromList [(StorePath "/nix/store/h-a-1.tar.gz", "cabal file")]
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
                      [ ("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("v", VendoredFulfilment [[relfile|v/LICENSE|], [relfile|v/missing|]] [[relfile|v/v.c|]] [LicenseMIT, LicenseApache2, LicenseOther "NOT-SPDX"])]}),
                        ("bulma", emptyFulfilment {fulfilmentText = Just (storePath givenFile)}),
                        ("elsewhere", emptyFulfilment {fulfilmentText = Just (StorePath "/nowhere")}),
                        ("owes-nothing", emptyFulfilment {fulfilmentText = Just (storePath givenOtherFile)})
                      ],
                  fulfilmentsKnown =
                    Map.fromList
                      [ ("a", emptyFulfilment {fulfilmentVendored = Map.fromList [("shadowed", VendoredFulfilment [] [[relfile|w.c|]] [LicenseISC])]}),
                        ("a-again", emptyFulfilment {fulfilmentVendored = Map.fromList [("w", VendoredFulfilment [] [[relfile|w.c|]] [])]}),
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
      it "writes what is owed for what is distributed" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir sourcesDir
        let manifestFile = tmp </> [relfile|manifest.json|]
        LB.writeFile (fromAbsFile manifestFile) $
          encodeJSONViaCodec
            emptyManifest
              { manifestPackages =
                  [ Package
                      { packageName = "s",
                        packageVersion = "1",
                        packageLicenses = [PackageLicense LicenseMIT True],
                        packageSource = Nothing,
                        packageSources = [],
                        packageOutputs = [StorePath "/nix/store/h-s-1"],
                        packageLinkedIn = False,
                        packageOurs = False
                      },
                    Package
                      { packageName = "l",
                        packageVersion = "1",
                        packageLicenses = [PackageLicense LicenseMIT True],
                        packageSource = Nothing,
                        packageSources = [],
                        packageOutputs = [StorePath "/nix/store/h-l-1"],
                        packageLinkedIn = False,
                        packageOurs = False
                      }
                  ]
              }
        let closureFile = tmp </> [relfile|closure|]
        writeFile (fromAbsFile closureFile) "/nix/store/h-s-1\n/nix/store/h-l-1\n"
        let linkedFile = tmp </> [relfile|linked|]
        writeFile (fromAbsFile linkedFile) "/nix/store/h-l-1\n"
        let outFile = tmp </> [relfile|obligations.json|]
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = closureFile,
              obligationsSettingsLinkedFile = linkedFile,
              obligationsSettingsSourcesDir = sourcesDir,
              obligationsSettingsOutFile = outFile
            }
        written <- LB.readFile (fromAbsFile outFile)
        eitherDecodeJSONViaCodec written
          `shouldBe` Right
            ( Obligations
                [ OwedPart "l" "1" SectionDynamic [LicenseMIT] Nothing [] (Owed True False) [] [],
                  OwedPart "s" "1" SectionShipped [LicenseMIT] Nothing [] (Owed True False) [] []
                ]
            )

      it "fails on a manifest it cannot read" $ \tmp -> do
        let manifestFile = tmp </> [relfile|manifest.json|]
        writeFile (fromAbsFile manifestFile) "{}"
        runObligations
          ObligationsSettings
            { obligationsSettingsManifestFile = manifestFile,
              obligationsSettingsClosureFile = manifestFile,
              obligationsSettingsLinkedFile = manifestFile,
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
              obligationsSettingsSourcesDir = tmp,
              obligationsSettingsOutFile = tmp </> [relfile|out.json|]
            }
          `shouldThrow` (== LicensureFailure "/nix/store/h-unknown-1 is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots.\n")

    describe "runFulfil" $ do
      it "writes what a licenses page lists" $ \tmp -> do
        let sourcesDir = tmp </> [reldir|sources|]
        ensureDir (sourcesDir </> [reldir|h-s-src|])
        writeFile (fromAbsFile (sourcesDir </> [relfile|h-s-src/LICENSE|])) "s license"
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec (Obligations [OwedPart "s" "1" SectionShipped [LicenseMIT] (Just (StorePath "/nix/store/h-s-src")) [] (Owed True False) [] []])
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
          `shouldReturn` Right (Licenses Map.empty Map.empty (Map.fromList [("s", Part "1" [LicenseMIT] (Just "s license") [] [])]) Map.empty)

      it "fails on an obligation nothing fulfils" $ \tmp -> do
        let obligationsFile = tmp </> [relfile|obligations.json|]
        LB.writeFile (fromAbsFile obligationsFile) $
          encodeJSONViaCodec (Obligations [OwedPart "s" "1" SectionShipped [LicenseGPL3Only] Nothing [] (Owed True True) [] []])
        let fulfilmentsFile = tmp </> [relfile|fulfilments.json|]
        LB.writeFile (fromAbsFile fulfilmentsFile) (encodeJSONViaCodec emptyFulfilments)
        runFulfil
          FulfilSettings
            { fulfilSettingsObligationsFile = obligationsFile,
              fulfilSettingsFulfilmentsFile = fulfilmentsFile,
              fulfilSettingsSourcesDir = tmp,
              fulfilSettingsOutFile = tmp </> [relfile|licenses.json|]
            }
          `shouldThrow` (== LicensureFailure "s: it is a shipped part whose source must come along, but nixpkgs names none, so give its sources in its fulfilment.\n")
