{-# LANGUAGE OverloadedStrings #-}

module Licensure.GhcSpec (spec) where

import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Licensure
import Licensure.Ghc
import Licensure.Manifest
import Test.Syd

spec :: Spec
spec = do
  describe "parseUnit" $ do
    it "reads a boot library of GHC's package database" $ do
      contents <- SB.readFile "test_resources/ghc/terminfo.conf"
      parseUnit contents
        `shouldBe` Right
          Unit
            { unitId = "terminfo-0.4.1.7-1f37",
              unitName = "terminfo",
              unitVersion = "0.4.1.7",
              unitLicense = "BSD-3-Clause",
              unitDepends = ["base-4.20.2.0-f887"],
              unitExtraLibraries = ["tinfo"],
              unitCode = UnitCodeHaskell
            }

    it "says why it cannot read what is not a unit" $
      goldenStringFile "test_resources/ghc/unparseable-error.txt" $ do
        contents <- SB.readFile "test_resources/ghc/unparseable.conf"
        case parseUnit contents of
          Left (UnitErrorUnparseable (err :| [])) -> pure err
          Left (UnitErrorUnparseable errors) -> expectationFailure (unwords ["Expected one reason, but got:", show errors])
          Right unit -> expectationFailure (unwords ["Expected no unit, but got:", show unit])

    it "reads a license of the names Cabal had before SPDX" $ do
      contents <- SB.readFile "test_resources/ghc/gpl.conf"
      parseUnit contents
        `shouldBe` Right
          Unit
            { unitId = "a-1",
              unitName = "a",
              unitVersion = "1",
              unitLicense = "GPL",
              unitDepends = [],
              unitExtraLibraries = [],
              unitCode = UnitCodeNone
            }

    it "reads a virtual unit, without code" $ do
      contents <- SB.readFile "test_resources/ghc/system-cxx-std-lib.conf"
      parseUnit contents
        `shouldBe` Right
          Unit
            { unitId = "system-cxx-std-lib-1.0",
              unitName = "system-cxx-std-lib",
              unitVersion = "1.0",
              unitLicense = "BSD-3-Clause",
              unitDepends = [],
              unitExtraLibraries = ["stdc++"],
              unitCode = UnitCodeNone
            }

  describe "bootKey" $
    it "names a boot library by its GHC and its unit" $
      bootKey "/drv/ghc" "rts-1" `shouldBe` "boot:/drv/ghc:rts-1"

  describe "withBootLibraries" $ do
    it "adds the boot libraries that hold code, each linking against what it depends on and the C libraries GHC hands on, through units without code, each once, links each Haskell package against those it depends on directly, and what links against GHC against its ghc library instead, each boot library with the record of how GHC's build changes its source" $ do
      let unit :: Text -> [Text] -> [Text] -> UnitCode -> Unit
          unit uid depends extra code =
            Unit
              { unitId = UnitId uid,
                unitName = PartName uid,
                unitVersion = "1",
                unitLicense = "BSD-3-Clause",
                unitDepends = map UnitId depends,
                unitExtraLibraries = extra,
                unitCode = code
              }
      let package :: Text -> Package
          package key =
            Package
              { packageKey = PackageKey key,
                packageName = PartName key,
                packageVersion = "1",
                packageLicenses = [],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [],
                packageLinksAgainst = ["/drv/aeson"],
                packagePropagates = ["/drv/aeson"],
                packageCompiledInWith = [],
                packageBuiltWith = ["/drv/ghc"],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindHaskell,
                packageCompiler = Nothing,
                packageDirect = DirectnessIndirect
              }
      let bootPackage :: Text -> [PackageKey] -> Package
          bootPackage uid links =
            Package
              { packageKey = bootKey "/drv/ghc" (UnitId uid),
                packageName = PartName uid,
                packageVersion = "1",
                packageLicenses = [ExpressionLeaf LicenseNameBSD3Clause],
                packageSource = Just (StorePath (mconcat ["/nix/store/h-boot/sources/", uid])),
                packageSourceSubdir = Nothing,
                packageSources = [StoreSource (StorePath "/nix/store/h-ghc-src") Nothing Nothing],
                packageChanges = [],
                packageOutputs = [],
                packageLinksAgainst = links,
                packagePropagates = links,
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindBoot,
                packageCompiler = Nothing,
                packageDirect = DirectnessIndirect
              }
      let boot =
            Boot
              { bootGhc = "/drv/ghc",
                bootSources = [StoreSource (StorePath "/nix/store/h-ghc-src") Nothing Nothing],
                bootChanges = Map.singleton "base" (StorePath "/nix/store/h-boot/changes/base"),
                bootUnits =
                  [ unit "ghc" ["base"] [] UnitCodeHaskell,
                    unit "rts" [] ["c", "ffi"] UnitCodeHaskell,
                    unit "base" ["rts"] [] UnitCodeHaskell,
                    unit "system-cxx-std-lib" ["base"] ["stdc++", "gmp"] UnitCodeNone,
                    unit "text" ["base", "system-cxx-std-lib"] [] UnitCodeHaskell,
                    unit "terminfo" ["base"] ["tinfo"] UnitCodeHaskell
                  ],
                bootSourceOf = Map.fromList [(PartName uid, StorePath (mconcat ["/nix/store/h-boot/sources/", uid])) | uid <- ["rts", "base", "text", "terminfo", "ghc"]],
                bootLibraryPackages = Map.fromList [("ffi", "/drv/libffi"), ("gmp", "/drv/gmp"), ("tinfo", "/drv/ncurses")]
              }
      let virtualGhc =
            Boot
              { bootGhc = "/drv/other-ghc",
                bootSources = [],
                bootChanges = Map.empty,
                bootUnits = [unit "ghc" [] [] UnitCodeNone],
                bootSourceOf = Map.empty,
                bootLibraryPackages = Map.empty
              }
      withBootLibraries
        [boot, virtualGhc]
        (Map.fromList [("/drv/app", Set.fromList ["text", "base", "system-cxx-std-lib", "aeson-2.2"])])
        [ package "/drv/app",
          package "/drv/other",
          (package "/drv/uses-ghc")
            { packageLinksAgainst = ["/drv/ghc", "/drv/aeson", "/drv/other-ghc"],
              packagePropagates = ["/drv/ghc"]
            }
        ]
        `shouldBe` [ (package "/drv/app")
                       { packageLinksAgainst = ["/drv/aeson", bootKey "/drv/ghc" "base", "/drv/gmp", bootKey "/drv/ghc" "text"],
                         packagePropagates = ["/drv/aeson", bootKey "/drv/ghc" "base", "/drv/gmp", bootKey "/drv/ghc" "text"]
                       },
                     package "/drv/other",
                     (package "/drv/uses-ghc")
                       { packageLinksAgainst = [bootKey "/drv/ghc" "ghc", "/drv/aeson", "/drv/other-ghc"],
                         packagePropagates = [bootKey "/drv/ghc" "ghc"]
                       },
                     bootPackage "ghc" [bootKey "/drv/ghc" "base"],
                     bootPackage "rts" ["/drv/libffi"],
                     (bootPackage "base" [bootKey "/drv/ghc" "rts"]) {packageChanges = [StorePath "/nix/store/h-boot/changes/base"]},
                     bootPackage "text" [bootKey "/drv/ghc" "base", "/drv/gmp"],
                     bootPackage "terminfo" [bootKey "/drv/ghc" "base", "/drv/ncurses"]
                   ]

    it "links each Haskell package against the boot libraries of the GHC that builds it, where GHCs share the ids of their units" $ do
      let unit :: Text -> [Text] -> Unit
          unit uid depends =
            Unit
              { unitId = UnitId uid,
                unitName = PartName uid,
                unitVersion = "1",
                unitLicense = "BSD-3-Clause",
                unitDepends = map UnitId depends,
                unitExtraLibraries = [],
                unitCode = UnitCodeHaskell
              }
      let bootOf :: PackageKey -> Boot
          bootOf ghc =
            Boot
              { bootGhc = ghc,
                bootSources = [],
                bootChanges = Map.empty,
                bootUnits = [unit "rts" [], unit "base" ["rts"]],
                bootSourceOf = Map.empty,
                bootLibraryPackages = Map.empty
              }
      let package :: Text -> PackageKey -> Package
          package key ghc =
            Package
              { packageKey = PackageKey key,
                packageName = PartName key,
                packageVersion = "1",
                packageLicenses = [],
                packageSource = Nothing,
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [],
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = PackageKindHaskell,
                packageCompiler = Just ghc,
                packageDirect = DirectnessIndirect
              }
      let linked = withBootLibraries [bootOf "/drv/ghc-a", bootOf "/drv/ghc-b"] (Map.fromList [("/drv/a", Set.singleton "base"), ("/drv/b", Set.singleton "base")]) [package "/drv/a" "/drv/ghc-a", package "/drv/b" "/drv/ghc-b"]
      [(packageKey p, packageLinksAgainst p) | p <- linked]
        `shouldBe` [ ("/drv/a", [bootKey "/drv/ghc-a" "base"]),
                     ("/drv/b", [bootKey "/drv/ghc-b" "base"]),
                     (bootKey "/drv/ghc-a" "rts", []),
                     (bootKey "/drv/ghc-a" "base", [bootKey "/drv/ghc-a" "rts"]),
                     (bootKey "/drv/ghc-b" "rts", []),
                     (bootKey "/drv/ghc-b" "base", [bootKey "/drv/ghc-b" "rts"])
                   ]

  describe "linkerName" $ do
    it "takes the name of a static archive" $
      linkerName "libffi.a" `shouldBe` Just "ffi"
    it "takes the name of a shared library" $
      linkerName "libtinfo.so" `shouldBe` Just "tinfo"
    it "takes the name of a versioned shared library" $
      linkerName "libgmp.so.10.5.0" `shouldBe` Just "gmp"
    it "takes no name of a file that is neither" $
      linkerName "libffi.la" `shouldBe` Nothing
    it "takes no name of a file not named for a library" $
      linkerName "ffi.a" `shouldBe` Nothing
    it "takes no name of a library without one" $
      linkerName "lib.so" `shouldBe` Nothing
