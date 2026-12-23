{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.ManifestSpec (spec) where

import Autodocodec
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Licensure
import Licensure.Fulfilments (VendoredNotice (..), vendoredNoticeCodec)
import Licensure.Gen ()
import Licensure.License (Form (..))
import Licensure.Manifest
import Licensure.Policy
import Licensure.TestUtils
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Manifest
  genValidSpec @Act
  genValidSpec @HandsOn
  genValidSpec @StoreSource
  genValidSpec @Within
  genValidSpec @Package
  genValidSpec @Compiler
  genValidSpec @BuiltFrom
  genValidSpec @DefinedBy
  genValidSpec @Linkage
  genValidSpec @Ownership
  genValidSpec @Distribution
  genValidSpec @Directness
  genValidSpec @Output
  genValidSpec @PartOverride
  genValidSpec @UseOverride
  genValidSpec @FormOverride
  genValidSpec @Use
  genValidSpec @CSources
  genValidSpec @PackageKind
  genValidSpec @CargoMetadata
  genValidSpec @HaskellUnits
  genValidSpec @Ghc
  genValidSpec @ChoiceOverride
  genValidSpec @VendoredCode
  genValidSpec @VendoredSources
  genValidSpec @VendoredDeclaration
  genValidSpec @ObligationsOverride
  genValidSpec @Waived
  genValidSpec @ExtraPart

  describe "codecs" $ do
    -- [check:tag GoldenEnumCodecs]
    -- Mutation is off for the code that refers to this, because this spells
    -- every value of every type it is about, and reads each back.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "spells every use, kind of package, form, terms of a license and flag as it says, and reads each back" $
      let lineVia :: (Show a) => JSONCodec a -> a -> String
          lineVia codecOfValue value =
            let encoded = JSON.encode (toJSONVia codecOfValue value)
             in unwords
                  [ concat [show value, ":"],
                    show encoded,
                    "reads back as",
                    show ((JSON.eitherDecode encoded >>= JSON.parseEither (parseJSONVia codecOfValue)) `asTypeOf` Right value)
                  ]
          line :: (Show a, HasCodec a) => a -> String
          line = lineVia codec
       in pureGoldenStringFile "test_resources/enum-codecs.txt" $
            unlines
              ( map line [UseStatic, UseDynamic, UseShipped, UseNone]
                  ++ map line [PackageKindNix, PackageKindHaskell, PackageKindCrate, PackageKindBuildCrate, PackageKindBoot]
                  ++ map line [PartKindHaskell, PartKindRust, PartKindOther]
                  ++ map line [FormObject, FormSource, FormBoth]
                  ++ map line [AsksNotice, AsksNothing]
                  ++ map (lineVia linkageCodec) [LinkageLinkedIn, LinkageNone]
                  ++ map (lineVia directnessCodec) [DirectnessDirect, DirectnessIndirect]
                  ++ map (lineVia vendoredNoticeCodec) [VendoredNoticeInPartLicenseFiles, VendoredNoticeSeparate]
                  ++ map (lineVia ownSourceCodec) [OwnSourceReceived, OwnSourceWithheld]
                  ++ map (lineVia commercialCodec) [CommercialUse, CommercialNone]
                  ++ map (lineVia owesCodec) [OwesWhatLicensesAsk, OwesNothing]
                  ++ map line [HandsOnClosure, HandsOnGiven]
                  ++ map (lineVia builtFromCodec) [BuiltFromSource, BuiltFromBinary, BuiltFromUnstated]
                  ++ map (lineVia definedByCodec) [DefinedByNixpkgs, DefinedByElsewhere]
                  ++ map (lineVia runtimeNoticesCodec) [RuntimeNoticesNoneAndNotInteractive, RuntimeNoticesIncludingThoseLicensesAsk, RuntimeNoticesOmittingThoseLicensesAsk]
                  ++ concat [map (lineVia (claimStatedCodec claim)) [StatedMet, StatedUnmet] | claim <- everyClaim]
              )

    it "reads a license nixpkgs gives as an SPDX expression in a string as that expression" $ do
      contents <- LB.readFile "test_resources/package/nixpkgs-spdx-expression.json"
      fmap packageLicenses (eitherDecodeJSONViaCodec contents)
        `shouldBe` Right
          [ ExpressionAnd (ExpressionLeaf LicenseNameGPL2OrLater) (ExpressionLeaf LicenseNameBSD3Clause :| []),
            ExpressionLeaf LicenseNameMIT
          ]

  describe "packagePartKind" $
    it "takes Haskell packages and boot libraries to be Haskell, crates to be Rust, and the rest to be of another kind" $
      map packagePartKind [PackageKindNix, PackageKindHaskell, PackageKindCrate, PackageKindBuildCrate, PackageKindBoot]
        `shouldBe` [PartKindOther, PartKindHaskell, PartKindRust, PartKindRust, PartKindHaskell]

  describe "ObligationsOverride" $ do
    -- Such as one that says an obligation is owed, as true, because it is read
    -- only where it waives one, as false.
    let invalidDir = [reldir|test_resources/obligations-override/invalid|]
    let errorDir = [reldir|test_resources/obligations-override/invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
            Right parsed -> expectationFailure (unwords ["Expected a failure, but read:", show (parsed :: ObligationsOverride)])

  describe "actsProblems" $ do
    let act :: NonEmpty AudienceName -> Act
        act to =
          Act
            { actRoots = [],
              actDelivery = DeliveryCopies,
              actTo = to,
              actFound = [],
              actExtraRoots = [],
              actParts = Map.empty,
              actClosure = StorePath "/nix/store/h-closure",
              actGenerated = [],
              actHandsOn = HandsOnClosure
            }
    it "finds nothing wrong with acts that give to audiences there are, and to each of them" $
      actsProblems
        (Map.fromList [("customers", recipients), ("donors", recipients)])
        (Map.fromList [("sold", act ("customers" :| [])), ("given", act ("customers" :| ["donors"]))])
        `shouldBe` []

    -- Each line of the golden file is one problem.
    -- No problem may hold a newline, so that two problems cannot read as one,
    -- nor one as two.
    it "refuses there being no act, as nothing is distributed then" $ do
      let problems = actsProblems (Map.singleton "customers" recipients) Map.empty
      filter (elem '\n') problems `shouldBe` []
      pure (pureGoldenStringFile "test_resources/acts-problems/no-act.txt" (unlines problems))

    it "refuses an act giving to an audience there is not, and an audience no act gives to, as a misspelling makes both" $ do
      let problems =
            actsProblems
              (Map.fromList [("customers", recipients), ("donors", recipients)])
              (Map.singleton "sold" (act ("customers" :| ["costumers"])))
      filter (elem '\n') problems `shouldBe` []
      pure (pureGoldenStringFile "test_resources/acts-problems/misspelt-audience.txt" (unlines problems))

  describe "Manifest" $ do
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: Manifest)

    it "is invalid with an act that gives to an audience there is not" $
      isValid emptyManifest {manifestAudiences = Map.singleton "customers" recipients}
        `shouldBe` False

    it "is invalid with what is invalid in it, such as a license named otherwise than it is parsed" $
      isValid emptyManifest {manifestExtraParts = [ExtraPart "e" "1" [LicenseNameOther "MIT"] SectionStatic]}
        `shouldBe` False

    let manifest =
          emptyManifest
            { manifestAudiences =
                Map.fromList
                  [ ("customers", recipients {audienceOwnSource = OwnSourceReceived}),
                    ( "anyone",
                      recipients
                        { audienceCommercial = CommercialNone,
                          audienceAdvertising = AdvertisingDone,
                          audienceUserProduct = UserProductIncluded
                        }
                    )
                  ],
              manifestActs =
                Map.fromList
                  [ ( "cache",
                      Act
                        { actRoots = ["/nix/store/h-app.drv"],
                          actDelivery = DeliveryCopies,
                          actTo = "customers" :| ["anyone"],
                          actFound = ["/nix/store/h-app.drv", "/nix/store/h-glibc.drv", "/nix/store/h-hashable.drv"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath "/nix/store/h-cache-closure/store-paths",
                          actGenerated = [],
                          actHandsOn = HandsOnClosure
                        }
                    ),
                    ( "hosted",
                      Act
                        { actRoots = ["/nix/store/h-app-server.drv"],
                          actDelivery = DeliveryService,
                          actTo = "anyone" :| [],
                          actFound = ["/nix/store/h-app-server.drv"],
                          actExtraRoots = [],
                          actParts = Map.empty,
                          actClosure = StorePath "/nix/store/h-hosted-closure/store-paths",
                          actGenerated = [StorePath "/nix/store/h-hosted-generated/store-paths"],
                          actHandsOn = HandsOnClosure
                        }
                    ),
                    ( "release",
                      Act
                        { actRoots = ["/nix/store/h-app.drv"],
                          actDelivery = DeliveryCopies,
                          actTo = "customers" :| [],
                          actFound = ["/nix/store/h-app.drv", "/nix/store/h-glibc.drv"],
                          actExtraRoots = ["/nix/store/h-coreutils.drv"],
                          actParts = Map.fromList [("which", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Only the build of postgresql runs it.")})],
                          actClosure = StorePath "/nix/store/h-release-closure/store-paths",
                          actGenerated = [],
                          actHandsOn = HandsOnGiven
                        }
                    )
                  ],
              manifestPackages =
                [ Package
                    { packageKey = "/nix/store/h-glibc.drv",
                      packageName = "glibc",
                      packageLinksAgainst = ["/nix/store/h-libidn2.drv"],
                      packagePropagates = ["/nix/store/h-libidn2.drv"],
                      packageCompiledInWith = ["/nix/store/h-libunistring.drv"],
                      packageBuiltWith = ["/nix/store/h-gcc.drv"],
                      packageVersion = "2.42",
                      packageLicenses = [ExpressionLeaf LicenseNameLGPL21OrLater],
                      packageSource = Just (StorePath "/nix/store/h-glibc-2.42.tar.xz"),
                      packageSourceSubdir = Nothing,
                      packageSources = [StoreSource (StorePath "/nix/store/h-glibc-2.42.tar.xz") (Just (SourceOriginFetched (Fetched (SourceUrl "https://ftpmirror.gnu.org/glibc/glibc-2.42.tar.xz" :| []) (Just (SourceHash "sha256-0VbVTzMw6sKdEvLlxbIvLR4yy2B1N+1MPXkFz49SOgQ=")) Nothing Nothing))) Nothing, StoreSource (StorePath "/nix/store/h-patch") (Just (SourceOriginNixpkgs (NixpkgsFile (Revision "4d32be5ef474bfdd57d7074c70e61e1f029b62af") "pkgs/development/libraries/glibc/nix-locale-archive.patch"))) Nothing],
                      packageChanges = [StorePath "/nix/store/h-glibc-changes"],
                      packageOutputs = [Output "out" (StorePath "/nix/store/h-glibc-2.42"), Output "bin" (StorePath "/nix/store/h-glibc-2.42-bin")],
                      packageLinkedIn = LinkageNone,
                      packageCompiledInto = [],
                      packageOurs = OwnershipOthers,
                      packageDistributed = DistributionNotGiven,
                      packageKind = PackageKindNix,
                      packageCompiler = Nothing,
                      packageCompilers = [CompilerLicensed "gcc" (ExpressionLeaf LicenseNameGPL3OrLater :| [])],
                      packageTools = [CompilerUnlicensed "hook"],
                      packageBuiltFrom = BuiltFromSource,
                      packageDefinedBy = DefinedByNixpkgs,
                      packageDirect = DirectnessDirect
                    },
                  Package
                    { packageKey = "/nix/store/h-hashable.drv",
                      packageName = "hashable",
                      packageLinksAgainst = [],
                      packagePropagates = [],
                      packageCompiledInWith = [],
                      packageBuiltWith = [],
                      packageVersion = "1.5",
                      packageLicenses = [ExpressionLeaf LicenseNameBSD3Clause, ExpressionLeaf (LicenseNameOther "unfree")],
                      packageSource = Nothing,
                      packageSourceSubdir = Nothing,
                      packageSources = [],
                      packageChanges = [],
                      packageOutputs = [Output "out" (StorePath "/nix/store/h-hashable-1.5")],
                      packageLinkedIn = LinkageLinkedIn,
                      packageCompiledInto = ["/nix/store/h-other-haskell-program.drv"],
                      packageOurs = OwnershipOthers,
                      packageDistributed = DistributionNotGiven,
                      packageKind = PackageKindHaskell,
                      packageCompiler = Just "/nix/store/h-ghc.drv",
                      packageCompilers = [],
                      packageTools = [],
                      packageBuiltFrom = BuiltFromBinary,
                      packageDefinedBy = DefinedByElsewhere,
                      packageDirect = DirectnessDirect
                    },
                  Package
                    { packageKey = "crate:/nix/store/h-a-rust-program.drv:memchr",
                      packageName = "memchr",
                      packageLinksAgainst = [],
                      packagePropagates = [],
                      packageCompiledInWith = [],
                      packageBuiltWith = [],
                      packageVersion = "2.8.1",
                      packageLicenses = [ExpressionOr (ExpressionLeaf LicenseNameUnlicense) (ExpressionLeaf LicenseNameMIT :| [])],
                      packageSource = Just (StorePath "/nix/store/h-memchr-2.8.1"),
                      packageSourceSubdir = Nothing,
                      packageSources = [StoreSource (StorePath "/nix/store/h-memchr-2.8.1") Nothing Nothing],
                      packageChanges = [],
                      packageOutputs = [],
                      packageLinkedIn = LinkageNone,
                      packageCompiledInto = [],
                      packageOurs = OwnershipOthers,
                      packageDistributed = DistributionNotGiven,
                      packageKind = PackageKindCrate,
                      packageCompiler = Nothing,
                      packageCompilers = [],
                      packageTools = [],
                      packageBuiltFrom = BuiltFromUnstated,
                      packageDefinedBy = DefinedByNixpkgs,
                      packageDirect = DirectnessIndirect
                    },
                  Package
                    { packageKey = "/nix/store/h-app.drv",
                      packageName = "app",
                      packageLinksAgainst = ["/nix/store/h-glibc.drv", "/nix/store/h-hashable.drv"],
                      packagePropagates = [],
                      packageCompiledInWith = [],
                      packageBuiltWith = [],
                      packageVersion = "1.0",
                      packageLicenses = [],
                      packageSource = Just (StorePath "/nix/store/h-app-src"),
                      packageSourceSubdir = Nothing,
                      packageSources = [StoreSource (StorePath "/nix/store/h-app-src") Nothing (Just (Within (StorePath "/nix/store/h-app-src.drv") "out"))],
                      packageChanges = [],
                      packageOutputs = [Output "out" (StorePath "/nix/store/h-app-1.0")],
                      packageLinkedIn = LinkageNone,
                      packageCompiledInto = [],
                      packageOurs = OwnershipOurs,
                      packageDistributed = DistributionGiven,
                      packageKind = PackageKindHaskell,
                      packageCompiler = Just "/nix/store/h-ghc.drv",
                      packageCompilers = [],
                      packageTools = [],
                      packageBuiltFrom = BuiltFromSource,
                      packageDefinedBy = DefinedByNixpkgs,
                      packageDirect = DirectnessIndirect
                    }
                ],
              manifestToolsOnly = ["/nix/store/h-cmake.drv"],
              manifestParts =
                Map.fromList
                  [ ( "xz",
                      emptyPartOverride
                        { partOverrideLicenses = Just [LicenseName0BSD],
                          partOverrideReason = Just "liblzma is 0BSD."
                        }
                    ),
                    ("hashable", emptyPartOverride {partOverrideCSources = Just (CSources ["cbits/"] [VendoredSources "xxHash" [LicenseNameBSD2Clause] ["xxHash-0.8.3/"]] ["cbits/win32/"])}),
                    ("memchr", emptyPartOverride {partOverrideChoice = Just (ChoiceOverride [LicenseNameMIT] "Its other users take it under MIT.")}),
                    ("glibc", emptyPartOverride {partOverrideVendored = Just (VendoredDeclaration [VendoredCode "The resolver of BIND" [LicenseNameISC] (Just ["resolv/"])] "Its LICENSES file carries every notice of others it holds but this one.")}),
                    ("lgpl", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride Nothing (Just Waived) Nothing "We ship it as object files.")}),
                    ("some-web-library", emptyPartOverride {partOverrideObligations = Just (ObligationsOverride (Just Waived) Nothing (Just Waived) "Its notice is in the documentation we ship, and the users of our service never interact with it.")}),
                    ("QuickCheck", emptyPartOverride {partOverrideUse = Just (UseOverride UseNone "Only the tests of aeson take it.")}),
                    ("some-python-tool", emptyPartOverride {partOverrideForm = Just (FormOverride FormObject "Only the bytecode compiled from its scripts is shipped.")}),
                    ( "a-rust-program",
                      emptyPartOverride
                        { partOverrideOpaque = Just "Its crates are extra parts.",
                          partOverrideCompiled = Just StatedMet,
                          partOverrideChanges = Just StatedUnmet
                        }
                    )
                  ],
              manifestKnownLicenseTerms = Map.singleton "LicenseRef-Genitor" (LicenseTerms AsksNotice "It grants copying provided the author's name and its copyright notice are kept."),
              manifestKnown =
                Map.fromList
                  [ ( "xz",
                      emptyPartOverride
                        { partOverrideVersions = Just ["5.8.4"],
                          partOverrideOnlyOutputs = Just ["out"],
                          partOverrideLicenses = Just [LicenseName0BSD]
                        }
                    )
                  ],
              manifestExtraParts = [ExtraPart "bulma" "1.0.4" [LicenseNameMIT] SectionEmbedded],
              manifestOpaque = ["/nix/store/h-a-rust-program.drv"],
              manifestCargoMetadata = [CargoMetadata "/nix/store/h-other-rust-program.drv" (StorePath "/nix/store/h-other-rust-program-cargo-metadata.json")],
              manifestOurPaths = [StorePath "/nix/store/h-app.desktop"],
              manifestHaskellUnits = [HaskellUnits "/nix/store/h-app.drv" (StorePath "/nix/store/h-app-haskell-units")],
              manifestGhcs =
                [ Ghc
                    "/nix/store/h-ghc.drv"
                    (StorePath "/nix/store/h-ghc-boot")
                    ["/nix/store/h-libffi.drv"]
                    [StoreSource (StorePath "/nix/store/h-ghc-9.10.3-source") (Just (SourceOriginGit (GitCheckout (SourceUrl "https://gitlab.haskell.org/ghc/ghc.git") (Revision "ghc-9.10.3-release") (Just (SourceHash "sha256-AAAA")) Nothing))) Nothing]
                    DefinedByNixpkgs
                ],
              manifestCopyrightHeld = Map.fromList [("app", "Its author wrote all of it.")],
              manifestSystemLibraries = Map.fromList [("libGL.so.1", "The graphics driver of the system it runs on provides it.")]
            }
    -- [check:ref ManifestFormat]
    -- [check:tag GoldenManifestJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field, and every value reads back as
    -- written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "writes a manifest as nix/obligations.nix does" $
      pureGoldenLazyByteStringFile "test_resources/manifest/full.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          (toJSONViaCodec manifest)

    it "reads back what it writes" $
      eitherDecodeJSONViaCodec (encodeJSONViaCodec manifest) `shouldBe` Right manifest

    let invalidDir = [reldir|test_resources/manifest-invalid|]
    let errorDir = [reldir|test_resources/manifest-invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
            Right parsed -> expectationFailure (unwords ["Expected a failure, but read:", show (parsed :: Manifest)])
