{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.CargoSpec (spec) where

import Autodocodec
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure
import Licensure.Cargo
import Licensure.Gen ()
import Licensure.Manifest
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @MetadataDep
  genValidSpec @MetadataNode
  genValidSpec @MetadataPackage
  genValidSpec @Metadata

  let crate :: Text -> Text -> Maybe Text -> [[Text]] -> Maybe StorePath -> MetadataPackage
      crate crateId name license kinds source =
        MetadataPackage
          { metadataPackageId = crateId,
            metadataPackageName = PartName name,
            metadataPackageVersion = "1",
            metadataPackageLicense = license,
            metadataPackageTargetKinds = kinds,
            metadataPackageOrigin = Nothing,
            metadataPackageSource = source,
            metadataPackageChanges = Nothing
          }
  let registry = Just "registry+https://github.com/rust-lang/crates.io-index"
  let vendored :: Text -> MetadataPackage
      vendored crateId = (crate crateId crateId (Just "MIT") [["lib"]] (Just (StorePath (Text.concat ["/nix/store/h-", crateId])))) {metadataPackageOrigin = registry}
  let node :: Text -> [(Text, [Maybe Text])] -> MetadataNode
      node crateId deps = MetadataNode crateId [MetadataDep dep kinds | (dep, kinds) <- deps]

  describe "MetadataDep" $
    it "reads back any value it writes" $
      forAllValid $ \dep ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec dep) `shouldBe` Right (dep :: MetadataDep)

  describe "MetadataNode" $
    it "reads back any value it writes" $
      forAllValid $ \metadataNode ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec metadataNode) `shouldBe` Right (metadataNode :: MetadataNode)

  describe "MetadataPackage" $
    it "reads back any value it writes" $
      forAllValid $ \package ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec package) `shouldBe` Right (package :: MetadataPackage)

  describe "Metadata" $ do
    let written =
          Metadata
            { metadataPackages =
                [ (crate "path+file:///build/app#0.1.0" "app" Nothing [["bin"]] Nothing)
                    { metadataPackageVersion = "0.1.0"
                    },
                  (crate "registry+https://github.com/rust-lang/crates.io-index#memchr@2.8.1" "memchr" (Just "Unlicense OR MIT") [["lib"]] (Just (StorePath "/nix/store/h-memchr-2.8.1")))
                    { metadataPackageVersion = "2.8.1",
                      metadataPackageOrigin = registry,
                      metadataPackageChanges = Just (StorePath "/nix/store/h-app-cargo-metadata/crates/memchr-2.8.1")
                    }
                ],
              metadataWorkspaceMembers = ["path+file:///build/app#0.1.0"],
              metadataNodes =
                [ node "path+file:///build/app#0.1.0" [("registry+https://github.com/rust-lang/crates.io-index#memchr@2.8.1", [Nothing, Just "dev"])],
                  node "registry+https://github.com/rust-lang/crates.io-index#memchr@2.8.1" []
                ]
            }
    it "reads what cargo metadata writes, with the source licensure's build adds" $ do
      contents <- LB.readFile "test_resources/cargo/metadata.json"
      eitherDecodeJSONViaCodec contents `shouldBe` Right written

    it "reads back any value it writes" $
      forAllValid $ \metadata ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec metadata) `shouldBe` Right (metadata :: Metadata)

  describe "compiledCrates" $ do
    it "takes the vendored crates the workspace depends on normally, through normal dependencies, also of a crate it has no package of, but not through procedural macros, build scripts or tests" $
      compiledCrates
        Metadata
          { metadataPackages =
              [ crate "app" "app" Nothing [["bin"]] Nothing,
                crate "local" "local" Nothing [["lib"]] Nothing,
                vendored "normal",
                vendored "transitive",
                vendored "both",
                vendored "beyond",
                vendored "dev",
                vendored "build",
                vendored "behind-build",
                crate "macro" "macro" (Just "MIT") [["proc-macro"]] (Just (StorePath "/nix/store/h-macro")),
                vendored "behind-macro",
                vendored "unused"
              ],
            metadataWorkspaceMembers = ["app"],
            metadataNodes =
              [ node "app" [("local", [Nothing]), ("ghost", [Nothing]), ("normal", [Nothing]), ("both", [Just "build", Nothing]), ("dev", [Just "dev"]), ("build", [Just "build"]), ("macro", [Nothing])],
                node "local" [("transitive", [Nothing])],
                node "ghost" [("beyond", [Nothing])],
                node "normal" [("app", [Nothing]), ("transitive", [Nothing])],
                node "build" [("behind-build", [Nothing])],
                node "macro" [("behind-macro", [Nothing])]
              ]
          }
        `shouldBe` [vendored "normal", vendored "transitive", vendored "both", vendored "beyond"]

    it "takes a crate from a registry or a git repository whose vendored source was not found, so that it is not taken for part of the Rust package" $
      let unresolved = (crate "unresolved" "unresolved" (Just "MIT") [["lib"]] Nothing) {metadataPackageOrigin = registry}
          fromGit = (crate "from-git" "from-git" (Just "MIT") [["lib"]] Nothing) {metadataPackageOrigin = Just "git+https://example.com/from-git#abc"}
       in compiledCrates
            Metadata
              { metadataPackages =
                  [ crate "app" "app" Nothing [["bin"]] Nothing,
                    crate "local" "local" Nothing [["lib"]] Nothing,
                    unresolved,
                    fromGit
                  ],
                metadataWorkspaceMembers = ["app"],
                metadataNodes = [node "app" [("local", [Nothing]), ("unresolved", [Nothing]), ("from-git", [Nothing])]]
              }
            `shouldBe` [unresolved, fromGit]

  describe "buildScriptCrates" $
    it "takes the vendored crates that the build scripts of the workspace and of the crates compiled in depend on, through normal dependencies, but not procedural macros, tests, what only a build script of those depends on, even one with a build script of its own, crates of the Rust package's own source, nor what is compiled in anyway" $
      buildScriptCrates
        Metadata
          { metadataPackages =
              [ crate "app" "app" Nothing [["bin"], ["custom-build"]] Nothing,
                (vendored "sys") {metadataPackageTargetKinds = [["lib"], ["custom-build"]]},
                vendored "plain",
                vendored "lua-src",
                vendored "behind-src",
                vendored "app-src",
                vendored "both",
                vendored "plain-build",
                vendored "dev-of-build",
                crate "macro" "macro" (Just "MIT") [["proc-macro"]] (Just (StorePath "/nix/store/h-macro")),
                vendored "beyond-script",
                (vendored "scripted-src") {metadataPackageTargetKinds = [["lib"], ["custom-build"]]},
                vendored "beyond-scripted-src",
                crate "local-build" "local-build" Nothing [["lib"]] Nothing
              ],
            metadataWorkspaceMembers = ["app"],
            metadataNodes =
              [ node "app" [("sys", [Nothing]), ("plain", [Nothing]), ("both", [Nothing]), ("app-src", [Just "build"])],
                node "sys" [("lua-src", [Just "build"]), ("both", [Just "build"]), ("macro", [Just "build"]), ("scripted-src", [Just "build"]), ("local-build", [Just "build"])],
                node "scripted-src" [("beyond-scripted-src", [Just "build"])],
                node "plain" [("plain-build", [Just "build"])],
                node "lua-src" [("behind-src", [Nothing]), ("dev-of-build", [Just "dev"]), ("beyond-script", [Just "build"])]
              ]
          }
        `shouldBe` [vendored "lua-src", vendored "behind-src", vendored "app-src", (vendored "scripted-src") {metadataPackageTargetKinds = [["lib"], ["custom-build"]]}]

  describe "comparedCrates" $
    it "keeps the crates of a Rust package where each has a source, and none where a crate compiled in or one of build scripts has none" $
      let unresolved = (crate "unresolved" "unresolved" (Just "MIT") [["lib"]] Nothing) {metadataPackageOrigin = registry}
          compared :: [MetadataPackage] -> [MetadataPackage] -> Maybe ([MetadataPackage], [MetadataPackage])
          compared compiled ofBuildScripts =
            fmap
              (\crates -> (cratesCompiled crates, cratesOfBuildScripts crates))
              ( comparedCrates
                  Crates
                    { cratesCompiled = compiled,
                      cratesOfBuildScripts = ofBuildScripts
                    }
              )
       in [ compared [vendored "a"] [vendored "b"],
            compared [] [],
            compared [vendored "a", unresolved] [],
            compared [vendored "a"] [unresolved]
          ]
            `shouldBe` [Just ([vendored "a"], [vendored "b"]), Just ([], []), Nothing, Nothing]

  describe "withCrates" $ do
    let rust =
          Package
            { packageKey = "/drv/rust",
              packageName = "rust",
              packageVersion = "1",
              packageLicenses = [],
              packageSource = Nothing,
              packageSourceSubdir = Nothing,
              packageSources = [],
              packageChanges = [],
              packageOutputs = [],
              packageLinksAgainst = ["/drv/other"],
              packagePropagates = [],
              packageCompiledInWith = [],
              packageBuiltWith = [],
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
    let other =
          rust
            { packageKey = "/drv/other",
              packageName = "other",
              packageLinksAgainst = []
            }
    let metadata =
          Metadata
            { metadataPackages =
                [ crate "app" "app" Nothing [["bin"]] Nothing,
                  crate "dual" "dual" (Just "MIT OR Apache-2.0") [["lib"]] (Just (StorePath "/nix/store/h-dual")),
                  crate "odd" "odd" (Just "MIT OR") [["lib"]] (Just (StorePath "/nix/store/h-odd")),
                  crate "unknown" "unknown" (Just "Some-License") [["lib"]] (Just (StorePath "/nix/store/h-unknown")),
                  crate "unlicensed" "unlicensed" Nothing [["lib"]] Nothing
                ],
              metadataWorkspaceMembers = ["app"],
              metadataNodes = [node "app" [("dual", [Nothing]), ("odd", [Nothing]), ("unknown", [Nothing])]]
            }
    let crateOf :: Text -> [Expression LicenseName] -> Package
        crateOf crateId licenses =
          Package
            { packageKey = PackageKey (Text.concat ["crate:/drv/rust:", crateId]),
              packageName = PartName crateId,
              packageVersion = "1",
              packageLicenses = licenses,
              packageSource = Just (StorePath (Text.concat ["/nix/store/h-", crateId])),
              packageSourceSubdir = Nothing,
              packageSources = [StoreSource (StorePath (Text.concat ["/nix/store/h-", crateId])) Nothing Nothing],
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
              packageKind = PackageKindCrate,
              packageCompiler = Nothing,
              packageCompilers = [],
              packageTools = [],
              packageBuiltFrom = BuiltFromSource,
              packageDefinedBy = DefinedByNixpkgs,
              packageDirect = DirectnessIndirect
            }
    it "adds the crates compiled into each Rust package, which it links against, under their licenses" $
      withCrates
        [ ( "/drv/rust",
            Crates
              { cratesCompiled = compiledCrates metadata,
                cratesOfBuildScripts = []
              }
          )
        ]
        [rust, other]
        `shouldBe` [ rust {packageLinksAgainst = ["/drv/other", "crate:/drv/rust:dual", "crate:/drv/rust:odd", "crate:/drv/rust:unknown"]},
                     other,
                     crateOf "dual" [ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])],
                     crateOf "odd" [ExpressionLeaf (LicenseNameOther "MIT OR")],
                     crateOf "unknown" [ExpressionLeaf (LicenseNameOther "Some-License")]
                   ]

    it "adds a crate without a license under none" $
      let bare =
            metadata
              { metadataNodes = [node "app" [("bare", [Nothing])]],
                metadataPackages = [crate "bare" "bare" Nothing [["lib"]] (Just (StorePath "/nix/store/h-bare"))]
              }
       in withCrates
            [ ( "/drv/rust",
                Crates
                  { cratesCompiled = compiledCrates bare,
                    cratesOfBuildScripts = []
                  }
              )
            ]
            [rust]
            `shouldBe` [rust {packageLinksAgainst = ["/drv/other", "crate:/drv/rust:bare"]}, crateOf "bare" []]

    it "gives a crate the record of how the build changed the copy of it that it compiles" $
      let edited = (crate "edited" "edited" (Just "Apache-2.0") [["lib"]] (Just (StorePath "/nix/store/h-edited"))) {metadataPackageChanges = Just (StorePath "/nix/store/h-rust-cargo-metadata/crates/edited")}
       in withCrates
            [ ( "/drv/rust",
                Crates
                  { cratesCompiled = [edited],
                    cratesOfBuildScripts = []
                  }
              )
            ]
            [rust]
            `shouldBe` [ rust {packageLinksAgainst = ["/drv/other", "crate:/drv/rust:edited"]},
                         (crateOf "edited" [ExpressionLeaf LicenseNameApache2]) {packageChanges = [StorePath "/nix/store/h-rust-cargo-metadata/crates/edited"]}
                       ]

    it "adds the crates that a build script of each Rust package depends on as crates of build scripts, which it links against too" $
      withCrates
        [ ( "/drv/rust",
            Crates
              { cratesCompiled = [crate "dual" "dual" (Just "MIT OR Apache-2.0") [["lib"]] (Just (StorePath "/nix/store/h-dual"))],
                cratesOfBuildScripts = [crate "lua-src" "lua-src" (Just "MIT") [["lib"]] (Just (StorePath "/nix/store/h-lua-src"))]
              }
          )
        ]
        [rust]
        `shouldBe` [ rust {packageLinksAgainst = ["/drv/other", "crate:/drv/rust:dual", "crate:/drv/rust:lua-src"]},
                     crateOf "dual" [ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])],
                     (crateOf "lua-src" [ExpressionLeaf LicenseNameMIT]) {packageKind = PackageKindBuildCrate}
                   ]

    it "takes the crates of a Rust package that is not nixpkgs' own to be changed by anyone, as the package is" $
      let elsewhere = rust {packageDefinedBy = DefinedByElsewhere}
       in withCrates
            [ ( "/drv/rust",
                Crates
                  { cratesCompiled = [crate "dual" "dual" (Just "MIT OR Apache-2.0") [["lib"]] (Just (StorePath "/nix/store/h-dual"))],
                    cratesOfBuildScripts = [crate "lua-src" "lua-src" (Just "MIT") [["lib"]] (Just (StorePath "/nix/store/h-lua-src"))]
                  }
              )
            ]
            [elsewhere]
            `shouldBe` [ elsewhere {packageLinksAgainst = ["/drv/other", "crate:/drv/rust:dual", "crate:/drv/rust:lua-src"]},
                         (crateOf "dual" [ExpressionOr (ExpressionLeaf LicenseNameMIT) (ExpressionLeaf LicenseNameApache2 :| [])]) {packageDefinedBy = DefinedByElsewhere},
                         (crateOf "lua-src" [ExpressionLeaf LicenseNameMIT])
                           { packageKind = PackageKindBuildCrate,
                             packageDefinedBy = DefinedByElsewhere
                           }
                       ]

    it "points a crate's source at where Cargo fetched it from" $
      let fromCratesIo = (crate "r" "memchr" Nothing [["lib"]] (Just (StorePath "/nix/store/h-memchr-1"))) {metadataPackageOrigin = registry}
       in withCrates [("/drv/rust", Crates [fromCratesIo] [])] []
            `shouldBe` [ (crateOf "memchr" [])
                           { packageKey = "crate:/drv/rust:r",
                             packageSource = Just (StorePath "/nix/store/h-memchr-1"),
                             packageSources =
                               [ StoreSource
                                   (StorePath "/nix/store/h-memchr-1")
                                   (Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/memchr/memchr-1.crate" :| []) Nothing Nothing Nothing)))
                                   Nothing
                               ],
                             -- No package of it is given, so nothing says nixpkgs'
                             -- own expression vendors it.
                             packageDefinedBy = DefinedByElsewhere
                           }
                       ]

  describe "crateOrigin" $
    it "takes a crate of crates.io to be fetched from its download there, and one of git from the commit it names, and knows of no other" $
      map
        (\origin -> crateOrigin (crate "c" "c" Nothing [["lib"]] Nothing) {metadataPackageOrigin = origin})
        [ registry,
          Just "sparse+https://index.crates.io/",
          Just "git+https://example.com/c.git?branch=main#0123abcd",
          Just "git+https://example.com/c.git?branch=main",
          Just "git+https://example.com/c.git#",
          Just "registry+https://example.com/index",
          Nothing
        ]
        `shouldBe` [ Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/c/c-1.crate" :| []) Nothing Nothing Nothing)),
                     Just (SourceOriginFetched (Fetched (SourceUrl "https://static.crates.io/crates/c/c-1.crate" :| []) Nothing Nothing Nothing)),
                     Just (SourceOriginGit (GitCheckout (SourceUrl "https://example.com/c.git") (Revision "0123abcd") Nothing Nothing)),
                     Nothing,
                     Nothing,
                     Nothing,
                     Nothing
                   ]
