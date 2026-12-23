{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.OriginSpec (spec) where

import Control.Monad (void, (>=>))
import qualified Data.Aeson as JSON
import qualified Data.ByteString as SB
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Licensure.Derivation (Term (..), parseTerm)
import Licensure.Manifest (StorePath (..), Within (..))
import Licensure.Origin
import Licensure.Source
import Licensure.SourcePath (SourcePath (..))
import Path (File, Path, Rel, fromRelFile, relfile)
import Test.Syd

spec :: Spec
spec = do
  let termOf :: Path Rel File -> IO Term
      termOf file = do
        contents <- SB.readFile (fromRelFile file)
        maybe (expectationFailure (unwords ["Not a term:", fromRelFile file])) pure (parseTerm (TE.decodeUtf8Lenient contents))
  let hash = SourceHash "sha256-HzqCyXHP3RIVnDj8bKV+Txr9uIrkSb4m7mWFrolAkzw="
  let fetchers =
        Fetchers
          { fetchersMirrors = Map.singleton "hackage" [SourceUrl "https://hackage.haskell.org/package/", SourceUrl "https://hackage.example.org/"],
            fetchersPatchNormalisation = "normalise \"$out\"\n"
          }
  let fetched :: NonEmpty SourceUrl -> Maybe SourceHash -> Maybe SourcePath -> SourceOrigin
      fetched urls fixed subpath =
        SourceOriginFetched
          Fetched
            { fetchedUrls = urls,
              fetchedHash = fixed,
              fetchedSubpath = subpath,
              fetchedPostFetch = Nothing
            }
  let checkout :: Text -> Text -> SourceOrigin
      checkout repository revision =
        SourceOriginGit
          GitCheckout
            { gitCheckoutRepository = SourceUrl repository,
              gitCheckoutRevision = Revision revision,
              gitCheckoutHash = Just hash,
              gitCheckoutSubpath = Nothing
            }
  let tree = SourceUrl "https://hackage.haskell.org/package/tree-1.0.tar.gz" :| [SourceUrl "https://hackage.example.org/tree-1.0.tar.gz", SourceUrl "https://example.org/tree-1.0.tar.gz"]

  describe "originWithin" $ do
    it "points at what a derivation fetched, from the directory of its output that a source is, with the hash of that output" $ do
      term <- termOf [relfile|test_resources/origin/fetchzip.drv|]
      let within =
            Within
              { withinDerivation = StorePath "/nix/store/h-source.drv",
                withinOutput = "out"
              }
      map
        (\source -> originWithin fetchers (StorePath source) within term)
        ["/nix/store/h-source/lib/tree-core", "/nix/store/h-source/lib/tree-core/", "/nix/store/h-source", "/nix/store/h-source/", "/nix/store/h-sourced/lib", "/nix/store/h-other/lib", "/nix/store/h-source/../h-other"]
        `shouldBe` [ Just (fetched tree (Just hash) (Just (SourcePath "lib/tree-core"))),
                     Just (fetched tree (Just hash) (Just (SourcePath "lib/tree-core"))),
                     Just (fetched tree (Just hash) Nothing),
                     Just (fetched tree (Just hash) Nothing),
                     Nothing,
                     Nothing,
                     Nothing
                   ]

    it "points at the revision of a repository that a derivation checked out, from the directory of its output that a source is" $ do
      term <- termOf [relfile|test_resources/origin/fetchgit.drv|]
      originWithin fetchers (StorePath "/nix/store/h-checkout/sub") (Within (StorePath "/nix/store/h-checkout.drv") "out") term
        `shouldBe` Just
          ( SourceOriginGit
              GitCheckout
                { gitCheckoutRepository = SourceUrl "https://example.org/tree.git",
                  gitCheckoutRevision = Revision "v1.0",
                  gitCheckoutHash = Just hash,
                  gitCheckoutSubpath = Just (SourcePath "sub")
                }
          )

    it "points at the directory of a repository that a derivation checked out only that of, by fetchgit's rootDir, from the directory of its output that a source is, without the hash, which is that directory's alone" $ do
      term <- termOf [relfile|test_resources/origin/fetchgit-root.drv|]
      map
        (\source -> originWithin fetchers (StorePath source) (Within (StorePath "/nix/store/h-checkout.drv") "out") term)
        ["/nix/store/h-checkout/sub", "/nix/store/h-checkout"]
        `shouldBe` [ Just
                       ( SourceOriginGit
                           GitCheckout
                             { gitCheckoutRepository = SourceUrl "https://example.org/tree.git",
                               gitCheckoutRevision = Revision "v1.0",
                               gitCheckoutHash = Nothing,
                               gitCheckoutSubpath = Just (SourcePath "lib/sub")
                             }
                       ),
                     Just
                       ( SourceOriginGit
                           GitCheckout
                             { gitCheckoutRepository = SourceUrl "https://example.org/tree.git",
                               gitCheckoutRevision = Revision "v1.0",
                               gitCheckoutHash = Nothing,
                               gitCheckoutSubpath = Just (SourcePath "lib")
                             }
                       )
                   ]

    it "points nowhere for an output the derivation does not have, nor for a derivation that fetches nothing" $ do
      fetching <- termOf [relfile|test_resources/origin/fetchzip.drv|]
      built <- termOf [relfile|test_resources/origin/built.drv|]
      [ originWithin fetchers (StorePath "/nix/store/h-source/sub") (Within (StorePath "/nix/store/h-source.drv") "dev") fetching,
        originWithin fetchers (StorePath "/nix/store/h-built/sub") (Within (StorePath "/nix/store/h-built.drv") "out") built
        ]
        `shouldBe` [Nothing, Nothing]

    it "points nowhere for a derivation whose output is not fixed, whatever it says of where it was fetched from, as applyPatches passes that on of its src" $ do
      term <- termOf [relfile|test_resources/origin/patched.drv|]
      originWithin fetchers (StorePath "/nix/store/h-patched/sub") (Within (StorePath "/nix/store/h-patched.drv") "out") term
        `shouldBe` Nothing

  describe "fetchFrom" $ do
    it "reads the outputs of a derivation, with the hash of each that is fixed, and its attributes, from their JSON where they are structured" $ do
      term <- termOf [relfile|test_resources/origin/fetchzip.drv|]
      fetchFrom term
        `shouldBe` Just
          Fetch
            { fetchOutputs = Map.singleton "out" (StorePath "/nix/store/h-source", Just hash),
              fetchAttributes =
                Map.fromList
                  [ ("downloadToTemp", JSON.Bool True),
                    ("name", JSON.String "source"),
                    ("outputHash", JSON.String "sha256-HzqCyXHP3RIVnDj8bKV+Txr9uIrkSb4m7mWFrolAkzw="),
                    ("outputHashMode", JSON.String "recursive"),
                    ("postFetch", JSON.String "echo \"unpacked\"\n"),
                    ("urls", JSON.toJSON ["mirror://hackage/tree-1.0.tar.gz", "https://example.org/tree-1.0.tar.gz" :: Text])
                  ]
            }

    it "reads the attributes of a derivation from its environment, with its urls and its sparse checkout separated by spaces, where they are not structured" $
      fmap
        fetchAttributes
        ( fetchFrom
            ( TermApplication
                "Derive"
                [ TermList [],
                  TermList [],
                  TermList [],
                  TermString "x86_64-linux",
                  TermString "/bin/sh",
                  TermList [],
                  TermList [TermTuple [TermString "urls", TermString "https://a.example/x  https://b.example/x"], TermTuple [TermString "rev", TermString "v1"], TermTuple [TermString "sparseCheckout", TermString "lib doc"]]
                ]
            )
        )
        `shouldBe` Just (Map.fromList [("rev", JSON.String "v1"), ("sparseCheckout", JSON.toJSON ["lib", "doc" :: Text]), ("urls", JSON.toJSON ["https://a.example/x", "https://b.example/x" :: Text])])

    it "reads no derivation of another term, nor of one with outputs or variables it does not know, nor with structured attributes that are not JSON" $
      map
        (void . (parseTerm >=> fetchFrom))
        [ "Other([],[],[],\"\",\"\",[],[])",
          "Derive([(\"out\",\"/nix/store/h\",\"\")],[],[],\"\",\"\",[],[])",
          "Derive([],[],[],\"\",\"\",[],[(\"name\")])",
          "Derive([],[],[],\"\",\"\",[],[(\"__json\",\"{\")])",
          "Derive([],[],[],\"\",\"\",[],[(\"__json\",\"{}\")])"
        ]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing, Just ()]

  describe "sriHash" $
    it "writes the hexadecimal hash of a fixed output in SRI form, whether its output is hashed recursively or flat, and none for one that is not fixed or not hexadecimal" $
      [ sriHash "r:sha256" "1f3a82c971cfdd12159c38fc6ca57e4f1afdb88ae449be26ee6585ae8940933c",
        sriHash "sha512" "00ff",
        sriHash "" "",
        sriHash "sha256" "",
        sriHash "sha256" "xyz"
      ]
        `shouldBe` [Just hash, Just (SourceHash "sha512-AP8="), Nothing, Nothing, Nothing]

  describe "fetchOrigin" $ do
    let fetchedOf :: [Text] -> Maybe SourceOrigin
        fetchedOf urls = fetchOrigin fetchers (Map.singleton "urls" (JSON.toJSON urls)) hash
    it "points at every URL a derivation fetches from, with every mirror a mirror:// URL names, or the URL as it is where no mirror of its name is known" $
      [ fetchedOf ["mirror://hackage/a-1.tar.gz", "https://example.org/a-1.tar.gz"],
        fetchedOf ["mirror://unknown/a-1.tar.gz"],
        fetchedOf ["mirror://hackage"],
        fetchedOf ["mirror:///a-1.tar.gz"],
        fetchedOf []
      ]
        `shouldBe` [ Just (fetched (SourceUrl "https://hackage.haskell.org/package/a-1.tar.gz" :| [SourceUrl "https://hackage.example.org/a-1.tar.gz", SourceUrl "https://example.org/a-1.tar.gz"]) (Just hash) Nothing),
                     Just (fetched (SourceUrl "mirror://unknown/a-1.tar.gz" :| []) (Just hash) Nothing),
                     Just (fetched (SourceUrl "mirror://hackage" :| []) (Just hash) Nothing),
                     Just (fetched (SourceUrl "mirror:///a-1.tar.gz" :| []) (Just hash) Nothing),
                     Nothing
                   ]

    it "points at the repository and revision that fetchFromGitHub names, or else that fetchgit checks out, before any URL" $
      let git :: [(Text, JSON.Value)] -> Maybe SourceOrigin
          git attributes = fetchOrigin fetchers (Map.fromList (("urls", JSON.toJSON ["https://example.org/a.tar.gz" :: Text]) : attributes)) hash
       in [ git [("gitRepoUrl", "https://github.com/o/r.git"), ("rev", "abc")],
            git [("gitRepoUrl", "https://github.com/o/r.git"), ("tag", "v1")],
            git [("gitRepoUrl", "https://github.com/o/r.git"), ("rev", ""), ("tag", "v1")],
            git [("gitRepoUrl", "https://github.com/o/r.git")],
            git [("leaveDotGit", JSON.Bool False), ("url", "https://example.org/r.git"), ("rev", "abc")],
            git [("leaveDotGit", JSON.Bool False), ("url", "https://example.org/r.git"), ("tag", "v1")],
            git [("url", "https://example.org/r.git"), ("rev", "abc")]
          ]
            `shouldBe` [ Just (checkout "https://github.com/o/r.git" "abc"),
                         Just (checkout "https://github.com/o/r.git" "v1"),
                         Just (checkout "https://github.com/o/r.git" "v1"),
                         Just (fetched (SourceUrl "https://example.org/a.tar.gz" :| []) (Just hash) Nothing),
                         Just (checkout "https://example.org/r.git" "abc"),
                         Just (fetched (SourceUrl "https://example.org/a.tar.gz" :| []) (Just hash) Nothing),
                         Just (fetched (SourceUrl "https://example.org/a.tar.gz" :| []) (Just hash) Nothing)
                       ]

    it "points at the directory of a repository that fetchgit's rootDir names, without the hash, which is that directory's alone, but nowhere for a sparse checkout, whose hash is of only some of the repository" $
      let git :: [(Text, JSON.Value)] -> Maybe SourceOrigin
          git attributes = fetchOrigin fetchers (Map.fromList ([("leaveDotGit", JSON.Bool False), ("url", "https://example.org/r.git"), ("rev", "abc")] ++ attributes)) hash
          rooted :: Text -> SourceOrigin
          rooted directory =
            SourceOriginGit
              GitCheckout
                { gitCheckoutRepository = SourceUrl "https://example.org/r.git",
                  gitCheckoutRevision = Revision "abc",
                  gitCheckoutHash = Nothing,
                  gitCheckoutSubpath = Just (SourcePath directory)
                }
       in [ git [("rootDir", "lib")],
            git [("rootDir", "lib/"), ("sparseCheckout", JSON.toJSON ["lib/" :: Text])],
            git [("rootDir", "lib/a"), ("sparseCheckout", JSON.toJSON ["lib/a" :: Text])],
            git [("rootDir", ""), ("sparseCheckout", JSON.toJSON ([] :: [Text]))],
            git [("rootDir", "../lib")],
            git [("sparseCheckout", JSON.toJSON ["lib" :: Text])],
            git [("rootDir", "lib"), ("sparseCheckout", JSON.toJSON ["lib", "doc" :: Text])],
            git [("gitRepoUrl", "https://example.org/r.git"), ("sparseCheckout", JSON.toJSON ["lib" :: Text])]
          ]
            `shouldBe` [ Just (rooted "lib"),
                         Just (rooted "lib"),
                         Just (rooted "lib/a"),
                         Just (checkout "https://example.org/r.git" "abc"),
                         Nothing,
                         Nothing,
                         Nothing,
                         Nothing
                       ]

    it "points at what fetchurl fetched with the script it ran on it, where that does more than fetchpatch's normalising of a patch, but not where it unpacked what it downloaded, as fetchzip does" $
      let fetchedWith :: [(Text, JSON.Value)] -> Maybe SourceOrigin
          fetchedWith attributes = fetchOrigin fetchers (Map.fromList (("urls", JSON.toJSON ["https://example.org/a.patch" :: Text]) : attributes)) hash
          ran :: Maybe Text -> Maybe SourceOrigin
          ran script =
            Just
              ( SourceOriginFetched
                  Fetched
                    { fetchedUrls = SourceUrl "https://example.org/a.patch" :| [],
                      fetchedHash = Just hash,
                      fetchedSubpath = Nothing,
                      fetchedPostFetch = script
                    }
              )
       in [ fetchedWith [("postFetch", "normalise \"$out\"\ninterdiff \"$out\" /dev/null\n")],
            fetchedWith [("postFetch", "normalise \"$out\"\ninterdiff \"$out\" /dev/null\n"), ("downloadToTemp", JSON.Bool False)],
            fetchedWith [("postFetch", "normalise \"$out\"\n")],
            fetchedWith [("postFetch", "")],
            fetchedWith [],
            fetchedWith [("postFetch", "unpack \"$downloadedFile\"\n"), ("downloadToTemp", JSON.Bool True)],
            fetchedWith [("postFetch", "unpack \"$downloadedFile\"\n"), ("downloadToTemp", "1")]
          ]
            `shouldBe` [ ran (Just "normalise \"$out\"\ninterdiff \"$out\" /dev/null\n"),
                         ran (Just "normalise \"$out\"\ninterdiff \"$out\" /dev/null\n"),
                         ran Nothing,
                         ran Nothing,
                         ran Nothing,
                         ran Nothing,
                         ran Nothing
                       ]
