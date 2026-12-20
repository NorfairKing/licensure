{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.UnpackSpec (spec) where

import Autodocodec
import qualified Data.ByteString as SB
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.Gen ()
import Licensure.Manifest
import Licensure.Name
import Licensure.Unpack
import Path
import Path.IO (createFileLink, doesFileExist, ensureDir, getPermissions, isSymlink, listDir, setOwnerWritable, setPermissions)
import System.Process.Typed (proc, runProcess_)
import Test.Syd
import Test.Syd.Path
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Extraction

  describe "sourcesToUnpack" $
    it "unpacks the source of every Haskell package whole, and of every other package that can be a part, as code, in the runtime closure or used by an override, its top alone" $
      let package :: Text -> PackageKind -> Package
          package name kind =
            Package
              { packageKey = PackageKey (Text.concat ["/drv/", name]),
                packageName = PartName name,
                packageLinksAgainst = [],
                packagePropagates = [],
                packageCompiledInWith = [],
                packageBuiltWith = [],
                packageVersion = "1",
                packageLicenses = [],
                packageSource = Just (StorePath (Text.concat ["/nix/store/h-", name, "-src"])),
                packageSourceSubdir = Nothing,
                packageSources = [],
                packageChanges = [],
                packageOutputs = [Output "out" (StorePath (Text.concat ["/nix/store/h-", name]))],
                packageLinkedIn = LinkageNone,
                packageCompiledInto = [],
                packageOurs = OwnershipOthers,
                packageDistributed = DistributionNotGiven,
                packageKind = kind,
                packageCompiler = Nothing,
                packageDirect = DirectnessIndirect
              }
       in sourcesToUnpack
            (Set.fromList ["/drv/code", "/drv/haskell-code"])
            (Set.fromList [StorePath "/nix/store/h-shipped"])
            (Set.fromList ["used"])
            [ package "haskell-tool" PackageKindHaskell,
              package "haskell-code" PackageKindHaskell,
              package "code" PackageKindNix,
              package "shipped" PackageKindNix,
              package "used" PackageKindNix,
              package "tool" PackageKindNix,
              (package "unpacked" PackageKindNix) {packageSource = Nothing}
            ]
            `shouldBe` Unpacking
              { unpackingWhole = Set.fromList [StorePath "/nix/store/h-haskell-tool-src", StorePath "/nix/store/h-haskell-code-src"],
                unpackingTop = Set.fromList [StorePath "/nix/store/h-code-src", StorePath "/nix/store/h-shipped-src", StorePath "/nix/store/h-used-src"]
              }

  describe "archiveOf" $
    it "unpacks a source that starts as a zip file's first member does with unzip, and any other with tar" $
      map archiveOf ["PK\3\4\20\0", "PK\3\4", "PK\5\6", "PK", "\31\139\8\0", "a-1/\0\0\0", ""]
        `shouldBe` [ArchiveZip, ArchiveZip, ArchiveTar, ArchiveTar, ArchiveTar, ArchiveTar, ArchiveTar]

  describe "readArchive" $
    tempDirSpec "licensure-unpack" $
      it "unpacks a source that is a zip file with unzip, such as a wheel, whatever it is named, and any other with tar" $ \tmp -> do
        let wheel = tmp </> [relfile|store/h-a-1.whl|]
        ensureDir (parent wheel)
        -- A zip file holding one empty a-1/COPYING, stored as it is.
        SB.writeFile
          (fromAbsFile wheel)
          ( SB.concat
              [ "PK\3\4\20\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\11\0\0\0a-1/COPYING",
                "PK\1\2\20\0\20\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\11\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0\0a-1/COPYING",
                "PK\5\6\0\0\0\0\1\0\1\0\57\0\0\0\41\0\0\0\0\0"
              ]
          )
        let tarball = tmp </> [relfile|store/h-a-1.zip|]
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir tmp, "store/h-a-1.whl"])
        archives <- mapM (readArchive . StorePath . Text.pack . fromAbsFile) [wheel, tarball]
        archives `shouldBe` [ArchiveZip, ArchiveTar]

  describe "unpackSources" $
    tempDirSpec "licensure-unpack" $ do
      it "unpacks from a tarball that names its members from the directory it was made in what a link at its top leads to below it, but nothing under a directory a link leads to, and leaves a link to what it does not hold as it is" $ \tmp -> do
        let tree = tmp </> [reldir|tree|]
        ensureDir (tree </> [reldir|doc/real|])
        ensureDir (tree </> [reldir|doc/deep/manual|])
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/real/COPYING|])) "copying"
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/real/LICENSE|])) "license"
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/deep/manual/index.html|])) "manual"
        createFileLink [relfile|doc/COPYING|] (tree </> [relfile|COPYING|])
        createFileLink [relfile|real/COPYING|] (tree </> [relfile|doc/COPYING|])
        createFileLink [relfile|doc/real/LICENSE|] (tree </> [relfile|LICENSE|])
        createFileLink [relfile|doc/NOTICE|] (tree </> [relfile|NOTICE|])
        createFileLink [relfile|doc/deep/manual|] (tree </> [relfile|MANUAL|])
        let tarball = tmp </> [relfile|store/h-b-1.tar|]
        ensureDir (parent tarball)
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir tree, "."])
        let out = tmp </> [reldir|sources|]
        unpackSources
          out
          Unpacking
            { unpackingWhole = Set.empty,
              unpackingTop = Set.singleton (StorePath (Text.pack (fromAbsFile tarball)))
            }
        let unpacked = out </> [reldir|h-b-1.tar|]
        copying <- SB.readFile (fromAbsFile (unpacked </> [relfile|COPYING|]))
        license <- SB.readFile (fromAbsFile (unpacked </> [relfile|LICENSE|]))
        noticeLinked <- isSymlink (unpacked </> [relfile|NOTICE|])
        noticeThere <- doesFileExist (unpacked </> [relfile|NOTICE|])
        manualThere <- doesFileExist (unpacked </> [relfile|doc/deep/manual/index.html|])
        (copying, license, noticeLinked, noticeThere, manualThere) `shouldBe` ("copying", "license", True, False, False)

      it "unpacks from a tarball what a link at the top of it leads to below it, through links in turn, so that the link can be read" $ \tmp -> do
        let tree = tmp </> [reldir|tree/a-1|]
        ensureDir (tree </> [reldir|doc/real|])
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/COPYRIGHT|])) "copyright"
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/real/COPYING|])) "copying"
        createFileLink [relfile|doc/COPYRIGHT|] (tree </> [relfile|COPYRIGHT|])
        createFileLink [relfile|doc/COPYING|] (tree </> [relfile|COPYING|])
        createFileLink [relfile|real/COPYING|] (tree </> [relfile|doc/COPYING|])
        let tarball = tmp </> [relfile|store/h-a-1.tar|]
        ensureDir (parent tarball)
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir (tmp </> [reldir|tree|]), "a-1"])
        let out = tmp </> [reldir|sources|]
        unpackSources
          out
          Unpacking
            { unpackingWhole = Set.empty,
              unpackingTop = Set.singleton (StorePath (Text.pack (fromAbsFile tarball)))
            }
        let unpacked = out </> [reldir|h-a-1.tar/a-1|]
        copyright <- SB.readFile (fromAbsFile (unpacked </> [relfile|COPYRIGHT|]))
        copying <- SB.readFile (fromAbsFile (unpacked </> [relfile|COPYING|]))
        (copyright, copying) `shouldBe` ("copyright", "copying")

      it "unpacks a file at the top of a tarball that is a hard link to one below it, and nothing else beside the directory the tarball holds" $ \tmp -> do
        let tree = tmp </> [reldir|tree/a-1|]
        ensureDir (tree </> [reldir|doc|])
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/COPYING|])) "copying"
        runProcess_ (proc "ln" [fromAbsFile (tree </> [relfile|doc/COPYING|]), fromAbsFile (tree </> [relfile|COPYING|])])
        let tarball = tmp </> [relfile|store/h-a-1.tar|]
        ensureDir (parent tarball)
        -- The file below comes first, so that the one at the top is stored
        -- as a hard link to it.
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir (tmp </> [reldir|tree|]), "a-1/doc/COPYING", "a-1/COPYING"])
        let out = tmp </> [reldir|sources|]
        unpackSources
          out
          Unpacking
            { unpackingWhole = Set.empty,
              unpackingTop = Set.singleton (StorePath (Text.pack (fromAbsFile tarball)))
            }
        let unpacked = out </> [reldir|h-a-1.tar|]
        listed <- listDir unpacked
        copying <- SB.readFile (fromAbsFile (unpacked </> [relfile|a-1/COPYING|]))
        (listed, copying) `shouldBe` (([unpacked </> [reldir|a-1|]], []), "copying")

  describe "linkSources" $
    tempDirSpec "licensure-unpack" $
      it "recreates what was unpacked as links, in directories more can be unpacked into" $ \tmp -> do
        let sources = tmp </> [reldir|sources|]
        let doc = sources </> [reldir|h-a-1/doc|]
        ensureDir doc
        SB.writeFile (fromAbsFile (doc </> [relfile|COPYING|])) "copying"
        -- What the first stage unpacked is in the store, where nothing can be
        -- written.
        getPermissions doc >>= setPermissions doc . setOwnerWritable False
        let out = tmp </> [reldir|out|]
        linkSources sources out
        getPermissions doc >>= setPermissions doc . setOwnerWritable True
        let linked = out </> [relfile|h-a-1/doc/COPYING|]
        isLink <- isSymlink linked
        copying <- SB.readFile (fromAbsFile linked)
        SB.writeFile (fromAbsFile (out </> [relfile|h-a-1/doc/NOTICE|])) "notice"
        notice <- SB.readFile (fromAbsFile (out </> [relfile|h-a-1/doc/NOTICE|]))
        (isLink, copying, notice) `shouldBe` (True, "copying", "notice")

  describe "extractNamedFiles" $
    tempDirSpec "licensure-unpack" $
      it "unpacks a file a fulfilment names from a tarball whose members are under one directory, and from one whose members are not" $ \tmp -> do
        let tree = tmp </> [reldir|tree|]
        ensureDir (tree </> [reldir|a-1/doc|])
        ensureDir (tree </> [reldir|doc|])
        SB.writeFile (fromAbsFile (tree </> [relfile|a-1/doc/COPYING|])) "under a directory"
        SB.writeFile (fromAbsFile (tree </> [relfile|doc/COPYING|])) "at the top"
        let underDir = tmp </> [relfile|store/h-a-1.tar|]
        let atTop = tmp </> [relfile|store/h-b-1.tar|]
        ensureDir (parent underDir)
        runProcess_ (proc "tar" ["-cf", fromAbsFile underDir, "-C", fromAbsDir tree, "a-1"])
        runProcess_ (proc "tar" ["-cf", fromAbsFile atTop, "-C", fromAbsDir tree, "doc"])
        let out = tmp </> [reldir|sources|]
        extractNamedFiles
          out
          [ Extraction (StorePath (Text.pack (fromAbsFile underDir))) ["doc/COPYING"],
            Extraction (StorePath (Text.pack (fromAbsFile atTop))) ["doc/COPYING"]
          ]
        extracted <- mapM (SB.readFile . fromAbsFile . (out </>)) [[relfile|h-a-1.tar/a-1/doc/COPYING|], [relfile|h-b-1.tar/doc/COPYING|]]
        extracted `shouldBe` ["under a directory", "at the top"]

  describe "memberPatterns" $
    it "matches a file named inside a source at the top of an archive and under the directory it holds everything in" $
      memberPatterns [relfile|doc/COPYING|]
        `shouldBe` ["doc/COPYING", "*/doc/COPYING"]

  describe "namedFiles" $
    it "takes what a fulfilment names that is a file below the root of a source, and leaves out the rest" $
      namedFiles ["docs/LICENSE", "./COPYING", "docs/"]
        `shouldBe` [[relfile|docs/LICENSE|], [relfile|COPYING|]]

  describe "Extraction" $ do
    it "reads back any value it writes" $
      forAllValid $ \extraction ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec extraction) `shouldBe` Right (extraction :: Extraction)

    -- [check:ref ExtractionFormat]
    -- [check:tag ExtractionJson]
    -- Mutation is off for the code that refers to this, because this reads a
    -- value with every field.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "reads what nix/fulfil.nix writes" $
      eitherDecodeJSONViaCodec "[{\"files\":[\"doc/COPYING\"],\"src\":\"/nix/store/h-a-1.tar.gz\"}]"
        `shouldBe` Right [Extraction (StorePath "/nix/store/h-a-1.tar.gz") ["doc/COPYING"]]
