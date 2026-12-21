{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Store.UnpackSpec (spec) where

import Control.Exception (try)
import Control.Monad (forM)
import qualified Data.ByteString as SB
import Data.List (sort)
import Data.Maybe (mapMaybe)
import qualified Data.Text as Text
import GHC.IO.Exception (IOErrorType (PermissionDenied))
import Licensure.Store.Literals ()
import Licensure.Store.StorePath
import Licensure.Store.Unpack
import Path
import Path.IO (copyDirRecur', createDirLink, createFileLink, doesFileExist, ensureDir, getPermissions, isSymlink, listDir, listDirRecur, setOwnerReadable, setOwnerWritable, setPermissions)
import System.IO.Error (ioeGetErrorType)
import System.Process.Typed (proc, runProcess_)
import Test.Syd
import Test.Syd.Path

spec :: Spec
spec = do
  describe "archiveOf" $
    it "unpacks a source that starts as a zip file's first member does with unzip, and any other with tar" $
      map archiveOf ["PK\3\4\20\0", "PK\3\4", "PK\5\6", "PK", "\31\139\8\0", "a-1/\0\0\0", ""]
        `shouldBe` [ArchiveZip, ArchiveZip, ArchiveTar, ArchiveTar, ArchiveTar, ArchiveTar, ArchiveTar]

  describe "readArchive" $
    tempDirSpec "licensure-unpack" $
      it "unpacks a source that is a zip file with unzip, such as a wheel, whatever it is named, and any other with tar" $ \tmp -> do
        -- The wheel is a zip file holding one empty a-1/COPYING, stored as it
        -- is.
        copyDirRecur' [reldir|test_resources/unpack/read-archive|] tmp
        let wheel = tmp </> [relfile|store/h-a-1.whl|]
        let tarball = tmp </> [relfile|store/h-a-1.zip|]
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir tmp, "store/h-a-1.whl"])
        archives <- mapM (readArchive . StorePath . Text.pack . fromAbsFile) [wheel, tarball]
        archives `shouldBe` [ArchiveZip, ArchiveTar]

  describe "unpackSource" $
    tempDirSpec "licensure-unpack" $ do
      it "unpacks from a tarball that names its members from the directory it was made in what a link at its top leads to below it, but nothing under a directory a link leads to, and leaves a link to what it does not hold as it is" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/top-links|] tmp
        let tree = tmp </> [reldir|tree|]
        createFileLink [relfile|doc/COPYING|] (tree </> [relfile|COPYING|])
        createFileLink [relfile|real/COPYING|] (tree </> [relfile|doc/COPYING|])
        createFileLink [relfile|doc/real/LICENSE|] (tree </> [relfile|LICENSE|])
        createFileLink [relfile|doc/NOTICE|] (tree </> [relfile|NOTICE|])
        createFileLink [relfile|doc/deep/manual|] (tree </> [relfile|MANUAL|])
        let tarball = tmp </> [relfile|store/h-b-1.tar|]
        ensureDir (parent tarball)
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir tree, "."])
        let unpacked = tmp </> [reldir|unpacked|]
        unpackSource unpacked ExtentTop (StorePath (Text.pack (fromAbsFile tarball)))
        copying <- SB.readFile (fromAbsFile (unpacked </> [relfile|COPYING|]))
        license <- SB.readFile (fromAbsFile (unpacked </> [relfile|LICENSE|]))
        noticeLinked <- isSymlink (unpacked </> [relfile|NOTICE|])
        -- [allow:HsFileExistenceToctou] Which files unpacking left is what this
        -- asserts, and no action follows.
        noticeThere <- doesFileExist (unpacked </> [relfile|NOTICE|])
        -- [allow:HsFileExistenceToctou] Which files unpacking left is what this
        -- asserts, and no action follows.
        manualThere <- doesFileExist (unpacked </> [relfile|doc/deep/manual/index.html|])
        (copying, license, noticeLinked, noticeThere, manualThere) `shouldBe` ("copying", "license", True, False, False)

      it "unpacks from a tarball what a link at the top of it leads to below it, through links in turn, so that the link can be read" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/links-in-turn|] tmp
        let tree = tmp </> [reldir|tree/a-1|]
        createFileLink [relfile|doc/COPYRIGHT|] (tree </> [relfile|COPYRIGHT|])
        createFileLink [relfile|doc/COPYING|] (tree </> [relfile|COPYING|])
        createFileLink [relfile|real/COPYING|] (tree </> [relfile|doc/COPYING|])
        let tarball = tmp </> [relfile|store/h-a-1.tar|]
        ensureDir (parent tarball)
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir (tmp </> [reldir|tree|]), "a-1"])
        let out = tmp </> [reldir|unpacked|]
        unpackSource out ExtentTop (StorePath (Text.pack (fromAbsFile tarball)))
        let unpacked = out </> [reldir|a-1|]
        copyright <- SB.readFile (fromAbsFile (unpacked </> [relfile|COPYRIGHT|]))
        copying <- SB.readFile (fromAbsFile (unpacked </> [relfile|COPYING|]))
        (copyright, copying) `shouldBe` ("copyright", "copying")

      it "unpacks from a source that is a directory the files at its top, and what links there to a file lead to, but neither what is below them nor a link to nothing" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/directory-top|] tmp
        let source = tmp </> [reldir|store/h-a-1|]
        createFileLink [relfile|doc/NOTICE|] (source </> [relfile|NOTICE|])
        createFileLink [relfile|doc/missing|] (source </> [relfile|MISSING|])
        let unpacked = tmp </> [reldir|unpacked|]
        unpackSource unpacked ExtentTop (StorePath (Text.pack (fromAbsDir source)))
        (dirs, files) <- listDir unpacked
        contents <- mapM (SB.readFile . fromAbsFile) (sort files)
        (dirs, sort files, contents) `shouldBe` ([], [unpacked </> [relfile|COPYING|], unpacked </> [relfile|NOTICE|]], ["copying", "notice"])

      it "unpacks a source that is a directory whole, with what links to files lead to, but neither links to nothing nor links into a directory they are in, which lead back where they came from" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/whole-links|] tmp
        let source = tmp </> [reldir|source/a-1|]
        createFileLink [relfile|COPYING|] (source </> [relfile|LICENSE|])
        createFileLink [relfile|nowhere|] (source </> [relfile|dangling|])
        ensureDir (source </> [reldir|sub|])
        createDirLink source (source </> [reldir|sub/up|])
        let unpacked = tmp </> [reldir|unpacked|]
        unpackSource unpacked ExtentWhole (StorePath (Text.pack (fromAbsDir source)))
        (dirs, files) <- listDirRecur unpacked
        contents <- mapM (SB.readFile . fromAbsFile) (sort files)
        (sort dirs, sort files, contents)
          `shouldBe` ( [unpacked </> [reldir|sub|]],
                       [unpacked </> [relfile|COPYING|], unpacked </> [relfile|LICENSE|]],
                       ["copying", "copying"]
                     )

      it "unpacks a zip file whole that unzip warns of, with a member named with backslashes, from the root, or twice, the last of which wins" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/zips|] tmp
        trees <- forM [([relfile|backslashes.zip|], [reldir|backslashes|]), ([relfile|absolute.zip|], [reldir|absolute|]), ([relfile|duplicate.zip|], [reldir|duplicate|])] $ \(archive, out) -> do
          let unpacked = tmp </> [reldir|unpacked|] </> out
          unpackSource unpacked ExtentWhole (StorePath (Text.pack (fromAbsFile (tmp </> [reldir|store|] </> archive))))
          (_, files) <- listDirRecur unpacked
          contents <- mapM (SB.readFile . fromAbsFile) (sort files)
          pure (mapMaybe (stripProperPrefix unpacked) (sort files), contents)
        trees
          `shouldBe` [ ([[relfile|a-1/doc/COPYING|]], ["copying\n"]),
                       ([[relfile|a-1/COPYING|]], ["copying\n"]),
                       ([[relfile|a-1/COPYING|]], ["second\n"])
                     ]

      it "fails, saying so, on a zip file that unzip cannot unpack" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/zips|] tmp
        let source = tmp </> [relfile|store/cut-short.zip|]
        let unpacked = tmp </> [reldir|unpacked|]
        unpackSource unpacked ExtentWhole (StorePath (Text.pack (fromAbsFile source)))
          `shouldThrow` (== userError (unwords ["licensure-store: unzip failed with exit code 9 on -q -o", fromAbsFile source, "-d", fromAbsDir unpacked]))

      it "fails, saying so, on a source that is a directory it may not read" $ \tmp -> do
        let source = tmp </> [reldir|store/h-a-1|]
        ensureDir source
        getPermissions source >>= setPermissions source . setOwnerReadable False
        let unpacked = tmp </> [reldir|unpacked|]
        result <- try (unpackSource unpacked ExtentTop (StorePath (Text.pack (fromAbsDir source))))
        getPermissions source >>= setPermissions source . setOwnerReadable True
        case result of
          Left err -> ioeGetErrorType err `shouldBe` PermissionDenied
          Right () -> expectationFailure "Expected unpacking to fail, but it did not."

      it "unpacks a file at the top of a tarball that is a hard link to one below it, and nothing else beside the directory the tarball holds" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/hard-link|] tmp
        let tree = tmp </> [reldir|tree/a-1|]
        runProcess_ (proc "ln" [fromAbsFile (tree </> [relfile|doc/COPYING|]), fromAbsFile (tree </> [relfile|COPYING|])])
        let tarball = tmp </> [relfile|store/h-a-1.tar|]
        ensureDir (parent tarball)
        -- The file below comes first, so that the one at the top is stored
        -- as a hard link to it.
        runProcess_ (proc "tar" ["-cf", fromAbsFile tarball, "-C", fromAbsDir (tmp </> [reldir|tree|]), "a-1/doc/COPYING", "a-1/COPYING"])
        let unpacked = tmp </> [reldir|unpacked|]
        unpackSource unpacked ExtentTop (StorePath (Text.pack (fromAbsFile tarball)))
        listed <- listDir unpacked
        copying <- SB.readFile (fromAbsFile (unpacked </> [relfile|a-1/COPYING|]))
        (listed, copying) `shouldBe` (([unpacked </> [reldir|a-1|]], []), "copying")

      it "keeps a tarball that tar cannot unpack whole as a file, and nothing of what tar unpacked of it before failing, even what cannot be written" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/cut-short|] tmp
        let tree = tmp </> [reldir|tree|]
        let readOnly = tree </> [reldir|a-1/ro|]
        let whole = tmp </> [relfile|whole.tar|]
        getPermissions readOnly >>= setPermissions readOnly . setOwnerWritable False
        runProcess_ (proc "tar" ["-cf", fromAbsFile whole, "-C", fromAbsDir tree, "a-1/ro", "a-1/README"])
        getPermissions readOnly >>= setPermissions readOnly . setOwnerWritable True
        -- Cut short inside what the last member holds, so that tar unpacks
        -- the directory that cannot be written, with the file in it, before
        -- it fails.
        let blockSize = 512
        let tarball = tmp </> [relfile|store/h-a-1.tar|]
        ensureDir (parent tarball)
        SB.readFile (fromAbsFile whole) >>= SB.writeFile (fromAbsFile tarball) . SB.take (4 * blockSize + 100)
        let unpacked = tmp </> [reldir|unpacked|]
        unpackSource unpacked ExtentWhole (StorePath (Text.pack (fromAbsFile tarball)))
        listed <- listDir unpacked
        listed `shouldBe` ([], [unpacked </> [relfile|h-a-1.tar|]])

  describe "linkSources" $
    tempDirSpec "licensure-unpack" $
      it "recreates what was unpacked as links, in directories more can be unpacked into" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/link-sources|] tmp
        let sources = tmp </> [reldir|sources|]
        let doc = sources </> [reldir|h-a-1/doc|]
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
    tempDirSpec "licensure-unpack" $ do
      it "unpacks a file a fulfilment names from a tarball whose members are under one directory, and from one whose members are not" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/named-files|] tmp
        let tree = tmp </> [reldir|tree|]
        let underDir = tmp </> [relfile|store/h-a-1.tar|]
        let atTop = tmp </> [relfile|store/h-b-1.tar|]
        ensureDir (parent underDir)
        runProcess_ (proc "tar" ["-cf", fromAbsFile underDir, "-C", fromAbsDir tree, "a-1"])
        runProcess_ (proc "tar" ["-cf", fromAbsFile atTop, "-C", fromAbsDir tree, "doc"])
        let underDirOut = tmp </> [reldir|under-dir|]
        let atTopOut = tmp </> [reldir|at-top|]
        extractNamedFiles underDirOut (StorePath (Text.pack (fromAbsFile underDir))) ["doc/COPYING"]
        extractNamedFiles atTopOut (StorePath (Text.pack (fromAbsFile atTop))) ["doc/COPYING"]
        extracted <- mapM (SB.readFile . fromAbsFile) [underDirOut </> [relfile|a-1/doc/COPYING|], atTopOut </> [relfile|doc/COPYING|]]
        extracted `shouldBe` ["under a directory", "at the top"]

      it "unpacks a file a fulfilment names from a zip file that holds it twice, keeping the first, without asking which" $ \tmp -> do
        copyDirRecur' [reldir|test_resources/unpack/zips|] tmp
        let extracted = tmp </> [reldir|extracted|]
        extractNamedFiles extracted (StorePath (Text.pack (fromAbsFile (tmp </> [relfile|store/duplicate.zip|])))) ["COPYING"]
        (_, files) <- listDirRecur extracted
        contents <- mapM (SB.readFile . fromAbsFile) files
        (files, contents) `shouldBe` ([extracted </> [relfile|a-1/COPYING|]], ["first\n"])

  describe "memberPatterns" $
    it "matches a file named inside a source at the top of an archive and under the directory it holds everything in" $
      memberPatterns [relfile|doc/COPYING|]
        `shouldBe` ["doc/COPYING", "*/doc/COPYING"]

  describe "namedFiles" $
    it "takes what a fulfilment names that is a file below the root of a source, and leaves out the rest" $
      namedFiles ["docs/LICENSE", "./COPYING", "docs/"]
        `shouldBe` [[relfile|docs/LICENSE|], [relfile|COPYING|]]
