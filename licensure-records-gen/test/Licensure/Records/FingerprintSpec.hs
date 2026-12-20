{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.FingerprintSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records.Fingerprint
import Path
import Path.IO (ensureDir, withSystemTempDir)
import qualified System.Posix.Files.ByteString as Files
import qualified System.Posix.IO.ByteString as PosixIO
import Test.Syd

spec :: Spec
spec = do
  describe "pristineRootIn" $
    it "reads back the source root noted, though its name is not valid UTF-8" $
      withSystemTempDir "fingerprint" $ \workDir -> do
        -- GHC's file system encoding takes a byte that is not valid UTF-8 to
        -- a lone surrogate.
        sourceRoot <- parseAbsDir "/build/a\xDCFF/"
        notePristineRoot workDir sourceRoot
        pristineRootIn workDir `shouldReturn` sourceRoot

  describe "sourceTopsIn" $
    it "takes all of a source root but the top of the build, and of that only what was not there before the build unpacked anything" $
      withSystemTempDir "fingerprint" $ \workDir ->
        withSystemTempDir "build" $ \buildTop -> do
          let top = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir buildTop)))
          SB.writeFile (fromAbsFile (buildTop </> [relfile|env-vars|])) ""
          SB.writeFile (fromAbsFile (buildTop </> [relfile|.attrs.sh|])) ""
          noteBuildTop workDir buildTop
          ensureDir (buildTop </> [reldir|source|])
          (,) <$> sourceTopsIn workDir top <*> sourceTopsIn workDir (SB.concat [top, "/source"])
            `shouldReturn` (Just ["source"], Nothing)

  describe "fingerprintTree" $ do
    it "fingerprints a file by the hash of its contents and a symbolic link by that of its target, under every directory" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        ensureDir (dir </> [reldir|sub|])
        SB.writeFile (fromAbsFile (dir </> [relfile|sub/hello|])) "hello\n"
        Files.createSymbolicLink "sub/hello" (SB.concat [root, "/link"])
        fingerprintTree root Nothing
          `shouldReturn` Map.fromList
            [ ("sub/hello", "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"),
              ("link", "link-95a2d14eb90615fbcea8b775ed67c01ce1d418dc9398eadc19571489eafde390")
            ]

    it "tells an executable file from one that is not, though their contents are the same" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        SB.writeFile (fromAbsFile (dir </> [relfile|plain|])) "hello\n"
        SB.writeFile (fromAbsFile (dir </> [relfile|executable|])) "hello\n"
        Files.setFileMode (SB.concat [root, "/executable"]) 0o755
        Files.setFileMode (SB.concat [root, "/plain"]) 0o644
        fingerprintTree root Nothing
          `shouldReturn` Map.fromList
            [ ("plain", "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"),
              ("executable", "executable-5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03")
            ]

    it "takes the name of a file as the UTF-8 it is" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        fd <- PosixIO.openFd (SB.concat [root, "/na\195\175ve.c"]) PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644}
        PosixIO.closeFd fd
        fingerprintTree root Nothing
          `shouldReturn` Map.singleton "na\239ve.c" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

    it "fails on the name of a file that is not valid UTF-8, rather than take it for another" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        fd <- PosixIO.openFd (SB.concat [root, "/a\255"]) PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644}
        PosixIO.closeFd fd
        fingerprintTree root Nothing `shouldThrow` anyIOException

    it "fingerprints only what is under the tops given, of which one that is not there has nothing" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        ensureDir (dir </> [reldir|sub|])
        ensureDir (dir </> [reldir|other|])
        SB.writeFile (fromAbsFile (dir </> [relfile|sub/hello|])) "hello\n"
        SB.writeFile (fromAbsFile (dir </> [relfile|other/hello|])) "hello\n"
        fingerprintTree root (Just ["sub", "missing"])
          `shouldReturn` Map.singleton "sub/hello" "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"

    it "fingerprints a file it may only read, and nothing that is neither a file, a directory nor a symbolic link, such as a named pipe" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        SB.writeFile (fromAbsFile (dir </> [relfile|read-only|])) "hello\n"
        Files.setFileMode (SB.concat [root, "/read-only"]) 0o444
        Files.createNamedPipe (SB.concat [root, "/pipe"]) 0o644
        fingerprintTree root Nothing
          `shouldReturn` Map.singleton "read-only" "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"
