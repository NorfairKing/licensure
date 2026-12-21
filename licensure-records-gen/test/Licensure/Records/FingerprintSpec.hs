{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.Records.FingerprintSpec (spec) where

import Autodocodec (eitherDecodeJSONViaCodec, encodeJSONViaCodec)
import qualified Data.ByteString as SB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records (Executable (..))
import Licensure.Records.Fingerprint
import Licensure.Records.Gen ()
import Path
import Path.IO (ensureDir, withSystemTempDir)
import qualified System.Posix.Files.ByteString as Files
import qualified System.Posix.IO.ByteString as PosixIO
import Test.Syd
import Test.Syd.Validity (forAllValid, genValidSpec)

spec :: Spec
spec = do
  genValidSpec @Fingerprint
  genValidSpec @Sha256

  describe "Fingerprint" $ do
    it "writes a link and a file by their mode, as git writes it, and their hash" $
      pureGoldenLazyByteStringFile "test_resources/fingerprint/fingerprints.json" $
        encodeJSONViaCodec
          ( Map.fromList
              [ ("link", FingerprintLink (Sha256 "1")),
                ("plain", FingerprintFile ExecutableForbidden (Sha256 "2")),
                ("run", FingerprintFile ExecutableAllowed (Sha256 "3"))
              ] ::
              Map Text Fingerprint
          )

    it "decodes what it encodes to, by the path of each file" $
      forAllValid $ \fingerprints ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec fingerprints)
          `shouldBe` Right (fingerprints :: Map Text Fingerprint)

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
        Files.createSymbolicLink "hello" (SB.concat [root, "/sub/inner"])
        fingerprintTree LinksKept root Nothing
          `shouldReturn` Map.fromList
            [ ("sub/hello", FingerprintFile ExecutableForbidden (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03")),
              ("link", FingerprintLink (Sha256 "95a2d14eb90615fbcea8b775ed67c01ce1d418dc9398eadc19571489eafde390")),
              ("sub/inner", FingerprintLink (Sha256 "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824"))
            ]

    it "fingerprints a symbolic link under a directory as what it is to, where it follows links" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        ensureDir (dir </> [reldir|sub|])
        SB.writeFile (fromAbsFile (dir </> [relfile|sub/hello|])) "hello\n"
        Files.createSymbolicLink "hello" (SB.concat [root, "/sub/link"])
        fingerprintTree LinksFollowed root Nothing
          `shouldReturn` Map.fromList
            [ ("sub/hello", FingerprintFile ExecutableForbidden (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03")),
              ("sub/link", FingerprintFile ExecutableForbidden (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"))
            ]

    it "tells an executable file from one that is not, though their contents are the same" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        SB.writeFile (fromAbsFile (dir </> [relfile|plain|])) "hello\n"
        SB.writeFile (fromAbsFile (dir </> [relfile|executable|])) "hello\n"
        Files.setFileMode (SB.concat [root, "/executable"]) 0o755
        Files.setFileMode (SB.concat [root, "/plain"]) 0o644
        fingerprintTree LinksKept root Nothing
          `shouldReturn` Map.fromList
            [ ("plain", FingerprintFile ExecutableForbidden (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03")),
              ("executable", FingerprintFile ExecutableAllowed (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"))
            ]

    it "takes the name of a file as the UTF-8 it is" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        fd <- PosixIO.openFd (SB.concat [root, "/na\195\175ve.c"]) PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644}
        PosixIO.closeFd fd
        fingerprintTree LinksKept root Nothing
          `shouldReturn` Map.singleton "na\239ve.c" (FingerprintFile ExecutableForbidden (Sha256 "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))

    it "fails on the name of a file that is not valid UTF-8, rather than take it for another" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        fd <- PosixIO.openFd (SB.concat [root, "/a\255"]) PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644}
        PosixIO.closeFd fd
        fingerprintTree LinksKept root Nothing `shouldThrow` anyIOException

    it "fingerprints only what is under the tops given, of which one that is not there has nothing" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        ensureDir (dir </> [reldir|sub|])
        ensureDir (dir </> [reldir|other|])
        SB.writeFile (fromAbsFile (dir </> [relfile|sub/hello|])) "hello\n"
        SB.writeFile (fromAbsFile (dir </> [relfile|other/hello|])) "hello\n"
        fingerprintTree LinksKept root (Just ["sub", "missing"])
          `shouldReturn` Map.singleton "sub/hello" (FingerprintFile ExecutableForbidden (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"))

    it "fingerprints a file it may only read, and nothing that is neither a file, a directory nor a symbolic link, such as a named pipe" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        SB.writeFile (fromAbsFile (dir </> [relfile|read-only|])) "hello\n"
        Files.setFileMode (SB.concat [root, "/read-only"]) 0o444
        Files.createNamedPipe (SB.concat [root, "/pipe"]) 0o644
        fingerprintTree LinksKept root Nothing
          `shouldReturn` Map.singleton "read-only" (FingerprintFile ExecutableForbidden (Sha256 "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"))

  describe "executableOf" $
    it "tells whether the owner of a file may execute it" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let path = TE.encodeUtf8 (Text.pack (fromAbsFile (dir </> [relfile|file|])))
        SB.writeFile (fromAbsFile (dir </> [relfile|file|])) ""
        Files.setFileMode path 0o644
        readable <- executableOf <$> Files.getFileStatus path
        Files.setFileMode path 0o744
        runnable <- executableOf <$> Files.getFileStatus path
        (readable, runnable) `shouldBe` (ExecutableForbidden, ExecutableAllowed)
