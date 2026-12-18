{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.FingerprintSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Records.Fingerprint
import Path
import Path.IO (withSystemTempDir)
import qualified System.Posix.IO.ByteString as PosixIO
import Test.Syd

spec :: Spec
spec = do
  describe "pristineRootIn" $
    it "reads back the source root noted, though its name is no UTF-8" $
      withSystemTempDir "fingerprint" $ \workDir -> do
        -- GHC's file system encoding takes a byte that is no UTF-8 to a
        -- lone surrogate.
        sourceRoot <- parseAbsDir "/build/a\xDCFF/"
        notePristineRoot workDir sourceRoot
        pristineRootIn workDir `shouldReturn` sourceRoot

  describe "fingerprintTree" $ do
    it "takes the name of a file as the UTF-8 it is" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        fd <- PosixIO.openFd (SB.concat [root, "/na\195\175ve.c"]) PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644}
        PosixIO.closeFd fd
        fingerprintTree root Nothing
          `shouldReturn` Map.singleton "na\239ve.c" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

    it "fails on the name of a file that is no UTF-8, rather than take it for another" $
      withSystemTempDir "fingerprint" $ \dir -> do
        let root = TE.encodeUtf8 (Text.dropWhileEnd (== '/') (Text.pack (fromAbsDir dir)))
        fd <- PosixIO.openFd (SB.concat [root, "/a\255"]) PosixIO.WriteOnly PosixIO.defaultFileFlags {PosixIO.creat = Just 0o644}
        PosixIO.closeFd fd
        fingerprintTree root Nothing `shouldThrow` anyIOException
