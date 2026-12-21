{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Store.LinkSpec (spec) where

import Control.Exception (try)
import qualified Data.ByteString as SB
import GHC.IO.Exception (IOErrorType (PermissionDenied))
import Licensure.Store.Link
import Path
import Path.IO (createFileLink, getPermissions, setOwnerReadable, setPermissions)
import System.IO.Error (ioeGetErrorType)
import Test.Syd
import Test.Syd.Path

spec :: Spec
spec =
  describe "forgivingUnresolved" $
    tempDirSpec "licensure-link" $ do
      it "reads a file, and what a link to a file leads to" $ \tmp -> do
        let file = tmp </> [relfile|COPYING|]
        let link = tmp </> [relfile|LICENSE|]
        SB.writeFile (fromAbsFile file) "copying"
        createFileLink [relfile|COPYING|] link
        contents <- mapM (forgivingUnresolved . SB.readFile . fromAbsFile) [file, link]
        contents `shouldBe` [Just "copying", Just "copying"]

      it "reads nothing of a link to nothing, nor of a link that loops" $ \tmp -> do
        let dangling = tmp </> [relfile|dangling|]
        let self = tmp </> [relfile|self|]
        createFileLink [relfile|nowhere|] dangling
        createFileLink [relfile|self|] self
        contents <- mapM (forgivingUnresolved . SB.readFile . fromAbsFile) [dangling, self]
        contents `shouldBe` [Nothing, Nothing]

      it "fails as reading fails otherwise, such as on a file it may not read" $ \tmp -> do
        let file = tmp </> [relfile|COPYING|]
        SB.writeFile (fromAbsFile file) "copying"
        getPermissions file >>= setPermissions file . setOwnerReadable False
        result <- try (forgivingUnresolved (SB.readFile (fromAbsFile file)))
        getPermissions file >>= setPermissions file . setOwnerReadable True
        case result of
          Left err -> ioeGetErrorType err `shouldBe` PermissionDenied
          Right _ -> expectationFailure "Expected reading to fail, but it did not."
