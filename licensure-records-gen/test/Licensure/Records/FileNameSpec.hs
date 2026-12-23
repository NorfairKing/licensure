{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.FileNameSpec (spec) where

import Licensure.Records.FileName
import Path
import Test.Syd

spec :: Spec
spec = do
  describe "dirText" $
    it "is the path of a directory without the slash after it" $
      (dirText [absdir|/nix/store/|], dirText [reldir|a/b/|])
        `shouldBe` ("/nix/store", "a/b")

  describe "nameOf" $ do
    it "takes the name of a file as the UTF-8 it is" $
      nameOf "na\195\175ve.c" `shouldReturn` "na\239ve.c"

    it "fails on a name that is not valid UTF-8, saying so" $
      nameOf "a\255"
        `shouldThrow` (== userError "licensure-records: the name of \"a\\255\" is not valid UTF-8, which a record of changes cannot name.")
