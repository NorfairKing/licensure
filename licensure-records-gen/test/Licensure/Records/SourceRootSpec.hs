{-# LANGUAGE OverloadedStrings #-}

module Licensure.Records.SourceRootSpec (spec) where

import qualified Data.Map.Strict as Map
import Licensure.Records.SourceRoot
import Test.Syd

spec :: Spec
spec = do
  describe "rootChange" $ do
    it "takes the source root to be the one unpacking left where the build's is that one, however it is spelt" $
      map (uncurry rootChange) [("source", "source"), ("source", "./source/"), ("/build/abs", "/build/abs"), ("", ".")]
        `shouldBe` [RootChangeSame, RootChangeSame, RootChangeSame, RootChangeSame]

    it "finds the directory inside the one unpacking left that a hook after unpacking moves the source root to" $
      map (uncurry rootChange) [("source", "source/sub"), ("source", "source/sub/deeper/"), ("", "./sub")]
        `shouldBe` [RootChangeInside "sub", RootChangeInside "sub/deeper", RootChangeInside "sub"]

    it "compares the source roots as they are where the build's is not inside the one unpacking left" $
      map (uncurry rootChange) [("tool", "source"), ("source/sub", "source"), ("source", "/build/source/sub"), ("/build/source", "/build/source/sub")]
        `shouldBe` [RootChangeElsewhere, RootChangeElsewhere, RootChangeElsewhere, RootChangeElsewhere]

  describe "sourceSubdir" $ do
    it "finds no directory inside the source where the build builds the directory unpacking created" $
      map (uncurry sourceSubdir) [("source", "source"), ("tool", "source"), ("", ""), ("", ".")]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing]

    it "finds the directory inside the source below the one unpacking created that the build builds" $
      map (uncurry sourceSubdir) [("source", "source/sub"), ("source/sub", "source/sub"), ("source", "./source/sub/deeper/"), ("/build/source", "source/sub")]
        `shouldBe` [Just "sub", Just "sub", Just "sub/deeper", Just "sub"]

    it "takes the whole of the build's source root to be inside the source where unpacking left the source where it ran" $
      map (uncurry sourceSubdir) [("", "sub"), (".", "./sub/deeper")]
        `shouldBe` [Just "sub", Just "sub/deeper"]

    it "finds nothing where the build's source root is not a relative path" $
      sourceSubdir "source" "/build/source/sub" `shouldBe` Nothing

  describe "insideDirectory" $
    it "keeps what is said of the files inside a directory, by their paths inside it, and nothing else" $
      insideDirectory "sub" (Map.fromList [("sub/a.c", "1"), ("sub/deeper/b.c", "2"), ("subway/c.c", "3"), ("sub", "4"), ("d.c", "5")])
        `shouldBe` Map.fromList [("a.c", "1" :: String), ("deeper/b.c", "2")]
