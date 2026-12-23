{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.Records.SourceRootSpec (spec) where

import Licensure.Records.SourceRoot
import Path
import Test.Syd

spec :: Spec
spec = do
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

  describe "sourceTop" $ do
    it "takes the source root to be the top of the source where the build builds the directory unpacking created, or one a hook renamed" $
      [ sourceTop "source" "source" [absdir|/build/source|],
        sourceTop "source" "./source/" [absdir|/build/source|],
        sourceTop "tool" "source" [absdir|/build/source|],
        sourceTop "" "." [absdir|/build|]
      ]
        `shouldBe` [[absdir|/build/source|], [absdir|/build/source|], [absdir|/build/source|], [absdir|/build|]]

    it "finds the top of the source above a source root that its sourceRoot, or a hook after unpacking, puts inside it" $
      [ sourceTop "source/sub" "source/sub" [absdir|/build/source/sub|],
        sourceTop "source" "source/sub/deeper" [absdir|/build/source/sub/deeper|],
        sourceTop "" "sub" [absdir|/build/sub|],
        sourceTop "." "./sub/deeper/" [absdir|/build/sub/deeper|]
      ]
        `shouldBe` [[absdir|/build/source|], [absdir|/build/source|], [absdir|/build|], [absdir|/build|]]

    it "takes the source root to be the top of the source where the build's sourceRoot tells nothing of where that is, being absolute or going up" $
      [ sourceTop "source" "/build/source/sub" [absdir|/build/source/sub|],
        sourceTop "source" "source/sub/.." [absdir|/build/source|]
      ]
        `shouldBe` [[absdir|/build/source/sub|], [absdir|/build/source|]]
