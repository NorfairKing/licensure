{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.Store.SourcePathSpec (spec) where

import Autodocodec
import Licensure.Store.Gen ()
import Licensure.Store.SourcePath
import Path (reldir, relfile)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @SourcePath

  describe "SourcePath" $ do
    it "is valid only where it stays inside its source" $
      map isValid [SourcePath "cbits/a.c", SourcePath "/etc/passwd", SourcePath "../a.c", SourcePath ""]
        `shouldBe` [True, False, False, False]

    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: SourcePath)

  describe "parseSourcePath" $ do
    it "takes a file, a directory and the root of a source as written" $
      map parseSourcePath ["cbits/a.c", "cbits/", "./", "a..b/c"]
        `shouldBe` [Right (SourcePath "cbits/a.c"), Right (SourcePath "cbits/"), Right (SourcePath "./"), Right (SourcePath "a..b/c")]

    it "refuses a path that is empty, absolute, or goes up out of the source" $
      map parseSourcePath ["", "/etc/passwd", "../other/a.c", "cbits/../../a.c", ".."]
        `shouldBe` [ Left "A path inside a source cannot be empty.",
                     Left "A path inside a source cannot be absolute: /etc/passwd",
                     Left "A path inside a source cannot go up out of it with ..: ../other/a.c",
                     Left "A path inside a source cannot go up out of it with ..: cbits/../../a.c",
                     Left "A path inside a source cannot go up out of it with ..: .."
                   ]

  describe "resolveInclude" $ do
    it "resolves a path beside the including source" $
      resolveInclude [reldir|cbits|] "sub/a.def" `shouldBe` Just [relfile|cbits/sub/a.def|]
    it "resolves a path beside a source at the root" $
      resolveInclude [reldir|./|] "a.h" `shouldBe` Just [relfile|a.h|]
    it "resolves . and .. inside the source" $
      resolveInclude [reldir|cbits/sub|] "./../../include/./a.h" `shouldBe` Just [relfile|include/a.h|]
    it "resolves nothing outside the source" $
      resolveInclude [reldir|cbits|] "../../a.h" `shouldBe` Nothing
    it "resolves nothing that is not a file" $
      resolveInclude [reldir|cbits|] ".." `shouldBe` Nothing
    it "resolves nothing at an absolute path" $
      resolveInclude [reldir|cbits|] "/usr/a.h" `shouldBe` Nothing
