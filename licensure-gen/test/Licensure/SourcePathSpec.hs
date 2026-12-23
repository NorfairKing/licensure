{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.SourcePathSpec (spec) where

import Autodocodec
import Licensure.Gen ()
import Licensure.Manifest (CSources)
import Licensure.SourcePath
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ChangedPath

  describe "parseSourcePath" $
    it "is what the manifest reads a path inside a source with" $
      eitherDecodeJSONViaCodec @CSources "{\"own\":[\"../a.c\"]}"
        `shouldBe` Left "Error in $.own[0]: A path inside a source cannot go up out of it with ..: ../a.c"

  describe "ChangedPath" $ do
    it "is valid only where its path stays inside its source or output, and the name of an output holds no slash" $
      map
        isValid
        [ ChangedPathInSource (SourcePath "src/a.c"),
          ChangedPathInSource (SourcePath "/etc/passwd"),
          ChangedPathInstalled "out" (Just (SourcePath "bin/hello")),
          ChangedPathInstalled "out" (Just (SourcePath "../etc/passwd")),
          ChangedPathInstalled "bin" Nothing,
          ChangedPathInstalled "out/bin" Nothing
        ]
        `shouldBe` [True, False, True, False, True, False]

    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: ChangedPath)

  describe "parseChangedPath" $ do
    it "takes a file a package installs by its output, and any other by its path inside the source" $
      map parseChangedPath ["src/a.c", "$out/bin/hello", "$bin"]
        `shouldBe` [ Right (ChangedPathInSource (SourcePath "src/a.c")),
                     Right (ChangedPathInstalled "out" (Just (SourcePath "bin/hello"))),
                     Right (ChangedPathInstalled "bin" Nothing)
                   ]

    it "refuses a file outside the source or the output" $
      map parseChangedPath ["/etc/passwd", "$out/../etc/passwd"]
        `shouldBe` [ Left "A path inside a source cannot be absolute: /etc/passwd",
                     Left "A path inside a source cannot go up out of it with ..: ../etc/passwd"
                   ]

  describe "renderChangedPath" $
    it "writes a file as a record of changes names it" $
      map renderChangedPath [ChangedPathInSource (SourcePath "src/a.c"), ChangedPathInstalled "out" (Just (SourcePath "bin/hello")), ChangedPathInstalled "bin" Nothing]
        `shouldBe` ["src/a.c", "$out/bin/hello", "$bin"]
