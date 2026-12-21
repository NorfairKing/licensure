{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.NameSpec (spec) where

import Autodocodec
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Licensure.Gen ()
import Licensure.Name
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @PartName
  genValidSpec @Version
  genValidSpec @PackageKey
  genValidSpec @ActName
  genValidSpec @AudienceName

  describe "PartName" $
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: PartName)

  describe "Version" $
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: Version)

  describe "PackageKey" $
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: PackageKey)

  describe "ActName" $
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: ActName)

  describe "AudienceName" $
    it "reads back any value it writes" $
      forAllValid $ \value ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec value) `shouldBe` Right (value :: AudienceName)

  describe "textKeysCodec" $ do
    it "writes each key as the text it wraps" $
      toJSONVia (textKeysCodec AudienceName unAudienceName codec) (Map.fromList [("customers", True), ("donors", False)] :: Map AudienceName Bool)
        `shouldBe` JSON.object ["customers" JSON..= True, "donors" JSON..= False]

    it "reads back any map it writes" $
      forAllValid $ \value ->
        let keyed = textKeysCodec PartName unPartName codec
         in JSON.parseEither (parseJSONVia keyed) (toJSONVia keyed value)
              `shouldBe` Right (value :: Map PartName Bool)
