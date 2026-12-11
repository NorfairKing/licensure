{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.License.ObligationSpec (spec) where

import Autodocodec
import Control.Monad ((>=>))
import Licensure.Gen ()
import Licensure.License.Obligation
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Obligation

  describe "Obligation" $
    it "reads back any value it writes" $
      forAllValid $ \obligation ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec obligation) `shouldBe` Right (obligation :: Obligation)

  describe "parseObligation" $ do
    it "reads back every obligation renderObligation writes" $
      forAllValid $ \obligation ->
        parseObligation (renderObligation obligation) `shouldBe` Just obligation

    it "reads no obligation it does not know" $
      parseObligation "something-else" `shouldBe` Nothing

  describe "parseDeclarationName" $ do
    it "reads back the name of every obligation a declaration can meet" $
      forAllValid $ \obligation ->
        (declarationName obligation >>= parseDeclarationName) `shouldBe` (obligation <$ declarationName obligation)

    it "reads a name only as an obligation that is declared by it" $ do
      let names = ["advertisingAcknowledgement", "installationInformation", "modificationPermitted", "relinkable", "notice", "something-else"]
      map (parseDeclarationName >=> declarationName) names
        `shouldBe` [Just "advertisingAcknowledgement", Just "installationInformation", Just "modificationPermitted", Just "relinkable", Nothing, Nothing]
