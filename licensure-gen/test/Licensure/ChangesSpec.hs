{-# LANGUAGE TypeApplications #-}

module Licensure.ChangesSpec (spec) where

import Autodocodec
import Licensure.Changes
import Licensure.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @ChangesRecord

  describe "ChangesRecord" $
    it "reads back any value it writes" $
      forAllValid $ \record ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec record) `shouldBe` Right (record :: ChangesRecord)
