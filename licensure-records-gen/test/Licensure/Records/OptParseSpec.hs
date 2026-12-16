{-# LANGUAGE TypeApplications #-}

module Licensure.Records.OptParseSpec (spec) where

import Licensure.Records.OptParse
import OptEnvConf.Test
import Test.Syd

spec :: Spec
spec = do
  settingsLintSpec @Instructions
  goldenSettingsReferenceDocumentationSpec @Instructions "test_resources/documentation.txt" "licensure-records"
