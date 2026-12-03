{-# LANGUAGE TypeApplications #-}

module Licensure.OptParseSpec (spec) where

import Licensure.OptParse
import OptEnvConf.Test
import Test.Syd

spec :: Spec
spec = do
  settingsLintSpec @Instructions
  goldenSettingsReferenceDocumentationSpec @Instructions "test_resources/documentation.txt" "licensure"
