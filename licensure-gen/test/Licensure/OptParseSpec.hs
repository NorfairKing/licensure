{-# LANGUAGE TypeApplications #-}

module Licensure.OptParseSpec (spec) where

import Licensure.OptParse
import OptEnvConf.Test
import Test.Syd

spec :: Spec
spec = do
  settingsLintSpec @Instructions
  -- [check:tag GoldenDocumentation]
  -- Mutation is off for the code that refers to this, because this
  -- documents every option it parses.
  -- Keep it covering every case when that code changes, or turn mutation
  -- back on there.
  goldenSettingsReferenceDocumentationSpec @Instructions "test_resources/documentation.txt" "licensure"
