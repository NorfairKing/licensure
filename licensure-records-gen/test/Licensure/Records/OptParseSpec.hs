{-# LANGUAGE TypeApplications #-}

module Licensure.Records.OptParseSpec (spec) where

import Licensure.Records.OptParse
import OptEnvConf.Test
import Test.Syd

spec :: Spec
spec = do
  settingsLintSpec @Instructions
  -- [check:tag GoldenRecordsDocumentation]
  -- Mutation is off for the code that refers to this, because this
  -- documents every option it parses.
  -- Keep it covering every case when that code changes, or turn mutation
  -- back on there.
  goldenSettingsReferenceDocumentationSpec @Instructions "test_resources/documentation.txt" "licensure-records"
