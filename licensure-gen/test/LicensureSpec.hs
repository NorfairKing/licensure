{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module LicensureSpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import Data.Time.Calendar (fromGregorian)
import Licensure
import Licensure.Gen ()
import Licensure.TestUtils
import Path
import Path.IO (makeAbsolute)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Licenses
  genValidSpec @Part
  genValidSpec @Changes
  genValidSpec @ChangesDate
  genValidSpec @VendoredPart
  genValidSpec @Section

  describe "Licenses" $ do
    it "reads back what it writes" $
      forAllValid $ \licenses ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec licenses) `shouldBe` Right (licenses :: Licenses)

    -- [check:ref LicensesFormat]
    -- [check:tag GoldenLicensesJson]
    -- Mutation is off for the code that refers to this, because this
    -- writes a value with every field, and every value reads back as
    -- written.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "writes the example as it always has" $
      pureGoldenLazyByteStringFile "test_resources/licenses/example.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          (toJSONViaCodec exampleLicenses)

  describe "ChangesDate" $
    it "is valid only in a year of four digits" $
      map (\year -> isValid (ChangesDate (fromGregorian year 1 1))) [-1, 0, 9999, 10000]
        `shouldBe` [False, True, True, False]

  describe "licensesSection" $
    it "picks each section" $
      map (`licensesSection` exampleLicenses) [minBound .. maxBound]
        `shouldBe` [ licensesStatic exampleLicenses,
                     licensesDynamic exampleLicenses,
                     licensesShipped exampleLicenses,
                     licensesEmbedded exampleLicenses
                   ]

  describe "renderSection" $
    it "names each section for its URL" $
      map renderSection [minBound .. maxBound]
        `shouldBe` ["static", "dynamic", "shipped", "embedded"]

  describe "parseSection" $ do
    it "reads back what renderSection writes" $
      map (parseSection . renderSection) [minBound .. maxBound]
        `shouldBe` map Just [minBound .. maxBound]

    it "reads no other name" $
      parseSection "Static" `shouldBe` Nothing

  describe "renderReadLicensesError" $
    it "names the file it could not parse" $
      renderReadLicensesError (ReadLicensesErrorUnparseable [absfile|/licenses.json|] "an error")
        `shouldBe` "Could not parse the licenses in /licenses.json: an error"

  describe "readLicenses" $ do
    it "reads the example" $ do
      file <- makeAbsolute [relfile|test_resources/licenses/example.json|]
      readLicenses file `shouldReturn` Right exampleLicenses

    it "reads a file without parts" $ do
      file <- makeAbsolute [relfile|test_resources/licenses/empty.json|]
      readLicenses file `shouldReturn` Right (Licenses mempty mempty mempty mempty)

    let invalidDir = [reldir|test_resources/licenses-invalid|]
    let errorDir = [reldir|test_resources/licenses-invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          af <- makeAbsolute (invalidDir </> rf)
          result <- readLicenses af
          case result of
            Left (ReadLicensesErrorUnparseable erroredFile err) -> do
              erroredFile `shouldBe` af
              pure err
            Right licenses -> expectationFailure (unwords ["Expected a failure, but read:", show licenses])
