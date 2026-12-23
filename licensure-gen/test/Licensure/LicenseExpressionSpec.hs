{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.LicenseExpressionSpec (spec) where

import Autodocodec
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Licensure
import Licensure.Gen ()
import Licensure.Manifest (spdxPackageLicenses)
import Licensure.Obligations
import Path
import Test.QuickCheck (forAll)
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @(Expression LicenseName)

  let leaf :: LicenseName -> Expression LicenseName
      leaf = ExpressionLeaf
  let mit = leaf LicenseNameMIT
  let apache = leaf LicenseNameApache2

  describe "expressionCodec" $ do
    let invalidDir = [reldir|test_resources/expression-codec/invalid|]
    let errorDir = [reldir|test_resources/expression-codec/invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["refuses obligations whose expression is", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
            Right parsed -> expectationFailure (unwords ["Expected a failure, but read:", show (parsed :: Obligations)])

  describe "alternatives" $ do
    it "leaves one choice of a license" $
      alternatives mit `shouldBe` [LicenseNameMIT] :| []

    it "leaves a choice of each of an OR's operands, in order" $
      alternatives (ExpressionOr mit (apache :| [leaf LicenseNameCC0]))
        `shouldBe` [LicenseNameMIT] :| [[LicenseNameApache2], [LicenseNameCC0]]

    it "leaves every combination of the choices an AND's operands leave" $
      alternatives (ExpressionAnd (ExpressionOr mit (apache :| [])) (ExpressionOr (leaf LicenseNameISC) (leaf LicenseNameCC0 :| []) :| [leaf LicenseNameZlib]))
        `shouldBe` [LicenseNameMIT, LicenseNameISC, LicenseNameZlib]
          :| [ [LicenseNameMIT, LicenseNameCC0, LicenseNameZlib],
               [LicenseNameApache2, LicenseNameISC, LicenseNameZlib],
               [LicenseNameApache2, LicenseNameCC0, LicenseNameZlib]
             ]

  describe "alternativesOfAll" $ do
    it "leaves one choice of no licenses of nothing" $
      alternativesOfAll ([] :: [Expression LicenseName]) `shouldBe` [] :| []

    it "leaves every combination of the choices each leaves" $
      alternativesOfAll [mit, ExpressionOr apache (leaf LicenseNameCC0 :| [])]
        `shouldBe` [LicenseNameMIT, LicenseNameApache2] :| [[LicenseNameMIT, LicenseNameCC0]]

  describe "allOf" $ do
    it "is nothing of nothing" $
      allOf ([] :: [Expression LicenseName]) `shouldBe` Nothing

    it "is the one expression of one" $
      allOf [mit] `shouldBe` Just mit

    it "joins several with AND" $
      allOf [mit, apache, leaf LicenseNameCC0] `shouldBe` Just (ExpressionAnd mit (apache :| [leaf LicenseNameCC0]))

  describe "mapLeaves" $
    it "maps every leaf, and keeps the operators" $
      mapLeaves (const LicenseNameCC0) (ExpressionAnd mit (ExpressionOr apache (mit :| []) :| []))
        `shouldBe` ExpressionAnd (leaf LicenseNameCC0) (ExpressionOr (leaf LicenseNameCC0) (leaf LicenseNameCC0 :| []) :| [])

  describe "expressionLeaves" $
    it "lists every leaf in order" $
      expressionLeaves (ExpressionAnd mit (ExpressionOr apache (leaf LicenseNameCC0 :| []) :| []))
        `shouldBe` [LicenseNameMIT, LicenseNameApache2, LicenseNameCC0]

  describe "renderExpression" $
    it "puts every operand that is itself joined in parentheses" $
      renderExpression renderLicenseName (ExpressionOr (ExpressionAnd mit (apache :| [])) (leaf LicenseNameCC0 :| []))
        `shouldBe` "(MIT AND Apache-2.0) OR CC0-1.0"

  describe "spdxPackageLicenses" $ do
    it "takes one that is none, but ends in an exception it knows, to be a valid license" $
      shouldBeValid (spdxPackageLicenses "MIT AND (Foo WITH LLVM-exception")

    it "takes any text to be valid licenses" $
      forAllValid $ \text ->
        shouldBeValid (spdxPackageLicenses text)

    -- [check:tag GoldenLicenseExpressions] Mutation is off for the code that
    -- refers to this, because this covers every case of it: every token,
    -- every way operands join, nest and fail to, and a license with an
    -- exception or not.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "reads every kind of expression, or the reason it is none, and takes one that is none to be a license licensure does not know" $
      pureGoldenStringFile "test_resources/license-expressions.txt" $
        unlines
          [ concat [show input, ": ", show (parseLicenseExpression input), ", so ", show (spdxPackageLicenses input)]
          | input <-
              [ "",
                "MIT",
                " MIT\t\n",
                "GPL-2.0+",
                "Some.License:1_0",
                "LicenseRef-Some-Notice",
                "GPL-2.0-or-later WITH GCC-exception-2.0",
                "GPL-2.0-or-later WITH Classpath-exception-2.0",
                "MIT OR Apache-2.0",
                "MIT/Apache-2.0",
                "MIT AND ISC",
                "MIT AND ISC AND 0BSD",
                "MIT OR ISC OR 0BSD",
                "MIT AND ISC OR 0BSD",
                "MIT OR ISC AND 0BSD",
                "(MIT OR ISC) AND 0BSD",
                "((MIT))",
                "Apache-2.0 WITH LLVM-exception OR MIT",
                "MIT WITH",
                "WITH MIT",
                "MIT OR",
                "OR MIT",
                "AND",
                "MIT AND",
                "(MIT",
                "MIT)",
                "()",
                "(MIT OR)",
                "MIT ISC",
                "MIT $",
                "$",
                "MIT,ISC",
                "mit or isc",
                "MIT AND (Foo WITH LLVM-exception"
              ]
          ]

  describe "parseLicenseExpression" $ do
    -- Leaves that each spell as one SPDX identifier, with an exception or not.
    let knownOnly :: Expression LicenseName -> Expression LicenseName
        knownOnly = mapLeaves (\license -> if license `elem` knownLicenseNames then license else LicenseNameMIT)
    it "reads back every expression of known licenses renderExpression writes" $
      forAll (knownOnly <$> genValid) $ \expression ->
        parseLicenseExpression (renderExpression renderLicenseName expression) `shouldBe` Right expression

    it "reads a license" $
      parseLicenseExpression "MIT" `shouldBe` Right mit

    it "reads a license it does not know as an other one" $
      parseLicenseExpression "LicenseRef-Unknown" `shouldBe` Right (leaf (LicenseNameOther "LicenseRef-Unknown"))

    it "reads a license with an exception as one license" $
      parseLicenseExpression "Apache-2.0 WITH LLVM-exception OR MIT"
        `shouldBe` Right (ExpressionOr (leaf (LicenseNameWith LicenseNameApache2 ExceptionNameLLVM)) (mit :| []))

    it "binds AND tighter than OR" $
      parseLicenseExpression "MIT AND ISC OR Apache-2.0 AND CC0-1.0"
        `shouldBe` Right (ExpressionOr (ExpressionAnd mit (leaf LicenseNameISC :| [])) (ExpressionAnd apache (leaf LicenseNameCC0 :| []) :| []))

    it "reads a run of one operator as one operation" $
      parseLicenseExpression "MIT OR Apache-2.0 OR CC0-1.0"
        `shouldBe` Right (ExpressionOr mit (apache :| [leaf LicenseNameCC0]))

    it "reads parentheses" $
      parseLicenseExpression "(MIT OR Apache-2.0) AND Unicode-DFS-2016"
        `shouldBe` Right (ExpressionAnd (ExpressionOr mit (apache :| [])) (leaf LicenseNameUnicodeDFS2016 :| []))

    it "reads a slash as OR, as Cargo once did, with or without spaces" $
      parseLicenseExpression "MIT/Apache-2.0 / CC0-1.0"
        `shouldBe` Right (ExpressionOr mit (apache :| [leaf LicenseNameCC0]))

    it "reads tabs and newlines as spaces" $
      parseLicenseExpression "MIT\tOR\nApache-2.0" `shouldBe` Right (ExpressionOr mit (apache :| []))

    it "refuses what is not a license expression" $
      map parseLicenseExpression ["", "MIT OR", "(MIT", "MIT)", "MIT %", "OR MIT", "(MIT OR Apache-2.0"]
        `shouldBe` [ Left LicenseExpressionErrorMissingLicense,
                     Left LicenseExpressionErrorMissingLicense,
                     Left LicenseExpressionErrorUnclosed,
                     Left LicenseExpressionErrorTrailing,
                     Left (LicenseExpressionErrorCharacter '%'),
                     Left LicenseExpressionErrorMissingLicense,
                     Left LicenseExpressionErrorUnclosed
                   ]
