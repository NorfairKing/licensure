{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Licensure.NoticeSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Notice
import Path
import Test.Syd

spec :: Spec
spec = do
  describe "noticeOf" $ do
    it "puts the copyright in place of the paragraph before what follows the copyright in the template, below the title" $
      noticeOf
        "<<beginOptional>>Title\n\n<<endOptional>> <<var;name=\"copyright\";original=\"Copyright <year> <owner>\";match=\".{0,5000}\">>\nPermission is <<var;name=\"x\";original=\"granted\";match=\".+\">> to all.\n"
        "Title\n\nCopyright <year> <owner>\n\nPermission  is granted to all.\nThe end.\n"
        "Copyright 2025 Jane Doe\nCopyright 2026 John Doe"
        `shouldBe` Right "Title\n\nCopyright 2025 Jane Doe\nCopyright 2026 John Doe\n\nPermission  is granted to all.\nThe end.\n"

    it "takes lines of spaces alone to be blank, and words spaced otherwise in the template to be the same, after every optional part of its heading" $
      noticeOf
        "<<beginOptional>>Title<<endOptional>><<beginOptional>>\n\n<<endOptional>> <<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\n  Permission   is granted.\n"
        "Title\n  \nCopyright one\n \nPermission is granted.\n"
        "Copyright 2025 Jane Doe"
        `shouldBe` Right "Title\n  \nCopyright 2025 Jane Doe\n\nPermission is granted.\n"

    it "replaces the whole paragraph before what follows the copyright, at the very top" $
      noticeOf
        "<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is granted.\n"
        "Copyright one\nCopyright two\nPermission is granted.\n"
        "Copyright 2025 Jane Doe"
        `shouldBe` Right "Copyright 2025 Jane Doe\n\nPermission is granted.\n"

    it "refuses a template without a copyright" $
      noticeOf "<<var;name=\"owner\";original=\"\";match=\".+\">>\nPermission is granted.\n" "Permission is granted.\n" "Copyright 2025 Jane Doe"
        `shouldBe` Left NoticeProblemNoCopyright

    it "refuses a template whose copyright comes after text that is not optional" $
      noticeOf "Terms\n\n<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is granted.\n" "Terms\n\nCopyright\n\nPermission is granted.\n" "Copyright 2025 Jane Doe"
        `shouldBe` Left NoticeProblemNotHeading

    it "refuses a template whose copyright comes after text that is not optional, after what is" $
      noticeOf "<<beginOptional>>Title<<endOptional>>Terms\n\n<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is granted.\n" "Title\nTerms\n\nCopyright\n\nPermission is granted.\n" "Copyright 2025 Jane Doe"
        `shouldBe` Left NoticeProblemNotHeading

    it "refuses a text that words anything the template leaves to its licensor otherwise than the template, outside what is optional" $
      noticeOf
        "<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is <<var;name=\"how\";original=\"granted\";match=\".+\">> by <<var;name=\"author\";original=\"THE AUTHOR\";match=\".+\">> to all<<beginOptional>> <<var;name=\"who\";original=\"you\";match=\".+\">><<endOptional>>.\n"
        "Copyright\n\nPermission is granted by ISC to all.\n"
        "Copyright 2025 Jane Doe"
        `shouldBe` Left NoticeProblemNotGeneric

    it "takes a text that words what the template leaves to its licensor as the template does, across lines" $
      noticeOf
        "<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is granted by <<var;name=\"author\";original=\"THE  AUTHOR\";match=\".+\">> to all<<beginOptional>> <<var;name=\"who\";original=\"you\";match=\".+\">><<endOptional>>.\n"
        "Copyright\n\nPermission is granted by THE\nAUTHOR to all.\n"
        "Copyright 2025 Jane Doe"
        `shouldBe` Right "Copyright 2025 Jane Doe\n\nPermission is granted by THE\nAUTHOR to all.\n"

    it "refuses a text without what follows the copyright in the template" $
      noticeOf "<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is granted.\n" "Copyright\n\nPermission is given.\n" "Copyright 2025 Jane Doe"
        `shouldBe` Left NoticeProblemNotFound

    it "refuses a text with nothing before what follows the copyright in the template" $
      noticeOf "<<var;name=\"copyright\";original=\"\";match=\".{0,5000}\">>\nPermission is granted.\n" "\nPermission is granted.\n" "Copyright 2025 Jane Doe"
        `shouldBe` Left NoticeProblemNotFound

    let spdxCase :: String -> Path Rel File -> Path Rel File -> Path Rel File -> Spec
        spdxCase license templateFile textFile noticeFile =
          it (unwords ["makes the notice of", license, "from what SPDX lists of it, or says why it cannot"]) $
            goldenTextFile (fromRelFile noticeFile) $ do
              template <- TE.decodeUtf8Lenient <$> SB.readFile (fromRelFile templateFile)
              text <- TE.decodeUtf8Lenient <$> SB.readFile (fromRelFile textFile)
              pure $ case noticeOfLicense (Text.pack license) template text "Copyright (c) 2025 Jane Doe" of
                Left problem -> Text.pack (renderNoticeProblem problem)
                Right notice -> notice
    spdxCase "MIT" [relfile|test_resources/notice/template/MIT.template.txt|] [relfile|test_resources/notice/text/MIT.txt|] [relfile|test_resources/notice/MIT.notice|]
    spdxCase "BSD-2-Clause" [relfile|test_resources/notice/template/BSD-2-Clause.template.txt|] [relfile|test_resources/notice/text/BSD-2-Clause.txt|] [relfile|test_resources/notice/BSD-2-Clause.notice|]
    spdxCase "BSD-3-Clause" [relfile|test_resources/notice/template/BSD-3-Clause.template.txt|] [relfile|test_resources/notice/text/BSD-3-Clause.txt|] [relfile|test_resources/notice/BSD-3-Clause.notice|]
    spdxCase "ISC" [relfile|test_resources/notice/template/ISC.template.txt|] [relfile|test_resources/notice/text/ISC.txt|] [relfile|test_resources/notice/ISC.notice|]
    spdxCase "0BSD" [relfile|test_resources/notice/template/0BSD.template.txt|] [relfile|test_resources/notice/text/0BSD.txt|] [relfile|test_resources/notice/0BSD.notice|]
    spdxCase "Apache-2.0" [relfile|test_resources/notice/template/Apache-2.0.template.txt|] [relfile|test_resources/notice/text/Apache-2.0.txt|] [relfile|test_resources/notice/Apache-2.0.notice|]
    spdxCase "LGPL-2.0-only" [relfile|test_resources/notice/template/LGPL-2.0-only.template.txt|] [relfile|test_resources/notice/text/LGPL-2.0-only.txt|] [relfile|test_resources/notice/LGPL-2.0-only.notice|]
    spdxCase "PostgreSQL" [relfile|test_resources/notice/template/PostgreSQL.template.txt|] [relfile|test_resources/notice/text/PostgreSQL.txt|] [relfile|test_resources/notice/PostgreSQL.notice|]
    spdxCase "NCSA" [relfile|test_resources/notice/template/NCSA.template.txt|] [relfile|test_resources/notice/text/NCSA.txt|] [relfile|test_resources/notice/NCSA.notice|]

  describe "renderNoticeProblem" $
    it "says what is wrong with each" $
      pureGoldenStringFile "test_resources/notice/problems.txt" $
        unlines (map renderNoticeProblem [NoticeProblemNoCopyright, NoticeProblemNotHeading, NoticeProblemNotGeneric, NoticeProblemNotFound, NoticeProblemNotListed])
