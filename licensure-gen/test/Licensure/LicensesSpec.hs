{-# LANGUAGE OverloadedStrings #-}

module Licensure.LicensesSpec (spec) where

import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Licensure
import Licensure.Gen ()
import Licensure.License
import Licensure.Licenses
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  let policy =
        Policy
          { policyAudiences = Map.singleton "recipients" recipients,
            policyDeclared = noDeclarations,
            policyLicenseTerms = Map.empty
          }

  describe "licenseFor" $ do
    it "knows every license it knows the name of, by that name" $
      map (fmap licenseName . licenseFor) knownLicenseNames `shouldBe` map Just knownLicenseNames

    it "knows no license by another name" $
      fmap licenseName (licenseFor (LicenseNameOther "Some-License")) `shouldBe` Nothing

    it "permits every act of what every license it knows covers, which are all free" $
      forAllValid $ \activity ->
        [name | name <- knownLicenseNames, Just license <- [licenseFor name], TermsForbidden _ <- [evaluate license activity]]
          `shouldBe` []

    it "knows what every license obliges us to towards every kind of audience, and where it says so" $
      pureGoldenStringFile "test_resources/license-obligations.txt" $
        unlines
          [ unwords
              [ concat [Text.unpack (renderLicenseName name), ","],
                concat [Text.unpack (renderSection use), ","],
                concat [modifiedName, ","],
                concat [audienceName, ":"],
                case evaluate (licenseUnder policy name) (activityOf use partModified audience) of
                  TermsForbidden acts -> unwords ["forbids", List.intercalate ", " (map (Text.unpack . renderAct) (NE.toList acts))]
                  TermsPermitted [] -> "nothing"
                  TermsPermitted activations ->
                    unwords
                      [ concat [Text.unpack (renderObligation (activationObligation activation)), " (", Text.unpack (activationCitation activation), ")"]
                      | activation <- activations
                      ]
              ]
          | name <- knownLicenseNames ++ [LicenseNameOther "Some-License"],
            use <- [minBound .. maxBound],
            (modifiedName, partModified) <- [("unmodified", ModifiedUnpatched), ("modified", ModifiedPatched)],
            (audienceName, audience) <-
              [ ("receiving", recipients),
                ( "receiving in an advertised consumer product",
                  recipients
                    { audienceAdvertising = AdvertisingDone,
                      audienceUserProduct = UserProductIncluded
                    }
                ),
                ( "over a network",
                  recipients
                    { audienceBinaries = BinariesWithheld,
                      audienceNetwork = NetworkInteraction
                    }
                ),
                ("neither", recipients {audienceBinaries = BinariesWithheld})
              ]
          ]

    it "owes an audience that neither receives nor uses a part nothing for it" $
      forAllValid $ \use ->
        forAllValid $ \partModified ->
          [ (name, activations)
          | name <- knownLicenseNames,
            Just license <- [licenseFor name],
            TermsPermitted activations@(_ : _) <- [evaluate license (activityOf use partModified recipients {audienceBinaries = BinariesWithheld})]
          ]
            `shouldBe` []

    it "owes the acknowledgement of a license with an advertising clause to an audience it is advertised to, whether or not it receives it" $
      forAllValid $ \use ->
        evaluate
          (licenseUnder policy LicenseNameBSD4Clause)
          ( activityOf
              use
              ModifiedUnpatched
              ( recipients
                  { audienceBinaries = BinariesWithheld,
                    audienceAdvertising = AdvertisingDone
                  }
              )
          )
          `shouldBe` TermsPermitted [Activation LicenseNameBSD4Clause "condition 3" ObligationAdvertisingAcknowledgement]

    it "asks that what is embedded under the LGPL can be relinked, as what is compiled in" $
      evaluate (licenseUnder policy LicenseNameLGPL21Only) (activityOf SectionEmbedded ModifiedUnpatched recipients)
        `shouldBe` TermsPermitted
          [ Activation LicenseNameLGPL21Only "§1" ObligationNotice,
            Activation LicenseNameLGPL21Only "§4" ObligationSource,
            Activation LicenseNameLGPL21Only "§6(a)" ObligationRelinkable,
            Activation LicenseNameLGPL21Only "§6" ObligationModificationPermitted
          ]

    it "owes those who use a modified program under the AGPL over a network its source, though it is only shipped" $
      evaluate
        (licenseUnder policy LicenseNameAGPL3Only)
        ( activityOf
            SectionShipped
            ModifiedPatched
            ( recipients
                { audienceBinaries = BinariesWithheld,
                  audienceNetwork = NetworkInteraction
                }
            )
        )
        `shouldBe` TermsPermitted [Activation LicenseNameAGPL3Only "§13" ObligationNetworkSource]

    it "waives what Apache 2.0 asks of what LLVM's exception covers only for what is compiled in" $ do
      evaluate (licenseUnder policy LicenseNameApache2WithLLVMException) (activityOf SectionStatic ModifiedPatched recipients) `shouldBe` TermsPermitted []
      evaluate (licenseUnder policy LicenseNameApache2WithLLVMException) (activityOf SectionDynamic ModifiedPatched recipients)
        `shouldBe` TermsPermitted
          [ Activation LicenseNameApache2WithLLVMException "§4(a) and §4(d)" ObligationNotice,
            Activation LicenseNameApache2WithLLVMException "§4(b)" ObligationChangesStated
          ]

    it "combines code under every license into a whole under that same license" $
      forAllValid $ \name ->
        combinesInto policy name name `shouldBe` True

    it "names only licenses it knows as versions, or as wholes to combine into" $
      [ (name, other)
      | name <- knownLicenseNames,
        Just license <- [licenseFor name],
        other <-
          licenseVersions license
            ++ case licenseCombinesInto license of
              CombinesIntoAny -> []
              CombinesIntoOnly targets -> targets,
        Nothing <- [licenseFor other]
      ]
        `shouldBe` []

  describe "licenseUnder" $ do
    it "permits nothing of what a license nobody read covers" $
      forAllValid $ \activity ->
        evaluate (licenseUnder policy (LicenseNameOther "Some-License")) activity `shouldBe` TermsForbidden (activityActs activity)

    it "takes a license the policy declares to ask its notice as permitting everything, for its notice" $
      evaluate
        (licenseUnder policy {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")} (LicenseNameOther "LicenseRef-Notice"))
        (activityOf SectionStatic ModifiedPatched recipients)
        `shouldBe` TermsPermitted [Activation (LicenseNameOther "LicenseRef-Notice") "the policy" ObligationNotice]

    it "takes what licensure knows of a license over what the policy declares of it" $
      licenseUnder policy {policyLicenseTerms = Map.singleton "GPL-3.0-only" (LicenseTerms AsksNothing "Wrong.")} LicenseNameGPL3Only
        `shouldBe` licenseUnder policy LicenseNameGPL3Only

  describe "combinesInto" $ do
    it "combines what a license the policy declares covers into anything" $
      combinesInto policy {policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept.")} (LicenseNameOther "LicenseRef-Notice") LicenseNameGPL2Only
        `shouldBe` True

    it "combines what a license nobody read covers into nothing but itself" $
      map (combinesInto policy (LicenseNameOther "Some-License")) [LicenseNameGPL2Only, LicenseNameMIT, LicenseNameOther "Some-License"]
        `shouldBe` [False, False, True]

    it "combines code under an or-later license into whatever a later version of it combines into" $
      map (combinesInto policy LicenseNameLGPL21OrLater) [LicenseNameAGPL3Only, LicenseNameLGPL3Only]
        `shouldBe` [True, True]

    it "combines code under the GPL 2 or later into a whole under the GPL 1 or later, which may be offered under the GPL 2" $
      combinesInto policy LicenseNameGPL2OrLater LicenseNameGPL1OrLater `shouldBe` True
