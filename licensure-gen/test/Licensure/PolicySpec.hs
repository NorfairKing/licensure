{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.PolicySpec (spec) where

import Autodocodec
import qualified Data.Aeson.Encode.Pretty as JSON
import qualified Data.Map.Strict as Map
import Licensure.Gen ()
import Licensure.License.Obligation (Attested (..), Obligation (..), OfProgram (..), Shown (..))
import Licensure.Policy
import Licensure.TestUtils
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Policy
  genValidSpec @Audience
  genValidSpec @Binaries
  genValidSpec @OwnSource
  genValidSpec @Network
  genValidSpec @Advertising
  genValidSpec @UserProduct
  genValidSpec @Commercial
  genValidSpec @LicenseTerms
  genValidSpec @Asks

  describe "Policy" $ do
    it "reads back any value it writes" $
      forAllValid $ \policy ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec policy) `shouldBe` Right (policy :: Policy)

    it "is invalid without an audience" $
      isValid (Policy Map.empty Map.empty Map.empty Map.empty) `shouldBe` False

    it "is read only with an audience" $
      case eitherDecodeJSONViaCodec "{\"audiences\":{}}" of
        Left _ -> pure ()
        Right policy -> expectationFailure (unwords ["Expected a failure, but read:", show (policy :: Policy)])

    it "is read only with audiences that receive, use or are advertised something, which a misspelling leaves none of" $
      case eitherDecodeJSONViaCodec "{\"audiences\":{\"customers\":{\"binary\":true}}}" of
        Left _ -> pure ()
        Right policy -> expectationFailure (unwords ["Expected a failure, but read:", show (policy :: Policy)])

    it "refuses a declaration of what no obligation needs, which a misspelling makes" $
      case eitherDecodeJSONViaCodec "{\"audiences\":{\"users\":{\"network\":true}},\"declared\":{\"relinkabel\":\"We give them its object files.\"}}" of
        Left err -> err `shouldBe` "Error in $.declared: policy.declared.relinkabel: it names no obligation that a declaration can meet."
        Right policy -> expectationFailure (unwords ["Expected a failure, but read:", show (policy :: Policy)])

    it "is invalid with an audience that is owed nothing" $
      isValid
        Policy
          { policyAudiences = Map.singleton "nobody" recipients {audienceBinaries = BinariesWithheld},
            policyDeclared = Map.empty,
            policyLicenseTerms = Map.empty,
            policyDeclaredOfOthers = Map.empty
          }
        `shouldBe` False

    it "is invalid with a declaration of what no declaration can meet" $
      isValid
        Policy
          { policyAudiences = Map.singleton "recipients" recipients,
            policyDeclared = Map.singleton (ObligationShown ShownNotice) "We show it.",
            policyLicenseTerms = Map.empty,
            policyDeclaredOfOthers = Map.empty
          }
        `shouldBe` False

    it "is valid with a declaration of every program of others only of what a declaration about a program can meet" $
      [ isValid
          Policy
            { policyAudiences = Map.singleton "recipients" recipients,
              policyDeclared = Map.empty,
              policyLicenseTerms = Map.empty,
              policyDeclaredOfOthers = Map.singleton ofProgram "We do."
            }
      | ofProgram <- [OfProgramRelinkable, OfProgramReplaceable]
      ]
        `shouldBe` [True, False]

    it "reads what it declares of every program of others, and refuses there what is about how we distribute, or no obligation of a program" $
      map
        (\input -> fmap (\policy -> policy :: Policy) (eitherDecodeJSONViaCodec input))
        [ "{\"audiences\":{\"users\":{\"binaries\":true}},\"declaredOfOthers\":{\"runtimeNotices\":\"None shows any.\"}}",
          "{\"audiences\":{\"users\":{\"binaries\":true}},\"declaredOfOthers\":{\"buildScripts\":\"We publish them.\"}}",
          "{\"audiences\":{\"users\":{\"binaries\":true}},\"declaredOfOthers\":{\"source\":\"It comes along.\"}}"
        ]
        `shouldBe` [ Right
                       Policy
                         { policyAudiences = Map.singleton "users" recipients,
                           policyDeclared = Map.empty,
                           policyLicenseTerms = Map.empty,
                           policyDeclaredOfOthers = Map.singleton OfProgramRuntimeNotices "None shows any."
                         },
                     Left "Error in $.declaredOfOthers: declared.buildScripts: it is about how we distribute what we do, whichever program it is part of, so declare it under policy.declared.",
                     Left "Error in $.declaredOfOthers: declared.source: it names no obligation of a program that a declaration can meet."
                   ]

    it "reads an audience that is only advertised to" $
      eitherDecodeJSONViaCodec "{\"audiences\":{\"readers\":{\"advertising\":true}}}"
        `shouldBe` Right
          ( Policy
              { policyAudiences =
                  Map.singleton
                    "readers"
                    recipients
                      { audienceBinaries = BinariesWithheld,
                        audienceAdvertising = AdvertisingDone
                      },
                policyDeclared = Map.empty,
                policyLicenseTerms = Map.empty,
                policyDeclaredOfOthers = Map.empty
              }
          )

    it "reads what an audience says it does not receive or do as such" $
      eitherDecodeJSONViaCodec "{\"audiences\":{\"users\":{\"binaries\":false,\"ourSource\":false,\"network\":true,\"advertising\":false,\"userProduct\":false,\"commercial\":false}}}"
        `shouldBe` Right
          ( Policy
              { policyAudiences =
                  Map.singleton
                    "users"
                    Audience
                      { audienceBinaries = BinariesWithheld,
                        audienceOwnSource = OwnSourceWithheld,
                        audienceNetwork = NetworkInteraction,
                        audienceAdvertising = AdvertisingNone,
                        audienceUserProduct = UserProductNone,
                        audienceCommercial = CommercialNone
                      },
                policyDeclared = Map.empty,
                policyLicenseTerms = Map.empty,
                policyDeclaredOfOthers = Map.empty
              }
          )

    it "reads that an audience receives binaries, our source, a consumer product and advertising" $
      eitherDecodeJSONViaCodec "{\"audiences\":{\"buyers\":{\"binaries\":true,\"ourSource\":true,\"network\":false,\"advertising\":true,\"userProduct\":true}}}"
        `shouldBe` Right
          ( Policy
              { policyAudiences =
                  Map.singleton
                    "buyers"
                    recipients
                      { audienceOwnSource = OwnSourceReceived,
                        audienceAdvertising = AdvertisingDone,
                        audienceUserProduct = UserProductIncluded
                      },
                policyDeclared = Map.empty,
                policyLicenseTerms = Map.empty,
                policyDeclaredOfOthers = Map.empty
              }
          )

    it "reads what an audience leaves out as what it does not receive or do" $
      eitherDecodeJSONViaCodec "{\"audiences\":{\"users\":{\"network\":true}}}"
        `shouldBe` Right
          ( Policy
              { policyAudiences =
                  Map.singleton
                    "users"
                    recipients
                      { audienceBinaries = BinariesWithheld,
                        audienceNetwork = NetworkInteraction
                      },
                policyDeclared = Map.empty,
                policyLicenseTerms = Map.empty,
                policyDeclaredOfOthers = Map.empty
              }
          )

    it "takes an audience that does not say it is not charged to be charged, so that what permits only what is not commercial refuses" $
      eitherDecodeJSONViaCodec "{\"audiences\":{\"customers\":{\"binaries\":true},\"donors\":{\"binaries\":true,\"commercial\":false}}}"
        `shouldBe` Right
          ( Policy
              { policyAudiences =
                  Map.fromList
                    [ ("customers", recipients),
                      ("donors", recipients {audienceCommercial = CommercialNone})
                    ],
                policyDeclared = Map.empty,
                policyLicenseTerms = Map.empty,
                policyDeclaredOfOthers = Map.empty
              }
          )

    it "writes a policy as it always has" $
      pureGoldenLazyByteStringFile "test_resources/policy/example.json" $
        JSON.encodePretty'
          JSON.defConfig
            { JSON.confIndent = JSON.Spaces 2,
              JSON.confCompare = compare,
              JSON.confTrailingNewline = True
            }
          ( toJSONViaCodec
              Policy
                { policyAudiences =
                    Map.fromList
                      [ ( "self-hosters",
                          recipients
                            { audienceOwnSource = OwnSourceReceived,
                              audienceAdvertising = AdvertisingDone,
                              audienceUserProduct = UserProductIncluded
                            }
                        ),
                        ( "users",
                          recipients
                            { audienceBinaries = BinariesWithheld,
                              audienceNetwork = NetworkInteraction,
                              audienceCommercial = CommercialNone
                            }
                        )
                      ],
                  policyDeclared =
                    Map.fromList
                      [ (ObligationAttested AttestedAdvertisingAcknowledgement, "Our advertising acknowledges what it mentions."),
                        (ObligationAttested AttestedInstallationInformation, "We publish how to install a modified version."),
                        (ObligationOfProgram OfProgramModificationPermitted, "Our terms permit modifying it for one's own use, and reverse engineering to debug that."),
                        (ObligationOfProgram OfProgramRelinkable, "We give them its object files.")
                      ],
                  policyLicenseTerms = Map.singleton "LicenseRef-Notice" (LicenseTerms AsksNotice "It asks that its notice be kept."),
                  policyDeclaredOfOthers = Map.empty
                }
          )
