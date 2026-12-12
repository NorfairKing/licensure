{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.License.ObligationSpec (spec) where

import Autodocodec
import Control.Monad ((>=>))
import Data.Maybe (isJust)
import Licensure.Gen ()
import Licensure.License.Obligation
import Licensure.LicenseName
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Obligation

  -- Every obligation, with one license for what asks for a whole under it.
  let obligations =
        [ ObligationNotice,
          ObligationSource,
          ObligationChangesMarked,
          ObligationChangesDated,
          ObligationChangedFiles,
          ObligationChangesDiff,
          ObligationChangesSummary,
          ObligationRelinkable,
          ObligationCombinedUnder LicenseNameGPL3Only,
          ObligationNetworkSource,
          ObligationAdvertisingAcknowledgement,
          ObligationMaterialsAcknowledgement,
          ObligationInstallationInformation,
          ObligationWholeSource,
          ObligationWholeSourceRedistributable,
          ObligationModificationPermitted,
          ObligationEligibleCompilation,
          ObligationNoParserGenerator,
          ObligationNoFurtherRestrictions,
          ObligationNoConflictingObligations,
          ObligationRuntimeNotices,
          ObligationChangesLicensed,
          ObligationBuildScripts,
          ObligationReplaceable,
          ObligationDistinctName,
          ObligationNotSoldAlone,
          ObligationNoEndorsement
        ]

  describe "Obligation" $ do
    it "reads back any value it writes" $
      forAllValid $ \obligation ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec obligation) `shouldBe` Right (obligation :: Obligation)

    it "reads no obligation it does not know, naming it" $
      case eitherDecodeJSONViaCodec "\"something-else\"" of
        Left err -> err `shouldBe` "Error in $: Unknown obligation: something-else"
        Right obligation -> expectationFailure (unwords ["Expected a failure, but read:", show (obligation :: Obligation)])

    it "is, but for the license a whole is asked to be under, among those the tables here are of" $
      forAllValid $ \obligation -> case obligation of
        ObligationCombinedUnder _ -> pure ()
        -- [allow:HsNoCatchAllOwnSum] Every other obligation is to be in the
        -- tables here, so that one added later fails this until it is.
        _ -> obligations `shouldContain` [obligation]

  describe "parseObligation" $ do
    it "reads back every obligation renderObligation writes" $
      forAllValid $ \obligation ->
        parseObligation (renderObligation obligation) `shouldBe` Just obligation

    it "reads no obligation it does not know" $
      parseObligation "something-else" `shouldBe` Nothing

  describe "metBySource" $
    it "takes only a source, and the source offered over a network, to be met by the source of a part coming along" $
      filter metBySource obligations `shouldBe` [ObligationSource, ObligationNetworkSource]

  describe "partOfSource" $
    it "takes a source, the source offered over a network, and the scripts that build it to be owed as part of its source" $
      filter partOfSource obligations `shouldBe` [ObligationSource, ObligationNetworkSource, ObligationBuildScripts]

  describe "obligationReach" $
    it "reaches the whole of what a part is in only for a whole under its license and for not being a parser generator, and what is ours for what asks of our source or terms" $
      map (\reach -> filter ((== reach) . obligationReach) obligations) [ReachPart, ReachOurs, ReachWhole]
        `shouldBe` [ [ ObligationNotice,
                       ObligationSource,
                       ObligationChangesMarked,
                       ObligationChangesDated,
                       ObligationChangedFiles,
                       ObligationChangesDiff,
                       ObligationChangesSummary,
                       ObligationAdvertisingAcknowledgement,
                       ObligationMaterialsAcknowledgement,
                       ObligationInstallationInformation,
                       ObligationChangesLicensed,
                       ObligationBuildScripts,
                       ObligationDistinctName,
                       ObligationNotSoldAlone,
                       ObligationNoEndorsement
                     ],
                     [ ObligationRelinkable,
                       ObligationNetworkSource,
                       ObligationWholeSource,
                       ObligationWholeSourceRedistributable,
                       ObligationModificationPermitted,
                       ObligationEligibleCompilation,
                       ObligationNoFurtherRestrictions,
                       ObligationNoConflictingObligations,
                       ObligationRuntimeNotices,
                       ObligationReplaceable
                     ],
                     [ ObligationCombinedUnder LicenseNameGPL3Only,
                       ObligationNoParserGenerator
                     ]
                   ]

  describe "renderOwedObligation" $
    it "names the license a whole is asked to be offered under" $
      renderOwedObligation (ObligationCombinedUnder LicenseNameAGPL3Only)
        `shouldBe` "that the whole of what it is compiled or loaded into is offered under AGPL-3.0-only"

  describe "declarationName" $
    it "names every obligation that no licenses page can meet in every case, and only those" $
      filter (isJust . declarationName) obligations
        `shouldBe` [ ObligationRelinkable,
                     ObligationAdvertisingAcknowledgement,
                     ObligationMaterialsAcknowledgement,
                     ObligationInstallationInformation,
                     ObligationWholeSourceRedistributable,
                     ObligationModificationPermitted,
                     ObligationEligibleCompilation,
                     ObligationNoParserGenerator,
                     ObligationNoFurtherRestrictions,
                     ObligationNoConflictingObligations,
                     ObligationRuntimeNotices,
                     ObligationChangesLicensed,
                     ObligationBuildScripts,
                     ObligationReplaceable,
                     ObligationDistinctName,
                     ObligationNotSoldAlone,
                     ObligationNoEndorsement
                   ]

  describe "parseDeclarationName" $ do
    it "reads back the name of every obligation a declaration can meet" $
      forAllValid $ \obligation ->
        (declarationName obligation >>= parseDeclarationName) `shouldBe` (obligation <$ declarationName obligation)

    it "reads back the name of each of the obligations a declaration can meet" $
      map (declarationName >=> parseDeclarationName) obligations
        `shouldBe` map (\obligation -> obligation <$ declarationName obligation) obligations

    it "reads a name only as an obligation that is declared by it" $ do
      let names = ["advertisingAcknowledgement", "installationInformation", "modificationPermitted", "relinkable", "notice", "something-else"]
      map (parseDeclarationName >=> declarationName) names
        `shouldBe` [Just "advertisingAcknowledgement", Just "installationInformation", Just "modificationPermitted", Just "relinkable", Nothing, Nothing]
