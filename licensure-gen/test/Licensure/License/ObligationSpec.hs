{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Licensure.License.ObligationSpec (spec) where

import Autodocodec
import Control.Monad ((>=>))
import qualified Data.ByteString.Lazy as LB
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Text as Text
import Licensure.Gen ()
import Licensure.License.Obligation
import Licensure.LicenseName
import Licensure.TestUtils (everyObligation)
import Path
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @Obligation
  genValidSpec @Shown
  genValidSpec @Sourced
  genValidSpec @OfProgram
  genValidSpec @Attested

  let obligations = everyObligation

  describe "Obligation" $ do
    it "reads back any value it writes" $
      forAllValid $ \obligation ->
        eitherDecodeJSONViaCodec (encodeJSONViaCodec obligation) `shouldBe` Right (obligation :: Obligation)

    let invalidDir = [reldir|test_resources/obligation/invalid|]
    let errorDir = [reldir|test_resources/obligation/invalid-error|]
    scenarioDir invalidDir $ \rf -> do
      errorFile <- liftIO $ replaceExtension ".txt" (errorDir </> rf)
      it (unwords ["reads no obligation it does not know, naming it:", fromRelFile rf]) $
        goldenStringFile (fromRelFile errorFile) $ do
          contents <- LB.readFile (fromRelFile (invalidDir </> rf))
          case eitherDecodeJSONViaCodec contents of
            Left err -> pure err
            Right obligation -> expectationFailure (unwords ["Expected a failure, but read:", show (obligation :: Obligation)])

    it "is, but for the license that asks a whole to be under it or for its source, among those the tables here are of" $
      forAllValid $ \obligation -> case obligation of
        ObligationOfProgram (OfProgramCombinedUnder _) -> pure ()
        ObligationSourced (SourcedInWhole _) -> pure ()
        -- [allow:HsNoCatchAllOwnSum] Every other obligation is to be in the
        -- tables here, so that one added later fails this until it is.
        _ -> obligations `shouldContain` [obligation]

  describe "obligations" $
    -- [check:tag GoldenObligationTable]
    -- Mutation is off for the code that refers to this, because this covers
    -- every case of it.
    -- Keep it covering every case when that code changes, or turn mutation
    -- back on there.
    it "names, reads back and classifies every obligation as it says" $
      pureGoldenStringFile "test_resources/obligation-table.txt" $
        unlines
          ( [ unwords
                [ concat [Text.unpack (renderObligation obligation), ":"],
                  concat ["reads back as ", show (parseObligation (renderObligation obligation)), ","],
                  case obligationReach obligation of
                    ReachPart -> "reaches the part,"
                    ReachOurs -> "reaches what is ours,"
                    ReachWhole -> "reaches the whole,",
                  concat ["declared as ", show (declarationName obligation), ","],
                  concat ["whose name reads back as ", show (declarationName obligation >>= parseDeclarationName), ","],
                  case metBySource obligation of
                    SourceMeets -> "met by its source,"
                    SourceMeetsNot -> "not met by its source,",
                  case partOfSource obligation of
                    PartOfSource -> "part of its source,"
                    PartOfSourceNot -> "not part of its source,",
                  case asksWholeSource obligation of
                    WholeSourceAsked -> "asks for the source of the whole,"
                    WholeSourceNotAsked -> "asks nothing of the source of the whole,",
                  concat ["owed as ", show (renderOwedObligation obligation)]
                ]
            | obligation <- obligations ++ [ObligationOfProgram (OfProgramCombinedUnder (LicenseNameOther "LicenseRef-Some-Notice")), ObligationSourced (SourcedInWhole (LicenseNameOther "LicenseRef-Some-Notice"))]
            ]
              ++ [ concat [Text.unpack name, ": reads as ", show (parseObligation name), ", declares ", show (parseDeclarationName name)]
                 | name <- ["something-else", "combined-under", "combined-under LicenseRef-Some-Notice", "source-in-whole", "source-in-whole GPL-3.0-only", "notice", "relinkable", "advertisingAcknowledgement"]
                 ]
          )

  describe "parseObligation" $ do
    it "reads back every obligation renderObligation writes" $
      forAllValid $ \obligation ->
        parseObligation (renderObligation obligation) `shouldBe` Just obligation

    it "reads no obligation it does not know" $
      parseObligation "something-else" `shouldBe` Nothing

  describe "metBySource" $
    it "takes only a source, the source offered over a network, and the source owed as part of a whole, to be met by pointing at where the source of a part can be fetched" $
      [obligation | obligation <- obligations, SourceMeets <- [metBySource obligation]] `shouldBe` [ObligationSourced SourcedSource, ObligationSourced SourcedNetworkSource, ObligationSourced (SourcedInWhole LicenseNameGPL3Only)]

  describe "partOfSource" $
    it "takes a source, the source offered over a network or as part of a whole, and the scripts that build it to be owed as part of its source" $
      [obligation | obligation <- obligations, PartOfSource <- [partOfSource obligation]] `shouldBe` [ObligationSourced SourcedSource, ObligationSourced SourcedNetworkSource, ObligationSourced (SourcedInWhole LicenseNameGPL3Only), ObligationAttested AttestedBuildScripts]

  describe "asksWholeSource" $
    it "takes offering the whole under a license, as the GPL asks, and the source of the whole, as Sleepycat asks, to ask for the source of the whole, and relinking, as the LGPL asks, not to" $
      [obligation | obligation <- obligations, WholeSourceAsked <- [asksWholeSource obligation]]
        `shouldBe` [ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only), ObligationOfProgram OfProgramWholeSource]

  describe "obligationReach" $
    it "reaches the whole of what a part is in only for a whole under its license and for not being a parser generator, and what is ours for what asks of our source or terms" $
      map (\reach -> filter ((== reach) . obligationReach) obligations) [ReachPart, ReachOurs, ReachWhole]
        `shouldBe` [ [ ObligationShown ShownNotice,
                       ObligationShown ShownChangesMarked,
                       ObligationShown ShownChangesDated,
                       ObligationShown ShownChangedFiles,
                       ObligationShown ShownChangesDiff,
                       ObligationShown ShownChangesSummary,
                       ObligationSourced SourcedSource,
                       ObligationSourced (SourcedInWhole LicenseNameGPL3Only),
                       ObligationAttested AttestedAdvertisingAcknowledgement,
                       ObligationAttested AttestedMaterialsAcknowledgement,
                       ObligationAttested AttestedInstallationInformation,
                       ObligationAttested AttestedChangesLicensed,
                       ObligationAttested AttestedBuildScripts,
                       ObligationAttested AttestedDistinctName,
                       ObligationAttested AttestedNotSoldAlone,
                       ObligationAttested AttestedNoEndorsement
                     ],
                     [ ObligationSourced SourcedNetworkSource,
                       ObligationOfProgram OfProgramRelinkable,
                       ObligationOfProgram OfProgramWholeSource,
                       ObligationOfProgram OfProgramWholeSourceRedistributable,
                       ObligationOfProgram OfProgramModificationPermitted,
                       ObligationOfProgram OfProgramRuntimeNotices,
                       ObligationOfProgram OfProgramReplaceable,
                       ObligationAttested AttestedEligibleCompilation,
                       ObligationAttested AttestedNoFurtherRestrictions,
                       ObligationAttested AttestedNoConflictingObligations
                     ],
                     [ ObligationOfProgram (OfProgramCombinedUnder LicenseNameGPL3Only),
                       ObligationOfProgram OfProgramNoParserGenerator
                     ]
                   ]

  describe "renderOwedObligation" $
    it "names the license a whole is asked to be offered under" $
      pureGoldenStringFile "test_resources/obligation/owed-combined-under.txt" $
        renderOwedObligation (ObligationOfProgram (OfProgramCombinedUnder LicenseNameAGPL3Only))

  describe "declarationName" $ do
    it "names each obligation by its key under policy.declared" $
      mapMaybe declarationName obligations
        `shouldBe` [ "relinkable",
                     "wholeSourceRedistributable",
                     "modificationPermitted",
                     "notAParserGenerator",
                     "runtimeNotices",
                     "advertisingAcknowledgement",
                     "materialsAcknowledgement",
                     "installationInformation",
                     "eligibleCompilation",
                     "noFurtherRestrictions",
                     "noConflictingObligations",
                     "changesLicensed",
                     "buildScripts",
                     "distinctName",
                     "notSoldAlone",
                     "noEndorsement"
                   ]

    it "names every obligation that no licenses page can meet in every case, and only those" $
      filter (isJust . declarationName) obligations
        `shouldBe` [ ObligationOfProgram OfProgramRelinkable,
                     ObligationOfProgram OfProgramWholeSourceRedistributable,
                     ObligationOfProgram OfProgramModificationPermitted,
                     ObligationOfProgram OfProgramNoParserGenerator,
                     ObligationOfProgram OfProgramRuntimeNotices,
                     ObligationAttested AttestedAdvertisingAcknowledgement,
                     ObligationAttested AttestedMaterialsAcknowledgement,
                     ObligationAttested AttestedInstallationInformation,
                     ObligationAttested AttestedEligibleCompilation,
                     ObligationAttested AttestedNoFurtherRestrictions,
                     ObligationAttested AttestedNoConflictingObligations,
                     ObligationAttested AttestedChangesLicensed,
                     ObligationAttested AttestedBuildScripts,
                     ObligationAttested AttestedDistinctName,
                     ObligationAttested AttestedNotSoldAlone,
                     ObligationAttested AttestedNoEndorsement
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
