{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The audiences we distribute to, and the facts of how we distribute that
-- bear on what the licenses of the distributed parts ask beyond what a
-- licenses page shows.
-- What those licenses oblige us to depends on both.
module Licensure.Policy
  ( Policy (..),
    emptyPolicy,
    Claim (..),
    everyClaim,
    claimName,
    Polarity (..),
    claimPolarity,
    claimStatedCodec,
    Setting (..),
    everySetting,
    settingName,
    settingDefault,
    renderSettingValue,
    renderSettingDefault,
    Stated (..),
    RuntimeNotices (..),
    runtimeNoticesCodec,
    runtimeNoticesStated,
    Statement (..),
    StatementBy (..),
    policyStatement,
    statedSettings,
    defaultFor,
    settingCodec,
    settingOf,
    Audience (..),
    OwnSource (..),
    ownSourceCodec,
    Network (..),
    Delivery (..),
    Advertising (..),
    UserProduct (..),
    Commercial (..),
    Owes (..),
    commercialCodec,
    owesCodec,
    LicenseTerms (..),
    Asks (..),
  )
where

import Autodocodec
import Control.Applicative ((<|>))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as JSON
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.License.Obligation

data Policy = Policy
  { -- | What the policy states of each claim that bears on an obligation no
    -- licenses page can meet, as whether it means the obligation is met.
    policyClaims :: !(Map Claim Stated),
    -- | Which copyright notices what is ours shows as it runs, if the policy
    -- says.
    policyRuntimeNotices :: !(Maybe RuntimeNotices),
    -- | For each license licensure does not know, by the name parts give it,
    -- what it asks and why, as someone who read it says.
    -- One that is not declared is taken to permit nothing.
    policyLicenseTerms :: !(Map Text LicenseTerms)
  }
  deriving (Show, Eq, Generic)

instance Validity Policy

-- | A policy that states nothing.
emptyPolicy :: Policy
emptyPolicy =
  Policy
    { policyClaims = Map.empty,
      policyRuntimeNotices = Nothing,
      policyLicenseTerms = Map.empty
    }

instance HasCodec Policy where
  codec = policyCodec

-- | The policy as an object of its own keys alone, refusing any other, as a
-- misspelt one would change nothing.
-- [check:ref GoldenPolicyJson]
{-# ANN policyCodec ("DisableMutations" :: String) #-}
policyCodec :: JSONCodec Policy
policyCodec =
  let keys :: [Text]
      keys = "licenseTerms" : map settingName everySetting
      -- [allow:HsNoStringError] bimapCodec takes its errors as a String.
      parseKnown :: JSON.Value -> Either String Policy
      parseKnown value = do
        case value of
          JSON.Object fields -> case filter (`notElem` keys) (map Key.toText (KeyMap.keys fields)) of
            [] -> pure ()
            unknown -> Left (unwords ["Unknown policy keys:", concat [Text.unpack (Text.intercalate ", " unknown), ";"], "the keys it takes are", Text.unpack (Text.intercalate ", " keys)])
          _ -> pure ()
        JSON.parseEither (parseJSONVia policyObjectCodec) value
   in bimapCodec parseKnown (toJSONVia policyObjectCodec) valueCodec

-- [check:ref GoldenPolicyJson]
{-# ANN policyObjectCodec ("DisableMutations" :: String) #-}
policyObjectCodec :: JSONCodec Policy
policyObjectCodec =
  let claimField :: Claim -> ObjectCodec (Map Claim Stated) (Maybe (Claim, Stated))
      claimField claim = fmap ((,) claim) <$> optionalFieldWith (claimName claim) (claimStatedCodec claim) (claimDocumentation claim) .= Map.lookup claim
   in object "Policy" $
        Policy
          <$> (Map.fromList . catMaybes <$> traverse claimField everyClaim) .= policyClaims
          <*> optionalFieldWith (settingName SettingShowsRuntimeNotices) runtimeNoticesCodec "Which copyright notices what is ours shows as it runs: noneAndNotInteractive, the default, includingThoseLicensesAsk, or omittingThoseLicensesAsk" .= policyRuntimeNotices
          <*> optionalFieldWithOmittedDefault "licenseTerms" mempty "What licenses licensure does not know ask, by name" .= policyLicenseTerms

-- | A claim of how we distribute, stated true or false, that bears on whether
-- we meet an obligation no licenses page can.
-- [check:tag PolicySettings] nix/licenses.nix documents each setting, and
-- nix/obligations.nix and nix/entries.nix list their keys, so keep them in
-- step.
data Claim
  = ClaimPublishesBuildScripts
  | ClaimImposesFurtherRestrictions
  | ClaimIsBoundByConflictingObligations
  | ClaimIsCompiledByGplCompatibleSoftware
  | ClaimOffersChangesUnderPartLicenses
  | ClaimDistributesParserGenerator
  | ClaimPermitsModifyingOurs
  | ClaimPermitsRedistributingOurSource
  | ClaimGivesObjectFiles
  | ClaimAcknowledgesInAdvertising
  | ClaimAcknowledgesInMaterials
  | ClaimEndorsesWithReservedNames
  | ClaimGivesInstallationInformation
  | ClaimLabelsModifiedAsOriginal
  | ClaimSellsPartsAlone
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance Validity Claim

everyClaim :: [Claim]
everyClaim = [minBound .. maxBound]

-- | The key of a claim, under policy, or under an entry of a part for those an
-- entry can state.
-- [check:ref PolicySettings]
claimName :: Claim -> Text
claimName = \case
  ClaimPublishesBuildScripts -> "publishesBuildScripts"
  ClaimImposesFurtherRestrictions -> "imposesFurtherRestrictions"
  ClaimIsBoundByConflictingObligations -> "isBoundByConflictingObligations"
  ClaimIsCompiledByGplCompatibleSoftware -> "isCompiledByGplCompatibleSoftware"
  ClaimOffersChangesUnderPartLicenses -> "offersChangesUnderPartLicenses"
  ClaimDistributesParserGenerator -> "distributesParserGenerator"
  ClaimPermitsModifyingOurs -> "permitsModifyingOurs"
  ClaimPermitsRedistributingOurSource -> "permitsRedistributingOurSource"
  ClaimGivesObjectFiles -> "givesObjectFiles"
  ClaimAcknowledgesInAdvertising -> "acknowledgesInAdvertising"
  ClaimAcknowledgesInMaterials -> "acknowledgesInMaterials"
  ClaimEndorsesWithReservedNames -> "endorsesWithReservedNames"
  ClaimGivesInstallationInformation -> "givesInstallationInformation"
  ClaimLabelsModifiedAsOriginal -> "labelsModifiedAsOriginal"
  ClaimSellsPartsAlone -> "sellsPartsAlone"

-- [check:ref PolicySettings]
claimDocumentation :: Claim -> Text
claimDocumentation = \case
  ClaimPublishesBuildScripts -> "Whether we publish the scripts that control the compilation and installation of every part, such as the flake it is built from; true by default"
  ClaimImposesFurtherRestrictions -> "Whether terms of ours, or a technical measure, restrict what the licenses of the parts permit; false by default"
  ClaimIsBoundByConflictingObligations -> "Whether a patent license, judgment or other obligation binds us in a way that conflicts with the licenses of the parts; false by default"
  ClaimIsCompiledByGplCompatibleSoftware -> "Whether what is distributed is compiled by GPL-compatible software alone, without a plugin that is not, for what licensure cannot tell and no entry of a part says"
  ClaimOffersChangesUnderPartLicenses -> "Whether we offer the changes made to each part under its license, for a part licensure cannot tell and whose entry does not say"
  ClaimDistributesParserGenerator -> "Whether we distribute a parser generator that uses Bison's skeleton as one"
  ClaimPermitsModifyingOurs -> "Whether our terms permit modifying what is ours for one's own use, and reverse engineering it to debug that"
  ClaimPermitsRedistributingOurSource -> "Whether our terms permit redistributing the source of what is ours freely, under reasonable conditions"
  ClaimGivesObjectFiles -> "Whether we give audiences without our source our object files, so that they can relink what is ours"
  ClaimAcknowledgesInAdvertising -> "Whether our advertising acknowledges what it mentions as its licenses ask"
  ClaimAcknowledgesInMaterials -> "Whether the documentation and other material that comes with what is distributed acknowledges its parts as their licenses ask"
  ClaimEndorsesWithReservedNames -> "Whether we use the names the licenses of parts reserve to endorse or promote what holds them"
  ClaimGivesInstallationInformation -> "Whether we give those who receive a consumer product what is needed to install a modified version of its parts in it"
  ClaimLabelsModifiedAsOriginal -> "Whether we name or label a modified version of a part, or what is derived from it, so as to be taken for the original"
  ClaimSellsPartsAlone -> "Whether we sell a part by itself, or license it for a fee of its own"

-- | Which value of a claim means that the obligation it bears on is met.
data Polarity
  = PolarityMetWhenTrue
  | PolarityMetWhenFalse

-- [check:ref PolicySettings]
claimPolarity :: Claim -> Polarity
claimPolarity = \case
  ClaimPublishesBuildScripts -> PolarityMetWhenTrue
  ClaimImposesFurtherRestrictions -> PolarityMetWhenFalse
  ClaimIsBoundByConflictingObligations -> PolarityMetWhenFalse
  ClaimIsCompiledByGplCompatibleSoftware -> PolarityMetWhenTrue
  ClaimOffersChangesUnderPartLicenses -> PolarityMetWhenTrue
  ClaimDistributesParserGenerator -> PolarityMetWhenFalse
  ClaimPermitsModifyingOurs -> PolarityMetWhenTrue
  ClaimPermitsRedistributingOurSource -> PolarityMetWhenTrue
  ClaimGivesObjectFiles -> PolarityMetWhenTrue
  ClaimAcknowledgesInAdvertising -> PolarityMetWhenTrue
  ClaimAcknowledgesInMaterials -> PolarityMetWhenTrue
  ClaimEndorsesWithReservedNames -> PolarityMetWhenFalse
  ClaimGivesInstallationInformation -> PolarityMetWhenTrue
  ClaimLabelsModifiedAsOriginal -> PolarityMetWhenFalse
  ClaimSellsPartsAlone -> PolarityMetWhenFalse

-- | A claim as true or false, read as whether it means its obligation is met.
-- [check:ref GoldenEnumCodecs]
{-# ANN claimStatedCodec ("DisableMutations" :: String) #-}
claimStatedCodec :: Claim -> JSONCodec Stated
claimStatedCodec claim =
  let metValue :: Bool
      metValue = case claimPolarity claim of
        PolarityMetWhenTrue -> True
        PolarityMetWhenFalse -> False
   in dimapCodec (\value -> if value == metValue then StatedMet else StatedUnmet) (\case StatedMet -> metValue; StatedUnmet -> not metValue) codec

-- | Something the policy can state, by a key of its own.
data Setting
  = SettingClaim !Claim
  | SettingShowsRuntimeNotices
  deriving (Show, Eq, Ord, Generic)

instance Validity Setting

everySetting :: [Setting]
everySetting = map SettingClaim everyClaim ++ [SettingShowsRuntimeNotices]

-- | The key of a setting under policy.
settingName :: Setting -> Text
settingName = \case
  SettingClaim claim -> claimName claim
  SettingShowsRuntimeNotices -> "showsRuntimeNotices"

-- | What a statement of a setting means: that the obligation it bears on is
-- met, or not.
data Stated
  = StatedMet
  | StatedUnmet
  deriving (Show, Eq, Generic)

instance Validity Stated

-- | Which copyright notices what is ours shows as it runs.
data RuntimeNotices
  = -- | It shows none, and reads no commands interactively.
    RuntimeNoticesNoneAndNotInteractive
  | -- | It shows notices, or reads commands interactively, and shows among
    -- them those the licenses of its parts ask for.
    RuntimeNoticesIncludingThoseLicensesAsk
  | -- | It shows notices, or reads commands interactively, without those.
    RuntimeNoticesOmittingThoseLicensesAsk
  deriving (Show, Eq, Generic)

instance Validity RuntimeNotices

-- [check:ref GoldenEnumCodecs]
{-# ANN runtimeNoticesCodec ("DisableMutations" :: String) #-}
runtimeNoticesCodec :: JSONCodec RuntimeNotices
runtimeNoticesCodec =
  stringConstCodec
    ( (RuntimeNoticesNoneAndNotInteractive, "noneAndNotInteractive")
        :| [ (RuntimeNoticesIncludingThoseLicensesAsk, "includingThoseLicensesAsk"),
             (RuntimeNoticesOmittingThoseLicensesAsk, "omittingThoseLicensesAsk")
           ]
    )

runtimeNoticesStated :: RuntimeNotices -> Stated
runtimeNoticesStated = \case
  RuntimeNoticesNoneAndNotInteractive -> StatedMet
  RuntimeNoticesIncludingThoseLicensesAsk -> StatedMet
  RuntimeNoticesOmittingThoseLicensesAsk -> StatedUnmet

-- | What a setting is taken to state where the policy leaves it out: what a
-- typical open project that nixpkgs builds does, where that is so common
-- that saying it each time would be noise, and nothing otherwise, so that
-- licensure asks.
-- Where licensure relies on one, it says so as it runs and records it in
-- what it writes.
-- [check:ref PolicySettings]
settingDefault :: Setting -> Maybe Stated
settingDefault = \case
  SettingShowsRuntimeNotices -> Just StatedMet
  SettingClaim claim -> case claim of
    ClaimPublishesBuildScripts -> Just StatedMet
    ClaimImposesFurtherRestrictions -> Just StatedMet
    ClaimIsBoundByConflictingObligations -> Just StatedMet
    ClaimIsCompiledByGplCompatibleSoftware -> Nothing
    ClaimOffersChangesUnderPartLicenses -> Nothing
    ClaimDistributesParserGenerator -> Nothing
    ClaimPermitsModifyingOurs -> Nothing
    ClaimPermitsRedistributingOurSource -> Nothing
    ClaimGivesObjectFiles -> Nothing
    ClaimAcknowledgesInAdvertising -> Nothing
    ClaimAcknowledgesInMaterials -> Nothing
    ClaimEndorsesWithReservedNames -> Nothing
    ClaimGivesInstallationInformation -> Nothing
    ClaimLabelsModifiedAsOriginal -> Nothing
    ClaimSellsPartsAlone -> Nothing

-- | A setting's value as it is written, for one that is stated as given.
-- [check:ref GoldenOweProblems]
{-# ANN renderSettingValue ("DisableMutations" :: String) #-}
renderSettingValue :: Setting -> Stated -> Text
renderSettingValue setting stated = case setting of
  SettingShowsRuntimeNotices -> case stated of
    StatedMet -> "noneAndNotInteractive or includingThoseLicensesAsk"
    StatedUnmet -> "omittingThoseLicensesAsk"
  SettingClaim claim -> case (claimPolarity claim, stated) of
    (PolarityMetWhenTrue, StatedMet) -> "true"
    (PolarityMetWhenTrue, StatedUnmet) -> "false"
    (PolarityMetWhenFalse, StatedMet) -> "false"
    (PolarityMetWhenFalse, StatedUnmet) -> "true"

-- | A setting's default value as it is written, for one that has a default.
-- [check:ref GoldenOweProblems]
{-# ANN renderSettingDefault ("DisableMutations" :: String) #-}
renderSettingDefault :: Setting -> Text
renderSettingDefault = \case
  SettingShowsRuntimeNotices -> "noneAndNotInteractive"
  SettingClaim claim -> renderSettingValue (SettingClaim claim) StatedMet

-- | Who decided a setting: the policy, or its default where it says nothing.
data StatementBy
  = StatementByPolicy
  | StatementByDefault
  deriving (Show, Eq)

data Statement = Statement
  { statementBy :: !StatementBy,
    statementStated :: !Stated
  }
  deriving (Show, Eq)

-- | What the policy states of a setting, or else its default.
policyStatement :: Policy -> Setting -> Maybe Statement
policyStatement policy setting =
  let stated = case setting of
        SettingClaim claim -> Map.lookup claim (policyClaims policy)
        SettingShowsRuntimeNotices -> runtimeNoticesStated <$> policyRuntimeNotices policy
   in (Statement StatementByPolicy <$> stated) <|> (Statement StatementByDefault <$> settingDefault setting)

-- | The setting whose default meets an obligation, where the policy leaves
-- that setting out.
defaultFor :: Policy -> Obligation -> Maybe Setting
defaultFor policy obligation = do
  setting <- settingOf obligation
  case policyStatement policy setting of
    Just (Statement StatementByDefault StatedMet) -> Just setting
    Just (Statement StatementByDefault StatedUnmet) -> Nothing
    Just (Statement StatementByPolicy _) -> Nothing
    Nothing -> Nothing

instance HasCodec Setting where
  codec = settingCodec

-- | A setting by its key.
-- [check:ref GoldenPolicySettings]
{-# ANN settingCodec ("DisableMutations" :: String) #-}
settingCodec :: JSONCodec Setting
settingCodec = bimapCodec (\name -> maybe (Left (unwords ["Unknown setting:", Text.unpack name])) Right (lookup name [(settingName setting, setting) | setting <- everySetting])) settingName codec

-- | The settings the policy states, with what each means.
statedSettings :: Policy -> [(Setting, Stated)]
statedSettings policy =
  [(SettingClaim claim, stated) | (claim, stated) <- Map.toList (policyClaims policy)]
    ++ [(SettingShowsRuntimeNotices, runtimeNoticesStated notices) | Just notices <- [policyRuntimeNotices policy]]

-- | The setting that states whether we meet an obligation, for one that no
-- licenses page can meet in every case.
-- [check:ref PolicySettings]
-- [check:ref GoldenObligationTable]
{-# ANN settingOf ("DisableMutations" :: String) #-}
settingOf :: Obligation -> Maybe Setting
settingOf = \case
  ObligationShown _ -> Nothing
  ObligationSourced _ -> Nothing
  ObligationOfProgram ofProgram -> case ofProgram of
    OfProgramCombinedUnder _ -> Nothing
    OfProgramRelinkable -> Just (SettingClaim ClaimGivesObjectFiles)
    OfProgramWholeSource -> Nothing
    OfProgramWholeSourceRedistributable -> Just (SettingClaim ClaimPermitsRedistributingOurSource)
    OfProgramModificationPermitted -> Just (SettingClaim ClaimPermitsModifyingOurs)
    OfProgramReplaceable -> Nothing
    OfProgramRuntimeNotices -> Just SettingShowsRuntimeNotices
    OfProgramNoParserGenerator -> Just (SettingClaim ClaimDistributesParserGenerator)
  ObligationAttested attested -> Just $ SettingClaim $ case attested of
    AttestedAdvertisingAcknowledgement -> ClaimAcknowledgesInAdvertising
    AttestedMaterialsAcknowledgement -> ClaimAcknowledgesInMaterials
    AttestedInstallationInformation -> ClaimGivesInstallationInformation
    AttestedEligibleCompilation -> ClaimIsCompiledByGplCompatibleSoftware
    AttestedNoFurtherRestrictions -> ClaimImposesFurtherRestrictions
    AttestedNoConflictingObligations -> ClaimIsBoundByConflictingObligations
    AttestedChangesLicensed -> ClaimOffersChangesUnderPartLicenses
    AttestedBuildScripts -> ClaimPublishesBuildScripts
    AttestedDistinctName -> ClaimLabelsModifiedAsOriginal
    AttestedNotSoldAlone -> ClaimSellsPartsAlone
    AttestedNoEndorsement -> ClaimEndorsesWithReservedNames

-- | Who an act distributes to, what else they receive, and how they use it.
data Audience = Audience
  { audienceOwnSource :: !OwnSource,
    -- | How what an act hands on reaches them.
    -- The manifest states this per act, not per audience, so licensure fills
    -- it in from the act.
    audienceDelivery :: !Delivery,
    audienceAdvertising :: !Advertising,
    audienceUserProduct :: !UserProduct,
    audienceCommercial :: !Commercial,
    -- | Whether anything may be owed to them at all.
    audienceOwes :: !Owes
  }
  deriving (Show, Eq, Generic)

instance Validity Audience

instance HasCodec Audience where
  codec =
    object "Audience" $
      Audience
        <$> optionalFieldWithOmittedDefaultWith "ourSource" ownSourceCodec OwnSourceWithheld "Whether they receive the source of what is ours" .= audienceOwnSource
        <*> optionalFieldWithOmittedDefault "delivery" DeliveryCopies "How what an act hands on reaches them, which licensure sets from the act; the manifest leaves it out" .= audienceDelivery
        <*> requiredFieldWith "advertising" (flag (\case AdvertisingDone -> True; AdvertisingNone -> False) AdvertisingDone AdvertisingNone) "Whether we advertise what is distributed to them; required, because a license with an advertising clause asks more where we do, and nothing can tell" .= audienceAdvertising
        <*> requiredFieldWith "userProduct" (flag (\case UserProductIncluded -> True; UserProductNone -> False) UserProductIncluded UserProductNone) "Whether they receive it in a consumer product, as the GPL 3 calls a User Product; required, because the GPL 3 then asks for installation information, and nothing can tell" .= audienceUserProduct
        <*> optionalFieldWithOmittedDefaultWith "commercial" commercialCodec CommercialUse "Whether we charge them for what is distributed, or use it in commerce towards them; true unless said otherwise, so that a license that permits only what is not commercial refuses rather than passes" .= audienceCommercial
        <*> optionalFieldWithOmittedDefaultWith "owes" owesCodec OwesWhatLicensesAsk "Whether anything may be owed to them: what their licenses ask, or nothing, where nothing is set up to meet any obligation towards them, so that any is a problem" .= audienceOwes

-- | A codec of a two-constructor type as a boolean, given which of its values
-- are true, and its value for true and for false.
flag :: (a -> Bool) -> a -> a -> JSONCodec a
flag isYes yes no = dimapCodec (\case True -> yes; False -> no) isYes codec

-- | Whether an audience receives the source of what is ours.
-- That lets what is compiled in with it be relinked, and lets the whole be
-- offered under a license that asks for that.
data OwnSource
  = OwnSourceReceived
  | OwnSourceWithheld
  deriving (Show, Eq, Generic)

instance Validity OwnSource

-- [check:ref GoldenEnumCodecs]
{-# ANN ownSourceCodec ("DisableMutations" :: String) #-}
ownSourceCodec :: JSONCodec OwnSource
ownSourceCodec = flag (\case OwnSourceReceived -> True; OwnSourceWithheld -> False) OwnSourceReceived OwnSourceWithheld

-- | How what is distributed reaches an audience: as copies they are given,
-- or as a service they use over a network, without being given it.
data Delivery
  = DeliveryCopies
  | DeliveryService
  deriving (Show, Eq, Generic)

instance Validity Delivery

instance HasCodec Delivery where
  codec = stringConstCodec ((DeliveryCopies, "copies") :| [(DeliveryService, "service")])

data Network
  = NetworkInteraction
  | NetworkNone
  deriving (Show, Generic)

instance Validity Network

data Advertising
  = AdvertisingDone
  | AdvertisingNone
  deriving (Show, Eq, Generic)

instance Validity Advertising

data UserProduct
  = UserProductIncluded
  | UserProductNone
  deriving (Show, Eq, Generic)

instance Validity UserProduct

-- | Whether we charge an audience for what is distributed, or use it in
-- commerce towards them, on which some licenses condition what they permit.
-- What a policy does not say is taken to be commercial, so that such a
-- license refuses until someone says otherwise, rather than passing where it
-- should not.
data Commercial
  = CommercialUse
  | CommercialNone
  deriving (Show, Eq, Generic)

instance Validity Commercial

-- [check:ref GoldenEnumCodecs]
{-# ANN commercialCodec ("DisableMutations" :: String) #-}
commercialCodec :: JSONCodec Commercial
commercialCodec = flag (\case CommercialUse -> True; CommercialNone -> False) CommercialUse CommercialNone

-- | Whether anything may be owed to an audience.
-- Where nothing is set up to meet an obligation towards them, such as no
-- licenses page and no offer of a source, any obligation is one we cannot
-- meet, so a check that we owe them nothing fails on it.
data Owes
  = OwesWhatLicensesAsk
  | OwesNothing
  deriving (Show, Eq, Generic)

instance Validity Owes

-- [check:ref GoldenEnumCodecs]
{-# ANN owesCodec ("DisableMutations" :: String) #-}
owesCodec :: JSONCodec Owes
owesCodec = stringConstCodec ((OwesWhatLicensesAsk, "what-licenses-ask") :| [(OwesNothing, "nothing")])

-- | What a license licensure does not know asks, as someone who read it says.
data LicenseTerms = LicenseTerms
  { licenseTermsAsks :: !Asks,
    licenseTermsReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity LicenseTerms

instance HasCodec LicenseTerms where
  codec = licenseTermsCodec

-- [check:ref GoldenPolicyJson]
{-# ANN licenseTermsCodec ("DisableMutations" :: String) #-}
licenseTermsCodec :: JSONCodec LicenseTerms
licenseTermsCodec =
  object "LicenseTerms" $
    LicenseTerms
      <$> requiredField "asks" "What it asks of whoever distributes what it covers. Declaring this also says it restricts nothing further, such as with an advertising clause, patent termination or a field of use, so that what it covers combines into any whole" .= licenseTermsAsks
      <*> requiredField "reason" "Why, as its text says" .= licenseTermsReason

-- | What a permissive license asks: its notice, or nothing at all.
data Asks
  = AsksNotice
  | AsksNothing
  deriving (Show, Eq, Generic)

instance Validity Asks

instance HasCodec Asks where
  codec = asksCodec

-- [check:ref GoldenEnumCodecs]
{-# ANN asksCodec ("DisableMutations" :: String) #-}
asksCodec :: JSONCodec Asks
asksCodec =
  stringConstCodec ((AsksNotice, "notice") :| [(AsksNothing, "nothing")])
