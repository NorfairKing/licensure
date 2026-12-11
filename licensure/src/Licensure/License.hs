{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a license is: clauses, each of which what we do with what it covers
-- activates, and which then permit some of what we do or oblige us to
-- something.
-- What we do is permitted exactly when an active clause permits each act it
-- consists of, and then we owe what every active clause obliges us to.
--
-- The licenses licensure knows are values of 'License', written down in the
-- modules under "Licensure.License", one per family, and looked up by name in
-- "Licensure.Licenses".
module Licensure.License
  ( -- * Licenses
    License (..),
    CombinesInto (..),
    Clause (..),
    Effect (..),

    -- * What we do
    Activity (..),
    activityOf,
    Conveyed (..),
    Modified (..),
    Act (..),
    activityActs,
    renderAct,

    -- * Conditions
    Condition (..),
    Fact (..),
    holds,
    satisfies,

    -- * Obligations
    Obligation (..),
    renderObligation,
    parseObligation,

    -- * Evaluating a license
    Terms (..),
    Activation (..),
    evaluate,

    -- * Writing a license
    clause,
    permits,
    permitsEverything,
    permitsEveryAct,
    obliges,
    always,
    conveyed,
    compiledIn,
    combined,
    modified,
    networkInteraction,
    advertised,
    userProduct,
    (.&&),
    (.||),
    notC,
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import GHC.Generics (Generic)
import Licensure
import Licensure.Policy

-- | A license, as what its text says.
data License = License
  { licenseName :: !LicenseName,
    -- | Every clause that permits something or obliges us to something.
    -- What no clause permits, the license does not permit.
    licenseClauses :: ![Clause],
    -- | The licenses that the whole of something that holds code under it may
    -- be offered under, besides itself and what its versions combine into.
    -- This is a different question from what the clauses oblige: a clause says
    -- what a license asks of the whole its code is in, and this says which
    -- wholes accept its code beside another license's demands.
    licenseCombinesInto :: !CombinesInto,
    -- | The licenses that a whole offered under it may be offered under
    -- instead, besides itself, such as the later versions an "or later"
    -- license names.
    licenseVersions :: ![LicenseName]
  }
  deriving (Show, Eq)

-- | Which licenses a whole may be offered under, when it holds code under a
-- license.
data CombinesInto
  = -- | Any, because the license asks nothing of the whole.
    CombinesIntoAny
  | -- | Only these.
    CombinesIntoOnly ![LicenseName]
  deriving (Show, Eq)

-- | One thing a license says: when it applies, and what it then does.
data Clause = Clause
  { -- | Where the license says it, such as "§2(b)", or what it says, where
    -- its text has no sections, so that a refusal can point there.
    clauseCitation :: !Text,
    clauseCondition :: !Condition,
    clauseEffect :: !Effect
  }
  deriving (Show, Eq)

data Effect
  = EffectPermits !Act
  | EffectObliges !Obligation
  deriving (Show, Eq)

-- | What we do with what a license covers, towards one audience.
data Activity = Activity
  { activityUse :: !Section,
    activityModified :: !Modified,
    activityConveyed :: !Conveyed,
    activityNetwork :: !Network,
    activityAdvertising :: !Advertising,
    activityUserProduct :: !UserProduct
  }
  deriving (Show, Eq, Generic)

instance Validity Activity

-- | What we do with a part used one way towards an audience.
activityOf :: Section -> Modified -> Audience -> Activity
activityOf use partModified audience =
  Activity
    { activityUse = use,
      activityModified = partModified,
      activityConveyed = conveyedTo use audience,
      activityNetwork = audienceNetwork audience,
      activityAdvertising = audienceAdvertising audience,
      activityUserProduct = audienceUserProduct audience
    }

-- | Whether an audience receives a copy of a part: what is distributed, if it
-- receives that, and what is embedded in a web application, which is sent to
-- the browser of everyone who uses it.
conveyedTo :: Section -> Audience -> Conveyed
conveyedTo use audience = case (audienceBinaries audience, audienceNetwork audience, use) of
  (BinariesReceived, _, _) -> ConveyedCopies
  (BinariesWithheld, NetworkInteraction, SectionEmbedded) -> ConveyedCopies
  (BinariesWithheld, _, _) -> ConveyedNothing

-- | Whether we give an audience copies, which is what most licenses call
-- distributing or conveying.
data Conveyed
  = ConveyedCopies
  | ConveyedNothing
  deriving (Show, Eq, Generic)

instance Validity Conveyed

-- | Whether a part was changed from what its authors released, such as by the
-- patches nixpkgs applies.
data Modified
  = ModifiedPatched
  | ModifiedUnpatched
  deriving (Show, Eq, Generic)

instance Validity Modified

-- | What we need a license's permission for.
data Act
  = -- | Running it, which is what everything is distributed for.
    ActRun
  | -- | Running and conveying a version of it changed from what its authors
    -- released, which we do with what nixpkgs or we patch.
    ActModify
  | -- | Giving others copies of it.
    ActConvey
  | -- | Making it part of one program with other code, by compiling it in or
    -- loading it.
    ActCombine
  deriving (Show, Eq, Enum, Bounded, Generic)

instance Validity Act

-- | The acts an activity consists of.
activityActs :: Activity -> NonEmpty Act
activityActs activity =
  ActRun
    :| concat
      [ [ActModify | holds activity FactModified],
        [ActConvey | holds activity FactConveyed],
        [ActCombine | holds activity FactCombined]
      ]

renderAct :: Act -> Text
renderAct = \case
  ActRun -> "running it"
  ActModify -> "modifying it"
  ActConvey -> "giving copies of it"
  ActCombine -> "combining it with other code"

-- | When a clause applies, in terms of facts about what we do.
-- An empty ConditionAll holds always, and an empty ConditionAny never.
data Condition
  = ConditionFact !Fact
  | ConditionNot !Condition
  | ConditionAll ![Condition]
  | ConditionAny ![Condition]
  deriving (Show, Eq)

-- | What licenses condition their clauses on.
data Fact
  = -- | The audience receives a copy.
    FactConveyed
  | -- | It is compiled into what is distributed, rather than loaded or
    -- handed on.
    -- What is embedded counts, because it is built into the binary that is
    -- distributed, whatever form it takes inside it, such as web assets a
    -- server sends on.
    FactCompiledIn
  | -- | It is part of one program with other code: compiled in, or loaded.
    -- What is shipped alongside is only handed on.
    FactCombined
  | FactModified
  | -- | The audience interacts with it over a network.
    FactNetworkInteraction
  | -- | We advertise what holds it to the audience.
    FactAdvertised
  | -- | The audience receives it in a consumer product, as the GPL 3 calls a
    -- User Product.
    FactUserProduct
  deriving (Show, Eq)

holds :: Activity -> Fact -> Bool
holds activity = \case
  FactConveyed -> case activityConveyed activity of
    ConveyedCopies -> True
    ConveyedNothing -> False
  FactCompiledIn -> case activityUse activity of
    SectionStatic -> True
    SectionEmbedded -> True
    SectionDynamic -> False
    SectionShipped -> False
  FactCombined -> case activityUse activity of
    SectionStatic -> True
    SectionDynamic -> True
    SectionEmbedded -> True
    SectionShipped -> False
  FactModified -> case activityModified activity of
    ModifiedPatched -> True
    ModifiedUnpatched -> False
  FactNetworkInteraction -> case activityNetwork activity of
    NetworkInteraction -> True
    NetworkNone -> False
  FactAdvertised -> case activityAdvertising activity of
    AdvertisingDone -> True
    AdvertisingNone -> False
  FactUserProduct -> case activityUserProduct activity of
    UserProductIncluded -> True
    UserProductNone -> False

satisfies :: Activity -> Condition -> Bool
satisfies activity = \case
  ConditionFact fact -> holds activity fact
  ConditionNot condition -> not (satisfies activity condition)
  ConditionAll conditions -> all (satisfies activity) conditions
  ConditionAny conditions -> any (satisfies activity) conditions

-- | What a license can oblige us to towards an audience.
data Obligation
  = -- | Show its notice: its copyright and license text.
    ObligationNotice
  | -- | Make its corresponding source available.
    ObligationSource
  | -- | Make what was changed in it known, which its patches, shipped with its
    -- source, do.
    ObligationChangesStated
  | -- | Make it possible to relink what it is compiled into with a modified
    -- version of it.
    ObligationRelinkable
  | -- | Offer the whole of what it is compiled into or loaded into under this
    -- license.
    ObligationCombinedUnder !LicenseName
  | -- | Offer its source, and that of what it is part of, to those who use it
    -- over a network.
    ObligationNetworkSource
  | -- | Acknowledge it in advertising that mentions what it does.
    ObligationAdvertisingAcknowledgement
  | -- | Give what is needed to install a modified version of it in the
    -- consumer product it comes in.
    ObligationInstallationInformation
  | -- | Make the source of what it is compiled or loaded into available,
    -- without that being offered under its license.
    ObligationWholeSource
  | -- | Offer what it is compiled or loaded into under terms that permit
    -- modifying that for one's own use, and reverse engineering to debug
    -- such modifications.
    ObligationModificationPermitted
  deriving (Show, Eq, Ord, Generic)

instance Validity Obligation

instance HasCodec Obligation where
  codec = bimapCodec (\name -> maybe (Left (unwords ["Unknown obligation:", Text.unpack name])) Right (parseObligation name)) renderObligation codec

renderObligation :: Obligation -> Text
renderObligation = \case
  ObligationNotice -> "notice"
  ObligationSource -> "source"
  ObligationChangesStated -> "changes-stated"
  ObligationRelinkable -> "relinkable"
  ObligationCombinedUnder license -> Text.concat ["combined-under ", renderLicenseName license]
  ObligationNetworkSource -> "network-source"
  ObligationAdvertisingAcknowledgement -> "advertising-acknowledgement"
  ObligationInstallationInformation -> "installation-information"
  ObligationWholeSource -> "whole-source"
  ObligationModificationPermitted -> "modification-permitted"

parseObligation :: Text -> Maybe Obligation
parseObligation = \case
  "notice" -> Just ObligationNotice
  "source" -> Just ObligationSource
  "changes-stated" -> Just ObligationChangesStated
  "relinkable" -> Just ObligationRelinkable
  "network-source" -> Just ObligationNetworkSource
  "advertising-acknowledgement" -> Just ObligationAdvertisingAcknowledgement
  "installation-information" -> Just ObligationInstallationInformation
  "whole-source" -> Just ObligationWholeSource
  "modification-permitted" -> Just ObligationModificationPermitted
  name -> ObligationCombinedUnder . parseLicenseName <$> Text.stripPrefix "combined-under " name

-- | What a license says of an activity.
data Terms
  = -- | It does not permit these acts of it.
    TermsForbidden !(NonEmpty Act)
  | -- | It permits all of it, and obliges us to what these clauses say.
    TermsPermitted ![Activation]
  deriving (Show, Eq)

-- | An obligation, with the clause of which license it comes from.
data Activation = Activation
  { activationLicense :: !LicenseName,
    activationCitation :: !Text,
    activationObligation :: !Obligation
  }
  deriving (Show, Eq, Ord)

evaluate :: License -> Activity -> Terms
evaluate license activity =
  let active = filter (satisfies activity . clauseCondition) (licenseClauses license)
      permitted = [act | Clause {clauseEffect = EffectPermits act} <- active]
      forbidden = NE.filter (`notElem` permitted) (activityActs activity)
   in case NE.nonEmpty forbidden of
        Just acts -> TermsForbidden acts
        Nothing ->
          TermsPermitted
            [ Activation
                { activationLicense = licenseName license,
                  activationCitation = clauseCitation activeClause,
                  activationObligation = obligation
                }
            | activeClause@Clause {clauseEffect = EffectObliges obligation} <- active
            ]

clause :: Text -> Condition -> Effect -> Clause
clause = Clause

permits :: Act -> Effect
permits = EffectPermits

-- | The clauses of a free license that grant each act, without condition,
-- all citing where it grants them.
permitsEverything :: Text -> [Clause]
permitsEverything citation = [clause citation always (permits act) | act <- [minBound .. maxBound]]

-- | Whether a license permits every act unconditionally, as a free license
-- does, so that what is under it may be modified, combined and conveyed
-- whatever we do with it.
permitsEveryAct :: License -> Bool
permitsEveryAct license =
  all
    (\act -> any (\licenseClause -> clauseCondition licenseClause == always && clauseEffect licenseClause == permits act) (licenseClauses license))
    [minBound .. maxBound]

obliges :: Obligation -> Effect
obliges = EffectObliges

always :: Condition
always = ConditionAll []

conveyed :: Condition
conveyed = ConditionFact FactConveyed

compiledIn :: Condition
compiledIn = ConditionFact FactCompiledIn

combined :: Condition
combined = ConditionFact FactCombined

modified :: Condition
modified = ConditionFact FactModified

networkInteraction :: Condition
networkInteraction = ConditionFact FactNetworkInteraction

advertised :: Condition
advertised = ConditionFact FactAdvertised

userProduct :: Condition
userProduct = ConditionFact FactUserProduct

infixr 3 .&&

(.&&) :: Condition -> Condition -> Condition
a .&& b = ConditionAll [a, b]

infixr 2 .||

(.||) :: Condition -> Condition -> Condition
a .|| b = ConditionAny [a, b]

notC :: Condition -> Condition
notC = ConditionNot
