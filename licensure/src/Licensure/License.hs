{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a license is: clauses, each of which what we do with what it covers
-- activates, and which then permit some of what we do or oblige us to
-- something.
-- What we do is permitted exactly when an active clause permits each act it
-- consists of, and then we owe what every active clause obliges us to, but
-- for what an active clause waives.
--
-- The licenses licensure knows are values of 'License', written down one
-- family per module under "Licensure.License", with the exceptions to them in
-- "Licensure.License.Exception", and looked up by name in
-- "Licensure.Licenses"; what holds of each obligation whatever license it
-- comes from is in "Licensure.License.Obligation".
module Licensure.License
  ( -- * Licenses
    License (..),
    Clause (..),
    Effect (..),
    WholeClause (..),
    WholeForms (..),
    WholeLicenses (..),
    Waiver (..),

    -- * Exceptions
    Exception (..),
    withException,

    -- * What we do
    Activity (..),
    activityOf,
    Form (..),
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
    module Licensure.License.Obligation,

    -- * Evaluating a license
    Terms (..),
    Activation (..),
    evaluate,
    permitsEveryAct,
    WholeGrant (..),
    wholeGrants,

    -- * Writing a license
    clause,
    permits,
    permitsEverything,
    permitsWholeUnder,
    obliges,
    waives,
    always,
    conveyed,
    compiledIn,
    combined,
    sourceForm,
    objectForm,
    modified,
    networkInteraction,
    advertised,
    userProduct,
    commercial,
    (.&&),
    (.||),
    notC,
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import Data.Validity
import GHC.Generics (Generic)
import Licensure
import Licensure.License.Obligation
import Licensure.Policy

-- | A license, as what its text says.
data License = License
  { licenseName :: !LicenseName,
    -- | Every clause that permits something or obliges us to something.
    -- What no clause permits, the license does not permit.
    licenseClauses :: ![Clause],
    -- | Every clause that permits what it covers to be part of a whole offered
    -- under other licenses, which a license that obliges us to offer the whole
    -- of what its code is part of under it needs of every other part of that
    -- whole.
    -- Offering it under the license itself needs no clause, because that is
    -- what the license is.
    licenseWholeGrants :: ![WholeClause],
    -- | The licenses that what is offered under it may be offered under
    -- instead, besides itself, such as the later versions an "or later"
    -- license names: a whole offered under it may be offered under any of
    -- them, and what it covers may be part of any whole that one of them
    -- permits.
    licenseVersions :: ![LicenseName]
  }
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
  | -- | Waives obligations that other clauses oblige us to, which is what
    -- an exception to a license does.
    EffectWaives !Waiver
  deriving (Show, Eq)

-- | A clause that permits what a license covers, in some form, to be part of
-- a whole offered under other licenses.
data WholeClause = WholeClause
  { wholeClauseCitation :: !Text,
    wholeClauseForms :: !WholeForms,
    wholeClauseLicenses :: !WholeLicenses
  }
  deriving (Show, Eq)

-- | In which forms what is part of a whole may be for a clause to permit
-- that.
-- That it is combined into the whole is what being part of it is, so its
-- form is all else a clause can ask of it.
data WholeForms
  = WholeFormsAny
  | -- | As object code alone, which is what the exceptions for compiled code
    -- are about: a copy that is also in source form is not.
    WholeFormsObjectCode
  deriving (Show, Eq)

-- | Which obligations a clause waives.
data Waiver
  = -- | Every obligation but these, such as one that the clause's own
    -- condition asks for.
    WaiverAllBut ![Obligation]
  | WaiverOnly ![Obligation]
  deriving (Show, Eq)

-- | An exception to a license, as SPDX adds one with WITH: clauses to add to
-- those of the license, which permit more of what it covers, or waive what
-- it obliges us to.
data Exception = Exception
  { exceptionName :: !ExceptionName,
    -- | The licenses its text is an exception to, with which alone it means
    -- what its clauses say.
    exceptionLicenses :: ![LicenseName],
    exceptionClauses :: ![Clause],
    exceptionWholeGrants :: ![WholeClause]
  }

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN withException ("DisableMutations" :: String) #-}

-- | A license with an exception, which a whole offered under it may be
-- offered under with any version of it instead that the exception is an
-- exception to, with the same exception.
withException :: License -> Exception -> License
withException license exception =
  License
    { licenseName = LicenseNameWith (licenseName license) (exceptionName exception),
      licenseClauses = licenseClauses license ++ exceptionClauses exception,
      licenseWholeGrants = licenseWholeGrants license ++ exceptionWholeGrants exception,
      licenseVersions = [LicenseNameWith version (exceptionName exception) | version <- licenseVersions license, version `elem` exceptionLicenses exception]
    }

-- | Which licenses a whole may be offered under.
data WholeLicenses
  = WholeLicensesAny
  | WholeLicensesOnly ![LicenseName]
  deriving (Show, Eq)

-- | What we do with what a license covers, towards one audience.
data Activity = Activity
  { activityUse :: !Section,
    activityForm :: !Form,
    activityModified :: !Modified,
    activityConveyed :: !Conveyed,
    activityNetwork :: !Network,
    activityAdvertising :: !Advertising,
    activityUserProduct :: !UserProduct,
    activityCommercial :: !Commercial
  }
  deriving (Show, Eq, Generic)

instance Validity Activity

-- [check:ref GoldenBuildingBlocks]
{-# ANN activityOf ("DisableMutations" :: String) #-}

-- | What we do with a part used one way, in one form, towards an audience an
-- act hands it on to: one given copies of it receives them, and one it is a
-- service to uses it over a network without receiving any.
activityOf :: Section -> Form -> Modified -> Audience -> Activity
activityOf use form partModified audience =
  Activity
    { activityUse = use,
      activityForm = form,
      activityModified = partModified,
      activityConveyed = case audienceDelivery audience of
        DeliveryCopies -> ConveyedCopies
        DeliveryService -> ConveyedNothing,
      activityNetwork = case audienceDelivery audience of
        DeliveryCopies -> NetworkNone
        DeliveryService -> NetworkInteraction,
      activityAdvertising = audienceAdvertising audience,
      activityUserProduct = audienceUserProduct audience,
      activityCommercial = audienceCommercial audience
    }

-- | In which form a part is in what is distributed: licenses tell copies in
-- source form apart from those in object form, and bind one with some of
-- their clauses but not the other.
data Form
  = -- | As scripts, data or source code, which is read rather than run as
    -- machine code.
    FormSource
  | -- | As machine code or bytecode, which a compiler made out of its source.
    FormObject
  | -- | As both, such as a program shipped with scripts, or web assets
    -- compiled into a binary, which a server sends on as they are.
    FormBoth
  deriving (Show, Eq, Generic)

instance Validity Form

instance HasCodec Form where
  codec = formCodec

-- [check:ref GoldenEnumCodecs]
{-# ANN formCodec ("DisableMutations" :: String) #-}
formCodec :: JSONCodec Form
formCodec =
  stringConstCodec
    ( (FormSource, "source")
        :| [ (FormObject, "object"),
             (FormBoth, "both")
           ]
    )

-- | Whether we give an audience copies, which is what most licenses call
-- distributing or conveying.
data Conveyed
  = ConveyedCopies
  | ConveyedNothing
  deriving (Show, Eq, Generic)

instance Validity Conveyed

-- | Whether a part was changed from what its authors released: whether the
-- source it is built from differs from its src, as the patches and hooks
-- that stdenv runs before building it leave it. [ref:Changes]
data Modified
  = ModifiedChanged
  | ModifiedUnchanged
  deriving (Show, Eq, Generic)

instance Validity Modified

-- | What we need a license's permission for.
data Act
  = -- | Running it, which is what everything is distributed for.
    ActRun
  | -- | Running and conveying a version of it changed from what its authors
    -- released, which we do with what is changed before it is built.
    ActModify
  | -- | Giving others copies of it.
    ActConvey
  | -- | Making it part of one program with other code, by compiling it in or
    -- loading it.
    ActCombine
  deriving (Show, Eq, Enum, Bounded, Generic)

instance Validity Act

-- [check:ref GoldenActivityFacts]
{-# ANN activityActs ("DisableMutations" :: String) #-}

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
  | -- | A copy of it is in source form.
    FactSourceForm
  | -- | A copy of it is in object form.
    FactObjectForm
  | FactModified
  | -- | The audience interacts with it over a network.
    FactNetworkInteraction
  | -- | We advertise what holds it to the audience.
    FactAdvertised
  | -- | The audience receives it in a consumer product, as the GPL 3 calls a
    -- User Product.
    FactUserProduct
  | -- | We charge the audience for what holds it, or use that in commerce
    -- towards them.
    FactCommercial
  deriving (Show, Eq)

-- [check:ref GoldenActivityFacts]
{-# ANN holds ("DisableMutations" :: String) #-}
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
  FactSourceForm -> case activityForm activity of
    FormSource -> True
    FormObject -> False
    FormBoth -> True
  FactObjectForm -> case activityForm activity of
    FormSource -> False
    FormObject -> True
    FormBoth -> True
  FactModified -> case activityModified activity of
    ModifiedChanged -> True
    ModifiedUnchanged -> False
  FactNetworkInteraction -> case activityNetwork activity of
    NetworkInteraction -> True
    NetworkNone -> False
  FactAdvertised -> case activityAdvertising activity of
    AdvertisingDone -> True
    AdvertisingNone -> False
  FactUserProduct -> case activityUserProduct activity of
    UserProductIncluded -> True
    UserProductNone -> False
  FactCommercial -> case activityCommercial activity of
    CommercialUse -> True
    CommercialNone -> False

-- [check:ref GoldenBuildingBlocks]
{-# ANN satisfies ("DisableMutations" :: String) #-}
satisfies :: Activity -> Condition -> Bool
satisfies activity = \case
  ConditionFact fact -> holds activity fact
  ConditionNot condition -> not (satisfies activity condition)
  ConditionAll conditions -> all (satisfies activity) conditions
  ConditionAny conditions -> any (satisfies activity) conditions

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
      waivers = [waiver | Clause {clauseEffect = EffectWaives waiver} <- active]
      waived :: Obligation -> Bool
      waived obligation =
        any
          ( \case
              WaiverAllBut kept -> obligation `notElem` kept
              WaiverOnly obligations -> obligation `elem` obligations
          )
          waivers
   in case NE.nonEmpty forbidden of
        Just acts -> TermsForbidden acts
        Nothing ->
          TermsPermitted
            [ Activation
                { activationLicense = licenseName license,
                  activationCitation = clauseCitation activeClause,
                  activationObligation = obligation
                }
            | activeClause@Clause {clauseEffect = EffectObliges obligation} <- active,
              not (waived obligation)
            ]

-- | A clause of a license that permits what it covers, as we use it, to be
-- part of a whole offered under other licenses.
data WholeGrant = WholeGrant
  { wholeGrantLicense :: !LicenseName,
    wholeGrantCitation :: !Text,
    wholeGrantLicenses :: !WholeLicenses
  }
  deriving (Show, Eq)

-- [check:ref GoldenWholeGrants]
{-# ANN wholeGrants ("DisableMutations" :: String) #-}

-- | The clauses of a license that permit what it covers, in a form, to be
-- part of a whole offered under other licenses.
wholeGrants :: License -> Form -> [WholeGrant]
wholeGrants license form =
  let inForm :: WholeForms -> Bool
      inForm = \case
        WholeFormsAny -> True
        WholeFormsObjectCode -> case form of
          FormObject -> True
          FormSource -> False
          FormBoth -> False
   in [ WholeGrant
          { wholeGrantLicense = licenseName license,
            wholeGrantCitation = wholeClauseCitation wholeClause,
            wholeGrantLicenses = wholeClauseLicenses wholeClause
          }
      | wholeClause <- licenseWholeGrants license,
        inForm (wholeClauseForms wholeClause)
      ]

clause :: Text -> Condition -> Effect -> Clause
clause = Clause

permits :: Act -> Effect
permits = EffectPermits

-- [check:ref GoldenBuildingBlocks]
{-# ANN permitsEverything ("DisableMutations" :: String) #-}

-- | The clauses of a free license that grant each act, without condition,
-- all citing where it grants them.
permitsEverything :: Text -> [Clause]
permitsEverything citation = [clause citation always (permits act) | act <- [minBound .. maxBound]]

-- [check:ref GoldenBuildingBlocks]
{-# ANN permitsEveryAct ("DisableMutations" :: String) #-}

-- | Whether a license permits every act unconditionally, as a free license
-- does, so that what is under it may be modified, combined and conveyed
-- whatever we do with it.
permitsEveryAct :: License -> Bool
permitsEveryAct license =
  all
    (\act -> any (\licenseClause -> clauseCondition licenseClause == always && clauseEffect licenseClause == permits act) (licenseClauses license))
    [minBound .. maxBound]

permitsWholeUnder :: Text -> WholeForms -> WholeLicenses -> WholeClause
permitsWholeUnder = WholeClause

obliges :: Obligation -> Effect
obliges = EffectObliges

waives :: Waiver -> Effect
waives = EffectWaives

always :: Condition
always = ConditionAll []

-- [check:ref GoldenBuildingBlocks]
{-# ANN conveyed ("DisableMutations" :: String) #-}
conveyed :: Condition
conveyed = ConditionFact FactConveyed

-- [check:ref GoldenBuildingBlocks]
{-# ANN compiledIn ("DisableMutations" :: String) #-}
compiledIn :: Condition
compiledIn = ConditionFact FactCompiledIn

-- [check:ref GoldenBuildingBlocks]
{-# ANN combined ("DisableMutations" :: String) #-}
combined :: Condition
combined = ConditionFact FactCombined

-- [check:ref GoldenBuildingBlocks]
{-# ANN sourceForm ("DisableMutations" :: String) #-}
sourceForm :: Condition
sourceForm = ConditionFact FactSourceForm

-- [check:ref GoldenBuildingBlocks]
{-# ANN objectForm ("DisableMutations" :: String) #-}
objectForm :: Condition
objectForm = ConditionFact FactObjectForm

-- [check:ref GoldenBuildingBlocks]
{-# ANN modified ("DisableMutations" :: String) #-}
modified :: Condition
modified = ConditionFact FactModified

-- [check:ref GoldenBuildingBlocks]
{-# ANN networkInteraction ("DisableMutations" :: String) #-}
networkInteraction :: Condition
networkInteraction = ConditionFact FactNetworkInteraction

-- [check:ref GoldenBuildingBlocks]
{-# ANN advertised ("DisableMutations" :: String) #-}
advertised :: Condition
advertised = ConditionFact FactAdvertised

-- [check:ref GoldenBuildingBlocks]
{-# ANN userProduct ("DisableMutations" :: String) #-}
userProduct :: Condition
userProduct = ConditionFact FactUserProduct

-- [check:ref GoldenBuildingBlocks]
{-# ANN commercial ("DisableMutations" :: String) #-}
commercial :: Condition
commercial = ConditionFact FactCommercial

infixr 3 .&&

(.&&) :: Condition -> Condition -> Condition
a .&& b = ConditionAll [a, b]

infixr 2 .||

(.||) :: Condition -> Condition -> Condition
a .|| b = ConditionAny [a, b]

notC :: Condition -> Condition
notC = ConditionNot
