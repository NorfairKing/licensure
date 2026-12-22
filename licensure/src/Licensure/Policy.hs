{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The audiences we distribute to, and how we meet what the licenses of the
-- distributed parts ask beyond what a licenses page shows.
-- What those licenses oblige us to depends on both.
module Licensure.Policy
  ( Policy (..),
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
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.License.Obligation

data Policy = Policy
  { -- | For each obligation no licenses page can meet, how we meet it.
    policyDeclared :: !(Map Obligation Text),
    -- | For each license licensure does not know, by the name parts give it,
    -- what it asks and why, as someone who read it says.
    -- One that is not declared is taken to permit nothing.
    policyLicenseTerms :: !(Map Text LicenseTerms)
  }
  deriving (Show, Eq, Generic)

instance Validity Policy where
  validate = validatePolicy

-- Every declarable obligation is a constructor wrapping a constructor without
-- fields, and license terms are such a constructor and a Text.
-- The rest is Text, which nothing outside the text library can make invalid.
-- So no test can make genericValidate fail here, and its mutants are
-- equivalent.
{-# ANN validatePolicy ("DisableMutations" :: String) #-}
validatePolicy :: Policy -> Validation
validatePolicy policy =
  mconcat
    [ genericValidate policy,
      validateDeclarable policy
    ]

validateDeclarable :: Policy -> Validation
validateDeclarable policy =
  declare "Only what a declaration can meet is declared" $ all (isJust . declarationName) (Map.keys (policyDeclared policy))

instance HasCodec Policy where
  codec =
    object "Policy" $
      Policy
        <$> optionalFieldWithOmittedDefaultWith "declared" declaredCodec mempty "How we meet the obligations no licenses page can, by the name of each" .= policyDeclared
        <*> optionalFieldWithOmittedDefault "licenseTerms" mempty "What licenses licensure does not know ask, by name" .= policyLicenseTerms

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

-- | Declarations, keyed by the name of the obligation each says we meet.
-- A name that is not a declarable obligation is refused, because it would
-- change nothing, just as a misspelt one would.
declaredCodec :: JSONCodec (Map Obligation Text)
declaredCodec =
  let parseDeclaration :: (Text, Text) -> Either DeclaredError (Obligation, Text)
      parseDeclaration (name, reason) = case parseDeclarationName name of
        Nothing -> Left (DeclaredErrorUnknownName name)
        Just obligation -> Right (obligation, reason)
   in bimapCodec
        ( \byName -> case traverse parseDeclaration (Map.toList byName) of
            Left err -> Left (renderDeclaredError err)
            Right declared -> Right (Map.fromList declared)
        )
        (\declared -> Map.fromList [(name, reason) | (obligation, reason) <- Map.toList declared, Just name <- [declarationName obligation]])
        codec

-- | Why the declarations of a policy cannot be read.
newtype DeclaredError
  = -- | A declaration names no obligation that a declaration can meet.
    DeclaredErrorUnknownName Text

renderDeclaredError :: DeclaredError -> String
renderDeclaredError = \case
  DeclaredErrorUnknownName name -> unwords [concat ["policy.declared.", Text.unpack name, ":"], "it names no obligation that a declaration can meet."]
