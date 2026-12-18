{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Those we give what is distributed, and how we meet what the licenses of
-- its parts ask beyond what a licenses page shows, which is what those
-- licenses oblige us to as a function of.
module Licensure.Policy
  ( Policy (..),
    Audience (..),
    OwnSource (..),
    Network (..),
    Delivery (..),
    Advertising (..),
    UserProduct (..),
    Commercial (..),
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
  { -- | How we meet the obligations no licenses page can, each with how, by
    -- the obligation.
    policyDeclared :: !(Map Obligation Text),
    -- | What licenses licensure does not know ask, by the names parts give
    -- them, each with why, where someone read them.
    -- One that is not declared is taken to permit nothing.
    policyLicenseTerms :: !(Map Text LicenseTerms)
  }
  deriving (Show, Eq, Generic)

-- [allow:HsValidateExtendsGeneric] What it declares are obligations that a
-- declaration can meet, each a constructor whose one field, if any, is itself
-- a constructor without fields, with texts, and the terms of licenses, which
-- are such a constructor and a text, none of which anything outside the text
-- library can make invalid, so genericValidate would check nothing that a
-- test, or a mutant, could ever tell apart.
instance Validity Policy where
  validate policy =
    declare "Only what a declaration can meet is declared" $ all (isJust . declarationName) (Map.keys (policyDeclared policy))

instance HasCodec Policy where
  codec =
    object "Policy" $
      Policy
        <$> optionalFieldWithOmittedDefaultWith "declared" declaredCodec mempty "How we meet the obligations no licenses page can, by the name of each" .= policyDeclared
        <*> optionalFieldWithOmittedDefault "licenseTerms" mempty "What licenses licensure does not know ask, by name" .= policyLicenseTerms

-- | Those an act gives what it gives to, with what else they receive and how
-- they use it.
data Audience = Audience
  { audienceOwnSource :: !OwnSource,
    -- | How what an act hands on reaches them, which licensure sets from the
    -- act each view of an audience is in, as the manifest gives it of the act
    -- and not of the audience.
    audienceDelivery :: !Delivery,
    audienceAdvertising :: !Advertising,
    audienceUserProduct :: !UserProduct,
    audienceCommercial :: !Commercial
  }
  deriving (Show, Eq, Generic)

instance Validity Audience

instance HasCodec Audience where
  codec =
    object "Audience" $
      Audience
        <$> optionalFieldWithOmittedDefaultWith "ourSource" (flag OwnSourceReceived OwnSourceWithheld) OwnSourceWithheld "Whether they receive the source of what is ours" .= audienceOwnSource
        <*> optionalFieldWithOmittedDefault "delivery" DeliveryCopies "How what an act hands on reaches them, which licensure sets from the act; the manifest leaves it out" .= audienceDelivery
        <*> optionalFieldWithOmittedDefaultWith "advertising" (flag AdvertisingDone AdvertisingNone) AdvertisingNone "Whether we advertise what is distributed to them" .= audienceAdvertising
        <*> optionalFieldWithOmittedDefaultWith "userProduct" (flag UserProductIncluded UserProductNone) UserProductNone "Whether they receive it in a consumer product, as the GPL 3 calls a User Product" .= audienceUserProduct
        <*> optionalFieldWithOmittedDefaultWith "commercial" (flag CommercialUse CommercialNone) CommercialUse "Whether we charge them for what is distributed, or use it in commerce towards them; true unless said otherwise, so that a license that permits only what is not commercial refuses rather than passes" .= audienceCommercial

-- | A codec of a two-constructor type as a boolean.
flag :: (Eq a) => a -> a -> JSONCodec a
flag yes no = dimapCodec (\case True -> yes; False -> no) (== yes) codec

-- | Whether an audience receives the source of what is ours, so that what is
-- compiled in with it can be relinked, and what asks for the whole of what it
-- is in to be offered under its license can be.
data OwnSource
  = OwnSourceReceived
  | OwnSourceWithheld
  deriving (Show, Eq, Generic)

instance Validity OwnSource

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
  deriving (Show, Eq, Generic)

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

-- | Declarations by the name of what each declares we meet, of which one
-- that names nothing a declaration can meet is refused, because it would
-- change nothing, as a misspelt one does.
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
