{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What we do with what is distributed, and for whom, which is what the
-- licenses of its parts oblige us to as a function of.
module Licensure.Policy
  ( Policy (..),
    Audience (..),
    Binaries (..),
    OwnSource (..),
    Network (..),
    Advertising (..),
    UserProduct (..),
    Declared (..),
    noDeclarations,
    LicenseTerms (..),
    Asks (..),
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)

data Policy = Policy
  { -- | Everyone who receives or uses what is distributed, by a name of our
    -- choosing, each with what they receive and how they use it.
    policyAudiences :: !(Map Text Audience),
    -- | How we meet the obligations no licenses page can, each with how.
    policyDeclared :: !Declared,
    -- | What licenses licensure does not know ask, by the names parts give
    -- them, each with why, where someone read them.
    -- One that is not declared is taken to permit nothing.
    policyLicenseTerms :: !(Map Text LicenseTerms)
  }
  deriving (Show, Eq, Generic)

instance Validity Policy where
  validate policy =
    mconcat
      [ genericValidate policy,
        declare "There is an audience" $ not (Map.null (policyAudiences policy))
      ]

instance HasCodec Policy where
  codec =
    object "Policy" $
      Policy
        <$> requiredFieldWith
          "audiences"
          ( bimapCodec
              (\audiences -> if Map.null audiences then Left "A policy needs an audience, or nothing is distributed." else Right audiences)
              id
              codec
          )
          "Everyone who receives or uses what is distributed, by name"
          .= policyAudiences
        <*> optionalFieldWithOmittedDefault "declared" noDeclarations "How we meet the obligations no licenses page can" .= policyDeclared
        <*> optionalFieldWithOmittedDefault "licenseTerms" mempty "What licenses licensure does not know ask, by name" .= policyLicenseTerms

data Audience = Audience
  { audienceBinaries :: !Binaries,
    audienceOwnSource :: !OwnSource,
    audienceNetwork :: !Network,
    audienceAdvertising :: !Advertising,
    audienceUserProduct :: !UserProduct
  }
  deriving (Show, Eq, Generic)

instance Validity Audience where
  validate audience =
    mconcat
      [ genericValidate audience,
        declare "It receives, uses or is advertised something" $ owedAnything audience
      ]

-- | Whether an audience can be owed anything: whether it receives what is
-- distributed, uses it over a network, or is advertised it.
owedAnything :: Audience -> Bool
owedAnything audience =
  audienceBinaries audience == BinariesReceived
    || audienceNetwork audience == NetworkInteraction
    || audienceAdvertising audience == AdvertisingDone

instance HasCodec Audience where
  codec =
    bimapCodec
      (\audience -> if owedAnything audience then Right audience else Left "An audience that receives nothing, uses nothing over a network and is advertised nothing is owed nothing, which is likely a misspelling: say what it receives.")
      id
      $ object "Audience"
      $ Audience
        <$> optionalFieldWithOmittedDefaultWith "binaries" (flag BinariesReceived BinariesWithheld) BinariesWithheld "Whether they receive what is distributed" .= audienceBinaries
        <*> optionalFieldWithOmittedDefaultWith "ourSource" (flag OwnSourceReceived OwnSourceWithheld) OwnSourceWithheld "Whether they receive the source of what is ours" .= audienceOwnSource
        <*> optionalFieldWithOmittedDefaultWith "network" (flag NetworkInteraction NetworkNone) NetworkNone "Whether they use what is distributed over a network" .= audienceNetwork
        <*> optionalFieldWithOmittedDefaultWith "advertising" (flag AdvertisingDone AdvertisingNone) AdvertisingNone "Whether we advertise what is distributed to them" .= audienceAdvertising
        <*> optionalFieldWithOmittedDefaultWith "userProduct" (flag UserProductIncluded UserProductNone) UserProductNone "Whether they receive it in a consumer product, as the GPL 3 calls a User Product" .= audienceUserProduct

-- | A codec of a two-constructor type as a boolean.
flag :: (Eq a) => a -> a -> JSONCodec a
flag yes no = dimapCodec (\case True -> yes; False -> no) (== yes) codec

data Binaries
  = BinariesReceived
  | BinariesWithheld
  deriving (Show, Eq, Generic)

instance Validity Binaries

-- | Whether an audience receives the source of what is ours, so that what is
-- compiled in with it can be relinked, and what asks for the whole of what it
-- is in to be offered under its license can be.
data OwnSource
  = OwnSourceReceived
  | OwnSourceWithheld
  deriving (Show, Eq, Generic)

instance Validity OwnSource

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

-- | How we meet the obligations no licenses page can, each with how, where
-- we do.
data Declared = Declared
  { declaredAdvertisingAcknowledgement :: !(Maybe Text),
    declaredInstallationInformation :: !(Maybe Text),
    declaredModificationPermitted :: !(Maybe Text),
    declaredRelinkable :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Declared

instance HasCodec Declared where
  codec =
    object "Declared" $
      Declared
        <$> optionalField "advertisingAcknowledgement" "How our advertising acknowledges what licenses ask it to" .= declaredAdvertisingAcknowledgement
        <*> optionalField "installationInformation" "How we give the information needed to install a modified version in a consumer product" .= declaredInstallationInformation
        <*> optionalField "modificationPermitted" "How the terms of what is ours permit modifying it for one's own use, and reverse engineering to debug that" .= declaredModificationPermitted
        <*> optionalField "relinkable" "How we give those who do not receive our source what they need to relink what is ours with a modified version of what it compiles in, such as its object files" .= declaredRelinkable

-- | What a license licensure does not know asks, as someone who read it says.
data LicenseTerms = LicenseTerms
  { licenseTermsAsks :: !Asks,
    licenseTermsReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity LicenseTerms

instance HasCodec LicenseTerms where
  codec =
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
  codec = stringConstCodec ((AsksNotice, "notice") :| [(AsksNothing, "nothing")])

noDeclarations :: Declared
noDeclarations = Declared Nothing Nothing Nothing Nothing
