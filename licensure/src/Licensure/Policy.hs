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
  )
where

import Autodocodec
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
    policyDeclared :: !Declared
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

data Audience = Audience
  { audienceBinaries :: !Binaries,
    audienceOwnSource :: !OwnSource,
    audienceNetwork :: !Network,
    audienceAdvertising :: !Advertising,
    audienceUserProduct :: !UserProduct
  }
  deriving (Show, Eq, Generic)

instance Validity Audience

instance HasCodec Audience where
  codec =
    object "Audience" $
      Audience
        <$> optionalFieldWithOmittedDefaultWith "binaries" (flag BinariesReceived BinariesWithheld) BinariesWithheld "Whether they receive what is distributed" .= audienceBinaries
        <*> optionalFieldWithOmittedDefaultWith "ourSource" (flag OwnSourceReceived OwnSourceWithheld) OwnSourceWithheld "Whether they receive the source of what is ours" .= audienceOwnSource
        <*> optionalFieldWithOmittedDefaultWith "network" (flag NetworkInteraction NoNetworkInteraction) NoNetworkInteraction "Whether they interact with what is distributed over a network, without receiving it" .= audienceNetwork
        <*> optionalFieldWithOmittedDefaultWith "advertising" (flag Advertised NotAdvertised) NotAdvertised "Whether we advertise what is distributed to them" .= audienceAdvertising
        <*> optionalFieldWithOmittedDefaultWith "userProduct" (flag InUserProduct NotInUserProduct) NotInUserProduct "Whether they receive it in a consumer product, as the GPL 3 calls a User Product" .= audienceUserProduct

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
  | NoNetworkInteraction
  deriving (Show, Eq, Generic)

instance Validity Network

data Advertising
  = Advertised
  | NotAdvertised
  deriving (Show, Eq, Generic)

instance Validity Advertising

data UserProduct
  = InUserProduct
  | NotInUserProduct
  deriving (Show, Eq, Generic)

instance Validity UserProduct

-- | How we meet the obligations no licenses page can, each with how, where
-- we do.
data Declared = Declared
  { declaredAdvertisingAcknowledgement :: !(Maybe Text),
    declaredInstallationInformation :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Declared

instance HasCodec Declared where
  codec =
    object "Declared" $
      Declared
        <$> optionalField "advertisingAcknowledgement" "How our advertising acknowledges what licenses ask it to" .= declaredAdvertisingAcknowledgement
        <*> optionalField "installationInformation" "How we give the information needed to install a modified version in a consumer product" .= declaredInstallationInformation

noDeclarations :: Declared
noDeclarations = Declared Nothing Nothing
