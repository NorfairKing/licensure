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
    Commercial (..),
    LicenseTerms (..),
    Asks (..),
    ofProgramDeclaredCodec,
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
  { -- | Everyone who receives or uses what is distributed, by a name of our
    -- choosing, each with what they receive and how they use it.
    policyAudiences :: !(Map Text Audience),
    -- | How we meet the obligations no licenses page can, each with how, by
    -- the obligation.
    policyDeclared :: !(Map Obligation Text),
    -- | What licenses licensure does not know ask, by the names parts give
    -- them, each with why, where someone read them.
    -- One that is not declared is taken to permit nothing.
    policyLicenseTerms :: !(Map Text LicenseTerms),
    -- | How what a license asks of a program of others, whole with what is
    -- compiled and loaded into it, is met, where only a declaration can say,
    -- for every program of others but those whose own entry says otherwise.
    policyDeclaredOfOthers :: !(Map OfProgram Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Policy where
  validate policy =
    mconcat
      [ genericValidate policy,
        declare "There is an audience" $ not (Map.null (policyAudiences policy)),
        declare "Only what a declaration can meet is declared" $ all (isJust . declarationName) (Map.keys (policyDeclared policy)),
        declare "Only what a declaration can meet is declared of programs of others" $ all (isJust . declarationName . ObligationOfProgram) (Map.keys (policyDeclaredOfOthers policy))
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
        <*> optionalFieldWithOmittedDefaultWith "declared" declaredCodec mempty "How we meet the obligations no licenses page can, by the name of each" .= policyDeclared
        <*> optionalFieldWithOmittedDefault "licenseTerms" mempty "What licenses licensure does not know ask, by name" .= policyLicenseTerms
        <*> optionalFieldWithOmittedDefaultWith "declaredOfOthers" ofProgramDeclaredCodec mempty "How what is asked of every program of others is met, where only a declaration can say, by the name of each" .= policyDeclaredOfOthers

data Audience = Audience
  { audienceBinaries :: !Binaries,
    audienceOwnSource :: !OwnSource,
    audienceNetwork :: !Network,
    audienceAdvertising :: !Advertising,
    audienceUserProduct :: !UserProduct,
    audienceCommercial :: !Commercial
  }
  deriving (Show, Eq, Generic)

-- [allow:HsValidateExtendsGeneric] Every field of it is a flag whose
-- constructors have no fields, which is always valid, so genericValidate would
-- check nothing that a test, or a mutant, could ever tell apart.
instance Validity Audience where
  validate audience =
    declare "It receives, uses or is advertised something" $ owedAnything audience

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
        <*> optionalFieldWithOmittedDefaultWith "commercial" (flag CommercialUse CommercialNone) CommercialUse "Whether we charge them for what is distributed, or use it in commerce towards them; true unless said otherwise, so that a license that permits only what is not commercial refuses rather than passes" .= audienceCommercial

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
data DeclaredError
  = -- | A declaration names no obligation that a declaration can meet.
    DeclaredErrorUnknownName !Text
  | -- | A declaration about a program names no obligation of a program that a
    -- declaration can meet.
    DeclaredErrorNotOfProgram !Text
  | -- | A declaration about a program names one about how we distribute what
    -- we do, which holds of every program.
    DeclaredErrorAboutDistributing !Text

renderDeclaredError :: DeclaredError -> String
renderDeclaredError = \case
  DeclaredErrorUnknownName name -> unwords [concat ["policy.declared.", Text.unpack name, ":"], "it names no obligation that a declaration can meet."]
  DeclaredErrorNotOfProgram name -> unwords [concat ["declared.", Text.unpack name, ":"], "it names no obligation of a program that a declaration can meet."]
  DeclaredErrorAboutDistributing name -> unwords [concat ["declared.", Text.unpack name, ":"], "it is about how we distribute what we do, whichever program it is part of, so declare it under policy.declared."]

-- | Declarations about a program of others, by the name of what each
-- declares is met in its whole, of which one that names nothing a declaration
-- about a program can meet is refused: one about how we distribute holds of
-- every program, and goes under policy.declared.
ofProgramDeclaredCodec :: JSONCodec (Map OfProgram Text)
ofProgramDeclaredCodec =
  let parseDeclaration :: (Text, Text) -> Either DeclaredError (OfProgram, Text)
      parseDeclaration (name, reason) = case parseDeclarationName name of
        Just (ObligationOfProgram ofProgram) -> Right (ofProgram, reason)
        Just (ObligationAttested _) -> Left (DeclaredErrorAboutDistributing name)
        Just (ObligationShown _) -> Left (DeclaredErrorNotOfProgram name)
        Just (ObligationSourced _) -> Left (DeclaredErrorNotOfProgram name)
        Nothing -> Left (DeclaredErrorNotOfProgram name)
   in bimapCodec
        ( \byName -> case traverse parseDeclaration (Map.toList byName) of
            Left err -> Left (renderDeclaredError err)
            Right declared -> Right (Map.fromList declared)
        )
        (\declared -> Map.fromList [(name, reason) | (ofProgram, reason) <- Map.toList declared, Just name <- [declarationName (ObligationOfProgram ofProgram)]])
        codec
