{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What is distributed, but for what we hold the whole copyright of, with the
-- licenses it is used under:
-- what the check writes, and what a licenses page reads.
module Licensure
  ( Licenses (..),
    licensesSection,
    Section (..),
    renderSection,
    parseSection,
    Part (..),
    VendoredPart (..),
    module Licensure.LicenseName,
    module Licensure.LicenseExpression,
    ReadLicensesError (..),
    renderReadLicensesError,
    readLicenses,
  )
where

import Autodocodec
import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.LicenseExpression
import Licensure.LicenseName
import Path

-- | The parts of each section, by their name and then their version.
-- A name can be in a section more than once, with different versions, such
-- as two versions of one library that different programs load.
data Licenses = Licenses
  { licensesStatic :: ![Part],
    licensesDynamic :: ![Part],
    licensesShipped :: ![Part],
    licensesEmbedded :: ![Part]
  }
  deriving (Show, Eq, Generic)

instance Validity Licenses

-- [check:tag LicensesFormat] This is the format other programs read, so a
-- change to it is a breaking change for them: keep the golden files under
-- test_resources/licenses and the README in step.
instance HasCodec Licenses where
  codec =
    object "Licenses" $
      Licenses
        <$> requiredField "static" "Compiled into what is distributed" .= licensesStatic
        <*> requiredField "dynamic" "Loaded into what is distributed as it runs, or can be with dlopen" .= licensesDynamic
        <*> requiredField "shipped" "Shipped alongside what is distributed" .= licensesShipped
        <*> requiredField "embedded" "Compiled in without being a Nix package" .= licensesEmbedded

licensesSection :: Section -> Licenses -> [Part]
licensesSection = \case
  SectionStatic -> licensesStatic
  SectionDynamic -> licensesDynamic
  SectionShipped -> licensesShipped
  SectionEmbedded -> licensesEmbedded

-- | How a part ends up in what is distributed.
data Section
  = -- | Compiled in: found among what the distributed packages link against,
    -- but not in their runtime closure.
    SectionStatic
  | -- | In the runtime closure, and loaded by the dynamic loader into what is
    -- distributed or ours, or linked against by that and holding a shared
    -- library, which it can load with dlopen.
    SectionDynamic
  | -- | In the runtime closure, without being loaded into what is distributed
    -- or ours.
    SectionShipped
  | -- | Compiled in without being a Nix package, such as a fetched web asset.
    SectionEmbedded
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance Validity Section

instance HasCodec Section where
  codec = bimapCodec (\name -> maybe (Left (unwords ["Unknown section:", Text.unpack name])) Right (parseSection name)) renderSection codec

renderSection :: Section -> Text
renderSection = \case
  SectionStatic -> "static"
  SectionDynamic -> "dynamic"
  SectionShipped -> "shipped"
  SectionEmbedded -> "embedded"

parseSection :: Text -> Maybe Section
parseSection = \case
  "static" -> Just SectionStatic
  "dynamic" -> Just SectionDynamic
  "shipped" -> Just SectionShipped
  "embedded" -> Just SectionEmbedded
  _ -> Nothing

data Part = Part
  { partName :: !Text,
    partVersion :: !Text,
    partLicenses :: ![LicenseName],
    -- | The license files in its own source, if it ships any.
    partText :: !(Maybe Text),
    -- | The code of other projects it compiles in.
    partVendored :: ![VendoredPart],
    -- | The store paths of its source and the patches it is built with, which
    -- come with what is distributed when that refers to the licenses file.
    partSources :: ![Text]
  }
  deriving (Show, Eq, Generic)

instance Validity Part

instance HasCodec Part where
  codec =
    object "Part" $
      Part
        <$> requiredField "name" "Name" .= partName
        <*> requiredField "version" "Version" .= partVersion
        <*> requiredField "licenses" "The licenses it is used under" .= partLicenses
        <*> optionalFieldOrNull "text" "Its license files" .= partText
        <*> requiredField "vendored" "The code of other projects it compiles in" .= partVendored
        <*> optionalFieldWithOmittedDefault "sources" [] "The store paths of its source and patches" .= partSources

data VendoredPart = VendoredPart
  { vendoredPartName :: !Text,
    vendoredPartLicenses :: ![LicenseName],
    -- | None when its notice is among the license files of the part that
    -- vendors it, or when it owes none.
    vendoredPartText :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredPart

instance HasCodec VendoredPart where
  codec =
    object "VendoredPart" $
      VendoredPart
        <$> requiredField "name" "Name" .= vendoredPartName
        <*> requiredField "licenses" "The licenses it is used under" .= vendoredPartLicenses
        <*> optionalFieldOrNull "text" "Its notice" .= vendoredPartText

data ReadLicensesError
  = -- | The file, and what aeson said about it.
    ReadLicensesErrorUnparseable !(Path Abs File) !String
  deriving (Show, Eq)

renderReadLicensesError :: ReadLicensesError -> String
renderReadLicensesError = \case
  ReadLicensesErrorUnparseable file err ->
    unwords ["Could not parse the licenses in", concat [fromAbsFile file, ":"], err]

readLicenses :: Path Abs File -> IO (Either ReadLicensesError Licenses)
readLicenses file = do
  contents <- LB.readFile (fromAbsFile file)
  pure $ case eitherDecodeJSONViaCodec contents of
    Left err -> Left (ReadLicensesErrorUnparseable file err)
    Right licenses -> Right licenses
