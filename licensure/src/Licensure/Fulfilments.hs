{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the second stage is handed besides the obligations: how the user
-- says an obligation is fulfilled where licensure cannot tell.
-- Only the builder in this repository writes it, always from the same
-- revision, so it is no public format.
module Licensure.Fulfilments
  ( Fulfilments (..),
    Fulfilment (..),
    emptyFulfilment,
    VendoredFulfilment (..),
    emptyVendoredFulfilment,
  )
where

import Autodocodec
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.License (License)
import Licensure.Manifest (StorePath)
import Path

data Fulfilments = Fulfilments
  { -- | The standard license texts, by SPDX identifier.
    fulfilmentsSpdxDir :: !(Path Abs Dir),
    -- | By part name.
    fulfilmentsParts :: !(Map Text Fulfilment),
    -- | How licensure knows the obligations of parts that many users
    -- distribute are fulfilled, by their name, for those the user gives no
    -- fulfilment of their own.
    -- It need not be about any part this user distributes, so no entry of it
    -- is ever stale.
    fulfilmentsKnown :: !(Map Text Fulfilment)
  }
  deriving (Show, Eq, Generic)

instance Validity Fulfilments

-- [check:tag FulfilmentsFormat] nix/fulfil.nix writes this with
-- builtins.toJSON, so the two must stay in step.
instance HasCodec Fulfilments where
  codec =
    object "Fulfilments" $
      Fulfilments
        <$> requiredFieldWith "spdxDir" absDirCodec "The standard license texts" .= fulfilmentsSpdxDir
        <*> optionalFieldWithOmittedDefault "parts" mempty "By part name" .= fulfilmentsParts
        <*> optionalFieldWithOmittedDefault "known" mempty "What licensure knows, by part name" .= fulfilmentsKnown

absDirCodec :: JSONCodec (Path Abs Dir)
absDirCodec = bimapCodec (\s -> maybe (Left (unwords ["Not an absolute directory:", s])) Right (parseAbsDir s)) fromAbsDir stringCodec

relFileCodec :: JSONCodec (Path Rel File)
relFileCodec = bimapCodec (\s -> maybe (Left (unwords ["Not a relative file:", s])) Right (parseRelFile s)) fromRelFile stringCodec

data Fulfilment = Fulfilment
  { -- | Which of the license files at the root of its source make its notice,
    -- where it holds several different ones.
    fulfilmentLicenseFiles :: !(Maybe [Text]),
    -- | Its notice, given outright, as a file.
    fulfilmentText :: !(Maybe StorePath),
    -- | Its source, given outright.
    fulfilmentSources :: !(Maybe [StorePath]),
    -- | Where the notices of the code it vendors are, by the name of each.
    fulfilmentVendored :: !(Map Text VendoredFulfilment),
    fulfilmentReason :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Fulfilment

emptyFulfilment :: Fulfilment
emptyFulfilment =
  Fulfilment
    { fulfilmentLicenseFiles = Nothing,
      fulfilmentText = Nothing,
      fulfilmentSources = Nothing,
      fulfilmentVendored = mempty,
      fulfilmentReason = Nothing
    }

instance HasCodec Fulfilment where
  codec =
    object "Fulfilment" $
      Fulfilment
        <$> optionalField "licenseFiles" "Which license files at the root of its source make its notice" .= fulfilmentLicenseFiles
        <*> optionalField "text" "Its notice, as a file" .= fulfilmentText
        <*> optionalField "sources" "Its source" .= fulfilmentSources
        <*> optionalFieldWithOmittedDefault "vendored" mempty "Where the notices of the code it vendors are" .= fulfilmentVendored
        <*> optionalField "reason" "Why" .= fulfilmentReason

-- | Where the notice of code of another project is, inside the source of the
-- library that vendors it: whole files, the first comment about its copyright
-- of source files, and the standard texts of licenses a notice only names.
-- Or else among the license files of the part that vendors it.
data VendoredFulfilment = VendoredFulfilment
  { vendoredFulfilmentLicenseFiles :: ![Path Rel File],
    vendoredFulfilmentNoticeFiles :: ![Path Rel File],
    vendoredFulfilmentSpdxTexts :: ![License],
    vendoredFulfilmentInPartLicenseFiles :: !Bool
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredFulfilment

emptyVendoredFulfilment :: VendoredFulfilment
emptyVendoredFulfilment =
  VendoredFulfilment
    { vendoredFulfilmentLicenseFiles = [],
      vendoredFulfilmentNoticeFiles = [],
      vendoredFulfilmentSpdxTexts = [],
      vendoredFulfilmentInPartLicenseFiles = False
    }

instance HasCodec VendoredFulfilment where
  codec =
    object "VendoredFulfilment" $
      VendoredFulfilment
        <$> optionalFieldWithOmittedDefaultWith "licenseFiles" (listCodec relFileCodec) [] "License files" .= vendoredFulfilmentLicenseFiles
        <*> optionalFieldWithOmittedDefaultWith "noticeFiles" (listCodec relFileCodec) [] "Source files with the notice" .= vendoredFulfilmentNoticeFiles
        <*> optionalFieldWithOmittedDefault "spdxTexts" [] "Standard license texts" .= vendoredFulfilmentSpdxTexts
        <*> optionalFieldWithOmittedDefault "inPartLicenseFiles" False "Whether its notice is among the license files of the part that vendors it" .= vendoredFulfilmentInPartLicenseFiles
