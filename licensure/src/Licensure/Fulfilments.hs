{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the second stage is handed besides the obligations: how the user,
-- or licensure's own knowledge, says an obligation is fulfilled where
-- licensure cannot tell from the sources.
-- Only the builder in this repository writes it, always from the same
-- revision, so it is not a public format.
module Licensure.Fulfilments
  ( Fulfilments (..),
    Fulfilment (..),
    SourcesFulfilment (..),
    emptyFulfilment,
    VendoredFulfilment (..),
    emptyVendoredFulfilment,
    VendoredNotice (..),
    vendoredNoticeCodec,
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
import Licensure (ActName (..), ChangesDate, textKeysCodec)
import Licensure.LicenseName (LicenseName)
import Licensure.Manifest (StorePath, StoreSource)
import Licensure.Name (Version)
import Licensure.Source (SourceName (..), SourceOrigin, SourceUrl)
import Licensure.SourcePath (SourcePath)
import Path

data Fulfilments = Fulfilments
  { -- | The standard license texts, by SPDX identifier.
    fulfilmentsSpdxDir :: !(Path Abs Dir),
    -- | By part name.
    fulfilmentsParts :: !(Map Text Fulfilment),
    -- | By the name of an act, what its own entries say, by part name, over
    -- what the entries in parts say, for the parts it lists.
    fulfilmentsActs :: !(Map ActName (Map Text Fulfilment)),
    -- | How licensure knows the obligations of parts that many users
    -- distribute are fulfilled, by their name, for those the user gives no
    -- fulfilment of their own.
    -- It need not be about any part this user distributes, so licensure never
    -- reports an entry of it as stale.
    fulfilmentsKnown :: !(Map Text Fulfilment),
    -- | The date by which every change made to a part before it was built was
    -- made, which some licenses ask for, where it is known.
    fulfilmentsModificationDate :: !(Maybe ChangesDate),
    -- | The URLs of every mirror that a mirror:// URL can name, by the name
    -- it names it by, as nixpkgs' fetchurl knows them.
    fulfilmentsMirrors :: !(Map Text [SourceUrl]),
    -- | The shell script nixpkgs' fetchpatch runs on every patch it fetches,
    -- which normalises it, but changes nothing it applies.
    fulfilmentsPatchNormalisation :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity Fulfilments

-- [check:tag FulfilmentsFormat] nix/fulfil.nix writes this with
-- builtins.toJSON, so the two must stay in step.
instance HasCodec Fulfilments where
  codec = fulfilmentsCodec

-- [check:ref GoldenFulfilmentsJson]
{-# ANN fulfilmentsCodec ("DisableMutations" :: String) #-}
fulfilmentsCodec :: JSONCodec Fulfilments
fulfilmentsCodec =
  object "Fulfilments" $
    Fulfilments
      <$> requiredFieldWith "spdxDir" absDirCodec "The standard license texts" .= fulfilmentsSpdxDir
      <*> optionalFieldWithOmittedDefault "parts" mempty "By part name" .= fulfilmentsParts
      <*> optionalFieldWithOmittedDefaultWith "acts" (textKeysCodec ActName unActName codec) mempty "By act name, then by part name" .= fulfilmentsActs
      <*> optionalFieldWithOmittedDefault "known" mempty "What licensure knows, by part name" .= fulfilmentsKnown
      <*> optionalFieldOrNull "modificationDate" "The date by which every change made to a part before it was built was made" .= fulfilmentsModificationDate
      <*> optionalFieldWithOmittedDefault "mirrors" mempty "The URLs of every mirror a mirror:// URL can name, by its name" .= fulfilmentsMirrors
      <*> optionalFieldWithOmittedDefault "patchNormalisation" "" "The shell script fetchpatch runs on every patch it fetches, which normalises it" .= fulfilmentsPatchNormalisation

absDirCodec :: JSONCodec (Path Abs Dir)
absDirCodec = bimapCodec (\s -> maybe (Left (unwords ["Not an absolute directory:", s])) Right (parseAbsDir s)) fromAbsDir stringCodec

relFileCodec :: JSONCodec (Path Rel File)
relFileCodec = bimapCodec (\s -> maybe (Left (unwords ["Not a relative file:", s])) Right (parseRelFile s)) fromRelFile stringCodec

data Fulfilment = Fulfilment
  { -- | The versions of the part it is about, if not all.
    fulfilmentVersions :: !(Maybe [Version]),
    -- | Which license files of its source make its notice, by their paths
    -- inside it.
    -- Needed for files at its root when it holds several different ones, or
    -- when its licenses are several or were overridden, because then no one
    -- file can be assumed to be the notice of all of them.
    -- Needed for files below its root when those at the root are not the
    -- whole notice.
    fulfilmentLicenseFiles :: !(Maybe [SourcePath]),
    -- | Which of the license files at the root of its source are not about
    -- what is distributed, such as those of its programs where only its
    -- library is, with why in its reason.
    fulfilmentExcludedLicenseFiles :: ![SourcePath],
    -- | Its notice, given outright, as a file.
    fulfilmentText :: !(Maybe StorePath),
    -- | Its source, where that is owed.
    fulfilmentSources :: !(Maybe SourcesFulfilment),
    -- | Where the notices of the code it vendors are, by the name of each.
    fulfilmentVendored :: !(Map Text VendoredFulfilment),
    fulfilmentReason :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Fulfilment

emptyFulfilment :: Fulfilment
emptyFulfilment =
  Fulfilment
    { fulfilmentVersions = Nothing,
      fulfilmentLicenseFiles = Nothing,
      fulfilmentExcludedLicenseFiles = [],
      fulfilmentText = Nothing,
      fulfilmentSources = Nothing,
      fulfilmentVendored = mempty,
      fulfilmentReason = Nothing
    }

instance HasCodec Fulfilment where
  codec = fulfilmentCodec

-- [check:ref GoldenFulfilmentsJson]
{-# ANN fulfilmentCodec ("DisableMutations" :: String) #-}
fulfilmentCodec :: JSONCodec Fulfilment
fulfilmentCodec =
  object "Fulfilment" $
    Fulfilment
      <$> optionalField "versions" "The versions of the part it is about, if not all" .= fulfilmentVersions
      <*> optionalField "licenseFiles" "Which license files of its source make its notice, by their paths inside it: at its root, or below it" .= fulfilmentLicenseFiles
      <*> optionalFieldWithOmittedDefault "excludedLicenseFiles" [] "Which license files at the root of its source are not about what is distributed" .= fulfilmentExcludedLicenseFiles
      <*> optionalField "text" "Its notice, as a file" .= fulfilmentText
      <*> optionalField "sources" "Its source" .= fulfilmentSources
      <*> optionalFieldWithOmittedDefault "vendored" mempty "Where the notices of the code it vendors are" .= fulfilmentVendored
      <*> optionalField "reason" "Why" .= fulfilmentReason

-- | The source of a part, where licensure has none that nixpkgs builds it
-- from, or where that is not all of it, and where those of its sources that
-- licensure knows of no place to fetch from can be fetched from, and why.
-- Without one, what nixpkgs builds a part from is taken to be all of its
-- source, because nixpkgs bootstraps itself from source.
data SourcesFulfilment = SourcesFulfilment
  { -- | Its source.
    -- An entry without it is still read, so that it is reported as one that
    -- can go rather than refused as unreadable.
    sourcesFulfilmentPaths :: !(Maybe [StoreSource]),
    -- | Where each of its sources can be fetched from, by the name a licenses
    -- page gives it, for those licensure knows of no place to fetch from.
    sourcesFulfilmentOrigins :: !(Map SourceName SourceOrigin),
    sourcesFulfilmentReason :: !Text
  }
  deriving (Show, Eq, Generic)

instance Validity SourcesFulfilment

instance HasCodec SourcesFulfilment where
  codec = sourcesFulfilmentCodec

-- [check:ref GoldenFulfilmentsJson]
{-# ANN sourcesFulfilmentCodec ("DisableMutations" :: String) #-}
sourcesFulfilmentCodec :: JSONCodec SourcesFulfilment
sourcesFulfilmentCodec =
  object "SourcesFulfilment" $
    SourcesFulfilment
      <$> optionalField "paths" "Its source, where licensure has none that nixpkgs builds it from, or that is not all of it" .= sourcesFulfilmentPaths
      <*> optionalFieldWithOmittedDefaultWith "origins" (textKeysCodec SourceName unSourceName codec) mempty "Where each of its sources that licensure knows of no place to fetch from can be fetched from, by its name" .= sourcesFulfilmentOrigins
      <*> requiredField "reason" "Why that is all of it" .= sourcesFulfilmentReason

-- | Where the notice of code of another project is: whole files inside the
-- source of the part that vendors it, the copyright comments of source files
-- there, standard license texts a notice only names, files given outright,
-- or the license files of the part that vendors it.
data VendoredFulfilment = VendoredFulfilment
  { vendoredFulfilmentLicenseFiles :: ![Path Rel File],
    vendoredFulfilmentNoticeFiles :: ![Path Rel File],
    vendoredFulfilmentSpdxTexts :: ![LicenseName],
    -- | Its notice given outright, as files.
    vendoredFulfilmentTexts :: ![StorePath],
    vendoredFulfilmentInPartLicenseFiles :: !VendoredNotice
  }
  deriving (Show, Eq, Generic)

instance Validity VendoredFulfilment

emptyVendoredFulfilment :: VendoredFulfilment
emptyVendoredFulfilment =
  VendoredFulfilment
    { vendoredFulfilmentLicenseFiles = [],
      vendoredFulfilmentNoticeFiles = [],
      vendoredFulfilmentSpdxTexts = [],
      vendoredFulfilmentTexts = [],
      vendoredFulfilmentInPartLicenseFiles = VendoredNoticeSeparate
    }

instance HasCodec VendoredFulfilment where
  codec = vendoredFulfilmentCodec

-- [check:ref GoldenFulfilmentsJson]
{-# ANN vendoredFulfilmentCodec ("DisableMutations" :: String) #-}
vendoredFulfilmentCodec :: JSONCodec VendoredFulfilment
vendoredFulfilmentCodec =
  object "VendoredFulfilment" $
    VendoredFulfilment
      <$> optionalFieldWithOmittedDefaultWith "licenseFiles" (listCodec relFileCodec) [] "License files" .= vendoredFulfilmentLicenseFiles
      <*> optionalFieldWithOmittedDefaultWith "noticeFiles" (listCodec relFileCodec) [] "Source files with the notice" .= vendoredFulfilmentNoticeFiles
      <*> optionalFieldWithOmittedDefault "spdxTexts" [] "Standard license texts" .= vendoredFulfilmentSpdxTexts
      <*> optionalFieldWithOmittedDefault "texts" [] "Its notice given outright, as files" .= vendoredFulfilmentTexts
      <*> optionalFieldWithOmittedDefaultWith "inPartLicenseFiles" vendoredNoticeCodec VendoredNoticeSeparate "Whether its notice is among the license files of the part that vendors it" .= vendoredFulfilmentInPartLicenseFiles

-- | Whether the notice of vendored code is among the license files of the
-- part that vendors it.
data VendoredNotice = VendoredNoticeInPartLicenseFiles | VendoredNoticeSeparate
  deriving (Show, Eq, Generic)

instance Validity VendoredNotice

-- [check:ref GoldenEnumCodecs]
{-# ANN vendoredNoticeCodec ("DisableMutations" :: String) #-}
vendoredNoticeCodec :: JSONCodec VendoredNotice
vendoredNoticeCodec =
  dimapCodec
    ( \case
        True -> VendoredNoticeInPartLicenseFiles
        False -> VendoredNoticeSeparate
    )
    ( \case
        VendoredNoticeInPartLicenseFiles -> True
        VendoredNoticeSeparate -> False
    )
    codec
