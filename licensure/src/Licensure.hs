{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The parts of what is distributed that owe a licenses page something to
-- show, with the licenses each is used under.
-- A part that owes nothing a page shows, such as one under CC0, is not
-- among them, nor is what we hold the whole copyright of.
-- It is what the check writes and what a licenses page reads.
module Licensure
  ( Licenses (..),
    licensesSection,
    Section (..),
    renderSection,
    parseSection,
    Part (..),
    PartKind (..),
    Changes (..),
    ChangesDate (..),
    VendoredPart (..),
    module Licensure.LicenseName,
    module Licensure.Name,
    module Licensure.LicenseExpression,
    module Licensure.Source,
    ReadLicensesError (..),
    renderReadLicensesError,
    readLicenses,
  )
where

import Autodocodec
import Control.Exception (IOException, displayException, try)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (Day, toGregorian)
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import Data.Validity.Time ()
import GHC.Generics (Generic)
import Licensure.LicenseExpression
import Licensure.LicenseName
import Licensure.Name
import Licensure.Source
import Path

-- | The parts of each section, sorted by name and then kind.
-- A name can be in a section more than once: for parts of different kinds
-- that share it, such as a Haskell library and a C library, and for two
-- versions of one library that different programs load, which a licenses page
-- tells apart by their licenses and sources, as it shows no versions.
data Licenses = Licenses
  { licensesStatic :: ![Part],
    licensesDynamic :: ![Part],
    licensesShipped :: ![Part],
    licensesEmbedded :: ![Part],
    licensesServed :: ![Part]
  }
  deriving (Show, Eq, Generic)

instance Validity Licenses

-- [check:tag LicensesFormat] This is the format other programs read, so a
-- change to it is a breaking change for them: keep the golden files under
-- test_resources/licenses in step.
instance HasCodec Licenses where
  codec = licensesCodec

-- [check:ref GoldenLicensesJson]
{-# ANN licensesCodec ("DisableMutations" :: String) #-}
licensesCodec :: JSONCodec Licenses
licensesCodec =
  object "Licenses" $
    Licenses
      <$> requiredField "static" "Compiled into what is distributed" .= licensesStatic
      <*> requiredField "dynamic" "Loaded into what is distributed as it runs, or can be with dlopen" .= licensesDynamic
      <*> requiredField "shipped" "Shipped alongside what is distributed" .= licensesShipped
      <*> requiredField "embedded" "Compiled in without being a Nix package" .= licensesEmbedded
      <*> requiredField "served" "Compiled in without being a Nix package, and sent by a service to those it serves" .= licensesServed

licensesSection :: Section -> Licenses -> [Part]
licensesSection = \case
  SectionStatic -> licensesStatic
  SectionDynamic -> licensesDynamic
  SectionShipped -> licensesShipped
  SectionEmbedded -> licensesEmbedded
  SectionServed -> licensesServed

-- | How a part ends up in what is distributed.
data Section
  = -- | Compiled in: found among what the distributed packages link against,
    -- but not in their runtime closure.
    SectionStatic
  | -- | In the runtime closure, and either loaded by the dynamic loader into
    -- what is distributed or ours, or linked against by that and holding a
    -- shared library it can load with dlopen.
    SectionDynamic
  | -- | Either in the runtime closure without being loaded into what is
    -- distributed or ours, or compiled into a program or library of others
    -- that is in the runtime closure.
    SectionShipped
  | -- | Compiled in without being a Nix package, such as a fetched font a
    -- program draws with.
    SectionEmbedded
  | -- | Compiled in without being a Nix package, and sent by a service to those
    -- it serves, such as a web asset their browsers run: they receive copies
    -- of it, though not of the rest of what an act runs.
    SectionServed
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
  SectionServed -> "served"

parseSection :: Text -> Maybe Section
parseSection = \case
  "static" -> Just SectionStatic
  "dynamic" -> Just SectionDynamic
  "shipped" -> Just SectionShipped
  "embedded" -> Just SectionEmbedded
  "served" -> Just SectionServed
  _ -> Nothing

data Part = Part
  { partName :: !PartName,
    partKind :: !PartKind,
    partLicenses :: ![LicenseName],
    -- | Its notice: the license files of its source, or a text a fulfilment
    -- gives for it.
    partText :: !(Maybe Text),
    -- | The code of other projects it compiles in.
    partVendored :: ![VendoredPart],
    -- | Where its source, the patches it is built with and the edits its
    -- build made can be had, where it owes its source.
    -- A licenses page points at them rather than carrying them, so that what
    -- carries the page does not carry them too.
    partSources :: ![Source],
    -- | Only what its licenses ask about its changes; absent if it was not
    -- modified, or if they ask nothing.
    partChanges :: !(Maybe Changes)
  }
  deriving (Show, Eq, Generic)

instance Validity Part

instance HasCodec Part where
  codec = partCodec

-- [check:ref GoldenLicensesJson]
{-# ANN partCodec ("DisableMutations" :: String) #-}
partCodec :: JSONCodec Part
partCodec =
  object "Part" $
    Part
      <$> requiredField "name" "Name" .= partName
      <*> requiredField "kind" "What kind of code it is" .= partKind
      <*> requiredField "licenses" "The licenses it is used under" .= partLicenses
      <*> optionalFieldOrNull "text" "Its license files" .= partText
      <*> requiredField "vendored" "The code of other projects it compiles in" .= partVendored
      <*> optionalFieldWithOmittedDefault "sources" [] "Where its source and patches can be fetched from" .= partSources
      <*> optionalField "changes" "What its licenses ask of the changes made to it, where it was modified" .= partChanges

-- | What kind of code a part is, which tells apart parts of one name from
-- different ecosystems, such as the Haskell library zlib and the C library
-- zlib.
data PartKind
  = -- | A Haskell package, such as a library of Hackage or one that comes
    -- with GHC.
    PartKindHaskell
  | -- | A Rust crate.
    PartKindRust
  | -- | Anything else, such as a C library, a program or a web asset.
    PartKindOther
  deriving (Show, Eq, Ord, Generic)

instance Validity PartKind

instance HasCodec PartKind where
  codec = partKindCodec

-- [check:ref LicensesFormat]
-- [check:ref GoldenEnumCodecs]
{-# ANN partKindCodec ("DisableMutations" :: String) #-}
partKindCodec :: JSONCodec PartKind
partKindCodec =
  stringConstCodec
    ( (PartKindHaskell, "haskell")
        :| [ (PartKindRust, "rust"),
             (PartKindOther, "other")
           ]
    )

-- | What the licenses of a part ask about the changes made to it before it
-- was built.
-- Each field is present only where one of them asks for it.
-- That this is present at all is the notice that the part was modified, so it
-- is empty where its licenses ask only that a modified copy be marked as such,
-- as the licenses of zlib, libpng 2.0, bzip2, Info-ZIP and CC-BY 4.0 do.
data Changes = Changes
  { -- | Asked for by licenses such as the GPL, the LGPL, the EUPL and the
    -- Artistic License 1.0.
    changesDate :: !(Maybe ChangesDate),
    -- | The files that were changed, by their path inside its source, or, for
    -- a script edited after it was built, inside the output that holds it.
    -- Asked for by licenses such as version 2 of the GPL and the LGPL, and
    -- Apache 2.0.
    changesFiles :: !(Maybe [Text]),
    -- | How they were changed, as a unified diff of each of them, with the
    -- hashes of the store paths in it replaced by e's.
    -- Asked for by licenses such as the Artistic licenses.
    changesDiff :: !(Maybe Text),
    -- | A brief summary of the changes, from the names of the patches applied
    -- and the files that were edited without a patch, or every file changed
    -- where its own patch phase replaces stdenv's, which can edit files
    -- between applying patches.
    -- Asked for by licenses such as the PSF license and Henry Spencer's later
    -- one.
    changesSummary :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Changes

instance HasCodec Changes where
  codec = changesCodec

-- [check:ref GoldenLicensesJson]
{-# ANN changesCodec ("DisableMutations" :: String) #-}
changesCodec :: JSONCodec Changes
changesCodec =
  object "Changes" $
    Changes
      <$> optionalField "date" "The date by which every change was made" .= changesDate
      <*> optionalField "files" "The files that were changed" .= changesFiles
      <*> optionalField "diff" "How they were changed" .= changesDiff
      <*> optionalField "summary" "A brief summary of the changes" .= changesSummary

-- | The date by which every change made to what is distributed was made:
-- that of the revision of nixpkgs it is built from, unless the distributor
-- gives another.
newtype ChangesDate = ChangesDate {unChangesDate :: Day}
  deriving (Show, Eq, Generic)

instance Validity ChangesDate where
  validate = validateChangesDate

-- Every day is valid, so no test can make genericValidate fail here, and its
-- mutants are equivalent.
{-# ANN validateChangesDate ("DisableMutations" :: String) #-}
validateChangesDate :: ChangesDate -> Validation
validateChangesDate date =
  mconcat
    [ genericValidate date,
      validateFourDigitYear date
    ]

-- | Its year must have four digits: ISO 8601 needs a prior agreement for any
-- other year, and the JSON holds the date as ISO 8601.
validateFourDigitYear :: ChangesDate -> Validation
validateFourDigitYear (ChangesDate day) =
  let (year, _, _) = toGregorian day
   in declare "Its year has four digits" (year >= 0 && year <= 9999)

instance HasCodec ChangesDate where
  codec = dimapCodec ChangesDate unChangesDate codec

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
  codec = vendoredPartCodec

-- [check:ref GoldenLicensesJson]
{-# ANN vendoredPartCodec ("DisableMutations" :: String) #-}
vendoredPartCodec :: JSONCodec VendoredPart
vendoredPartCodec =
  object "VendoredPart" $
    VendoredPart
      <$> requiredField "name" "Name" .= vendoredPartName
      <*> requiredField "licenses" "The licenses it is used under" .= vendoredPartLicenses
      <*> optionalFieldOrNull "text" "Its notice" .= vendoredPartText

data ReadLicensesError
  = -- | The file, and why it could not be read.
    ReadLicensesErrorUnreadable !(Path Abs File) !String
  | -- | The file, and what aeson said about it.
    ReadLicensesErrorUnparseable !(Path Abs File) !String
  | -- | The file, and what is not valid about the licenses it holds.
    ReadLicensesErrorInvalid !(Path Abs File) !String
  deriving (Show, Eq)

renderReadLicensesError :: ReadLicensesError -> String
renderReadLicensesError = \case
  ReadLicensesErrorUnreadable file err ->
    unwords ["Could not read the licenses in", concat [fromAbsFile file, ":"], err]
  ReadLicensesErrorUnparseable file err ->
    unwords ["Could not parse the licenses in", concat [fromAbsFile file, ":"], err]
  ReadLicensesErrorInvalid file err ->
    unwords ["The licenses in", fromAbsFile file, "are not valid:", err]

-- | The licenses a file holds, which must be valid, so that a program can
-- rely on what the check promises of them.
readLicenses :: Path Abs File -> IO (Either ReadLicensesError Licenses)
readLicenses file = do
  -- Read strictly, so that whatever reading it raises is caught here.
  readResult <- try (SB.readFile (fromAbsFile file))
  pure $ case readResult of
    Left err -> Left (ReadLicensesErrorUnreadable file (displayException (err :: IOException)))
    Right contents -> case eitherDecodeJSONViaCodec (LB.fromStrict contents) of
      Left err -> Left (ReadLicensesErrorUnparseable file err)
      Right licenses -> case prettyValidate licenses of
        Left err -> Left (ReadLicensesErrorInvalid file err)
        Right checked -> Right checked
