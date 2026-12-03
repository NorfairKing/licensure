{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The licenses licensure knows, and what each obliges whoever distributes
-- executables built from what it covers to do.
-- These are facts about the licenses, the same for every user, rather than a
-- policy.
module Licensure.License
  ( License (..),
    knownLicenses,
    renderLicense,
    parseLicense,
    LicenseObligations (..),
    licenseObligations,
    needsNotice,
    needsSource,
  )
where

import Autodocodec
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A license by its SPDX identifier, or by nixpkgs' name where it has none.
data License
  = License0BSD
  | LicenseAGPL3Only
  | LicenseAGPL3OrLater
  | LicenseApache2
  | LicenseBeerware
  | LicenseBrianGladman3Clause
  | LicenseBSD2Clause
  | LicenseBSD3Clause
  | LicenseBSD4Clause
  | LicenseBSD4ClauseUC
  | LicenseBSL1
  | LicenseBzip2106
  | LicenseCC0
  | LicenseCurl
  | LicenseGPL2Only
  | LicenseGPL2OrLater
  | LicenseGPL3Only
  | LicenseGPL3OrLater
  | LicenseISC
  | LicenseLGPL2Only
  | LicenseLGPL2OrLater
  | LicenseLGPL21Only
  | LicenseLGPL21OrLater
  | LicenseLGPL3Only
  | LicenseLGPL3OrLater
  | LicenseMIT
  | LicenseMIT0
  | LicenseMPL2
  | LicenseNCSA
  | LicenseOFL11
  | LicensePostgreSQL
  | -- | nixpkgs' name for code dedicated to the public domain, which has no
    -- SPDX identifier.
    LicensePublicDomain
  | LicenseUnlicense
  | LicenseX11
  | LicenseZlib
  | -- | Any other license or SPDX expression, by how nixpkgs or the user
    -- spells it, which is never how a known one is spelled.
    LicenseOther !Text
  deriving (Show, Eq, Ord, Generic)

-- [allow:HsValidateExtendsGeneric] Its only field is a Text, which nothing
-- outside the text library can make invalid, so genericValidate would check
-- nothing that a test, or a mutant, could ever tell apart.
instance Validity License where
  validate license =
    declare "It is spelled the one way it is parsed" $
      parseLicense (renderLicense license) == license

instance HasCodec License where
  codec = dimapCodec parseLicense renderLicense codec

knownLicenses :: [License]
knownLicenses =
  [ License0BSD,
    LicenseAGPL3Only,
    LicenseAGPL3OrLater,
    LicenseApache2,
    LicenseBeerware,
    LicenseBrianGladman3Clause,
    LicenseBSD2Clause,
    LicenseBSD3Clause,
    LicenseBSD4Clause,
    LicenseBSD4ClauseUC,
    LicenseBSL1,
    LicenseBzip2106,
    LicenseCC0,
    LicenseCurl,
    LicenseGPL2Only,
    LicenseGPL2OrLater,
    LicenseGPL3Only,
    LicenseGPL3OrLater,
    LicenseISC,
    LicenseLGPL2Only,
    LicenseLGPL2OrLater,
    LicenseLGPL21Only,
    LicenseLGPL21OrLater,
    LicenseLGPL3Only,
    LicenseLGPL3OrLater,
    LicenseMIT,
    LicenseMIT0,
    LicenseMPL2,
    LicenseNCSA,
    LicenseOFL11,
    LicensePostgreSQL,
    LicensePublicDomain,
    LicenseUnlicense,
    LicenseX11,
    LicenseZlib
  ]

knownByName :: Map Text License
knownByName = Map.fromList [(renderLicense license, license) | license <- knownLicenses]

renderLicense :: License -> Text
renderLicense = \case
  License0BSD -> "0BSD"
  LicenseAGPL3Only -> "AGPL-3.0-only"
  LicenseAGPL3OrLater -> "AGPL-3.0-or-later"
  LicenseApache2 -> "Apache-2.0"
  LicenseBeerware -> "Beerware"
  LicenseBrianGladman3Clause -> "Brian-Gladman-3-Clause"
  LicenseBSD2Clause -> "BSD-2-Clause"
  LicenseBSD3Clause -> "BSD-3-Clause"
  LicenseBSD4Clause -> "BSD-4-Clause"
  LicenseBSD4ClauseUC -> "BSD-4-Clause-UC"
  LicenseBSL1 -> "BSL-1.0"
  LicenseBzip2106 -> "bzip2-1.0.6"
  LicenseCC0 -> "CC0-1.0"
  LicenseCurl -> "curl"
  LicenseGPL2Only -> "GPL-2.0-only"
  LicenseGPL2OrLater -> "GPL-2.0-or-later"
  LicenseGPL3Only -> "GPL-3.0-only"
  LicenseGPL3OrLater -> "GPL-3.0-or-later"
  LicenseISC -> "ISC"
  LicenseLGPL2Only -> "LGPL-2.0-only"
  LicenseLGPL2OrLater -> "LGPL-2.0-or-later"
  LicenseLGPL21Only -> "LGPL-2.1-only"
  LicenseLGPL21OrLater -> "LGPL-2.1-or-later"
  LicenseLGPL3Only -> "LGPL-3.0-only"
  LicenseLGPL3OrLater -> "LGPL-3.0-or-later"
  LicenseMIT -> "MIT"
  LicenseMIT0 -> "MIT-0"
  LicenseMPL2 -> "MPL-2.0"
  LicenseNCSA -> "NCSA"
  LicenseOFL11 -> "OFL-1.1"
  LicensePostgreSQL -> "PostgreSQL"
  LicensePublicDomain -> "publicDomain"
  LicenseUnlicense -> "Unlicense"
  LicenseX11 -> "X11"
  LicenseZlib -> "Zlib"
  LicenseOther name -> name

-- | Total: what licensure does not know is another license.
parseLicense :: Text -> License
parseLicense name = Map.findWithDefault (LicenseOther name) name knownByName

-- | What distributing executables built from what a license covers obliges
-- us to do.
data LicenseObligations = LicenseObligations
  { -- | Show its notice: its copyright and license text.
    licenseObligationsNotice :: !Bool,
    -- | Make its source available along with the executables.
    licenseObligationsSource :: !Bool
  }
  deriving (Show, Eq)

-- | An other license is unknown, so it is taken to ask for everything: a
-- wrong guess the other way would breach it, while this one costs only a
-- notice and some disk space, or an override.
licenseObligations :: License -> LicenseObligations
licenseObligations = \case
  License0BSD -> asksNothing
  LicenseAGPL3Only -> asksBoth
  LicenseAGPL3OrLater -> asksBoth
  LicenseApache2 -> asksNotice
  LicenseBeerware -> asksNotice
  LicenseBrianGladman3Clause -> asksNotice
  LicenseBSD2Clause -> asksNotice
  LicenseBSD3Clause -> asksNotice
  LicenseBSD4Clause -> asksNotice
  LicenseBSD4ClauseUC -> asksNotice
  LicenseBSL1 -> asksNothing
  LicenseBzip2106 -> asksNotice
  LicenseCC0 -> asksNothing
  LicenseCurl -> asksNotice
  LicenseGPL2Only -> asksBoth
  LicenseGPL2OrLater -> asksBoth
  LicenseGPL3Only -> asksBoth
  LicenseGPL3OrLater -> asksBoth
  LicenseISC -> asksNotice
  LicenseLGPL2Only -> asksBoth
  LicenseLGPL2OrLater -> asksBoth
  LicenseLGPL21Only -> asksBoth
  LicenseLGPL21OrLater -> asksBoth
  LicenseLGPL3Only -> asksBoth
  LicenseLGPL3OrLater -> asksBoth
  LicenseMIT -> asksNotice
  LicenseMIT0 -> asksNothing
  LicenseMPL2 -> asksBoth
  LicenseNCSA -> asksNotice
  LicenseOFL11 -> asksNotice
  LicensePostgreSQL -> asksNotice
  LicensePublicDomain -> asksNothing
  LicenseUnlicense -> asksNothing
  LicenseX11 -> asksNotice
  -- Its notice may not be removed from a source distribution, and a binary
  -- one needs none.
  LicenseZlib -> asksNothing
  LicenseOther _ -> asksBoth

asksNothing :: LicenseObligations
asksNothing = LicenseObligations False False

asksNotice :: LicenseObligations
asksNotice = LicenseObligations True False

asksBoth :: LicenseObligations
asksBoth = LicenseObligations True True

-- | Whether distributing an executable under all of these licenses at once
-- asks for a notice.
needsNotice :: [License] -> Bool
needsNotice = any (licenseObligationsNotice . licenseObligations)

-- | Whether distributing an executable under all of these licenses at once
-- asks for its source to come with it, which is so for one under no license
-- at all.
needsSource :: [License] -> Bool
needsSource licenses =
  null licenses || any (licenseObligationsSource . licenseObligations) licenses
