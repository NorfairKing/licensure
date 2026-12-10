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
    licensesNamedBy,
    LicenseObligations (..),
    licenseObligations,
    needsNotice,
    needsSource,
  )
where

import Autodocodec
import Data.Char (isAlphaNum, toUpper)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A license by its SPDX identifier, or by nixpkgs' name where it has none.
data License
  = License0BSD
  | LicenseAGPL3Only
  | LicenseAGPL3OrLater
  | LicenseApache2
  | -- | Apache 2.0 with LLVM's exception, which waives the attribution it
    -- asks for of what is compiled from it; licensure asks for the notice
    -- anyway, which costs nothing.
    LicenseApache2WithLLVMException
  | LicenseBeerware
  | LicenseBrianGladman3Clause
  | LicenseBSD2Clause
  | LicenseBSD3Clause
  | LicenseBSD4Clause
  | LicenseBSD4ClauseUC
  | LicenseBSL1
  | LicenseBzip2106
  | LicenseCC0
  | LicenseCCBY4
  | LicenseCurl
  | LicenseGPL2Only
  | LicenseGPL2OrLater
  | LicenseGPL3Only
  | LicenseGPL3OrLater
  | -- | The runtime of GCC, which compiled programs may carry under any terms.
    LicenseGPL3OrLaterWithGCCException31
  | -- | Code of the FSF that any program may link, such as libiberty's
    -- demangler in libstdc++.
    LicenseGPL2OrLaterWithGCCException20
  | -- | Code that any program may link, under GPL 2 alone, such as libgit2.
    LicenseGPL2OnlyWithGCCException20
  | -- | Code of the FSF that any program may link, such as glibc's soft-fp in
    -- libgcc.
    LicenseLGPL21OrLaterWithGCCException20
  | -- | The permission notice of the STL of HP and SGI in libstdc++, which has
    -- no SPDX identifier.
    LicenseRefHPSGISTL
  | -- | The permission notice of the com_err of MIT's SIPB in krb5, which has
    -- no SPDX identifier.
    LicenseRefMITSIPB
  | -- | The permission notice of Adam M. Costello's Punycode code in libidn2,
    -- which has no SPDX identifier.
    LicenseRefCostelloPunycode
  | -- | The skeleton of Bison, which the parsers it generates carry, and
    -- which any program may hold under any terms.
    LicenseGPL3OrLaterWithBisonException22
  | LicenseICU
  | LicenseDtoa
  | -- | The permission notice of Markus Kuhn's wcwidth, which asks for
    -- nothing.
    LicenseHPNDMarkusKuhn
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
  | -- | The licenses of OpenSSL and of SSLeay together, which ask for an
    -- acknowledgement in what advertises what holds their code.
    LicenseOpenSSL
  | LicensePostgreSQL
  | -- | nixpkgs' name for code dedicated to the public domain, which has no
    -- SPDX identifier.
    LicensePublicDomain
  | -- | The permission notice of Sun Microsystems on the math library of
    -- FreeBSD, which musl holds.
    LicenseSunPro
  | LicenseUnicode3
  | LicenseUnicodeDFS2016
  | LicenseUnlicense
  | LicenseWTFPL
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
    LicenseApache2WithLLVMException,
    LicenseBeerware,
    LicenseBrianGladman3Clause,
    LicenseBSD2Clause,
    LicenseBSD3Clause,
    LicenseBSD4Clause,
    LicenseBSD4ClauseUC,
    LicenseBSL1,
    LicenseBzip2106,
    LicenseCC0,
    LicenseCCBY4,
    LicenseCurl,
    LicenseGPL2Only,
    LicenseGPL2OrLater,
    LicenseGPL3Only,
    LicenseGPL3OrLater,
    LicenseGPL3OrLaterWithGCCException31,
    LicenseGPL2OrLaterWithGCCException20,
    LicenseGPL2OnlyWithGCCException20,
    LicenseLGPL21OrLaterWithGCCException20,
    LicenseRefHPSGISTL,
    LicenseRefMITSIPB,
    LicenseRefCostelloPunycode,
    LicenseGPL3OrLaterWithBisonException22,
    LicenseICU,
    LicenseDtoa,
    LicenseHPNDMarkusKuhn,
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
    LicenseOpenSSL,
    LicensePostgreSQL,
    LicensePublicDomain,
    LicenseSunPro,
    LicenseUnicode3,
    LicenseUnicodeDFS2016,
    LicenseUnlicense,
    LicenseWTFPL,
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
  LicenseApache2WithLLVMException -> "Apache-2.0 WITH LLVM-exception"
  LicenseBeerware -> "Beerware"
  LicenseBrianGladman3Clause -> "Brian-Gladman-3-Clause"
  LicenseBSD2Clause -> "BSD-2-Clause"
  LicenseBSD3Clause -> "BSD-3-Clause"
  LicenseBSD4Clause -> "BSD-4-Clause"
  LicenseBSD4ClauseUC -> "BSD-4-Clause-UC"
  LicenseBSL1 -> "BSL-1.0"
  LicenseBzip2106 -> "bzip2-1.0.6"
  LicenseCC0 -> "CC0-1.0"
  LicenseCCBY4 -> "CC-BY-4.0"
  LicenseCurl -> "curl"
  LicenseGPL2Only -> "GPL-2.0-only"
  LicenseGPL2OrLater -> "GPL-2.0-or-later"
  LicenseGPL3Only -> "GPL-3.0-only"
  LicenseGPL3OrLater -> "GPL-3.0-or-later"
  LicenseGPL3OrLaterWithGCCException31 -> "GPL-3.0-or-later WITH GCC-exception-3.1"
  LicenseGPL2OrLaterWithGCCException20 -> "GPL-2.0-or-later WITH GCC-exception-2.0"
  LicenseGPL2OnlyWithGCCException20 -> "GPL-2.0-only WITH GCC-exception-2.0"
  LicenseLGPL21OrLaterWithGCCException20 -> "LGPL-2.1-or-later WITH GCC-exception-2.0"
  LicenseRefHPSGISTL -> "LicenseRef-HP-SGI-STL"
  LicenseRefMITSIPB -> "LicenseRef-MIT-SIPB"
  LicenseRefCostelloPunycode -> "LicenseRef-Costello-Punycode"
  LicenseGPL3OrLaterWithBisonException22 -> "GPL-3.0-or-later WITH Bison-exception-2.2"
  LicenseICU -> "ICU"
  LicenseDtoa -> "dtoa"
  LicenseHPNDMarkusKuhn -> "HPND-Markus-Kuhn"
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
  LicenseOpenSSL -> "OpenSSL"
  LicensePostgreSQL -> "PostgreSQL"
  LicensePublicDomain -> "publicDomain"
  LicenseSunPro -> "SunPro"
  LicenseUnicode3 -> "Unicode-3.0"
  LicenseUnicodeDFS2016 -> "Unicode-DFS-2016"
  LicenseUnlicense -> "Unlicense"
  LicenseWTFPL -> "WTFPL"
  LicenseX11 -> "X11"
  LicenseZlib -> "Zlib"
  LicenseOther name -> name

-- | Total: what licensure does not know is another license.
parseLicense :: Text -> License
parseLicense name = Map.findWithDefault (LicenseOther name) name knownByName

-- | The licenses that a license file's name says it is the text of, such as
-- LICENSE-MIT or UNLICENSE, where a source holds one for each license it
-- leaves a choice of.
-- A name like LICENSE or COPYING says none.
licensesNamedBy :: Text -> [License]
licensesNamedBy file =
  let normalise :: String -> String
      normalise = map (\c -> if isAlphaNum c then toUpper c else '-')
      withoutExtension :: String -> String
      withoutExtension name = foldr (\extension rest -> maybe rest reverse (stripPrefix (reverse extension) (reverse name))) name ["-MD", "-TXT"]
      withoutWord :: String -> String
      withoutWord name =
        let stripped =
              [rest | word <- ["LICENSE-", "LICENCE-", "COPYING-"], Just rest <- [stripPrefix word name]]
                ++ [reverse rest | word <- ["ESNECIL-", "ECNECIL-"], Just rest <- [stripPrefix word (reverse name)]]
         in case stripped of
              rest : _ -> rest
              [] -> name
      spelled = withoutWord (withoutExtension (normalise (Text.unpack file)))
      aliases :: [(String, [License])]
      aliases =
        [ ("APACHE", [LicenseApache2]),
          ("APACHE2", [LicenseApache2]),
          ("APACHE-2", [LicenseApache2]),
          ("BOOST", [LicenseBSL1]),
          ("BSL", [LicenseBSL1]),
          ("MPL", [LicenseMPL2]),
          ("UNICODE", [LicenseUnicode3, LicenseUnicodeDFS2016])
        ]
   in case lookup spelled aliases of
        Just licenses -> licenses
        Nothing -> [license | license <- knownLicenses, normalise (Text.unpack (renderLicense license)) == spelled]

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
  LicenseApache2WithLLVMException -> asksNotice
  LicenseBeerware -> asksNotice
  LicenseBrianGladman3Clause -> asksNotice
  LicenseBSD2Clause -> asksNotice
  LicenseBSD3Clause -> asksNotice
  LicenseBSD4Clause -> asksNotice
  LicenseBSD4ClauseUC -> asksNotice
  LicenseBSL1 -> asksNothing
  LicenseBzip2106 -> asksNotice
  LicenseCC0 -> asksNothing
  LicenseCCBY4 -> asksNotice
  LicenseCurl -> asksNotice
  LicenseGPL2Only -> asksBoth
  LicenseGPL2OrLater -> asksBoth
  LicenseGPL3Only -> asksBoth
  LicenseGPL3OrLater -> asksBoth
  -- The exceptions let a program that combines this code, or a parser
  -- generated from it, carry it under any terms; licensure takes that to
  -- cover the runtime libraries shipped beside a program as well as those
  -- compiled into it, as distributions do, and asks for the notice anyway,
  -- which costs nothing.
  LicenseGPL3OrLaterWithGCCException31 -> asksNotice
  LicenseGPL2OrLaterWithGCCException20 -> asksNotice
  LicenseGPL2OnlyWithGCCException20 -> asksNotice
  LicenseLGPL21OrLaterWithGCCException20 -> asksNotice
  LicenseGPL3OrLaterWithBisonException22 -> asksNotice
  -- Each asks that its notice be kept, and nothing more.
  LicenseRefHPSGISTL -> asksNotice
  LicenseRefMITSIPB -> asksNotice
  LicenseRefCostelloPunycode -> asksNotice
  LicenseICU -> asksNotice
  LicenseDtoa -> asksNotice
  LicenseHPNDMarkusKuhn -> asksNothing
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
  LicenseOpenSSL -> asksNotice
  LicensePostgreSQL -> asksNotice
  LicensePublicDomain -> asksNothing
  LicenseSunPro -> asksNotice
  LicenseUnicode3 -> asksNotice
  LicenseUnicodeDFS2016 -> asksNotice
  LicenseUnlicense -> asksNothing
  LicenseWTFPL -> asksNothing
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
