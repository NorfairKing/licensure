{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The licenses licensure knows, by the names nixpkgs and SPDX give them.
-- What each obliges us to is in "Licensure.Obligation".
module Licensure.License
  ( License (..),
    knownLicenses,
    renderLicense,
    parseLicense,
    licensesNamedBy,
  )
where

import Autodocodec
import Data.Char (isAlphaNum, toUpper)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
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
  | -- | The RC4 of Rensselaer Polytechnic Institute in krb5, which states no
    -- license beside its copyright, and which krb5 distributes as part of
    -- itself, under its own permissive terms.
    LicenseRefRPIRC4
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
  | LicenseArtistic1
  | LicenseArtistic1Perl
  | LicenseArtistic2
  | LicenseBlessing
  | LicenseBoehmGC
  | LicenseBSD2ClauseViews
  | LicenseBSD43Tahoe
  | LicenseEUPL12
  | LicenseGPL1OrLater
  | LicenseInfoZIP
  | LicensePython2
  | LicenseRSAMD
  | LicenseSleepycat
  | LicenseSpencer86
  | LicenseSpencer99
  | LicenseTCL
  | LicenseTTWL
  | LicenseUnicodeDFS2015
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
    LicenseRefRPIRC4,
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
    LicenseZlib,
    LicenseArtistic1,
    LicenseArtistic1Perl,
    LicenseArtistic2,
    LicenseBlessing,
    LicenseBoehmGC,
    LicenseBSD2ClauseViews,
    LicenseBSD43Tahoe,
    LicenseEUPL12,
    LicenseGPL1OrLater,
    LicenseInfoZIP,
    LicensePython2,
    LicenseRSAMD,
    LicenseSleepycat,
    LicenseSpencer86,
    LicenseSpencer99,
    LicenseTCL,
    LicenseTTWL,
    LicenseUnicodeDFS2015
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
  LicenseRefRPIRC4 -> "LicenseRef-RPI-RC4"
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
  LicenseArtistic1 -> "Artistic-1.0"
  LicenseArtistic1Perl -> "Artistic-1.0-Perl"
  LicenseArtistic2 -> "Artistic-2.0"
  LicenseBlessing -> "blessing"
  LicenseBoehmGC -> "Boehm-GC"
  LicenseBSD2ClauseViews -> "BSD-2-Clause-Views"
  LicenseBSD43Tahoe -> "BSD-4.3TAHOE"
  LicenseEUPL12 -> "EUPL-1.2"
  LicenseGPL1OrLater -> "GPL-1.0-or-later"
  LicenseInfoZIP -> "Info-ZIP"
  LicensePython2 -> "Python-2.0"
  LicenseRSAMD -> "RSA-MD"
  LicenseSleepycat -> "Sleepycat"
  LicenseSpencer86 -> "Spencer-86"
  LicenseSpencer99 -> "Spencer-99"
  LicenseTCL -> "TCL"
  LicenseTTWL -> "TTWL"
  LicenseUnicodeDFS2015 -> "Unicode-DFS-2015"
  LicenseOther name -> name

-- | Total: what licensure does not know is another license.
parseLicense :: Text -> License
parseLicense name =
  let -- Identifiers SPDX deprecated, for the licenses they meant.
      deprecated :: [(Text, License)]
      deprecated =
        [ ("GPL-2.0", LicenseGPL2Only),
          ("GPL-3.0", LicenseGPL3Only),
          ("LGPL-2.0", LicenseLGPL2Only),
          ("LGPL-2.1", LicenseLGPL21Only),
          ("LGPL-3.0", LicenseLGPL3Only)
        ]
   in Map.findWithDefault (fromMaybe (LicenseOther name) (lookup name deprecated)) name knownByName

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
