{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The licenses licensure knows, by the names nixpkgs and SPDX give them.
-- What each says is in "Licensure.Licenses".
module Licensure.LicenseName
  ( LicenseName (..),
    knownLicenseNames,
    renderLicenseName,
    parseLicenseName,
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
data LicenseName
  = LicenseName0BSD
  | LicenseNameAGPL3Only
  | LicenseNameAGPL3OrLater
  | LicenseNameApache2
  | -- | Apache 2.0 with LLVM's exception, which waives the attribution it
    -- asks for of what is compiled from it; licensure asks for the notice
    -- anyway, which costs nothing.
    LicenseNameApache2WithLLVMException
  | LicenseNameBeerware
  | LicenseNameBrianGladman3Clause
  | LicenseNameBSD2Clause
  | LicenseNameBSD3Clause
  | LicenseNameBSD4Clause
  | LicenseNameBSD4ClauseUC
  | LicenseNameBSL1
  | LicenseNameBzip2106
  | LicenseNameCC0
  | LicenseNameCCBY4
  | LicenseNameCurl
  | LicenseNameGPL2Only
  | LicenseNameGPL2OrLater
  | LicenseNameGPL3Only
  | LicenseNameGPL3OrLater
  | -- | The runtime of GCC, which compiled programs may carry under any terms.
    LicenseNameGPL3OrLaterWithGCCException31
  | -- | Code of the FSF that any program may link, such as libiberty's
    -- demangler in libstdc++.
    LicenseNameGPL2OrLaterWithGCCException20
  | -- | Code that any program may link, under GPL 2 alone, such as libgit2.
    LicenseNameGPL2OnlyWithGCCException20
  | -- | Code of the FSF that any program may link, such as glibc's soft-fp in
    -- libgcc.
    LicenseNameLGPL21OrLaterWithGCCException20
  | -- | The permission notice of the STL of HP and SGI in libstdc++, which has
    -- no SPDX identifier.
    LicenseNameRefHPSGISTL
  | -- | The permission notice of the com_err of MIT's SIPB in krb5, which has
    -- no SPDX identifier.
    LicenseNameRefMITSIPB
  | -- | The RC4 of Rensselaer Polytechnic Institute in krb5, which states no
    -- license beside its copyright, and which krb5 distributes as part of
    -- itself, under its own permissive terms.
    LicenseNameRefRPIRC4
  | -- | The permission notice of Adam M. Costello's Punycode code in libidn2,
    -- which has no SPDX identifier.
    LicenseNameRefCostelloPunycode
  | -- | The skeleton of Bison, which the parsers it generates carry, and
    -- which any program may hold under any terms.
    LicenseNameGPL3OrLaterWithBisonException22
  | LicenseNameICU
  | LicenseNameDtoa
  | -- | The permission notice of Markus Kuhn's wcwidth, which asks for
    -- nothing.
    LicenseNameHPNDMarkusKuhn
  | LicenseNameISC
  | LicenseNameLGPL2Only
  | LicenseNameLGPL2OrLater
  | LicenseNameLGPL21Only
  | LicenseNameLGPL21OrLater
  | LicenseNameLGPL3Only
  | LicenseNameLGPL3OrLater
  | LicenseNameMIT
  | LicenseNameMIT0
  | LicenseNameMPL2
  | LicenseNameNCSA
  | LicenseNameOFL11
  | -- | The licenses of OpenSSL and of SSLeay together, which ask for an
    -- acknowledgement in what advertises what holds their code.
    LicenseNameOpenSSL
  | LicenseNamePostgreSQL
  | -- | nixpkgs' name for code dedicated to the public domain, which has no
    -- SPDX identifier.
    LicenseNamePublicDomain
  | -- | The permission notice of Sun Microsystems on the math library of
    -- FreeBSD, which musl holds.
    LicenseNameSunPro
  | LicenseNameUnicode3
  | LicenseNameUnicodeDFS2016
  | LicenseNameUnlicense
  | LicenseNameWTFPL
  | LicenseNameX11
  | LicenseNameZlib
  | LicenseNameArtistic1
  | LicenseNameArtistic1Perl
  | LicenseNameArtistic2
  | LicenseNameBlessing
  | LicenseNameBoehmGC
  | LicenseNameBSD2ClauseViews
  | LicenseNameBSD43Tahoe
  | LicenseNameEUPL12
  | LicenseNameGPL1OrLater
  | LicenseNameInfoZIP
  | LicenseNamePython2
  | LicenseNameRSAMD
  | LicenseNameSleepycat
  | LicenseNameSpencer86
  | LicenseNameSpencer99
  | LicenseNameTCL
  | LicenseNameTTWL
  | LicenseNameUnicodeDFS2015
  | -- | Any other license or SPDX expression, by how nixpkgs or the user
    -- spells it, which is never how a known one is spelled.
    LicenseNameOther !Text
  deriving (Show, Eq, Ord, Generic)

-- [allow:HsValidateExtendsGeneric] Its only field is a Text, which nothing
-- outside the text library can make invalid, so genericValidate would check
-- nothing that a test, or a mutant, could ever tell apart.
instance Validity LicenseName where
  validate license =
    declare "It is spelled the one way it is parsed" $
      parseLicenseName (renderLicenseName license) == license

instance HasCodec LicenseName where
  codec = dimapCodec parseLicenseName renderLicenseName codec

knownLicenseNames :: [LicenseName]
knownLicenseNames =
  [ LicenseName0BSD,
    LicenseNameAGPL3Only,
    LicenseNameAGPL3OrLater,
    LicenseNameApache2,
    LicenseNameApache2WithLLVMException,
    LicenseNameBeerware,
    LicenseNameBrianGladman3Clause,
    LicenseNameBSD2Clause,
    LicenseNameBSD3Clause,
    LicenseNameBSD4Clause,
    LicenseNameBSD4ClauseUC,
    LicenseNameBSL1,
    LicenseNameBzip2106,
    LicenseNameCC0,
    LicenseNameCCBY4,
    LicenseNameCurl,
    LicenseNameGPL2Only,
    LicenseNameGPL2OrLater,
    LicenseNameGPL3Only,
    LicenseNameGPL3OrLater,
    LicenseNameGPL3OrLaterWithGCCException31,
    LicenseNameGPL2OrLaterWithGCCException20,
    LicenseNameGPL2OnlyWithGCCException20,
    LicenseNameLGPL21OrLaterWithGCCException20,
    LicenseNameRefHPSGISTL,
    LicenseNameRefMITSIPB,
    LicenseNameRefRPIRC4,
    LicenseNameRefCostelloPunycode,
    LicenseNameGPL3OrLaterWithBisonException22,
    LicenseNameICU,
    LicenseNameDtoa,
    LicenseNameHPNDMarkusKuhn,
    LicenseNameISC,
    LicenseNameLGPL2Only,
    LicenseNameLGPL2OrLater,
    LicenseNameLGPL21Only,
    LicenseNameLGPL21OrLater,
    LicenseNameLGPL3Only,
    LicenseNameLGPL3OrLater,
    LicenseNameMIT,
    LicenseNameMIT0,
    LicenseNameMPL2,
    LicenseNameNCSA,
    LicenseNameOFL11,
    LicenseNameOpenSSL,
    LicenseNamePostgreSQL,
    LicenseNamePublicDomain,
    LicenseNameSunPro,
    LicenseNameUnicode3,
    LicenseNameUnicodeDFS2016,
    LicenseNameUnlicense,
    LicenseNameWTFPL,
    LicenseNameX11,
    LicenseNameZlib,
    LicenseNameArtistic1,
    LicenseNameArtistic1Perl,
    LicenseNameArtistic2,
    LicenseNameBlessing,
    LicenseNameBoehmGC,
    LicenseNameBSD2ClauseViews,
    LicenseNameBSD43Tahoe,
    LicenseNameEUPL12,
    LicenseNameGPL1OrLater,
    LicenseNameInfoZIP,
    LicenseNamePython2,
    LicenseNameRSAMD,
    LicenseNameSleepycat,
    LicenseNameSpencer86,
    LicenseNameSpencer99,
    LicenseNameTCL,
    LicenseNameTTWL,
    LicenseNameUnicodeDFS2015
  ]

knownByName :: Map Text LicenseName
knownByName = Map.fromList [(renderLicenseName license, license) | license <- knownLicenseNames]

renderLicenseName :: LicenseName -> Text
renderLicenseName = \case
  LicenseName0BSD -> "0BSD"
  LicenseNameAGPL3Only -> "AGPL-3.0-only"
  LicenseNameAGPL3OrLater -> "AGPL-3.0-or-later"
  LicenseNameApache2 -> "Apache-2.0"
  LicenseNameApache2WithLLVMException -> "Apache-2.0 WITH LLVM-exception"
  LicenseNameBeerware -> "Beerware"
  LicenseNameBrianGladman3Clause -> "Brian-Gladman-3-Clause"
  LicenseNameBSD2Clause -> "BSD-2-Clause"
  LicenseNameBSD3Clause -> "BSD-3-Clause"
  LicenseNameBSD4Clause -> "BSD-4-Clause"
  LicenseNameBSD4ClauseUC -> "BSD-4-Clause-UC"
  LicenseNameBSL1 -> "BSL-1.0"
  LicenseNameBzip2106 -> "bzip2-1.0.6"
  LicenseNameCC0 -> "CC0-1.0"
  LicenseNameCCBY4 -> "CC-BY-4.0"
  LicenseNameCurl -> "curl"
  LicenseNameGPL2Only -> "GPL-2.0-only"
  LicenseNameGPL2OrLater -> "GPL-2.0-or-later"
  LicenseNameGPL3Only -> "GPL-3.0-only"
  LicenseNameGPL3OrLater -> "GPL-3.0-or-later"
  LicenseNameGPL3OrLaterWithGCCException31 -> "GPL-3.0-or-later WITH GCC-exception-3.1"
  LicenseNameGPL2OrLaterWithGCCException20 -> "GPL-2.0-or-later WITH GCC-exception-2.0"
  LicenseNameGPL2OnlyWithGCCException20 -> "GPL-2.0-only WITH GCC-exception-2.0"
  LicenseNameLGPL21OrLaterWithGCCException20 -> "LGPL-2.1-or-later WITH GCC-exception-2.0"
  LicenseNameRefHPSGISTL -> "LicenseRef-HP-SGI-STL"
  LicenseNameRefMITSIPB -> "LicenseRef-MIT-SIPB"
  LicenseNameRefRPIRC4 -> "LicenseRef-RPI-RC4"
  LicenseNameRefCostelloPunycode -> "LicenseRef-Costello-Punycode"
  LicenseNameGPL3OrLaterWithBisonException22 -> "GPL-3.0-or-later WITH Bison-exception-2.2"
  LicenseNameICU -> "ICU"
  LicenseNameDtoa -> "dtoa"
  LicenseNameHPNDMarkusKuhn -> "HPND-Markus-Kuhn"
  LicenseNameISC -> "ISC"
  LicenseNameLGPL2Only -> "LGPL-2.0-only"
  LicenseNameLGPL2OrLater -> "LGPL-2.0-or-later"
  LicenseNameLGPL21Only -> "LGPL-2.1-only"
  LicenseNameLGPL21OrLater -> "LGPL-2.1-or-later"
  LicenseNameLGPL3Only -> "LGPL-3.0-only"
  LicenseNameLGPL3OrLater -> "LGPL-3.0-or-later"
  LicenseNameMIT -> "MIT"
  LicenseNameMIT0 -> "MIT-0"
  LicenseNameMPL2 -> "MPL-2.0"
  LicenseNameNCSA -> "NCSA"
  LicenseNameOFL11 -> "OFL-1.1"
  LicenseNameOpenSSL -> "OpenSSL"
  LicenseNamePostgreSQL -> "PostgreSQL"
  LicenseNamePublicDomain -> "publicDomain"
  LicenseNameSunPro -> "SunPro"
  LicenseNameUnicode3 -> "Unicode-3.0"
  LicenseNameUnicodeDFS2016 -> "Unicode-DFS-2016"
  LicenseNameUnlicense -> "Unlicense"
  LicenseNameWTFPL -> "WTFPL"
  LicenseNameX11 -> "X11"
  LicenseNameZlib -> "Zlib"
  LicenseNameArtistic1 -> "Artistic-1.0"
  LicenseNameArtistic1Perl -> "Artistic-1.0-Perl"
  LicenseNameArtistic2 -> "Artistic-2.0"
  LicenseNameBlessing -> "blessing"
  LicenseNameBoehmGC -> "Boehm-GC"
  LicenseNameBSD2ClauseViews -> "BSD-2-Clause-Views"
  LicenseNameBSD43Tahoe -> "BSD-4.3TAHOE"
  LicenseNameEUPL12 -> "EUPL-1.2"
  LicenseNameGPL1OrLater -> "GPL-1.0-or-later"
  LicenseNameInfoZIP -> "Info-ZIP"
  LicenseNamePython2 -> "Python-2.0"
  LicenseNameRSAMD -> "RSA-MD"
  LicenseNameSleepycat -> "Sleepycat"
  LicenseNameSpencer86 -> "Spencer-86"
  LicenseNameSpencer99 -> "Spencer-99"
  LicenseNameTCL -> "TCL"
  LicenseNameTTWL -> "TTWL"
  LicenseNameUnicodeDFS2015 -> "Unicode-DFS-2015"
  LicenseNameOther name -> name

-- | Total: what licensure does not know is another license.
parseLicenseName :: Text -> LicenseName
parseLicenseName name =
  let -- Identifiers SPDX deprecated, for the licenses they meant.
      deprecated :: [(Text, LicenseName)]
      deprecated =
        [ ("GPL-2.0", LicenseNameGPL2Only),
          ("GPL-3.0", LicenseNameGPL3Only),
          ("LGPL-2.0", LicenseNameLGPL2Only),
          ("LGPL-2.1", LicenseNameLGPL21Only),
          ("LGPL-3.0", LicenseNameLGPL3Only)
        ]
   in Map.findWithDefault (fromMaybe (LicenseNameOther name) (lookup name deprecated)) name knownByName

-- | The licenses that a license file's name says it is the text of, such as
-- LICENSE-MIT or UNLICENSE, where a source holds one for each license it
-- leaves a choice of.
-- A name like LICENSE or COPYING says none.
licensesNamedBy :: Text -> [LicenseName]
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
      aliases :: [(String, [LicenseName])]
      aliases =
        [ ("APACHE", [LicenseNameApache2]),
          ("APACHE2", [LicenseNameApache2]),
          ("APACHE-2", [LicenseNameApache2]),
          ("BOOST", [LicenseNameBSL1]),
          ("BSL", [LicenseNameBSL1]),
          ("MPL", [LicenseNameMPL2]),
          ("UNICODE", [LicenseNameUnicode3, LicenseNameUnicodeDFS2016])
        ]
   in case lookup spelled aliases of
        Just licenses -> licenses
        Nothing -> [license | license <- knownLicenseNames, normalise (Text.unpack (renderLicenseName license)) == spelled]
