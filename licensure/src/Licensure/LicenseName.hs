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
    ExceptionName (..),
    renderExceptionName,
    parseExceptionName,
    licensesNamedBy,
  )
where

import Autodocodec
import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, toUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A license by its SPDX identifier, or where it has none, by nixpkgs' name
-- or a LicenseRef- name of licensure's own.
data LicenseName
  = LicenseName0BSD
  | LicenseNameAGPL3Only
  | LicenseNameAGPL3OrLater
  | LicenseNameApache2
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
  | -- | The license of Rich Salz's wildmatch in libgit2, which has no SPDX
    -- identifier.
    LicenseNameRefSalzWildmatch
  | -- | The license of Unicode's ConvertUTF in libgit2's ntlmclient, which
    -- has no SPDX identifier.
    LicenseNameRefUnicodeConvertUTF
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
  | -- | MPL 2.0 with its Exhibit B, which says what it covers is Incompatible
    -- With Secondary Licenses.
    LicenseNameMPL2NoCopyleftException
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
  | LicenseNameLibpng2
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
  | LicenseNameLsof
  | LicenseNameSleepycat
  | LicenseNameSpencer86
  | LicenseNameSpencer99
  | LicenseNameTCL
  | LicenseNameTTWL
  | LicenseNameUnicodeDFS2015
  | LicenseNameVim
  | LicenseNameOML
  | LicenseNameGFDL13OrLater
  | -- | A license with an exception to it, as SPDX writes with WITH.
    LicenseNameWith !LicenseName !ExceptionName
  | -- | Any other license or SPDX expression, by how nixpkgs or the user
    -- spells it, which is never how a known one is spelled.
    LicenseNameOther !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity LicenseName where
  validate = validateLicenseName

-- Its fields are a Text, which nothing outside the text library can make
-- invalid, and a license with an exception, whose whole spelling the check of
-- its spelling already covers.
-- So no test can make genericValidate fail here, and its mutants are
-- equivalent.
{-# ANN validateLicenseName ("DisableMutations" :: String) #-}
validateLicenseName :: LicenseName -> Validation
validateLicenseName license =
  mconcat
    [ genericValidate license,
      validateSpelledOneWay license
    ]

validateSpelledOneWay :: LicenseName -> Validation
validateSpelledOneWay = declare "It is spelled the one way it is parsed" . spelledOneWay

-- [check:ref GoldenLicenseNames]
{-# ANN spelledOneWay ("DisableMutations" :: String) #-}
spelledOneWay :: LicenseName -> Bool
spelledOneWay license = parseLicenseName (renderLicenseName license) == license

instance HasCodec LicenseName where
  codec = licenseNameCodec

-- [check:ref GoldenLicenseNames]
{-# ANN licenseNameCodec ("DisableMutations" :: String) #-}
licenseNameCodec :: JSONCodec LicenseName
licenseNameCodec = dimapCodec parseLicenseName renderLicenseName codec

-- [check:ref GoldenLicenseNames]
{-# ANN knownLicenseNames ("DisableMutations" :: String) #-}

-- | The licenses licensure knows, and the combinations of a license with an
-- exception that it has seen in use.
-- licensure also knows every unlisted combination of a known license with a
-- known exception to it.
knownLicenseNames :: [LicenseName]
knownLicenseNames =
  [ LicenseName0BSD,
    LicenseNameAGPL3Only,
    LicenseNameAGPL3OrLater,
    LicenseNameApache2,
    LicenseNameWith LicenseNameApache2 ExceptionNameLLVM,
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
    LicenseNameWith LicenseNameGPL3OrLater ExceptionNameGCC31,
    LicenseNameWith LicenseNameGPL2OrLater ExceptionNameGCC20,
    LicenseNameWith LicenseNameGPL2Only ExceptionNameGCC20,
    LicenseNameWith LicenseNameLGPL21OrLater ExceptionNameGCC20,
    LicenseNameRefHPSGISTL,
    LicenseNameRefMITSIPB,
    LicenseNameRefRPIRC4,
    LicenseNameRefCostelloPunycode,
    LicenseNameRefSalzWildmatch,
    LicenseNameRefUnicodeConvertUTF,
    LicenseNameWith LicenseNameGPL3OrLater ExceptionNameBison22,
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
    LicenseNameMPL2NoCopyleftException,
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
    LicenseNameLibpng2,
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
    LicenseNameLsof,
    LicenseNameSleepycat,
    LicenseNameSpencer86,
    LicenseNameSpencer99,
    LicenseNameTCL,
    LicenseNameTTWL,
    LicenseNameUnicodeDFS2015,
    LicenseNameVim,
    LicenseNameOML,
    LicenseNameGFDL13OrLater
  ]

-- [check:ref GoldenLicenseNames]
{-# ANN knownByName ("DisableMutations" :: String) #-}
knownByName :: Map Text LicenseName
knownByName = Map.fromList [(renderLicenseName license, license) | license <- knownLicenseNames]

-- [check:ref GoldenLicenseNames]
{-# ANN renderLicenseName ("DisableMutations" :: String) #-}
renderLicenseName :: LicenseName -> Text
renderLicenseName = \case
  LicenseName0BSD -> "0BSD"
  LicenseNameAGPL3Only -> "AGPL-3.0-only"
  LicenseNameAGPL3OrLater -> "AGPL-3.0-or-later"
  LicenseNameApache2 -> "Apache-2.0"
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
  LicenseNameRefHPSGISTL -> "LicenseRef-HP-SGI-STL"
  LicenseNameRefMITSIPB -> "LicenseRef-MIT-SIPB"
  LicenseNameRefRPIRC4 -> "LicenseRef-RPI-RC4"
  LicenseNameRefCostelloPunycode -> "LicenseRef-Costello-Punycode"
  LicenseNameRefSalzWildmatch -> "LicenseRef-Salz-Wildmatch"
  LicenseNameRefUnicodeConvertUTF -> "LicenseRef-Unicode-ConvertUTF"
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
  LicenseNameMPL2NoCopyleftException -> "MPL-2.0-no-copyleft-exception"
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
  LicenseNameLibpng2 -> "libpng-2.0"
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
  LicenseNameLsof -> "lsof"
  LicenseNameSleepycat -> "Sleepycat"
  LicenseNameSpencer86 -> "Spencer-86"
  LicenseNameSpencer99 -> "Spencer-99"
  LicenseNameTCL -> "TCL"
  LicenseNameTTWL -> "TTWL"
  LicenseNameUnicodeDFS2015 -> "Unicode-DFS-2015"
  LicenseNameVim -> "Vim"
  LicenseNameOML -> "OML"
  LicenseNameGFDL13OrLater -> "GFDL-1.3-or-later"
  LicenseNameWith license exception -> Text.pack (unwords [Text.unpack (renderLicenseName license), "WITH", Text.unpack (renderExceptionName exception)])
  LicenseNameOther name -> name

-- [check:ref GoldenLicenseNames]
{-# ANN parseLicenseName ("DisableMutations" :: String) #-}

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
          ("LGPL-3.0", LicenseNameLGPL3Only),
          ("AGPL-3.0", LicenseNameAGPL3Only),
          ("GPL-1.0+", LicenseNameGPL1OrLater),
          ("GPL-2.0+", LicenseNameGPL2OrLater),
          ("GPL-3.0+", LicenseNameGPL3OrLater),
          ("LGPL-2.0+", LicenseNameLGPL2OrLater),
          ("LGPL-2.1+", LicenseNameLGPL21OrLater),
          ("LGPL-3.0+", LicenseNameLGPL3OrLater)
        ]
      (base, withException) = Text.breakOn " WITH " name
      excepted :: Maybe LicenseName
      excepted = do
        exception <- Text.stripPrefix " WITH " withException >>= parseExceptionName
        pure (LicenseNameWith (parseLicenseName base) exception)
   in fromMaybe (LicenseNameOther name) (Map.lookup name knownByName <|> lookup name deprecated <|> excepted)

-- | An exception to a license, by its SPDX identifier.
-- What each does is in "Licensure.Licenses".
data ExceptionName
  = ExceptionNameBison22
  | ExceptionNameGCC20
  | ExceptionNameGCC31
  | ExceptionNameLLVM
  deriving (Show, Eq, Ord, Generic)

instance Validity ExceptionName

renderExceptionName :: ExceptionName -> Text
renderExceptionName = \case
  ExceptionNameBison22 -> "Bison-exception-2.2"
  ExceptionNameGCC20 -> "GCC-exception-2.0"
  ExceptionNameGCC31 -> "GCC-exception-3.1"
  ExceptionNameLLVM -> "LLVM-exception"

-- | What licensure does not know is no exception, so that a license with it
-- is another license, which permits nothing until it is declared.
parseExceptionName :: Text -> Maybe ExceptionName
parseExceptionName = \case
  "Bison-exception-2.2" -> Just ExceptionNameBison22
  "GCC-exception-2.0" -> Just ExceptionNameGCC20
  "GCC-exception-3.1" -> Just ExceptionNameGCC31
  "LLVM-exception" -> Just ExceptionNameLLVM
  _ -> Nothing

-- [check:ref GoldenLicenseFileNames]
{-# ANN licensesNamedBy ("DisableMutations" :: String) #-}

-- | The licenses that a license file's name says it is the text of, such as
-- LICENSE-MIT or UNLICENSE, where a source holds one for each license it
-- leaves a choice of.
-- A name like LICENSE or COPYING says none.
licensesNamedBy :: Text -> [LicenseName]
licensesNamedBy file =
  let normalise :: Text -> Text
      normalise = Text.map (\c -> if isAlphaNum c then toUpper c else '-')
      -- Only after a dot, which normalise does not keep, because a license's
      -- name can end in what an extension can be, as RSA-MD does.
      withoutExtension :: Text -> Text
      withoutExtension name =
        let upper = Text.map toUpper name
         in fromMaybe name (Text.stripSuffix ".MD" upper <|> Text.stripSuffix ".TXT" upper)
      withoutWord :: Text -> Text
      withoutWord name =
        let stripped =
              [rest | word <- ["LICENSE-", "LICENCE-", "COPYING-"], Just rest <- [Text.stripPrefix word name]]
                ++ [rest | word <- ["-LICENSE", "-LICENCE"], Just rest <- [Text.stripSuffix word name]]
         in case stripped of
              rest : _ -> rest
              [] -> name
      spelled = withoutWord (normalise (withoutExtension file))
      aliases :: [(Text, [LicenseName])]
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
        Nothing -> [license | license <- knownLicenseNames, normalise (renderLicenseName license) == spelled]
