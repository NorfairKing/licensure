{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Each license by its name: what licensure knows it says, or what the
-- policy declares it asks.
module Licensure.Licenses
  ( licenseFor,
    licenseUnder,
    declaredLicense,
    combinesInto,
  )
where

import qualified Data.Map.Strict as Map
import Licensure.License
import Licensure.License.Advertising
import Licensure.License.Apache
import Licensure.License.Content
import Licensure.License.GPL
import Licensure.License.LGPL
import Licensure.License.Permissive
import Licensure.License.Strong
import Licensure.License.Weak
import Licensure.LicenseName
import Licensure.Policy

-- | What a license licensure knows says.
licenseFor :: LicenseName -> Maybe License
licenseFor = \case
  LicenseName0BSD -> Just bsd0Clause
  LicenseNameAGPL3Only -> Just agpl3Only
  LicenseNameAGPL3OrLater -> Just agpl3OrLater
  LicenseNameApache2 -> Just apache2
  LicenseNameApache2WithLLVMException -> Just apache2WithLLVMException
  LicenseNameBeerware -> Just beerware
  LicenseNameBrianGladman3Clause -> Just brianGladman3Clause
  LicenseNameBSD2Clause -> Just bsd2Clause
  LicenseNameBSD3Clause -> Just bsd3Clause
  LicenseNameBSD4Clause -> Just bsd4Clause
  LicenseNameBSD4ClauseUC -> Just bsd4ClauseUC
  LicenseNameBSL1 -> Just bsl1
  LicenseNameBzip2106 -> Just bzip2106
  LicenseNameCC0 -> Just cc0
  LicenseNameCCBY4 -> Just ccBY4
  LicenseNameCurl -> Just curl
  LicenseNameGPL2Only -> Just gpl2Only
  LicenseNameGPL2OrLater -> Just gpl2OrLater
  LicenseNameGPL3Only -> Just gpl3Only
  LicenseNameGPL3OrLater -> Just gpl3OrLater
  LicenseNameGPL3OrLaterWithGCCException31 -> Just gpl3OrLaterWithGCCException31
  LicenseNameGPL2OrLaterWithGCCException20 -> Just gpl2OrLaterWithGCCException20
  LicenseNameGPL2OnlyWithGCCException20 -> Just gpl2OnlyWithGCCException20
  LicenseNameLGPL21OrLaterWithGCCException20 -> Just lgpl21OrLaterWithGCCException20
  LicenseNameRefHPSGISTL -> Just hpSGISTL
  LicenseNameRefMITSIPB -> Just mitSIPB
  LicenseNameRefRPIRC4 -> Just rpiRC4
  LicenseNameRefCostelloPunycode -> Just costelloPunycode
  LicenseNameGPL3OrLaterWithBisonException22 -> Just gpl3OrLaterWithBisonException22
  LicenseNameICU -> Just icu
  LicenseNameDtoa -> Just dtoa
  LicenseNameHPNDMarkusKuhn -> Just hpndMarkusKuhn
  LicenseNameISC -> Just isc
  LicenseNameLGPL2Only -> Just lgpl2Only
  LicenseNameLGPL2OrLater -> Just lgpl2OrLater
  LicenseNameLGPL21Only -> Just lgpl21Only
  LicenseNameLGPL21OrLater -> Just lgpl21OrLater
  LicenseNameLGPL3Only -> Just lgpl3Only
  LicenseNameLGPL3OrLater -> Just lgpl3OrLater
  LicenseNameMIT -> Just mit
  LicenseNameMIT0 -> Just mit0
  LicenseNameMPL2 -> Just mpl2
  LicenseNameNCSA -> Just ncsa
  LicenseNameOFL11 -> Just ofl11
  LicenseNameOpenSSL -> Just openSSL
  LicenseNamePostgreSQL -> Just postgreSQL
  LicenseNamePublicDomain -> Just publicDomain
  LicenseNameSunPro -> Just sunPro
  LicenseNameUnicode3 -> Just unicode3
  LicenseNameUnicodeDFS2016 -> Just unicodeDFS2016
  LicenseNameUnlicense -> Just unlicense
  LicenseNameWTFPL -> Just wtfpl
  LicenseNameX11 -> Just x11
  LicenseNameZlib -> Just zlib
  LicenseNameArtistic1 -> Just artistic1
  LicenseNameArtistic1Perl -> Just artistic1Perl
  LicenseNameArtistic2 -> Just artistic2
  LicenseNameBlessing -> Just blessing
  LicenseNameBoehmGC -> Just boehmGC
  LicenseNameBSD2ClauseViews -> Just bsd2ClauseViews
  LicenseNameBSD43Tahoe -> Just bsd43Tahoe
  LicenseNameEUPL12 -> Just eupl12
  LicenseNameGPL1OrLater -> Just gpl1OrLater
  LicenseNameInfoZIP -> Just infoZIP
  LicenseNamePython2 -> Just python2
  LicenseNameRSAMD -> Just rsaMD
  LicenseNameSleepycat -> Just sleepycat
  LicenseNameSpencer86 -> Just spencer86
  LicenseNameSpencer99 -> Just spencer99
  LicenseNameTCL -> Just tcl
  LicenseNameTTWL -> Just ttwl
  LicenseNameUnicodeDFS2015 -> Just unicodeDFS2015
  LicenseNameOther _ -> Nothing

-- | What a license says: what licensure knows it says, or else what the
-- policy declares it asks, or else that it permits nothing, because nobody
-- has read it.
licenseUnder :: Policy -> LicenseName -> License
licenseUnder policy name = case licenseFor name of
  Just license -> license
  Nothing -> case Map.lookup (renderLicenseName name) (policyLicenseTerms policy) of
    Just terms -> declaredLicense name terms
    Nothing ->
      License
        { licenseName = name,
          licenseClauses = [],
          licenseCombinesInto = CombinesIntoOnly [],
          licenseVersions = []
        }

-- | A license that the policy declares asks its notice or nothing, which
-- permits everything.
declaredLicense :: LicenseName -> LicenseTerms -> License
declaredLicense name terms =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "the policy",
            case licenseTermsAsks terms of
              AsksNotice -> [clause "the policy" conveyed (obliges ObligationNotice)]
              AsksNothing -> []
          ],
      licenseCombinesInto = CombinesIntoAny,
      licenseVersions = []
    }

-- | Whether code under one license may be part of a whole offered under
-- another: under any version the code may be used under, into that license
-- or any version a whole under it may be offered under instead.
combinesInto :: Policy -> LicenseName -> LicenseName -> Bool
combinesInto policy name target =
  let versionsOf :: LicenseName -> [LicenseName]
      versionsOf license = license : licenseVersions (licenseUnder policy license)
      into :: LicenseName -> LicenseName -> Bool
      into version wholeVersion =
        version == wholeVersion || case licenseCombinesInto (licenseUnder policy version) of
          CombinesIntoAny -> True
          CombinesIntoOnly targets -> wholeVersion `elem` targets
   in or [into version wholeVersion | version <- versionsOf name, wholeVersion <- versionsOf target]
