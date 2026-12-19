{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Each license by its name: what licensure knows it says, or what the
-- policy declares it asks.
module Licensure.Licenses
  ( licenseFor,
    licenseUnder,
    declaredLicense,
    Refusal (..),
    combinationRefusal,
    ownVersionRefusal,
  )
where

import qualified Data.Map.Strict as Map
import Licensure.License
import Licensure.License.Advertising
import Licensure.License.Apache
import Licensure.License.Content
import Licensure.License.Exception
import Licensure.License.GPL
import Licensure.License.LGPL
import Licensure.License.Permissive
import Licensure.License.Strong
import Licensure.License.Weak
import Licensure.LicenseName
import Licensure.Policy

-- [check:ref GoldenLicenseObligations]
{-# ANN licenseFor ("DisableMutations" :: String) #-}

-- | The terms of a license licensure knows, if it knows it.
-- A license with an exception is known only when both are known and the
-- exception is one to that license.
licenseFor :: LicenseName -> Maybe License
licenseFor = \case
  LicenseName0BSD -> Just bsd0Clause
  LicenseNameAGPL3Only -> Just agpl3Only
  LicenseNameAGPL3OrLater -> Just agpl3OrLater
  LicenseNameApache2 -> Just apache2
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
  LicenseNameRefHPSGISTL -> Just hpSGISTL
  LicenseNameRefMITSIPB -> Just mitSIPB
  LicenseNameRefRPIRC4 -> Just rpiRC4
  LicenseNameRefCostelloPunycode -> Just costelloPunycode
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
  LicenseNameMPL2NoCopyleftException -> Just mpl2NoCopyleftException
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
  LicenseNameWith name excepted ->
    let exception = exceptionFor excepted
     in if name `elem` exceptionLicenses exception
          then (`withException` exception) <$> licenseFor name
          else Nothing
  LicenseNameOther _ -> Nothing

-- | What an exception licensure knows adds to the license it is an exception
-- to.
exceptionFor :: ExceptionName -> Exception
exceptionFor = \case
  ExceptionNameBison22 -> bisonException22
  ExceptionNameGCC20 -> gccException20
  ExceptionNameGCC31 -> gccException31
  ExceptionNameLLVM -> llvmException

-- [check:ref GoldenLicenseObligations]
{-# ANN licenseUnder ("DisableMutations" :: String) #-}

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
          licenseWholeGrants = [],
          licenseVersions = []
        }

-- [check:ref GoldenLicenseObligations]
{-# ANN declaredLicense ("DisableMutations" :: String) #-}

-- | A license the policy declares: it permits every act and every whole, and
-- asks at most that its notice is shown.
declaredLicense :: LicenseName -> LicenseTerms -> License
declaredLicense name terms =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "the policy",
            case licenseTermsAsks terms of
              AsksNotice -> [clause "the policy" conveyed (obliges (ObligationShown ShownNotice))]
              AsksNothing -> []
          ],
      licenseWholeGrants = [permitsWholeUnder "the policy" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }

-- | That code under a license may not be part of a whole offered under
-- another.
data Refusal = Refusal
  { refusalLicense :: !LicenseName,
    -- | What every version it may be used under, in that form, permits a whole
    -- to be offered under.
    -- None of it permits the license refused, and it may be empty.
    refusalGrants :: ![WholeGrant]
  }
  deriving (Show, Eq)

-- [check:ref GoldenLicenseRefusals]
{-# ANN combinationRefusal ("DisableMutations" :: String) #-}

-- | Why code under one license, in a form, may not be part of a whole offered
-- under another, if it may not.
-- It may be when some version it may be used under is a version the whole
-- may be offered under, or when a whole grant of some version it may be used
-- under, in that form, permits one of the versions the whole may be offered
-- under.
combinationRefusal :: Policy -> Form -> LicenseName -> LicenseName -> Maybe Refusal
combinationRefusal policy = refusalAmong (\license -> license : licenseVersions (licenseUnder policy license)) policy

-- | Why code under one license, in a form, may not be part of a whole offered
-- under another, as 'combinationRefusal' says, but taking each license only
-- in its own version, without the later versions it may be used under
-- instead.
ownVersionRefusal :: Policy -> Form -> LicenseName -> LicenseName -> Maybe Refusal
ownVersionRefusal policy = refusalAmong (ownVersions policy) policy

-- | The names of a license that say what it says: itself, and the versions it
-- may be used under instead that differ only in their names, such as the
-- "only" license of an "or later" license's own version.
ownVersions :: Policy -> LicenseName -> [LicenseName]
ownVersions policy name =
  let license = licenseUnder policy name
   in name : filter (sameTerms license . licenseUnder policy) (licenseVersions license)

-- [check:ref GoldenLicenseRefusals]
{-# ANN refusalAmong ("DisableMutations" :: String) #-}

-- | Why code under one license, in a form, may not be part of a whole offered
-- under another, taking each license to be usable under the versions given.
refusalAmong :: (LicenseName -> [LicenseName]) -> Policy -> Form -> LicenseName -> LicenseName -> Maybe Refusal
refusalAmong versionsOf policy form name target =
  let wholeVersions = versionsOf target
      -- An exception only adds permissions to the license it is an exception
      -- to, so what it covers may be used under that license without it.
      usedUnder =
        versionsOf name ++ case name of
          LicenseNameWith base _ -> versionsOf base
          -- [allow:HsNoCatchAllOwnSum] Only a license with an exception has one
          -- without it, whatever licenses are added.
          _ -> []
      grants = concatMap (\version -> wholeGrants (licenseUnder policy version) form) usedUnder
      grantsWhole :: WholeGrant -> Bool
      grantsWhole grant = case wholeGrantLicenses grant of
        WholeLicensesAny -> True
        WholeLicensesOnly licenses -> any (`elem` licenses) wholeVersions
   in if any (`elem` wholeVersions) usedUnder || any grantsWhole grants
        then Nothing
        else
          Just
            Refusal
              { refusalLicense = name,
                refusalGrants = grants
              }
