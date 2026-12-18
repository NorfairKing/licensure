{-# LANGUAGE OverloadedStrings #-}

-- | The GNU Lesser General Public Licenses, which let what loads their code
-- stay as it is, but ask that what it is compiled into can be relinked with a
-- modified version of it.
module Licensure.License.LGPL
  ( lgpl2Only,
    lgpl2OrLater,
    lgpl21Only,
    lgpl21OrLater,
    lgpl3Only,
    lgpl3OrLater,
  )
where

import Licensure.License
import Licensure.License.GPL (gpl2Family, gpl3Family)
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

-- | Which of versions 2 and 2.1 of the LGPL a license is: 2.1 offers what loads
-- the library a shared library mechanism in §6(b), and 2.0 asks of all that
-- the library is linked with that it can be relinked, which a loaded copy is
-- only where it can be replaced.
data LgplVersion
  = LgplVersion20
  | LgplVersion21

-- | Versions 2 and 2.1, which number their clauses alike: §1 is about copies
-- of its source, and §4 about copies in object form, which also come under
-- §1, and which ask for their source, which §0 says holds the scripts that
-- control its compilation and installation.
-- A modified library is to stay a library, its changes are to be under it,
-- and it is not to depend on what an application supplies, as §2(a), §2(c)
-- and §2(d) ask.
-- What it is linked with is a work that uses the Library, which §6 holds to
-- its conditions; licensure never relies on §7, which lets its code be part
-- of one library with other code on conditions of its own instead.
lgpl2Clauses :: LgplVersion -> [Clause]
lgpl2Clauses version =
  concat
    [ permitsEverything "§1, §2, §4 and §6",
      [ clause "§1" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice)),
        clause "§1 and §4" (conveyed .&& objectForm) (obliges (ObligationShown ShownNotice)),
        clause "§4" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
        clause "§0 and §4" (conveyed .&& objectForm) (obliges (ObligationAttested AttestedBuildScripts)),
        clause "§2(b)" (conveyed .&& modified) (obliges (ObligationShown ShownChangedFiles)),
        clause "§2(b)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDated)),
        clause "§2(a), §2(c) and §2(d)" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)),
        clause "§6(a)" (conveyed .&& compiledIn) (obliges (ObligationOfProgram OfProgramRelinkable)),
        case version of
          LgplVersion20 -> clause "§6(a), as what loads it relinks it" (conveyed .&& combined .&& notC compiledIn) (obliges (ObligationOfProgram OfProgramReplaceable))
          LgplVersion21 -> clause "§6(b)" (conveyed .&& combined .&& notC compiledIn) (obliges (ObligationOfProgram OfProgramReplaceable)),
        clause "§6" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramModificationPermitted)),
        clause "§6" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramRuntimeNotices)),
        clause "§10" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
        clause "§11" conveyed (obliges (ObligationAttested AttestedNoConflictingObligations))
      ]
    ]

-- | A version 2 license, which §3 lets code under it be offered under the GPL
-- instead.
lgpl2 :: LgplVersion -> LicenseName -> [LicenseName] -> License
lgpl2 version name versions =
  License
    { licenseName = name,
      licenseClauses = lgpl2Clauses version,
      -- It may be offered under the GPL 2 or a later version instead, which
      -- the GPL 3 lets be combined with the AGPL 3.
      licenseWholeGrants = [permitsWholeUnder "§3" WholeFormsAny (WholeLicensesOnly gpl2Family)],
      licenseVersions = versions
    }

lgpl2Only :: License
lgpl2Only = lgpl2 LgplVersion20 LicenseNameLGPL2Only []

lgpl2OrLater :: License
lgpl2OrLater = lgpl2 LgplVersion20 LicenseNameLGPL2OrLater [LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL21OrLater, LicenseNameLGPL3Only, LicenseNameLGPL3OrLater]

lgpl21Only :: License
lgpl21Only = lgpl2 LgplVersion21 LicenseNameLGPL21Only []

lgpl21OrLater :: License
lgpl21OrLater = lgpl2 LgplVersion21 LicenseNameLGPL21OrLater [LicenseNameLGPL21Only, LicenseNameLGPL3Only, LicenseNameLGPL3OrLater]

-- | Version 3, which is the GPL 3 with additional permissions, which the GPL's
-- §7 lets be removed, so that code under it may be offered under the GPL 3
-- instead.
-- What it is linked with is a Combined Work, which §4 holds to its
-- conditions; licensure never relies on §5, which lets its code be part of
-- one library with other code on conditions of its own instead.
lgpl3 :: LicenseName -> [LicenseName] -> License
lgpl3 name versions =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "GPL-3.0 §2, §4, §5 and §6",
            [ clause "GPL-3.0 §4 and §5" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice)),
              clause "GPL-3.0 §6" (conveyed .&& objectForm) (obliges (ObligationShown ShownNotice)),
              clause "GPL-3.0 §6" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
              clause "GPL-3.0 §1 and §6" (conveyed .&& objectForm) (obliges (ObligationAttested AttestedBuildScripts)),
              clause "GPL-3.0 §5(a)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              clause "GPL-3.0 §5(a)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDated)),
              clause "GPL-3.0 §5(c)" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)),
              clause "GPL-3.0 §5(d)" (conveyed .&& modified) (obliges (ObligationOfProgram OfProgramRuntimeNotices)),
              clause "§4(c)" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramRuntimeNotices)),
              clause "§4(d)" (conveyed .&& compiledIn) (obliges (ObligationOfProgram OfProgramRelinkable)),
              clause "§4(d)(1)" (conveyed .&& combined .&& notC compiledIn) (obliges (ObligationOfProgram OfProgramReplaceable)),
              clause "§4" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramModificationPermitted)),
              clause "GPL-3.0 §10" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
              clause "GPL-3.0 §11 and §12" conveyed (obliges (ObligationAttested AttestedNoConflictingObligations)),
              clause "§4(e)" (conveyed .&& objectForm .&& userProduct) (obliges (ObligationAttested AttestedInstallationInformation))
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "GPL-3.0 §7" WholeFormsAny (WholeLicensesOnly gpl3Family)],
      licenseVersions = versions
    }

lgpl3Only :: License
lgpl3Only = lgpl3 LicenseNameLGPL3Only []

lgpl3OrLater :: License
lgpl3OrLater = lgpl3 LicenseNameLGPL3OrLater [LicenseNameLGPL3Only]
