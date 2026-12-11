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

-- | Versions 2 and 2.1, which number their clauses alike: §1 is about copies
-- of its source, and §4 about copies in object form, which also come under
-- §1, and which ask for their source.
lgpl2Clauses :: [Clause]
lgpl2Clauses =
  concat
    [ permitsEverything "§1, §2, §4 and §6",
      [ clause "§1" (conveyed .&& sourceForm) (obliges ObligationNotice),
        clause "§1 and §4" (conveyed .&& objectForm) (obliges ObligationNotice),
        clause "§4" (conveyed .&& objectForm) (obliges ObligationSource),
        clause "§2(b)" (conveyed .&& modified) (obliges ObligationChangedFiles),
        clause "§2(b)" (conveyed .&& modified) (obliges ObligationChangesDated),
        clause "§6(a)" (conveyed .&& compiledIn) (obliges ObligationRelinkable),
        clause "§6" (conveyed .&& combined) (obliges ObligationModificationPermitted),
        -- It may be offered under the GPL 2 or a later version instead, which
        -- the GPL 3 lets be combined with the AGPL 3.
        clause "§3" always (permitsWholeUnder (WholeLicensesOnly gpl2Family))
      ]
    ]

-- | A version 2 license, which §3 lets code under it be offered under the GPL
-- instead.
lgpl2 :: LicenseName -> [LicenseName] -> License
lgpl2 name versions =
  License
    { licenseName = name,
      licenseClauses = lgpl2Clauses,
      licenseVersions = versions
    }

lgpl2Only :: License
lgpl2Only = lgpl2 LicenseNameLGPL2Only []

lgpl2OrLater :: License
lgpl2OrLater = lgpl2 LicenseNameLGPL2OrLater [LicenseNameLGPL2Only, LicenseNameLGPL21Only, LicenseNameLGPL21OrLater, LicenseNameLGPL3Only, LicenseNameLGPL3OrLater]

lgpl21Only :: License
lgpl21Only = lgpl2 LicenseNameLGPL21Only []

lgpl21OrLater :: License
lgpl21OrLater = lgpl2 LicenseNameLGPL21OrLater [LicenseNameLGPL21Only, LicenseNameLGPL3Only, LicenseNameLGPL3OrLater]

-- | Version 3, which is the GPL 3 with additional permissions, and which §2
-- lets code under it be offered under the GPL 3 instead.
lgpl3 :: LicenseName -> [LicenseName] -> License
lgpl3 name versions =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "GPL-3.0 §2, §4, §5 and §6",
            [ clause "GPL-3.0 §4 and §5" (conveyed .&& sourceForm) (obliges ObligationNotice),
              clause "GPL-3.0 §6" (conveyed .&& objectForm) (obliges ObligationNotice),
              clause "GPL-3.0 §6" (conveyed .&& objectForm) (obliges ObligationSource),
              clause "GPL-3.0 §5(a)" (conveyed .&& modified) (obliges ObligationChangesMarked),
              clause "GPL-3.0 §5(a)" (conveyed .&& modified) (obliges ObligationChangesDated),
              clause "§4(d)" (conveyed .&& compiledIn) (obliges ObligationRelinkable),
              clause "§4" (conveyed .&& combined) (obliges ObligationModificationPermitted),
              clause "§4(e)" (conveyed .&& objectForm .&& userProduct) (obliges ObligationInstallationInformation),
              clause "§2" always (permitsWholeUnder (WholeLicensesOnly gpl3Family))
            ]
          ],
      licenseVersions = versions
    }

lgpl3Only :: License
lgpl3Only = lgpl3 LicenseNameLGPL3Only []

lgpl3OrLater :: License
lgpl3OrLater = lgpl3 LicenseNameLGPL3OrLater [LicenseNameLGPL3Only]
