{-# LANGUAGE OverloadedStrings #-}

-- | The GNU General Public Licenses and the GNU Affero General Public
-- License, which make the whole of what their code is part of their own.
module Licensure.License.GPL
  ( gpl1OrLater,
    gpl2Only,
    gpl2OrLater,
    gpl3Only,
    gpl3OrLater,
    agpl3Only,
    agpl3OrLater,
    gpl2Family,
    gpl3Family,
  )
where

import Licensure.License
import Licensure.LicenseName

-- | The licenses that make a whole their own, of version 2 or later of the
-- GPL family.
gpl2Family :: [LicenseName]
gpl2Family = LicenseNameGPL2Only : LicenseNameGPL2OrLater : gpl3Family

-- | The licenses that make a whole their own, of version 3 of the GPL family.
gpl3Family :: [LicenseName]
gpl3Family = [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]

-- | Versions 1 and 2 of the GPL, which number their clauses alike: §1 is
-- about copies of its source, and §3 about copies in object form, which
-- also come under §1, and which ask for their source.
gpl2Clauses :: LicenseName -> [Clause]
gpl2Clauses name =
  concat
    [ permitsEverything "§0 to §3",
      [ clause "§1" (conveyed .&& sourceForm) (obliges ObligationNotice),
        clause "§1 and §3" (conveyed .&& objectForm) (obliges ObligationNotice),
        clause "§3" (conveyed .&& objectForm) (obliges ObligationSource),
        clause "§2(a)" (conveyed .&& modified) (obliges ObligationChangedFiles),
        clause "§2(a)" (conveyed .&& modified) (obliges ObligationChangesDated),
        clause "§2(b)" (conveyed .&& combined) (obliges (ObligationCombinedUnder name))
      ]
    ]

gpl1OrLater :: License
gpl1OrLater =
  License
    { licenseName = LicenseNameGPL1OrLater,
      licenseClauses = gpl2Clauses LicenseNameGPL1OrLater,
      licenseVersions = [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater]
    }

gpl2Only :: License
gpl2Only =
  License
    { licenseName = LicenseNameGPL2Only,
      licenseClauses = gpl2Clauses LicenseNameGPL2Only,
      licenseVersions = []
    }

gpl2OrLater :: License
gpl2OrLater =
  License
    { licenseName = LicenseNameGPL2OrLater,
      licenseClauses = gpl2Clauses LicenseNameGPL2OrLater,
      licenseVersions = [LicenseNameGPL2Only, LicenseNameGPL3Only, LicenseNameGPL3OrLater]
    }

-- | That §13 of the GPL 3 permits its code to be combined with code under
-- the AGPL 3 into one work.
gplJointCombination :: Clause
gplJointCombination = clause "§13" combined (permitsWholeUnder (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]))

-- | Version 3 of the GPL, which the AGPL numbers its clauses like: §4 and §5
-- are about copies of its source, and §6 about copies in object form, which
-- it asks the source of besides what §4 and §5 ask.
gpl3Clauses :: LicenseName -> [Clause]
gpl3Clauses name =
  concat
    [ permitsEverything "§2, §4, §5 and §6",
      [ clause "§4 and §5" (conveyed .&& sourceForm) (obliges ObligationNotice),
        clause "§6" (conveyed .&& objectForm) (obliges ObligationNotice),
        clause "§6" (conveyed .&& objectForm) (obliges ObligationSource),
        clause "§5(a)" (conveyed .&& modified) (obliges ObligationChangesMarked),
        clause "§5(a)" (conveyed .&& modified) (obliges ObligationChangesDated),
        clause "§5(c)" (conveyed .&& combined) (obliges (ObligationCombinedUnder name)),
        clause "§6" (conveyed .&& objectForm .&& userProduct) (obliges ObligationInstallationInformation)
      ]
    ]

gpl3Only :: License
gpl3Only =
  License
    { licenseName = LicenseNameGPL3Only,
      licenseClauses = gpl3Clauses LicenseNameGPL3Only ++ [gplJointCombination],
      licenseVersions = []
    }

gpl3OrLater :: License
gpl3OrLater =
  License
    { licenseName = LicenseNameGPL3OrLater,
      licenseClauses = gpl3Clauses LicenseNameGPL3OrLater ++ [gplJointCombination],
      licenseVersions = [LicenseNameGPL3Only]
    }

-- | The GPL 3, and an offer of its source to everyone who interacts with a
-- modified version of it over a network, which a version combined with what
-- is ours is.
agpl3Clauses :: LicenseName -> [Clause]
agpl3Clauses name =
  let usedOverNetwork = networkInteraction .&& (combined .|| modified)
   in concat
        [ gpl3Clauses name,
          [ clause "§13" usedOverNetwork (obliges ObligationNetworkSource),
            clause "§13" (usedOverNetwork .&& combined .&& notC conveyed) (obliges (ObligationCombinedUnder name)),
            -- What the GPL 3 says of combining its code with the AGPL's, the
            -- other way around.
            clause "§13" combined (permitsWholeUnder (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater]))
          ]
        ]

agpl3Only :: License
agpl3Only =
  License
    { licenseName = LicenseNameAGPL3Only,
      licenseClauses = agpl3Clauses LicenseNameAGPL3Only,
      licenseVersions = []
    }

agpl3OrLater :: License
agpl3OrLater =
  License
    { licenseName = LicenseNameAGPL3OrLater,
      licenseClauses = agpl3Clauses LicenseNameAGPL3OrLater,
      licenseVersions = [LicenseNameAGPL3Only]
    }
