{-# LANGUAGE OverloadedStrings #-}

-- | The GNU General Public Licenses and the GNU Affero General Public
-- License, which make the whole of what their code is part of their own, and
-- the exceptions to them that let any program hold or link their code.
module Licensure.License.GPL
  ( gpl1OrLater,
    gpl2Only,
    gpl2OrLater,
    gpl3Only,
    gpl3OrLater,
    agpl3Only,
    agpl3OrLater,
    gpl2OnlyWithGCCException20,
    gpl2OrLaterWithGCCException20,
    gpl3OrLaterWithGCCException31,
    gpl3OrLaterWithBisonException22,
    gpl2Family,
    gpl3Family,
    excepted,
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

-- | Versions 1 and 2 of the GPL, which number their clauses alike.
gpl2Clauses :: LicenseName -> [Clause]
gpl2Clauses name =
  concat
    [ permitsEverything "§0, §1 and §2",
      [ clause "§1" conveyed (obliges ObligationNotice),
        clause "§3" conveyed (obliges ObligationSource),
        clause "§2(a)" (conveyed .&& modified) (obliges ObligationChangesStated),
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

-- | Version 3 of the GPL, which the AGPL numbers its clauses like.
gpl3Clauses :: LicenseName -> [Clause]
gpl3Clauses name =
  concat
    [ permitsEverything "§2",
      [ clause "§4" conveyed (obliges ObligationNotice),
        clause "§6" conveyed (obliges ObligationSource),
        clause "§5(a)" (conveyed .&& modified) (obliges ObligationChangesStated),
        clause "§5(c)" (conveyed .&& combined) (obliges (ObligationCombinedUnder name)),
        clause "§6" (conveyed .&& userProduct) (obliges ObligationInstallationInformation)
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

-- | A license whose exception lets any program hold or link its code under
-- any terms: what is compiled or loaded into other code owes nothing, and
-- what is handed on by itself owes what the license without its exception
-- asks.
excepted :: LicenseName -> [Clause] -> License
excepted name uncombined =
  License
    { licenseName = name,
      licenseClauses =
        permitsEverything "the license and its exception"
          ++ [ obligation {clauseCondition = clauseCondition obligation .&& notC combined}
             | obligation@Clause {clauseEffect = EffectObliges _} <- uncombined
             ]
          ++ [clause "the license and its exception" combined (permitsWholeUnder WholeLicensesAny)],
      licenseVersions = []
    }

-- | Code that any program may link, under the GPL 2 alone, such as libgit2.
gpl2OnlyWithGCCException20 :: License
gpl2OnlyWithGCCException20 = excepted LicenseNameGPL2OnlyWithGCCException20 (gpl2Clauses LicenseNameGPL2OnlyWithGCCException20)

-- | Code of the FSF that any program may link, such as libiberty's demangler
-- in libstdc++.
gpl2OrLaterWithGCCException20 :: License
gpl2OrLaterWithGCCException20 = excepted LicenseNameGPL2OrLaterWithGCCException20 (gpl2Clauses LicenseNameGPL2OrLaterWithGCCException20)

-- | The runtime of GCC, which its exception lets compiled programs carry
-- under any terms, and which licensure takes to cover the runtime libraries
-- shipped beside them as well.
gpl3OrLaterWithGCCException31 :: License
gpl3OrLaterWithGCCException31 = excepted LicenseNameGPL3OrLaterWithGCCException31 (gpl3Clauses LicenseNameGPL3OrLaterWithGCCException31)

-- | The skeleton of Bison, which its exception lets the parsers it generates
-- carry under any terms.
gpl3OrLaterWithBisonException22 :: License
gpl3OrLaterWithBisonException22 = excepted LicenseNameGPL3OrLaterWithBisonException22 (gpl3Clauses LicenseNameGPL3OrLaterWithBisonException22)
