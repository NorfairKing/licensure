{-# LANGUAGE OverloadedStrings #-}

-- | Licenses that ask for the source of their own files, but nothing of what
-- those are part of.
module Licensure.License.Weak
  ( mpl2,
    artistic1,
    artistic1Perl,
    artistic2,
  )
where

import Licensure.License
import Licensure.License.GPL (gpl2Family)
import Licensure.LicenseName

mpl2 :: License
mpl2 =
  License
    { licenseName = LicenseNameMPL2,
      licenseClauses =
        concat
          [ permitsEverything "§2.1",
            [ clause "§3.4" conveyed (obliges ObligationNotice),
              clause "§3.2(a)" conveyed (obliges ObligationSource)
            ]
          ],
      -- §3.3 names the GPL as a secondary license.
      licenseCombinesInto = CombinesIntoOnly gpl2Family,
      licenseVersions = []
    }

-- | Version 1 of the Artistic License, which lets what it covers be
-- distributed as programs with where to get its source, which comes along
-- with it here.
artistic1Clauses :: [Clause]
artistic1Clauses =
  concat
    [ permitsEverything "§1, §3 and §4",
      [ clause "§1" conveyed (obliges ObligationNotice),
        clause "§4(a)" conveyed (obliges ObligationSource),
        clause "§3" (conveyed .&& modified) (obliges ObligationChangesStated)
      ]
    ]

artistic1 :: License
artistic1 =
  License
    { licenseName = LicenseNameArtistic1,
      licenseClauses = artistic1Clauses,
      licenseCombinesInto = CombinesIntoOnly [],
      licenseVersions = []
    }

artistic1Perl :: License
artistic1Perl =
  License
    { licenseName = LicenseNameArtistic1Perl,
      licenseClauses = artistic1Clauses,
      licenseCombinesInto = CombinesIntoOnly [],
      licenseVersions = []
    }

artistic2 :: License
artistic2 =
  License
    { licenseName = LicenseNameArtistic2,
      licenseClauses =
        concat
          [ permitsEverything "§1 to §8",
            [ clause "§2" conveyed (obliges ObligationNotice),
              clause "§5 and §6" conveyed (obliges ObligationSource),
              clause "§4" (conveyed .&& modified) (obliges ObligationChangesStated)
            ]
          ],
      -- §4(c)(ii) lets a modified version be distributed under the GPL.
      licenseCombinesInto = CombinesIntoOnly gpl2Family,
      licenseVersions = []
    }
