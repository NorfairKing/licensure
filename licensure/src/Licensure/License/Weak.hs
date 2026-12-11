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
              -- Copies in source form are their own source, as §3.1 says.
              clause "§3.2(a)" (conveyed .&& objectForm) (obliges ObligationSource),
              -- Its secondary licenses are the GPL 2, the LGPL 2.1 and the AGPL
              -- 3, or later versions of them, of which the LGPL asks nothing of
              -- a whole, and so is left out.
              clause "§3.3" combined (permitsWholeUnder (WholeLicensesOnly gpl2Family))
            ]
          ],
      licenseVersions = []
    }

-- | Version 1 of the Artistic License, which lets what it covers be
-- distributed in object form with its source, which comes along with it
-- here, as one of the ways §4 offers.
artistic1Clauses :: [Clause]
artistic1Clauses =
  concat
    [ permitsEverything "§1, §3 and §4",
      [ clause "§1" conveyed (obliges ObligationNotice),
        clause "§4(b)" (conveyed .&& objectForm) (obliges ObligationSource),
        clause "§3" (conveyed .&& modified) (obliges ObligationChangesStated)
      ]
    ]

artistic1 :: License
artistic1 =
  License
    { licenseName = LicenseNameArtistic1,
      licenseClauses = artistic1Clauses,
      licenseVersions = []
    }

artistic1Perl :: License
artistic1Perl =
  License
    { licenseName = LicenseNameArtistic1Perl,
      licenseClauses = artistic1Clauses,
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
              clause "§5 and §6" (conveyed .&& objectForm) (obliges ObligationSource),
              clause "§4" (conveyed .&& modified) (obliges ObligationChangesStated),
              -- It lets a modified version be distributed under the GPL.
              clause "§4(c)(ii)" always (permitsWholeUnder (WholeLicensesOnly gpl2Family))
            ]
          ],
      licenseVersions = []
    }
