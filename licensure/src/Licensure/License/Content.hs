{-# LANGUAGE OverloadedStrings #-}

-- | Licenses for works other than code.
module Licensure.License.Content
  ( ccBY4,
    ofl11,
  )
where

import Licensure.License
import Licensure.License.GPL (gpl2Family)
import Licensure.LicenseName

{-# ANN module ("DisableMutations" :: String) #-}

-- | Creative Commons' Attribution 4.0, whose conditions bind sharing what it
-- covers, which its §1(i) counts making it available to the public as, so
-- that they bind towards those who use it over a network as well.
ccBY4 :: License
ccBY4 =
  License
    { licenseName = LicenseNameCCBY4,
      licenseClauses =
        concat
          [ permitsEverything "§2(a)",
            [ clause "§3(a)" conveyed (obliges ObligationNotice),
              clause "§3(a)(1)(B)" (conveyed .&& modified) (obliges ObligationChangesMarked),
              clause "§3(a), as §1(i) counts making it available as sharing it" (notC conveyed .&& networkInteraction) (obliges ObligationNotice),
              clause "§3(a)(1)(B), as §1(i) counts making it available as sharing it" (notC conveyed .&& networkInteraction .&& modified) (obliges ObligationChangesMarked),
              clause "§2(a)(5)(B) and §3(a)(4)" conveyed (obliges ObligationNoFurtherRestrictions),
              clause "§2(a)(5)(B) and §3(a)(4), as §1(i) counts making it available as sharing it" (notC conveyed .&& networkInteraction) (obliges ObligationNoFurtherRestrictions)
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "§2(a)(1)(B) and §3(a)(4)" WholeFormsAny (WholeLicensesOnly gpl2Family)],
      licenseVersions = []
    }

-- | The SIL Open Font License, whose condition 5 asks that what it covers is
-- distributed under it alone, so that it may be part of no whole under
-- another license, and under no further terms of ours.
-- Its condition 1 forbids selling it by itself, which licensure cannot tell
-- from selling it with what it is part of, and its condition 3 reserves its
-- Reserved Font Names, which it cannot see, from modified versions.
ofl11 :: License
ofl11 =
  License
    { licenseName = LicenseNameOFL11,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause "condition 2" conveyed (obliges ObligationNotice),
              clause "condition 1" (conveyed .&& commercial) (obliges ObligationNotSoldAlone),
              clause "condition 3" (conveyed .&& modified) (obliges ObligationDistinctName),
              clause "condition 4" (advertised .&& modified) (obliges ObligationNoEndorsement),
              clause "condition 5" conveyed (obliges ObligationNoFurtherRestrictions)
            ]
          ],
      licenseWholeGrants = [],
      licenseVersions = []
    }
