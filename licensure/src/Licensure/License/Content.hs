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
              clause "§2(a)(1)(B) and §3(a)(4)" always (permitsWholeUnder (WholeLicensesOnly gpl2Family))
            ]
          ],
      licenseVersions = []
    }

-- | The SIL Open Font License, which licensure takes as permitting what it
-- covers to be part of no whole under another license.
ofl11 :: License
ofl11 =
  License
    { licenseName = LicenseNameOFL11,
      licenseClauses = permitsEverything "its permission notice" ++ [clause "condition 2" conveyed (obliges ObligationNotice)],
      licenseVersions = []
    }
