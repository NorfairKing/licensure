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

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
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
            [ clause "§3(a)" conveyed (obliges (ObligationShown ShownNotice)),
              clause "§3(a)(1)(B)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              clause "§3(a), as §1(i) counts making it available as sharing it" (notC conveyed .&& networkInteraction) (obliges (ObligationShown ShownNotice)),
              clause "§3(a)(1)(B), as §1(i) counts making it available as sharing it" (notC conveyed .&& networkInteraction .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              clause "§2(a)(5)(B) and §3(a)(4)" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
              clause "§2(a)(5)(B) and §3(a)(4), as §1(i) counts making it available as sharing it" (notC conveyed .&& networkInteraction) (obliges (ObligationAttested AttestedNoFurtherRestrictions))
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
            [ clause "condition 2" conveyed (obliges (ObligationShown ShownNotice)),
              clause "condition 1" (conveyed .&& commercial) (obliges (ObligationAttested AttestedNotSoldAlone)),
              clause "condition 3" (conveyed .&& modified) (obliges (ObligationAttested AttestedDistinctName)),
              clause "condition 4" (advertised .&& modified) (obliges (ObligationAttested AttestedNoEndorsement)),
              clause "condition 5" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions))
            ]
          ],
      licenseWholeGrants = [],
      licenseVersions = []
    }
