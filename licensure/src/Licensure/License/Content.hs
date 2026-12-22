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

-- | Creative Commons Attribution 4.0.
-- Its conditions bind sharing, which its §1(i) defines as providing the
-- material to the public, or making it available for them to access.
-- licensure takes only giving or serving copies of it to share it, and not
-- running it as a service, which gives those who use the service none of
-- the material, only what running it makes.
ccBY4 :: License
ccBY4 =
  License
    { licenseName = LicenseNameCCBY4,
      licenseClauses =
        concat
          [ permitsEverything "§2(a)",
            [ clause "§3(a)" conveyed (obliges (ObligationShown ShownNotice)),
              clause "§3(a)(1)(B)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              clause "§2(a)(5)(B) and §3(a)(4)" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions))
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "§2(a)(1)(B) and §3(a)(4)" WholeFormsAny (WholeLicensesOnly gpl2Family)],
      licenseVersions = []
    }

-- | The SIL Open Font License, whose condition 5 asks that what it covers is
-- distributed under it alone, so that it may be part of no whole under
-- another license, and under no further terms of ours.
-- Its condition 1 forbids selling it by itself, which licensure cannot tell
-- apart from selling it with what it is part of.
-- Its condition 3 reserves its Reserved Font Names from modified versions,
-- and licensure cannot see which names those are.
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
