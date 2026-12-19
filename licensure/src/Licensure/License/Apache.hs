{-# LANGUAGE OverloadedStrings #-}

-- | The Apache License 2.0, which asks for its notice and that changes are
-- stated.
module Licensure.License.Apache
  ( apache2,
  )
where

import Licensure.License
import Licensure.License.GPL (gpl3Family)
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

apache2 :: License
apache2 =
  License
    { licenseName = LicenseNameApache2,
      licenseClauses =
        concat
          [ permitsEverything "§2 and §3",
            [ clause "§4(a) and §4(d)" conveyed (obliges (ObligationShown ShownNotice)),
              clause "§4(c)" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice)),
              clause "§4(b)" (conveyed .&& modified) (obliges (ObligationShown ShownChangedFiles))
            ]
          ],
      -- Its §4 lets a whole that holds what it covers be offered under other
      -- terms as long as its own are kept.
      -- Of the licenses that make a whole their own, that is the GPL 3
      -- family: its patent termination clause is a further restriction than
      -- version 2 of the GPL permits.
      licenseWholeGrants = [permitsWholeUnder "§4" WholeFormsAny (WholeLicensesOnly gpl3Family)],
      licenseVersions = []
    }
