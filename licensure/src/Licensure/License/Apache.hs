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

{-# ANN module ("DisableMutations" :: String) #-}

apache2 :: License
apache2 =
  License
    { licenseName = LicenseNameApache2,
      licenseClauses =
        concat
          [ permitsEverything "§2 and §3",
            [ clause "§4(a) and §4(d)" conveyed (obliges ObligationNotice),
              clause "§4(c)" (conveyed .&& sourceForm) (obliges ObligationNotice),
              clause "§4(b)" (conveyed .&& modified) (obliges ObligationChangedFiles),
              -- It lets a whole that holds what it covers be offered under other
              -- terms as long as its own are kept, but its patent termination
              -- clause is a further restriction than version 2 of the GPL
              -- permits, though not version 3.
              clause "§4" always (permitsWholeUnder (WholeLicensesOnly gpl3Family))
            ]
          ],
      licenseVersions = []
    }
