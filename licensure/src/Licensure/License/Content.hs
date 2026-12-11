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

ccBY4 :: License
ccBY4 =
  License
    { licenseName = LicenseNameCCBY4,
      licenseClauses = permitsEverything "§2(a)" ++ [clause "§3(a)" conveyed (obliges ObligationNotice)],
      licenseCombinesInto = CombinesIntoOnly gpl2Family,
      licenseVersions = []
    }

-- | The SIL Open Font License, which licensure takes as combining into no
-- whole under another license.
ofl11 :: License
ofl11 =
  License
    { licenseName = LicenseNameOFL11,
      licenseClauses = permitsEverything "its permission notice" ++ [clause "condition 2" conveyed (obliges ObligationNotice)],
      licenseCombinesInto = CombinesIntoOnly [],
      licenseVersions = []
    }
