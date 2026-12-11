{-# LANGUAGE OverloadedStrings #-}

-- | The Apache License 2.0, which asks for its notice and that changes are
-- stated, and LLVM's exception to it.
module Licensure.License.Apache
  ( apache2,
    apache2WithLLVMException,
  )
where

import Licensure.License
import Licensure.License.GPL (gpl3Family)
import Licensure.LicenseName

apache2Clauses :: Condition -> [Clause]
apache2Clauses applies =
  concat
    [ permitsEverything "§2 and §3",
      [ clause "§4(a) and §4(d)" (applies .&& conveyed) (obliges ObligationNotice),
        clause "§4(b)" (applies .&& conveyed .&& modified) (obliges ObligationChangesStated)
      ]
    ]

apache2 :: License
apache2 =
  License
    { licenseName = LicenseNameApache2,
      licenseClauses = apache2Clauses always,
      -- Its patent termination clause is a further restriction than version
      -- 2 of the GPL permits, but not version 3.
      licenseCombinesInto = CombinesIntoOnly gpl3Family,
      licenseVersions = []
    }

-- | LLVM's exception waives what Apache 2.0 asks of the portions of it that
-- compiling embeds in object code, and nothing else.
apache2WithLLVMException :: License
apache2WithLLVMException =
  License
    { licenseName = LicenseNameApache2WithLLVMException,
      licenseClauses = apache2Clauses (notC compiledIn),
      licenseCombinesInto = CombinesIntoAny,
      licenseVersions = []
    }
