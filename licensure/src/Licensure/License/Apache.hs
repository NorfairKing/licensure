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
      licenseClauses =
        concat
          [ apache2Clauses always,
            -- It lets a whole that holds what it covers be offered under other
            -- terms as long as its own are kept, but its patent termination
            -- clause is a further restriction than version 2 of the GPL
            -- permits, though not version 3.
            [clause "§4" always (permitsWholeUnder (WholeLicensesOnly gpl3Family))]
          ],
      licenseVersions = []
    }

-- | LLVM's exception waives what Apache 2.0 asks of the portions of it that
-- compiling embeds in object code, and nothing else.
apache2WithLLVMException :: License
apache2WithLLVMException =
  License
    { licenseName = LicenseNameApache2WithLLVMException,
      licenseClauses = apache2Clauses (notC compiledIn) ++ [clause "the license and its exception" always (permitsWholeUnder WholeLicensesAny)],
      licenseVersions = []
    }
