{-# LANGUAGE OverloadedStrings #-}

-- | The original BSD license and its descendants, whose advertising clause
-- binds all advertising that mentions what they cover, whoever sees it.
-- That clause is a further restriction than the GPL permits, so what they
-- cover combines into no whole under another license.
module Licensure.License.Advertising
  ( bsd4Clause,
    bsd4ClauseUC,
    bsd43Tahoe,
    openSSL,
    rsaMD,
  )
where

import Data.Text (Text)
import Licensure.License
import Licensure.LicenseName

advertisingLicense :: LicenseName -> Text -> Text -> License
advertisingLicense name noticeCitation advertisingCitation =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause noticeCitation conveyed (obliges ObligationNotice),
              clause advertisingCitation advertised (obliges ObligationAdvertisingAcknowledgement)
            ]
          ],
      licenseCombinesInto = CombinesIntoOnly [],
      licenseVersions = []
    }

bsd4Clause :: License
bsd4Clause = advertisingLicense LicenseNameBSD4Clause "condition 2" "condition 3"

bsd4ClauseUC :: License
bsd4ClauseUC = advertisingLicense LicenseNameBSD4ClauseUC "condition 2" "condition 3"

bsd43Tahoe :: License
bsd43Tahoe = advertisingLicense LicenseNameBSD43Tahoe "that the notice is duplicated in all forms" "that advertising materials acknowledge the University"

-- | The licenses of OpenSSL and of SSLeay together.
openSSL :: License
openSSL = advertisingLicense LicenseNameOpenSSL "condition 2" "condition 3"

rsaMD :: License
rsaMD = advertisingLicense LicenseNameRSAMD "that the notice is retained in copies" "that material mentioning it identifies it as RSA's"
