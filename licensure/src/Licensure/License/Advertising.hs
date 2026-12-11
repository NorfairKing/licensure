{-# LANGUAGE OverloadedStrings #-}

-- | The original BSD license and its descendants, whose advertising clause
-- binds all advertising that mentions what they cover, whoever sees it.
-- That clause is a further restriction than the GPL permits, so none of
-- them permits what it covers to be part of a whole under another license.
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
      licenseVersions = []
    }

bsd4Clause :: License
bsd4Clause = advertisingLicense LicenseNameBSD4Clause "conditions 1 and 2" "condition 3"

bsd4ClauseUC :: License
bsd4ClauseUC = advertisingLicense LicenseNameBSD4ClauseUC "conditions 1 and 2" "condition 3"

bsd43Tahoe :: License
bsd43Tahoe = advertisingLicense LicenseNameBSD43Tahoe "that the notice is duplicated in all forms" "that advertising materials acknowledge the University"

-- | The licenses of OpenSSL and of SSLeay together.
-- OpenSSL's condition 6 asks every copy to retain its acknowledgement, which
-- its notice quotes, so the notice carries it.
-- SSLeay's condition 4 asks an acknowledgement of code specific to Windows,
-- which no build for Linux holds.
openSSL :: License
openSSL = advertisingLicense LicenseNameOpenSSL "conditions 1 and 2" "condition 3"

rsaMD :: License
rsaMD = advertisingLicense LicenseNameRSAMD "that the notice is retained in copies" "that material mentioning it identifies it as RSA's"
