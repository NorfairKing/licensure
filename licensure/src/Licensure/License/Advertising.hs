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

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

advertisingLicense :: LicenseName -> Text -> Text -> Text -> License
advertisingLicense name noticeCitation advertisingCitation endorsementCitation =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause noticeCitation conveyed (obliges (ObligationShown ShownNotice)),
              clause advertisingCitation advertised (obliges (ObligationAttested AttestedAdvertisingAcknowledgement)),
              clause endorsementCitation advertised (obliges (ObligationAttested AttestedNoEndorsement))
            ]
          ],
      licenseWholeGrants = [],
      licenseVersions = []
    }

bsd4Clause :: License
bsd4Clause = advertisingLicense LicenseNameBSD4Clause "conditions 1 and 2" "condition 3" "condition 4"

bsd4ClauseUC :: License
bsd4ClauseUC = advertisingLicense LicenseNameBSD4ClauseUC "conditions 1 and 2" "condition 3" "condition 4"

-- | The license of 4.3BSD Tahoe, which grants redistribution and use, but
-- not modification, and asks that the documentation and other materials
-- related to that, which licensure takes those of everyone who receives or
-- uses what it covers to be, acknowledge the University of California.
bsd43Tahoe :: License
bsd43Tahoe =
  License
    { licenseName = LicenseNameBSD43Tahoe,
      licenseClauses =
        [ clause "its permission notice" always (permits ActRun),
          clause "its permission notice" always (permits ActConvey),
          clause "its permission notice" always (permits ActCombine),
          clause "that the notice is duplicated in all forms" conveyed (obliges (ObligationShown ShownNotice)),
          clause "that documentation and other materials acknowledge the University" (conveyed .|| networkInteraction) (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
          clause "that advertising materials acknowledge the University" advertised (obliges (ObligationAttested AttestedAdvertisingAcknowledgement)),
          clause "its permission notice" advertised (obliges (ObligationAttested AttestedNoEndorsement))
        ],
      licenseWholeGrants = [],
      licenseVersions = []
    }

-- | The licenses of OpenSSL and of SSLeay together.
-- OpenSSL's condition 6 asks every copy to retain its acknowledgement, which
-- its notice quotes, so the notice carries it.
-- Its condition 5 forbids calling a product derived from it OpenSSL, which
-- licensure takes what it is combined with or a modified version of it to
-- be.
-- SSLeay's condition 4 asks an acknowledgement of code specific to Windows,
-- which no build for Linux holds.
openSSL :: License
openSSL =
  let license = advertisingLicense LicenseNameOpenSSL "conditions 1 and 2" "condition 3" "condition 4"
   in license {licenseClauses = licenseClauses license ++ [clause "condition 5" (conveyed .&& (modified .|| combined)) (obliges (ObligationAttested AttestedDistinctName))]}

-- | The license of RSA's MD5, which grants copying and using what it covers,
-- which licensure takes to grant giving copies of it, and making and using
-- works derived from it, but not giving copies of those,
-- each as long as all material mentioning it identifies it as RSA's, in
-- words that differ for a derived work.
rsaMD :: License
rsaMD =
  License
    { licenseName = LicenseNameRSAMD,
      licenseClauses =
        [ clause "its license to copy and use it" always (permits ActRun),
          clause "its license to make and use derivative works" always (permits ActModify),
          clause "its license to copy and use it" always (permits ActCombine),
          clause "its license to copy and use it" (notC modified) (permits ActConvey),
          clause "that the notice is retained in copies" conveyed (obliges (ObligationShown ShownNotice)),
          clause "that material mentioning it identifies it as RSA's" ((conveyed .|| networkInteraction) .&& notC modified) (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
          clause "that material mentioning a derived work identifies it as derived from RSA's" ((conveyed .|| networkInteraction) .&& modified) (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
          clause "that material mentioning it identifies it as RSA's" advertised (obliges (ObligationAttested AttestedAdvertisingAcknowledgement))
        ],
      licenseWholeGrants = [],
      licenseVersions = []
    }
