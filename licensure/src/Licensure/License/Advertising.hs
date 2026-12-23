{-# LANGUAGE OverloadedStrings #-}

-- | The original BSD license and its descendants, whose advertising clause
-- binds all advertising that mentions what they cover, whoever sees it.
-- A whole offered under another license would not carry that clause, so
-- none of them permits what it covers to be part of one.
-- For the GPL family in particular, the clause is a further restriction than
-- the GPL permits.
module Licensure.License.Advertising
  ( bsd4Clause,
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

-- | The license of 4.3BSD Tahoe, which grants redistribution and use, but
-- not modification.
-- It asks that documentation and other materials related to that
-- acknowledge the University of California.
-- licensure takes those to be what we give or serve, such as the
-- documentation that comes with a copy, so that running it as a service,
-- which gives those who use it no such material, owes no acknowledgement.
-- Its copyright is the Regents' too, but their rescission of 1999, by which
-- BSD-4-Clause-UC asks no acknowledgement in advertising, quotes condition 3
-- of the four-clause license and deletes only "the foregoing paragraph":
-- that condition, which this text does not hold.
-- So licensure keeps every condition of this text, including that it grants
-- no modification, which the letter does not touch either.
bsd43Tahoe :: License
bsd43Tahoe =
  License
    { licenseName = LicenseNameBSD43Tahoe,
      licenseClauses =
        [ clause "its permission notice" always (permits ActRun),
          clause "its permission notice" always (permits ActConvey),
          clause "its permission notice" always (permits ActCombine),
          clause "that the notice is duplicated in all forms" conveyed (obliges (ObligationShown ShownNotice)),
          clause "that documentation and other materials acknowledge the University" conveyed (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
          clause "that advertising materials acknowledge the University" advertised (obliges (ObligationAttested AttestedAdvertisingAcknowledgement)),
          clause "its permission notice" advertised (obliges (ObligationAttested AttestedNoEndorsement))
        ],
      licenseWholeGrants = [],
      licenseVersions = []
    }

-- | The licenses of OpenSSL and of SSLeay together.
-- OpenSSL's condition 6 asks every copy to retain its acknowledgement, which
-- its notice quotes, so the notice carries it.
-- Its condition 5 forbids calling a product derived from it OpenSSL.
-- licensure counts what it is combined with, and a modified version of it, as
-- such a product.
-- SSLeay's condition 4 asks an acknowledgement of code specific to Windows,
-- which no build for Linux holds.
openSSL :: License
openSSL =
  let license = advertisingLicense LicenseNameOpenSSL "conditions 1 and 2" "condition 3" "condition 4"
   in license {licenseClauses = licenseClauses license ++ [clause "condition 5" (conveyed .&& (modified .|| combined)) (obliges (ObligationAttested AttestedDistinctName))]}

-- | The license of RSA's MD5, which grants copying and using what it covers,
-- and making and using works derived from it.
-- licensure takes copying to include giving copies of it, but not of a
-- derived work.
-- Each grant holds as long as all material mentioning it identifies it as
-- RSA's, in words that differ for a derived work.
-- licensure takes that material to be what we give or serve, such as the
-- documentation that comes with a copy, or a page that mentions it, so that
-- running it as a service, which gives those who use it no such material,
-- owes no acknowledgement.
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
          clause "that material mentioning it identifies it as RSA's" (conveyed .&& notC modified) (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
          clause "that material mentioning a derived work identifies it as derived from RSA's" (conveyed .&& modified) (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
          clause "that material mentioning it identifies it as RSA's" advertised (obliges (ObligationAttested AttestedAdvertisingAcknowledgement))
        ],
      licenseWholeGrants = [],
      licenseVersions = []
    }
