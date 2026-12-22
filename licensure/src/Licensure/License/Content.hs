{-# LANGUAGE OverloadedStrings #-}

-- | Licenses for works other than code.
module Licensure.License.Content
  ( ccBY4,
    gfdl13OrLater,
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

-- | The GNU Free Documentation License 1.3, or any later version, of which
-- none is published, whose §1 grants using what it covers under its
-- conditions, which bind only copying and distributing it.
-- Its §2 lets unmodified copies be given, with it, the copyright notices and
-- its license notice, which its notice holds, and on no further conditions,
-- nor technical measures that obstruct reading or copying them.
-- Its §3 asks a Transparent copy along with, or at a place named with, more
-- than 100 Opaque copies, which licensure cannot count, so it takes every
-- copy in object form to be one of them, and the source to be that
-- Transparent copy.
-- Its §1 counts any work that contains what it covers as a Modified Version,
-- which §4 lets be given only under it alone, with a distinct title, a
-- History section that records the modification and more, which no licenses
-- page shows, so licensure permits giving no modified copy, and no program
-- that holds what it covers.
gfdl13OrLater :: License
gfdl13OrLater =
  License
    { licenseName = LicenseNameGFDL13OrLater,
      licenseClauses =
        [ clause "§1" always (permits ActRun),
          clause "§1" always (permits ActModify),
          clause "§1" always (permits ActCombine),
          clause "§2" (notC modified .&& notC combined) (permits ActConvey),
          clause "§2" conveyed (obliges (ObligationShown ShownNotice)),
          clause "§2" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
          clause "§3" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource))
        ],
      licenseWholeGrants = [],
      licenseVersions = []
    }
