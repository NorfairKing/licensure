{-# LANGUAGE OverloadedStrings #-}

-- | Licenses that ask for the source of their own files, but nothing of what
-- those are part of.
module Licensure.License.Weak
  ( mpl2,
    mpl2NoCopyleftException,
    artistic1,
    artistic1Perl,
    artistic2,
  )
where

import Data.Text (Text)
import Licensure.License
import Licensure.License.GPL (gpl2Family)
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

-- | What MPL 2.0 asks of what it covers, under either name it goes by.
mpl2Clauses :: [Clause]
mpl2Clauses =
  concat
    [ permitsEverything "§2.1",
      [ clause "§3.4" conveyed (obliges (ObligationShown ShownNotice)),
        -- Copies in source form are their own source, as §3.1 says.
        clause "§3.2(a)" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
        clause "§3.1 and §3.2(b)" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
        -- Modifications of what it covers are Covered Software, as §1.4
        -- and §1.10 say, which §3.1 asks to be under it.
        clause "§3.1" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed))
      ]
    ]

-- | MPL 2.0 without Exhibit B: a part named only MPL-2.0 is taken not to carry
-- it, because only the no-copyleft-exception name says a file does.
mpl2 :: License
mpl2 =
  License
    { licenseName = LicenseNameMPL2,
      licenseClauses = mpl2Clauses,
      -- Its secondary licenses are the GPL 2, the LGPL 2.1 and the AGPL 3, or
      -- later versions of them, of which the LGPL asks nothing of a whole, and
      -- so is left out.
      licenseWholeGrants = [permitsWholeUnder "§3.3" WholeFormsAny (WholeLicensesOnly gpl2Family)],
      licenseVersions = []
    }

-- | MPL 2.0 with the notice of its Exhibit B, which makes what it covers
-- Incompatible With Secondary Licenses, so that §3.3 lets it be part of no
-- whole under them.
mpl2NoCopyleftException :: License
mpl2NoCopyleftException =
  License
    { licenseName = LicenseNameMPL2NoCopyleftException,
      licenseClauses = mpl2Clauses,
      licenseWholeGrants = [],
      licenseVersions = []
    }

-- | Version 1 of the Artistic License.
-- Of the ways §4 offers to distribute it in object form, licensure takes the
-- one where its source is made available with it.
-- §5 forbids charging a fee for it itself, but lets it be distributed in a
-- commercial aggregate that does not advertise it as a product of our own;
-- licensure takes what is distributed to be such an aggregate, and any
-- advertising of it to possibly advertise it as our own.
artistic1Clauses :: Text -> [Clause]
artistic1Clauses endorsementCitation =
  concat
    [ [clause "§1, §3 and §4" always (permits act) | act <- [ActRun, ActModify, ActCombine]],
      [ clause "§1 and §4" (notC commercial) (permits ActConvey),
        clause "§5" (commercial .&& notC advertised) (permits ActConvey),
        clause "§1" conveyed (obliges (ObligationShown ShownNotice)),
        -- §5 lets it be charged for only in an aggregate, not by itself.
        clause "§5" (conveyed .&& commercial) (obliges (ObligationAttested AttestedNotSoldAlone)),
        clause "§4(b)" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
        clause "§3" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDiff)),
        clause "§3" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDated)),
        -- Such as making the changes Freely Available, or renaming what is
        -- not the Standard Version.
        clause "§3, at least one of (a) to (d)" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)),
        clause endorsementCitation advertised (obliges (ObligationAttested AttestedNoEndorsement))
      ]
    ]

artistic1 :: License
artistic1 =
  License
    { licenseName = LicenseNameArtistic1,
      licenseClauses = artistic1Clauses "§8",
      licenseWholeGrants = [],
      licenseVersions = []
    }

artistic1Perl :: License
artistic1Perl =
  License
    { licenseName = LicenseNameArtistic1Perl,
      licenseClauses = artistic1Clauses "§9",
      licenseWholeGrants = [],
      licenseVersions = []
    }

artistic2 :: License
artistic2 =
  License
    { licenseName = LicenseNameArtistic2,
      licenseClauses =
        concat
          [ [clause "§1 to §8" always (permits act) | act <- [ActRun, ActModify, ActCombine]],
            [ clause "§2 to §7" always (permits ActConvey),
              clause "§2" conveyed (obliges (ObligationShown ShownNotice)),
              -- §7 lets it be distributed in an aggregate that others are
              -- charged for, as long as no licensing fee is charged for it.
              clause "§7" (conveyed .&& commercial) (obliges (ObligationAttested AttestedNotSoldAlone)),
              clause "§5 and §6" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
              clause "§4" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDiff)),
              -- Such as letting every recipient distribute its source under
              -- this license, or giving it a name of its own.
              clause "§4 and §6, one of (a) to (c)" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed))
            ]
          ],
      -- §4(c)(ii) lets a modified version be distributed under a license that
      -- keeps it free and its source available, which licensure takes version
      -- 2 or later of the GPL family to be.
      licenseWholeGrants = [permitsWholeUnder "§4(c)(ii)" WholeFormsAny (WholeLicensesOnly gpl2Family)],
      licenseVersions = []
    }
