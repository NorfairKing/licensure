{-# LANGUAGE OverloadedStrings #-}

-- | The GNU General Public Licenses and the GNU Affero General Public
-- License, which make the whole of what their code is part of their own.
module Licensure.License.GPL
  ( gpl1OrLater,
    gpl2Only,
    gpl2OrLater,
    gpl3Only,
    gpl3OrLater,
    agpl3Only,
    agpl3OrLater,
    gpl2Family,
    gpl3Family,
  )
where

import Licensure.License
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

-- | The licenses that make a whole their own, of version 2 or later of the
-- GPL family.
gpl2Family :: [LicenseName]
gpl2Family = LicenseNameGPL2Only : LicenseNameGPL2OrLater : gpl3Family

-- | The licenses that make a whole their own, of version 3 of the GPL family.
gpl3Family :: [LicenseName]
gpl3Family = [LicenseNameGPL3Only, LicenseNameGPL3OrLater, LicenseNameAGPL3Only, LicenseNameAGPL3OrLater]

-- | Which of versions 1 and 2 of the GPL a license is, which differ in what
-- they ask beyond what they number alike.
data GplVersion
  = GplVersion1
  | GplVersion2

-- | Versions 1 and 2 of the GPL, which number their clauses alike: §1 is
-- about copies of its source, and §3 about copies in object form, which
-- also come under §1, and which ask for their source.
-- A modified program, or one combined with what is ours, which licensure
-- takes as a work based on the Program as §2 says, owes the announcement
-- §2(c) asks of one that reads commands interactively, which licensure
-- cannot see, and its changes, as §2(b) asks, are under it.
-- Version 2 also counts the scripts that control compilation and
-- installation as part of the source §3 asks for, and forbids distributing
-- it where an obligation such as a patent license conflicts with it, in §7.
gpl2Clauses :: GplVersion -> LicenseName -> [Clause]
gpl2Clauses version name =
  concat
    [ permitsEverything "§0 to §3",
      [ clause "§1" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice)),
        clause "§1 and §3" (conveyed .&& objectForm) (obliges (ObligationShown ShownNotice)),
        clause "§3" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
        clause "§2(a)" (conveyed .&& modified) (obliges (ObligationShown ShownChangedFiles)),
        clause "§2(a)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDated)),
        clause "§2(b)" (conveyed .&& combined) (obliges (ObligationOfProgram (OfProgramCombinedUnder name))),
        clause "§2(b)" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)),
        clause "§2(c)" (conveyed .&& (modified .|| combined)) (obliges (ObligationOfProgram OfProgramRuntimeNotices)),
        clause "§6" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions))
      ],
      case version of
        GplVersion1 -> []
        GplVersion2 ->
          [ clause "§3" (conveyed .&& objectForm) (obliges (ObligationAttested AttestedBuildScripts)),
            clause "§7" conveyed (obliges (ObligationAttested AttestedNoConflictingObligations))
          ]
    ]

gpl1OrLater :: License
gpl1OrLater =
  License
    { licenseName = LicenseNameGPL1OrLater,
      licenseClauses = gpl2Clauses GplVersion1 LicenseNameGPL1OrLater,
      licenseWholeGrants = [],
      licenseVersions = [LicenseNameGPL2Only, LicenseNameGPL2OrLater, LicenseNameGPL3Only, LicenseNameGPL3OrLater]
    }

gpl2Only :: License
gpl2Only =
  License
    { licenseName = LicenseNameGPL2Only,
      licenseClauses = gpl2Clauses GplVersion2 LicenseNameGPL2Only,
      licenseWholeGrants = [],
      licenseVersions = []
    }

gpl2OrLater :: License
gpl2OrLater =
  License
    { licenseName = LicenseNameGPL2OrLater,
      licenseClauses = gpl2Clauses GplVersion2 LicenseNameGPL2OrLater,
      licenseWholeGrants = [],
      licenseVersions = [LicenseNameGPL2Only, LicenseNameGPL3Only, LicenseNameGPL3OrLater]
    }

-- | That §13 of the GPL 3 permits its code to be combined with code under
-- the AGPL 3 into one work.
gplJointCombination :: WholeClause
gplJointCombination = permitsWholeUnder "§13" WholeFormsAny (WholeLicensesOnly [LicenseNameAGPL3Only, LicenseNameAGPL3OrLater])

-- | Version 3 of the GPL, which the AGPL numbers its clauses like: §4 and §5
-- are about copies of its source, and §6 about copies in object form, which
-- it asks the source of besides what §4 and §5 ask, which §1 says holds the
-- scripts that control its compilation and installation.
-- A modified work, or one combined with what is ours, which licensure takes
-- as a work based on the Program, owes the Appropriate Legal Notices §5(d)
-- asks of its interactive user interfaces, which licensure cannot see, and
-- its changes, as §5(c) asks, are under it.
gpl3Clauses :: LicenseName -> [Clause]
gpl3Clauses name =
  concat
    [ permitsEverything "§2, §4, §5 and §6",
      [ clause "§4 and §5" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice)),
        clause "§6" (conveyed .&& objectForm) (obliges (ObligationShown ShownNotice)),
        clause "§6" (conveyed .&& objectForm) (obliges (ObligationSourced SourcedSource)),
        clause "§1 and §6" (conveyed .&& objectForm) (obliges (ObligationAttested AttestedBuildScripts)),
        clause "§5(a)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)),
        clause "§5(a)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDated)),
        clause "§5(c)" (conveyed .&& combined) (obliges (ObligationOfProgram (OfProgramCombinedUnder name))),
        clause "§5(c)" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)),
        clause "§5(d)" (conveyed .&& (modified .|| combined)) (obliges (ObligationOfProgram OfProgramRuntimeNotices)),
        clause "§6" (conveyed .&& objectForm .&& userProduct) (obliges (ObligationAttested AttestedInstallationInformation)),
        -- It also covers what §5 asks of an aggregate, that the compilation is
        -- not used to limit the rights of its users beyond what each work
        -- permits.
        clause "§10" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
        clause "§11 and §12" conveyed (obliges (ObligationAttested AttestedNoConflictingObligations))
      ]
    ]

gpl3Only :: License
gpl3Only =
  License
    { licenseName = LicenseNameGPL3Only,
      licenseClauses = gpl3Clauses LicenseNameGPL3Only,
      licenseWholeGrants = [gplJointCombination],
      licenseVersions = []
    }

gpl3OrLater :: License
gpl3OrLater =
  License
    { licenseName = LicenseNameGPL3OrLater,
      licenseClauses = gpl3Clauses LicenseNameGPL3OrLater,
      licenseWholeGrants = [gplJointCombination],
      licenseVersions = [LicenseNameGPL3Only]
    }

-- | The GPL 3, and an offer of its source to everyone who interacts with a
-- modified version of it over a network, which a version combined with what
-- is ours is.
agpl3Clauses :: LicenseName -> [Clause]
agpl3Clauses name =
  let usedOverNetwork = networkInteraction .&& (combined .|| modified)
   in concat
        [ gpl3Clauses name,
          [ clause "§13" usedOverNetwork (obliges (ObligationSourced SourcedNetworkSource)),
            clause "§1 and §13" usedOverNetwork (obliges (ObligationAttested AttestedBuildScripts)),
            clause "§5(c), as §13 conveys its source to them" (usedOverNetwork .&& modified .&& notC conveyed) (obliges (ObligationAttested AttestedChangesLicensed)),
            clause "§10, as §13 conveys its source to them" (usedOverNetwork .&& notC conveyed) (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
            clause "§11 and §12, as §13 conveys its source to them" (usedOverNetwork .&& notC conveyed) (obliges (ObligationAttested AttestedNoConflictingObligations)),
            clause "§13" (usedOverNetwork .&& combined .&& notC conveyed) (obliges (ObligationOfProgram (OfProgramCombinedUnder name)))
          ]
        ]

-- | What the GPL 3 says of combining its code with the AGPL's, the other way
-- around.
agplJointCombination :: WholeClause
agplJointCombination = permitsWholeUnder "§13" WholeFormsAny (WholeLicensesOnly [LicenseNameGPL3Only, LicenseNameGPL3OrLater])

agpl3Only :: License
agpl3Only =
  License
    { licenseName = LicenseNameAGPL3Only,
      licenseClauses = agpl3Clauses LicenseNameAGPL3Only,
      licenseWholeGrants = [agplJointCombination],
      licenseVersions = []
    }

agpl3OrLater :: License
agpl3OrLater =
  License
    { licenseName = LicenseNameAGPL3OrLater,
      licenseClauses = agpl3Clauses LicenseNameAGPL3OrLater,
      licenseWholeGrants = [agplJointCombination],
      licenseVersions = [LicenseNameAGPL3Only]
    }
