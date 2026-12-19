{-# LANGUAGE OverloadedStrings #-}

-- | Licenses besides the GPL family whose conditions reach the whole of what
-- their code is part of.
module Licensure.License.Strong
  ( eupl12,
    sleepycat,
  )
where

import Licensure.License
import Licensure.License.GPL (gpl2Family)
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

-- | The EUPL, which counts giving access to what it covers over a network as
-- distributing it, whether or not it is modified.
eupl12 :: License
eupl12 =
  License
    { licenseName = LicenseNameEUPL12,
      licenseClauses =
        concat
          [ permitsEverything "Article 2",
            [ clause "Article 5, Attribution right" conveyed (obliges (ObligationShown ShownNotice)),
              clause "Article 5, Provision of Source Code" conveyed (obliges (ObligationSourced SourcedSource)),
              clause "Article 5, Attribution right" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              clause "Article 5, Attribution right" (conveyed .&& modified) (obliges (ObligationShown ShownChangesDated)),
              clause "Article 5, Copyleft clause" (conveyed .&& combined) (obliges (ObligationOfProgram (OfProgramCombinedUnder LicenseNameEUPL12))),
              clause "Article 5, Copyleft clause" conveyed (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
              clause "Article 5, Copyleft clause" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)),
              clause "Article 5, Attribution right, as Article 1 counts access over a network" networkInteraction (obliges (ObligationShown ShownNotice)),
              clause "Article 5, Provision of Source Code, as Article 1 counts access over a network" networkInteraction (obliges (ObligationSourced SourcedSource)),
              clause "Article 5, Attribution right, as Article 1 counts access over a network" (networkInteraction .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              clause "Article 5, Attribution right, as Article 1 counts access over a network" (networkInteraction .&& modified) (obliges (ObligationShown ShownChangesDated)),
              clause "Article 5, Copyleft clause, as Article 1 counts access over a network" (networkInteraction .&& combined) (obliges (ObligationSourced SourcedNetworkSource)),
              clause "Article 5, Copyleft clause, as Article 1 counts access over a network" (networkInteraction .&& notC conveyed) (obliges (ObligationAttested AttestedNoFurtherRestrictions)),
              clause "Article 5, Copyleft clause, as Article 1 counts access over a network" (networkInteraction .&& modified .&& notC conveyed) (obliges (ObligationAttested AttestedChangesLicensed)),
              clause "Article 5, Copyleft clause, as Article 1 counts access over a network" (networkInteraction .&& combined .&& notC conveyed) (obliges (ObligationOfProgram (OfProgramCombinedUnder LicenseNameEUPL12)))
            ]
          ],
      -- Of the compatible licenses its appendix lists, those licensure knows.
      licenseWholeGrants = [permitsWholeUnder "Article 5, Compatibility clause" WholeFormsAny (WholeLicensesOnly (gpl2Family ++ [LicenseNameLGPL21Only, LicenseNameLGPL21OrLater, LicenseNameLGPL3Only, LicenseNameLGPL3OrLater, LicenseNameMPL2]))],
      licenseVersions = []
    }

-- | Berkeley DB's license, which asks that everything that uses what it
-- covers comes with where to get its source, which must be freely
-- redistributable under reasonable conditions, but not that it is offered
-- under this license.
-- licensure takes "everything that uses it" to be what it is compiled or
-- loaded into.
-- Other programs distributed alongside that use it are parts of their own,
-- and this license binds each of them as it uses it.
sleepycat :: License
sleepycat =
  License
    { licenseName = LicenseNameSleepycat,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause "conditions 1 and 2" conveyed (obliges (ObligationShown ShownNotice)),
              clause "condition 3" conveyed (obliges (ObligationSourced SourcedSource)),
              clause "condition 3" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramWholeSource)),
              clause "condition 3" (conveyed .&& combined) (obliges (ObligationOfProgram OfProgramWholeSourceRedistributable)),
              clause "the conditions of its University notices" advertised (obliges (ObligationAttested AttestedNoEndorsement))
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "its permission notice" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }
