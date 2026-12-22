{-# LANGUAGE OverloadedStrings #-}

-- | Licenses that ask that their notice is kept, some also asking about
-- changes to a modified copy or the use of their names, and those that ask
-- nothing at all of what is distributed as programs.
module Licensure.License.Permissive
  ( -- * Notice
    beerware,
    boehmGC,
    brianGladman3Clause,
    bsd2Clause,
    bsd2ClauseViews,
    bsd3Clause,
    bsd4ClauseUC,
    bzip2106,
    costelloPunycode,
    curl,
    dtoa,
    hpSGISTL,
    icu,
    infoZIP,
    isc,
    lsof,
    mit,
    mitSIPB,
    ncsa,
    oml,
    postgreSQL,
    python2,
    rpiRC4,
    salzWildmatch,
    spencer86,
    spencer99,
    sunPro,
    tcl,
    ttwl,
    unicode3,
    unicodeConvertUTF,
    unicodeDFS2015,
    unicodeDFS2016,
    vim,
    x11,

    -- * Nothing
    blessing,
    bsd0Clause,
    bsl1,
    cc0,
    hpndMarkusKuhn,
    mit0,
    publicDomain,
    unlicense,
    wtfpl,
    zlib,
    libpng2,
  )
where

import Data.Text (Text)
import Licensure.License
import Licensure.LicenseName

-- [check:ref GoldenLicenseObligations]
-- [check:ref GoldenWholeGrants]
-- [check:ref GoldenLicenseRefusals]
{-# ANN module ("DisableMutations" :: String) #-}

-- | A license that permits everything and asks that its notice is kept in
-- what is distributed.
noticeLicense :: LicenseName -> License
noticeLicense name =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause "its permission notice" conveyed (obliges (ObligationShown ShownNotice))
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "its permission notice" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }

-- | A license that permits everything and asks that its notice is kept in
-- what is distributed, as it says where, and what the clause given says of
-- the changes to a modified copy.
noticeAndChangesLicense :: LicenseName -> Text -> Clause -> License
noticeAndChangesLicense name noticeCitation changesClause =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause noticeCitation conveyed (obliges (ObligationShown ShownNotice)),
              changesClause
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "its permission notice" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }

-- | A license that permits everything and asks nothing of what is
-- distributed as programs.
unconditional :: LicenseName -> License
unconditional name =
  License
    { licenseName = name,
      licenseClauses = permitsEverything "its permission notice",
      licenseWholeGrants = [permitsWholeUnder "its permission notice" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }

-- | A license with the given clauses added to its own.
withClauses :: [Clause] -> License -> License
withClauses clauses license = license {licenseClauses = licenseClauses license ++ clauses}

-- | That the names a license reserves are not used to endorse or promote what
-- holds what it covers without permission, where it is advertised, as the
-- clause cited forbids.
noEndorsement :: Text -> Clause
noEndorsement citation = clause citation advertised (obliges (ObligationAttested AttestedNoEndorsement))

beerware :: License
beerware = noticeLicense LicenseNameBeerware

-- | The license of the Boehm-Demers-Weiser garbage collector, which also asks
-- that a notice that the code was modified is included with its copyright
-- notice.
boehmGC :: License
boehmGC = withClauses [clause "its permission notice" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked))] (noticeLicense LicenseNameBoehmGC)

brianGladman3Clause :: License
brianGladman3Clause = withClauses [noEndorsement "condition 3"] (noticeLicense LicenseNameBrianGladman3Clause)

bsd2Clause :: License
bsd2Clause = noticeLicense LicenseNameBSD2Clause

bsd2ClauseViews :: License
bsd2ClauseViews = noticeLicense LicenseNameBSD2ClauseViews

bsd3Clause :: License
bsd3Clause = withClauses [noEndorsement "condition 3"] (noticeLicense LicenseNameBSD3Clause)

-- | The original BSD license as the Regents of the University of California
-- gave it, whose condition 3 asked that advertising acknowledge the
-- University.
-- On July 22, 1999 the Regents rescinded that condition, in the letter of
-- William Hoskins of the University's Office of Technology Licensing
-- (ftp://ftp.cs.berkeley.edu/pub/4bsd/README.Impt.License.Change):
-- "Effective immediately, licensees and distributors are no longer required
-- to include the acknowledgement within advertising materials.
-- Accordingly, the foregoing paragraph of those BSD Unix files containing it
-- is hereby deleted in its entirety."
-- So what is left asks what BSD-3-Clause does, and permits what it covers to
-- be part of any whole, as that does.
-- licensure takes what is under this license to be the Regents', as its
-- text names them; code of another holder under the same text is under
-- BSD-4-Clause, which an entry's licenses can say.
bsd4ClauseUC :: License
bsd4ClauseUC = withClauses [clause "conditions 1 and 2" conveyed (obliges (ObligationShown ShownNotice)), noEndorsement "condition 4"] (unconditional LicenseNameBSD4ClauseUC)

-- | The license of bzip2, which also asks that altered versions of its
-- source are plainly marked as such.
bzip2106 :: License
bzip2106 = withClauses [clause "condition 3" (conveyed .&& modified .&& sourceForm) (obliges (ObligationShown ShownChangesMarked)), noEndorsement "condition 4"] (noticeLicense LicenseNameBzip2106)

-- | The permission notice of Adam M. Costello's Punycode code in libidn2.
-- It asks that derivative works carry no misleading author or version
-- information.
-- Listing a modified version only under the version it was changed from
-- would mislead, so a notice that it was modified is owed.
costelloPunycode :: License
costelloPunycode = withClauses [clause "its permission notice" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked))] (noticeLicense LicenseNameRefCostelloPunycode)

curl :: License
curl = withClauses [noEndorsement "its permission notice"] (noticeLicense LicenseNameCurl)

dtoa :: License
dtoa = noticeLicense LicenseNameDtoa

-- | The permission notice of the STL of HP and SGI in libstdc++.
hpSGISTL :: License
hpSGISTL = noticeLicense LicenseNameRefHPSGISTL

icu :: License
icu = withClauses [noEndorsement "its permission notice"] (noticeLicense LicenseNameICU)

-- | The Info-ZIP license, which also asks that altered versions are plainly
-- marked as such, and are not labelled with its names, such as Info-ZIP or
-- WiZ.
infoZIP :: License
infoZIP =
  withClauses
    [clause "its third restriction" (conveyed .&& modified) (obliges (ObligationAttested AttestedDistinctName))]
    (noticeAndChangesLicense LicenseNameInfoZIP "its first and second restrictions" (clause "its third restriction" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked))))

isc :: License
isc = noticeLicense LicenseNameISC

mit :: License
mit = noticeLicense LicenseNameMIT

-- | The permission notice of the com_err of MIT's SIPB in krb5, which also
-- asks that a modified version is labelled as modified software, so that it
-- is not confused with the original.
mitSIPB :: License
mitSIPB = withClauses [clause "its permission notice" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)), noEndorsement "its permission notice"] (noticeLicense LicenseNameRefMITSIPB)

ncsa :: License
ncsa = withClauses [noEndorsement "its permission notice"] (noticeLicense LicenseNameNCSA)

postgreSQL :: License
postgreSQL = noticeLicense LicenseNamePostgreSQL

-- | The PSF license, which also asks that a derivative version summarises
-- its changes.
python2 :: License
python2 = noticeAndChangesLicense LicenseNamePython2 "§2" (clause "§3" (conveyed .&& modified) (obliges (ObligationShown ShownChangesSummary)))

-- | The RC4 of Rensselaer Polytechnic Institute in krb5, which states no
-- license beside its copyright, and which krb5 distributes as part of
-- itself, under krb5's permissive terms.
rpiRC4 :: License
rpiRC4 = noticeLicense LicenseNameRefRPIRC4

-- | Henry Spencer's license, whose condition 2, that the origin of what it
-- covers is not misrepresented by omission, asks for its notice, and which
-- also asks that altered versions are plainly marked.
spencer86 :: License
spencer86 = noticeAndChangesLicense LicenseNameSpencer86 "condition 2" (clause "condition 3" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)))

-- | Henry Spencer's later license, which numbers none of its conditions, and
-- asks that copies in source form indicate the origin and nature of any
-- modifications, which a summary of them does.
spencer99 :: License
spencer99 = noticeAndChangesLicense LicenseNameSpencer99 "its permission notice" (clause "its permission notice" (conveyed .&& modified .&& sourceForm) (obliges (ObligationShown ShownChangesSummary)))

-- | The permission notice of Sun Microsystems on the math library of FreeBSD,
-- which musl holds.
sunPro :: License
sunPro = noticeLicense LicenseNameSunPro

tcl :: License
tcl = noticeLicense LicenseNameTCL

ttwl :: License
ttwl = noticeLicense LicenseNameTTWL

unicode3 :: License
unicode3 = withClauses [noEndorsement "its permission notice"] (noticeLicense LicenseNameUnicode3)

-- | Unicode's license of 2015, which also asks for a clear notice on modified
-- data or software that it was modified.
unicodeDFS2015 :: License
unicodeDFS2015 = withClauses [clause "(c)" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)), noEndorsement "its permission notice"] (noticeLicense LicenseNameUnicodeDFS2015)

unicodeDFS2016 :: License
unicodeDFS2016 = withClauses [noEndorsement "its permission notice"] (noticeLicense LicenseNameUnicodeDFS2016)

x11 :: License
x11 = withClauses [noEndorsement "its permission notice"] (noticeLicense LicenseNameX11)

blessing :: License
blessing = unconditional LicenseNameBlessing

bsd0Clause :: License
bsd0Clause = unconditional LicenseName0BSD

-- | The Boost Software License, which asks for its notice in every copy but
-- those solely in object form.
bsl1 :: License
bsl1 = withClauses [clause "its permission notice" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice))] (unconditional LicenseNameBSL1)

cc0 :: License
cc0 = unconditional LicenseNameCC0

-- | The permission notice of Markus Kuhn's wcwidth.
hpndMarkusKuhn :: License
hpndMarkusKuhn = unconditional LicenseNameHPNDMarkusKuhn

mit0 :: License
mit0 = unconditional LicenseNameMIT0

-- | nixpkgs' name for code dedicated to the public domain.
publicDomain :: License
publicDomain = unconditional LicenseNamePublicDomain

unlicense :: License
unlicense = unconditional LicenseNameUnlicense

wtfpl :: License
wtfpl = unconditional LicenseNameWTFPL

-- | The zlib license, which asks only of distributions of its source: that
-- altered versions are plainly marked as such, and that its notice is not
-- removed.
zlib :: License
zlib = zlibConditions LicenseNameZlib

-- | The PNG Reference Library License, version 2, whose numbered conditions
-- ask what those of zlib do.
libpng2 :: License
libpng2 = zlibConditions LicenseNameLibpng2

zlibConditions :: LicenseName -> License
zlibConditions name =
  withClauses
    [ clause "condition 2" (conveyed .&& modified .&& sourceForm) (obliges (ObligationShown ShownChangesMarked)),
      clause "condition 3" (conveyed .&& sourceForm) (obliges (ObligationShown ShownNotice))
    ]
    (unconditional name)

-- | The license of lsof, whose conditions are those of Henry Spencer's
-- license, but for condition 2 also asking that the authors and Purdue
-- University are credited in documentation and sources, which its notice
-- does, as condition 4 asks it is kept.
lsof :: License
lsof = noticeAndChangesLicense LicenseNameLsof "conditions 2 and 4" (clause "condition 3" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)))

-- | The Vim license, which only says on what conditions Vim may be
-- distributed: Vim's own uganda.txt grants using it as much as one likes,
-- and its II speaks of modified and extended versions of it.
-- Its I lets unmodified copies, and unmodified parts of it, be distributed
-- with its text, as its IV asks of every copy too.
-- A modified or extended version may be distributed only in one of the ways
-- its II 2) lists, and with a message in Vim's own ":version" output and
-- intro screen that it was modified, as its II 3) asks, which no licenses
-- page shows, so no such copy may be given.
-- It grants no whole that holds its code being offered under another license.
vim :: License
vim =
  License
    { licenseName = LicenseNameVim,
      licenseClauses =
        [ clause "uganda.txt" always (permits ActRun),
          clause "II" always (permits ActModify),
          clause "uganda.txt" always (permits ActCombine),
          clause "I" (notC modified .&& notC combined) (permits ActConvey),
          clause "I, II 1) and IV" conveyed (obliges (ObligationShown ShownNotice))
        ],
      licenseWholeGrants = [],
      licenseVersions = []
    }

-- | The Open Market License of FastCGI, which permits using, copying,
-- modifying, distributing and licensing what it covers for any purpose,
-- provided that its copyright notices are kept in all copies and it is
-- included in any distribution, which its notice does.
-- It lets modifications be under other terms, provided that those terms are
-- indicated on the first page of each file they apply to, so licensure asks
-- of a modified copy that its changes are offered under it, or under terms
-- indicated so.
oml :: License
oml = noticeAndChangesLicense LicenseNameOML "its permission notice" (clause "its permission notice" (conveyed .&& modified) (obliges (ObligationAttested AttestedChangesLicensed)))

-- | Rich Salz's license of his wildmatch, which libgit2 imported from git.
-- It permits redistribution and use in any form, and speaks of altered
-- versions, so licensure takes it to permit modifying what it covers too.
-- Its restriction 1 asks that copies in source form keep its notice, and its
-- restriction 3 that credits appear in the source and documentation, which
-- its notice gives.
-- Its restriction 2 asks that copies in object form acknowledge him, in words
-- it gives, in their documentation or other materials, and that this is not
-- represented as an endorsement.
-- Its restriction 4 asks that altered versions are plainly marked as such.
-- It says nothing of what a whole that holds what it covers may be offered
-- under, so licensure takes it to permit any license.
salzWildmatch :: License
salzWildmatch =
  License
    { licenseName = LicenseNameRefSalzWildmatch,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause "restrictions 1 and 3" conveyed (obliges (ObligationShown ShownNotice)),
              clause "restriction 2" (conveyed .&& objectForm) (obliges (ObligationAttested AttestedMaterialsAcknowledgement)),
              clause "restriction 4" (conveyed .&& modified) (obliges (ObligationShown ShownChangesMarked)),
              noEndorsement "restriction 2"
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "its permission notice" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }

-- | Unicode's license of its ConvertUTF, from which code of libgit2's
-- ntlmclient is derived.
-- It grants using the information it covers in creating products that
-- support the Unicode Standard, which licensure takes every program that
-- handles Unicode text to be, and using it so to include modifying it and
-- combining it with other code.
-- It grants making copies of it in any form, for internal or external
-- distribution, as long as its notice remains attached.
unicodeConvertUTF :: License
unicodeConvertUTF =
  License
    { licenseName = LicenseNameRefUnicodeConvertUTF,
      licenseClauses =
        concat
          [ permitsEverything "its limitations on rights to redistribute",
            [ clause "its limitations on rights to redistribute" conveyed (obliges (ObligationShown ShownNotice))
            ]
          ],
      licenseWholeGrants = [permitsWholeUnder "its limitations on rights to redistribute" WholeFormsAny WholeLicensesAny],
      licenseVersions = []
    }
