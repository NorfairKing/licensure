{-# LANGUAGE OverloadedStrings #-}

-- | Licenses that ask only that their notice is kept, and those that ask
-- nothing at all of what is distributed as programs.
module Licensure.License.Permissive
  ( -- * Notice
    beerware,
    boehmGC,
    brianGladman3Clause,
    bsd2Clause,
    bsd2ClauseViews,
    bsd3Clause,
    bzip2106,
    costelloPunycode,
    curl,
    dtoa,
    hpSGISTL,
    icu,
    infoZIP,
    isc,
    mit,
    mitSIPB,
    ncsa,
    postgreSQL,
    python2,
    rpiRC4,
    spencer86,
    spencer99,
    sunPro,
    tcl,
    ttwl,
    unicode3,
    unicodeDFS2015,
    unicodeDFS2016,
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
  )
where

import Data.Text (Text)
import Licensure.License
import Licensure.LicenseName

-- | A license that permits everything and asks that its notice is kept in
-- what is distributed.
noticeLicense :: LicenseName -> License
noticeLicense name =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause "its permission notice" always (permitsWholeUnder WholeLicensesAny),
              clause "its permission notice" conveyed (obliges ObligationNotice)
            ]
          ],
      licenseVersions = []
    }

-- | A license that permits everything and asks that its notice is kept in
-- what is distributed, and that changes to it are stated.
noticeAndChangesLicense :: LicenseName -> Text -> Text -> License
noticeAndChangesLicense name noticeCitation changesCitation =
  License
    { licenseName = name,
      licenseClauses =
        concat
          [ permitsEverything "its permission notice",
            [ clause "its permission notice" always (permitsWholeUnder WholeLicensesAny),
              clause noticeCitation conveyed (obliges ObligationNotice),
              clause changesCitation (conveyed .&& modified) (obliges ObligationChangesStated)
            ]
          ],
      licenseVersions = []
    }

-- | A license that permits everything and asks nothing of what is
-- distributed as programs.
unconditional :: LicenseName -> License
unconditional name =
  License
    { licenseName = name,
      licenseClauses = permitsEverything "its permission notice" ++ [clause "its permission notice" always (permitsWholeUnder WholeLicensesAny)],
      licenseVersions = []
    }

-- | A license with clauses besides those it has.
withClauses :: [Clause] -> License -> License
withClauses clauses license = license {licenseClauses = licenseClauses license ++ clauses}

beerware :: License
beerware = noticeLicense LicenseNameBeerware

boehmGC :: License
boehmGC = noticeLicense LicenseNameBoehmGC

brianGladman3Clause :: License
brianGladman3Clause = noticeLicense LicenseNameBrianGladman3Clause

bsd2Clause :: License
bsd2Clause = noticeLicense LicenseNameBSD2Clause

bsd2ClauseViews :: License
bsd2ClauseViews = noticeLicense LicenseNameBSD2ClauseViews

bsd3Clause :: License
bsd3Clause = noticeLicense LicenseNameBSD3Clause

-- | The license of bzip2, which also asks that altered versions of its
-- source are plainly marked as such.
bzip2106 :: License
bzip2106 = withClauses [clause "condition 3" (conveyed .&& modified .&& sourceForm) (obliges ObligationChangesStated)] (noticeLicense LicenseNameBzip2106)

-- | The permission notice of Adam M. Costello's Punycode code in libidn2.
costelloPunycode :: License
costelloPunycode = noticeLicense LicenseNameRefCostelloPunycode

curl :: License
curl = noticeLicense LicenseNameCurl

dtoa :: License
dtoa = noticeLicense LicenseNameDtoa

-- | The permission notice of the STL of HP and SGI in libstdc++.
hpSGISTL :: License
hpSGISTL = noticeLicense LicenseNameRefHPSGISTL

icu :: License
icu = noticeLicense LicenseNameICU

-- | The Info-ZIP license, which also asks that altered versions are plainly
-- marked as such.
infoZIP :: License
infoZIP = noticeAndChangesLicense LicenseNameInfoZIP "condition 2" "condition 3"

isc :: License
isc = noticeLicense LicenseNameISC

mit :: License
mit = noticeLicense LicenseNameMIT

-- | The permission notice of the com_err of MIT's SIPB in krb5.
mitSIPB :: License
mitSIPB = noticeLicense LicenseNameRefMITSIPB

ncsa :: License
ncsa = noticeLicense LicenseNameNCSA

postgreSQL :: License
postgreSQL = noticeLicense LicenseNamePostgreSQL

-- | The PSF license, which also asks that a derivative version summarises
-- its changes.
python2 :: License
python2 = noticeAndChangesLicense LicenseNamePython2 "§2" "§3"

-- | The RC4 of Rensselaer Polytechnic Institute in krb5, which states no
-- license beside its copyright, and which krb5 distributes as part of
-- itself, under its own permissive terms.
rpiRC4 :: License
rpiRC4 = noticeLicense LicenseNameRefRPIRC4

-- | Henry Spencer's license, which also asks that altered versions are
-- plainly marked.
spencer86 :: License
spencer86 = noticeAndChangesLicense LicenseNameSpencer86 "condition 4" "condition 3"

spencer99 :: License
spencer99 = noticeAndChangesLicense LicenseNameSpencer99 "condition 4" "condition 3"

-- | The permission notice of Sun Microsystems on the math library of FreeBSD,
-- which musl holds.
sunPro :: License
sunPro = noticeLicense LicenseNameSunPro

tcl :: License
tcl = noticeLicense LicenseNameTCL

ttwl :: License
ttwl = noticeLicense LicenseNameTTWL

unicode3 :: License
unicode3 = noticeLicense LicenseNameUnicode3

unicodeDFS2015 :: License
unicodeDFS2015 = noticeLicense LicenseNameUnicodeDFS2015

unicodeDFS2016 :: License
unicodeDFS2016 = noticeLicense LicenseNameUnicodeDFS2016

x11 :: License
x11 = noticeLicense LicenseNameX11

blessing :: License
blessing = unconditional LicenseNameBlessing

bsd0Clause :: License
bsd0Clause = unconditional LicenseName0BSD

-- | The Boost Software License, which asks for its notice in every copy but
-- those solely in object form.
bsl1 :: License
bsl1 = withClauses [clause "its permission notice" (conveyed .&& sourceForm) (obliges ObligationNotice)] (unconditional LicenseNameBSL1)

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
zlib =
  withClauses
    [ clause "condition 2" (conveyed .&& modified .&& sourceForm) (obliges ObligationChangesStated),
      clause "condition 3" (conveyed .&& sourceForm) (obliges ObligationNotice)
    ]
    (unconditional LicenseNameZlib)
