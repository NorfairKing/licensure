{
  coreutils = {
    versions = [ "9.12" ];
    vendored = {
      code = [
        {
          name = "gnulib";
          licenses = [ "GPL-3.0-or-later" "LGPL-3.0-or-later" "LGPL-2.1-or-later" ];
          licenseFiles = [ "COPYING" ];
          noticeFiles = [ "lib/rand-isaac.c" "lib/canon-host.c" "lib/fts.c" ];
          spdxTexts = [ "LGPL-3.0-or-later" "LGPL-2.1-or-later" ];
        }
        { name = "fts of 4.4BSD"; licenses = [ "BSD-3-Clause" ]; noticeFiles = [ "lib/fts.c" ]; }
        # CC0-1.0, OpenSSL or Apache-2.0, at the recipient's choice.
        { name = "The BLAKE2 reference implementation"; licenses = [ "CC0-1.0" ]; }
      ];
      reason = "The DWARF compile units of its debug output show its programs compile in 228 files of lib/, which are gnulib under these licenses by their headers, with fts.c carrying the notice of 4.4BSD, and src/blake2; the longlong.h of GMP in src/ is not compiled in, since nixpkgs links GMP.";
    };
  };

  db = {
    versions = [ "4.8.30" ];
    vendored = {
      code = [
        { name = "Code of the University of California"; licenses = [ "BSD-3-Clause" ]; inPartLicenseFiles = true; }
        { name = "Code of Harvard University"; licenses = [ "BSD-3-Clause" ]; inPartLicenseFiles = true; }
        { name = "Rijndael by Vincent Rijmen, Antoon Bosselaers and Paulo Barreto"; licenses = [ "publicDomain" ]; }
        { name = "SHA-1 by Steve Reid"; licenses = [ "publicDomain" ]; }
        # Its header says only "the Artistic license", naming no version,
        # and refers to a COPYING file that the source does not hold.
        {
          name = "Mersenne Twister by Makoto Matsumoto and Takuji Nishimura";
          licenses = [ "Artistic-1.0" ];
          noticeFiles = [ "crypto/mersenne/mt19937db.c" ];
          spdxTexts = [ "Artistic-1.0" ];
        }
        { name = "The parser and printf of SQLite, with the LEMON template"; licenses = [ "publicDomain" ]; }
      ];
      reason = "Its dist/Makefile.in, nixpkgs' --enable-cxx and --enable-compat185, and the symbols of the built libdb show it compiles in the btree, hash, dbm and hsearch code of Berkeley and Harvard's recovery code, its crypto with Rijndael, SHA-1 and the Mersenne Twister, and db_sql the SQLite parser; its clib/ replacements are not compiled against glibc, and Java's ASM is not built.";
    };
  };

  perl = {
    versions = [ "5.42.3" ];
    vendored = {
      code = [
        { name = "The regexp of Henry Spencer"; licenses = [ "Spencer-86" ]; noticeFiles = [ "regcomp.c" ]; }
        { name = "The UTF-8 decoder of Björn Höhrmann"; licenses = [ "MIT" ]; noticeFiles = [ "inline.h" ]; }
        { name = "time64 by Michael G Schwern"; licenses = [ "MIT" ]; noticeFiles = [ "time64.c" ]; }
        { name = "glob of BSD"; licenses = [ "BSD-3-Clause" ]; noticeFiles = [ "ext/File-Glob/bsd_glob.c" ]; }
        {
          name = "realpath of OpenBSD by Constantin S. Svintsoff";
          licenses = [ "BSD-3-Clause" ];
          noticeFiles = [ "dist/PathTools/Cwd.xs" ];
        }
        {
          name = "strptime of FreeBSD by Powerdog Industries";
          licenses = [ "BSD-2-Clause-Views" ];
          noticeFiles = [ "cpan/Time-Piece/Piece.xs" ];
        }
        { name = "sdbm by Ozan Yigit"; licenses = [ "publicDomain" ]; }
        { name = "bzip2"; licenses = [ "bzip2-1.0.6" ]; licenseFiles = [ "cpan/Compress-Raw-Bzip2/bzip2-src/LICENSE" ]; }
        { name = "MD5 of RSA Data Security"; licenses = [ "RSA-MD" ]; files = [ "cpan/Digest-MD5/MD5.xs" ]; noticeFiles = [ "cpan/Digest-MD5/MD5.xs" ]; }
        { name = "Text::Tabs and Text::Wrap"; licenses = [ "TTWL" ]; spdxTexts = [ "TTWL" ]; }
        {
          name = "The Unicode Character Database";
          licenses = [ "Unicode-3.0" ];
          licenseFiles = [ "lib/unicore/ReadMe.txt" ];
          spdxTexts = [ "Unicode-3.0" ];
        }
        # Copied in 2020, under the terms of use of that time.
        { name = "The Default Unicode Collation Element Table"; licenses = [ "Unicode-DFS-2016" ]; spdxTexts = [ "Unicode-DFS-2016" ]; }
      ];
      reason = "Of what nixpkgs builds and installs, libperl and the XS modules compile in these, with Compress::Raw::Bzip2 its bundled bzip2 while Compress::Raw::Zlib links the system zlib and DB_File, GDBM_File, NDBM_File and ODBM_File are not built, and lib/unicore and Unicode::Collate install Unicode data; every other module of cpan/, dist/ and ext/ is under Perl's own terms.";
    };
  };

  postgresql = {
    versions = [ "18.7" ];
    vendored = {
      code = [
        { name = "snprintf from BSD"; licenses = [ "BSD-3-Clause" ]; noticeFiles = [ "src/port/snprintf.c" ]; }
        { name = "inet_net_ntop from BIND"; licenses = [ "ISC" ]; noticeFiles = [ "src/port/inet_net_ntop.c" ]; }
        {
          name = "inet_cidr_ntop and inet_net_pton from BIND";
          licenses = [ "ISC" ];
          noticeFiles = [
            "src/backend/utils/adt/inet_cidr_ntop.c"
            "src/backend/utils/adt/inet_net_pton.c"
          ];
        }
        { name = "timingsafe_bcmp from OpenBSD"; licenses = [ "ISC" ]; noticeFiles = [ "src/port/timingsafe_bcmp.c" ]; }
        { name = "wcwidth by Markus Kuhn"; licenses = [ "publicDomain" ]; }
        {
          name = "Code of BSD of the University of California";
          licenses = [ "BSD-3-Clause" ];
          noticeFiles = [
            "src/timezone/strftime.c"
            "src/port/pgmkdirp.c"
            "src/port/bsearch_arg.c"
            "src/backend/utils/mb/wstrcmp.c"
            "src/include/lib/sort_template.h"
          ];
        }
        { name = "The regex of Henry Spencer"; licenses = [ "Spencer-99" ]; licenseFiles = [ "src/backend/regex/COPYRIGHT" ]; }
        { name = "The regex locale tables of Tcl"; licenses = [ "TCL" ]; noticeFiles = [ "src/backend/regex/regc_locale.c" ]; }
        { name = "The tz code"; licenses = [ "publicDomain" ]; }
        # Apache-2.0 or BSL-1.0, and PostgreSQL takes it under BSL-1.0.
        { name = "Ryu by Ulf Adams"; licenses = [ "BSL-1.0" ]; noticeFiles = [ "src/common/d2s.c" ]; spdxTexts = [ "BSL-1.0" ]; }
        { name = "HyperLogLog by Hideaki Ohno"; licenses = [ "MIT" ]; noticeFiles = [ "src/backend/lib/hyperloglog.c" ]; }
        { name = "fasthash by Zilong Tan"; licenses = [ "MIT" ]; noticeFiles = [ "src/include/common/hashfn_unstable.h" ]; }
        { name = "lookup2 by Bob Jenkins"; licenses = [ "publicDomain" ]; }
        # Its terms are that it "may be used freely without reference to
        # the author", with no SPDX identifier.
        {
          name = "The red-black tree of Thomas Niemann";
          licenses = [ "LicenseRef-Niemann-Sorting-and-Searching" ];
          noticeFiles = [ "src/backend/lib/rbtree.c" ];
        }
        # A permission notice asking that the author's name and the
        # notice be kept, with no SPDX identifier.
        {
          name = "The edge recombination of Genitor by Darrell L. Whitley";
          licenses = [ "LicenseRef-Genitor" ];
          noticeFiles = [ "src/backend/optimizer/geqo/geqo_erx.c" ];
        }
        # Its source names no holder of its copyright.
        { name = "Snowball"; licenses = [ "BSD-3-Clause" ]; spdxTexts = [ "BSD-3-Clause" ]; }
        # Its tables name no holder of the copyright of the data.
        { name = "Tables generated from Unicode data"; licenses = [ "Unicode-3.0" ]; spdxTexts = [ "Unicode-3.0" ]; }
        { name = "crypt-des by David Burren"; licenses = [ "BSD-3-Clause" ]; noticeFiles = [ "contrib/pgcrypto/crypt-des.c" ]; }
        { name = "crypt-blowfish and crypt-gensalt by Solar Designer"; licenses = [ "publicDomain" ]; }
        # Its header no longer carries the beerware notice of the FreeBSD
        # original.
        { name = "crypt-md5 of FreeBSD by Poul-Henning Kamp"; licenses = [ "Beerware" ]; spdxTexts = [ "Beerware" ]; }
        { name = "crypt-sha after Ulrich Drepper's reference"; licenses = [ "publicDomain" ]; }
        # Perl's terms, Artistic-1.0-Perl or GPL-1.0-or-later at the
        # recipient's choice, and the North Carolina State Highway Patrol's
        # notice, which is worded as the PostgreSQL license.
        {
          name = "Double Metaphone of Text::DoubleMetaphone";
          licenses = [ "Artistic-1.0-Perl" "PostgreSQL" ];
          noticeFiles = [ "contrib/fuzzystrmatch/dmetaphone.c" ];
          spdxTexts = [ "Artistic-1.0-Perl" ];
        }
        # Its source states no license, and Text::Metaphone on CPAN is under
        # Perl's terms, Artistic-1.0-Perl or GPL-1.0-or-later at the
        # recipient's choice.
        {
          name = "Metaphone of Text::Metaphone by Michael G Schwern";
          licenses = [ "Artistic-1.0-Perl" ];
          noticeFiles = [ "contrib/fuzzystrmatch/fuzzystrmatch.c" ];
        }
        # Its source states no license, only that lv is NARITA Tomio's, and
        # lv's homepage puts it under the GPL 2 or later.
        {
          name = "Big5 tables of lv by NARITA Tomio";
          licenses = [ "GPL-2.0-or-later" ];
          noticeFiles = [ "src/backend/utils/mb/conversion_procs/euc_tw_and_big5/big5.c" ];
        }
        # Perl's terms: Artistic-1.0-Perl or GPL-1.0-or-later.
        {
          name = "ppport.h of Devel::PPPort";
          licenses = [ "Artistic-1.0-Perl" ];
          noticeFiles = [ "src/pl/plperl/ppport.h" ];
          spdxTexts = [ "Artistic-1.0-Perl" ];
        }
      ];
      reason = "The DWARF compile units of its debug output, over its server, programs, contrib modules, plperl, plpython, pltcl, jit and libraries, show these compiled in, with tsearch_data installing Snowball's stop words; nixpkgs passes --with-openssl, so the KAME MD5 and SHA-1 and Gifford's SHA-2 are not compiled, and --with-system-tzdata, so no tz data is installed, and the jit does not compile LLVM's SectionMemoryManager.cpp.";
    };
  };

  systemd-minimal-libs = {
    versions = [ "262.2" ];
    vendored = {
      code = [
        { name = "SipHash reference implementation"; licenses = [ "CC0-1.0" ]; }
        { name = "MurmurHash2 by Austin Appleby"; licenses = [ "publicDomain" ]; }
        { name = "lookup3 by Bob Jenkins"; licenses = [ "publicDomain" ]; }
        { name = "memeqbyte of CCAN"; licenses = [ "CC0-1.0" ]; }
        {
          name = "UTF-8 validation of GLib";
          licenses = [ "LGPL-2.0-or-later" ];
          licenseFiles = [ "LICENSES/LGPL-2.0-or-later.txt" ];
          noticeFiles = [ "src/basic/utf8.c" ];
        }
        {
          name = "Unicode functions of GLib";
          licenses = [ "LGPL-2.1-or-later" ];
          licenseFiles = [ "LICENSE.LGPL2.1" ];
          noticeFiles = [ "src/basic/gunicode.c" ];
        }
        {
          name = "SHA-256 of the GNU C Library";
          licenses = [ "LGPL-2.1-or-later" ];
          licenseFiles = [ "LICENSE.LGPL2.1" ];
          noticeFiles = [ "src/fundamental/sha256.c" ];
        }
        { name = "sparse-endian.h by Josh Triplett"; licenses = [ "MIT" ]; noticeFiles = [ "src/basic/sparse-endian.h" ]; }
      ];
      reason = "Its outputs are only libsystemd and libudev, whose DWARF compile units and line tables in its debug output show these compiled in besides its own LGPL-2.1-or-later code, and the headers of the Linux kernel's user-space API under Linux-syscall-note that it copies in src/include/uapi.";
    };
  };

  util-linux = {
    versions = [ "2.42.4" ];
    vendored = {
      code = [
        {
          name = "Utilities of BSD, of the Regents of the University of California";
          licenses = [ "BSD-4-Clause-UC" ];
          licenseFiles = [ "Documentation/licenses/COPYING.BSD-4-Clause-UC" ];
          noticeFiles = [
            "text-utils/col.c"
            "text-utils/colcrt.c"
            "text-utils/colrm.c"
            "text-utils/column.c"
            "text-utils/hexdump.c"
            "text-utils/rev.c"
            "text-utils/ul.c"
            "misc-utils/cal.c"
            "misc-utils/kill.c"
            "misc-utils/logger.c"
            "misc-utils/look.c"
            "misc-utils/whereis.c"
            "term-utils/mesg.c"
            "term-utils/script.c"
            "term-utils/ttymsg.c"
            "term-utils/wall.c"
            "term-utils/write.c"
            "sys-utils/renice.c"
          ];
        }
        { name = "more and login of BSD"; licenses = [ "BSD-4.3TAHOE" ]; files = [ "text-utils/more.c" "login-utils/login.c" ]; noticeFiles = [ "text-utils/more.c" "login-utils/login.c" ]; }
        {
          name = "libuuid of e2fsprogs, by Theodore Ts'o";
          licenses = [ "BSD-3-Clause" ];
          licenseFiles = [ "Documentation/licenses/COPYING.BSD-3-Clause" ];
          noticeFiles = [ "libuuid/src/gen_uuid.c" "misc-utils/uuidparse.c" ];
        }
        {
          name = "libblkid of e2fsprogs";
          licenses = [ "LGPL-2.1-or-later" ];
          licenseFiles = [ "Documentation/licenses/COPYING.LGPL-2.1-or-later" ];
          noticeFiles = [ "libblkid/src/cache.c" ];
        }
        {
          name = "fsck and ismounted of e2fsprogs";
          licenses = [ "GPL-2.0-or-later" ];
          noticeFiles = [ "disk-utils/fsck.c" "lib/ismounted.c" ];
          inPartLicenseFiles = true;
        }
        {
          name = "getopt by Frodo Looijaard";
          licenses = [ "GPL-2.0-or-later" ];
          noticeFiles = [ "misc-utils/getopt.c" ];
          inPartLicenseFiles = true;
        }
        {
          name = "su of GNU coreutils";
          licenses = [ "GPL-2.0-or-later" ];
          noticeFiles = [ "login-utils/su-common.c" ];
          inPartLicenseFiles = true;
        }
        {
          name = "parse-datetime of gnulib";
          licenses = [ "GPL-3.0-or-later" ];
          licenseFiles = [ "Documentation/licenses/COPYING.GPL-3.0-or-later" ];
          noticeFiles = [ "sys-utils/hwclock-parse-date.y" ];
        }
        {
          name = "The parser skeleton of Bison";
          licenses = [ "GPL-3.0-or-later WITH Bison-exception-2.2" ];
          licenseFiles = [ "Documentation/licenses/COPYING.GPL-3.0-or-later" ];
          noticeFiles = [ "libsmartcols/src/filter-parser.c" "sys-utils/hwclock-parse-date.c" ];
        }
        {
          name = "mbsalign of GNU coreutils and c-ctype of gnulib";
          licenses = [ "LGPL-2.1-or-later" ];
          licenseFiles = [ "Documentation/licenses/COPYING.LGPL-2.1-or-later" ];
          noticeFiles = [ "lib/mbsalign.c" "include/cctype.h" ];
        }
        {
          name = "strv and timeutils of systemd";
          licenses = [ "LGPL-2.1-or-later" ];
          licenseFiles = [ "Documentation/licenses/COPYING.LGPL-2.1-or-later" ];
          noticeFiles = [ "lib/strv.c" "lib/timeutils.c" ];
        }
        {
          name = "The protocol header of Plymouth";
          licenses = [ "GPL-2.0-or-later" ];
          noticeFiles = [ "include/plymouth-ctrl.h" ];
          inPartLicenseFiles = true;
        }
        { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; noticeFiles = [ "lib/xxhash.c" ]; }
        { name = "CRC-64 of libcrc by Lammert Bies"; licenses = [ "MIT" ]; noticeFiles = [ "lib/crc64.c" ]; }
        # "You may use this program, or code or tables extracted from it,
        # as desired without restriction", with no SPDX identifier.
        {
          name = "CRC-32 by Gary S. Brown";
          licenses = [ "LicenseRef-Gary-Brown-CRC32" ];
          noticeFiles = [ "lib/crc32.c" "lib/crc32c.c" ];
        }
        { name = "MD5 by Colin Plumb"; licenses = [ "publicDomain" ]; }
        { name = "SHA-1 by Steve Reid"; licenses = [ "publicDomain" ]; }
        { name = "login.defs parsing by Thorsten Kukuk"; licenses = [ "BSD-3-Clause" ]; noticeFiles = [ "lib/logindefs.c" ]; }
        { name = "lastlog2 by Thorsten Kukuk"; licenses = [ "BSD-2-Clause" ]; noticeFiles = [ "liblastlog2/src/lastlog2.c" ]; }
        { name = "rfkill"; licenses = [ "ISC" ]; noticeFiles = [ "sys-utils/rfkill.c" ]; }
        { name = "flock by H. Peter Anvin"; licenses = [ "MIT" ]; noticeFiles = [ "sys-utils/flock.c" ]; }
        { name = "hardlink by Julian Andres Klode"; licenses = [ "MIT" ]; noticeFiles = [ "misc-utils/hardlink.c" ]; }
        # Its header says its conditions are in a COPYRIGHT file, which the
        # source does not hold; its man page says it may be distributed
        # under the GPL, and Debian lists it under util-linux's GPL-2+.
        { name = "setterm by Gordon Irlam"; licenses = [ "GPL-2.0-or-later" ]; noticeFiles = [ "term-utils/setterm.c" ]; }
      ];
      reason = "The DWARF compile units of its debug output, over all the programs and libraries of its outputs (more-util-linux only copies its more), show these compiled in by their headers besides its own code; the flex skeleton of libsmartcols' scanner carries no notice and flex puts no condition on its output.";
    };
  };
}
