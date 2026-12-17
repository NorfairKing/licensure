{
  acl = {
    versions = [ "2.4.0" ];
    vendored = {
      code = [ ];
      reason = "Its libacl, libmisc and tools sources carry only headers of Andreas Gruenbacher and SGI, the project's own authors, and the m4 and build-aux files of Autotools and gettext only run to build it.";
    };
  };
  attr = {
    versions = [ "2.6.0" ];
    vendored = {
      code = [ ];
      reason = "Its libattr, libmisc and tools sources carry only headers of Andreas Gruenbacher, SGI and Dmitry V. Levin, contributors of the project itself, and the m4 and build-aux files of Autotools and gettext only run to build it.";
    };
  };
  audit = {
    versions = [ "4.2.1" ];
    vendored = {
      code = [
        { name = "libev"; licenses = [ "BSD-2-Clause" ]; noticeFiles = [ "src/libev/ev.c" ]; }
      ];
      reason = "src/libev holds a copy of libev, which the Makefile links into auditd in the bin output (libev is BSD-2-Clause or GPL-2.0-or-later, so its BSD-2-Clause terms are named), while the IBM zos-remote plugin is no installed program and the rest carries only Red Hat and Steve Grubb headers.";
    };
  };
  libbsd = {
    versions = [ "0.12.2" ];
    vendored = {
      code = [
        { name = "BSD-3-Clause code of Berkeley and FreeBSD"; licenses = [ "BSD-3-Clause" ]; inPartLicenseFiles = true; }
        { name = "BSD-2-Clause code of NetBSD and FreeBSD"; licenses = [ "BSD-2-Clause" ]; inPartLicenseFiles = true; }
        { name = "ISC code of OpenBSD and ISC"; licenses = [ "ISC" ]; inPartLicenseFiles = true; }
        { name = "setproctitle of William Ahern"; licenses = [ "MIT" ]; inPartLicenseFiles = true; }
        { name = "ChaCha and explicit_bzero of OpenBSD"; licenses = [ "publicDomain" ]; }
        { name = "setproctitle man page of Peter Wemm"; licenses = [ "LicenseRef-BSD-5-Clause-Peter-Wemm" ]; inPartLicenseFiles = true; }
        { name = "md5 man page of Poul-Henning Kamp"; licenses = [ "Beerware" ]; inPartLicenseFiles = true; }
      ];
      reason = "Its COPYING lists the origin and license of every file, which matches the headers of src/ and include/bsd, and the sources of the libbsd.so in its out output, its headers in dev and its man pages are those of that list.";
    };
  };
  libcap-ng = {
    versions = [ "0.9.6" ];
    vendored = {
      code = [ ];
      reason = "The src and utils files, which make up its out output, carry only Red Hat and Steve Grubb headers, and the SWIG bindings are no part of what it installs.";
    };
  };
  libmd = {
    versions = [ "1.3.0" ];
    vendored = {
      code = [
        { name = "SHA-2 of Aaron D. Gifford"; licenses = [ "BSD-3-Clause" ]; inPartLicenseFiles = true; }
        { name = "RIPEMD-160 of Markus Friedl"; licenses = [ "BSD-2-Clause" ]; inPartLicenseFiles = true; }
        { name = "SHA-3 of Thomas Moestl and Taylor R. Campbell"; licenses = [ "BSD-2-Clause" ]; inPartLicenseFiles = true; }
        { name = "MD2 of the NetBSD Foundation"; licenses = [ "BSD-2-Clause" ]; inPartLicenseFiles = true; }
        { name = "Hash helpers of Poul-Henning Kamp"; licenses = [ "Beerware" ]; inPartLicenseFiles = true; }
        { name = "Man pages of Todd C. Miller"; licenses = [ "ISC" ]; inPartLicenseFiles = true; }
        { name = "MD4, MD5 and SHA-1 of Colin Plumb and Steve Reid"; licenses = [ "publicDomain" ]; }
      ];
      reason = "Its COPYING lists the origin and license of each file, which matches the headers of the src/*.c files that make up libmd.so and the man pages in the man output.";
    };
  };
  libxcrypt = {
    versions = [ "4.5.2" ];
    vendored = {
      code = [
        {
          name = "yescrypt and scrypt of Alexander Peslyak and Colin Percival";
          licenses = [ "BSD-2-Clause" "0BSD" ];
          noticeFiles = [ "lib/alg-yescrypt-opt.c" "lib/alg-yescrypt.h" ];
        }
        {
          name = "SHA-256 and SHA-512 of Colin Percival";
          licenses = [ "BSD-2-Clause" ];
          noticeFiles = [ "lib/alg-sha256.c" "lib/alg-sha512.c" ];
        }
        {
          name = "GOST R 34.11-2012 of Alexey Degtyarev";
          licenses = [ "BSD-2-Clause" ];
          noticeFiles = [ "lib/alg-gost3411-2012-core.c" ];
        }
        { name = "bcrypt of Solar Designer"; licenses = [ "publicDomain" ]; }
        { name = "SHA-512 crypt of Ulrich Drepper"; licenses = [ "CC0-1.0" ]; }
      ];
      reason = "Its LICENSING inventories every file's origin, and the hash functions in the installed libcrypt.so (yescrypt, gost-yescrypt, sm3-yescrypt, scrypt, bcrypt, sha512crypt) limit it to the files of those, leaving the DES, MD5, SHA-1, NT and Sun MD5 files, which are not compiled in, out.";
    };
  };
  linux-pam = {
    versions = [ "1.7.3" ];
    vendored = {
      code = [
        { name = "MD5 crypt of Poul-Henning Kamp"; licenses = [ "Beerware" ]; spdxTexts = [ "Beerware" ]; }
        { name = "MD5 of Colin Plumb"; licenses = [ "publicDomain" ]; }
        {
          name = "argv_parse of Theodore Ts'o";
          licenses = [ "ISC" ];
          noticeFiles = [
            "modules/pam_namespace/argv_parse.c"
            "modules/pam_namespace/argv_parse.h"
          ];
        }
        {
          name = "login_access of Wietse Venema";
          licenses = [ "LicenseRef-Venema-logdaemon" ];
          noticeFiles = [ "modules/pam_access/pam_access.c" ];
        }
      ];
      reason = "The headers of modules/ and libpam* show these four pieces, compiled into pam_unix.so, pam_namespace.so and pam_access.so of its out output, while the rest carries the PAM license of its own authors and unused lckpwdf.-c is no built file.";
    };
  };
  lz4 = {
    versions = [ "1.10.0" ];
    vendored = {
      code = [
        { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; noticeFiles = [ "lib/xxhash.c" ]; }
      ];
      reason = "lib/xxhash.c is compiled into liblz4 by the Makefile's wildcard of lib/*.c and linked into the lz4 program, and nothing else of other projects is in lib or programs.";
    };
  };
  shadow = {
    versions = [ "4.20.4" ];
    vendored = {
      code = [
        { name = "nologin of the FreeBSD Project"; licenses = [ "BSD-2-Clause" ]; noticeFiles = [ "src/nologin.c" ]; }
        { name = "tcb functions of Solar Designer and Rafal Wojtczuk"; licenses = [ "0BSD" ]; }
        { name = "salt of J.T. Conklin"; licenses = [ "Unlicense" ]; }
      ];
      reason = "Each file of lib, libsubid and src carries an SPDX header, which names these three as the only ones of other projects that are built (readpassphrase.c and freezero.c are skipped because libbsd is linked, and login_nopam.c of Wietse Venema is empty because PAM is used).";
    };
  };
  tcb = {
    versions = [ "1.2" ];
    vendored = {
      code = [
        { name = "pam_unix of Linux-PAM"; licenses = [ "LicenseRef-Linux-PAM" ]; inPartLicenseFiles = true; }
      ];
      reason = "Its pam_tcb is derived from Linux-PAM's pam_unix, as the LICENSE and pam_tcb sources show, while the unmodified originals in orig_copyright are only a reference and are not built.";
    };
  };

  numactl = {
    versions = [ "2.0.18" ];
    licenses = {
      are = [ "LGPL-2.1-only" ];
      reason = "Its library, libnuma, which GHC's runtime loads, is LGPL-2.1; its programs, under GPL-2.0-only, are in the same output.";
    };
    vendored = {
      code = [ ];
      reason = "Its source holds no code of other projects.";
    };
  };
}
