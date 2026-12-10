# What nix/known.nix says about licensure's nixpkgs, said about the versions
# that the nixpkgs of the programs here have, each for the versions someone
# compared with those it was found for, what it said about versions whose
# sources differ in what it says, and what someone found looking through the
# source of parts it says nothing about.
# Each program takes the entries of the parts it has from here.
let
  known = import ../../../known.nix;

  # An entry of nix/known.nix, for the versions whose sources someone compared
  # with those of the versions it is about and found the same in what it says.
  at = name: versions: known.parts.${name} // { inherit versions; };
in
{
  parts = {
    gcc = at "gcc" [ "14.3.0" "15.2.0" "15.3.0" ];
    xgcc = at "xgcc" [ "14.3.0" "15.2.0" "15.3.0" ];
    # What nix/known.nix said about glibc 2.42, from before glibc compiled in
    # the binary64 math of CORE-MATH.
    glibc = {
      versions = [ "2.40" "2.42" ];
      vendored = {
        code = [{ name = "The resolver of BIND"; licenses = [ "ISC" ]; }];
        reason = "Its LICENSES file carries the notices of the code of others it holds, but for the copyright of the Internet Systems Consortium on its resolver.";
      };
    };
    xz = at "xz" [ "5.8.1" "5.8.3" ];
    curl = at "curl" [ "8.17.0" "8.18.0" "8.20.0" "8.22.0" ];
    openssl = at "openssl" [ "3.6.0" "3.6.1" "3.6.2" "3.6.5" ];
    krb5 = at "krb5" [ "1.22.1" "1.22.2" ];
    nghttp2 = at "nghttp2" [ "1.67.1" "1.68.1" "1.69.0" ];
    nghttp3 = at "nghttp3" [ "1.12.0" "1.15.0" ];
    # What nix/known.nix said about ngtcp2 1.22.1, from before ngtcp2 replaced
    # the windowed filter of Chromium with its own.
    ngtcp2 = {
      versions = [ "1.17.0" "1.22.1" ];
      vendored = {
        code = [
          # Apache-2.0 or MIT, at the recipient's choice.
          { name = "PCG by Melissa O'Neill"; licenses = [ "MIT" ]; }
          { name = "The windowed filter of Chromium"; licenses = [ "BSD-3-Clause" ]; }
        ];
        reason = "It compiles in these, and nothing else of other projects.";
      };
    };
    publicsuffix-list = at "publicsuffix-list" [ "0-unstable-2025-10-08" "0-unstable-2025-12-28" "0-unstable-2026-01-25" "0-unstable-2026-03-26" "0-unstable-2026-05-13" ];
    brotli = at "brotli" [ "1.1.0" "1.2.0" ];
    # The C library, and the Haskell library of the same name that
    # nix/known.nix knows.
    zlib = at "zlib" [ "1.3.1" "1.3.2" "0.7.1.1" ];
    # Their nixpkgs call it publicDomain already.
    sqlite = builtins.removeAttrs (at "sqlite" [ "3.50.4" "3.51.2" "3.53.3" ]) [ "licenses" "reason" ];
    ncurses = at "ncurses" [ "6.5" ];
    libunistring = at "libunistring" [ "1.4.1" ];
    bash = at "bash" [ "5.3p3" "5.3p9" ];
    elfutils = at "elfutils" [ "0.194" ];
    json-c = at "json-c" [ "0.18" ];
    libpsl = at "libpsl" [ "0.21.5" ];
    rustc = at "rustc" [ "1.95.0" ];
    alex = at "alex" [ "3.5.4.0" ];

    bzip2 = at "bzip2" [ "1.0.8" ] // {
      licenses = [ "bzip2-1.0.6" ];
      reason = "Its LICENSE is the license of bzip2 1.0.6, which these nixpkgs call BSD-4-Clause.";
    };
    libffi = {
      versions = [ "3.5.2" ];
      vendored = {
        code = [{ name = "dlmalloc"; licenses = [ "publicDomain" ]; }];
        reason = "It compiles in dlmalloc 2.8.3, which Doug Lea dedicated to the public domain, and nothing else of other projects.";
      };
    };
    hashable = {
      versions = [ "1.5.0.0" ];
      cSources = known.parts.hashable.cSources // {
        vendored = [
          { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash-0.8.2/" ]; }
        ];
      };
    };
    c-ares = {
      versions = [ "1.34.5" "1.34.6" "1.34.8" ];
      vendored = {
        code = [
          { name = "inet_ntop and inet_net_pton from BIND"; licenses = [ "ISC" ]; }
          { name = "getaddrinfo of the WIDE Project, through Android's Bionic"; licenses = [ "BSD-3-Clause" ]; }
          { name = "getopt from BSD"; licenses = [ "BSD-3-Clause" ]; }
        ];
        reason = "Its library compiles in BIND's address conversion and Bionic's address sorting, and adig and ahost, in its out output, BSD's getopt; Apple's dnsinfo.h is only compiled for macOS.";
      };
    };
    # Both the tz database of IANA and the Haskell library that compiles it in
    # are named tzdata.
    tzdata = {
      versions = [ "2025b" "2025c" "2026b" "2026c" "0.2.20250115.0" ];
      vendored = {
        code = [{ name = "The tz database"; licenses = [ "publicDomain" ]; }];
        reason = "The Haskell library compiles in the tz database as string literals and installs its zone files; the C package is the tz database and tzcode themselves.";
      };
    };
    # The C library, which a static program compiles in.
    musl = {
      versions = [ "1.2.5" ];
      use = {
        is = "static";
        reason = "It is the C library of what is linked statically against it, which compiles it in.";
      };
      vendored = {
        code = [
          { name = "The math library of Sun Microsystems, through FreeBSD"; licenses = [ "SunPro" ]; }
          { name = "The math library of David Schultz, Steven G. Kargl and Bruce D. Evans, through FreeBSD"; licenses = [ "BSD-2-Clause" ]; }
          { name = "The math library of Stephen L. Moshier, through OpenBSD"; licenses = [ "ISC" ]; }
          { name = "The optimized routines of Arm"; licenses = [ "MIT" ]; }
          { name = "TRE"; licenses = [ "BSD-2-Clause" ]; }
          { name = "FreeSec"; licenses = [ "BSD-3-Clause" ]; }
          { name = "The MD5 crypt of Poul-Henning Kamp"; licenses = [ "BSD-2-Clause" ]; }
          { name = "The blowfish crypt of Solar Designer"; licenses = [ "publicDomain" ]; }
          { name = "The smoothsort of Valentin Ochs"; licenses = [ "MIT" ]; }
        ];
        reason = "Its COPYRIGHT names the code of others it holds, and the copyright comments of its sources for x86_64 say under which license each is; the memcpy of Bionic and of Arm are only for ARM.";
      };
    };
    # The C library alone; withHaskellLibrary.zstd is it and the Haskell
    # library of the same name.
    zstd = at "zstd" [ "1.5.7" ];
    typst = {
      versions = [ "0.14.2" ];
      vendored = {
        code = [
          { name = "Adaptations of colors.css, rustup and rust-analyzer"; licenses = [ "MIT" ]; }
          { name = "Translations of Babel and Cleveref"; licenses = [ "LPPL-1.3c" "LPPL-1.2" ]; }
          { name = "Blending of Skia"; licenses = [ "BSD-3-Clause" ]; }
        ];
        reason = "Its NOTICE names the code of others its own crates adapt; the crates it depends on are crates of their own.";
      };
    };
    # The C library, whose name a Haskell library of centjes shares.
    graphviz = {
      versions = [ "12.2.1" ];
      use = {
        is = "none";
        reason = "Only the test suite of the Haskell library graphviz runs it.";
      };
    };
    Chart-diagrams = {
      versions = [ "1.9.5.1" ];
      use = {
        is = "static";
        reason = "It is compiled in, and what is distributed refers to its store path only for data files, of which it installs none.";
      };
    };
    postgresql = {
      versions = [ "17.10" ];
      use = {
        is = "none";
        reason = "Only the test suites of the Haskell libraries that are built with it, such as persistent-postgresql, esqueleto and postgresql-simple, run a database with it.";
      };
    };
    libxml2 = {
      versions = [ "2.15.1" "2.15.2" "2.15.3" "2.15.4" ];
      vendored = {
        code = [
          { name = "Timsort by Christopher Swenson"; licenses = [ "MIT" ]; }
          { name = "base64 by John Walker"; licenses = [ "publicDomain" ]; }
        ];
        reason = "Its XPath compiles in Swenson's Timsort, and its writer an adaptation of Walker's base64, and nothing else of other projects.";
      };
    };
  };

  # Parts of the programs that have both a C library and a Haskell library of
  # the same name, whose foreign files only the Haskell library has.
  withHaskellLibrary = {
    # The C library, which nix/known.nix knows, and the Haskell library of the
    # same name, which compiles in a copy of it.
    zstd = at "zstd" [ "1.5.7" "0.1.3.0" ] // {
      cSources.vendored = [
        { name = "zstd"; licenses = [ "BSD-3-Clause" ]; files = [ "zstd/" ]; }
        { name = "libdivsufsort"; licenses = [ "MIT" ]; files = [ "zstd/lib/dictBuilder/divsufsort.c" "zstd/lib/dictBuilder/divsufsort.h" ]; }
      ];
      reason = "zstd is BSD-3-Clause or GPL-2.0-only, at the recipient's choice; the Haskell library compiles in a copy of it, with the libdivsufsort of its dictionary builder.";
    };
  };

  fulfilments = {
    # Before glibc split COPYING into COPYINGv2 and COPYINGv3.
    glibc = known.fulfilments.glibc // {
      excludedLicenseFiles = [ "COPYING" ];
      reason = "COPYING is the license of its programs, in its bin output.";
      vendored."The resolver of BIND".noticeFiles = [ "resolv/ns_name_skip.c" ];
    };
    ngtcp2.vendored = known.fulfilments.ngtcp2.vendored // {
      # The license it refers to is not in its source.
      "The windowed filter of Chromium" = {
        noticeFiles = [ "lib/ngtcp2_window_filter.c" ];
        spdxTexts = [ "BSD-3-Clause" ];
      };
    };
    # Before std's crates were vendored apart from the compiler's.
    rustc = known.fulfilments.rustc // {
      vendored = known.fulfilments.rustc.vendored // {
        addr2line.licenseFiles = [ "vendor/addr2line-0.25.1/LICENSE-MIT" ];
        cfg-if.licenseFiles = [ "vendor/cfg-if-1.0.4/LICENSE-MIT" ];
        gimli.licenseFiles = [ "vendor/gimli-0.32.3/LICENSE-MIT" ];
        hashbrown.licenseFiles = [ "vendor/hashbrown-0.16.1/LICENSE-MIT" ];
        libc.licenseFiles = [ "vendor/libc-0.2.178/LICENSE-MIT" ];
        object.licenseFiles = [ "vendor/object-0.37.3/LICENSE-MIT" ];
        rustc-demangle.licenseFiles = [ "vendor/rustc-demangle-0.1.27/LICENSE-MIT" ];
      };
    };
    curl = known.fulfilments.curl // {
      vendored = known.fulfilments.curl.vendored // {
        # Where its notice is moves between versions, and that names no
        # holder of its ISC license.
        "The SSH path parsing of curl".spdxTexts = [ "ISC" ];
      };
    };
    hashable.vendored.xxHash.noticeFiles = [ "xxHash-0.8.2/xxhash.h" ];
    c-ares.vendored = {
      "inet_ntop and inet_net_pton from BIND".noticeFiles = [ "src/lib/inet_ntop.c" "src/lib/inet_net_pton.c" ];
      "getaddrinfo of the WIDE Project, through Android's Bionic".noticeFiles = [ "src/lib/ares_sortaddrinfo.c" ];
      "getopt from BSD".noticeFiles = [ "src/tools/ares_getopt.c" ];
    };
    # nixpkgs lists two licenses for the C package, and both hold one LICENSE.
    tzdata.licenseFiles = [ "LICENSE" ];
    libxml2.vendored."Timsort by Christopher Swenson".noticeFiles = [ "timsort.h" ];
    musl.vendored = {
      "The math library of Sun Microsystems, through FreeBSD".noticeFiles = [ "src/math/__cos.c" "src/math/__tanl.c" "src/math/cbrtl.c" ];
      "The math library of David Schultz, Steven G. Kargl and Bruce D. Evans, through FreeBSD".noticeFiles = [ "src/complex/ccosh.c" "src/complex/cexp.c" "src/complex/csqrt.c" "src/complex/ctanh.c" "src/math/exp2l.c" "src/math/fmal.c" ];
      "The math library of Stephen L. Moshier, through OpenBSD".noticeFiles = [ "src/complex/catan.c" ];
      "The optimized routines of Arm" = {
        noticeFiles = [ "src/math/exp.c" ];
        spdxTexts = [ "MIT" ];
      };
      TRE.noticeFiles = [ "src/regex/tre.h" ];
      FreeSec.noticeFiles = [ "src/crypt/crypt_des.c" ];
      "The MD5 crypt of Poul-Henning Kamp".noticeFiles = [ "src/crypt/crypt_md5.c" ];
      "The smoothsort of Valentin Ochs".noticeFiles = [ "src/stdlib/qsort.c" ];
    };
    # Its license is overridden, and LICENSE is the notice of it.
    bzip2.licenseFiles = [ "LICENSE" ];
  };
}
