# Entries for the parts of the e2e programs, whose nixpkgs differs from
# licensure's.
# Some are nix/known.nix's entries, re-scoped to versions someone compared and
# found the same.
# Some replace its entries where the sources differ.
# The rest are new, from looking through the sources of parts it does not
# cover.
# Each program takes the entries of the parts it has from here.
let
  known = import ../../../known.nix;

  # An entry of nix/known.nix, for the versions whose sources someone compared
  # with those of the versions it is about and found the same in what it says.
  at = name: versions: known.parts.${name} // { inherit versions; };
in
{
  # What the flake of a Haskell program, whose static executables carry the
  # runtime of GCC, would state in its policy: licensure cannot see what
  # compiles a package the flake makes, but the flake compiles them from their
  # own source with the GHC and GCC of its nixpkgs.
  stated.isCompiledByGplCompatibleSoftware = true;

  parts = {
    # The nixpkgs of the programs has the versions of these that nix/known.nix
    # is about, built from the same sources, but for the backports of glibc's
    # release branch, which are fewer and all among those of licensure's
    # nixpkgs, and a fix of krb5's build that only licensure's nixpkgs has.
    inherit (known.parts) gcc xgcc glibc xz curl openssl krb5 nghttp2 nghttp3 ngtcp2 publicsuffix-list brotli ncurses libunistring bash elfutils json-c libpsl rustc bzip2;
    # The C library, and the Haskell library of the same name that
    # nix/known.nix knows.
    inherit (known.parts) zlib;
    sqlite = at "sqlite" [ "3.54.0" ];
    libffi = at "libffi" [ "3.8.0" ];

    time-hourglass = {
      versions = [ "0.3.0" ];
      cSources.own = [ "cbits/unix.c" ];
      reason = "It is a fork of hourglass, and its only foreign file is that of hourglass, the same but for its line endings, under the copyright of Vincent Hanquez that its LICENSE holds.";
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
      versions = [ "2026f" "0.2.20260708.0" ];
      vendored = {
        code = [{ name = "The tz database"; licenses = [ "publicDomain" ]; }];
        reason = "The Haskell library compiles in the tz database as string literals and installs its zone files; the C package is the tz database and tzcode themselves.";
      };
    };
    # The C library, which a static program compiles in.
    musl = {
      versions = [ "1.2.6" ];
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
          { name = "The smoothsort of Lynn Ochs"; licenses = [ "MIT" ]; }
        ];
        reason = "Its COPYRIGHT names the code of others it holds, and the copyright comments of its sources for x86_64 say under which license each is; the memcpy of Bionic and of Arm are only for ARM.";
      };
    };
    # The C library alone; a program that has the Haskell library of the
    # same name too takes the entry about both instead.
    zstd = at "zstd" [ "1.5.7" ];
    typst = {
      versions = [ "0.15.1" ];
      vendored = {
        code = [
          { name = "Adaptations of colors.css, rustup, rustc, rust-analyzer and lipsum"; licenses = [ "MIT" ]; }
          { name = "Translations of Babel and Cleveref"; licenses = [ "LPPL-1.3c" "LPPL-1.2" ]; }
          { name = "Blending of Skia"; licenses = [ "BSD-3-Clause" ]; }
          { name = "powi of the compiler-rt of LLVM"; licenses = [ "Apache-2.0 WITH LLVM-exception" ]; }
        ];
        reason = "Its NOTICE names the code of others its own crates adapt; the crates it depends on are crates of their own.";
      };
    };
    # The C library, whose name a Haskell library of centjes shares.
    graphviz = {
      versions = [ "15.1.1" ];
      use = {
        is = "none";
        reason = "nixpkgs patches the Haskell library graphviz to run its programs by their store path, which only the functions that render graphs use, and centjes only writes the source of its graphs.";
      };
    };
    Chart-diagrams = {
      versions = [ "1.9.5.1" ];
      use = {
        is = "static";
        reason = "It is compiled in, and what is distributed refers to its store path only for data files, of which it installs none.";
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
    zstd = at "zstd" [ "1.5.7" "0.1.4.0" ] // {
      cSources.vendored = [
        { name = "zstd"; licenses = [ "BSD-3-Clause" ]; files = [ "zstd/" ]; }
        { name = "libdivsufsort"; licenses = [ "MIT" ]; files = [ "zstd/lib/dictBuilder/divsufsort.c" "zstd/lib/dictBuilder/divsufsort.h" ]; }
      ];
      reason = "zstd is BSD-3-Clause or GPL-2.0-only, at the recipient's choice; the Haskell library compiles in a copy of it, with the libdivsufsort of its dictionary builder.";
    };
  };

  # Parts of the programs whose name nix/known.nix shares between a C library
  # and a Haskell library, of which the programs have the C library alone.
  withoutHaskellLibrary = {
    zlib = builtins.removeAttrs known.parts.zlib [ "cSources" ] // { versions = [ "1.4" ]; };
  };

  fulfilments = {
    inherit (known.fulfilments) glibc ngtcp2 curl rustc;
    c-ares.vendored = {
      "inet_ntop and inet_net_pton from BIND".noticeFiles = [ "src/lib/inet_ntop.c" "src/lib/inet_net_pton.c" ];
      "getaddrinfo of the WIDE Project, through Android's Bionic".noticeFiles = [ "src/lib/ares_sortaddrinfo.c" ];
      "getopt from BSD".noticeFiles = [ "src/tools/ares_getopt.c" ];
    };
    # nixpkgs lists two licenses for the C package, and its one LICENSE file
    # holds both.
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
      "The smoothsort of Lynn Ochs".noticeFiles = [ "src/stdlib/qsort.c" ];
    };
  };
}
