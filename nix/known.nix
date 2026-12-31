# [tag:Known] What licensure knows about parts that many users distribute,
# where nixpkgs gets them wrong or leaves something out, by part name.
# Each key a user's own entry for a part says replaces that key here, and the
# rest of the entry here stays.
#
# Every entry of a part's licenses or vendored, and every one that takes a
# whole directory of a source to be the part's own, is about the versions
# someone looked at, and an override of licenses about the outputs its reason
# holds for, so that a part of another version, or with other outputs in the
# runtime closure, falls back to what nixpkgs says, and fails until someone
# looks again.
# One that names each file of a part's own needs none, as any file it does
# not name fails.
# Neither does one whose license is not expected to ever change, which says so.
# What it says about how a part is used only applies where licensure cannot
# tell otherwise.
#
# Nothing here is about any one user, so licensure never reports an entry here
# as stale.
# Keeping it in step with nixpkgs is left to the known check.
# That check runs both stages over a program that depends on every part named
# here, with all of it as the program's own overrides, which can go stale.
#
# What the code of other projects in the C libraries is someone found reading
# their sources and their nixpkgs expressions, for the versions named.
# The notices of contributors to a project itself, under its own license,
# that its license files do not repeat, are left out.
let
  # What is distributed of GCC is its runtime: libgcc and its start files,
  # compiled into every program it compiles, and its runtime libraries,
  # libgcc_s and libstdc++, which nixpkgs builds twice, as gcc and as xgcc.
  # The code of others either of them holds is listed whichever is
  # distributed, because licensure cannot tell which a program takes.
  gccParts = {
    versions = [ "16.2.0" ];
    onlyOutputs = [ "lib" "libgcc" ];
    licenses = [ "GPL-3.0-or-later WITH GCC-exception-3.1" ];
    reason = "Its runtime is covered by the GCC Runtime Library Exception.";
    use = {
      is = "static";
      reason = "libgcc and its start files are compiled into every program it compiles.";
    };
    vendored = {
      code = [
        { name = "fast_float"; licenses = [ "MIT" ]; }
        # Apache-2.0 or BSL-1.0, at the recipient's choice.
        { name = "Ryu"; licenses = [ "BSL-1.0" ]; }
        # A permission notice like HPND's, with no SPDX identifier of its own.
        { name = "The STL of HP and SGI"; licenses = [ "LicenseRef-HP-SGI-STL" ]; }
        { name = "The tz database"; licenses = [ "publicDomain" ]; }
        { name = "cp-demangle from libiberty"; licenses = [ "GPL-2.0-or-later WITH GCC-exception-2.0" ]; }
        { name = "soft-fp from the GNU C Library"; licenses = [ "LGPL-2.1-or-later WITH GCC-exception-2.0" ]; }
      ];
      reason = "libstdc++ compiles in fast_float, Ryu, the STL of HP and SGI, the tz database and libiberty's cp-demangle, and libgcc_s soft-fp, as their build files and the built libraries' symbols show.";
    };
  };
  gccFulfilments = {
    licenseFiles = [ "COPYING3" "COPYING.RUNTIME" ];
    excludedLicenseFiles = [ "COPYING" "COPYING.LIB" "COPYING3.LIB" ];
    reason = "COPYING and COPYING.LIB are the notices of the code of others its runtime libraries hold, and COPYING3.LIB is about none of them.";
    vendored = {
      fast_float.noticeFiles = [ "libstdc++-v3/src/c++17/fast_float/fast_float.h" ];
      "The STL of HP and SGI".noticeFiles = [
        "libstdc++-v3/src/c++98/tree.cc"
        "libstdc++-v3/src/c++98/list.cc"
        "libstdc++-v3/src/c++98/strstream.cc"
      ];
      "cp-demangle from libiberty" = {
        licenseFiles = [ "COPYING" ];
        noticeFiles = [ "libiberty/cp-demangle.c" ];
      };
      "soft-fp from the GNU C Library" = {
        licenseFiles = [ "COPYING.LIB" ];
        noticeFiles = [ "libgcc/soft-fp/addtf3.c" ];
      };
    };
  };
  # More parts, written as a user writes entries, split as the two stages read
  # them.
  entries = import ./entries.nix { parts = import ./known; };
  # What nix/known/ says of parts, beside what is written here, which must say
  # nothing of the same parts, as one would replace the other unseen.
  beside = what: written:
    let
      both = builtins.attrNames (builtins.intersectAttrs entries.${what} written);
    in
    if both == [ ] then entries.${what} // written
    else throw "nix/known.nix: both nix/known/ and its own ${what} name ${builtins.concatStringsSep ", " both}";
  noneOfOthers = versions: reason: {
    inherit versions;
    vendored = { code = [ ]; inherit reason; };
  };
  # crypton is a fork of cryptonite with the same foreign files, except that
  # many of them are prefixed with the library's own name.
  cryptonCSources = prefix:
    let
      prefixed = file: "cbits/${prefix}_${file}";
    in
    {
      own = [
        "cbits/aes/block128.h"
        "cbits/aes/generic.c"
        "cbits/aes/generic.h"
        "cbits/aes/gf.c"
        "cbits/aes/gf.h"
        "cbits/aes/x86ni.c"
        "cbits/aes/x86ni.h"
        "cbits/aes/x86ni_impl.c"
      ] ++ map prefixed [
        "aes.c"
        "aes.h"
        "align.h"
        "bitfn.h"
        "blake2b.c"
        "blake2b.h"
        "blake2bp.c"
        "blake2bp.h"
        "blake2s.c"
        "blake2s.h"
        "blake2sp.c"
        "blake2sp.h"
        "chacha.c"
        "chacha.h"
        "cpu.c"
        "cpu.h"
        "curve25519.h"
        "md2.c"
        "md2.h"
        "md4.c"
        "md4.h"
        "md5.c"
        "md5.h"
        "poly1305.c"
        "poly1305.h"
        "rc4.c"
        "rc4.h"
        "ripemd.c"
        "ripemd.h"
        "salsa.c"
        "salsa.h"
        "scrypt.c"
        "sha1.c"
        "sha1.h"
        "sha256.c"
        "sha256.h"
        "sha3.c"
        "sha3.h"
        "sha512.c"
        "sha512.h"
        "skein.h"
        "skein256.c"
        "skein256.h"
        "skein512.c"
        "skein512.h"
        "tiger.c"
        "tiger.h"
      ];
      vendored = [
        { name = "Argon2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/argon2/" ]; }
        { name = "BLAKE2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/blake2/" ]; }
        { name = "curve25519-donna"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/curve25519/" ]; }
        { name = "ed25519-donna"; licenses = [ "publicDomain" ]; files = [ "cbits/ed25519/" ]; }
        { name = "Ed448-Goldilocks"; licenses = [ "MIT" ]; files = [ "cbits/decaf/" ]; }
        { name = "fast-pbkdf2"; licenses = [ "CC0-1.0" ]; files = map prefixed [ "pbkdf2.c" "pbkdf2.h" ]; }
        { name = "P-256 from the Android Open Source Project"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/p256/" "cbits/include32/p256/" "cbits/include64/p256/" ]; }
        { name = "Whirlpool"; licenses = [ "publicDomain" ]; files = map prefixed [ "whirlpool.c" "whirlpool.h" ]; }
        { name = "XSalsa by Brandon Hamilton"; licenses = [ "BSD-3-Clause" ]; files = map prefixed [ "xsalsa.c" "xsalsa.h" ]; }
        { name = "Hash prefixes by Olivier Chéron"; licenses = [ "BSD-2-Clause" ]; files = map prefixed [ "hash_prefix.c" "hash_prefix.h" ]; }
        { name = "RDRAND by Thomas DuBuisson"; licenses = [ "BSD-3-Clause" ]; files = [ (prefixed "rdrand.c") ]; }
      ];
    };
  cryptonNotices = prefix: {
    Argon2.noticeFiles = [ "cbits/argon2/argon2.c" ];
    BLAKE2.noticeFiles = [ "cbits/blake2/ref/blake2b-ref.c" ];
    curve25519-donna.noticeFiles = [ "cbits/curve25519/curve25519-donna.c" ];
    # Its notice refers to a license file that the library leaves out.
    Ed448-Goldilocks = {
      noticeFiles = [ "cbits/decaf/ed448goldilocks/decaf.c" ];
      spdxTexts = [ "MIT" ];
    };
    fast-pbkdf2.noticeFiles = [ "cbits/${prefix}_pbkdf2.c" ];
    "P-256 from the Android Open Source Project".noticeFiles = [ "cbits/p256/p256.c" ];
    "XSalsa by Brandon Hamilton".noticeFiles = [ "cbits/${prefix}_xsalsa.c" ];
    "Hash prefixes by Olivier Chéron".noticeFiles = [ "cbits/${prefix}_hash_prefix.c" ];
    "RDRAND by Thomas DuBuisson".noticeFiles = [ "cbits/${prefix}_rdrand.c" ];
  };
  # nixpkgs' nix gathers the components of Nix into its outputs by their
  # store paths: its command line, and on Linux its namespace wrapper, into
  # its out, its manual into its doc and man, and the headers of its
  # libraries into its dev.
  # Its command line links against every one of those libraries, so the walk
  # finds them from it.
  # It keeps no attribute of its manual or wrapper, but its overrideScope
  # returns what the scope of its components makes its nix-everything, so
  # one that makes that the scope itself returns the scope.
  # Only nix as nixpkgs gives it has that overrideScope, which none of its
  # outputs keeps.
  # The scope of a nixpkgs before 26.05 has no namespace wrapper, and one a
  # NixOS system is evaluated with can be that old, so only the components
  # its scope has are taken.
  nixSplices = nix:
    let
      components = nix.overrideScope (scope: _: { nix-everything = scope; });
      wanted = [ "nix-cli" "nix-manual" ] ++ (if nix.stdenv.hostPlatform.isLinux then [ "nix-nswrapper" ] else [ ]);
    in
    if nix ? overrideScope
    then builtins.filter (component: component != null) (map (name: components.${name} or null) wanted)
    else [ ];
in
{
  parts = beside "parts" ({
    gcc = gccParts;
    xgcc = gccParts;
    gmp-with-cxx = {
      versions = [ "6.3.0" ];
      licenses = [ "LGPL-3.0-or-later" ];
      reason = "GMP is LGPL-3.0-or-later or GPL-2.0-or-later, at the recipient's choice.";
      vendored = { code = [ ]; reason = "Its source holds no code of other projects."; };
    };
    elfutils = {
      versions = [ "0.195" ];
      onlyOutputs = [ "out" ];
      licenses = [ "LGPL-3.0-or-later" ];
      reason = "Its libraries, in its out output, are GPL-2.0-or-later or LGPL-3.0-or-later, at the recipient's choice; its programs, under GPL-3.0-or-later, are in its bin output.";
      vendored = {
        code = [{ name = "elf.h and dl-hash.h from the GNU C Library"; licenses = [ "LGPL-2.1-or-later" ]; }];
        reason = "libelf compiles in these two headers of glibc, and nothing else of other projects.";
      };
    };
    keyutils = {
      versions = [ "1.6.3" ];
      onlyOutputs = [ "lib" ];
      licenses = [ "LGPL-2.1-or-later" ];
      reason = "Its library, in its lib output, is LGPL; its programs, under the GPL, are in its out output.";
      vendored = { code = [ ]; reason = "Its source holds no code of other projects."; };
    };
    xz = {
      versions = [ "5.8.4" ];
      onlyOutputs = [ "out" ];
      licenses = [ "0BSD" ];
      reason = "liblzma, in its out output, is 0BSD; its GPL scripts are in its bin output.";
      vendored = { code = [ ]; reason = "liblzma holds no code of other projects."; };
    };
    libidn2 = {
      versions = [ "2.3.8" ];
      onlyOutputs = [ "out" ];
      licenses = [ "LGPL-3.0-or-later" ];
      # nixpkgs' libidn2 is a copy, without its references to the bootstrap,
      # of the libidn2 that nixpkgs builds from source with its GCC, so what
      # compiled it is that GCC, which the copy has no compiler to show.
      isCompiledByGplCompatibleSoftware = true;
      reason = "Its library, in its out output, is LGPL-3.0-or-later or GPL-2.0-or-later, at the recipient's choice; its program, under GPL-3.0-or-later, is in its bin output.";
      vendored = {
        code = [
          # A permission notice with no SPDX identifier.
          { name = "Punycode by Adam M. Costello"; licenses = [ "LicenseRef-Costello-Punycode" ]; }
          { name = "Gnulib"; licenses = [ "LGPL-2.1-or-later" ]; }
        ];
        reason = "Its library compiles in Costello's Punycode sample code and parts of Gnulib.";
      };
    };
    zstd = {
      versions = [ "1.6.0" ];
      licenses = [ "BSD-3-Clause" ];
      reason = "zstd is BSD-3-Clause or GPL-2.0-only, at the recipient's choice.";
      vendored = {
        code = [{ name = "libdivsufsort"; licenses = [ "MIT" ]; }];
        reason = "Its dictionary builder compiles in libdivsufsort, and nothing else of other projects.";
      };
    };

    # The locales of glibc, built of its source, which nixpkgs says no license
    # of.
    glibc-locales = {
      versions = [ "2.44" ];
      licenses = [ "LGPL-2.1-or-later" ];
      reason = "It is the locale archive glibc builds of its own source, whose COPYING.LIB is the LGPL 2.1 or later; its locale data files say the Free Software Foundation claims no copyright interest in them.";
    };
    # The configuration of a Linux kernel, generated from its Kconfig, which
    # nixpkgs says no license of.
    # It is about every version, as neither the license of Linux nor what the
    # configuration is generated from is expected to ever change.
    linux-config = {
      licenses = [ "GPL-2.0-only" ];
      reason = "It is generated from the Kconfig files of Linux, which are under its COPYING, the GPL 2.0 only.";
    };
    glibc = {
      versions = [ "2.44" ];
      vendored = {
        code = [
          { name = "The resolver of BIND"; licenses = [ "ISC" ]; }
          { name = "The binary64 math of CORE-MATH"; licenses = [ "MIT" ]; }
        ];
        reason = "Its LICENSES file carries the notices of the code of others it holds, but for the copyright of the Internet Systems Consortium on its resolver, and those of the authors of the binary64 functions of CORE-MATH in libm that its notice for the binary32 ones of CORE-MATH does not name.";
      };
    };
    curl = {
      versions = [ "8.23.0" ];
      vendored = {
        code = [
          { name = "inet_ntop and inet_pton from BIND"; licenses = [ "ISC" ]; }
          # Tagged "curl AND ISC", with no ISC copyright holder named.
          { name = "The SSH path parsing of curl"; licenses = [ "ISC" ]; }
        ];
        reason = "It compiles in BIND's address conversion and ISC-licensed path parsing, and nothing else of other projects.";
      };
    };
    krb5 = {
      versions = [ "1.22.3" ];
      vendored = {
        code = [
          { name = "com_err of MIT's SIPB"; licenses = [ "LicenseRef-MIT-SIPB" ]; }
          { name = "Code of Cloudera"; licenses = [ "BSD-2-Clause" ]; }
          { name = "One-time passwords of NORDUnet and Red Hat"; licenses = [ "BSD-2-Clause" ]; }
          # Its copyright is Rensselaer Polytechnic Institute's, and it states
          # no license.
          { name = "RC4 of Rensselaer Polytechnic Institute"; licenses = [ "LicenseRef-RPI-RC4" ]; }
        ];
        reason = "Its NOTICE carries the notices of the code of others it holds, but for these, which nixpkgs' build, with its builtin crypto and its own com_err, compiles in.";
      };
    };
    libffi = {
      versions = [ "3.8.1" ];
      vendored = {
        code = [{ name = "dlmalloc"; licenses = [ "CC0-1.0" ]; }];
        reason = "It compiles in dlmalloc, and nothing else of other projects.";
      };
    };
    json-c = {
      versions = [ "0.19" ];
      vendored = {
        code = [{ name = "lookup3 by Bob Jenkins"; licenses = [ "publicDomain" ]; }];
        reason = "It compiles in lookup3, and nothing else of other projects.";
      };
    };
    libpq = {
      versions = [ "18.7" ];
      vendored = {
        code = [
          { name = "snprintf from BSD"; licenses = [ "BSD-3-Clause" ]; }
          { name = "inet_net_ntop from BIND"; licenses = [ "ISC" ]; }
          { name = "timingsafe_bcmp from OpenBSD"; licenses = [ "ISC" ]; }
          { name = "wcwidth by Markus Kuhn"; licenses = [ "publicDomain" ]; }
        ];
        reason = "Its COPYRIGHT does not carry the notices of these, which it compiles in.";
      };
    };
    libpsl = {
      versions = [ "0.23.3" ];
      vendored = {
        code = [
          { name = "The DAFSA lookup of Chromium"; licenses = [ "BSD-3-Clause" ]; }
          { name = "The Public Suffix List"; licenses = [ "MPL-2.0" ]; }
        ];
        reason = "It compiles in Chromium's lookup, and the Public Suffix List as nixpkgs' publicsuffix-list package holds it.";
      };
    };
    libssh2 = {
      versions = [ "1.11.1" ];
      vendored = {
        code = [
          { name = "bcrypt_pbkdf by Ted Unangst"; licenses = [ "ISC" ]; }
          { name = "Blowfish by Niels Provos"; licenses = [ "BSD-3-Clause" ]; }
          { name = "chacha20-poly1305 by Damien Miller"; licenses = [ "ISC" ]; }
          { name = "ChaCha by D. J. Bernstein"; licenses = [ "publicDomain" ]; }
          { name = "Poly1305 by Andrew Moon"; licenses = [ "publicDomain" ]; }
        ];
        reason = "It compiles in these, and nothing else of other projects.";
      };
    };
    nghttp2 = {
      versions = [ "1.70.0" ];
      vendored = {
        code = [{ name = "sfparse, with the UTF-8 decoder of Björn Höhrmann"; licenses = [ "MIT" ]; }];
        reason = "Its library compiles in sfparse, and nothing else of other projects.";
      };
    };
    nghttp3 = {
      versions = [ "1.19.0" ];
      vendored = {
        code = [{ name = "sfparse, with the UTF-8 decoder of Björn Höhrmann"; licenses = [ "MIT" ]; }];
        reason = "It compiles in sfparse, and nothing else of other projects.";
      };
    };
    ngtcp2 = {
      versions = [ "1.26.0" ];
      vendored = {
        # Apache-2.0 or MIT, at the recipient's choice.
        code = [{ name = "PCG by Melissa O'Neill"; licenses = [ "MIT" ]; }];
        reason = "It compiles in PCG, and nothing else of other projects: its windowed filter is its own.";
      };
    };
    openssl = {
      versions = [ "3.5.9" ];
      vendored = {
        code = [{ name = "SEED of KISA"; licenses = [ "BSD-2-Clause" ]; }];
        reason = "libcrypto compiles in KISA's SEED, whose notice LICENSE.txt does not carry.";
      };
    };
    hello = {
      versions = [ "2.12.3" ];
      vendored = {
        code = [{ name = "gnulib"; licenses = [ "GPL-3.0-or-later" "LGPL-3.0-or-later" "LGPL-2.1-or-later" "LGPL-2.0-or-later" ]; }];
        reason = "It compiles in modules of gnulib, under these licenses by their headers, and nothing else of other projects.";
      };
    };
    jq = {
      versions = [ "1.8.2" ];
      vendored = {
        code = [
          { name = "decNumber of IBM"; licenses = [ "ICU" ]; }
          { name = "dtoa of David M. Gay"; licenses = [ "dtoa" ]; }
          { name = "MurmurHash3 of Austin Appleby"; licenses = [ "publicDomain" ]; }
        ];
        reason = "It compiles in these; what else of others it holds is only compiled for other systems, and nixpkgs links the system's oniguruma rather than the one it vendors.";
      };
    };
    oniguruma = {
      versions = [ "6.9.10" ];
      vendored = {
        code = [{ name = "The hash table of Peter Moore"; licenses = [ "publicDomain" ]; }];
        reason = "It compiles in st.c, which its author put in the public domain, and nothing else of other projects.";
      };
    };
    pcre2 = {
      versions = [ "10.49" ];
      vendored = {
        code = [{ name = "sljit"; licenses = [ "BSD-2-Clause" ]; }];
        reason = "nixpkgs builds it with its JIT, which compiles in sljit, and it holds nothing else of other projects.";
      };
    };
    publicsuffix-list = {
      versions = [ "0-unstable-2026-10-22" ];
      vendored = {
        code = [{ name = "Its test data"; licenses = [ "CC0-1.0" ]; }];
        reason = "It installs its test data, which is CC0-1.0, beside the list.";
      };
    };
    brotli = noneOfOthers [ "1.2.1" ] "Its source holds no code of other projects.";
    bzip2 = noneOfOthers [ "1.0.8" ] "Its source holds no code of other projects.";
    bash = noneOfOthers [ "5.3p20" ] "The code of others it holds is only compiled where glibc lacks a function, or with options nixpkgs does not pass.";
    sqlite = noneOfOthers [ "3.54.0" "3.54.1" ] "All its library and its shell compile is in the public domain, and nixpkgs builds it with neither linenoise nor readline." // {
      licenses = [ "publicDomain" ];
      reason = "Its LICENSE.md says that all of it that is built is in the public domain; nixpkgs calls that blessing, after the blessing its files carry in place of a notice.";
    };
    libunistring = noneOfOthers [ "1.4.2" ] "Its source holds no code of other projects.";
    ncurses = noneOfOthers [ "6.6" ] "It compiles no code of other projects: BSD getcap is only compiled with --enable-getcap, which nixpkgs does not pass.";
    numactl = noneOfOthers [ "2.0.18" ] "Its source holds no code of other projects." // {
      licenses = [ "LGPL-2.1-only" ];
      reason = "Its library, which is what is loaded, is LGPL-2.1; its programs, in the same output and under GPL-2.0-only, are only shipped, and owe their notice and source, which the library's license asks for too.";
    };
    # Both the C library and the Haskell library are named zlib: what is said
    # about each holds for only one of them.
    zlib = noneOfOthers [ "1.4" "0.7.1.1" ] "Its source holds no code of other projects." // {
      cSources.own = [ "cbits-extra/hs-zlib.c" "cbits-extra/hs-zlib.h" ];
    };

    # [tag:RustStd] Its standard library, and the crates std compiles in, are
    # compiled into every program it builds.
    rustc = {
      versions = [ "1.99.1" ];
      use = {
        is = "static";
        reason = "Its standard library is compiled into every program it builds.";
      };
      licenses = [ "MIT" ];
      reason = "Rust is MIT or Apache-2.0, at the recipient's choice, which nixpkgs lists as if both applied.";
      vendored = {
        reason = "cargo metadata over library/ of its source, for x86_64-unknown-linux-gnu with the backtrace feature its bootstrap builds std with, finds that std compiles in these crates beside its own; std also compiles in backtrace-rs, stdarch and portable-simd, and compiler_builtins the math of libm, by path. Of the licenses each leaves a choice of, the one listed is the one that asks least.";
        code = [
          { name = "backtrace-rs"; licenses = [ "MIT" ]; }
          { name = "stdarch"; licenses = [ "MIT" ]; }
          { name = "portable-simd"; licenses = [ "MIT" ]; }
          { name = "compiler-builtins"; licenses = [ "MIT" "Apache-2.0 WITH LLVM-exception" ]; }
          { name = "libm"; licenses = [ "MIT" ]; }
          { name = "addr2line"; licenses = [ "MIT" ]; }
          { name = "adler2"; licenses = [ "0BSD" ]; }
          { name = "cfg-if"; licenses = [ "MIT" ]; }
          { name = "foldhash"; licenses = [ "Zlib" ]; }
          { name = "gimli"; licenses = [ "MIT" ]; }
          { name = "hashbrown"; licenses = [ "MIT" ]; }
          { name = "libc"; licenses = [ "MIT" ]; }
          { name = "memchr"; licenses = [ "Unlicense" ]; }
          { name = "miniz_oxide"; licenses = [ "Zlib" ]; }
          { name = "object"; licenses = [ "MIT" ]; }
          { name = "rustc-demangle"; licenses = [ "MIT" ]; }
        ];
      };
    };

    # nixpkgs builds Python with a shared library, which the dynamic loader
    # finds wherever a program loads Python, so where Python is in the runtime
    # closure without being loaded, it is there as the interpreter that what
    # links against it runs, such as nixos-rebuild-ng, which every NixOS
    # system with Nix holds.
    python3.use = { is = "shipped"; reason = "Where nothing loads its library, it is there as the interpreter of the scripts that link against it, and nothing compiles in its static archive."; };

    # Tools that put nothing of their own into what they build.
    remove-references-to.use = { is = "none"; reason = "It only removes references to store paths from what is built."; };
    pkg-config-wrapper.use = { is = "none"; reason = "It only tells the compiler where libraries are."; };
    hspec-discover.use = { is = "none"; reason = "It only generates the drivers of test suites."; };
    cabal-doctest.use = { is = "none"; reason = "It is only a dependency of Setup.hs, for running doctests."; };
    cmake.use = { is = "none"; reason = "It only generates the build files of what it builds."; };
    cargo.use = { is = "none"; reason = "It only runs rustc over the crates of what it builds."; };
    auditable-cargo.use = { is = "none"; reason = "It only runs cargo, and embeds the names and versions of the crates it builds."; };
    docbook-xml.use = { is = "none"; reason = "It only holds the DTDs that documentation is checked against."; };
    docbook-xsl-nons.use = { is = "none"; reason = "It only turns documentation into other formats."; };
    gtk-doc.use = { is = "none"; reason = "It only generates documentation."; };
    lzip.use = { is = "none"; reason = "It only unpacks the source."; };
    unzip.use = { is = "none"; reason = "It only unpacks the source."; };
    tcl.use = { is = "none"; reason = "It only runs scripts while building."; };
    autoexporter.use = { is = "none"; reason = "It only generates modules that re-export others."; };
    sydtest-discover.use = { is = "none"; reason = "It only generates the drivers of test suites."; };
    hspec-meta.use = { is = "none"; reason = "It only runs the test suites of hspec's own libraries."; };
    markdown-unlit.use = { is = "none"; reason = "It only turns documentation into test suites."; };
    clippy.use = { is = "none"; reason = "It only lints the crates of what it builds."; };

    # Crates that only build scripts depend on, whose sources hold foreign
    # files, of which licensure cannot tell whether a build script compiles
    # them in.
    # What each is for decides that, whatever its version.
    cc.use = { is = "none"; reason = "Build scripts only run the C compiler with it; its one C file only tells it which compiler that is."; };
    ar_archive_writer.use = { is = "none"; reason = "Build scripts only write static archives with it; its one foreign file is a module definition its tests read."; };
    # bindgen, which generates Rust bindings to C headers while compiling,
    # depends on these.
    cexpr.use = { is = "none"; reason = "Build scripts only parse the expressions of C headers with it; its foreign files are headers its tests read."; };
    clang-sys.use = { is = "none"; reason = "Build scripts only load libclang with it to read C headers; its one foreign file is a header its tests read."; };
    lua-src.use = { is = "static"; reason = "It is the Lua that the build script of mlua-sys, with its vendored feature, compiles into a static library linked into what it builds."; };
    luajit-src.use = { is = "static"; reason = "It is the LuaJIT that the build script of mlua-sys, with its vendored feature, compiles into a static library linked into what it builds."; };
    openssl-src.use = { is = "static"; reason = "It is the OpenSSL that the build script of openssl-sys, with its vendored feature, compiles into static libraries linked into what it builds."; };

    # Generators of code, whose output holds code of their own.
    bison = {
      versions = [ "3.8.2" ];
      licenses = [ "GPL-3.0-or-later WITH Bison-exception-2.2" ];
      reason = "What it puts into a program is its skeleton, under the Bison exception, which every parser it generates carries.";
      vendored = { code = [ ]; reason = "What it puts into a program is its skeleton, which is its own."; };
      use = { is = "static"; reason = "The parsers it generates hold its skeleton."; };
    };
    happy = {
      versions = [ "2.1.7" ];
      use = { is = "static"; reason = "The parsers it generates hold its template, which is under its own license."; };
    };
    alex = {
      versions = [ "3.5.4.2" ];
      licenses = [ "publicDomain" ];
      reason = "What it puts into a program is its template, which is in the public domain.";
      use = { is = "static"; reason = "The lexers it generates hold its template."; };
    };

    fail = {
      versions = [ "4.9.0.0" ];
      use = { is = "none"; reason = "It holds no code for the versions of GHC that nixpkgs has."; };
    };
    persistent-template = {
      versions = [ "2.12.0.0" ];
      use = { is = "none"; reason = "It holds no code: its library exposes no modules."; };
    };
    mtl-compat = {
      versions = [ "0.2.2" ];
      use = { is = "none"; reason = "It holds no code for the versions of mtl it is built with."; };
    };
    postgresql-libpq-pkgconfig = {
      versions = [ "0.11" ];
      use = { is = "none"; reason = "It holds no code: it only makes postgresql-libpq find libpq with pkg-config."; };
    };
  }
  // builtins.listToAttrs (map
    (name: {
      inherit name;
      value.use = { is = "none"; reason = "It is a setup hook, which only runs shell functions while building."; };
    }) [
    "autoreconf-hook"
    "update-autotools-gnu-config-scripts-hook"
    "version-check-hook"
    "writable-tmpdir-as-home-hook"
    "install-shell-files"
    "make-shell-wrapper-hook"
    "postgresql-test-hook"
    "cargo-build-hook.sh"
    "cargo-check-hook.sh"
    "cargo-install-hook.sh"
    "cargo-setup-hook.sh"
  ])
  // {
    # The foreign files of Haskell packages, by path, which are their own
    # unless they say otherwise.
    ansi-terminal.cSources = {
      own = [
        "win/c-source/HsWin32.c"
        "win/c-source/errors.c"
        "win/include/HsWin32.h"
        "win/include/errors.h"
        "win/include/winternl_compat.h"
      ];
    };
    atomic-primops.cSources = {
      own = [
        "cbits/RtsDup.c"
        "cbits/atomics.cmm"
      ];
    };
    basement.cSources = {
      own = [
        "cbits/foundation_mem.c"
        "cbits/foundation_prim.h"
        "cbits/foundation_system.h"
      ];
    };
    bcrypt.cSources = {
      vendored = [
        { name = "crypt_blowfish by Solar Designer"; licenses = [ "publicDomain" ]; files = [ "csrc/" ]; }
      ];
    };
    bitvec.cSources = {
      own = [
        "cbits/bitvec_simd.c"
      ];
    };
    bytes.cSources.own = [ "cbits/i2d.c" ];
    # Boot libraries of GHC.
    # Each that takes a whole directory to be its own is about the versions
    # someone looked through, as code of others added to one would otherwise
    # be taken to be its own unseen. [ref:Known]
    bytestring = {
      versions = [ "0.12.2.0" ];
      cSources.own = [ "cbits/" "include/" ];
    };
    containers.cSources.own = [ "include/containers.h" ];
    directory = {
      versions = [ "1.3.10.1" ];
      cSources.own = [ "System/Directory/Internal/" ];
    };
    # The ghc library, which nixpkgs builds as GHC itself.
    ghc = {
      versions = [ "9.10.3" "9.12.4.20261102" ];
      cSources.own = [ "./" ];
    };
    ghc-heap = {
      versions = [ "9.12.4.20261102" ];
      cSources.own = [ "cbits/" ];
    };
    process = {
      versions = [ "1.6.30.0" ];
      cSources.own = [ "cbits/" "include/" ];
    };
    semaphore-compat = {
      versions = [ "2.0.1" ];
      cSources.own = [ "cbits/" ];
    };
    text = {
      versions = [ "2.1.4" ];
      cSources = {
        own = [ "cbits/" ];
        vendored = [
          { name = "simdutf, with code of PyTorch"; licenses = [ "MIT" "BSD-3-Clause" ]; files = [ "simdutf/" ]; }
        ];
      };
    };
    time = {
      versions = [ "1.14" ];
      cSources.own = [ "lib/cbits/" "lib/include/" ];
    };
    unix = {
      versions = [ "2.8.8.0" ];
      cSources.own = [ "cbits/" "include/" ];
      reason = "Its execvpe.c compiles its derivative of BSD's execvp only where the C library has no execvpe, which glibc and musl have.";
    };
    ghc-bignum = {
      versions = [ "1.3" ];
      cSources.own = [ "cbits/" "include/" ];
    };
    ghc-internal = {
      versions = [ "9.1204.0" ];
      cSources = {
        own = [ "cbits/" "include/" ];
        vendored = [
          { name = "MD5 by Colin Plumb"; licenses = [ "publicDomain" ]; files = [ "cbits/md5.c" "include/md5.h" ]; }
        ];
      };
    };
    ghc-prim = {
      versions = [ "0.13.0" ];
      cSources.own = [ "cbits/" ];
    };
    rts.versions = [ "1.0.3" ];
    rts.cSources = {
      own = [ "./" ];
      vendored = [
        { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxhash.h" ]; }
        { name = "Tables of ELF relocations of LLVM"; licenses = [ "NCSA" ]; files = [ "linker/ELFRelocs/" ]; }
      ];
    };
    cborg.cSources.own = [ "src/cbits/cbor.h" ];
    clock.cSources = {
      own = [
        "cbits/hs_clock_win32.c"
      ];
    };
    cmark.cSources = {
      vendored = [
        { name = "libcmark"; licenses = [ "BSD-2-Clause" "MIT" ]; files = [ "cbits/" ]; }
      ];
    };
    cmark-gfm.cSources = {
      vendored = [
        { name = "libcmark-gfm"; licenses = [ "BSD-2-Clause" "MIT" ]; files = [ "cbits/" ]; }
      ];
    };
    code-page.cSources.own = [ "include/windows_cconv.h" ];
    conduit.cSources = {
      own = [
        "fusion-macros.h"
      ];
    };
    criterion-measurement.cSources.own = [
      "cbits/cycles.c"
      "cbits/time-osx.c"
      "cbits/time-posix.c"
      "cbits/time-windows.c"
    ];
    # Their code comes from cryptohash, by the same authors, under their own
    # license.
    cryptohash-md5.cSources.own = [ "cbits/md5.h" ];
    cryptohash-sha1.cSources.own = [ "cbits/sha1.h" ];
    cryptohash-sha256.cSources.own = [ "cbits/hs_sha256.h" ];
    crypto-api.cSources = {
      own = [
        "cbits/misc.c"
        "cbits/misc.h"
      ];
    };
    crypton.cSources = cryptonCSources "crypton";
    cryptonite.cSources = cryptonCSources "cryptonite";
    digest.cSources = {
      vendored = [
        { name = "CRC32C"; licenses = [ "BSD-3-Clause" ]; files = [ "external/crc32c/" "include/crc32c/" ]; }
      ];
    };
    dns.cSources.own = [ "cbits/dns.c" ];
    encoding.cSources = {
      own = [
        "system_encoding.c"
        "system_encoding.h"
      ];
    };
    entropy.cSources = {
      own = [
        "cbits/getrandom.c"
        "cbits/random_initialized.c"
        "cbits/rdrand.c"
        "cbits/rdrand.h"
      ];
    };
    half.cSources = {
      own = [
        "cbits/half.c"
      ];
    };
    # The files of GHC itself, and a header of macros of containers, a library
    # of GHC under the same license and copyright holder.
    ghc-lib-parser.versions = [ "9.12.3.20251228" ];
    ghc-lib-parser.cSources.own = [
      "compiler/Bytecodes.h"
      "compiler/ClosureTypes.h"
      "compiler/CodeGen.Platform.h"
      "compiler/FunTypes.h"
      "compiler/MachRegs.h"
      "compiler/Unique.h"
      "compiler/cbits/"
      "libraries/containers/containers/include/containers.h"
      "libraries/ghc-heap/cbits/HeapPrim.cmm"
      "rts/include/"
    ];
    ghc-lib-parser-ex.cSources.own = [ "cbits/ghclib_api.h" ];
    hashable.cSources = {
      own = [
        "cbits-unix/init.c"
        "cbits-win/init.c"
        "include/HsHashable.h"
        "include/HsXXHash.h"
      ];
      vendored = [
        { name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash-0.8.3/" ]; }
      ];
    };
    hourglass.cSources = {
      own = [
        "cbits/unix.c"
      ];
    };
    libyaml-clib.obligations = {
      notice = false;
      reason = "It is LibYAML packaged for Haskell, and its one license file is LibYAML's, whose notice is shown as that of the code it vendors.";
    };
    libyaml-clib.cSources = {
      vendored = [
        { name = "LibYAML"; licenses = [ "MIT" ]; files = [ "cbits/" ]; }
      ];
    };
    JuicyPixels.cSources.own = [ "src/Codec/Picture/ConvGraph.hs" ];
    lens.cSources.own = [ "include/lens-common.h" ];
    libyaml.cSources = {
      own = [
        "c/helper.c"
        "include/helper.h"
      ];
    };
    lifted-base.cSources.own = [ "include/inlinable.h" ];
    network-info.cSources = {
      own = [
        "cbits/common.h"
        "cbits/common.inc"
        "cbits/network-unix.c"
        "cbits/network-windows.c"
        "cbits/network.h"
      ];
    };
    network.cSources = {
      own = [
        "cbits/HsNet.c"
        "cbits/asyncAccept.c"
        "cbits/cmsg.c"
        "cbits/initWinSock.c"
        "cbits/winSockErr.c"
        "include/HsNet.h"
        "include/HsNetDef.h"
        "include/afunix_compat.h"
        "include/alignment.h"
        "include/win32defs.h"
      ];
    };
    old-time.cSources = {
      own = [
        "cbits/timeUtils.c"
        "include/HsTime.h"
      ];
    };
    posix-pty.cSources = {
      own = [
        "cbits/fork_exec_with_pty.c"
        "cbits/fork_exec_with_pty.h"
        "cbits/pty_size.c"
        "cbits/pty_size.h"
      ];
    };
    postgresql-libpq.cSources = {
      own = [
        "cbits/hs-libpq.h"
        "cbits/noticehandlers.c"
      ];
    };
    prettyprinter-ansi-terminal.cSources = {
      own = [
        "misc/version-compatibility-macros.h"
      ];
    };
    prettyprinter.cSources = {
      own = [
        "misc/version-compatibility-macros.h"
      ];
    };
    primitive.cSources = {
      own = [
        "cbits/primitive-memops.c"
        "cbits/primitive-memops.h"
      ];
    };
    regex-posix.cSources = {
      own = [
        "cbits/myfree.c"
        "cbits/myfree.h"
      ];
    };
    skein.cSources = {
      vendored = [
        { name = "Skein"; licenses = [ "publicDomain" ]; files = [ "c_impl/reference/" "c_impl/optimized/skein.c" "c_impl/optimized/skein.h" "c_impl/optimized/skein_block.c" "c_impl/optimized/skein_debug.c" "c_impl/optimized/skein_debug.h" "c_impl/optimized/skein_iv.h" "c_impl/optimized/skein_port.h" ]; }
        { name = "brg_endian.h"; licenses = [ "Brian-Gladman-3-Clause" ]; files = [ "c_impl/optimized/brg_endian.h" ]; }
      ];
    };
    splitmix.cSources = {
      own = [
        "cbits-apple/init.c"
        "cbits-unix/init.c"
        "cbits-win/init.c"
      ];
    };
    streaming-commons.cSources = {
      own = [
        "cbits/zlib-helper.c"
      ];
      vendored = [
        { name = "The UTF-8 decoder of text"; licenses = [ "BSD-2-Clause" "MIT" ]; files = [ "cbits/text-helper.c" "include/text_cbits.h" ]; }
      ];
    };
    systemd.cSources = {
      own = [
        "System/Systemd/socket_info.c"
      ];
    };
    text-short.cSources = {
      own = [
        "cbits/cbits.c"
      ];
    };
    unix-compat.cSources = {
      own = [
        "cbits/HsUname.c"
        "cbits/HsUnixCompat.c"
        "include/HsUnixCompat.h"
      ];
      vendored = [
        { name = "mktemp from FreeBSD"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/mktemp.c" ]; }
      ];
    };
    unix-time.cSources = {
      own = [
        "cbits/win_patch.c"
        "cbits/win_patch.h"
      ];
      vendored = [
        { name = "strftime from FreeBSD"; licenses = [ "BSD-4-Clause-UC" ]; files = [ "cbits/strftime.c" ]; }
        { name = "strptime from FreeBSD"; licenses = [ "BSD-2-Clause" ]; files = [ "cbits/strptime.c" ]; }
        { name = "timegm from Heimdal"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/conv.c" ]; }
      ];
    };
    persistent-sqlite.cSources = {
      own = [ "cbits/config.c" ];
      vendored = [
        { name = "SQLite"; licenses = [ "publicDomain" ]; files = [ "cbits/sqlite3.c" "cbits/sqlite3.h" ]; }
      ];
    };
    unliftio.cSources = {
      own = [
        "cbits/file-posix.c"
        "cbits/time-osx.c"
        "cbits/time-posix.c"
        "cbits/time-windows.c"
      ];
    };
    vector-algorithms.cSources = {
      own = [
        "include/vector.h"
      ];
    };
    vector.cSources = {
      own = [
        "include/vector.h"
      ];
    };
    vty.cSources = {
      vendored = [
        { name = "wcwidth by Markus Kuhn"; licenses = [ "HPND-Markus-Kuhn" ]; files = [ "cbits/mk_wcwidth.c" ]; }
      ];
    };
    vty-unix.cSources.own = [
      "cbits/gwinsz.c"
      "cbits/gwinsz.h"
      "cbits/set_term_timing.c"
    ];
    websockets.cSources = {
      own = [
        "cbits/cbits.c"
      ];
    };
  });

  licenseTerms = import ./known/license-terms.nix;
  # What packages splice into themselves by store path, which no input of
  # theirs leads to, by part name, each as a function from such a package to
  # the packages it splices, so that the walk finds those as what it holds
  # wherever it reaches it, rather than only as tools or not at all.
  # A function is given every package of that name, so it returns none for
  # one it does not know.
  # Some keep no attribute of what they splice, so all of them are given
  # every nixpkgs in play first, that licensure is built with and those the
  # NixOS systems an act runs are evaluated with, to find it in one of them.
  splices = nixpkgses:
    let
      byNames = map (import ./by-name.nix) nixpkgses;
      # The packages a package names by store path in its attributes, as
      # found by name in every nixpkgs in play, among which are those it
      # splices into itself as well as its inputs, which the walk finds
      # anyway.
      namedBy = pkg:
        let
          named = builtins.filter (path: builtins.match ".*\\.drv" path != null) (builtins.attrNames (builtins.getContext (builtins.toJSON pkg.drvAttrs)));
        in
        builtins.concatMap (byName: builtins.concatMap byName named) byNames;
    in
    {
      nix = nixSplices;
      # git splices into the wrappers of git-send-email and gitweb the Perl
      # modules each loads, by store path.
      git = namedBy;
      # mdadm splices into itself the sendmail it mails its alerts with.
      mdadm = namedBy;
      # libwww-perl puts the Perl modules its tests need on the path its
      # scripts load modules from, as nixpkgs' builder of Perl modules puts
      # every one it is built with there.
      libwww-perl = pkg: builtins.filter (input: builtins.match "perl[0-9.]+-.*" (input.name or "") != null) (pkg.nativeBuildInputs or [ ]);
      # nixpkgs' nix-store, the store library of every version of Nix, splices
      # its busybox-sandbox-shell into itself as the shell of its build
      # sandbox, through its build flags.
      # It keeps no attribute of that busybox, and what links against it holds
      # its dev output, which keeps no override either, so the busybox is that
      # of whichever nixpkgs its build flags name the very one of.
      nix-store = store:
        let
          shells = builtins.filter (shell: shell != null) (map (nixpkgs: nixpkgs.busybox-sandbox-shell or null) nixpkgses);
          spliced = builtins.getContext (builtins.concatStringsSep " " (store.mesonFlags or [ ]));
          named = builtins.filter (shell: spliced ? ${builtins.unsafeDiscardStringContext shell.drvPath}) shells;
        in
        named;
    };
  # Packages that a NixOS system can hold but that no package walked takes as
  # an input, by the path of the attribute of nixpkgs that builds each, or as
  # a function from the system, as nixpkgs.lib.nixosSystem returns it, to a
  # list of them.
  # Most are what NixOS makes of its modules runs, which nothing outside the
  # .drv files of what it makes leads to, such as those nixos-generate-config
  # runs.
  nixos = [
    # GNU patch, one of NixOS's core packages, is built with an ed of stdenv's
    # bootstrap and splices its store path into itself, so a system holds
    # that ed, though the walk finds it only as a tool.
    (system: builtins.filter (input: (input.pname or null) == "ed") system.pkgs.gnupatch.nativeBuildInputs)
    # NixOS runs the out output of the Nix it is configured with, which keeps
    # nothing that tells what that Nix splices into itself, so that is read
    # from the Nix of its configuration.
    (system: if system.config.nix.enable then nixSplices system.config.nix.package else [ ])
    # NixOS builds the CA bundle of a system of nixpkgs' cacert, overridden
    # with the settings of its security.pki, so no package of nixpkgs is that
    # bundle.
    # It is that override, found by the derivation the bundle the system names
    # is of, as NixOS adds certificates to distrust of its own in some
    # versions and not in others, and a NixOS older than its caBundle option
    # names none.
    # A NixOS that builds it otherwise than any of these fails, as its bundle
    # would be a store path no part accounts for.
    (system:
      let
        pki = system.config.security.pki or { };
        named = builtins.attrNames (builtins.getContext (pki.caBundle or ""));
        overrides = map
          (distrusted: system.pkgs.cacert.override {
            blacklist = pki.caCertificateBlacklist ++ distrusted;
            extraCertificateFiles = pki.certificateFiles;
            extraCertificateStrings = pki.certificates;
          })
          [ [ ] [ "Comodo AAA Services root" ] ];
        matching = builtins.filter (cacert: builtins.elem (builtins.unsafeDiscardStringContext cacert.drvPath) named) overrides;
      in
      if named == [ ] then [ ]
      else if matching == [ ]
      then throw "licensure: NixOS builds the CA bundle of this system of ${builtins.concatStringsSep ", " named}, but licensure takes it to be built of one of ${builtins.concatStringsSep ", " (map (cacert: builtins.unsafeDiscardStringContext cacert.drvPath) overrides)}, overrides of nixpkgs' cacert with the settings of security.pki, so what licensure knows of how NixOS builds it needs updating for this NixOS."
      else matching)
    # NixOS runs the emulator of each system it is told to emulate, as
    # lib.systems says it, through a wrapper it makes, which names it only in
    # its .drv file, so it is found by the store path that names it.
    (system:
      let
        inherit (system.pkgs) lib;
        byName = import ./by-name.nix system.pkgs;
        emulators = map (emulated: (lib.systems.elaborate { system = emulated; }).emulator system.pkgs) (system.config.boot.binfmt.emulatedSystems or [ ]);
      in
      builtins.concatMap byName (builtins.filter (lib.hasSuffix ".drv") (builtins.attrNames (builtins.getContext (builtins.concatStringsSep " " emulators)))))
    "bcachefs-tools"
    "btrfs-progs"
    "dejavu_fonts.minimal"
    "dns-root-data"
    "hostname-debian"
    "e2fsprogs"
    "kbd"
    "mailcap"
    "makeInitrdNGTool"
    "perlPackages.ConfigIniFiles"
    "perlPackages.FileSlurp"
    "perlPackages.IOStringy"
    "perlPackages.JSON"
    # What GRUB's installer loads besides, which only the .drv file of the
    # Perl that NixOS makes for it names.
    "perlPackages.FileCopyRecursive"
    "perlPackages.ListCompare"
    "perlPackages.XMLLibXML"
    "perlPackages.XMLSAX"
    "perlPackages.XMLSAXBase"
    "pkgsStatic.linuxHeaders"
    "switch-to-configuration-ng"
    "xauth"
    # The splash image of GRUB, which NixOS shows unless told otherwise.
    "nixos-artwork.wallpapers.simple-dark-gray-bootloader"
  ];

  fulfilments = beside "fulfilments" {
    gcc = gccFulfilments;
    xgcc = gccFulfilments;
    glibc = {
      licenseFiles = [ "COPYING.LIB" "LICENSES" ];
      excludedLicenseFiles = [ "COPYINGv2" "COPYINGv3" "COPYING.LESSERv2" ];
      reason = "COPYINGv2 is the license of its programs, in its bin output, COPYINGv3 that of scripts of its build, and COPYING.LESSERv2 a copy of COPYING.LIB.";
      vendored."The resolver of BIND".noticeFiles = [ "resolv/ns_name_skip.c" ];
      vendored."The binary64 math of CORE-MATH".noticeFiles = [ "sysdeps/ieee754/dbl-64/s_erfc.c" "sysdeps/ieee754/dbl-64/s_tanh.c" ];
    };
    libidn2 = {
      licenseFiles = [ "COPYING.LESSERv3" "COPYING" "COPYING.unicode" ];
      excludedLicenseFiles = [ "COPYINGv2" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both, with the terms of the Unicode data it holds; the GPL 2 is the other choice.";
      vendored."Punycode by Adam M. Costello".noticeFiles = [ "lib/punycode.c" ];
      vendored.Gnulib.noticeFiles = [ "unistring/unictype/categ_none.c" ];
    };
    libunistring = {
      licenseFiles = [ "COPYING.LIB" "COPYING" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both.";
    };
    elfutils = {
      licenseFiles = [ "COPYING-LGPLV3" "COPYING" ];
      excludedLicenseFiles = [ "COPYING-GPLV2" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both; the GPL 2 is the other choice.";
      vendored."elf.h and dl-hash.h from the GNU C Library" = {
        noticeFiles = [ "libelf/elf.h" "libelf/dl-hash.h" ];
        spdxTexts = [ "LGPL-2.1-or-later" ];
      };
    };
    gmp-with-cxx = {
      licenseFiles = [ "COPYING.LESSERv3" "COPYINGv3" ];
      excludedLicenseFiles = [ "COPYINGv2" "COPYING" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both; the GPL 2 is the other choice, and COPYING is the GPL 3 again.";
    };
    numactl = {
      licenseFiles = [ "LICENSE.LGPL2.1" "LICENSE.GPL2" ];
      reason = "Its library is LGPL-2.1, and its programs, in the same output, GPL-2.0.";
    };
    keyutils = {
      licenseFiles = [ "LICENCE.LGPL" ];
      excludedLicenseFiles = [ "LICENCE.GPL" ];
      reason = "LICENCE.GPL is the license of its programs, in its out output.";
    };
    zstd = {
      licenseFiles = [ "LICENSE" ];
      excludedLicenseFiles = [ "COPYING" ];
      reason = "COPYING is the GPL 2, the other choice.";
      vendored.libdivsufsort.noticeFiles = [ "lib/dictBuilder/divsufsort.c" ];
    };
    libffi = {
      excludedLicenseFiles = [ "LICENSE-BUILDTOOLS" ];
      reason = "LICENSE-BUILDTOOLS is the license of tools of its build and tests.";
    };
    curl.vendored = {
      "inet_ntop and inet_pton from BIND".noticeFiles = [ "lib/curlx/inet_ntop.c" "lib/curlx/inet_pton.c" ];
      "The SSH path parsing of curl" = {
        noticeFiles = [ "lib/vssh/vssh.c" ];
        spdxTexts = [ "ISC" ];
      };
    };
    hello = {
      vendored.gnulib = {
        licenseFiles = [ "COPYING" ];
        noticeFiles = [ "lib/getopt.c" "lib/xmalloc.c" "lib/version-etc.c" "lib/_Noreturn.h" ];
        # Their headers name these, which its source does not hold.
        spdxTexts = [ "LGPL-3.0-or-later" "LGPL-2.1-or-later" "LGPL-2.0-or-later" ];
      };
    };
    jq.vendored = {
      "decNumber of IBM".inPartLicenseFiles = true;
      "dtoa of David M. Gay".inPartLicenseFiles = true;
    };
    krb5.vendored = {
      "com_err of MIT's SIPB".noticeFiles = [ "src/util/et/mit-sipb-copyright.h" ];
      "Code of Cloudera".noticeFiles = [ "src/lib/krb5/krb/get_etype_info.c" ];
      "One-time passwords of NORDUnet and Red Hat".noticeFiles = [ "src/lib/krb5/krb/preauth_otp.c" ];
      "RC4 of Rensselaer Polytechnic Institute".noticeFiles = [ "src/lib/crypto/builtin/enc_provider/rc4.c" ];
    };
    libpq.vendored = {
      "snprintf from BSD".noticeFiles = [ "src/port/snprintf.c" ];
      "inet_net_ntop from BIND".noticeFiles = [ "src/port/inet_net_ntop.c" ];
      "timingsafe_bcmp from OpenBSD".noticeFiles = [ "src/port/timingsafe_bcmp.c" ];
    };
    libpsl.vendored = {
      "The DAFSA lookup of Chromium".licenseFiles = [ "src/LICENSE.chromium" ];
      # Its header names its license, and no holder of its copyright.
      "The Public Suffix List".spdxTexts = [ "MPL-2.0" ];
    };
    libssh2.vendored = {
      "bcrypt_pbkdf by Ted Unangst".noticeFiles = [ "src/bcrypt_pbkdf.c" ];
      "Blowfish by Niels Provos".noticeFiles = [ "src/blowfish.c" ];
      "chacha20-poly1305 by Damien Miller".noticeFiles = [ "src/cipher-chachapoly.c" ];
    };
    nghttp2.vendored."sfparse, with the UTF-8 decoder of Björn Höhrmann".noticeFiles = [ "lib/sfparse.c" ];
    nghttp3.vendored."sfparse, with the UTF-8 decoder of Björn Höhrmann" = {
      licenseFiles = [ "lib/sfparse/COPYING" ];
      noticeFiles = [ "lib/sfparse/sfparse.c" ];
    };
    ngtcp2.vendored."PCG by Melissa O'Neill" = {
      noticeFiles = [ "lib/ngtcp2_pcg.c" ];
      spdxTexts = [ "MIT" ];
    };
    pcre2 = {
      licenseFiles = [ "LICENCE.md" ];
      excludedLicenseFiles = [ "COPYING" ];
      reason = "COPYING only points to its licence.";
      vendored.sljit.licenseFiles = [ "deps/sljit/LICENSE" ];
    };
    openssl.vendored."SEED of KISA".noticeFiles = [ "crypto/seed/seed.c" ];

    # [ref:RustStd]
    rustc = {
      licenseFiles = [ "COPYRIGHT" "LICENSE-MIT" ];
      excludedLicenseFiles = [ "LICENSE-APACHE" "license-metadata.json" ];
      reason = "Rust is used under the MIT license; license-metadata.json only says which licenses its files are under.";
      vendored = {
        backtrace-rs.licenseFiles = [ "library/backtrace/LICENSE-MIT" ];
        stdarch.licenseFiles = [ "library/stdarch/LICENSE-MIT" ];
        portable-simd.licenseFiles = [ "library/portable-simd/LICENSE-MIT" ];
        compiler-builtins.licenseFiles = [ "library/compiler-builtins/LICENSE.txt" ];
        libm.licenseFiles = [ "library/compiler-builtins/libm/LICENSE.txt" ];
        # The crates std compiles in are vendored apart from those of the
        # compiler.
        addr2line.licenseFiles = [ "library/vendor/addr2line-0.27.1/LICENSE-MIT" ];
        cfg-if.licenseFiles = [ "library/vendor/cfg-if-1.0.4/LICENSE-MIT" ];
        gimli.licenseFiles = [ "library/vendor/gimli-0.34.0/LICENSE-MIT" ];
        hashbrown.licenseFiles = [ "library/vendor/hashbrown-0.17.1/LICENSE-MIT" ];
        libc.licenseFiles = [ "library/vendor/libc-0.2.189/LICENSE-MIT" ];
        object.licenseFiles = [ "library/vendor/object-0.39.1/LICENSE-MIT" ];
        rustc-demangle.licenseFiles = [ "library/vendor/rustc-demangle-0.1.28/LICENSE-MIT" ];
      };
    };

    # It vendors tagstream-conduit, whose license comes along with it.
    html-conduit.licenseFiles = [ "LICENSE" "LICENSE-tagstream-conduit" ];

    # Where the notices of the code that Haskell libraries vendor are.
    cmark.vendored.libcmark.inPartLicenseFiles = true;
    rts.vendored = {
      xxHash.noticeFiles = [ "xxhash.h" ];
      "Tables of ELF relocations of LLVM".licenseFiles = [ "linker/ELFRelocs/LICENSE-LLVM.TXT" ];
    };
    text.vendored."simdutf, with code of PyTorch" = {
      licenseFiles = [ "simdutf/LICENSE-MIT" ];
      noticeFiles = [ "simdutf/simdutf.h" ];
    };
    cmark-gfm.vendored.libcmark-gfm.inPartLicenseFiles = true;
    crypton.vendored = cryptonNotices "crypton";
    cryptonite.vendored = cryptonNotices "cryptonite";
    digest.vendored.CRC32C.licenseFiles = [ "external/crc32c/LICENSE" ];
    hashable.vendored.xxHash.noticeFiles = [ "xxHash-0.8.3/xxhash.h" ];
    libyaml-clib.vendored.LibYAML.licenseFiles = [ "cbits/License" ];
    skein.vendored = {
      Skein.noticeFiles = [ "c_impl/optimized/skein.c" ];
      "brg_endian.h".noticeFiles = [ "c_impl/optimized/brg_endian.h" ];
    };
    streaming-commons.vendored."The UTF-8 decoder of text" = {
      noticeFiles = [ "cbits/text-helper.c" ];
      spdxTexts = [ "BSD-2-Clause" "MIT" ];
    };
    unix-compat.vendored."mktemp from FreeBSD".noticeFiles = [ "cbits/mktemp.c" ];
    unix-time.vendored = {
      "strftime from FreeBSD".noticeFiles = [ "cbits/strftime.c" ];
      "strptime from FreeBSD".noticeFiles = [ "cbits/strptime.c" ];
      # Its notice names only the copyright holder.
      "timegm from Heimdal" = {
        noticeFiles = [ "cbits/conv.c" ];
        spdxTexts = [ "BSD-3-Clause" ];
      };
    };
  };
}
