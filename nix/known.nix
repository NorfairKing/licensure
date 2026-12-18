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
# What it says about how a part is used only applies where licensure cannot
# tell otherwise.
#
# Nothing here is about any one user, so no entry of it is ever stale for
# them, which leaves keeping it in step with nixpkgs to checks.known: it runs
# both stages over a program that depends on every part named here, with all
# of it as overrides of its own, which may go stale.
#
# What the code of other projects in the C libraries is, and what their
# sources are built from, someone found reading their sources and their
# nixpkgs expressions, for the versions named.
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
    # [check:tag GccSources] The known check leaves these sources out by the
    # names gcc and xgcc, because licensure loads gcc there, so keep those
    # names in step.
    sources.reason = "nixpkgs fetches nothing to build it but its src and patches; it unpacks newlibSrc beside it only for targets whose libc is newlib.";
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
  srcAlone.reason = "nixpkgs fetches nothing to build it but its src and patches.";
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
  noneOfOthers = version: reason: {
    versions = [ version ];
    vendored = { code = [ ]; inherit reason; };
  };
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
    linux-config = {
      versions = [ "6.18.67" ];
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
    brotli = noneOfOthers "1.2.1" "Its source holds no code of other projects.";
    bzip2 = noneOfOthers "1.0.8" "Its source holds no code of other projects.";
    bash = noneOfOthers "5.3p20" "The code of others it holds is only compiled where glibc lacks a function, or with options nixpkgs does not pass.";
    sqlite = noneOfOthers "3.54.1" "All its library and its shell compile is in the public domain, and nixpkgs builds it with neither linenoise nor readline." // {
      versions = [ "3.54.0" "3.54.1" ];
      licenses = [ "publicDomain" ];
      reason = "Its LICENSE.md says that all of it that is built is in the public domain; nixpkgs calls that blessing, after the blessing its files carry in place of a notice.";
    };
    libunistring = noneOfOthers "1.4.2" "Its source holds no code of other projects.";
    ncurses = noneOfOthers "6.6" "It compiles no code of other projects: BSD getcap is only compiled with --enable-getcap, which nixpkgs does not pass.";
    numactl = noneOfOthers "2.0.18" "Its source holds no code of other projects." // {
      licenses = [ "LGPL-2.1-only" ];
      reason = "Its library, which is what is loaded, is LGPL-2.1; its programs, in the same output and under GPL-2.0-only, are only shipped, and owe their notice and source, which the library's license asks for too.";
    };
    # Both the C library and the Haskell library are named zlib: what is said
    # about each holds for only one of them.
    zlib = noneOfOthers "1.4" "Its source holds no code of other projects." // {
      versions = [ "1.4" "0.7.1.1" ];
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
    crypton.cSources = {
      own = [
        "cbits/aes/block128.h"
        "cbits/aes/generic.c"
        "cbits/aes/generic.h"
        "cbits/aes/gf.c"
        "cbits/aes/gf.h"
        "cbits/aes/x86ni.c"
        "cbits/aes/x86ni.h"
        "cbits/aes/x86ni_impl.c"
        "cbits/crypton_aes.c"
        "cbits/crypton_aes.h"
        "cbits/crypton_align.h"
        "cbits/crypton_bitfn.h"
        "cbits/crypton_blake2b.c"
        "cbits/crypton_blake2b.h"
        "cbits/crypton_blake2bp.c"
        "cbits/crypton_blake2bp.h"
        "cbits/crypton_blake2s.c"
        "cbits/crypton_blake2s.h"
        "cbits/crypton_blake2sp.c"
        "cbits/crypton_blake2sp.h"
        "cbits/crypton_chacha.c"
        "cbits/crypton_chacha.h"
        "cbits/crypton_cpu.c"
        "cbits/crypton_cpu.h"
        "cbits/crypton_curve25519.h"
        "cbits/crypton_md2.c"
        "cbits/crypton_md2.h"
        "cbits/crypton_md4.c"
        "cbits/crypton_md4.h"
        "cbits/crypton_md5.c"
        "cbits/crypton_md5.h"
        "cbits/crypton_poly1305.c"
        "cbits/crypton_poly1305.h"
        "cbits/crypton_rc4.c"
        "cbits/crypton_rc4.h"
        "cbits/crypton_ripemd.c"
        "cbits/crypton_ripemd.h"
        "cbits/crypton_salsa.c"
        "cbits/crypton_salsa.h"
        "cbits/crypton_scrypt.c"
        "cbits/crypton_sha1.c"
        "cbits/crypton_sha1.h"
        "cbits/crypton_sha256.c"
        "cbits/crypton_sha256.h"
        "cbits/crypton_sha3.c"
        "cbits/crypton_sha3.h"
        "cbits/crypton_sha512.c"
        "cbits/crypton_sha512.h"
        "cbits/crypton_skein.h"
        "cbits/crypton_skein256.c"
        "cbits/crypton_skein256.h"
        "cbits/crypton_skein512.c"
        "cbits/crypton_skein512.h"
        "cbits/crypton_tiger.c"
        "cbits/crypton_tiger.h"
      ];
      vendored = [
        { name = "Argon2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/argon2/" ]; }
        { name = "BLAKE2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/blake2/" ]; }
        { name = "curve25519-donna"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/curve25519/" ]; }
        { name = "ed25519-donna"; licenses = [ "publicDomain" ]; files = [ "cbits/ed25519/" ]; }
        { name = "Ed448-Goldilocks"; licenses = [ "MIT" ]; files = [ "cbits/decaf/" ]; }
        { name = "fast-pbkdf2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/crypton_pbkdf2.c" "cbits/crypton_pbkdf2.h" ]; }
        { name = "P-256 from the Android Open Source Project"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/p256/" "cbits/include32/p256/" "cbits/include64/p256/" ]; }
        { name = "Whirlpool"; licenses = [ "publicDomain" ]; files = [ "cbits/crypton_whirlpool.c" "cbits/crypton_whirlpool.h" ]; }
        { name = "XSalsa by Brandon Hamilton"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/crypton_xsalsa.c" "cbits/crypton_xsalsa.h" ]; }
        { name = "Hash prefixes by Olivier Chéron"; licenses = [ "BSD-2-Clause" ]; files = [ "cbits/crypton_hash_prefix.c" "cbits/crypton_hash_prefix.h" ]; }
        { name = "RDRAND by Thomas DuBuisson"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/crypton_rdrand.c" ]; }
      ];
    };
    cryptonite.cSources = {
      own = [
        "cbits/aes/block128.h"
        "cbits/aes/generic.c"
        "cbits/aes/generic.h"
        "cbits/aes/gf.c"
        "cbits/aes/gf.h"
        "cbits/aes/x86ni.c"
        "cbits/aes/x86ni.h"
        "cbits/aes/x86ni_impl.c"
        "cbits/cryptonite_aes.c"
        "cbits/cryptonite_aes.h"
        "cbits/cryptonite_align.h"
        "cbits/cryptonite_bitfn.h"
        "cbits/cryptonite_blake2b.c"
        "cbits/cryptonite_blake2b.h"
        "cbits/cryptonite_blake2bp.c"
        "cbits/cryptonite_blake2bp.h"
        "cbits/cryptonite_blake2s.c"
        "cbits/cryptonite_blake2s.h"
        "cbits/cryptonite_blake2sp.c"
        "cbits/cryptonite_blake2sp.h"
        "cbits/cryptonite_chacha.c"
        "cbits/cryptonite_chacha.h"
        "cbits/cryptonite_cpu.c"
        "cbits/cryptonite_cpu.h"
        "cbits/cryptonite_curve25519.h"
        "cbits/cryptonite_md2.c"
        "cbits/cryptonite_md2.h"
        "cbits/cryptonite_md4.c"
        "cbits/cryptonite_md4.h"
        "cbits/cryptonite_md5.c"
        "cbits/cryptonite_md5.h"
        "cbits/cryptonite_poly1305.c"
        "cbits/cryptonite_poly1305.h"
        "cbits/cryptonite_rc4.c"
        "cbits/cryptonite_rc4.h"
        "cbits/cryptonite_ripemd.c"
        "cbits/cryptonite_ripemd.h"
        "cbits/cryptonite_salsa.c"
        "cbits/cryptonite_salsa.h"
        "cbits/cryptonite_scrypt.c"
        "cbits/cryptonite_sha1.c"
        "cbits/cryptonite_sha1.h"
        "cbits/cryptonite_sha256.c"
        "cbits/cryptonite_sha256.h"
        "cbits/cryptonite_sha3.c"
        "cbits/cryptonite_sha3.h"
        "cbits/cryptonite_sha512.c"
        "cbits/cryptonite_sha512.h"
        "cbits/cryptonite_skein.h"
        "cbits/cryptonite_skein256.c"
        "cbits/cryptonite_skein256.h"
        "cbits/cryptonite_skein512.c"
        "cbits/cryptonite_skein512.h"
        "cbits/cryptonite_tiger.c"
        "cbits/cryptonite_tiger.h"
      ];
      vendored = [
        { name = "Argon2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/argon2/" ]; }
        { name = "BLAKE2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/blake2/" ]; }
        { name = "curve25519-donna"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/curve25519/" ]; }
        { name = "ed25519-donna"; licenses = [ "publicDomain" ]; files = [ "cbits/ed25519/" ]; }
        { name = "Ed448-Goldilocks"; licenses = [ "MIT" ]; files = [ "cbits/decaf/" ]; }
        { name = "fast-pbkdf2"; licenses = [ "CC0-1.0" ]; files = [ "cbits/cryptonite_pbkdf2.c" "cbits/cryptonite_pbkdf2.h" ]; }
        { name = "P-256 from the Android Open Source Project"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/p256/" "cbits/include32/p256/" "cbits/include64/p256/" ]; }
        { name = "Whirlpool"; licenses = [ "publicDomain" ]; files = [ "cbits/cryptonite_whirlpool.c" "cbits/cryptonite_whirlpool.h" ]; }
        { name = "XSalsa by Brandon Hamilton"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/cryptonite_xsalsa.c" "cbits/cryptonite_xsalsa.h" ]; }
        { name = "Hash prefixes by Olivier Chéron"; licenses = [ "BSD-2-Clause" ]; files = [ "cbits/cryptonite_hash_prefix.c" "cbits/cryptonite_hash_prefix.h" ]; }
        { name = "RDRAND by Thomas DuBuisson"; licenses = [ "BSD-3-Clause" ]; files = [ "cbits/cryptonite_rdrand.c" ]; }
      ];
    };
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
  # Packages that what NixOS makes of its modules runs, by the path of the
  # attribute of nixpkgs that builds each, which nothing outside the .drv files
  # of what it makes leads to, such as those nixos-generate-config runs.
  nixos = [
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
    "pkgsStatic.linuxHeaders"
    "switch-to-configuration-ng"
    "xauth"
  ];

  fulfilments = beside "fulfilments" {
    # Its library, its documentation and the code of others it holds each have
    # a license file of their own, which together are its notice.
    libuv = {
      versions = [ "1.53.0" ];
      licenseFiles = [ "LICENSE" "LICENSE-docs" "LICENSE-extra" ];
      reason = "LICENSE is that of its library, LICENSE-docs that of its documentation, and LICENSE-extra that of the code of others it holds.";
    };
    gcc = gccFulfilments;
    xgcc = gccFulfilments;
    glibc = {
      licenseFiles = [ "COPYING.LIB" "LICENSES" ];
      excludedLicenseFiles = [ "COPYINGv2" "COPYINGv3" "COPYING.LESSERv2" ];
      reason = "COPYINGv2 is the license of its programs, in its bin output, COPYINGv3 that of scripts of its build, and COPYING.LESSERv2 a copy of COPYING.LIB.";
      sources.reason = "nixpkgs fetches nothing to build it but its src and patches, and builds it against the headers of the Linux kernel.";
      vendored."The resolver of BIND".noticeFiles = [ "resolv/ns_name_skip.c" ];
      vendored."The binary64 math of CORE-MATH".noticeFiles = [ "sysdeps/ieee754/dbl-64/s_erfc.c" "sysdeps/ieee754/dbl-64/s_tanh.c" ];
    };
    libidn2 = {
      licenseFiles = [ "COPYING.LESSERv3" "COPYING" "COPYING.unicode" ];
      excludedLicenseFiles = [ "COPYINGv2" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both, with the terms of the Unicode data it holds; the GPL 2 is the other choice.";
      sources = srcAlone;
      vendored."Punycode by Adam M. Costello".noticeFiles = [ "lib/punycode.c" ];
      vendored.Gnulib.noticeFiles = [ "unistring/unictype/categ_none.c" ];
    };
    libunistring = {
      licenseFiles = [ "COPYING.LIB" "COPYING" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both.";
      sources = srcAlone;
    };
    elfutils = {
      licenseFiles = [ "COPYING-LGPLV3" "COPYING" ];
      excludedLicenseFiles = [ "COPYING-GPLV2" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both; the GPL 2 is the other choice.";
      sources = srcAlone;
      vendored."elf.h and dl-hash.h from the GNU C Library" = {
        noticeFiles = [ "libelf/elf.h" "libelf/dl-hash.h" ];
        spdxTexts = [ "LGPL-2.1-or-later" ];
      };
    };
    gmp-with-cxx = {
      licenseFiles = [ "COPYING.LESSERv3" "COPYINGv3" ];
      excludedLicenseFiles = [ "COPYINGv2" "COPYING" ];
      reason = "The LGPL 3 is a set of permissions on top of the GPL 3, so both; the GPL 2 is the other choice, and COPYING is the GPL 3 again.";
      sources = srcAlone;
    };
    numactl = {
      licenseFiles = [ "LICENSE.LGPL2.1" "LICENSE.GPL2" ];
      reason = "Its library is LGPL-2.1, and its programs, in the same output, GPL-2.0.";
      sources = srcAlone;
    };
    keyutils = {
      licenseFiles = [ "LICENCE.LGPL" ];
      excludedLicenseFiles = [ "LICENCE.GPL" ];
      reason = "LICENCE.GPL is the license of its programs, in its out output.";
      sources = srcAlone;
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
    bash.sources = srcAlone;
    hello = {
      sources = srcAlone;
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
    libpsl.sources.reason = "nixpkgs builds it from its src and patches, and the Public Suffix List of publicsuffix-list, a part of its own that is shipped beside it as the list itself, which is its own source.";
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
    crypton.vendored = {
      Argon2.noticeFiles = [ "cbits/argon2/argon2.c" ];
      BLAKE2.noticeFiles = [ "cbits/blake2/ref/blake2b-ref.c" ];
      curve25519-donna.noticeFiles = [ "cbits/curve25519/curve25519-donna.c" ];
      # Its notice refers to a license file that crypton leaves out.
      Ed448-Goldilocks = {
        noticeFiles = [ "cbits/decaf/ed448goldilocks/decaf.c" ];
        spdxTexts = [ "MIT" ];
      };
      fast-pbkdf2.noticeFiles = [ "cbits/crypton_pbkdf2.c" ];
      "P-256 from the Android Open Source Project".noticeFiles = [ "cbits/p256/p256.c" ];
      "XSalsa by Brandon Hamilton".noticeFiles = [ "cbits/crypton_xsalsa.c" ];
      "Hash prefixes by Olivier Chéron".noticeFiles = [ "cbits/crypton_hash_prefix.c" ];
      "RDRAND by Thomas DuBuisson".noticeFiles = [ "cbits/crypton_rdrand.c" ];
    };
    cryptonite.vendored = {
      Argon2.noticeFiles = [ "cbits/argon2/argon2.c" ];
      BLAKE2.noticeFiles = [ "cbits/blake2/ref/blake2b-ref.c" ];
      curve25519-donna.noticeFiles = [ "cbits/curve25519/curve25519-donna.c" ];
      # Its notice refers to a license file that cryptonite leaves out.
      Ed448-Goldilocks = {
        noticeFiles = [ "cbits/decaf/ed448goldilocks/decaf.c" ];
        spdxTexts = [ "MIT" ];
      };
      fast-pbkdf2.noticeFiles = [ "cbits/cryptonite_pbkdf2.c" ];
      "P-256 from the Android Open Source Project".noticeFiles = [ "cbits/p256/p256.c" ];
      "XSalsa by Brandon Hamilton".noticeFiles = [ "cbits/cryptonite_xsalsa.c" ];
      "Hash prefixes by Olivier Chéron".noticeFiles = [ "cbits/cryptonite_hash_prefix.c" ];
      "RDRAND by Thomas DuBuisson".noticeFiles = [ "cbits/cryptonite_rdrand.c" ];
    };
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
