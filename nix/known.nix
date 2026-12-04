# [tag:Known] What licensure knows about parts that many users distribute,
# where nixpkgs gets them wrong or leaves something out, by part name.
# A user's own entry for a part replaces the one here.
#
# Nothing here is about any one user, so no entry of it is ever stale for
# them, which leaves keeping it in step with nixpkgs to checks.known: it runs
# both stages over a program that depends on every part named here, with all
# of it as overrides of its own, which may go stale.
{
  parts = {
    # The runtime library is covered by the GCC Runtime Library Exception.
    gcc = {
      licenses = [ "GPL-3.0-or-later WITH GCC-exception-3.1" ];
      reason = "Its runtime library is covered by the GCC Runtime Library Exception.";
    };
    xgcc = {
      licenses = [ "GPL-3.0-or-later WITH GCC-exception-3.1" ];
      reason = "Its runtime library is covered by the GCC Runtime Library Exception.";
    };
    gmp-with-cxx = {
      licenses = [ "LGPL-3.0-or-later" ];
      reason = "GMP is LGPL-3.0-or-later or GPL-2.0-or-later, at the recipient's choice.";
    };
    elfutils = {
      licenses = [ "LGPL-3.0-or-later" ];
      reason = "Its libraries are GPL-2.0-or-later or LGPL-3.0-or-later, at the recipient's choice, and its programs, which a program that links its libraries does not run, are GPL.";
    };
    numactl = {
      licenses = [ "LGPL-2.1-only" ];
      reason = "Its library is LGPL, and its programs, which a program that links its library does not run, are GPL.";
    };
    keyutils = {
      licenses = [ "LGPL-2.1-or-later" ];
      reason = "Its library is LGPL, and its programs, which a program that links its library does not run, are GPL.";
    };
    xz = {
      licenses = [ "0BSD" ];
      reason = "liblzma is 0BSD, and so are its programs, but for scripts that a program that links liblzma does not run.";
    };

  };

  fulfilments = {
    # Which of the license files at the root of its source make its notice.
    # With the notices of the parts of it under other licenses.
    glibc.licenseFiles = [ "COPYING.LIB" "LICENSES" ];
    # The library is under the LGPL-3 or the GPL-2, its programs are under
    # the GPL-3, and it holds tables of Unicode data.
    libidn2.licenseFiles = [ "COPYING.LESSERv3" "COPYINGv2" "COPYING" "COPYING.unicode" ];
    libunistring.licenseFiles = [ "COPYING.LIB" "COPYING" ];
    # Each with the GCC Runtime Library Exception.
    gcc.licenseFiles = [ "COPYING3" "COPYING.RUNTIME" ];
    xgcc.licenseFiles = [ "COPYING3" "COPYING.RUNTIME" ];
    # The library, as its licenses say.
    elfutils.licenseFiles = [ "COPYING-LGPLV3" ];
    # The LGPL 3 is a set of permissions on top of the GPL 3, so both.
    gmp-with-cxx.licenseFiles = [ "COPYING.LESSERv3" "COPYINGv3" ];
    numactl.licenseFiles = [ "LICENSE.LGPL2.1" ];
    keyutils.licenseFiles = [ "LICENCE.LGPL" ];
    # The other is for the scripts it is built with.
    libffi.licenseFiles = [ "LICENSE" ];
    # BSD-3-Clause or GPL-2.0-only, at the recipient's choice.
    zstd.licenseFiles = [ "LICENSE" ];

    # It vendors tagstream-conduit, whose license comes along with it.
    html-conduit.licenseFiles = [ "LICENSE" "LICENSE-tagstream-conduit" ];

    # Its own license file holds the notices of all it vendors.
    cmark.vendored.libcmark.inPartLicenseFiles = true;

    # Where the notices of the code that Haskell libraries vendor are.
    crypton.vendored = {
      Argon2.noticeFiles = [ "cbits/argon2/argon2.c" ];
      BLAKE2.noticeFiles = [ "cbits/blake2/ref/blake2b-ref.c" ];
      curve25519-donna.noticeFiles = [ "cbits/curve25519/curve25519-donna.c" ];
      ed25519-donna.noticeFiles = [ "cbits/ed25519/ed25519.c" ];
      # Its notice refers to a license file that crypton leaves out.
      Ed448-Goldilocks = {
        noticeFiles = [ "cbits/decaf/ed448goldilocks/decaf.c" ];
        spdxTexts = [ "MIT" ];
      };
      fast-pbkdf2.noticeFiles = [ "cbits/crypton_pbkdf2.c" ];
      "P-256 from the Android Open Source Project".noticeFiles = [ "cbits/p256/p256.c" ];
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
