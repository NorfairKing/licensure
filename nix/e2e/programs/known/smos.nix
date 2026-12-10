# What licensure needs to know about the parts of smos beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;

  # The libraries of amazonka that nixpkgs builds from a snapshot of its
  # repository rather than from Hackage.
  amazonkaSources.sources.reason = "nixpkgs builds it from its directory of the snapshot of amazonka's repository that it fetches, alone.";
in
{
  parts = { inherit (shared.parts) alex brotli bzip2 curl elfutils gcc glibc hashable json-c krb5 libffi libpsl libunistring ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list sqlite tzdata xgcc xz zlib; zstd = shared.withHaskellLibrary.zstd; };
  fulfilments = {
    inherit (shared.fulfilments) bzip2 glibc hashable ngtcp2;
    # The tz database; the Haskell library of the same name holds one LICENSE.
    "tzdata@2025c" = shared.fulfilments.tzdata;
    # The Haskell library, whose copy of zstd is under zstd/, beside the C
    # library of the same name that nix/known.nix knows.
    "zstd@0.1.3.0" = {
      licenseFiles = [ "LICENSE" ];
      reason = "zstd is BSD-3-Clause or GPL-2.0-only, at the recipient's choice, and its LICENSE is the BSD license of zstd, the same as the zstd/LICENSE of its copy.";
      vendored = {
        zstd.inPartLicenseFiles = true;
        libdivsufsort.noticeFiles = [ "zstd/lib/dictBuilder/divsufsort.c" ];
      };
    };
    amazonka.sources.reason = "nixpkgs builds it from its directory of the snapshot of amazonka's repository that it fetches, alone, but for jailbreak-cabal lifting the bounds on its dependencies in its cabal file.";
    amazonka-core = amazonkaSources;
    amazonka-ses = amazonkaSources;
    amazonka-sso = amazonkaSources;
    amazonka-sts = amazonkaSources;
    semver.sources.reason = "nixpkgs builds it from its release on Hackage, with the first revision of its cabal file that Hackage publishes beside it, which only raises the lower bound on base.";
    iso8601-time = {
      text = ./notices/iso8601-time.txt;
      reason = "Neither its release nor its repository holds a license file, and its cabal file says it is under MIT with the copyright 2013 Niklas Hambüchen, so its notice is the MIT license of SPDX with that copyright line.";
    };
  };
}
