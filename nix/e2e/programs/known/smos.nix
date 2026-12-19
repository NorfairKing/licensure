# What licensure needs to know about the parts of smos beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;

  # The libraries of amazonka that nixpkgs builds from a snapshot of its
  # repository rather than from Hackage.
  amazonkaSources.sources.reason = "nixpkgs builds it from its directory of the snapshot of amazonka's repository that it fetches, alone.";
in
{
  parts = {
    inherit (shared.parts) brotli bzip2 curl elfutils gcc glibc json-c krb5 libffi libpsl libunistring ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list sqlite time-hourglass tzdata xgcc xz zlib;
    zstd = shared.withHaskellLibrary.zstd;
  };
  fulfilments = {
    inherit (shared.fulfilments) glibc ngtcp2;
    # Pinned to the tz database's version, because the Haskell library of the
    # same name has a single LICENSE and needs no fulfilment of its own.
    "tzdata@2026f" = shared.fulfilments.tzdata;
    # The Haskell library, whose copy of zstd is under zstd/, beside the C
    # library of the same name that nix/known.nix knows.
    "zstd@0.1.4.0" = {
      licenseFiles = [ "LICENSE" ];
      reason = "zstd is BSD-3-Clause or GPL-2.0-only, at the recipient's choice, and its LICENSE is the BSD license of zstd, which the zstd/LICENSE of its copy also is, with Meta for Facebook as its holder.";
      vendored = {
        zstd.licenseFiles = [ "zstd/LICENSE" ];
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
