# What licensure needs to know about the parts of bevel beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = {
    inherit (shared.parts) brotli curl elfutils gcc glibc json-c krb5 libffi libpsl musl nghttp2 nghttp3 ngtcp2 openssl postgresql publicsuffix-list rustc sqlite xgcc xz zlib zstd;
    nix = {
      versions = [ "0.29.0" ];
      cSources.unused = [ "test/" ];
      reason = "Its only foreign file is a kernel module its tests load.";
    };
    signal-hook = {
      versions = [ "0.3.18" ];
      cSources.own = [ "src/low_level/extract.c" ];
      reason = "Its only foreign file is its own.";
    };
    sqlite3-src = {
      versions = [ "0.7.0" ];
      cSources.vendored = [{ name = "SQLite"; licenses = [ "publicDomain" ]; files = [ "source/" ]; }];
      reason = "Its source directory is the amalgamation of SQLite and its shell.";
    };
  };
  fulfilments = {
    inherit (shared.fulfilments) glibc musl ngtcp2 rustc;
  };
}
