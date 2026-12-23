# What licensure needs to know about the parts of feedback beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  inherit (shared) stated;
  parts = {
    inherit (shared.parts) brotli bzip2 curl elfutils gcc glibc json-c krb5 libffi libpsl libunistring ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list xgcc xz zstd;
    inherit (shared.withoutHaskellLibrary) zlib;
  };
  fulfilments = { inherit (shared.fulfilments) curl glibc ngtcp2; };
}
