# What licensure needs to know about the parts of feedback beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) brotli bzip2 c-ares curl elfutils gcc glibc hashable json-c krb5 libffi libpsl libunistring ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list xgcc xz zlib zstd; };
  fulfilments = { inherit (shared.fulfilments) bzip2 curl glibc hashable c-ares ngtcp2; };
}
