# What licensure needs to know about the parts of smos beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) alex brotli bzip2 curl elfutils gcc glibc hashable json-c krb5 libffi libpsl libunistring ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list sqlite tzdata xgcc xz zlib; zstd = shared.withHaskellLibrary.zstd; };
  fulfilments = { inherit (shared.fulfilments) bzip2 glibc hashable ngtcp2 tzdata; };
}
