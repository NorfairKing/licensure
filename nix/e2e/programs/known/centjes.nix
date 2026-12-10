# What licensure needs to know about the parts of centjes beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) alex bash brotli bzip2 Chart-diagrams curl elfutils gcc glibc graphviz hashable json-c krb5 libffi libpsl libunistring libxml2 ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list typst xgcc xz zlib; zstd = shared.withHaskellLibrary.zstd; };
  fulfilments = { inherit (shared.fulfilments) bzip2 glibc hashable libxml2 ngtcp2; };
}
