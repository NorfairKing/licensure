# What licensure needs to know about the parts of intray beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  inherit (shared) stated;
  parts = { inherit (shared.parts) brotli curl elfutils gcc glibc json-c krb5 libffi libpsl nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list sqlite time-hourglass xgcc xz zlib zstd; };
  fulfilments = { inherit (shared.fulfilments) glibc ngtcp2; };
}
