# What licensure needs to know about the parts of dnscheck beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = {
    inherit (shared.parts) brotli curl elfutils gcc glibc json-c krb5 libffi libpsl nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list xgcc xz zstd;
    # It has the C library alone.
    zlib = builtins.removeAttrs shared.parts.zlib [ "cSources" ] // { versions = [ "1.3.2" ]; };
  };
  fulfilments = { inherit (shared.fulfilments) glibc ngtcp2; };
}
