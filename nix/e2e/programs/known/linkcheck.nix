# What licensure needs to know about the parts of linkcheck beyond
# nix/known.nix, as its own flake's check would.
let
  known = import ../../../known.nix;
  shared = import ./shared.nix;
in
{
  parts = {
    inherit (shared.parts) brotli curl elfutils gcc glibc json-c krb5 libpsl nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list time-hourglass xgcc zlib zstd;
    # What nix/known.nix says about libffi 3.8.1 holds for 3.8.0 too, unlike
    # what shared.nix says about the libffi of older nixpkgs.
    libffi = known.parts.libffi // { versions = [ "3.8.0" ]; };
  };
  fulfilments = { inherit (shared.fulfilments) glibc ngtcp2; };
}
