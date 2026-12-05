# What licensure needs to know about the parts of feedback beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) brotli bzip2 c-ares curl gcc glibc hashable krb5 libffi libunistring ncurses nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list xgcc xz zlib; };
  fulfilments = { inherit (shared.fulfilments) bzip2 curl hashable c-ares; };
}
