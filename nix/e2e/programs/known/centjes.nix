# What licensure needs to know about the parts of centjes beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) alex bash brotli bzip2 Chart-diagrams curl gcc glibc graphviz hashable krb5 libffi libunistring libxml2 ncurses nghttp2 openssl publicsuffix-list typst xgcc xz zstd; };
  fulfilments = { inherit (shared.fulfilments) bzip2 hashable libxml2; };
}
