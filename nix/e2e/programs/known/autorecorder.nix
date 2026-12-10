# What licensure needs to know about the parts of autorecorder beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = {
    inherit (shared.parts) brotli bzip2 c-ares curl elfutils gcc glibc hashable json-c krb5 libffi libpsl libunistring nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list xgcc xz zstd;
    # It has the C library alone.
    zlib = builtins.removeAttrs shared.parts.zlib [ "cSources" ] // { versions = [ "1.3.1" ]; };
    # Its author wrote it, as its history shows, and it holds no notice of
    # anyone else.
    autorecorder.cSources.own = [ "cbits/window_size.c" ];
  };
  fulfilments = { inherit (shared.fulfilments) bzip2 curl glibc hashable c-ares ngtcp2; };
}
