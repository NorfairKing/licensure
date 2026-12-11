# What licensure needs to know about the parts of autorecorder beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = {
    inherit (shared.parts) brotli bzip2 curl elfutils gcc glibc json-c krb5 libffi libpsl libunistring nghttp2 nghttp3 ngtcp2 openssl publicsuffix-list xgcc xz zstd;
    # It has the C library alone.
    zlib = builtins.removeAttrs shared.parts.zlib [ "cSources" ] // { versions = [ "1.4" ]; };
    # Its author wrote it, as its history shows, and it holds no notice of
    # anyone else.
    autorecorder.cSources.own = [ "cbits/window_size.c" ];
    # The copy of setsid that autorecorder's wrapper puts on its PATH.
    util-linux-setsid = {
      versions = [ "2.42.4" ];
      vendored = {
        code = [ ];
        reason = "util-linux's sys-utils/Makemodule.am builds setsid from sys-utils/setsid.c alone, and building it shows that it links nothing else of util-linux and includes only util-linux's config.h, which configure generates, and its include/c.h, include/nls.h and include/closestream.h; each of those three and setsid.c says that it is in the public domain, and none holds code of another project.";
      };
    };
  };
  fulfilments = { inherit (shared.fulfilments) curl glibc ngtcp2; };
}
