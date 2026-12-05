# What licensure needs to know about the parts of dnscheck beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) brotli curl gcc krb5 libffi openssl publicsuffix-list xgcc xz; };
  fulfilments = { };
}
