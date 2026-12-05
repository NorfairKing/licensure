# What licensure needs to know about the parts of intray beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) brotli curl gcc libffi openssl sqlite xgcc xz; };
  fulfilments = { };
}
