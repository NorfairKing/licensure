# What licensure needs to know about the parts of linkcheck beyond nix/known.nix,
# as its own flake's check would.
let
  shared = import ./shared.nix;
in
{
  parts = { inherit (shared.parts) brotli curl; };
  fulfilments = { };
}
