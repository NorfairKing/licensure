# licensure over its own release, as its own licenses page would be built,
# which no part of nix/known.nix may have to be repeated for.
{ pkgs }:
let
  policy = import ./self-policy.nix;
in
pkgs.licensure.fulfil {
  obligations = pkgs.licensure.obligations {
    packages = [ pkgs.licensure ];
    inherit (policy) isOurs policy;
  };
  inherit (policy) fulfilments;
}
