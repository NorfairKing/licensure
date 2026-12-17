# licensure over its own release, as its own licenses page would be built,
# which no part of nix/known.nix may have to be repeated for.
{ pkgs, modificationDate }:
let
  self = import ./self-policy.nix;
in
pkgs.licensure.licenses {
  acts.release = {
    gives = [ pkgs.licensure ];
    to = [ "users" ];
  };
  inherit (self) ours audiences policy parts;
  inherit modificationDate;
}
