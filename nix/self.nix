# licensure run over its own release, as a user would build a licenses page,
# so that it must pass without repeating any entry of nix/known.nix.
{ pkgs, modificationDate, nixpkgsRevision }:
let
  self = import ./self-policy.nix;
in
pkgs.licensure.licenses {
  acts.release = {
    gives = [ pkgs.licensure ];
    to = [ "users" ];
  };
  inherit (self) ours audiences policy;
  inherit modificationDate nixpkgsRevision;
}
