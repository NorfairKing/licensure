# licensure run over its own release, as a user would build a licenses page,
# so that it must pass without repeating any entry of nix/known.nix.
{ pkgs
, modificationDate
, nixpkgsRevision
  # The flake input that opt-env-conf is built from.
, opt-env-conf
}:
let
  self = import ./self-policy.nix;
in
pkgs.licensure.licenses {
  acts.release = {
    gives = [ pkgs.licensure ];
    to = [ "users" ];
  };
  inherit (self) ours audiences policy;
  parts.opt-env-conf.sources = import ./self-sources.nix { inherit (pkgs) haskellPackages licensure; inherit opt-env-conf; };
  inherit modificationDate nixpkgsRevision;
}
