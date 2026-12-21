# Where the source of opt-env-conf, which licensure's release holds, can be
# fetched from, as an entry's sources say it.
# Its overlay builds it from a tarball that a derivation makes of the flake
# input that holds its repository, so no derivation fetches it, and only the
# flake knows the revision of that input.
{ haskellPackages, licensure, opt-env-conf }:
let
  lock = builtins.fromJSON (builtins.readFile ../flake.lock);
in
{
  origins.${(import ./derivations.nix).sourceNameOf haskellPackages.opt-env-conf.src} = licensure.lib.originOfFlakeInput {
    input = opt-env-conf;
    inherit (lock.nodes.${lock.nodes.root.inputs.opt-env-conf}) locked;
    subpath = "opt-env-conf";
  };
  reason = "Its tarball is made of the opt-env-conf directory of the revision of its repository that licensure's flake pins.";
}
