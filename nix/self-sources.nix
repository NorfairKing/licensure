# Where the source of opt-env-conf, which licensure's release holds, can be
# fetched from, as an entry's sources say it.
# Its overlay builds it from a tarball that a derivation makes of the flake
# input that holds its repository, so no derivation fetches it, and only the
# flake knows the revision of that input.
{ lib, haskellPackages, opt-env-conf }:
let
  # [check:ref SourceName] The name licensure gives a source: that of its
  # store path after the hash, with the path inside it.
  nameOf = src: lib.concatStringsSep "-" (builtins.tail (lib.splitString "-" (lib.removePrefix "${builtins.storeDir}/" (builtins.unsafeDiscardStringContext "${src}"))));
in
{
  origins.${nameOf haskellPackages.opt-env-conf.src}.git = {
    repository = "https://github.com/NorfairKing/opt-env-conf";
    revision = opt-env-conf.rev;
    subpath = "opt-env-conf";
  };
  reason = "Its tarball is made of the opt-env-conf directory of the revision of its repository that licensure's flake pins.";
}
