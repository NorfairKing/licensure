final: prev:
let
  overrides = final.callPackage ./overrides.nix { };
  addOverrides = old: { overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) overrides; };
  licensureExe = final.haskell.lib.justStaticExecutables final.haskellPackages.licensure;
  licensureRecordsExe = final.haskell.lib.justStaticExecutables final.haskellPackages.licensure-records;
in
{
  haskell = prev.haskell // {
    packages = builtins.mapAttrs
      (_: haskellPackages: haskellPackages.override addOverrides)
      prev.haskell.packages;
  };
  haskellPackages = prev.haskellPackages.override addOverrides;

  # The tool, with its builder, so that a consuming flake needs the overlay
  # and nothing else, and the builders of the two stages it is made of, for
  # licensure's own checks of each.
  licensure = licensureExe.overrideAttrs (old: {
    passthru = (old.passthru or { }) // rec {
      stages = {
        obligations = final.callPackage ./obligations.nix { licensure = licensureExe; licensure-records = licensureRecordsExe; };
        fulfil = final.callPackage ./fulfil.nix { licensure = licensureExe; };
        entries = import ./entries.nix { inherit (final) lib; };
      };
      licenses = import ./licenses.nix { inherit (stages) obligations fulfil entries; };
    };
  });
}
