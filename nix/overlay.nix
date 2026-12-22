final: prev:
let
  overrides = import ./overrides.nix final;
  addOverrides = old: { overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) overrides; };
  # A package set, or a set of package sets, such as those of the GHCs built
  # with native-bignum.
  withOverrides = sets:
    if sets ? override then sets.override addOverrides
    else builtins.mapAttrs (_: withOverrides) sets;
  licensureExe = final.haskell.lib.justStaticExecutables final.haskellPackages.licensure;
  licensureRecordsExe = final.haskell.lib.justStaticExecutables final.haskellPackages.licensure-records;
  licensureStoreExe = final.haskell.lib.justStaticExecutables final.haskellPackages.licensure-store;
in
{
  haskell = prev.haskell // {
    packages = builtins.mapAttrs (_: withOverrides) prev.haskell.packages;
  };
  haskellPackages = prev.haskellPackages.override addOverrides;

  # The tool, with its builder, so that a consuming flake needs the overlay
  # and nothing else, and, for licensure's own checks, the builders of its two
  # stages and the function that splits entries between them.
  licensure = licensureExe.overrideAttrs (old: {
    passthru = (old.passthru or { }) // rec {
      stages = {
        obligations = final.callPackage ./obligations.nix { licensure = licensureExe; licensure-records = licensureRecordsExe; licensure-store = licensureStoreExe; };
        fulfil = final.callPackage ./fulfil.nix { licensure = licensureExe; licensure-store = licensureStoreExe; };
        entries = import ./entries.nix;
      };
      licenses = import ./licenses.nix { inherit (stages) obligations fulfil entries; };
      checkOwesNothing = import ./owes-nothing.nix { inherit (stages) obligations entries; };
      lib = final.callPackage ./lib.nix { licensure-store = licensureStoreExe; };
    };
  });
}
