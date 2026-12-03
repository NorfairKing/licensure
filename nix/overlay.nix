final: prev:
let
  overrides = final.callPackage ./overrides.nix { };
  addOverrides = old: { overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) overrides; };
  licensureExe = final.haskell.lib.justStaticExecutables final.haskellPackages.licensure;
in
{
  haskell = prev.haskell // {
    packages = builtins.mapAttrs
      (_: haskellPackages: haskellPackages.override addOverrides)
      prev.haskell.packages;
  };
  haskellPackages = prev.haskellPackages.override addOverrides;

  # The tool, with the builders of both stages, so that a consuming flake
  # needs the overlay and nothing else.
  licensure = licensureExe.overrideAttrs (old: {
    passthru = (old.passthru or { }) // {
      obligations = final.callPackage ./obligations.nix { licensure = licensureExe; };
      fulfil = final.callPackage ./fulfil.nix { licensure = licensureExe; };
    };
  });
}
