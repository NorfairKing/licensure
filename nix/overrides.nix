{ haskell }:

self: _:
let
  # A default build, made strict: built from an sdist, so a file the cabal
  # file forgot to list fails here rather than on Hackage, and with warnings
  # as errors, which stays out of the cabal files so that a warning a later
  # GHC invents fails this build and not the build of whoever depends on this.
  licensurePkg = name: haskell.lib.buildStrictly (self.callPackage (../${name}) { });

  licensurePackages = {
    licensure = licensurePkg "licensure";
    # The generators and the test suite live here, so this is the package
    # whose checks run.
    licensure-gen = licensurePkg "licensure-gen";
    # Only what writes the records of changes, kept apart from licensure
    # because every record depends on it, so a change to the rest of licensure
    # rebuilds none of them.
    licensure-records = licensurePkg "licensure-records";
    licensure-records-gen = licensurePkg "licensure-records-gen";
  };
in
{
  inherit licensurePackages;
}
  // licensurePackages
