self: _:
let
  # A default build, with no warnings as errors: the overlay builds licensure
  # with the libraries of whoever applies it, which may warn where licensure's
  # own do not, and that must not keep them from building it.
  # licensure's own checks build it strictly instead.
  licensurePkg = name: self.callPackage (../${name}) { };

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
