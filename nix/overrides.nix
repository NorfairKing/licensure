pkgs: self: _:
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
    # It writes its diffs with git, which it carries on the PATH of its
    # executable, so that a build that runs it needs nothing else.
    licensure-records = pkgs.haskell.lib.compose.overrideCabal
      (old: {
        buildTools = (old.buildTools or [ ]) ++ [ pkgs.makeBinaryWrapper ];
        postInstall = (old.postInstall or "") + ''
          wrapProgram "$out/bin/licensure-records" --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.gitMinimal ]}
        '';
      })
      (licensurePkg "licensure-records");
    # Its tests write diffs with git too.
    licensure-records-gen = pkgs.haskell.lib.compose.addTestToolDepend pkgs.gitMinimal (licensurePkg "licensure-records-gen");
    # Only what unpacks sources and scans package outputs, kept apart from
    # licensure because every unpacked source and every scan depends on it, so
    # a change to the rest of licensure unpacks and scans nothing again.
    licensure-store = licensurePkg "licensure-store";
    # Its tests unpack zip files with unzip.
    licensure-store-gen = pkgs.haskell.lib.compose.addTestToolDepend pkgs.unzip (licensurePkg "licensure-store-gen");
  };
in
{
  inherit licensurePackages;
}
  // licensurePackages
