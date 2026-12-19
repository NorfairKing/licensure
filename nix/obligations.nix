# The first stage: what is distributed, how, under which licences, and so what
# we owe for it, as obligations.json.
# Each act is checked as though it were all that is distributed, and the
# parts of every act are listed once.
# The build fails on any part whose licences oblige us to what the policy
# says we cannot do for an audience, on anything in the runtime closure or
# loaded into an executable it cannot account for, on any package it cannot
# tell the use of, and on any code of other projects that a part may hold
# unseen, reporting every problem of each kind at once.
# Each failure says what would resolve it, and an override, wrapper or system
# library that no longer changes anything is a failure too.
{ lib
, runCommand
, closureInfo
, binutils
, zstd
, lzip
, unzip
, libidn2
, libunistring
, licensure
, licensure-records
}:
{
  # What we do with what is distributed, and for whom, by a name of our
  # choosing: each act hands on the runtime closure of what it gives, which
  # is listed as shipped, to the audiences it names in its to, or runs that
  # of the NixOS systems and packages in its runs, as a service those
  # audiences use over a network, with the packages whose store paths end up
  # in that closure without any walked package taking them as an input, such
  # as one spliced into a script, in its extraRoots. [ref:Walk]
  acts
  # Those an act gives what it gives to, by a name of our choosing, each with
  # what else it receives and how it uses what it is given.
, audiences
  # Packages of ours, by package name, which we build, so that what they are
  # built with and compile in is ours to account for.
, isOurs ? _: false
  # The names isOurs was given as, where it was a list, each of which must name
  # a package some act finds, so that a misspelt one fails.
, ourPackageNames ? [ ]
  # Packages whose whole copyright we hold, by package name, each with how we
  # know, so that their own licenses do not bind us.
, copyrightHeld ? { }
  # Store paths in the runtime closure that are files of our own, which no
  # package outputs, such as one of our sources that a package links to
  # rather than copies.
, ourPaths ? [ ]
  # How we meet what no licenses page can, and what licenses licensure does
  # not know ask.
, policy ? { }
  # What licensure cannot know, or knows wrong, about a part, by its name:
  # its licenses, whose the foreign sources are that a Haskell package
  # compiles, what code of other projects anything else holds, how it is used,
  # how the dependencies it vendors where no walk can see are accounted for,
  # and what it obliges us to.
, parts ? { }
  # Libraries that are needed from outside the search path of the dynamic
  # loader, because the system it runs on provides them, such as a graphics
  # driver, by soname, each with why.
, systemLibraries ? { }
  # Parts no walk finds, such as a web asset fetched with fetchurl.
, extraParts ? [ ]
  # What licensure knows about parts many users distribute, for those that
  # parts does not name. [ref:Known]
, knownParts ? (import ./known.nix).parts
  # What licensure knows that licenses it does not know of ask, for those
  # the policy does not declare. [ref:Known]
, knownLicenseTerms ? (import ./known.nix).licenseTerms
  # The packages that what NixOS makes of its modules runs, which nothing
  # outside its own .drv files leads to. [ref:Known]
, knownNixos ? (import ./known.nix).nixos
}:
let
  only = import ./only.nix;

  # [check:ref ManifestFormat] The keys licensure reads of an audience.
  checkedAudiences = builtins.mapAttrs (name: only "audiences.${name}" [ "ourSource" "advertising" "userProduct" "commercial" ]) audiences;
  checkedActs = builtins.mapAttrs
    (name: act:
      let
        checked = only "acts.${name}" [ "gives" "runs" "to" "extraRoots" ] act;
        runs = only "acts.${name}.runs" [ "nixos" "packages" ] (checked.runs or { });
        systems = map (system: nixosOf { inherit system; nixosUses = knownNixos; }) (runs.nixos or [ ]);
        gives = checked ? gives;
      in
      if gives == checked ? runs
      then throw "licensure: acts.${name}: say in its gives what it hands on, or in its runs what it runs as a service, but not both"
      else {
        # What is walked from, and what is handed on or run.
        roots = if gives then checked.gives else uniquePackages ((runs.packages or [ ]) ++ lib.concatMap (system: system.packages) systems);
        closureRoots = if gives then checked.gives else map (system: system.toplevel) systems ++ (runs.packages or [ ]);
        delivery = if gives then "copies" else "service";
        generated = if systems == [ ] then null else runCommand "licensure-generated" { } "cat ${lib.concatMapStringsSep " " (system: "${system.generated}") systems} > $out";
        to = checked.to or (throw "licensure: acts.${name}: say in its to whom it hands that on to");
        extraRoots = checked.extraRoots or [ ];
      })
    acts;

  nixosOf = import ./nixos.nix { inherit lib runCommand licensure; };

  inherit (import ./derivations.nix) keyOf nameOf isSet;

  # Each once, by key.
  uniquePackages = packages: builtins.attrValues (builtins.listToAttrs (map (pkg: lib.nameValuePair (keyOf pkg) pkg) packages));
  # What any act gives or runs.
  given = uniquePackages (lib.concatMap (act: act.roots) (builtins.attrValues checkedActs));

  changes = import ./changes.nix { inherit lib runCommand licensure-records; };

  walk = import ./walk.nix { inherit lib changes; } {
    packages = given;
    inherit isOurs;
    extraRoots = uniquePackages (lib.concatMap (act: act.extraRoots) (builtins.attrValues checkedActs));
    # nixpkgs' glibc refers to these by store path from libc.so, which no
    # metadata leads to, so everything that links against glibc has them in
    # its runtime closure.
    closureRoots = [ libidn2 libunistring ];
  };


  # A Rust package whose crates the user accounts for some other way, with
  # its opaque, is one licensure does not ask Cargo about.
  accountedFor = pkg: (parts.${nameOf pkg} or { }) ? opaque;
  rustPackages = builtins.filter (pkg: !(accountedFor pkg)) walk.rust;

  # How a Rust package's build builds its crates, and where it keeps those it
  # vendors, by what its derivation says, as nixpkgs' buildRustPackage and
  # crane set it: the derivation as it is built, because renaming it renames
  # the crates it vendors as well.
  # The package is one that mkDerivation builds, which keeps its stdenv,
  # because only such a package can be overridden to ask cargo in its own
  # environment.
  cargoMetadataArgs = pkg: attrs:
    let
      setTo = value: if isSet value then toString value else null;
    in
    lib.cli.toGNUCommandLineShell { } {
      target = pkg.stdenv.hostPlatform.rust.rustcTarget;
      subdir = setTo (attrs.buildAndTestSubdir or null);
      cargo-build-features = setTo (attrs.cargoBuildFeatures or null);
      cargo-build-no-default-features = setTo (attrs.cargoBuildNoDefaultFeatures or null);
      cargo-extra-args = setTo (attrs.cargoExtraArgs or null);
      cargo-deps = if attrs ? cargoDeps && attrs.cargoDeps != null then "${attrs.cargoDeps}" else null;
      cargo-vendor-dir = if attrs ? cargoVendorDir && attrs.cargoVendorDir != null then "${attrs.cargoVendorDir}" else null;
    };

  # What cargo metadata says of the crates of a Rust package, asked in the
  # environment its own build sets up, so with the crates it vendors, for the
  # platform it is built for and with the features it is built with, and with
  # the store path of each vendored crate's source.
  # [ref:CargoMetadata]
  # [tag:OverrideOut] Overriding a package given by one of its outputs, such
  # as its bin, gives that output of the result, which an override that keeps
  # only out lacks, so override its out output instead.
  cargoMetadataOf = pkg:
    pkg.out.overrideAttrs (finalAttrs: old: {
      name = "${nameOf pkg}-cargo-metadata.json";
      outputs = [ "out" ];
      separateDebugInfo = false;
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ licensure-records ];
      buildPhase = ''
        licensure-records cargo-metadata ${cargoMetadataArgs pkg finalAttrs} --build-top "$NIX_BUILD_TOP" --out-file "$out"
      '';
      doCheck = false;
      doInstallCheck = false;
      dontInstall = true;
      dontFixup = true;
      # crane
      doInstallCargoArtifacts = false;
    });

  # The units of GHC's boot libraries, among others, that the components of a
  # Haskell package that can be shipped depend on, as Cabal resolved them
  # when it configured the package in its own build environment.
  # [ref:OverrideOut]
  haskellUnitsOf = pkg: pkg.out.overrideAttrs (_: {
    name = "${nameOf pkg}-haskell-units";
    outputs = [ "out" ];
    separateDebugInfo = false;
    buildPhase = ''
      ghc $setupCompileFlags -o licensure-haskell-units -odir "$TMPDIR" -hidir "$TMPDIR" ${./HaskellUnits.hs}
      ./licensure-haskell-units > $out
    '';
    haddockPhase = "true";
    doCheck = false;
    doInstallCheck = false;
    dontInstall = true;
    dontFixup = true;
  });

  # GHC's package database, and the source of each of its boot libraries by
  # name, where its cabal file is, so that licensure reads it as that of any
  # other Haskell library.
  # GHC's build generates some of those cabal files from templates with
  # versions, a name suffix and a source root left to it, which it fills in
  # for the libraries it ships as here; licensure takes the versions from the
  # package database.
  # GHC's own license covers the boot libraries without one of their own,
  # such as its runtime system.
  # Where GHC's build can change its source, the record of how it changes
  # that of each boot library is its record of those of its files under the
  # directory of the library's cabal file, without the names of the patches,
  # because which of them change which library is not known.
  # [ref:Changes]
  # [check:ref ChangesRecordFormat]
  bootOf = compiler:
    let
      ghc = compiler.pkg;
    in
    runCommand "${ghc.name}-boot"
      {
        inherit (ghc) src;
        nativeBuildInputs = [ licensure-records ];
        records = lib.concatMapStrings (record: "${record}\n") compiler.changes;
        passAsFile = [ "records" ];
      } ''
      licensure-records boot \
        --ghc-dir ${ghc} \
        --source "$src" \
        --records-file "$recordsPath" \
        --work-dir "$PWD" \
        --out-dir "$out"
    '';

  unfoundOurs = builtins.filter (name: !(builtins.any (package: package.name == name) walk.packages)) ourPackageNames;
  manifest =
    if unfoundOurs != [ ]
    then throw "licensure: ours.packages names ${builtins.concatStringsSep ", " unfoundOurs}, which no act finds"
    else manifestJSON;
  # [check:ref ManifestFormat]
  manifestJSON = builtins.toJSON {
    audiences = checkedAudiences;
    policy = only "policy" [ "declared" "licenseTerms" ] policy;
    inherit parts extraParts copyrightHeld systemLibraries;
    acts = builtins.mapAttrs
      (_: act: {
        roots = map keyOf act.roots;
        inherit (act) to delivery;
        found = walk.foundKeysOf (act.roots ++ act.extraRoots);
        closure = "${closureInfo { rootPaths = act.closureRoots; }}/store-paths";
      } // lib.optionalAttrs (act.generated != null) {
        generated = "${act.generated}";
      })
      checkedActs;
    known = knownParts;
    inherit knownLicenseTerms;
    inherit (walk) packages;
    opaque = walk.opaque ++ map nameOf (builtins.filter accountedFor walk.rust);
    cargoMetadata = map (pkg: { key = keyOf pkg; file = "${cargoMetadataOf pkg}"; }) rustPackages;
    ourPaths = map (path: "${path}") ourPaths;
    haskellUnits = map (pkg: { key = keyOf pkg; file = "${haskellUnitsOf pkg}"; }) walk.haskell;
    ghcs = map (compiler: { key = keyOf compiler.pkg; boot = "${bootOf compiler}"; inherit (compiler) handsOn sources; }) walk.compilers;
  };

  closure = closureInfo { rootPaths = given; };

  # The parts that an override says are used, which a tool can be, such as a
  # compiler whose runtime is compiled in.
  # One counts where the user's entry for it or licensure's says so.
  # licensure takes its use from licensure's entry wherever the user's entry
  # does not give one for its version, so neither entry alone decides.
  usedByOverride =
    let
      usedIn = entries: builtins.attrNames (lib.filterAttrs (_: part: (part.use.is or "none") != "none") entries);
    in
    lib.unique (usedIn knownParts ++ usedIn parts);

  # The source of every package that can be a part, unpacked once for both
  # stages: that of a Haskell package in whole, because what it compiles is
  # found throughout, and only the top-level files of the rest, because that
  # is where licence files are and some sources are large.
  # What can be a part is what can be linked against, what is in the runtime
  # closure, and what an override says is used.
  sources = runCommand "licensure-sources"
    {
      nativeBuildInputs = [ licensure zstd lzip unzip ];
      passAsFile = [ "manifest" "usedByOverride" "codeKeys" ];
      inherit manifest;
      usedByOverride = builtins.toJSON usedByOverride;
      codeKeys = builtins.toJSON walk.codeKeys;
    } ''
    mkdir $out
    licensure unpack \
      --manifest-file "$manifestPath" \
      --closure-file ${closure}/store-paths \
      --code-keys-file "$codeKeysPath" \
      --used-file "$usedByOverridePath" \
      --out-dir "$out"
  '';
in
runCommand "obligations.json"
{
  nativeBuildInputs = [ licensure binutils ];
  # Each is passed as a file, because an environment variable holds at most
  # 128 KiB, which the manifest and the outputs of a closure as large as a
  # web service's outgrow.
  passAsFile = [ "manifest" "packageOutputs" ];
  inherit manifest;
  passthru = { inherit sources; inherit (walk) packages; };
  # Every output of every package found, built, which licensure looks in for
  # static archives, because one found only as a dependency of a tool can
  # still be linked against.
  inherit (walk) packageOutputs;
} ''
  licensure obligations \
    --manifest-file "$manifestPath" \
    --closure-file ${closure}/store-paths \
    --sources-dir ${sources} \
    --out-file "$out"
''
