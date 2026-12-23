# The first stage: what is distributed, how, under which licenses, and so what
# we owe for it, as obligations.json.
# Each act is checked as though it were all that is distributed, and the
# parts of every act are listed once.
# The build fails on any part whose licenses oblige us to what the policy
# says we cannot do for an audience, on anything in the runtime closure or
# loaded into an executable it cannot account for, on any package it cannot
# tell the use of, and on any code of other projects that a part may hold
# unseen, reporting every problem of every kind at once.
# Each failure says what would resolve it, and an override, path of ours, held
# copyright, system library or extra root of an act that no longer changes
# anything is a failure too.
{ lib
, runCommand
, linkFarm
, closureInfo
, binutils
, zstd
, lzip
, unzip
, libidn2
, libunistring
, licensure
, licensure-records
, licensure-store
, pkgs
}:
let
  # Shared by every run with these packages, as each import of nixpkgs is
  # evaluated anew, which made evaluating many runs take many gigabytes.
  nixpkgsOwnOf = import ./nixpkgs-own.nix { inherit lib pkgs; };
in
{
  # What we do with what is distributed, and for whom, by a name of our
  # choosing.
  # An act either hands on the runtime closure of what it gives, which is
  # listed as shipped, or runs the closure of its NixOS systems and packages
  # as a service its audiences use over a network.
  # Its extraRoots name the packages whose store paths end up in that closure
  # without any walked package taking them as an input, such as one spliced
  # into a script. [ref:Walk]
  # Its parts say what holds of a part in it alone, written as parts is, each
  # key of which replaces that of the entry in parts for it.
  # Its handsOn, closure unless it gives given, says whether it hands on all
  # of the runtime closure of what it gives, or only what it gives and what is
  # ours, leaving the rest to be fetched from elsewhere.
  acts
  # Those an act gives what it gives to, by a name of our choosing, each with
  # what else it receives and how it uses what it is given.
, audiences
  # Packages of ours, by package name, which we build, so that what they are
  # built with and compile in is ours to account for.
, isOurs ? _: false
  # The package names the user listed as ours, where they gave a list rather
  # than a predicate.
  # Each must name a package some act finds, so that a misspelt one fails.
, ourPackageNames ? [ ]
  # The derivations of what is ours, where the user gave any, which strings of
  # a NixOS system an act runs can name, as no package of nixpkgs is them.
, ourDerivations ? [ ]
  # Packages whose whole copyright we hold, by package name, each with how we
  # know, so that their own licenses do not bind us.
, copyrightHeld ? { }
  # Store paths in the runtime closure that are files of our own, which no
  # package outputs, such as one of our sources that a package links to
  # rather than copies.
, ourPaths ? [ ]
  # The facts of how we distribute that bear on what no licenses page can
  # meet, and what the licenses licensure does not know ask, as
  # nix/licenses.nix documents.
, policy ? { }
  # What licensure cannot know, or knows wrong, about a part, by its name:
  # its licenses, whose the foreign sources are that a Haskell package
  # compiles, what code of other projects anything else holds, how it is used,
  # how the dependencies it vendors where no walk can see are accounted for,
  # and what it obliges us to.
, parts ? { }
  # Libraries that are needed from outside the search path of the dynamic
  # loader, because the system that runs what is distributed provides them,
  # such as a graphics driver, by soname, each with why.
, systemLibraries ? { }
  # Parts no walk finds, such as a web asset fetched with fetchurl.
, extraParts ? [ ]
  # What licensure knows about parts many users distribute.
  # Each key a user's entry for the same part gives replaces that key.
  # [ref:Known]
, knownParts ? (import ./known.nix).parts
  # What licensure knows that licenses it does not know of ask, for those
  # the policy does not declare terms of. [ref:Known]
, knownLicenseTerms ? (import ./known.nix).licenseTerms
  # Packages that a NixOS system can hold but that no package walked takes as
  # an input, as nix/nixos.nix takes them. [ref:Known]
, knownNixos ? (import ./known.nix).nixos
  # What packages splice into themselves by store path, which none of their
  # inputs leads to, by part name, as a function from a list of nixpkgs to what
  # nix/walk.nix takes. [ref:Known]
, knownSplices ? (import ./known.nix).splices
  # The revision of nixpkgs, by which a licenses page points at the files of
  # nixpkgs a part is built with, such as its patches; by default that of
  # lib.trivial.revisionWithDefault, which nixpkgs' flake records.
, nixpkgsRevision ? lib.trivial.revisionWithDefault null
}:
let
  only = import ./only.nix;

  origins = import ./origins.nix { inherit lib nixpkgsRevision; inherit (pkgs) path; };

  # [check:ref ManifestFormat] The keys licensure reads of an audience.
  # Whether we advertise to an audience, and whether it receives a consumer
  # product, change what licenses ask, and nothing can tell either, so an
  # audience must say both.
  checkedAudiences = builtins.mapAttrs
    (name: audience:
      let
        checked = only "audiences.${name}" [ "ourSource" "advertising" "userProduct" "commercial" "owes" ] audience;
      in
      if !(checked ? advertising) then throw "licensure: audiences.${name}: say in its advertising whether we advertise what is distributed to them, true or false"
      else if !(checked ? userProduct) then throw "licensure: audiences.${name}: say in its userProduct whether they receive it in a consumer product, as the GPL 3 calls a User Product, true or false"
      else checked)
    audiences;
  checkedActs = builtins.mapAttrs
    (name: act:
      let
        checked = only "acts.${name}" [ "gives" "runs" "to" "extraRoots" "parts" "handsOn" ] act;
        runs = only "acts.${name}.runs" [ "nixos" "packages" ] (checked.runs or { });
        systems = map (system: nixosOf { inherit system; nixosUses = knownNixos; namedPackages = ourDerivations; }) (runs.nixos or [ ]);
        gives = checked ? gives;
      in
      if gives == checked ? runs
      then throw "licensure: acts.${name}: say in its gives what it hands on, or in its runs what it runs as a service, but not both"
      else if checked ? handsOn && !gives
      then throw "licensure: acts.${name}: its handsOn says what of what it gives it hands on itself, but it gives nothing; leave it out"
      else if !(builtins.elem (checked.handsOn or "closure") [ "closure" "given" ])
      then throw "licensure: acts.${name}: say in its handsOn what of the runtime closure of what it gives it hands on itself: closure, for all of it, or given, for only what it gives and what is ours"
      else {
        # What is walked from, and what is handed on or run.
        roots = if gives then checked.gives else uniquePackages ((runs.packages or [ ]) ++ lib.concatMap (system: system.packages) systems);
        closureRoots = if gives then checked.gives else map (system: system.toplevel) systems ++ (runs.packages or [ ]);
        delivery = if gives then "copies" else "service";
        handsOn = checked.handsOn or "closure";
        generated = map (system: "${system.generated}") systems;
        to = checked.to or (throw "licensure: acts.${name}: say in its to whom it hands that on to");
        extraRoots = checked.extraRoots or [ ];
        parts = checked.parts or { };
        nixosUsable = lib.concatMap (system: system.usable) systems;
        # What the systems it runs are evaluated with, where what a package
        # splices into itself may have to be found.
        nixpkgses = map (system: system.pkgs) (runs.nixos or [ ]);
      })
    acts;

  nixosOf = import ./nixos.nix { inherit lib runCommand licensure; };

  inherit (import ./derivations.nix) keyOf nameOf sourceEntryOf;

  # Each once, by key.
  uniquePackages = packages: builtins.attrValues (builtins.listToAttrs (map (pkg: lib.nameValuePair (keyOf pkg) pkg) packages));
  # What any act gives or runs.
  given = uniquePackages (lib.concatMap (act: act.roots) (builtins.attrValues checkedActs));

  changes = import ./changes.nix { inherit lib runCommand licensure-records; };

  nixpkgsOwn = nixpkgsOwnOf nixpkgsRevision;

  walk = import ./walk.nix { inherit lib changes nixpkgsOwn; inherit (origins) sourceOf; } {
    packages = given;
    inherit isOurs usedByOverride;
    splices = knownSplices ([ pkgs ] ++ lib.concatMap (act: act.nixpkgses) (builtins.attrValues checkedActs));
    extraRoots = uniquePackages (lib.concatMap (act: act.extraRoots) (builtins.attrValues checkedActs))
      # What NixOS's own derivations can run is walked so that what a system
      # holds of it is found, but none of it is taken to be run.
      ++ uniquePackages (lib.concatMap (act: act.nixosUsable) (builtins.attrValues checkedActs));
    # nixpkgs' glibc loads libidn2 by its store path, which no metadata leads
    # to, so everything that links against glibc has it, and what it links
    # against, in its runtime closure.
    closureRoots = [ libidn2 libunistring ];
  };

  # Every entry of a part, in parts and in the parts of each act.
  everyEntry = [ parts ] ++ map (act: act.parts) (builtins.attrValues checkedActs);

  # licensure does not ask Cargo about a Rust package whose entry, in any
  # act, says the user accounts for its crates some other way, so that one it
  # cannot ask Cargo about does not fail the build.
  # An act whose own entry does not say so is then told the package is
  # opaque, as though no entry said so.
  accountedFor = pkg: builtins.any (entries: (entries.${nameOf pkg} or { }) ? opaque) everyEntry;
  rustPackages = builtins.filter (pkg: !(accountedFor pkg)) walk.rust;
  cargoMetadataOf = import ./cargo-metadata.nix { inherit lib licensure-records; };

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

  # GHC's package database and the source of each of its boot libraries,
  # laid out so that licensure reads each like any other Haskell library, as
  # licensure-records boot describes.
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
  # [check:ref PolicySettings]
  policySettings = [
    "publishesBuildScripts"
    "imposesFurtherRestrictions"
    "isBoundByConflictingObligations"
    "showsRuntimeNotices"
    "isCompiledByGplCompatibleSoftware"
    "offersChangesUnderPartLicenses"
    "distributesParserGenerator"
    "permitsModifyingOurs"
    "permitsRedistributingOurSource"
    "givesObjectFiles"
    "acknowledgesInAdvertising"
    "acknowledgesInMaterials"
    "endorsesWithReservedNames"
    "givesInstallationInformation"
    "labelsModifiedAsOriginal"
    "sellsPartsAlone"
  ];
  manifestJSON = builtins.toJSON {
    audiences = checkedAudiences;
    policy = only "policy" (policySettings ++ [ "licenseTerms" ]) policy;
    inherit parts extraParts copyrightHeld systemLibraries;
    acts = builtins.mapAttrs
      (_: act: {
        roots = map keyOf act.roots;
        inherit (act) to delivery parts handsOn;
        found = walk.foundKeysOf (act.roots ++ act.extraRoots);
        extraRoots = map keyOf act.extraRoots;
        closure = "${closureInfo { rootPaths = act.closureRoots; }}/store-paths";
        inherit (act) generated;
      })
      checkedActs;
    known = knownParts;
    inherit knownLicenseTerms;
    inherit (walk) packages toolsOnly;
    opaque = walk.opaque ++ map keyOf (builtins.filter accountedFor walk.rust);
    cargoMetadata = map (pkg: { key = keyOf pkg; file = "${cargoMetadataOf pkg}/metadata.json"; }) rustPackages;
    ourPaths = map (path: "${path}") ourPaths;
    haskellUnits = map (pkg: { key = keyOf pkg; file = "${haskellUnitsOf pkg}"; }) walk.haskell;
    ghcs = map (compiler: { key = keyOf compiler.pkg; boot = "${bootOf compiler}"; inherit (compiler) handsOn sources; nixpkgs = nixpkgsOwn compiler.pkg; }) walk.compilers;
  };

  closure = closureInfo { rootPaths = given; };

  # What the first stage needs of what each output of every package that can
  # be a part holds, by store path, each scanned by a derivation that depends
  # only on that output and the tools that scan it, so that every run and act
  # shares it.
  # The first stage scans the rest of the runtime closure itself.
  # [check:ref ScanCommand]
  scans = builtins.listToAttrs (map
    (output:
      let
        path = builtins.unsafeDiscardStringContext output.outPath;
      in
      lib.nameValuePair path (runCommand "${builtins.substring 33 (-1) (baseNameOf path)}-scan" { nativeBuildInputs = [ licensure-store binutils ]; } ''
        licensure-store scan --store-path ${output} --out-dir "$out"
      ''))
    walk.packageOutputs);

  # The parts that an override says are used, which a tool can be, such as a
  # compiler whose runtime is compiled in.
  # One counts where any entry of the user's for it, or licensure's, says so.
  # licensure takes its use from licensure's entry wherever the user's entry
  # does not give one for its version, so neither entry alone decides.
  usedByOverride =
    let
      usedIn = entries: builtins.attrNames (lib.filterAttrs (_: part: (part.use.is or "none") != "none") entries);
    in
    lib.unique (lib.concatMap usedIn ([ knownParts ] ++ everyEntry));

  # The sources both stages read, each unpacked by a derivation of its own:
  # that of every Haskell package in whole, because what it compiles is found
  # throughout, and only the top-level files of the rest that can be parts,
  # because that is where license files are and some sources are large.
  # Which packages are parts only the runtime closure tells, after the walk,
  # so every package that the walk says can be one is unpacked.
  # A package found only as a tool fails the build if it is in the runtime
  # closure, so its source is not needed.
  unpackedSources =
    let
      toolOnly = builtins.listToAttrs (map (key: lib.nameValuePair key null) walk.toolsOnly);
      withSource = builtins.filter (package: package.src != null && !(toolOnly ? ${package.key})) walk.packages;
      depthsOf = whole: packages: builtins.listToAttrs (map
        (package: lib.nameValuePair (builtins.unsafeDiscardStringContext package.src) { inherit (package) src; inherit whole; })
        packages);
    in
    builtins.mapAttrs (_: unpack.unpackedOf)
      (depthsOf false withSource
        // depthsOf true (builtins.filter (package: package.kind == "haskell") withSource));
  unpack = import ./unpack.nix { inherit lib runCommand zstd lzip unzip licensure-store; };
  # [check:ref SourcesLayout]
  sources = linkFarm "licensure-sources" (lib.mapAttrs' (src: unpacked: lib.nameValuePair (sourceEntryOf src) unpacked) unpackedSources);
in
runCommand "obligations.json"
{
  nativeBuildInputs = [ licensure binutils ];
  # Each is passed as a file, because an environment variable holds at most
  # 128 KiB, which the manifest and the scans of the parts of a closure as
  # large as a web service's outgrow.
  passAsFile = [ "manifest" "scanFiles" ];
  inherit manifest;
  scanFiles = lib.concatMapStrings (scan: "${scan}\n") (builtins.attrValues scans);
  passthru = { inherit sources unpackedSources scans closure; inherit (walk) packages; };
} ''
  licensure obligations \
    --manifest-file "$manifestPath" \
    --closure-file ${closure}/store-paths \
    --scans-file "$scanFilesPath" \
    --sources-dir ${sources} \
    --out-file "$out"
''
