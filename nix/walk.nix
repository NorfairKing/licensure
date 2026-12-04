# [tag:Walk] Every package the given ones are built with that can end up in
# what they distribute, with what nixpkgs says about its licence, by the
# conventions of nixpkgs alone.
#
# What they link against: their buildInputs and propagatedBuildInputs, and
# from there only propagatedBuildInputs, which is what nixpkgs hands on to
# whatever links against a package.
#
# What they are built with directly, so that licensure must know how each is
# used: the packages themselves and what they link against, the buildInputs of
# that, which a static build compiles in, their compiler's runtime libraries
# and libc, what builds them (their nativeBuildInputs), and what those hand on
# to whatever they build (their depsTargetTarget and
# depsTargetTargetPropagated, such as the runtime libraries GHC links into
# every program), together with extraRoots.
#
# What can be in their runtime closure: everything reached from those through
# buildInputs and propagatedBuildInputs.
# A store path that ends up in the runtime closure some other way, such as one
# spliced into a script, is not found here, so the check fails on it until it
# is added to extraRoots.
{ lib }:
{ packages, extraRoots, isOurs }:
let
  derivationsIn = list: builtins.filter (dep: dep != null && lib.isDerivation dep) (lib.flatten list);
  keyOf = pkg: builtins.unsafeDiscardStringContext pkg.drvPath;
  item = pkg: { key = keyOf pkg; inherit pkg; };
  linksAgainst = pkg: derivationsIn [ (pkg.buildInputs or [ ]) (pkg.propagatedBuildInputs or [ ]) ];
  toolchainOf = pkg:
    let cc = pkg.stdenv.cc or null;
    in derivationsIn [ (cc.cc or null) (cc.libc or null) (cc.libc.libgcc or null) ];
  builtWith = pkg: derivationsIn [ (pkg.nativeBuildInputs or [ ]) ];
  handedOnBy = tool: derivationsIn [ (tool.depsTargetTarget or [ ]) (tool.depsTargetTargetPropagated or [ ]) ];
  setOf = pkgs: builtins.listToAttrs (map (pkg: lib.nameValuePair (keyOf pkg) true) pkgs);

  linkedIn = map (it: it.pkg) (builtins.genericClosure {
    startSet = map item (lib.concatMap linksAgainst packages);
    operator = it: map item (derivationsIn [ (it.pkg.propagatedBuildInputs or [ ]) ]);
  });
  builtFrom = packages ++ linkedIn;
  isHaskellLibrary = pkg: pkg.isHaskellLibrary or false;
  # What a static build of what links against a package compiles in besides
  # it: its buildInputs, but for the Haskell libraries among those of a
  # Haskell library.
  # nixpkgs' Haskell builder propagates every Haskell library that the
  # library itself depends on, so those are only of its tests and benchmarks.
  compiledInWith = pkg: builtins.filter
    (dep: !(isHaskellLibrary pkg && isHaskellLibrary dep))
    (derivationsIn [ (pkg.buildInputs or [ ]) ]);
  direct = packages ++ extraRoots ++ linkedIn
    ++ lib.concatMap compiledInWith linkedIn
    ++ lib.concatMap toolchainOf builtFrom
    ++ lib.concatMap builtWith builtFrom
    ++ lib.concatMap handedOnBy (lib.concatMap builtWith builtFrom);
  isLinkedIn = setOf linkedIn;
  isDistributed = setOf packages;
  isDirect = setOf direct;

  found = builtins.genericClosure {
    startSet = map item direct;
    operator = it: map item (linksAgainst it.pkg);
  };

  # A licence as an SPDX expression, for the compound ones nixpkgs builds with
  # its OR, AND and WITH.
  licenseName = license:
    if builtins.isString license then license
    else if (license.licenseType or null) == "compound"
    then "(" + lib.concatMapStringsSep " ${license.operator} " licenseName license.licenses + ")"
    else if (license.licenseType or null) == "exception"
    then "${licenseName license.license} WITH ${licenseName license.exception}"
    else license.spdxId or license.shortName or (toString license);
  # Whether everything a licence is made of is free, even where a compound
  # one leaves a choice.
  # One that is only a string, or that does not say, is not known to be.
  isFree = license:
    if builtins.isString license then false
    else if (license.licenseType or null) == "compound"
    then builtins.all isFree license.licenses
    else if (license.licenseType or null) == "exception"
    then isFree license.license
    else license.free or false;
  # What it is built from, with a package that copies another one's outputs,
  # such as nixpkgs' libidn2 without bootstrap references, falling back to
  # what that one is built from.
  srcsOf = pkg:
    if pkg ? src && pkg.src != null then [ pkg.src ]
    else if pkg ? srcs && pkg.srcs != null then lib.toList pkg.srcs
    else if pkg ? out && pkg.out != pkg then srcsOf pkg.out
    else [ ];
  # Dependencies vendored in one fixed-output derivation, without their
  # licences, which no walk of nixpkgs can see into: those of Rust, Go, Node,
  # Java, PHP, Dart and .NET packages.
  isOpaque = pkg: builtins.any (attr: pkg ? ${attr}) [
    "cargoDeps"
    "goModules"
    "npmDeps"
    "pnpmDeps"
    "yarnOfflineCache"
    "offlineCache"
    "mitmCache"
    "mvnHash"
    "composerRepository"
    "composerVendor"
    "pubspecLock"
    "nugetDeps"
  ];
  nameOf = pkg: pkg.pname or (builtins.parseDrvName pkg.name).name;

  # [check:ref ManifestFormat]
  packageOf = it:
    let
      inherit (it) pkg;
      parsed = builtins.parseDrvName pkg.name;
      name = nameOf pkg;
      srcs = map (src: "${src}") (srcsOf pkg);
    in
    {
      inherit name;
      version = pkg.version or parsed.version;
      licenses = map
        (license: { name = licenseName license; free = isFree license; })
        (lib.toList (pkg.meta.license or [ ]));
      src = if srcs == [ ] then null else builtins.head srcs;
      # Its corresponding source, as the GPL calls it: everything it is built
      # from, with the patches nixpkgs applies.
      sources = srcs ++ map (patch: "${patch}") (lib.toList (pkg.patches or [ ]));
      outputs = map
        (output: { name = output; path = builtins.unsafeDiscardStringContext pkg.${output}.outPath; })
        (pkg.outputs or [ "out" ]);
      linkedIn = isLinkedIn ? ${it.key};
      ours = isOurs name;
      distributed = isDistributed ? ${it.key};
      haskell = pkg.isHaskellLibrary or false;
      direct = isDirect ? ${it.key};
    };
in
{
  packages = map packageOf found;
  opaque = lib.unique (map (it: nameOf it.pkg) (builtins.filter (it: isOpaque it.pkg) found));
}
