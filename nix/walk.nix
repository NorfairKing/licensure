# [tag:Walk] Every package the given ones are built with that can end up in
# what they distribute, with what nixpkgs says about its licence, by the
# conventions of nixpkgs alone.
#
# What they link against: their buildInputs and propagatedBuildInputs, and
# from there only propagatedBuildInputs, which is what nixpkgs hands on to
# whatever links against a package.
#
# What can be in their runtime closure: everything reached through buildInputs
# and propagatedBuildInputs from them, from extraRoots, from their compiler's
# runtime libraries and libc, from what builds them (their nativeBuildInputs),
# and from what those hand on to whatever they build (their depsTargetTarget
# and depsTargetTargetPropagated, such as the runtime libraries GHC links into
# every program).
# A store path that ends up in the runtime closure some other way, such as one
# spliced into a script, is not found here, so the check fails on it until it
# is added to extraRoots.
{ lib }:
{ packages, extraRoots, isOurs }:
let
  derivationsIn = list: builtins.filter (dep: dep != null && lib.isDerivation dep) (lib.flatten list);
  item = pkg: { key = builtins.unsafeDiscardStringContext pkg.drvPath; inherit pkg; };
  linksAgainst = pkg: derivationsIn [ (pkg.buildInputs or [ ]) (pkg.propagatedBuildInputs or [ ]) ];
  toolchainOf = pkg:
    let cc = pkg.stdenv.cc or null;
    in derivationsIn [ (cc.cc or null) (cc.libc or null) (cc.libc.libgcc or null) ];
  builtWith = pkg: derivationsIn [ (pkg.nativeBuildInputs or [ ]) ];
  handedOnBy = tool: derivationsIn [ (tool.depsTargetTarget or [ ]) (tool.depsTargetTargetPropagated or [ ]) ];

  linkedIn = builtins.genericClosure {
    startSet = map item (lib.concatMap linksAgainst packages);
    operator = it: map item (derivationsIn [ (it.pkg.propagatedBuildInputs or [ ]) ]);
  };
  isLinkedIn = builtins.listToAttrs (map (it: lib.nameValuePair it.key true) linkedIn);
  isDistributed = builtins.listToAttrs (map (pkg: lib.nameValuePair (builtins.unsafeDiscardStringContext pkg.drvPath) true) packages);

  found = builtins.genericClosure {
    startSet = map item (packages ++ extraRoots
      ++ lib.concatMap toolchainOf packages
      ++ lib.concatMap builtWith packages
      ++ lib.concatMap handedOnBy (lib.concatMap builtWith packages)
      ++ map (it: it.pkg) linkedIn);
    operator = it: map item (linksAgainst it.pkg);
  };

  # A licence as an SPDX expression, for the compound ones nixpkgs builds with
  # its OR, AND and WITH.
  licenseName = license:
    if (license.licenseType or null) == "compound"
    then "(" + lib.concatMapStringsSep " ${license.operator} " licenseName license.licenses + ")"
    else if (license.licenseType or null) == "exception"
    then "${licenseName license.license} WITH ${licenseName license.exception}"
    else license.spdxId or license.shortName or (toString license);
  # Whether everything a licence is made of is free, even where a compound
  # one leaves a choice.
  isFree = license:
    if (license.licenseType or null) == "compound"
    then builtins.all isFree license.licenses
    else if (license.licenseType or null) == "exception"
    then isFree license.license
    else license.free or true;
  # What it is built from, with a package that copies another one's outputs,
  # such as nixpkgs' libidn2 without bootstrap references, falling back to
  # what that one is built from.
  srcsOf = pkg:
    if pkg ? src && pkg.src != null then [ pkg.src ]
    else if pkg ? srcs && pkg.srcs != null then lib.toList pkg.srcs
    else if pkg ? out && pkg.out != pkg then srcsOf pkg.out
    else [ ];
  # Dependencies vendored in one fixed-output derivation, without their
  # licences, which no walk of nixpkgs can see into.
  isOpaque = pkg: builtins.any (attr: pkg ? ${attr}) [ "cargoDeps" "goModules" "npmDeps" "pnpmDeps" "yarnOfflineCache" ];

  # [check:ref ManifestFormat]
  packageOf = it:
    let
      inherit (it) pkg;
      parsed = builtins.parseDrvName pkg.name;
      name = pkg.pname or parsed.name;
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
      outputs = map (output: builtins.unsafeDiscardStringContext pkg.${output}.outPath) (pkg.outputs or [ "out" ]);
      linkedIn = isLinkedIn ? ${it.key};
      ours = isDistributed ? ${it.key} || isOurs name;
    };
in
{
  packages = map packageOf found;
  opaque = map (pkg: pkg.pname or (builtins.parseDrvName pkg.name).name)
    (builtins.filter isOpaque (packages ++ map (it: it.pkg) linkedIn));
}
