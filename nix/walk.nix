# [tag:Walk] Every package that the given ones, or what they ship, can be
# built from, with what nixpkgs says about its licence, and how each is built
# from others, by the conventions of nixpkgs alone.
#
# Which of them are compiled in, and which what is shipped is built with
# directly, licensure decides once it knows the runtime closure, because the
# code of every package in it is shipped, and with it what is compiled into
# that.
# So this only records, for each package, what it links against (its
# buildInputs and propagatedBuildInputs), what of that it hands on to whatever
# links against it (its propagatedBuildInputs), what a static build of what
# links against it compiles in besides it, and what builds it: its
# nativeBuildInputs, what those hand on to whatever they build (their
# depsTargetTarget and depsTargetTargetPropagated), and its compiler's runtime
# libraries and libc.
# GHC is the exception for a Haskell package: what it puts into one is its
# boot libraries, which licensure finds from GHC's package database with what
# they link against of what GHC hands on, because only those a program links
# bring that in.
#
# Packages that can be in the runtime closure are found from the given ones,
# extraRoots and closureRoots, through what they link against and what builds
# them; a tool is not followed into what builds it in turn.
# A store path that ends up in the runtime closure some other way, such as one
# spliced into a script, is not found here, so the check fails on it until it
# is added to extraRoots.
{ lib }:
{ packages, extraRoots, closureRoots, isOurs }:
let
  derivationsIn = list: builtins.filter (dep: dep != null && lib.isDerivation dep) (lib.flatten list);
  keyOf = pkg: builtins.unsafeDiscardStringContext pkg.drvPath;
  linksAgainst = pkg: derivationsIn [ (pkg.buildInputs or [ ]) (pkg.propagatedBuildInputs or [ ]) ];
  propagates = pkg: derivationsIn [ (pkg.propagatedBuildInputs or [ ]) ];
  isHaskellLibrary = pkg: pkg.isHaskellLibrary or false;
  # What a static build of what links against a package compiles in besides
  # it: its buildInputs, but for the Haskell libraries among those of a
  # Haskell library.
  # nixpkgs' Haskell builder propagates every Haskell library that the
  # library itself depends on, so those are only of its tests and benchmarks.
  compiledInWith = pkg: builtins.filter
    (dep: !(isHaskellLibrary pkg && isHaskellLibrary dep))
    (derivationsIn [ (pkg.buildInputs or [ ]) ]);
  handedOn = tool: derivationsIn [ (tool.depsTargetTarget or [ ]) (tool.depsTargetTargetPropagated or [ ]) ];
  # The GHC that nixpkgs' Haskell builder builds a package with, if it does:
  # by the phase that builder alone has, and the GHC among what builds it,
  # rather than its passthru, which a flake can replace.
  compilerOf = pkg:
    if pkg ? setupCompilerEnvironmentPhase
    then lib.findFirst (tool: tool ? haskellCompilerName) null (derivationsIn [ (pkg.nativeBuildInputs or [ ]) ])
    else null;
  isHaskell = pkg: compilerOf pkg != null;
  isCompilerOf = pkg: tool: isHaskell pkg && keyOf tool == keyOf (compilerOf pkg);
  builtWith = pkg:
    let
      cc = pkg.stdenv.cc or null;
      native = derivationsIn [ (pkg.nativeBuildInputs or [ ]) ];
      tools = builtins.filter (tool: !(isCompilerOf pkg tool)) native;
    in
    tools ++ lib.concatMap handedOn tools
    ++ derivationsIn [ (cc.cc or null) (cc.libc or null) (cc.libc.libgcc or null) ];
  bootLinksAgainst = pkg: if isHaskell pkg then handedOn (compilerOf pkg) else [ ];

  # Code, whose code can be shipped, and tools, which only build it.
  item = kind: pkg: { key = "${kind}:${keyOf pkg}"; inherit kind pkg; };
  found = builtins.genericClosure {
    startSet = map (item "code") (packages ++ extraRoots ++ closureRoots);
    operator = it:
      if it.kind == "code"
      then map (item "code") (linksAgainst it.pkg ++ bootLinksAgainst it.pkg) ++ map (item "tool") (builtWith it.pkg)
      else map (item "tool") (linksAgainst it.pkg);
  };
  # Each package once, as code where it is found as both, which sorts first
  # for listToAttrs to keep.
  byKey = builtins.listToAttrs (map (it: lib.nameValuePair (keyOf it.pkg) it) (builtins.sort (a: b: a.kind < b.kind) found));
  isDistributed = builtins.listToAttrs (map (pkg: lib.nameValuePair (keyOf pkg) true) packages);

  # A licence by its SPDX identifier, with nixpkgs' WITH and + spelled as
  # SPDX spells them.
  licenseName = license:
    if builtins.isString license then license
    else if (license.licenseType or null) == "exception"
    then "${licenseName license.license} WITH ${licenseName license.exception}"
    else if (license.licenseType or null) == "plus"
    then "${licenseName license.license}+"
    else license.spdxId or license.shortName or (toString license);
  # A licence as an expression, for the compound ones nixpkgs builds with its
  # OR and AND, of which licensure chooses where there is a choice.
  # [check:ref ManifestFormat]
  licenseExpression = license:
    if (license.licenseType or null) == "compound"
    then
      (if builtins.length license.licenses == 1
      then licenseExpression (builtins.head license.licenses)
      else { ${lib.toLower license.operator} = map licenseExpression license.licenses; })
    else { name = licenseName license; free = isFree license; };
  # The terms of Perl itself, under which most Perl distributions are
  # released, let the recipient choose the Artistic License 1.0 or the GPL
  # 1.0 or later, but nixpkgs lists them as if both applied.
  perlTerms = map licenseName (with lib.licenses; [ artistic1 gpl1Plus ]);
  licensesOf = pkg:
    let
      licenses = lib.toList (pkg.meta.license or [ ]);
    in
    if map licenseName licenses == perlTerms
    then [{ or = map licenseExpression licenses; }]
    else map licenseExpression licenses;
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
  # licences, which no walk of nixpkgs can see into: those of Go, Node, Java,
  # PHP, Dart and .NET packages.
  # Those of Rust packages, of nixpkgs and of crane, licensure reads from
  # Cargo instead.
  isRust = pkg: pkg ? cargoDeps || pkg ? cargoVendorDir;
  isOpaque = pkg: builtins.any (attr: pkg ? ${attr}) [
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
      key = keyOf pkg;
      inherit name;
      version = pkg.version or parsed.version;
      licenses = licensesOf pkg;
      src = if srcs == [ ] then null else builtins.head srcs;
      # Its corresponding source, as the GPL calls it: everything it is built
      # from, with the patches nixpkgs applies.
      sources = srcs ++ map (patch: "${patch}") (lib.toList (pkg.patches or [ ]));
      # Whether it is patched, which some licenses ask to be made known.
      modified = lib.toList (pkg.patches or [ ]) ++ lib.toList (pkg.cargoPatches or [ ]) != [ ];
      outputs = map
        (output: { name = output; path = builtins.unsafeDiscardStringContext pkg.${output}.outPath; })
        (pkg.outputs or [ "out" ]);
      linksAgainst = map keyOf (linksAgainst pkg);
      propagates = map keyOf (propagates pkg);
      compiledInWith = map keyOf (compiledInWith pkg);
      builtWith = map keyOf (if it.kind == "code" then builtWith pkg else [ ]);
      ours = isOurs name;
      distributed = isDistributed ? ${keyOf pkg};
      # Any package that nixpkgs' Haskell builder builds has a cabal file that
      # says what it compiles besides Haskell, an executable as much as a
      # library.
      kind = if isHaskellLibrary pkg || isHaskell pkg then "haskell" else "nix";
      compiler = if isHaskell pkg then keyOf (compilerOf pkg) else null;
    };
  code = builtins.filter (it: it.kind == "code") (builtins.attrValues byKey);
in
{
  packages = map packageOf (builtins.attrValues byKey);
  opaque = lib.unique (map (it: nameOf it.pkg) (builtins.filter (it: isOpaque it.pkg) (builtins.attrValues byKey)));
  # The keys of the packages found as code, whose code can be shipped, rather
  # than as tools alone.
  codeKeys = map (it: keyOf it.pkg) code;
  # The Rust packages that are distributed or ours, whose crates are compiled
  # into what is distributed; those of others are handed on as nixpkgs builds
  # them.
  rust = map (it: it.pkg) (builtins.filter (it: isRust it.pkg && (isDistributed ? ${keyOf it.pkg} || isOurs (nameOf it.pkg))) code);
  # The Haskell packages that are distributed or ours, whose boot libraries
  # Cabal says which of their components link, rather than the package
  # databases of their outputs, which only libraries have.
  haskell = map (it: it.pkg) (builtins.filter (it: isHaskell it.pkg && (isDistributed ? ${keyOf it.pkg} || isOurs (nameOf it.pkg))) code);
  # The GHCs that build Haskell code that can be shipped, with what each
  # hands on to what it builds, by key, and what each is built from.
  compilers = map
    (compiler: {
      pkg = compiler;
      handsOn = map keyOf (handedOn compiler);
      sources = map (src: "${src}") (srcsOf compiler) ++ map (patch: "${patch}") (lib.toList (compiler.patches or [ ]));
      modified = lib.toList (compiler.patches or [ ]) != [ ];
    })
    (builtins.attrValues (builtins.listToAttrs (map (it: lib.nameValuePair (keyOf (compilerOf it.pkg)) (compilerOf it.pkg)) (builtins.filter (it: isHaskell it.pkg) code))));
  # Every output of what is distributed and of what is ours, whose programs
  # and libraries are what the dynamic loader loads anything into that is
  # held to what is accepted for what is loaded.
  distributedOutputs = lib.concatMap
    (it: map (output: builtins.unsafeDiscardStringContext it.pkg.${output}.outPath) (it.pkg.outputs or [ "out" ]))
    (builtins.filter (it: isDistributed ? ${keyOf it.pkg} || isOurs (nameOf it.pkg)) (builtins.attrValues byKey));
  # Every output of every package found, built, to look in for static
  # archives, because one found only as a dependency of a tool can still be
  # linked against.
  packageOutputs = lib.concatMap (it: map (output: it.pkg.${output}) (it.pkg.outputs or [ "out" ])) (builtins.attrValues byKey);
}
