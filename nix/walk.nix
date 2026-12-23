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
# A package built with rustc is recorded as linking against the rustc that
# holds Rust's standard library too, because rustc links that statically into
# everything it builds.
# GHC is the exception: it is not recorded as building a Haskell package.
# What it puts into one is its boot libraries, which licensure finds from
# GHC's package database.
# What GHC hands on is recorded as linked against, because the boot libraries
# a program links bring it in.
# Which Haskell libraries a Haskell package links against and hands on,
# licensure takes from their package databases instead, which say what GHC
# links, rather than from what nixpkgs hands on.
#
# Packages that can be in the runtime closure are found from the given ones,
# extraRoots and closureRoots, through what they link against, what licensure
# knows they splice into themselves by store path, and what builds them; a
# tool is not followed into what builds it in turn.
# A store path that ends up in the runtime closure some other way, such as one
# spliced into a script, is not found here, so the check fails on it until
# the user accounts for it, such as by adding its package to the extraRoots
# of the act that gives it.
{ lib, changes, sourceOf, nixpkgsOwn }:
{ packages, extraRoots, closureRoots, isOurs, usedByOverride, splices }:
let
  derivationsIn = list: builtins.filter lib.isDerivation (lib.flatten list);
  inherit (import ./derivations.nix) keyOf nameOf unpacksSource;
  linksAgainst = pkg: derivationsIn [ (pkg.buildInputs or [ ]) (pkg.propagatedBuildInputs or [ ]) ];
  propagates = pkg: derivationsIn [ (pkg.propagatedBuildInputs or [ ]) ];
  # What a package splices into itself by store path, by what licensure knows
  # of it, which none of its inputs leads to. [ref:Known]
  splicedBy = pkg: derivationsIn [ ((splices.${nameOf pkg} or (_: [ ])) pkg) ];
  isHaskellLibrary = pkg: pkg.isHaskellLibrary or false;
  # What a static build of what links against a package compiles in besides
  # it: its buildInputs, but for the Haskell libraries among those of a
  # Haskell library.
  # nixpkgs' Haskell builder propagates every Haskell library that the
  # package's library and executables depend on, so the Haskell libraries left
  # in its buildInputs are only those of its tests and benchmarks.
  # Rust's standard library compiles in no library of others, only code of
  # its own source, so the buildInputs of the rustc that holds it, which
  # rustc itself links against, are none of it.
  compiledInWith = pkg:
    if isRustStd pkg then [ ]
    else
      builtins.filter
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
  toolsOf = pkg: builtins.filter (tool: !(isCompilerOf pkg tool)) (derivationsIn [ (pkg.nativeBuildInputs or [ ]) ]);
  # What the tools that build a package put into what they build, and the
  # libraries its compiler links into everything it builds, which end up in
  # the runtime closure of nearly every program, such as libc.
  runtimeOf = pkg:
    let
      cc = pkg.stdenv.cc or null;
    in
    lib.concatMap handedOn (toolsOf pkg)
    ++ derivationsIn [ (cc.cc or null) (cc.libc or null) (cc.libc.libgcc or null) ];
  builtWith = pkg: toolsOf pkg ++ runtimeOf pkg;
  bootLinksAgainst = pkg: if isHaskell pkg then handedOn (compilerOf pkg) else [ ];
  # What may have compiled a package's code, by which licensure tells whether
  # all of what is distributed is compiled by GPL-compatible software, as
  # GCC's runtime library exception asks, each by its name and licenses: its
  # C compiler, its GHC and its rustcs, and apart from those every other tool
  # its build is given, any of which may compile, as no walk can see which did.
  compilersOf = pkg: derivationsIn [ ((pkg.stdenv.cc or null).cc or null) ] ++ lib.optional (isHaskell pkg) (compilerOf pkg) ++ rustStdOf pkg;
  toolsOfBuild = pkg:
    let
      compilers = map keyOf (compilersOf pkg);
    in
    builtins.filter (tool: !(builtins.elem (keyOf tool) compilers)) (lib.unique (derivationsIn [ (pkg.nativeBuildInputs or [ ]) (pkg.depsBuildBuild or [ ]) ]));
  # A tool that nixpkgs' own expression makes from nothing but files of
  # nixpkgs, such as a setup hook, is nixpkgs' own code, under its MIT
  # license, which nothing else states.
  builderOf = tool: {
    name = nameOf tool;
    licenses =
      if licensesOf tool == [ ] && ownKeys ? ${keyOf tool} && builtins.all (src: (sourceOf src).origin ? nixpkgs) (srcsOf tool)
      then [ "MIT" ]
      else licensesOf tool;
  };
  # What nixpkgs says a package is built from.
  builtFromOf = pkg:
    let
      types = pkg.meta.sourceProvenance or null;
    in
    if types == null then "unstated"
    else if builtins.all (type: type.isSource or false) types then "source"
    else "binary";
  # The rustcs among what builds a package, by the name nixpkgs gives rustc
  # and its wrapper alike, each as the rustc that holds Rust's standard
  # library, because nixpkgs' wrapper holds only a script that runs it.
  # rustc links the standard library, from rlibs in its own outputs,
  # statically into what it builds unless that opts out of it, so a package
  # built with one is taken to have it compiled in.
  rustStdOf = pkg: map
    (rustc: rustc.unwrapped or rustc)
    (builtins.filter (tool: nameOf tool == "rustc") (derivationsIn [ (pkg.nativeBuildInputs or [ ]) ]));
  isRustStd = pkg: builtins.elem (keyOf pkg) rustStdKeys;

  item = kind: pkg: { key = "${kind}:${keyOf pkg}"; inherit kind pkg; };
  # Every package that the given ones, or what they ship, can be built from:
  # as code, whose code can be shipped; as a library that a tool links
  # against, which a tool in the runtime closure can have compiled in; as
  # the runtime of a tool; as the rustc that holds the standard library
  # compiled into code, of which nothing else is compiled in; or as a tool,
  # which only builds it.
  foundFrom = roots: builtins.genericClosure {
    startSet = map (item "code") (roots ++ closureRoots);
    operator = it:
      if it.kind == "code"
      then
        map (item "code") (linksAgainst it.pkg ++ splicedBy it.pkg ++ bootLinksAgainst it.pkg)
        ++ map (item "rustStd") (rustStdOf it.pkg)
        ++ map (item "tool") (toolsOf it.pkg)
        ++ map (item "runtime") (runtimeOf it.pkg)
      else if it.kind == "rustStd" then [ ]
      else map (item "library") (linksAgainst it.pkg ++ splicedBy it.pkg);
  };
  found = foundFrom (packages ++ extraRoots);
  rustStdKeys = map (it: keyOf it.pkg) (builtins.filter (it: it.kind == "rustStd") found);
  # Each package once, as the kind it is found as that ranks first, from code
  # to tool, which sorts first for listToAttrs to keep.
  kindOrder = { code = 0; runtime = 1; library = 2; rustStd = 3; tool = 4; };
  byKey = builtins.listToAttrs (map (it: lib.nameValuePair (keyOf it.pkg) it) (builtins.sort (a: b: kindOrder.${a.kind} < kindOrder.${b.kind}) found));
  # The derivations among what the walk finds that nixpkgs' own expressions
  # make: each nixpkgsOwn finds, and what any of those is built from, as its
  # derivation fixes that, which only the edges of the walk that are inputs
  # of a derivation lead to.
  ownKeys = builtins.listToAttrs (map (it: lib.nameValuePair it.key true) (builtins.genericClosure {
    startSet = map (it: { key = keyOf it.pkg; inherit (it) pkg; }) (builtins.filter (it: nixpkgsOwn it.pkg) (builtins.attrValues byKey));
    operator = it: map (pkg: { key = keyOf pkg; inherit pkg; })
      (builtins.filter (pkg: byKey ? ${keyOf pkg}) (linksAgainst it.pkg ++ toolsOf it.pkg ++ runtimeOf it.pkg ++ bootLinksAgainst it.pkg ++ rustStdOf it.pkg));
  }));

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
    # A license nixpkgs gives as a string is an SPDX expression, as cabal2nix
    # writes one, which licensure parses.
    else if builtins.isString license then { spdx = license; }
    else licenseName license;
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
  # What it is built from, with a package that copies another one's outputs,
  # such as nixpkgs' libidn2 without bootstrap references, falling back to
  # what that one is built from.
  srcsOf = pkg:
    if pkg ? src && pkg.src != null then [ pkg.src ]
    else if pkg ? srcs && pkg.srcs != null then lib.toList pkg.srcs
    else if pkg ? out && pkg.out != pkg then srcsOf pkg.out
    else [ ];
  # The files it is built with besides its src and patches, which its
  # derivation names as paths, such as the Nix expressions that nixpkgs'
  # nix-info refers to from its output.
  # They are part of its source, and come along where its outputs refer to
  # them.
  # The scripts of stdenv's builder and the setup hooks among what it is built
  # with are the build's, not its own.
  filesOf = pkg: lib.concatMap
    (value: builtins.filter builtins.isPath (lib.toList value))
    (builtins.attrValues (removeAttrs (pkg.drvAttrs or { }) ([ "src" "srcs" "patches" "args" "builder" ] ++ dependencyAttributes)));
  # The attributes in which stdenv takes what a package is built with.
  dependencyAttributes = [
    "nativeBuildInputs"
    "buildInputs"
    "propagatedNativeBuildInputs"
    "propagatedBuildInputs"
    "depsBuildBuild"
    "depsBuildBuildPropagated"
    "depsBuildTarget"
    "depsBuildTargetPropagated"
    "depsHostHost"
    "depsHostHostPropagated"
    "depsTargetTarget"
    "depsTargetTargetPropagated"
    "nativeCheckInputs"
    "checkInputs"
    "nativeInstallCheckInputs"
    "installCheckInputs"
  ];
  # Rust packages, of nixpkgs and of crane, whose vendored dependencies
  # licensure reads from Cargo.
  isRust = pkg: pkg ? cargoDeps || pkg ? cargoVendorDir;
  # Dependencies vendored in one fixed-output derivation, without their
  # licenses, which no walk of nixpkgs can see into: those of Go, Node, Java,
  # PHP, Dart and .NET packages.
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
  # Only a package whose source stdenv unpacks can run its unpack and patch
  # phases alone. [ref:UnpacksSource]
  changesRecordsOf = pkg:
    lib.optional (unpacksSource pkg) "${changes.changesOf pkg}"
    ++ lib.optionals (changes.hasSource pkg) (map (output: "${changes.lateChangesOf pkg output}") (pkg.outputs or [ "out" ]));
  # Whether a package found can be a part by what the walk tells: as code, as
  # a library that a tool links against, which a tool in the runtime closure
  # can have compiled in or hold, as the runtime of a tool, as the rustc that
  # holds the standard library compiled into code, or where an override says
  # it is used.
  # Only those get the records of their changes, so that a tool that only
  # builds code, such as cmake, is not unpacked again.
  # A tool whose store path ends up in the runtime closure some other way
  # would count as unchanged without those, so licensure is told which
  # packages are found only so, and fails on any whose outputs are in the
  # runtime closure until the act walks it as code from its extraRoots.
  canBePart = it: builtins.elem it.kind [ "code" "library" "runtime" "rustStd" ] || builtins.elem (nameOf it.pkg) usedByOverride;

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
      sources = map sourceOf (srcsOf pkg ++ lib.toList (pkg.patches or [ ]) ++ filesOf pkg);
      # How stdenv changes its source before building it, which some licenses
      # ask to be made known. [ref:Changes]
      changes = lib.optionals (canBePart it) (changesRecordsOf pkg);
      outputs = map
        (output: { name = output; path = builtins.unsafeDiscardStringContext pkg.${output}.outPath; })
        (pkg.outputs or [ "out" ]);
      linksAgainst = map keyOf (linksAgainst pkg ++ rustStdOf pkg);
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
      compilers = map builderOf (compilersOf pkg);
      tools = map builderOf (toolsOfBuild pkg);
      builtFrom = builtFromOf pkg;
      nixpkgs = ownKeys ? ${keyOf pkg};
    };
  code = builtins.filter (it: it.kind == "code") (builtins.attrValues byKey);
in
{
  packages = map packageOf (builtins.attrValues byKey);
  # The keys of the packages found from some roots, such as what one act gives
  # and its extra roots, as though they were all that is distributed.
  foundKeysOf = roots: builtins.attrNames (builtins.listToAttrs (map (it: lib.nameValuePair (keyOf it.pkg) null) (foundFrom roots)));
  # The keys of the packages whose dependencies are vendored where no walk can
  # see, rather than their names, which a package of another kind may share.
  opaque = map (it: keyOf it.pkg) (builtins.filter (it: isOpaque it.pkg) (builtins.attrValues byKey));
  # The keys of the packages that cannot be parts by what the walk tells, so
  # have no records of their changes.
  # [check:ref ManifestFormat]
  toolsOnly = map (it: keyOf it.pkg) (builtins.filter (it: !(canBePart it)) (builtins.attrValues byKey));
  # The Rust packages that can be parts, whose crates are compiled into them,
  # those of others as much as those that are distributed or ours, because a
  # program of others in the runtime closure ships its crates too.
  rust = map (it: it.pkg) (builtins.filter (it: isRust it.pkg && canBePart it) (builtins.attrValues byKey));
  # The Haskell packages that are distributed or ours.
  # For each, Cabal says which boot libraries its components link, which
  # works for executables too, unlike the package database of an output,
  # which only a library has.
  haskell = map (it: it.pkg) (builtins.filter (it: isHaskell it.pkg && (isDistributed ? ${keyOf it.pkg} || isOurs (nameOf it.pkg))) code);
  # The GHCs that build Haskell code that can be shipped, with what each
  # hands on to what it builds, by key, and what each is built from.
  compilers = map
    (compiler: {
      pkg = compiler;
      handsOn = map keyOf (handedOn compiler);
      sources = map sourceOf (srcsOf compiler ++ lib.toList (compiler.patches or [ ]));
      changes = changesRecordsOf compiler;
    })
    (builtins.attrValues (builtins.listToAttrs (map (it: lib.nameValuePair (keyOf (compilerOf it.pkg)) (compilerOf it.pkg)) (builtins.filter (it: isHaskell it.pkg) code))));
  # Every output of every package that can be a part, built, each to be
  # scanned for what it holds, such as static archives.
  # A tool that only builds code is linked against by nothing, and the
  # outputs of one in the runtime closure are built anyway.
  packageOutputs = lib.concatMap
    (it: map (output: it.pkg.${output}) (it.pkg.outputs or [ "out" ]))
    (builtins.filter canBePart (builtins.attrValues byKey));
}
