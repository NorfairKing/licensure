# What a NixOS system runs, as licensure walks it. [ref:Walk]
# Its configuration and what NixOS makes of its modules name the packages the
# system runs as values, which keep what nixpkgs says of each, or by store
# path inside strings, which keep the derivation they name, but not the
# package, so each of those is found again by its derivation, among the
# packages given, or among those of the nixpkgs the system is built with, by
# name, as nix/by-name.nix does.
# What NixOS makes of its modules has no source, and is NixOS's own.
# So is each derivation that only strings name, that no package of nixpkgs
# matches, and that neither unpacks a source of its own nor fetches anything;
# only its .drv file tells that, so licensure reads those at build time.
# What is neither fails, as anything in the runtime closure licensure cannot
# account for does.
{ lib, runCommand, licensure }:
{
  # A system as nixpkgs.lib.nixosSystem returns it.
  system
  # Packages that a system can hold although no package walked takes them as
  # an input, such as those that NixOS's generated derivations run, which only
  # those derivations' .drv files name: each by its attribute path in nixpkgs,
  # or as a function from the system to a list of them.
, nixosUses ? [ ]
  # Packages that strings of the system can name besides those of nixpkgs,
  # such as those of a flake it takes them from, found by their derivations.
, namedPackages ? [ ]
}:
let
  inherit (system) config pkgs;
  toplevel = config.system.build.toplevel;

  # The strings and the derivations a value holds, but for what fails to
  # evaluate, which is no part of what the system runs, and for what a
  # derivation holds, which is walked as it is reached.
  valuesOf = held:
    let
      tried = builtins.tryEval held;
      inherit (tried) value;
      none = { strings = [ ]; derivations = [ ]; };
      merged = results: {
        strings = lib.concatMap (result: result.strings) results;
        derivations = lib.concatMap (result: result.derivations) results;
      };
    in
    if !tried.success then none
    else if lib.isDerivation value then { strings = [ ]; derivations = [ value ]; }
    else if builtins.isString value then { strings = [ value ]; derivations = [ ]; }
    else if builtins.isList value then merged (map valuesOf value)
    else if builtins.isAttrs value then merged (map valuesOf (builtins.attrValues value))
    else none;

  # A package, rather than something NixOS makes of its modules: what stdenv
  # unpacks a source of its own of, or what fetches something, itself or as
  # what it is built with directly, or says what license it is under.
  # licensure decides the same from .drv files as it builds, but without
  # the license, which they do not record. [ref:MadeOfModules]
  # [ref:UnpacksSource]
  isPackage = drv:
    unpacksSource drv
    || drv ? outputHash
    || (drv.meta or { }) ? license
    || builtins.any (input: input ? outputHash) (valuesOf (drv.drvAttrs or { })).derivations;
  inherit (import ./derivations.nix) keyOf unpacksSource;
  outputsOf = drv: map (output: builtins.unsafeDiscardStringContext drv.${output}.outPath) (drv.outputs or [ "out" ]);

  # Of the configuration, what says what runs, and no more, as other options
  # hold values only the modules that read them may evaluate.
  servicesOf = services: lib.mapAttrsToList
    (_: service: {
      inherit (service) path;
      scripts = map (attr: service.${attr} or "") [ "script" "preStart" "postStart" "preStop" "postStop" "reload" ];
    })
    services;
  configured = valuesOf {
    inherit (config.environment) systemPackages;
    etc = lib.mapAttrsToList (_: file: [ (file.source or null) ]) config.environment.etc;
    inherit (config.systemd) packages;
    units = lib.mapAttrsToList (_: unit: unit.text or "") (config.systemd.units // config.systemd.user.units);
    services = servicesOf (config.systemd.services // config.systemd.user.services);
    wrappers = lib.mapAttrsToList (_: wrapper: wrapper.source) config.security.wrappers;
    # What the activation script runs, as each part of it says.
    activation = lib.mapAttrsToList (_: script: script.text or script) (config.system.activationScripts // config.system.userActivationScripts or { });
  };

  # Every derivation reached as a value, from the system and from its
  # configuration, through what NixOS makes of its modules, but not through
  # a package.
  reached = builtins.genericClosure {
    startSet = map (drv: { key = keyOf drv; inherit drv; }) ([ toplevel ] ++ configured.derivations);
    operator = item:
      if isPackage item.drv then [ ]
      else map (drv: { key = keyOf drv; inherit drv; }) (valuesOf (item.drv.drvAttrs or { })).derivations;
  };
  reachedPackages = builtins.filter isPackage (map (item: item.drv) reached);
  made = builtins.filter (drv: !(isPackage drv)) (map (item: item.drv) reached);
  strings = configured.strings ++ lib.concatMap (drv: (valuesOf (drv.drvAttrs or { })).strings) made;

  # The package a derivation is: one of namedPackages, or else one of
  # nixpkgs, if it is that very derivation.
  given = builtins.listToAttrs (map (drv: lib.nameValuePair (keyOf drv) drv) namedPackages);
  byName = import ./by-name.nix pkgs;
  fromNixpkgs = drvPath: if given ? ${drvPath} then [ given.${drvPath} ] else byName drvPath;

  reachedKeys = builtins.listToAttrs (map (item: lib.nameValuePair item.key null) reached);
  # The store paths named in strings, each once.
  inStrings = lib.unique (lib.concatMap (string: builtins.attrNames (builtins.getContext string)) strings);
  named = builtins.filter (drvPath: lib.hasSuffix ".drv" drvPath && !(reachedKeys ? ${drvPath})) inStrings;
  fromStrings = map (drvPath: { inherit drvPath; packages = fromNixpkgs drvPath; }) named;
  unfound = builtins.filter (found: found.packages == [ ]) fromStrings;
  # An attribute path names nothing in a nixpkgs that lacks it, or fails to
  # evaluate it, but a function that fails says why, which it must not hide.
  usable = lib.concatMap
    (use:
      let
        found = builtins.tryEval (lib.attrByPath (lib.splitString "." use) null pkgs);
      in
      if builtins.isFunction use then use system
      else if found.success && found.value != null then lib.toList found.value
      else [ ])
    nixosUses;
  packages = reachedPackages ++ lib.concatMap (found: found.packages) fromStrings;
  # Files of the source of NixOS, or of the configuration, named in strings.
  files = builtins.filter (path: !(lib.hasSuffix ".drv" path)) inStrings;
  # The .drv files of what NixOS made of its modules, and of the derivations
  # named only in strings that are not packages of nixpkgs, with context so a
  # build can read them.
  unread = map (drvPath: builtins.appendContext drvPath { ${drvPath} = { path = true; }; }) (map keyOf made ++ map (found: found.drvPath) unfound);
in
{
  inherit toplevel;
  # Each package once, by its derivation.
  packages = builtins.attrValues (builtins.listToAttrs (map (drv: lib.nameValuePair (keyOf drv) drv) packages));
  # The packages of nixosUses, which a system can hold, but which no system
  # runs unless its runtime closure holds their outputs, so they are to be
  # walked, so that those it holds are found, but not run.
  usable = builtins.attrValues (builtins.listToAttrs (map (drv: lib.nameValuePair (keyOf drv) drv) usable));
  # The store paths NixOS makes of its modules, and the files of its source or
  # its configuration that strings name, one per line.
  generated = runCommand "licensure-nixos-generated"
    {
      nativeBuildInputs = [ licensure ];
      passAsFile = [ "made" "unread" ];
      made = lib.concatMapStrings (path: "${path}\n") (lib.concatMap outputsOf made ++ files);
      unread = lib.concatMapStrings (path: "${path}\n") unread;
    } ''
    licensure generated --made-file "$madePath" --derivations-file "$unreadPath" --out-file "$out"
  '';
}
