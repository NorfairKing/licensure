# Whether a derivation is one that nixpkgs' own expressions make, of the
# nixpkgs that builds the parts, at a revision licensure knows, rather than
# one an overlay changed or made, by finding the very same derivation in
# that nixpkgs imported without any overlay: under the names nixpkgs gives
# its packages, or among what builds its stdenv.
# nix/walk.nix takes what each such derivation is built from to be nixpkgs'
# own too, as its derivation fixes all of that.
# One it finds in neither way, or of a nixpkgs with no revision it knows,
# such as one patched with applyPatches, it takes to be another's, and so
# asks rather than assumes.
{ lib, pkgs }:
let
  pristine = import pkgs.path {
    localSystem = pkgs.stdenv.buildPlatform;
    crossSystem = pkgs.stdenv.hostPlatform;
    inherit (pkgs) config;
    overlays = [ ];
  };
  # The derivation of a package, or null where evaluating it fails, as an
  # alias, an unfree package or a broken one does.
  drvPathOf = pkg:
    let
      tried = builtins.tryEval (if lib.isDerivation pkg then pkg.drvPath else null);
    in
    if tried.success then tried.value else null;
  # What builds the stdenv of nixpkgs, stage by stage of its bootstrap, which no
  # name of a package reaches: the compiler and libc of each stdenv, and those
  # of the stdenvs they are built with in turn.
  stdenvsOf = stdenv: depth:
    if depth == 0 || stdenv == null then [ ]
    else [ stdenv ] ++ stdenvsOf (stdenv.cc.cc.stdenv or null) (depth - 1) ++ stdenvsOf (stdenv.cc.libc.stdenv or null) (depth - 1);
  bootstrap = lib.unique (lib.concatMap
    (stdenv: map drvPathOf [ (stdenv.cc.cc or null) (stdenv.cc.libc or null) (stdenv.cc.bintools.bintools or null) ])
    (stdenvsOf pristine.stdenv 6));
  sets = [ pristine pristine.haskellPackages pristine.perlPackages pristine.python3Packages ];
  named = name: map (set: drvPathOf (set.${name} or null)) sets;
  # Perl distributions are named in perlPackages without their dashes.
  perlNamed = name: [ (drvPathOf (pristine.perlPackages.${lib.replaceStrings [ "-" ] [ "" ] name} or null)) ];
  # What stdenv itself is built with and runs, such as the shell it runs
  # scripts with, which no name of a package need reach.
  ofStdenv = map drvPathOf ([ pristine.runtimeShellPackage (pristine.stdenv.shellPackage or null) ] ++ pristine.stdenv.initialPath ++ (pristine.stdenv.defaultNativeBuildInputs or [ ]));
in
nixpkgsRevision: pkg:
nixpkgsRevision != null
  && (
  let
    inherit (pkg) drvPath;
    names = lib.unique [ (pkg.pname or (builtins.parseDrvName pkg.name).name) (builtins.parseDrvName pkg.name).name ];
  in
  builtins.elem drvPath (lib.concatMap named names ++ lib.concatMap perlNamed names) || builtins.elem drvPath bootstrap || builtins.elem drvPath ofStdenv
)
