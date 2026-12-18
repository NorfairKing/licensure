# [tag:Changes] How the source a package is built from differs from its src as
# unpacked: what nixpkgs' stdenv does to it before configuring it, in the
# hooks after unpacking it and in its patch phase, which is where nixpkgs
# changes what it builds.
# Edits a derivation makes later, such as in preConfigure, are not seen, but
# for those to the scripts it installs that name paths in the Nix store, which
# lateChangesOf records from what it installs.
{ lib, runCommand, licensure-records }:
let
  isSet = value: value != null && value != false && value != "";
  isBlank = text: builtins.match "[[:space:]]*" text != null;
  hasHook = pkg: attr: !(isBlank (toString (pkg.${attr} or "")));
  # The output the record is written to.
  recordOutput = pkg: if builtins.elem "out" (pkg.outputs or [ "out" ]) then "out" else builtins.head pkg.outputs;
in
{
  # Whether a package is built from a source of its own, which its build can
  # edit, rather than written out by its derivation, such as a script that
  # writeShellScriptBin writes, whose source is that derivation.
  hasSource = pkg: !(isSet (pkg.buildCommand or null)) && !(isSet (pkg.dontUnpack or null));

  # The record of what nixpkgs edits in what a package installs after building
  # it, such as the interpreters its fixup phase writes into its scripts,
  # which licensure-records writes in the format of changesOf, from its
  # outputs alone.
  # [check:ref ChangesRecordFormat]
  lateChangesOf = pkg:
    runCommand "${pkg.pname or (builtins.parseDrvName pkg.name).name}-late-changes"
      {
        nativeBuildInputs = [ licensure-records ];
        outputsList = lib.concatMapStrings (output: "${output}\t${pkg.${output}}\n") (pkg.outputs or [ "out" ]);
        passAsFile = [ "outputsList" ];
      } ''
      licensure-records late --outputs-file "$outputsListPath" --store-dir "$NIX_STORE" --out-dir "$out"
    '';

  # Whether stdenv can change a package's source before building it, by what
  # its derivation says: a patch, or a hook of its own after unpacking it or in
  # its patch phase, whose edits only running it tells.
  # A derivation with a buildCommand runs no phases, and one that unpacks
  # nothing has no source of its own to change.
  editsSource = pkg:
    !(isSet (pkg.buildCommand or null))
    && !(isSet (pkg.dontUnpack or null))
    && (hasHook pkg "postUnpack"
    || (!(isSet (pkg.dontPatch or null))
    && (lib.toList (pkg.patches or [ ]) != [ ] || builtins.any (hasHook pkg) [ "prePatch" "patchPhase" "postPatch" ])));

  # The record of how a package's source changes before it is built, made by
  # unpacking its src and running its unpack and patch phases in its own build
  # environment, as stdenv would, without building it.
  # It compares its source root as unpacking alone leaves it with that after
  # the patch phase, file by file, and writes in changes.json:
  # - patches: the names of the patches it applies;
  # - files: the files that differ, by their path inside the source root, but
  #   for the backups that GNU patch makes of what it patches with fuzz;
  # - editedFiles: the files that its hooks rather than its patches changed,
  #   or null where it has a patch phase of its own, which may not run the
  #   hooks that tell them apart;
  # and in diffs/<n> the unified diff of the n-th file, with the hashes of
  # the store paths in it replaced by e's, as nixpkgs' nuke-refs does, so that
  # what refers to it does not refer to what the build used.
  # [check:ref ChangesRecordFormat]
  changesOf = pkg:
    let
      output = recordOutput pkg;
      # The name of a patch, without the hash of the store path it is at.
      patchName = patch:
        let
          base = baseNameOf (toString patch);
          unhashed = builtins.match "[0-9a-z]{32}-(.*)" base;
        in
        if unhashed == null then base else builtins.head unhashed;
      patchNames = lib.optionals (!(isSet (pkg.dontPatch or null))) (map patchName (lib.toList (pkg.patches or [ ])));
      work = ''--work-dir "$NIX_BUILD_TOP/.licensure"'';
      outputDirs = lib.concatMapStringsSep " " (name: "--output-dir \"\$${name}\"") (pkg.outputs or [ "out" ]);
      record = pkg.overrideAttrs (old: {
        name = "${pkg.pname or (builtins.parseDrvName pkg.name).name}-changes";
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ licensure-records ];
        phases = [ "licensurePristinePhase" "unpackPhase" "licensureSourceRootPhase" "patchPhase" "licensureChangesPhase" ];
        postPatch = "licensure-records fingerprint ${work} --source-root \"$licensureSourceRoot\" --name after-patches\n" + toString (old.postPatch or "");
        # Its src as unpacking alone leaves it, in a build directory of its own,
        # without the hooks that run after unpacking, for what the hooks before
        # it make there.
        # Its outputs are directories of its own too, because a hook before
        # unpacking may unpack it into one, as nixpkgs does the Linux kernel,
        # which would leave the source there for unpacking it again.
        licensurePristinePhase = ''
          licensureWork="$NIX_BUILD_TOP/.licensure"
          mkdir -p "$licensureWork/pristine"
          (
            NIX_BUILD_TOP="$licensureWork/pristine"
            cd "$NIX_BUILD_TOP"
            for licensureOutput in $(getAllOutputNames); do
              declare "$licensureOutput=$licensureWork/outputs/$licensureOutput"
              mkdir -p "''${!licensureOutput}"
            done
            postUnpack=
            postUnpackHooks=()
            runPhase unpackPhase
            licensure-records pristine --work-dir "$licensureWork" --source-root "$PWD"
          )
          # Right before the patches are applied, after every hook before that.
          licensureBeforePatches() {
            licensure-records fingerprint --work-dir "$licensureWork" --source-root "$licensureSourceRoot" --name before-patches
          }
          prePatchHooks+=(licensureBeforePatches)
        '';
        # Where unpacking left its source root, which a hook of the patch phase
        # may cd out of.
        licensureSourceRootPhase = ''
          licensureSourceRoot="$PWD"
        '';
        licensureChangesPhase = ''
          licensure-records patched ${work} \
            --source-root "$licensureSourceRoot" \
            ${lib.concatMapStringsSep " " (patch: "--patch ${lib.escapeShellArg patch}") patchNames} \
            --store-dir "$NIX_STORE" \
            ${outputDirs} \
            --out-dir "''$${output}"
        '';
      });
    in
    record.${output};
}
