# [tag:Changes] How the source a package is built from differs from its src as
# unpacked: what nixpkgs' stdenv does to it before configuring it, in the
# hooks after unpacking it and in its patch phase, which is where nixpkgs
# changes what it builds.
# Edits a derivation makes later, such as in preConfigure, are not seen here.
# The exception is edits that write store paths into the scripts it installs,
# which lateChangesOf records from its outputs.
{ lib, runCommand, licensure-records }:
let
  inherit (import ./derivations.nix) nameOf isSet fetchedDepsOf;
  # The output the record is written to.
  recordOutput = pkg: if builtins.elem "out" (pkg.outputs or [ "out" ]) then "out" else builtins.head pkg.outputs;

  # Whether a package is built from a source of its own, which its build can
  # edit, rather than written out by its derivation, such as a script that
  # writeShellScriptBin writes, whose source is that derivation.
  # A derivation with a buildCommand runs no phases, and one that unpacks
  # nothing has no source of its own.
  hasSource = pkg: !(isSet (pkg.buildCommand or null)) && !(isSet (pkg.dontUnpack or null));
in
{
  inherit hasSource;

  # The record of what nixpkgs edits in one output of a package after
  # building it, such as the interpreters its fixup phase writes into scripts.
  # licensure-records writes it from the output alone, in the same format as
  # the record of source changes.
  # Each output has a record of its own, so that licensure can leave out the
  # records of outputs that are not handed on, such as a debug output that
  # holds the source.
  # [check:ref ChangesRecordFormat]
  lateChangesOf = pkg: output:
    runCommand "${nameOf pkg}${lib.optionalString (output != "out") "-${output}"}-late-changes"
      {
        nativeBuildInputs = [ licensure-records ];
        outputsList = "${output}\t${pkg.${output}}\n";
        passAsFile = [ "outputsList" ];
      } ''
      licensure-records late --outputs-file "$outputsListPath" --store-dir "$NIX_STORE" --out-dir "$out"
    '';

  # The record of how a package's source changes before it is built, made by
  # unpacking its src and running its unpack and patch phases in its own build
  # environment, as stdenv would, without building it.
  # Any package with a source of its own can have changes, because a setup
  # hook of what builds it can edit its source in the patch phase as much as
  # anything its derivation says.
  # It compares the whole of its source, from the top of what unpacking
  # created, as unpacking alone leaves it with that after the patch phase, file
  # by file, because the patch phase can edit files outside the directory it
  # builds, and writes in changes.json:
  # - patches: the names of the patches it applies;
  # - files: the files that differ, in their contents or in whether they can
  #   be executed, by their path from that top, but for the backups
  #   that GNU patch makes of what it patches with fuzz, where the hooks
  #   around the patches tell those from what a hook made, each with whether its
  #   diff shows how its contents changed, which it cannot for a binary file,
  #   and how its mode changed;
  # - editedFiles: the files that its hooks rather than its patches changed,
  #   or null where it has a patch phase of its own, which can edit it
  #   between the hooks that tell them apart, or no patch phase at all;
  # - sourceSubdir: the directory inside its source, from that top, that it
  #   builds, where its sourceRoot, or a hook after unpacking, makes that
  #   other than the top;
  # and in diffs/<n> the diff of the n-th file as git diff --no-index writes
  # it, which says how its mode changed and only that a binary file differs,
  # with the hashes of the store paths in it replaced by e's, as nixpkgs'
  # nuke-refs does, so that the record keeps no reference to the store paths
  # the build used, and so are the names of the blobs git writes, which are
  # hashes of the contents before that replacement.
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
      # A patch phase of its own can edit the source between the hooks around
      # the patches as much as apply patches there, so the fingerprints those
      # hooks would take tell nothing of which did what, and are not taken.
      ownPatchPhase = isSet (pkg.patchPhase or null);
      work = ''--work-dir "$NIX_BUILD_TOP/.licensure"'';
      outputNames = pkg.outputs or [ "out" ];
      outputDirs = lib.concatMapStringsSep " " (name: "--output-dir \"\$${name}\"") outputNames;
      # Where unpacking alone runs, and what it takes for each output.
      pristineTop = ''"$licensureWork/pristine"'';
      pristineOutputDirOf = name: ''"$licensureWork/outputs/${name}"'';
      record = pkg.overrideAttrs (old: {
        name = "${nameOf pkg}-changes";
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ licensure-records ];
        phases = [ "licensurePristinePhase" "unpackPhase" "licensureSourceRootPhase" "patchPhase" "licensureChangesPhase" ];
        postPatch = lib.optionalString (!ownPatchPhase) "licensure-records fingerprint ${work} --source-root \"$licensureSourceRoot\" --source-root-name \"$licensureSourceRootName\" --name after-patches\n" + toString (old.postPatch or "");
        # Unpacks its src in a build directory of its own with the post-unpack
        # hooks disabled, so the snapshot shows the source as unpacking alone
        # leaves it, including what pre-unpack hooks put there.
        # That directory holds nothing else, not even the environment that
        # stdenv writes into the top of a build as each phase starts, so that
        # a source left in the top of the build compares file by file.
        # Its outputs are directories of its own too, because a hook before
        # unpacking may unpack it into one, as nixpkgs does the Linux kernel,
        # which would leave the source there for unpacking it again.
        licensurePristinePhase = ''
          licensureWork="$NIX_BUILD_TOP/.licensure"
          licensure-records prepare --pristine-top ${pristineTop} ${lib.concatMapStringsSep " " (name: "--output-dir ${pristineOutputDirOf name}") outputNames}
          (
            licensureBuildTop="$NIX_BUILD_TOP"
            NIX_BUILD_TOP=${pristineTop}
            noDumpEnvVars=1
            cd "$NIX_BUILD_TOP"
            ${lib.concatMapStringsSep " " (name: "${name}=${pristineOutputDirOf name}") outputNames}
            postUnpack=
            postUnpackHooks=()
            runPhase unpackPhase
            licensure-records pristine \
              --work-dir "$licensureWork" \
              --source-root "$PWD" \
              --source-root-name "''${sourceRoot:-}" \
              --build-top "$licensureBuildTop"
          )
        '' + lib.optionalString (!ownPatchPhase) ''
          # Right before the patches are applied, after every hook before that.
          licensureBeforePatches() {
            licensure-records fingerprint --work-dir "$licensureWork" --source-root "$licensureSourceRoot" --source-root-name "$licensureSourceRootName" --name before-patches
          }
          prePatchHooks+=(licensureBeforePatches)
        '';
        # Where unpacking left its source root, which a hook of the patch phase
        # may cd out of, and the name stdenv gives it.
        licensureSourceRootPhase = ''
          licensureSourceRoot="$PWD"
          licensureSourceRootName="''${sourceRoot:-}"
        '';
        licensureChangesPhase = ''
          licensure-records patched ${work} \
            --source-root "$licensureSourceRoot" \
            --source-root-name "$licensureSourceRootName" \
            ${lib.concatMapStringsSep " " (patch: "--patch ${lib.escapeShellArg patch}") patchNames} \
            --store-dir "$NIX_STORE" \
            ${outputDirs} \
            --out-dir "''$${output}"
        '';
      } // fetchedDepsOf pkg // lib.optionalAttrs (pkg ? cargoArtifacts) {
        # crane copies what building a package's dependencies left into its
        # source root in the patch phase, which is no change to its source.
        cargoArtifacts = null;
      });
    in
    record.${output};
}
