# [tag:Changes] How the source a package is built from differs from its src as
# unpacked: what nixpkgs' stdenv does to it before configuring it, in the
# hooks after unpacking it and in its patch phase, which is where nixpkgs
# changes what it builds.
# Edits a derivation makes later, such as in preConfigure, are not seen, but
# for those to the scripts it installs that name paths in the Nix store, which
# lateChangesOf records from what it installs.
{ lib, jq, runCommand, licensure-records }:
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
      record = pkg.overrideAttrs (old: {
        name = "${pkg.pname or (builtins.parseDrvName pkg.name).name}-changes";
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ jq ];
        phases = [ "licensurePristinePhase" "unpackPhase" "patchPhase" "licensureChangesPhase" ];
        postPatch = "licensureFingerprint \"$NIX_BUILD_TOP\" after-patches\n" + toString (old.postPatch or "");
        licensureRecordOutput = output;
        licensurePristinePhase = ''
          licensureDir="$NIX_BUILD_TOP/.licensure"
          mkdir -p "$licensureDir/pristine"
          # Every file under the source root of a tree, NUL-separated, each as
          # the hash of its contents, or of its target for a symbolic link,
          # two spaces, and its path.
          # Only what unpacking leaves is compared: where that is the build
          # directory itself, the files of the build and of this record are
          # left out.
          licensureFingerprint() {
            (
              cd "$1/$licensureRoot"
              local -a tops=()
              local top
              for top in "''${licensureTops[@]}"
              do
                if [ -e "$top" ] || [ -L "$top" ]
                then
                  tops+=("$top")
                fi
              done
              if [ ''${#tops[@]} -gt 0 ]
              then
                find "''${tops[@]}" -type f -print0 | LC_ALL=C sort -z | xargs -0 -r sha256sum -z --
                find "''${tops[@]}" -type l -print0 | LC_ALL=C sort -z | while IFS= read -r -d "" link
                do
                  printf 'link-%s  %s\0' "$(readlink -- "$link" | sha256sum | cut -c1-64)" "$link"
                done
              fi
            ) > "$licensureDir/$2"
          }
          # Its src as unpacking alone leaves it, without the hooks that run
          # after that, in a build directory of its own, for what the hooks
          # before it make there.
          (
            NIX_BUILD_TOP="$licensureDir/pristine"
            cd "$NIX_BUILD_TOP"
            postUnpack=
            postUnpackHooks=()
            runPhase unpackPhase
            realpath --relative-to="$licensureDir/pristine" . > "$licensureDir/root"
          )
          licensureRoot=$(cat "$licensureDir/root")
          if [ "$licensureRoot" = . ]
          then
            mapfile -d "" -t licensureTops < <(find "$licensureDir/pristine" -mindepth 1 -maxdepth 1 -printf '%P\0')
          else
            licensureTops=(.)
          fi
          licensureFingerprint "$licensureDir/pristine" unpacked
          licensureBeforePatches() {
            licensureFingerprint "$NIX_BUILD_TOP" before-patches
          }
          prePatchHooks+=(licensureBeforePatches)
        '';
        licensureChangesPhase = ''
          cd "$NIX_BUILD_TOP"
          if [ ! -d "$licensureRoot" ]
          then
            echo "licensure: the source root $licensureRoot that unpacking the src of ${pkg.name} leaves is not there after its patch phase, so what changed in it cannot be told."
            exit 1
          fi
          licensureFingerprint "$NIX_BUILD_TOP" patched
          record=''${!licensureRecordOutput}
          mkdir -p "$record/diffs"
          for outputName in $(getAllOutputNames)
          do
            mkdir -p "''${!outputName}"
          done
          local -a licensurePatches=()
          if [ -z "''${dontPatch:-}" ]
          then
            local -a patchesArray=()
            concatTo patchesArray patches
            for patch in "''${patchesArray[@]}"
            do
              licensurePatches+=("$(stripHash "$patch")")
            done
          fi
          attributed=false
          if [ -e "$licensureDir/before-patches" ] && [ -e "$licensureDir/after-patches" ]
          then
            attributed=true
          fi
          touch "$licensureDir/before-patches" "$licensureDir/after-patches"
          jq --null-input \
            --rawfile unpacked "$licensureDir/unpacked" \
            --rawfile beforePatches "$licensureDir/before-patches" \
            --rawfile afterPatches "$licensureDir/after-patches" \
            --rawfile patched "$licensureDir/patched" \
            --argjson attributed "$attributed" \
            '
              def fingerprints: split("\u0000") | map(select(. != "") | index("  ") as $i | { key: (.[$i + 2:] | ltrimstr("./")), value: .[:$i] }) | from_entries;
              ($unpacked | fingerprints) as $unpacked
              | ($patched | fingerprints) as $patched
              | ($beforePatches | fingerprints) as $beforePatches
              | ($afterPatches | fingerprints) as $afterPatches
              # The backup GNU patch makes of a file that a patch applies to
              # with fuzz: a file beside it, named for it, that applying the
              # patches made and nothing changed after, or without hooks to
              # tell when, a copy of it as unpacking left it.
              | def isBackup:
                  endswith(".orig") and $unpacked[.] == null
                  and (rtrimstr(".orig") as $original
                    | if $attributed
                      then $beforePatches[.] == null and $afterPatches[.] != null and $afterPatches[.] == $patched[.] and $beforePatches[$original] != null
                      else $unpacked[$original] == $patched[.]
                      end);
                def changed($from; $to): [($from + $to) | keys[] | select($from[.] != $to[.] and (isBackup | not))];
                {
                  patches: $ARGS.positional,
                  files: changed($unpacked; $patched),
                  editedFiles: (if $attributed then (changed($unpacked; $beforePatches) + changed($afterPatches; $patched)) | unique else null end)
                }
            ' --args "''${licensurePatches[@]}" > "$record/changes.json"
          index=0
          while IFS= read -r -d "" file
          do
            status=0
            diff -uN --no-dereference --label "a/$file" --label "b/$file" "$licensureDir/pristine/$licensureRoot/$file" "$licensureRoot/$file" > "$licensureDir/diff" || status=$?
            if [ "$status" -gt 1 ]
            then
              printf 'Files a/%s and b/%s differ\n' "$file" "$file" > "$licensureDir/diff"
            fi
            sed -E "s|$NIX_STORE/[0-9a-z]{32}-|$NIX_STORE/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-|g" "$licensureDir/diff" > "$record/diffs/$index"
            index=$((index + 1))
          done < <(jq --join-output '.files[] | (., "\u0000")' "$record/changes.json")
        '';
      });
    in
    record.${output};
}
