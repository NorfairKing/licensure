# The first stage: what is distributed, how, under which licences, and so what
# we owe for it, as obligations.json.
# The build fails on any part whose licences oblige us to what the policy
# says we cannot do for an audience, on anything in the runtime closure or loaded into an executable
# it cannot account for, on any package it cannot tell the use of, and on any
# code of other projects that a part may hold unseen, reporting every problem
# of each kind at once.
# Each failure says what would resolve it, and an override, wrapper or system
# library that no longer changes anything is a failure too.
{ lib
, runCommand
, closureInfo
, binutils
, jq
, zstd
, lzip
, unzip
, libidn2
, libunistring
, licensure
, licensure-records
}:
{
  # What is distributed, which is listed as shipped, as it is handed on.
  packages
  # Packages whose store paths end up in the runtime closure without any
  # walked package taking them as an input, such as one spliced into a script.
  # [ref:Walk]
, extraRoots ? [ ]
  # Packages of ours, by package name, which we build, so that what they are
  # built with and compile in is ours to account for.
, isOurs ? _: false
  # Packages whose whole copyright we hold, by package name, each with how we
  # know, so that their own licenses do not bind us.
, copyrightHeld ? { }
  # Store paths in the runtime closure that are files of our own, which no
  # package outputs, such as one of our sources that a package links to
  # rather than copies.
, ourPaths ? [ ]
  # What we do with what is distributed, and for whom: audiences, each with
  # what it receives and how it uses it, and how we meet what no licenses
  # page can.
, policy
  # What licensure cannot know, or knows wrong, about a part, by its name:
  # its licenses, whose the foreign sources are that a Haskell package
  # compiles, what code of other projects anything else holds, how it is used,
  # how the dependencies it vendors where no walk can see are accounted for,
  # and what it obliges us to.
, parts ? { }
  # Libraries that are needed from outside the search path of the dynamic
  # loader, because the system it runs on provides them, such as a graphics
  # driver, by soname, each with why.
, systemLibraries ? { }
  # Parts no walk finds, such as a web asset fetched with fetchurl.
, extraParts ? [ ]
  # What licensure knows about parts many users distribute, for those that
  # parts does not name. [ref:Known]
, knownParts ? (import ./known.nix).parts
}:
let
  changes = import ./changes.nix { inherit lib jq runCommand licensure-records; };

  walk = import ./walk.nix { inherit lib changes; } {
    inherit packages isOurs;
    # nixpkgs' glibc refers to these by store path from libc.so, which no
    # metadata leads to, so everything that links against glibc has them in
    # its runtime closure.
    inherit extraRoots;
    closureRoots = [ libidn2 libunistring ];
  };

  nameOf = pkg: pkg.pname or (builtins.parseDrvName pkg.name).name;
  keyOf = pkg: builtins.unsafeDiscardStringContext pkg.drvPath;

  # A Rust package whose crates the user accounts for some other way, with
  # its opaque, is one licensure does not ask Cargo about.
  accountedFor = pkg: (parts.${nameOf pkg} or { }) ? opaque;
  rustPackages = builtins.filter (pkg: !(accountedFor pkg)) walk.rust;

  # What cargo metadata says of the crates of a Rust package, asked in the
  # environment its own build sets up, so with the crates it vendors, for the
  # platform it is built for and with the features it is built with, and with
  # the store path of each vendored crate's source.
  # [ref:CargoMetadata]
  cargoMetadataOf = pkg:
    let
      target = (pkg.stdenv or { inherit (lib.systems.elaborate "x86_64-linux") hostPlatform; }).hostPlatform.rust.rustcTarget;
    in
    pkg.overrideAttrs (old: {
      name = "${nameOf pkg}-cargo-metadata.json";
      outputs = [ "out" ];
      separateDebugInfo = false;
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ jq ];
      buildPhase = ''
        if [ -n "''${buildAndTestSubdir:-}" ]; then cd "$buildAndTestSubdir"; fi
        flags=()
        # nixpkgs' buildRustPackage
        if [ -n "''${cargoBuildFeatures:-}" ]; then flags+=("--features=''${cargoBuildFeatures// /,}"); fi
        if [ -n "''${cargoBuildNoDefaultFeatures:-}" ]; then flags+=(--no-default-features); fi
        # crane
        set -- ''${cargoExtraArgs:-}
        while [ $# -gt 0 ]
        do
          case "$1" in
            --features|-F) flags+=(--features "$2"); shift ;;
            --features=*|--all-features|--no-default-features) flags+=("$1") ;;
          esac
          shift
        done
        cargo metadata --format-version 1 --offline --filter-platform ${target} "''${flags[@]}" > metadata.json
        # Each vendored crate is in a store path: one of its own, which the
        # vendor directory links to, or the vendor directory that nixpkgs'
        # cargoSetupHook copies into the top of the build, under its name.
        # One left in the build is reported, as a crate from a registry or a
        # git repository whose source licensure does not find.
        vendorCopy=
        if [ -d "''${cargoDeps:-}" ]; then vendorCopy=$(realpath -m "$NIX_BUILD_TOP/$(stripHash "$cargoDeps")"); fi
        jq -r '.packages[].manifest_path' metadata.json | while IFS= read -r manifest
        do
          dir=$(dirname "$manifest")
          src=$(realpath "$dir")
          if [[ "$src" != /nix/store/* ]] && [ -n "$vendorCopy" ] && [[ "$src" == "$vendorCopy"/* ]]
          then
            src=$(realpath "$cargoDeps/''${src#"$vendorCopy"/}")
          fi
          for vendor in "''${cargoDeps:-}" "''${cargoVendorDir:-}"
          do
            if [[ "$src" != /nix/store/* ]] && [ -n "$vendor" ] && [ -e "$vendor/$(basename "$dir")" ]
            then
              src=$(realpath "$vendor/$(basename "$dir")")
            fi
          done
          if [[ "$src" == /nix/store/* ]]
          then
            printf '%s\t%s\n' "$manifest" "$src"
          fi
        done > sources.tsv
        jq --rawfile sources sources.tsv \
          '($sources | split("\n") | map(select(. != "") | split("\t") | {key: .[0], value: .[1]}) | from_entries) as $src | .packages |= map(. + {src: $src[.manifest_path]})' \
          metadata.json > $out
      '';
      doCheck = false;
      doInstallCheck = false;
      dontInstall = true;
      dontFixup = true;
      # crane
      doInstallCargoArtifacts = false;
    });

  # The units of GHC's boot libraries, among others, that the components of a
  # Haskell package that can be shipped depend on, as Cabal resolved them
  # when it configured the package in its own build environment.
  haskellUnitsOf = pkg: pkg.overrideAttrs (_: {
    name = "${nameOf pkg}-haskell-units";
    outputs = [ "out" ];
    separateDebugInfo = false;
    buildPhase = ''
      ghc $setupCompileFlags -o licensure-haskell-units -odir "$TMPDIR" -hidir "$TMPDIR" ${./HaskellUnits.hs}
      ./licensure-haskell-units | sort -u > $out
    '';
    haddockPhase = "true";
    doCheck = false;
    doInstallCheck = false;
    dontInstall = true;
    dontFixup = true;
  });

  # GHC's package database, and the source of each of its boot libraries by
  # name, where its cabal file is, so that licensure reads it as that of any
  # other Haskell library.
  # GHC's build generates some of those cabal files from templates with
  # versions, a name suffix and a source root left to it, which it fills in
  # for the libraries it ships as here; licensure takes the versions from the
  # package database.
  # GHC's own license covers the boot libraries without one of their own,
  # such as its runtime system.
  # Where GHC's build can change its source, the record of how it changes
  # that of each boot library is its record of those of its files under the
  # directory of the library's cabal file, without the names of the patches,
  # because which of them change which library is not known.
  # [ref:Changes]
  # [check:ref ChangesRecordFormat]
  bootOf = compiler:
    let
      ghc = compiler.pkg;
    in
    runCommand "${ghc.name}-boot"
      {
        inherit (ghc) src;
        nativeBuildInputs = [ jq ];
        changes = compiler.changes;
      } ''
      if [ -d "$src" ]
      then
        root=$src
      else
        mkdir unpacked
        tar -xf "$src" -C unpacked
        root=$(echo unpacked/*)
      fi
      mkdir -p $out/package.conf.d $out/sources
      for conf in ${ghc}/lib/ghc-*/lib/package.conf.d/*.conf
      do
        cp "$conf" $out/package.conf.d/
        name=$(sed -n 's/^name: *//p' "$conf")
        # A unit without Haskell libraries, such as system-cxx-std-lib, holds no
        # code, and only stands for what it links against.
        if ! grep -q "^hs-libraries:" "$conf"; then continue; fi
        mapfile -t found < <(find "$root" \( -name "*testsuite" -o -name "*tests" -o -path "$root/nofib" -o -path "$root/hadrian" -o -path "$root/linters" -o -path "$root/.gitlab" \) -prune -o \( -name "$name.cabal" -o -name "$name.cabal.in" \) -print)
        if [ ''${#found[@]} -ne 1 ]
        then
          echo "The boot library $name of ${ghc.name} should have one cabal file in GHC's source, but has ''${#found[@]}: ''${found[*]}"
          exit 1
        fi
        cp -r --no-preserve=mode "$(dirname "''${found[0]}")" "$out/sources/$name"
        if [[ "''${found[0]}" == *.in ]]
        then
          rm "$out/sources/$name/$name.cabal.in"
          sed -e 's/@ProjectVersion[A-Za-z]*@/0/g' -e 's/@Suffix@//g' -e 's/@SourceRoot@/./g' "''${found[0]}" > "$out/sources/$name/$name.cabal"
        fi
        if [ -z "$(find "$out/sources/$name" -maxdepth 1 -type f \( -iname 'licen[cs]e*' -o -iname 'copying*' \) -print -quit)" ]
        then
          cp "$root/LICENSE" "$out/sources/$name/LICENSE"
        fi
        for record in $changes
        do
          dir=$(realpath --relative-to="$root" "$(dirname "''${found[0]}")")
          mkdir -p "$out/changes/$name/diffs"
          jq --arg dir "$dir/" '[.files | to_entries[] | select($dir == "./" or (.value | startswith($dir)))]' "$record/changes.json" > entries.json
          jq '{ patches: null, files: map(.value), editedFiles: null }' entries.json > "$out/changes/$name/changes.json"
          index=0
          for file in $(jq '.[].key' entries.json)
          do
            cp "$record/diffs/$file" "$out/changes/$name/diffs/$index"
            index=$((index + 1))
          done
        done
      done
    '';

  # [check:ref ManifestFormat]
  manifest = builtins.toJSON {
    inherit policy parts extraParts copyrightHeld;
    known = knownParts;
    inherit (walk) packages;
    opaque = walk.opaque ++ map nameOf (builtins.filter accountedFor walk.rust);
    cargoMetadata = map (pkg: { key = keyOf pkg; file = "${cargoMetadataOf pkg}"; }) rustPackages;
    ourPaths = map (path: "${path}") ourPaths;
    haskellUnits = map (pkg: { key = keyOf pkg; file = "${haskellUnitsOf pkg}"; }) walk.haskell;
    ghcs = map (compiler: { key = keyOf compiler.pkg; boot = "${bootOf compiler}"; inherit (compiler) handsOn sources; }) walk.compilers;
  };

  closure = closureInfo { rootPaths = packages; };

  # The parts that an override says are used, which a tool can be, such as a
  # compiler whose runtime is compiled in.
  usedByOverride = builtins.attrNames (lib.filterAttrs
    (_: part: (part.use.is or "none") != "none")
    (knownParts // parts));

  # The source of every package that can be a part, unpacked once for both
  # stages: that of a Haskell package in whole, because what it compiles is
  # found throughout, and only the top-level files of the rest, because that
  # is where licence files are and some sources are large.
  # What can be a part is what can be linked against, what is in the runtime
  # closure, and what an override says is used.
  sources = runCommand "licensure-sources"
    {
      nativeBuildInputs = [ jq zstd lzip unzip ];
      passAsFile = [ "manifest" ];
      inherit manifest;
      usedByOverride = builtins.toJSON usedByOverride;
      codeKeys = builtins.toJSON walk.codeKeys;
    } ''
    unpack() {
      mkdir -p "$2"
      if [ -d "$1" ]
      then
        case "$3" in
          full) cp -rL --no-preserve=mode "$1"/. "$2" ;;
          top) find -L "$1" -maxdepth 1 -type f -exec cp -L --no-preserve=mode -t "$2" {} + ;;
        esac
      elif [[ "$1" == *.zip ]]
      then
        unzip -q "$1" -d "$2"
      else
        case "$3" in
          full) tar -xf "$1" -C "$2" ;;
          # A tarball can name its members from ./, which is no level of its own.
          top) tar -xf "$1" -C "$2" --wildcards --exclude="[!.]*/*/*" --exclude="./*/*/*" ;;
        esac
      fi
    }
    mkdir $out
    for src in $(jq -r '.packages[] | select(.kind == "haskell") | .src // empty' "$manifestPath" | sort -u)
    do
      unpack "$src" "$out/$(basename "$src")" full
    done
    for src in $(jq -r --argjson codeKeys "$codeKeys" --argjson used "$usedByOverride" --rawfile closure ${closure}/store-paths '($closure | split("\n")) as $inClosure | .packages[] | select((.key as $key | $codeKeys | index($key)) or any(.outputs[]; .path as $path | $inClosure | index($path)) or (.name as $name | $used | index($name))) | .src // empty' "$manifestPath" | sort -u)
    do
      if [ ! -e "$out/$(basename "$src")" ]
      then
        unpack "$src" "$out/$(basename "$src")" top
      fi
    done
  '';

  shellSet = attrs: lib.concatMapStrings (name: " [${lib.escapeShellArg name}]=1") (builtins.attrNames attrs);
in
runCommand "obligations.json"
{
  nativeBuildInputs = [ licensure binutils ];
  passAsFile = [ "manifest" ];
  inherit manifest;
  passthru = { inherit sources; inherit (walk) packages; };
} ''
  declare -A systemLibraries=(${shellSet systemLibraries} )
  declare -A used
  problems=()

  # Every ELF file of what is distributed and of what is ours is traced,
  # because what those load is what is loaded into what is distributed.
  # What the rest of the runtime closure loads is handed on with it, as
  # nixpkgs builds it, so it is only shipped.
  # A shared library traced on its own can need one that only the RPATH of
  # what loads it finds, so every one of the closure is known by its file
  # name, to find such a one where the loader's search finds none, and all of
  # them where several share that name.
  # Every store path of the closure that holds object code, ELF files or the
  # bytecode of a virtual machine, and every one that holds scripts, which
  # are shipped as their own source, is known as well, for the form each part
  # is in.
  declare -A traced=(${lib.concatMapStrings (path: " [${lib.escapeShellArg path}]=1") (walk.distributedOutputs ++ map (path: builtins.unsafeDiscardStringContext "${path}") ourPaths)} )
  queue=()
  declare -A inClosure
  declare -A objectCode
  declare -A scripts
  for path in $(cat ${closure}/store-paths)
  do
    trace=''${traced[$path]:-}
    while IFS= read -r -d $'\0' file
    do
      if ! header=$(readelf --wide --file-header "$file" 2> /dev/null)
      then
        case "$file" in
          *.jar|*.class|*.pyc|*.pyo|*.wasm|*.beam|*.elc) objectCode[$path]=1 ;;
          *)
            if [ -x "$file" ] && [ "$(head -c 2 "$file" | tr -d '\0')" = '#!' ]
            then
              scripts[$path]=1
            fi
            ;;
        esac
        continue
      fi
      objectCode[$path]=1
      case "$(sed -n 's/^ *Type: *\([A-Z]*\).*/\1/p' <<< "$header")" in
        EXEC|DYN) if [ -n "$trace" ]; then queue+=("$(realpath "$file")"'||'); fi ;;
      esac
      case "$file" in
        *.so|*.so.*)
          name=$(basename "$file")
          real=$(realpath "$file")
          case " ''${inClosure[$name]:-} " in
            *" $real "*) ;;
            *) inClosure[$name]="''${inClosure[$name]:-} $real" ;;
          esac
          ;;
      esac
    done < <(find -L "$path" -type f -print0)
  done

  # Every shared object that the dynamic loader loads into what is shipped,
  # by its store path, searching as the loader does: an object already
  # loaded by its soname, then the DT_RPATH of an object without a
  # DT_RUNPATH and of those that loaded it, then its DT_RUNPATH, then the
  # directory of the program interpreter.
  # Each entry of the queue is a file, the DT_RPATH it inherits and the
  # directory of its interpreter, separated by bars.
  declare -A seen
  declare -A loaded
  declare -A sonames
  while [ ''${#queue[@]} -gt 0 ]
  do
    unresolved=()
    while [ ''${#queue[@]} -gt 0 ]
    do
      IFS='|' read -r file inherited defaults <<< "''${queue[0]}"
      queue=("''${queue[@]:1}")
      if [ -n "''${seen[$file]:-}" ]; then continue; fi
      seen[$file]=1
      if ! dynamic=$(readelf --wide --dynamic "$file" 2>&1)
      then
        problems+=("readelf could not read the dynamic section of $file, so what it makes the dynamic loader load cannot be found: $dynamic")
        continue
      fi
      if ! headers=$(readelf --wide --program-headers "$file" 2>&1)
      then
        problems+=("readelf could not read the program headers of $file, so what it makes the dynamic loader load cannot be found: $headers")
        continue
      fi
      interpreter=$(sed -n 's/.*\[Requesting program interpreter: \(.*\)\]/\1/p' <<< "$headers")
      if [ -n "$interpreter" ]
      then
        defaults=$(dirname "$interpreter")
        loaded[$(realpath "$interpreter")]=1
        queue+=("$(realpath "$interpreter")"'||'"$defaults")
      fi
      origin=$(dirname "$file")
      runpath=$(sed -n 's/.*(RUNPATH).*\[\(.*\)\]/\1/p' <<< "$dynamic")
      rpath=$(sed -n 's/.*(RPATH).*\[\(.*\)\]/\1/p' <<< "$dynamic")
      soname=$(sed -n 's/.*(SONAME).*\[\(.*\)\]/\1/p' <<< "$dynamic")
      runpath=''${runpath//\$\{ORIGIN\}/$origin}; runpath=''${runpath//\$ORIGIN/$origin}
      rpath=''${rpath//\$\{ORIGIN\}/$origin}; rpath=''${rpath//\$ORIGIN/$origin}
      if [ -n "$soname" ]; then sonames[$soname]=$file; fi
      if [ -z "$runpath" ]
      then
        search="$rpath:$inherited:$defaults"
        passed="$rpath:$inherited"
      else
        search="$runpath:$defaults"
        passed="$inherited"
      fi
      for needed in $(sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p' <<< "$dynamic")
      do
        found=
        if [[ "$needed" == */* ]]
        then
          if [ -e "$needed" ]; then found=$(realpath "$needed"); fi
        elif [ -n "''${sonames[$needed]:-}" ]
        then
          found=''${sonames[$needed]}
        else
          IFS=: read -r -a dirs <<< "$search"
          for dir in "''${dirs[@]}"
          do
            if [ -n "$dir" ] && [ -e "$dir/$needed" ]
            then
              found=$(realpath "$dir/$needed")
              break
            fi
          done
        fi
        if [ -n "$found" ]
        then
          loaded[$found]=1
          queue+=("$found"'|'"$passed"'|'"$defaults")
        else
          unresolved+=("$file"'|'"$needed"'|'"$search"'|'"$defaults")
        fi
      done
    done
    # One loaded later, by its soname, is what the loader finds first, and
    # failing that, every one of the closure by that name, each traced in turn
    # for what it needs.
    for entry in "''${unresolved[@]}"
    do
      IFS='|' read -r file needed search defaults <<< "$entry"
      if [ -n "''${sonames[$needed]:-}" ]; then continue; fi
      if [ -n "''${inClosure[$needed]:-}" ]
      then
        read -r -a candidates <<< "''${inClosure[$needed]}"
        for candidate in "''${candidates[@]}"
        do
          loaded[$candidate]=1
          queue+=("$candidate"'||'"$defaults")
        done
        continue
      fi
      if [ -n "''${systemLibraries[$needed]:-}" ]
      then
        used[systemLibraries.$needed]=1
      else
        problems+=("$file needs $needed, which is in none of: $search. If the system it runs on provides it, say why in systemLibraries.\"$needed\".")
      fi
    done
  done

  for name in "''${!systemLibraries[@]}"
  do
    if [ -z "''${used[systemLibraries.$name]:-}" ]
    then
      problems+=("systemLibraries.\"$name\": nothing needs it from outside the search path of the dynamic loader any more, so it can go.")
    fi
  done
  if [ ''${#problems[@]} -gt 0 ]
  then
    printf '%s\n' "''${problems[@]}"
    exit 1
  fi

  for file in "''${!loaded[@]}"
  do
    cut -d/ -f1-4 <<< "$file"
  done | sort -u > linked-paths

  # Every store path of the runtime closure that holds a shared library,
  # which a program that links against it can load with dlopen without the
  # dynamic loader showing it.
  for path in $(cat ${closure}/store-paths)
  do
    if [ -n "$(find -L "$path" -type f \( -name '*.so' -o -name '*.so.*' \) -print -quit)" ]
    then
      echo "$path"
    fi
  done > shared-paths

  # Every output of a package found that holds a static archive, so that only
  # what can be is taken for compiled in.
  for path in ${lib.escapeShellArgs walk.packageOutputs}
  do
    if [ -n "$(find -L "$path" -type f -name '*.a' -print -quit 2> /dev/null)" ]
    then
      echo "$path"
    fi
  done > static-paths

  for path in "''${!objectCode[@]}"
  do
    echo "$path"
  done > object-paths
  for path in "''${!scripts[@]}"
  do
    echo "$path"
  done > script-paths

  licensure obligations \
    --manifest-file "$manifestPath" \
    --closure-file ${closure}/store-paths \
    --linked-file "$PWD/linked-paths" \
    --shared-file "$PWD/shared-paths" \
    --static-file "$PWD/static-paths" \
    --object-file "$PWD/object-paths" \
    --script-file "$PWD/script-paths" \
    --sources-dir ${sources} \
    --out-file "$out"
''
