# The first stage: what is distributed, how, under which licences, and so what
# we owe for it, as obligations.json.
# The build fails on any part whose licence the policy does not accept for how
# it is used, on anything in the runtime closure or loaded into an executable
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
}:
{
  # What is distributed, which isOurs must say we hold the copyright of.
  packages
  # Packages whose store paths end up in the runtime closure without any
  # walked package taking them as an input, such as one spliced into a script.
  # [ref:Walk]
, extraRoots ? [ ]
  # Packages we hold the copyright of, by package name.
, isOurs ? _: false
, policy
  # What licensure cannot know, or knows wrong, about a part, by its name:
  # its licenses, whose the foreign sources are that a Haskell library
  # compiles, what code of other projects anything else holds, how it is used,
  # how the dependencies it vendors where no walk can see are accounted for,
  # and what it obliges us to.
, parts ? { }
  # Files in what is distributed that hide what they make the dynamic loader
  # load: executables that are not ELF files, such as wrapper scripts, and ELF
  # files that set LD_LIBRARY_PATH or LD_PRELOAD, as binary wrappers can, by
  # their path inside their package, each with why what they run is accounted
  # for, such as being distributed too.
, wrappers ? { }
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
  walk = import ./walk.nix { inherit lib; } {
    inherit packages isOurs;
    # nixpkgs' glibc refers to these by store path from libc.so, which no
    # metadata leads to, so everything that links against glibc has them in
    # its runtime closure.
    extraRoots = extraRoots ++ [ libidn2 libunistring ];
  };

  # [check:ref ManifestFormat]
  manifest = builtins.toJSON {
    inherit policy parts extraParts;
    known = knownParts;
    inherit (walk) packages opaque;
  };

  closure = closureInfo { rootPaths = packages; };

  # The parts that an override says are compiled in, which no walk finds so,
  # such as a compiler whose runtime is.
  compiledInByOverride = builtins.attrNames (lib.filterAttrs
    (_: part: (part.use.is or null) == "static")
    (knownParts // parts));

  # The source of every part, unpacked once for both stages: a part that can
  # be compiled in whole, because what it compiles is found throughout, and
  # only the top-level files of anything else, because that is where licence
  # files are and some sources are large.
  sources = runCommand "licensure-sources"
    {
      nativeBuildInputs = [ jq zstd lzip unzip ];
      passAsFile = [ "manifest" ];
      inherit manifest;
      compiledIn = builtins.toJSON compiledInByOverride;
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
          top) tar -xf "$1" -C "$2" --wildcards --exclude="*/*/*" ;;
        esac
      fi
    }
    mkdir $out
    for src in $(jq -r --argjson compiledIn "$compiledIn" '.packages[] | select(.linkedIn or .haskell or (.name as $name | $compiledIn | index($name))) | .src // empty' "$manifestPath" | sort -u)
    do
      unpack "$src" "$out/$(basename "$src")" full
    done
    for path in $(cat ${closure}/store-paths)
    do
      src=$(jq -r --arg path "$path" 'first(.packages[] | select(.outputs | map(.path) | index($path)) | .src // empty) // empty' "$manifestPath")
      if [ -n "$src" ] && [ ! -e "$out/$(basename "$src")" ]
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
  declare -A wrappers=(${shellSet wrappers} )
  declare -A systemLibraries=(${shellSet systemLibraries} )
  declare -A used
  problems=()

  # Every ELF file of what is distributed is traced, and every other
  # executable must be a wrapper someone accounted for, because it would hide
  # what the program it runs loads, and so let that pass as only shipped.
  # So must an ELF file that sets what the dynamic loader loads.
  queue=()
  for package in ${lib.escapeShellArgs packages}
  do
    while IFS= read -r -d $'\0' file
    do
      name=''${file#"$package"/}
      if ! header=$(readelf --wide --file-header "$file" 2> /dev/null)
      then
        if [ -x "$file" ]
        then
          if [ -n "''${wrappers[$name]:-}" ]
          then
            used[wrappers.$name]=1
          else
            problems+=("$file is not an ELF file, so what it makes the dynamic loader load cannot be found. If what it runs is accounted for otherwise, say why in wrappers.\"$name\".")
          fi
        fi
        continue
      fi
      case "$(sed -n 's/^ *Type: *\([A-Z]*\).*/\1/p' <<< "$header")" in
        EXEC|DYN) ;;
        *) continue ;;
      esac
      if grep --quiet --text --fixed-strings --regexp=LD_LIBRARY_PATH --regexp=LD_PRELOAD "$file"
      then
        if [ -n "''${wrappers[$name]:-}" ]
        then
          used[wrappers.$name]=1
        else
          problems+=("$file names LD_LIBRARY_PATH or LD_PRELOAD, as a binary wrapper that sets them does, so what it makes the dynamic loader load cannot be found. If that is accounted for otherwise, say why in wrappers.\"$name\".")
        fi
      fi
      queue+=("$(realpath "$file")"'||')
    done < <(find -L "$package" -type f -print0)
  done
  if [ ''${#queue[@]} -eq 0 ] && [ ''${#wrappers[@]} -eq 0 ]
  then
    problems+=("No ELF file is distributed, so nothing it makes the dynamic loader load can be found.")
  fi

  # Every shared object that the dynamic loader loads into what is
  # distributed, by its store path, searching as the loader does: an object
  # already loaded by its soname, then the DT_RPATH of an object without a
  # DT_RUNPATH and of those that loaded it, then its DT_RUNPATH, then the
  # directory of the program interpreter.
  # Each entry of the queue is a file, the DT_RPATH it inherits and the
  # directory of its interpreter, separated by bars.
  declare -A seen
  declare -A sonames
  unresolved=()
  while [ ''${#queue[@]} -gt 0 ]
  do
    IFS='|' read -r file inherited defaults <<< "''${queue[0]}"
    queue=("''${queue[@]:1}")
    if [ -n "''${seen[$file]:-}" ]; then continue; fi
    seen[$file]=1
    if ! dynamic=$(readelf --wide --dynamic "$file" 2>&1) || ! headers=$(readelf --wide --program-headers "$file" 2>&1)
    then
      problems+=("readelf could not read $file, so what it makes the dynamic loader load cannot be found: $dynamic $headers")
      continue
    fi
    interpreter=$(sed -n 's/.*\[Requesting program interpreter: \(.*\)\]/\1/p' <<< "$headers")
    if [ -n "$interpreter" ]
    then
      defaults=$(dirname "$interpreter")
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
        queue+=("$found"'|'"$passed"'|'"$defaults")
      else
        unresolved+=("$file"'|'"$needed"'|'"$search")
      fi
    done
  done
  # One loaded later, by its soname, is what the loader finds first.
  for entry in "''${unresolved[@]}"
  do
    IFS='|' read -r file needed search <<< "$entry"
    if [ -n "''${sonames[$needed]:-}" ]; then continue; fi
    if [ -n "''${systemLibraries[$needed]:-}" ]
    then
      used[systemLibraries.$needed]=1
    else
      problems+=("$file needs $needed, which is in none of: $search. If the system it runs on provides it, say why in systemLibraries.\"$needed\".")
    fi
  done

  for name in "''${!wrappers[@]}"
  do
    if [ -z "''${used[wrappers.$name]:-}" ]
    then
      problems+=("wrappers.\"$name\": no distributed package has such a file that hides what it makes the dynamic loader load any more, so it can go.")
    fi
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

  for file in "''${!seen[@]}"
  do
    cut -d/ -f1-4 <<< "$file"
  done | sort -u > linked-paths

  # Every store path of the runtime closure that holds a shared library,
  # which a program can load with dlopen, so that it is held to what is
  # accepted for what is loaded unless someone says it is not.
  for path in $(cat ${closure}/store-paths)
  do
    if [ -n "$(find -L "$path" -type f \( -name '*.so' -o -name '*.so.*' \) -print -quit)" ]
    then
      echo "$path"
    fi
  done > shared-paths

  licensure obligations \
    --manifest-file "$manifestPath" \
    --closure-file ${closure}/store-paths \
    --linked-file "$PWD/linked-paths" \
    --shared-file "$PWD/shared-paths" \
    --sources-dir ${sources} \
    --out-file "$out"
''
