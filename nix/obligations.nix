# The first stage: what is distributed, how, under which licences, and so what
# we owe for it, as obligations.json.
# The build fails on any part whose licence the policy does not accept for how
# it is used, on anything in the runtime closure or loaded into an executable
# it cannot account for, and on any Haskell library compiling C that its
# cSources do not classify, reporting every problem of each kind at once.
# Each failure says what would resolve it, and an override, script or system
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
  # What is distributed. Always ours.
  packages
  # Packages whose store paths end up in the runtime closure without any
  # walked package taking them as an input, such as one spliced into a script.
  # [ref:Walk]
, extraRoots ? [ ]
  # Dependencies we hold the copyright of, by package name.
, isOurs ? _: false
, policy
  # What licensure cannot know, or knows wrong, about a part, by its name:
  # its licenses, whose the C is that it compiles, how it is used, how the
  # dependencies it vendors where no walk can see are accounted for, and what
  # it obliges us to.
, parts ? { }
  # Files in the bin directory of what is distributed that are not ELF
  # executables, such as wrapper scripts, by their name, each with why what
  # it runs is accounted for, such as being an ELF executable there too.
, scripts ? { }
  # Libraries that executables need from outside their RUNPATH, because the
  # system they run on provides them, such as a graphics driver, by soname,
  # each with why.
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

  # The source of every part, unpacked once for both stages: a part compiled
  # in whole, because what it compiles is found throughout, and only the
  # top-level files of anything else, because that is where licence files are
  # and some sources are large.
  sources = runCommand "licensure-sources"
    {
      nativeBuildInputs = [ jq zstd lzip unzip ];
      passAsFile = [ "manifest" ];
      inherit manifest;
    } ''
    unpack() {
      mkdir -p "$2"
      if [ -d "$1" ]
      then
        case "$3" in
          full) cp -r --no-preserve=mode "$1"/. "$2" ;;
          top) find "$1" -maxdepth 1 -type f -exec cp --no-preserve=mode -t "$2" {} + ;;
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
    for src in $(jq -r '.packages[] | select(.linkedIn and (.ours | not)) | .src // empty' "$manifestPath" | sort -u)
    do
      unpack "$src" "$out/$(basename "$src")" full
    done
    for path in $(cat ${closure}/store-paths)
    do
      src=$(jq -r --arg path "$path" 'first(.packages[] | select(.outputs | index($path)) | .src // empty) // empty' "$manifestPath")
      if [ -n "$src" ] && [ ! -e "$out/$(basename "$src")" ]
      then
        unpack "$src" "$out/$(basename "$src")" top
      fi
    done
  '';
in
runCommand "obligations.json"
{
  nativeBuildInputs = [ licensure binutils ];
  passAsFile = [ "manifest" ];
  inherit manifest;
  passthru = { inherit sources; inherit (walk) packages; };
} ''
  # Every shared object that the dynamic loader loads into one of the
  # executables, following NEEDED through RUNPATH, by its store path.
  # A NEEDED entry of an object without a RUNPATH is one the loader resolves
  # from what it has loaded already, such as glibc's own.
  declare -A seen
  declare -A scripts=(${lib.concatMapStrings (name: " [${lib.escapeShellArg name}]=1") (builtins.attrNames scripts)} )
  declare -A systemLibraries=(${lib.concatMapStrings (name: " [${lib.escapeShellArg name}]=1") (builtins.attrNames systemLibraries)} )
  declare -A used
  problems=()
  queue=()
  for package in ${lib.escapeShellArgs packages}
  do
    for file in "$package"/bin/* "$package"/bin/.[!.]*
    do
      if [ ! -e "$file" ]; then continue; fi
      # Anything else, such as a wrapper script, would hide what the program
      # it runs links, and so would let that pass as only shipped.
      if ! readelf --file-header "$file" > /dev/null 2>&1
      then
        name=$(basename "$file")
        if [ -n "''${scripts[$name]:-}" ]
        then
          used[scripts.$name]=1
        else
          problems+=("$file is not an ELF executable, so what it links cannot be found. If what it runs is accounted for otherwise, say why in scripts.$name.")
        fi
        continue
      fi
      queue+=("$(realpath "$file")")
    done
  done
  while [ ''${#queue[@]} -gt 0 ]
  do
    file="''${queue[0]}"
    queue=("''${queue[@]:1}")
    if [ -n "''${seen[$file]:-}" ]; then continue; fi
    seen[$file]=1
    dynamic=$(readelf --dynamic "$file" 2>/dev/null || true)
    runpath=$(sed -n 's/.*(\(RUNPATH\|RPATH\)).*\[\(.*\)\]/\2/p' <<< "$dynamic")
    for needed in $(sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p' <<< "$dynamic")
    do
      found=
      for dir in ''${runpath//:/ }
      do
        if [ -e "$dir/$needed" ]
        then
          found=$(realpath "$dir/$needed")
          break
        fi
      done
      if [ -n "$found" ]
      then
        queue+=("$found")
      elif [ -n "$runpath" ]
      then
        if [ -n "''${systemLibraries[$needed]:-}" ]
        then
          used[systemLibraries.$needed]=1
        else
          problems+=("$file needs $needed, which is in none of: $runpath. If the system it runs on provides it, say why in systemLibraries.\"$needed\".")
        fi
      fi
    done
  done
  for name in "''${!scripts[@]}"
  do
    if [ -z "''${used[scripts.$name]:-}" ]
    then
      problems+=("scripts.$name: no distributed package has a bin/$name that is not an ELF executable any more, so it can go.")
    fi
  done
  for name in "''${!systemLibraries[@]}"
  do
    if [ -z "''${used[systemLibraries.$name]:-}" ]
    then
      problems+=("systemLibraries.\"$name\": no executable needs it from outside its RUNPATH any more, so it can go.")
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

  licensure obligations \
    --manifest-file "$manifestPath" \
    --closure-file ${closure}/store-paths \
    --linked-file "$PWD/linked-paths" \
    --sources-dir ${sources} \
    --out-file "$out"
''
