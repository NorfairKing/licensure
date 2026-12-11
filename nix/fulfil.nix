# The second stage: what fulfils every obligation the first stage found, and
# so what a licences page lists, as licenses.json.
# The build fails on any obligation nothing fulfils, and on any fulfilment
# that fulfils nothing.
{ lib
, runCommand
, jq
, zstd
, lzip
, unzip
, spdx-license-list-data
, licensure
}:
{
  # What the first stage built.
  obligations
  # How an obligation is fulfilled where licensure cannot tell, by part name,
  # or by name@version for one version of it:
  # which licence files make its notice and which are about nothing
  # distributed, its notice outright, that its sources are all of it, and
  # where the notices of the code it vendors are.
, fulfilments ? { }
  # How licensure knows the obligations of parts many users distribute are
  # fulfilled, for those that fulfilments does not name. [ref:Known]
, knownFulfilments ? (import ./known.nix).fulfilments
  # The date by which every change made to a part before it was built was
  # made, as YYYY-MM-DD, which some licenses ask for with the changes: by
  # default that of the revision of nixpkgs, where its flake records it in
  # the version of its lib, and else none, so that a part whose licenses ask
  # for it fails until it is given.
, modificationDate ? lib.pipe lib.trivial.versionSuffix [
    (builtins.match "\\.([0-9]{4})([0-9]{2})([0-9]{2})\\..*")
    (date: if date == null then null else lib.concatStringsSep "-" date)
  ]
}:
let
  # A notice given outright as a file, by its store path, of a part or of the
  # code of others it holds.
  withTextPaths = builtins.mapAttrs
    (_: fulfilment: fulfilment
      // (if fulfilment ? text then { text = "${fulfilment.text}"; } else { })
      // (if fulfilment ? vendored then {
      vendored = builtins.mapAttrs
        (_: vendored: vendored // (if vendored ? texts then { texts = map (text: "${text}") vendored.texts; } else { }))
        fulfilment.vendored;
    } else { }));
  # [check:ref FulfilmentsFormat]
  fulfilmentsJSON = builtins.toJSON {
    spdxDir = "${spdx-license-list-data.text}/text";
    parts = withTextPaths fulfilments;
    known = withTextPaths knownFulfilments;
    modificationDate =
      if modificationDate == null || builtins.match "[0-9]{4}-[0-9]{2}-[0-9]{2}" modificationDate != null
      then modificationDate
      else throw "licensure: modificationDate is ${modificationDate}, but it must be a date as YYYY-MM-DD";
  };

  # The first stage unpacks only the top of the source of a part that is not
  # compiled in, so the files a fulfilment names deeper in it are extracted
  # here, from the source of every package of that name.
  namedFilesOf = fulfilment: lib.concatMap
    (vendored: (vendored.licenseFiles or [ ]) ++ (vendored.noticeFiles or [ ]))
    (builtins.attrValues (fulfilment.vendored or { }));
  extractions = lib.concatLists (lib.mapAttrsToList
    (name: fulfilment:
      map (src: { inherit src; files = namedFilesOf fulfilment; })
        (lib.unique (map (package: package.src)
          (builtins.filter (package: (package.name == name || "${package.name}@${package.version}" == name) && package.src != null) obligations.packages))))
    (lib.filterAttrs (_: fulfilment: namedFilesOf fulfilment != [ ]) (knownFulfilments // fulfilments)));
  sources = runCommand "licensure-sources-with-named-files"
    {
      nativeBuildInputs = [ jq zstd lzip unzip ];
      passAsFile = [ "extractions" ];
      extractions = builtins.toJSON extractions;
    } ''
    mkdir $out
    cp -as ${obligations.sources}/. $out/
    chmod -R u+w $out
    # A file that is not there is left out here and reported by licensure.
    jq -c '.[]' "$extractionsPath" | while read -r extraction
    do
      src=$(jq -r '.src' <<< "$extraction")
      dest="$out/$(basename "$src")"
      mkdir -p "$dest"
      mapfile -t files < <(jq -r '.files[]' <<< "$extraction")
      if [ -d "$src" ]
      then
        for file in "''${files[@]}"
        do
          if [ -e "$src/$file" ] && [ ! -e "$dest/$file" ]
          then
            mkdir -p "$dest/$(dirname "$file")"
            cp -L "$src/$file" "$dest/$file"
          fi
        done
      elif [[ "$src" == *.zip ]]
      then
        unzip -q -n "$src" "''${files[@]}" -d "$dest" || true
      else
        patterns=()
        for file in "''${files[@]}"; do patterns+=("*/$file"); done
        tar -xf "$src" -C "$dest" --skip-old-files --wildcards "''${patterns[@]}" || true
      fi
    done
  '';
in
runCommand "licenses.json"
{
  nativeBuildInputs = [ licensure ];
  passAsFile = [ "fulfilments" ];
  fulfilments = fulfilmentsJSON;
} ''
  licensure fulfil \
    --obligations-file ${obligations} \
    --fulfilments-file "$fulfilmentsPath" \
    --sources-dir ${sources} \
    --out-file "$out"
''
