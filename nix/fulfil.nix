# The second stage: what fulfils every obligation the first stage found, and
# so what a licences page lists, as licenses.json.
# The build fails on any obligation nothing fulfils, and on any fulfilment
# that fulfils nothing.
{ lib
, runCommand
, linkFarm
, zstd
, lzip
, unzip
, spdx-license-list-data
, path
, licensure
, licensure-store
}:
{
  # What the first stage built.
  obligations
  # How an obligation is fulfilled where licensure cannot tell, by part name,
  # or by name@version for one version of it:
  # which licence files make its notice and which are about nothing
  # distributed, its notice outright, or of the SPDX text of its license with
  # its copyright, its sources where they are not what
  # nixpkgs builds it from, and where the notices of the code it vendors are.
, fulfilments ? { }
  # The same, by the name of an act, of what holds in that act alone, which
  # replaces what fulfilments says as what the user says replaces what
  # licensure knows.
, actFulfilments ? { }
  # How licensure knows the obligations of parts many users distribute are
  # fulfilled, for those that fulfilments does not name. [ref:Known]
, knownFulfilments ? (import ./known.nix).fulfilments
  # The date by which every change to a part before it was built was made,
  # which some licenses ask for with the changes.
  # It is a YYYY-MM-DD date or a flake's lastModifiedDate.
  # By default it is read from lib.trivial.versionSuffix, where nixpkgs' flake
  # records it; without it, a part whose licenses ask for the date fails until
  # it is given.
, modificationDate ? lib.pipe lib.trivial.versionSuffix [
    (builtins.match "\\.([0-9]{4})([0-9]{2})([0-9]{2})\\..*")
    (date: if date == null then null else lib.concatStringsSep "-" date)
  ]
  # The revision of nixpkgs, by which a licenses page points at a file of
  # nixpkgs that a fulfilment gives as a source.
, nixpkgsRevision ? lib.trivial.revisionWithDefault null
}:
let
  inherit (import ./origins.nix { inherit lib path nixpkgsRevision; }) sourceOf mirrors patchNormalisation;
  # The notice of each part whose fulfilment says to make it of the SPDX text
  # of its license, with its copyright, by the name of the part.
  noticesOf = fulfilments: builtins.mapAttrs
    (name: fulfilment: runCommand (lib.strings.sanitizeDerivationName "${name}-notice")
      {
        nativeBuildInputs = [ licensure ];
        inherit (fulfilment.spdxNotice) copyright;
        passAsFile = [ "copyright" ];
      } ''
      licensure notice \
        --license ${lib.escapeShellArg fulfilment.spdxNotice.license} \
        --text-dir ${spdx-license-list-data.text}/text \
        --template-dir ${spdx-license-list-data.template}/template \
        --copyright-file "$copyrightPath" \
        --out-file "$out"
    '')
    (lib.filterAttrs (_: fulfilment: fulfilment ? spdxNotice) fulfilments);
  # A notice given outright as a file, by its store path, of a part or of the
  # code of others it holds, and the sources a fulfilment gives, with where
  # each can be fetched.
  withPaths = fulfilments: builtins.mapAttrs
    (name: fulfilment: removeAttrs fulfilment [ "spdxNotice" ]
      // (if fulfilment ? text then { text = "${fulfilment.text}"; } else { })
      // (if fulfilment ? spdxNotice then { text = "${(noticesOf fulfilments).${name}}"; } else { })
      // (if fulfilment.sources.paths or null != null then { sources = fulfilment.sources // { paths = map sourceOf fulfilment.sources.paths; }; } else { })
      // (if fulfilment ? vendored then {
      vendored = builtins.mapAttrs
        (_: vendored: vendored // (if vendored ? texts then { texts = map (text: "${text}") vendored.texts; } else { }))
        fulfilment.vendored;
    } else { }))
    fulfilments;
  # [check:ref FulfilmentsFormat]
  fulfilmentsJSON = builtins.toJSON {
    spdxDir = "${spdx-license-list-data.text}/text";
    parts = withPaths fulfilments;
    acts = builtins.mapAttrs (_: withPaths) actFulfilments;
    known = withPaths knownFulfilments;
    inherit mirrors patchNormalisation;
    modificationDate =
      let
        # A flake's lastModifiedDate, as YYYYMMDDhhmmss.
        flakeDate = builtins.match "([0-9]{4})([0-9]{2})([0-9]{2})[0-9]{6}" modificationDate;
      in
      if modificationDate == null || builtins.match "[0-9]{4}-[0-9]{2}-[0-9]{2}" modificationDate != null
      then modificationDate
      else if flakeDate != null
      then lib.concatStringsSep "-" flakeDate
      else throw "licensure: modificationDate is ${modificationDate}, but it must be a date as YYYY-MM-DD, or a flake's lastModifiedDate";
  };

  # The first stage unpacks only the top level of every source but a Haskell
  # package's, so the license files a fulfilment names below the root, and
  # every file it names for vendored code, are extracted here, from the source
  # of every package of that name.
  # [check:ref BelowRoot]
  namedFilesOf = fulfilment: builtins.filter (lib.hasInfix "/") (fulfilment.licenseFiles or [ ]) ++ lib.concatMap
    (vendored: (vendored.licenseFiles or [ ]) ++ (vendored.noticeFiles or [ ]))
    (builtins.attrValues (fulfilment.vendored or { }));
  # Of both what licensure knows and the user's, as either may say where a
  # part's notice is.
  extractionsOf = named: lib.concatLists (lib.mapAttrsToList
    (name: fulfilment:
      map (src: { inherit src; files = namedFilesOf fulfilment; })
        (lib.unique (map (package: package.src)
          (builtins.filter (package: (package.name == name || "${package.name}@${package.version}" == name) && package.src != null) obligations.packages))))
    (lib.filterAttrs (_: fulfilment: namedFilesOf fulfilment != [ ]) named));
  extractions = lib.concatMap extractionsOf ([ knownFulfilments fulfilments ] ++ builtins.attrValues actFulfilments);
  unpack = import ./unpack.nix { inherit lib runCommand zstd lzip unzip licensure-store; };
  # Each source with the files named of it, by its store path, which the
  # second stage reads in place of what the first stage unpacked of it.
  extracted = builtins.mapAttrs
    (src: ofSource: unpack.extractedOf {
      inherit (builtins.head ofSource) src;
      files = lib.concatMap (extraction: extraction.files) ofSource;
      unpacked = obligations.unpackedSources.${src} or null;
    })
    (builtins.groupBy (extraction: builtins.unsafeDiscardStringContext extraction.src) extractions);
  inherit (import ./derivations.nix) sourceEntryOf;
  # [check:ref SourcesLayout]
  sources = linkFarm "licensure-sources-with-named-files" (lib.mapAttrs' (src: unpacked: lib.nameValuePair (sourceEntryOf src) unpacked) (obligations.unpackedSources // extracted));
in
runCommand "licenses.json"
{
  nativeBuildInputs = [ licensure ];
  passAsFile = [ "fulfilments" ];
  # The notices made of the SPDX texts of licenses, so that a check can build
  # one alone, as a failure to make one fails this before it runs.
  passthru = { inherit sources extracted; notices = noticesOf fulfilments; };
  fulfilments = fulfilmentsJSON;
} ''
  licensure fulfil \
    --obligations-file ${obligations} \
    --fulfilments-file "$fulfilmentsPath" \
    --sources-dir ${sources} \
    --out-file "$out"
''
