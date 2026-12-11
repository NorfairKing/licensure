# The one builder to call: what is distributed, what is ours, what we do with
# it and for whom, and what licensure cannot know about each part, in one
# place.
# It builds licenses.json, with obligations.json, what its first stage
# writes, as its obligations.
#
# It hands each part's entry to the two stages it is made of, the first of
# which reads what a part is and owes, and the second how that is met.
{ lib, obligations, fulfil }:
{
  # What is distributed.
  packages
  # Packages whose store paths end up in the runtime closure without any
  # walked package taking them as an input, such as one spliced into a script.
, extraRoots ? [ ]
  # What is ours: packages we build, as a list of names or a predicate on
  # them, packages whose whole copyright we hold, each with how we know, and
  # store paths in the runtime closure that are files of our own.
, ours ? { }
  # What we do with what is distributed, and for whom.
, policy
  # What licensure cannot know, or knows wrong, about each part, by its name,
  # or by name@version for one version of it.
, parts ? { }
  # Libraries that are needed from outside the search path of the dynamic
  # loader, because the system provides them, by soname, each with why.
, systemLibraries ? { }
  # What licensure knows about parts many users distribute. [ref:Known]
, known ? import ./known.nix
}:
let
  ourPackages = ours.packages or [ ];
  isOurs = if builtins.isFunction ourPackages then ourPackages else name: builtins.elem name ourPackages;

  # What of an entry says what a part is and owes, which the first stage
  # reads.
  partKeys = [ "versions" "onlyOutputs" "licenses" "choice" "cSources" "obligations" "use" "opaque" ];
  # What of an entry says how what a part owes is met, which the second stage
  # reads.
  fulfilmentKeys = [ "licenseFiles" "excludedLicenseFiles" "text" "sources" ];

  # The name of a part an entry is about, and the version, if its key names
  # one.
  keyed = key:
    let
      at = builtins.match "(.*)@([^@]*)" key;
    in
    if at == null then { name = key; version = null; } else { name = builtins.elemAt at 0; version = builtins.elemAt at 1; };

  # What an entry says to the first stage, under the part's name, scoped to
  # the version its key names.
  partOf = key: entry:
    let
      inherit (keyed key) version;
      vendored = entry.vendored or { };
      declared = lib.filterAttrs (field: _: builtins.elem field [ "code" "reason" ]) vendored;
      override =
        lib.filterAttrs (field: _: builtins.elem field partKeys) entry
        // lib.optionalAttrs (declared != { }) { vendored = declared; }
        // lib.optionalAttrs ((entry ? licenses || entry ? cSources) && entry ? reason) { inherit (entry) reason; };
    in
    lib.optionalAttrs (override != { } && !(entry ? extra)) (override // lib.optionalAttrs (version != null) { versions = [ version ]; });

  # What an entry says to the second stage, under its own key: where the
  # notices of a part and of the code of others it holds are, and that its
  # sources are all of it.
  fulfilmentOf = entry:
    let
      notices = lib.filterAttrs (field: _: !(builtins.elem field [ "code" "reason" ])) (entry.vendored or { });
    in
    lib.filterAttrs (field: _: builtins.elem field fulfilmentKeys) entry
    // lib.optionalAttrs (notices != { }) { vendored = notices; }
    // lib.optionalAttrs ((entry ? licenseFiles || entry ? excludedLicenseFiles || entry ? text) && entry ? reason) { inherit (entry) reason; };

  partEntries = lib.mapAttrsToList (key: entry: { inherit key entry; }) parts;

  overrides =
    let
      named = builtins.filter ({ value, ... }: value != { }) (map ({ key, entry }: { name = (keyed key).name; value = partOf key entry; }) partEntries);
      names = map ({ name, ... }: name) named;
    in
    if lib.length (lib.unique names) != lib.length names
    then throw "licensure: parts: more than one entry says what a part of the same name is or owes; give one entry with its versions instead: ${lib.concatStringsSep ", " (lib.unique (builtins.filter (name: lib.count (other: other == name) names > 1) names))}"
    else builtins.listToAttrs named;

  fulfilments = lib.filterAttrs (_: fulfilment: fulfilment != { }) (lib.mapAttrs (_: fulfilmentOf) parts);

  # Parts no walk finds, such as a web asset fetched with fetchurl, each with
  # what an entry says of it besides.
  extraParts = lib.mapAttrsToList
    (name: entry: { inherit name; inherit (entry.extra) version licenses use; })
    (lib.filterAttrs (_: entry: entry ? extra) parts);
  extraOverrides = lib.mapAttrs
    (_: entry: lib.filterAttrs (field: _: builtins.elem field partKeys) entry)
    (lib.filterAttrs (_: entry: entry ? extra) parts);

  firstStage = obligations {
    inherit packages extraRoots isOurs policy systemLibraries extraParts;
    copyrightHeld = ours.copyrightHeld or { };
    ourPaths = ours.paths or [ ];
    parts = overrides // lib.filterAttrs (_: override: override != { }) extraOverrides;
    knownParts = known.parts;
  };
in
fulfil
  {
    obligations = firstStage;
    inherit fulfilments;
    knownFulfilments = known.fulfilments;
  } // {
  obligations = firstStage;
}
