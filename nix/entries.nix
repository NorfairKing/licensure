# What the user writes, as the two stages read it: each part's entry split
# into what a part is and owes, and how that is met, with every key checked,
# so that a misspelt one fails rather than being silently ignored.
{ ours ? { }, parts ? { }, extraParts ? { } }:
let
  # What it takes of nixpkgs' lib, written out, so that nix/known.nix, which has
  # no nixpkgs to import, can split entries too.
  filterAttrs = keep: set: builtins.removeAttrs set (builtins.filter (name: !(keep name set.${name})) (builtins.attrNames set));
  optionalAttrs = condition: set: if condition then set else { };
  optional = condition: element: if condition then [ element ] else [ ];
  subtractLists = removed: builtins.filter (element: !(builtins.elem element removed));
  unique = builtins.foldl' (kept: element: if builtins.elem element kept then kept else kept ++ [ element ]) [ ];

  # The attribute set, unchanged, if it holds only the keys given, and
  # otherwise a failure that names where and what.
  only = where: keys: set:
    let
      unknown = subtractLists keys (builtins.attrNames set);
    in
    if unknown == [ ] then set
    else throw "licensure: ${where}: unknown ${if builtins.length unknown == 1 then "key" else "keys"} ${builtins.concatStringsSep ", " unknown}; the keys it takes are ${builtins.concatStringsSep ", " keys}";

  # Why, which a declaration must say.
  reasonOf = where: set:
    set.reason or (throw "licensure: ${where}: say why in its reason");

  checkedOurs = only "ours" [ "packages" "copyrightHeld" "paths" ] ours;
  ourPackages = checkedOurs.packages or [ ];
  isOurs = if builtins.isFunction ourPackages then ourPackages else name: builtins.elem name ourPackages;

  noticeKeys = [ "noticeFiles" "licenseFiles" "spdxTexts" "texts" "inPartLicenseFiles" ];

  # A part's entry, as each stage reads it.
  entryOf = name: entry:
    let
      where = "parts.${name}";
      checked = only where [ "versions" "onlyOutputs" "licenses" "choice" "use" "form" "opaque" "obligations" "cSources" "vendored" "notice" "sources" ] entry;
      licenses = only "${where}.licenses" [ "are" "reason" ] (checked.licenses or { });
      choice = only "${where}.choice" [ "are" "reason" ] (checked.choice or { });
      form = only "${where}.form" [ "is" "reason" ] (checked.form or { });
      cSources = only "${where}.cSources" [ "own" "vendored" "unused" "reason" ] (checked.cSources or { });
      vendored = only "${where}.vendored" [ "code" "reason" ] (checked.vendored or { });
      notice = only "${where}.notice" [ "files" "excludedFiles" "text" "reason" ] (checked.notice or { });
      cSourcesCode = map (code: only "${where}.cSources.vendored.${code.name or "?"}" ([ "name" "licenses" "files" ] ++ noticeKeys) code) (cSources.vendored or [ ]);
      vendoredCode = map (code: only "${where}.vendored.code.${code.name or "?"}" ([ "name" "licenses" "files" ] ++ noticeKeys) code) (vendored.code or [ ]);
      reasons = unique (
        optional (checked ? licenses) (reasonOf "${where}.licenses" licenses)
        ++ optional (checked ? cSources) (reasonOf "${where}.cSources" cSources)
      );
      part =
        filterAttrs (key: _: builtins.elem key [ "versions" "onlyOutputs" "use" "opaque" "obligations" ]) checked
        // optionalAttrs (checked ? licenses) { licenses = licenses.are; }
        // optionalAttrs (checked ? choice) { choice = { licenses = choice.are; reason = reasonOf "${where}.choice" choice; }; }
        // optionalAttrs (checked ? form) {
          form = {
            is = form.is or (throw "licensure: ${where}.form: say in its is which form it is in: source, object or both");
            reason = reasonOf "${where}.form" form;
          };
        }
        // optionalAttrs (checked ? cSources) {
          cSources = removeAttrs cSources [ "reason" "vendored" ]
          // { vendored = map (code: { inherit (code) name licenses files; }) cSourcesCode; };
        }
        // optionalAttrs (checked ? vendored) {
          vendored = {
            code = map (code: { inherit (code) name licenses; } // optionalAttrs (code ? files) { inherit (code) files; }) vendoredCode;
            reason = reasonOf "${where}.vendored" vendored;
          };
        }
        // optionalAttrs (reasons != [ ]) { reason = builtins.concatStringsSep " " reasons; };
      # Where the notice of each project's code it holds is.
      notices = filterAttrs (_: found: found != { }) (builtins.listToAttrs (map
        (code: { inherit (code) name; value = filterAttrs (key: _: builtins.elem key noticeKeys) code; })
        (cSourcesCode ++ vendoredCode)));
      fulfilment =
        optionalAttrs (notice ? files) { licenseFiles = notice.files; }
        // optionalAttrs (notice ? excludedFiles) { excludedLicenseFiles = notice.excludedFiles; }
        // optionalAttrs (notice ? text) { inherit (notice) text; }
        // optionalAttrs (notice ? reason) { inherit (notice) reason; }
        // optionalAttrs (checked ? sources) { sources = only "${where}.sources" [ "paths" "reason" ] checked.sources; }
        // optionalAttrs (notices != { }) { vendored = notices; };
    in
    {
      part = optionalAttrs (removeAttrs part [ "versions" "onlyOutputs" ] != { }) part;
      fulfilment = optionalAttrs (fulfilment != { }) (fulfilment // optionalAttrs (checked ? versions) { inherit (checked) versions; });
    };

  entries = builtins.mapAttrs entryOf parts;

  # A part no walk finds, with what its entry says of it besides.
  extraOf = name: extra:
    let
      checked = only "extraParts.${name}" [ "version" "licenses" "use" "form" "obligations" "notice" "sources" ] extra;
    in
    {
      listed = { inherit name; inherit (checked) version licenses use; };
      entry = entryOf name (filterAttrs (key: _: builtins.elem key [ "form" "obligations" "notice" "sources" ]) checked);
    };

  extras = builtins.mapAttrs extraOf extraParts;
in
{
  inherit isOurs;
  copyrightHeld = checkedOurs.copyrightHeld or { };
  ourPaths = checkedOurs.paths or [ ];
  extraParts = map (extra: extra.listed) (builtins.attrValues extras);
  parts = filterAttrs (_: part: part != { }) (builtins.mapAttrs (_: entry: entry.part) entries // builtins.mapAttrs (_: extra: extra.entry.part) extras);
  fulfilments = filterAttrs (_: fulfilment: fulfilment != { }) (builtins.mapAttrs (_: entry: entry.fulfilment) entries // builtins.mapAttrs (_: extra: extra.entry.fulfilment) extras);
}
