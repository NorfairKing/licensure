# What the user writes, as the two stages read it: each part's entry split
# into what a part is and owes, and how that is met, with every key checked,
# so that a misspelt one fails rather than being silently ignored.
{ lib }:
{ ours ? { }, parts ? { }, extraParts ? { } }:
let
  # The attribute set, unchanged, if it holds only the keys given, and
  # otherwise a failure that names where and what.
  only = where: keys: set:
    let
      unknown = lib.subtractLists keys (builtins.attrNames set);
    in
    if unknown == [ ] then set
    else throw "licensure: ${where}: unknown ${if lib.length unknown == 1 then "key" else "keys"} ${lib.concatStringsSep ", " unknown}; the keys it takes are ${lib.concatStringsSep ", " keys}";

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
      reasons = lib.unique (
        lib.optional (checked ? licenses) (reasonOf "${where}.licenses" licenses)
        ++ lib.optional (checked ? cSources) (reasonOf "${where}.cSources" cSources)
      );
      part =
        lib.filterAttrs (key: _: builtins.elem key [ "versions" "onlyOutputs" "use" "opaque" "obligations" ]) checked
        // lib.optionalAttrs (checked ? licenses) { licenses = licenses.are; }
        // lib.optionalAttrs (checked ? choice) { choice = { licenses = choice.are; reason = reasonOf "${where}.choice" choice; }; }
        // lib.optionalAttrs (checked ? form) {
          form = {
            is = form.is or (throw "licensure: ${where}.form: say in its is which form it is in: source, object or both");
            reason = reasonOf "${where}.form" form;
          };
        }
        // lib.optionalAttrs (checked ? cSources) {
          cSources = removeAttrs cSources [ "reason" "vendored" ]
          // { vendored = map (code: { inherit (code) name licenses files; }) cSourcesCode; };
        }
        // lib.optionalAttrs (checked ? vendored) {
          vendored = {
            code = map (code: { inherit (code) name licenses; } // lib.optionalAttrs (code ? files) { inherit (code) files; }) vendoredCode;
            reason = reasonOf "${where}.vendored" vendored;
          };
        }
        // lib.optionalAttrs (reasons != [ ]) { reason = lib.concatStringsSep " " reasons; };
      # Where the notice of each project's code it holds is.
      notices = lib.filterAttrs (_: found: found != { }) (builtins.listToAttrs (map
        (code: { inherit (code) name; value = lib.filterAttrs (key: _: builtins.elem key noticeKeys) code; })
        (cSourcesCode ++ vendoredCode)));
      fulfilment =
        lib.optionalAttrs (notice ? files) { licenseFiles = notice.files; }
        // lib.optionalAttrs (notice ? excludedFiles) { excludedLicenseFiles = notice.excludedFiles; }
        // lib.optionalAttrs (notice ? text) { inherit (notice) text; }
        // lib.optionalAttrs (notice ? reason) { inherit (notice) reason; }
        // lib.optionalAttrs (checked ? sources) { sources = only "${where}.sources" [ "paths" "reason" ] checked.sources; }
        // lib.optionalAttrs (notices != { }) { vendored = notices; };
    in
    {
      part = lib.optionalAttrs (removeAttrs part [ "versions" "onlyOutputs" ] != { }) part;
      fulfilment = lib.optionalAttrs (fulfilment != { }) (fulfilment // lib.optionalAttrs (checked ? versions) { inherit (checked) versions; });
    };

  entries = lib.mapAttrs entryOf parts;

  # A part no walk finds, with what its entry says of it besides.
  extraOf = name: extra:
    let
      checked = only "extraParts.${name}" [ "version" "licenses" "use" "form" "obligations" "notice" "sources" ] extra;
    in
    {
      listed = { inherit name; inherit (checked) version licenses use; };
      entry = entryOf name (lib.filterAttrs (key: _: builtins.elem key [ "form" "obligations" "notice" "sources" ]) checked);
    };

  extras = lib.mapAttrs extraOf extraParts;
in
{
  inherit isOurs;
  copyrightHeld = checkedOurs.copyrightHeld or { };
  ourPaths = checkedOurs.paths or [ ];
  extraParts = map (extra: extra.listed) (builtins.attrValues extras);
  parts = lib.filterAttrs (_: part: part != { }) (lib.mapAttrs (_: entry: entry.part) entries // lib.mapAttrs (_: extra: extra.entry.part) extras);
  fulfilments = lib.filterAttrs (_: fulfilment: fulfilment != { }) (lib.mapAttrs (_: entry: entry.fulfilment) entries // lib.mapAttrs (_: extra: extra.entry.fulfilment) extras);
}
