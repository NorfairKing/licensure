# What the user writes, as the two stages read it: each part's entry split
# into what a part is and owes, and how that is met, with every key checked,
# so that a misspelt one fails rather than being silently ignored.
{ ours ? { }, parts ? { }, extraParts ? { }, actParts ? { } }:
let
  # What it takes of nixpkgs' lib, written out, so that this file can be
  # imported where no nixpkgs is available.
  filterAttrs = keep: set: builtins.removeAttrs set (builtins.filter (name: !(keep name set.${name})) (builtins.attrNames set));
  optionalAttrs = condition: set: if condition then set else { };
  optional = condition: element: if condition then [ element ] else [ ];
  unique = builtins.foldl' (kept: element: if builtins.elem element kept then kept else kept ++ [ element ]) [ ];

  only = import ./only.nix;

  # Why, which a declaration must say.
  reasonOf = where: set:
    set.reason or (throw "licensure: ${where}: say why in its reason");

  checkedOurs = only "ours" [ "packages" "copyrightHeld" "paths" ] ours;
  inherit (import ./derivations.nix) nameOf;
  said = checkedOurs.packages or [ ];
  # A list holds names, predicates on them, and derivations, each of which
  # stands for every package of its name, as entries name parts, so that
  # where two builds of a program run side by side, such as from two
  # revisions of one flake, either names both.
  isOurs =
    if builtins.isFunction said then said
    else name: builtins.any (pkg: if builtins.isFunction pkg then pkg name else if builtins.isAttrs pkg then nameOf pkg == name else pkg == name) said;

  noticeKeys = [ "noticeFiles" "licenseFiles" "spdxTexts" "texts" "inPartLicenseFiles" ];

  # [check:ref FulfilmentsFormat] Where a source can be fetched from, as an
  # entry says it, in the form a licenses page gives it, with every key
  # checked, and those a page cannot do without required.
  # Edits are not among its kinds, because only licensure records those.
  originOf = where: origin:
    let
      keys = {
        fetched = { required = [ "urls" ]; optional = [ "hash" "subpath" ]; };
        git = { required = [ "repository" "revision" ]; optional = [ "hash" "subpath" ]; };
        nixpkgs = { required = [ "revision" "path" ]; optional = [ ]; };
      };
      checked = only where (builtins.attrNames keys) origin;
      kinds = builtins.attrNames checked;
      kind = builtins.head kinds;
      said = only "${where}.${kind}" (keys.${kind}.required ++ keys.${kind}.optional) checked.${kind};
      unsaid = builtins.filter (key: !(said ? ${key})) keys.${kind}.required;
    in
    if builtins.length kinds != 1
    then throw "licensure: ${where}: say where it can be fetched from as one of fetched, git or nixpkgs"
    else if unsaid != [ ]
    then throw "licensure: ${where}.${kind}: say its ${builtins.concatStringsSep " and " unsaid}"
    else { ${kind} = said; };

  # The sources an entry gives, with where each it names can be fetched from
  # checked.
  sourcesOf = where: sources:
    let
      checked = only where [ "paths" "origins" "reason" ] sources;
    in
    checked // optionalAttrs (checked ? origins) {
      origins = builtins.mapAttrs (name: originOf "${where}.origins.\"${name}\"") checked.origins;
    };

  # A part's entry, as each stage reads it, by where it is written.
  entryOf = within: name: entry:
    let
      where = "${within}.${name}";
      checked = only where [ "versions" "onlyOutputs" "licenses" "choice" "use" "form" "opaque" "obligations" "cSources" "vendored" "notice" "sources" "isCompiledByGplCompatibleSoftware" "offersChangesUnderPartLicenses" ] entry;
      licenses = only "${where}.licenses" [ "are" "reason" ] (checked.licenses or { });
      choice = only "${where}.choice" [ "are" "reason" ] (checked.choice or { });
      form = only "${where}.form" [ "is" "reason" ] (checked.form or { });
      cSources = only "${where}.cSources" [ "own" "vendored" "unused" "reason" ] (checked.cSources or { });
      vendored = only "${where}.vendored" [ "code" "reason" ] (checked.vendored or { });
      notice = only "${where}.notice" [ "files" "excludedFiles" "text" "license" "copyright" "reason" ] (checked.notice or { });
      # A notice made of the SPDX text of its license, with its copyright,
      # which is the whole of its notice.
      spdxNotice =
        if !(notice ? license || notice ? copyright) then { }
        else if notice ? text || notice ? files || notice ? excludedFiles
        then throw "licensure: ${where}.notice: give either its license and copyright, or its text or files, as only one of them can be its notice"
        else if !(notice ? license && notice ? copyright)
        then throw "licensure: ${where}.notice: say both its license and its copyright, of which its notice is made"
        else { spdxNotice = { inherit (notice) license copyright; }; };
      obligations = only "${where}.obligations" [ "notice" "source" "networkSource" "reason" ] (checked.obligations or { });
      use = only "${where}.use" [ "is" "reason" ] (checked.use or { });
      cSourcesCode = map (code: only "${where}.cSources.vendored.${code.name or "?"}" ([ "name" "licenses" "files" ] ++ noticeKeys) code) (cSources.vendored or [ ]);
      vendoredCode = map (code: only "${where}.vendored.code.${code.name or "?"}" ([ "name" "licenses" "files" ] ++ noticeKeys) code) (vendored.code or [ ]);
      reasons = unique (
        optional (checked ? licenses) (reasonOf "${where}.licenses" licenses)
        ++ optional (checked ? cSources) (reasonOf "${where}.cSources" cSources)
      );
      part =
        filterAttrs (key: _: builtins.elem key [ "versions" "onlyOutputs" "opaque" "isCompiledByGplCompatibleSoftware" "offersChangesUnderPartLicenses" ]) checked
        // optionalAttrs (checked ? use) { inherit use; }
        // optionalAttrs (checked ? obligations) { inherit obligations; }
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
        // spdxNotice
        // optionalAttrs (notice ? reason) { inherit (notice) reason; }
        // optionalAttrs (checked ? sources) { sources = sourcesOf "${where}.sources" checked.sources; }
        // optionalAttrs (notices != { }) { vendored = notices; };
    in
    {
      # Each is null where the entry says nothing that stage reads, but an
      # entry that says nothing either stage reads, such as one of its
      # versions alone, goes to the first stage all the same, which fails on
      # it as one that changes nothing, rather than being dropped unseen.
      part = if removeAttrs part [ "versions" "onlyOutputs" ] != { } || fulfilment == { } then part else null;
      fulfilment = if fulfilment == { } then null else fulfilment // optionalAttrs (checked ? versions) { inherit (checked) versions; };
    };

  entries = builtins.mapAttrs (entryOf "parts") parts;

  # A part no walk finds, with what its entry says of it besides.
  extraOf = name: extra:
    let
      checked = only "extraParts.${name}" [ "version" "licenses" "use" "form" "obligations" "notice" "sources" "isCompiledByGplCompatibleSoftware" "offersChangesUnderPartLicenses" ] extra;
    in
    {
      listed = {
        inherit name;
        version = checked.version or (throw "licensure: extraParts.${name}: say its version");
        licenses = checked.licenses or (throw "licensure: extraParts.${name}: say its licenses");
        use = checked.use or (throw "licensure: extraParts.${name}: say in its use how it is used: static, dynamic, shipped, embedded or served");
      };
      entry = entryOf "parts" name (filterAttrs (key: _: builtins.elem key [ "form" "obligations" "notice" "sources" "isCompiledByGplCompatibleSoftware" "offersChangesUnderPartLicenses" ]) checked);
    };

  extras = builtins.mapAttrs
    (name: extra:
      if parts ? ${name}
      then throw "licensure: ${name} is in both parts and extraParts; say all of it in extraParts.${name}"
      else extraOf name extra)
    extraParts;

  # The own entries of each act, by its name, which say of a part what holds
  # in that act alone.
  # An extra part is held alike by every act, so all of it is said in its
  # entry in extraParts.
  actEntries = builtins.mapAttrs
    (act: own: builtins.mapAttrs
      (name: entry:
        if extraParts ? ${name}
        then throw "licensure: acts.${act}.parts.${name}: ${name} is an extra part, which every act holds alike; say all of it in extraParts.${name}"
        else entryOf "acts.${act}.parts" name entry)
      own)
    actParts;

  # What entries say to one stage, of each that says anything to it.
  saidOf = stage: split: filterAttrs (_: said: said != null) (builtins.mapAttrs (_: entry: entry.${stage}) split);
  # What the entries of extra parts say besides what lists them, of each that
  # says anything, as an extra part is listed whatever its entry says.
  extraSaidOf = stage: filterAttrs (_: said: said != { }) (saidOf stage (builtins.mapAttrs (_: extra: extra.entry) extras));
in
{
  inherit isOurs;
  # The names of what is ours, where they are a list, each of which must name
  # a package some act finds, but for those of derivations, which can be
  # given for what a NixOS system an act runs may hold, as they cannot be
  # misspelt.
  ourPackageNames = if builtins.isList said then builtins.filter builtins.isString said else [ ];
  # The derivations of what is ours, where the list names any, which strings
  # of a NixOS system an act runs can name.
  ourDerivations = if builtins.isList said then builtins.filter builtins.isAttrs said else [ ];
  copyrightHeld = checkedOurs.copyrightHeld or { };
  ourPaths = checkedOurs.paths or [ ];
  extraParts = map (extra: extra.listed) (builtins.attrValues extras);
  parts = saidOf "part" entries // extraSaidOf "part";
  fulfilments = saidOf "fulfilment" entries // extraSaidOf "fulfilment";
  # Each act's own entries, as parts and fulfilments are, by the act's name.
  actParts = builtins.mapAttrs (_: saidOf "part") actEntries;
  actFulfilments = builtins.mapAttrs (_: saidOf "fulfilment") actEntries;
}
