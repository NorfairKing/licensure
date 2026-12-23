# The packages that derivations are, where all that names them is their .drv
# files, as a store path in a string does, found among the packages of a
# nixpkgs by the name nixpkgs builds each under, and kept only where one is
# that very derivation.
# nixpkgs names a package after its attribute or its upstream, so one is
# looked for:
# - at the attribute of its name, or of its name in camel case;
# - among the packages of Perl, which nixpkgs names after the Perl it builds
#   them for and their module, without its dashes;
# - at each attribute whose name ends in its name, with underscores taken as
#   dashes, as nixpkgs names programs of a project after it, such as
#   prometheus-node-exporter, which its upstream names node_exporter.
nixpkgs:
let
  inherit (import ./derivations.nix) keyOf;
  inherit (nixpkgs) lib;

  # Whether a value is the derivation of the given .drv file, but for what
  # fails to evaluate, such as an alias nixpkgs keeps only to say it is gone.
  isOf = drvPath: value:
    let
      tried = builtins.tryEval (lib.isDerivation value && keyOf value == drvPath);
    in
    tried.success && tried.value;

  dashed = name: lib.toLower (builtins.replaceStrings [ "_" ] [ "-" ] name);
  # The attributes of nixpkgs whose names have a dash, by each ending of
  # their names after a dash, so that the name of a program matches no
  # attribute that merely ends in the same letters, and one without a dash
  # matches only by its whole name.
  byEnding =
    let
      endingsOf = attribute:
        let
          parts = builtins.filter builtins.isString (builtins.split "-" (dashed attribute));
        in
        map (from: { name = builtins.concatStringsSep "-" (lib.drop from parts); value = attribute; }) (lib.range 1 (builtins.length parts - 1));
    in
    builtins.groupBy (ending: ending.name) (builtins.concatMap endingsOf (builtins.filter (lib.hasInfix "-") (builtins.attrNames nixpkgs)));

  perlPrefix = "perl${nixpkgs.perl.version}-";

  nameOf = drvPath: (builtins.parseDrvName (lib.removeSuffix ".drv" (builtins.substring 33 (-1) (baseNameOf drvPath)))).name;
  attempt = drvPath: set: attribute:
    let
      found = builtins.tryEval (set.${attribute} or null);
    in
    if found.success && isOf drvPath found.value then [ found.value ] else [ ];
in
drvPath:
let
  name = nameOf drvPath;
  exact = attempt drvPath nixpkgs name;
  # As nixpkgs writes some names in camel case, such as sqitchPg.
  camel =
    let
      parts = builtins.filter builtins.isString (builtins.split "-" name);
      capitalised = part: lib.toUpper (builtins.substring 0 1 part) + builtins.substring 1 (-1) part;
    in
    if builtins.length parts > 1
    then attempt drvPath nixpkgs (lib.concatStrings ([ (builtins.head parts) ] ++ map capitalised (builtins.tail parts)))
    else [ ];
  perl =
    if lib.hasPrefix perlPrefix name
    then attempt drvPath nixpkgs.perlPackages (builtins.replaceStrings [ "-" ] [ "" ] (lib.removePrefix perlPrefix name))
    else [ ];
  ending = builtins.concatMap (found: attempt drvPath nixpkgs found.value) (byEnding.${dashed name} or [ ]);
in
if exact != [ ] then exact
else if camel != [ ] then camel
else if perl != [ ] then perl
else lib.take 1 ending
