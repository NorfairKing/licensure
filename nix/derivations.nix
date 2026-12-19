# How licensure tells packages apart, names them, and reads their attributes,
# the same wherever it does.
{
  # A package by its derivation, which tells apart packages of the same name.
  keyOf = pkg: builtins.unsafeDiscardStringContext pkg.drvPath;

  # A package's name without its version, by which entries name parts.
  nameOf = pkg: pkg.pname or (builtins.parseDrvName pkg.name).name;

  # Whether an attribute of a derivation is set as its builder sees it: null,
  # false, the empty string and the empty list all reach it as empty.
  isSet = value: value != null && value != false && value != "" && value != [ ];

  # The dependencies a package's builder fetches in a derivation it names
  # after the package, as buildRustPackage and buildGoModule do.
  # An override that renames the package must keep these as they are, or
  # else each is fetched again under the new name, which needs the network
  # and no cache has.
  fetchedDepsOf = pkg: builtins.intersectAttrs { cargoDeps = null; goModules = null; } pkg;
}
