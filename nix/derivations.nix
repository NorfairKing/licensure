# How licensure tells packages apart, names them, and reads their attributes,
# the same wherever it does.
{
  # A package by its derivation, which tells apart packages of the same name.
  keyOf = pkg: builtins.unsafeDiscardStringContext pkg.drvPath;

  # A package's name without its version, by which entries name parts.
  nameOf = pkg: pkg.pname or (builtins.parseDrvName pkg.name).name;

  # Whether an attribute of a derivation is set, as its builder sees it, to
  # which null, false, the empty string and the empty list are all empty.
  isSet = value: value != null && value != false && value != "" && value != [ ];
}
