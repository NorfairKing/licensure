# How licensure tells packages apart, names them, and reads their attributes,
# the same wherever it does.
let
  # Whether an attribute of a derivation is set as its builder sees it: null,
  # false, the empty string and the empty list all reach it as empty.
  isSet = value: value != null && value != false && value != "" && value != [ ];
in
{
  inherit isSet;

  # A package by its derivation, which tells apart packages of the same name.
  keyOf = pkg: builtins.unsafeDiscardStringContext pkg.drvPath;

  # A package's name without its version, by which entries name parts.
  nameOf = pkg: pkg.pname or (builtins.parseDrvName pkg.name).name;

  # [tag:UnpacksSource] Whether stdenv unpacks a source of a package's own in
  # its unpack phase: whether stdenv's generic builder builds it, which runs
  # the phases, rather than a builder of its own, such as that of
  # pkgs.substitute, and it has a src or srcs, and neither a buildCommand,
  # which replaces the phases, nor dontUnpack.
  # licensure decides the same from .drv files as it builds.
  unpacksSource = pkg:
    let
      args = pkg.args or [ ];
    in
    args != [ ]
    && builtins.match ".*[/-]default-builder\\.sh" (toString (builtins.elemAt args (builtins.length args - 1))) != null
    && (isSet (pkg.src or null) || isSet (pkg.srcs or null))
    && !(isSet (pkg.buildCommand or null))
    && !(isSet (pkg.dontUnpack or null));

  # The dependencies a package's builder fetches in a derivation it names
  # after the package, as buildRustPackage and buildGoModule do.
  # An override that renames the package must keep these as they are, or
  # else each is fetched again under the new name, which needs the network
  # and no cache has.
  fetchedDepsOf = pkg: builtins.intersectAttrs { cargoDeps = null; goModules = null; } pkg;
}
