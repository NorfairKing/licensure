# [ref:Known] Both stages over a program that depends on every part
# nix/known.nix names, and over licensure itself, with all of nix/known.nix
# as overrides and fulfilments of their own, so that any entry of it that no
# longer matches what nixpkgs builds is reported as stale.
{ pkgs }:
let
  inherit (pkgs) lib haskellPackages;
  known = import ../known.nix;
  selfPolicy = import ../self-policy.nix;

  # Every Haskell library nix/known.nix names.
  libraries = [
    "ansi-terminal"
    "atomic-primops"
    "basement"
    "bitvec"
    "clock"
    "cmark"
    "crypto-api"
    "crypton"
    "digest"
    "encoding"
    "entropy"
    "half"
    "hashable"
    "hourglass"
    "html-conduit"
    "libyaml"
    "libyaml-clib"
    "network"
    "network-info"
    "old-time"
    "posix-pty"
    "postgresql-libpq"
    "primitive"
    "regex-posix"
    "skein"
    "splitmix"
    "streaming-commons"
    "systemd"
    "text-short"
    "unix-compat"
    "unix-time"
    "unliftio"
    "websockets"
    "zlib"
  ];

  program = pkgs.haskell.lib.justStaticExecutables (haskellPackages.callPackage ({ mkDerivation }: mkDerivation {
    pname = "licensure-known-check";
    version = "0";
    src = pkgs.runCommand "licensure-known-check-src" { } ''
      mkdir $out
      cp ${./program/Main.hs} $out/Main.hs
      cat > $out/licensure-known-check.cabal <<CABAL
      cabal-version: 2.4
      name: licensure-known-check
      version: 0
      executable licensure-known-check
        main-is: Main.hs
        default-language: Haskell2010
        build-depends: base, ${lib.concatStringsSep ", " libraries}
      CABAL
    '';
    isLibrary = false;
    isExecutable = true;
    executableHaskellDepends = [ haskellPackages.base ] ++ map (name: haskellPackages.${name}) libraries;
    license = lib.licenses.mit;
  }) { });
in
pkgs.licensure.fulfil {
  obligations = pkgs.licensure.obligations {
    packages = [ program pkgs.licensure ];
    inherit (selfPolicy) isOurs policy;
    # What postgresql-libpq-pkgconfig is built with for pkg-config, which a
    # program that loads libpq as a shared library compiles none of.
    parts = known.parts // lib.genAttrs [ "bash" "c-ares" "find-xml-catalogs-hook" "libedit" "libev" "libxml2" "libxslt" ] (_: {
      use = { is = "none"; reason = "It is only in the build environment of postgresql-libpq-pkgconfig, and libpq is loaded as a shared library."; };
    });
    knownParts = { };
  };
  fulfilments = known.fulfilments;
  knownFulfilments = { };
}
