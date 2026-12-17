# [ref:Known] Both stages over a program that depends on every part
# nix/known.nix names, and over licensure itself, with all of nix/known.nix
# as overrides and fulfilments of their own, so that any entry of it that no
# longer matches what nixpkgs builds is reported as stale.
{ pkgs, modificationDate }:
let
  inherit (pkgs) lib haskellPackages;
  known = import ../known.nix;
  selfPolicy = import ../self-policy.nix;

  # Every Haskell library nix/known.nix names, boot libraries of GHC among
  # them.
  libraries = [
    "bytestring"
    "containers"
    "directory"
    "ghc"
    "ghc-heap"
    "process"
    "semaphore-compat"
    "text"
    "time"
    "unix"
    "ansi-terminal"
    "atomic-primops"
    "basement"
    "bcrypt"
    "bitvec"
    "bytes"
    "cborg"
    "clock"
    "cmark"
    "cmark-gfm"
    "code-page"
    "criterion-measurement"
    "crypto-api"
    "cryptohash-md5"
    "cryptohash-sha1"
    "cryptohash-sha256"
    "crypton"
    "cryptonite"
    "digest"
    "dns"
    "encoding"
    "entropy"
    "fail"
    "half"
    "hashable"
    "hourglass"
    "html-conduit"
    "JuicyPixels"
    "lens"
    "libyaml"
    "libyaml-clib"
    "lifted-base"
    "ghc-lib-parser"
    "ghc-lib-parser-ex"
    "persistent-sqlite"
    "mtl-compat"
    "network"
    "network-info"
    "old-time"
    "persistent-template"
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
    "vty"
    "vty-unix"
    "websockets"
    "zlib"
  ];

  program = pkgs.haskell.lib.justStaticExecutables (haskellPackages.callPackage
    ({ mkDerivation }: mkDerivation {
      pname = "licensure-known-check";
      version = "0";
      src = pkgs.linkFarm "licensure-known-check-src" {
        "Main.hs" = ./program/Main.hs;
        "licensure-known-check.cabal" = pkgs.writeText "licensure-known-check.cabal" ''
          cabal-version: 2.4
          name: licensure-known-check
          version: 0
          executable licensure-known-check
            main-is: Main.hs
            default-language: Haskell2010
            build-depends: base, ${lib.concatStringsSep ", " libraries}
        '';
      };
      isLibrary = false;
      isExecutable = true;
      executableHaskellDepends = [ haskellPackages.base ] ++ map (name: haskellPackages.${name}) libraries;
      license = lib.licenses.mit;
    })
    { });
  # A Rust program, into which rustc compiles its standard library.
  rustProgram = pkgs.rustPlatform.buildRustPackage {
    pname = "licensure-known-rust";
    version = "0.0.0";
    src = ./rust;
    cargoLock.lockFile = ./rust/Cargo.lock;
    meta.license = lib.licenses.mit;
  };
  # A script that runs what holds the parts nix/known/ is about, as a server
  # that migrates its database with sqitch and manages its users does, which
  # reach it as store paths spliced in rather than as inputs.
  systemScript = (pkgs.writeShellScriptBin "licensure-known-system" ''
    ${pkgs.coreutils}/bin/true
    ${pkgs.util-linux}/bin/lsblk
    ${pkgs.shadow}/bin/useradd --help
    ${pkgs.numactl}/bin/numactl --show
    exec ${pkgs.sqitchPg}/bin/sqitch "$@"
  '').overrideAttrs (old: { meta = (old.meta or { }) // { license = lib.licenses.mit; }; });
  # What the script refers to, and what those refer to without taking it as
  # an input.
  systemRoots = [
    pkgs.sqitchPg
    pkgs.perlPackages.AppSqitch
    pkgs.perlPackages.DBDPg
    pkgs.perlPackages.IOPager
    pkgs.coreutils
    pkgs.util-linux
    pkgs.util-linuxMinimal
    pkgs.shadow
    pkgs.tcb
    pkgs.libbsd
    pkgs.libmd
    pkgs.numactl
  ];
  # Built with every tool nix/known.nix names, and holding nothing.
  tools = pkgs.stdenv.mkDerivation {
    name = "licensure-known-tools";
    nativeBuildInputs = [
      pkgs.cmake
      pkgs.cargo
      pkgs.cargo-auditable-cargo-wrapper
      pkgs.docbook_xml_dtd_45
      pkgs.docbook-xsl-nons
      pkgs.gtk-doc
      pkgs.lzip
      pkgs.unzip
      pkgs.tcl
      pkgs.bison
      haskellPackages.happy
      haskellPackages.alex
      haskellPackages.autoexporter
      haskellPackages.sydtest-discover
      haskellPackages.hspec-meta
      haskellPackages.markdown-unlit
      pkgs.clippy
      pkgs.makeShellWrapper
      pkgs.postgresqlTestHook
      pkgs.autoreconfHook
      pkgs.updateAutotoolsGnuConfigScriptsHook
      pkgs.versionCheckHook
      pkgs.writableTmpDirAsHomeHook
      pkgs.installShellFiles
      pkgs.rustPlatform.cargoBuildHook
      pkgs.rustPlatform.cargoCheckHook
      pkgs.rustPlatform.cargoInstallHook
      pkgs.rustPlatform.cargoSetupHook
    ];
    phases = [ "installPhase" ];
    installPhase = "mkdir $out";
    meta.license = lib.licenses.mit;
  };
in
pkgs.licensure.stages.fulfil {
  inherit modificationDate;
  obligations = pkgs.licensure.stages.obligations {
    packages = [ program rustProgram pkgs.licensure tools pkgs.hello pkgs.jq pkgs.sqlite pkgs.pcre2 pkgs.runtimeShellPackage systemScript ];
    extraRoots = systemRoots;
    inherit (selfPolicy) audiences;
    policy = selfPolicy.policy // {
      declared = {
        eligibleCompilation = "nixpkgs' compilers compile all of it, GHC, GCC and rustc, which are GPL-compatible free software, without any plugin.";
        notAParserGenerator = "None of these programs generates parsers.";
        noFurtherRestrictions = "This check distributes nothing; it only runs licensure over what nix/known.nix is about.";
        noConflictingObligations = "This check distributes nothing, and nothing binds it about what it runs licensure over.";
        runtimeNotices = "This check distributes nothing, and runs none of the programs it runs licensure over.";
        changesLicensed = "Every change made to a part this check runs licensure over is nixpkgs' own, under its MIT license, or one its upstream or Hackage publishes with the part.";
        buildScripts = "This check distributes nothing, and is built from licensure's flake, which pins the nixpkgs that builds every part.";
        materialsAcknowledgement = "This check distributes nothing, and has no material that mentions what it runs licensure over.";
        notSoldAlone = "This check distributes nothing, and sells nothing.";
        distinctName = "This check distributes nothing, and names nothing it runs licensure over as anything else.";
      };
      licenseTerms = {
        "LicenseRef-Niemann-Sorting-and-Searching" = { asks = "nothing"; reason = "PostgreSQL's rbtree.c quotes its terms: source code, when part of a software project, may be used freely without reference to the author."; };
        "LicenseRef-Gary-Brown-CRC32" = { asks = "nothing"; reason = "util-linux's crc32.c says it may be used, or code or tables extracted from it, as desired without restriction."; };
        "LicenseRef-Genitor" = { asks = "notice"; reason = "PostgreSQL's geqo_erx.c grants copying it for free distribution, provided the author's name and its copyright notice are included in any copy."; };
        "LicenseRef-BSD-5-Clause-Peter-Wemm" = { asks = "notice"; reason = "libbsd's setproctitle man page permits redistribution and modification provided its copyright notice, conditions and disclaimer are reproduced."; };
        "LicenseRef-Venema-logdaemon" = { asks = "notice"; reason = "Linux-PAM's pam_access.c permits redistribution and use in source and binary forms provided its entire copyright notice is duplicated in all copies."; };
        "LicenseRef-Linux-PAM" = { asks = "notice"; reason = "tcb's copies of pam_unix permit redistribution provided the copyright notice, conditions and disclaimer are reproduced, and that the authors' names do not endorse what is derived from it, or else the GPL."; };
      };
    };
    isOurs = name: builtins.elem name selfPolicy.ours.packages;
    # What postgresql-libpq-pkgconfig is built with for pkg-config, which a
    # program that loads libpq as a shared library compiles none of.
    parts = known.parts // lib.genAttrs [ "c-ares" "libedit" "libev" ] (_: {
      use = { is = "none"; reason = "It is only in the build environment of postgresql-libpq-pkgconfig, and libpq is loaded as a shared library."; };
    }) // lib.genAttrs [ "llvm" "libpfm" "python3" ] (_: {
      use = { is = "none"; reason = "Only the server of postgresql links against LLVM, which links against libpfm and Python, for its JIT; what is distributed holds only its lib output, libpq, which links against none of them."; };
    }) // {
      licensure-known-rust.vendored = { code = [ ]; reason = "Its source is the one file of Rust written for this check."; };
      licensure-known-tools.vendored = { code = [ ]; reason = "It holds nothing."; };
      licensure-known-system.vendored = { code = [ ]; reason = "It is the one script written for this check."; };
    };
    knownParts = { };
  };
  # Written for this check, under licensure's own license.
  # [check:ref GccSources]
  # The sources of gcc's runtime are owed only where it is shipped without
  # being loaded, as by the C programs among the e2e programs, and here
  # licensure loads it, so that entry is left out.
  fulfilments = lib.mapAttrs (name: fulfilment: if builtins.elem name [ "gcc" "xgcc" ] then removeAttrs fulfilment [ "sources" ] else fulfilment) known.fulfilments // selfPolicy.parts // lib.genAttrs [ "licensure-known-check" "licensure-known-rust" "licensure-known-tools" "licensure-known-system" ] (_: {
    text = ../../LICENSE;
  });
  knownFulfilments = { };
}
