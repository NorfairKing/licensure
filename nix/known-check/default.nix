# [ref:Known] Both stages over a program that depends on every part
# nix/known.nix names, and over licensure itself, with all of nix/known.nix
# as overrides and fulfilments of their own, so that any entry of it that no
# longer matches what nixpkgs builds is reported as stale.
{ pkgs
, modificationDate
, nixpkgsRevision
  # The flake input that opt-env-conf is built from.
, opt-env-conf
}:
let
  inherit (pkgs) lib haskellPackages;
  known = import ../known.nix;
  selfPolicy = import ../self-policy.nix;

  # Haskell libraries that nix/known.nix names, boot libraries of GHC among
  # them.
  # The other parts nix/known.nix names must be dependencies or build tools of
  # these or of the other programs here, because an entry for a part this
  # check does not reach fails as stale.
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
  # A script like that of a server that migrates its database with sqitch and
  # manages users, so the programs it runs reach the closure only as store
  # paths spliced into it, not as inputs.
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
    pkgs.shadow
    pkgs.tcb
    pkgs.libbsd
    pkgs.libmd
    pkgs.numactl
  ];
  # Built with tools that nix/known.nix names, and holding nothing.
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
  # Every entry that takes a whole directory of a source to be the part's own,
  # or unused, is about the versions someone looked through. [ref:Known]
  unversioned = builtins.attrNames (lib.filterAttrs
    (_: part: !(part ? versions) && builtins.any (lib.hasSuffix "/") ((part.cSources.own or [ ]) ++ (part.cSources.unused or [ ])))
    known.parts);
  # It runs a Nix other than nixpkgs' default, beside a program that links
  # against the libraries of the default one, so that what licensure knows of
  # what Nix splices into itself is checked for the Nix a system is configured
  # with, and for more than one version of the store library of Nix.
  nixosSystem = import ../container-system.nix { inherit pkgs; } {
    services.nginx.enable = true;
    nix.package = pkgs.nixVersions.latest;
    environment.systemPackages = [ pkgs.nix-eval-jobs ];
  };
in
assert lib.assertMsg (unversioned == [ ]) "nix/known.nix: these take a whole directory to be their own without saying of which versions: ${lib.concatStringsSep ", " unversioned}";
pkgs.licensure.stages.fulfil {
  inherit modificationDate nixpkgsRevision;
  obligations = pkgs.licensure.stages.obligations {
    inherit nixpkgsRevision;
    acts = {
      check = {
        gives = [ program rustProgram pkgs.licensure tools pkgs.hello pkgs.jq pkgs.sqlite pkgs.pcre2 pkgs.runtimeShellPackage systemScript ];
        to = [ "users" ];
        extraRoots = systemRoots;
        # The system holds Python, as the interpreter of nixos-rebuild, but
        # what the check gives does not.
        parts = lib.genAttrs [ "llvm" "libpfm" "python3" ] (_: {
          use = { is = "none"; reason = "Only the server of postgresql links against LLVM, which links against libpfm and Python, for its JIT; what is distributed holds only its lib output, libpq, which links against none of them."; };
        });
      };
      # A NixOS system that serves a site, so that what licensure knows of
      # what NixOS runs is checked too.
      system = {
        runs.nixos = [ nixosSystem ];
        to = [ "visitors" ];
      };
    };
    audiences = selfPolicy.audiences // { visitors = { advertising = false; userProduct = false; }; };
    knownNixos = known.nixos;
    knownSplices = known.splices;
    # NixOS builds its CA bundle from nixpkgs' cacert with its own settings, so
    # it is not a package of nixpkgs.
    extraParts = [{ name = "nss-cacert"; inherit (pkgs.cacert) version; licenses = [ "MPL-2.0" ]; use = "shipped"; }];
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
      # Given as the user's own terms, so that a term no part is under any more
      # is reported as stale.
      licenseTerms = known.licenseTerms // lib.genAttrs [ "CC-BY-SA-2.5" "BSD-ask-to-endorse" "free" ] (_: {
        asks = "notice";
        reason = "Of what the system runs, a sound theme, sudo and a font are under these, which, as licenses nixpkgs calls free, each permit running what they cover, which is all this check does with them.";
      });
    };
    # And the programs written for this check.
    isOurs = name: builtins.elem name (selfPolicy.ours.packages ++ [ "licensure-known-check" "licensure-known-rust" "licensure-known-tools" "licensure-known-system" ]);
    parts = known.parts // {
      licensure-known-rust.vendored = { code = [ ]; reason = "Its source is the one file of Rust written for this check."; };
      licensure-known-tools.vendored = { code = [ ]; reason = "It holds nothing."; };
      licensure-known-system.vendored = { code = [ ]; reason = "It is the one script written for this check."; };
      # Whose the C is that the crates of build scripts that nix/known.nix
      # says are compiled in hold, for the versions this check builds with,
      # which nix/known.nix leaves to their users, as it says what each is
      # for whatever its version.
      lua-src = known.parts.lua-src // {
        versions = [ "551.1.1" ];
        cSources.vendored = [{ name = "Lua"; licenses = [ "MIT" ]; files = [ "lua-5.1.5/" "lua-5.2.4/" "lua-5.3.6/" "lua-5.4.9/" "lua-5.5.1/" ]; }];
        reason = "Each of its directories of C is a release of Lua, under the MIT license of Lua.org and PUC-Rio.";
      };
      luajit-src = known.parts.luajit-src // {
        versions = [ "210.7.5+63c8f1a" ];
        cSources.vendored = [{ name = "LuaJIT, with code of Lua and dlmalloc"; licenses = [ "MIT" "publicDomain" ]; files = [ "luajit2/" ]; }];
        reason = "luajit2 is LuaJIT, under the MIT license of Mike Pall, with code of Lua under that of Lua.org and PUC-Rio and dlmalloc in the public domain, as its COPYRIGHT says.";
      };
      openssl-src = known.parts.openssl-src // {
        versions = [ "300.6.1+3.6.3" ];
        cSources.vendored = [
          { name = "OpenSSL"; licenses = [ "Apache-2.0" ]; files = [ "openssl/" ]; }
          { name = "SEED of KISA"; licenses = [ "BSD-2-Clause" ]; files = [ "openssl/crypto/seed/seed.c" "openssl/crypto/seed/seed_local.h" ]; }
        ];
        reason = "openssl is OpenSSL 3.6.3, under Apache-2.0 but for KISA's SEED, as the headers of its files say.";
      };
      # Its EUPL code is in a library of systemd, which no visitor uses.
      util-linux-minimal.obligations = { networkSource = false; reason = "The system runs it within systemd, which visitors of its site never interact with."; };
    };
    knownParts = { };
    knownLicenseTerms = { };
  };
  fulfilments =
    known.fulfilments
    # Written for this check, under licensure's own license.
    // lib.genAttrs [ "licensure-known-check" "licensure-known-rust" "licensure-known-tools" "licensure-known-system" ] (_: {
      text = ../../LICENSE;
    })
    // {
      lua-src.vendored.Lua.noticeFiles = [ "lua-5.1.5/lua.h" "lua-5.2.4/lua.h" "lua-5.3.6/lua.h" "lua-5.4.9/lua.h" "lua-5.5.1/lua.h" ];
      luajit-src.vendored."LuaJIT, with code of Lua and dlmalloc".licenseFiles = [ "luajit2/COPYRIGHT" ];
      openssl-src.vendored = {
        OpenSSL.licenseFiles = [ "openssl/LICENSE.txt" ];
        "SEED of KISA".noticeFiles = [ "openssl/crypto/seed/seed.c" ];
      };
      nss-cacert = {
        text = pkgs.writeText "nss-cacert-notice" "The certificates of Mozilla's NSS, under the Mozilla Public License 2.0.";
        reason = "nixpkgs builds them from the certdata.txt of NSS, which is under the MPL 2.0.";
        sources = { paths = [ pkgs.cacert.src ]; reason = "NixOS builds them from the NSS source nixpkgs' cacert does."; };
      };
      opt-env-conf.sources = import ../self-sources.nix { inherit (pkgs) haskellPackages licensure; inherit opt-env-conf; };
      # nixpkgs makes this patch of a file of its own with replaceVars, which
      # puts the store path of a program into it, so no derivation fetches it.
      postgresql = known.fulfilments.postgresql // {
        sources.origins."locale-binary-path.patch".nixpkgs = {
          revision = nixpkgsRevision;
          path = "pkgs/servers/sql/postgresql/patches/locale-binary-path.patch";
        };
        sources.reason = "nixpkgs makes it of this file of its own, with the store path of the locale program it runs put in.";
      };
    };
  knownFulfilments = { };
}
