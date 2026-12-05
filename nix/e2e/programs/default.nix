# licensure over real programs, as a distributor of each would run it: those
# of nixpkgs, distributed as they are, so not ours, with licensure's nixpkgs,
# and others as a check of their own flake would: with the flake's nixpkgs
# and the overlays of the libraries it pins that licensure is built with, so
# that licensure is built with the versions of them that the flake's programs
# are.
# What each owes and what its licenses page lists, or for one that licensure
# rejects, what it says is wrong, are golden files that licensure-e2e-golden
# compares them with.
{ pkgs
  # licensure's overlay.
, overlay
}:
let
  sources = import ./sources.nix;

  # The nixpkgs of a flake, as a check of it that uses licensure would have it.
  pkgsOf = flake: import flake.inputs.nixpkgs {
    system = "x86_64-linux";
    overlays = map (name: import (flake.inputs.${name} + "/nix/overlay.nix"))
      (builtins.filter (name: flake.inputs ? ${name}) [ "validity" "autodocodec" "safe-coloured-text" "opt-env-conf" ])
    ++ [ overlay ];
  };

  default = flake: flake.packages.x86_64-linux.default;

  # The packages of a release, which joins them into one store path, through
  # which no walk can find them.
  released = flake: builtins.filter pkgs.lib.isDerivation (builtins.attrValues (default flake).passthru);

  # What a distributor accepts, the same for every program here, so that a
  # difference between their results is one of the programs.
  policy = import ./policy.nix;

  mainKnown = import ../../known.nix;
  noKnown = { parts = { }; fulfilments = { }; };

  # A program's run of licensure, as a user of it would run it, with what
  # licensure knows and what its known file adds to that, and the check that
  # every entry of its known file still applies, with them as its own.
  # [ref:Known]
  run = { checkPkgs ? pkgs, packages, isOurs ? _: false, extraRoots ? [ ], ourPaths ? [ ], parts ? { }, fulfilments ? { }, known ? noKnown }: rec {
    obligations = checkPkgs.licensure.obligations {
      inherit packages isOurs extraRoots ourPaths parts policy;
      knownParts = mainKnown.parts // known.parts;
    };
    licenses = checkPkgs.licensure.fulfil {
      inherit obligations fulfilments;
      knownFulfilments = mainKnown.fulfilments // known.fulfilments;
    };
    knownObligations = checkPkgs.licensure.obligations {
      inherit packages isOurs extraRoots ourPaths policy;
      parts = parts // known.parts;
      knownParts = mainKnown.parts;
    };
    knownLicenses = checkPkgs.licensure.fulfil {
      obligations = knownObligations;
      fulfilments = fulfilments // known.fulfilments;
      knownFulfilments = mainKnown.fulfilments;
    };
  };

  # A program licensure accepts.
  accepted = args:
    let
      ran = run args;
    in
    {
      files = {
        "obligations.json" = ran.obligations;
        "licenses.json" = ran.licenses;
      };
      knownCheck = ran.knownLicenses;
    };

  # A program licensure rejects, with what it says is wrong, none of which is
  # that an entry of its known file no longer applies.
  rejected = args:
    let
      ran = run args;
    in
    {
      files."problems.txt" = pkgs.runCommand "problems.txt"
        { failed = pkgs.testers.testBuildFailure ran.obligations; }
        "cp $failed/testBuildFailure.log $out";
      knownCheck = pkgs.runCommand "known-check"
        { failed = pkgs.testers.testBuildFailure ran.knownObligations; }
        ''
          if grep --fixed-strings "can go" $failed/testBuildFailure.log
          then
            exit 1
          fi
          touch $out
        '';
    };

  none = reason: { use = { is = "none"; inherit reason; }; };

  # The packages of a program of the author of these, and the libraries of
  # theirs it is built with, which they license as they wish.
  ofAuthor = program: name: builtins.any (prefix: pkgs.lib.hasPrefix prefix name) [ program "dirforest" "opt-env-conf" "sydtest" "ical" "really-safe-money" "mergeless" "validity" ];

  programs = {
    hello = accepted { packages = [ pkgs.hello ]; };
    jq = accepted { packages = [ pkgs.jq ]; };
    curl = accepted {
      packages = [ pkgs.curl ];
      parts = {
        perl = none "curl only runs its own scripts with it while building.";
      };
    };
    sqlite = accepted { packages = [ pkgs.sqlite ]; };
    feedback = accepted {
      checkPkgs = pkgsOf sources.feedback;
      known = import ./known/feedback.nix;
      packages = [ (default sources.feedback) ];
      isOurs = name: name == "feedback";
    };
    hopinion = accepted {
      checkPkgs = pkgsOf sources.hopinion;
      packages = [ (default sources.hopinion) ];
      isOurs = name: builtins.elem name [ "hopinion" "hopinion-rules" "hopinion-hie" "opt-env-conf" ];
      # hopinion-hie links the ghc library, so GHC is built with these.
      parts = pkgs.lib.genAttrs [ "bash-interactive" "hadrian" "ghc-settings-edit" "hscolour" "perl" "python3" "sphinx" ]
        (_: none "GHC only builds itself and its documentation with it, and the code of its runtime and libraries is its own.") // {
        postgresql = none "Only the test suites of the libraries that link libpq run a PostgreSQL server with it, and hopinion loads no libpq.";
      };
    };
    # It compiles in amazonka and semver, under the MPL 2.0, which asks for the
    # source of what it covers, which a program it is compiled into does not
    # ship.
    smos = rejected {
      checkPkgs = pkgsOf sources.smos;
      known = import ./known/smos.nix;
      packages = released sources.smos;
      isOurs = ofAuthor "smos";
      # Its release links to these files of its source rather than copying
      # them.
      ourPaths = map (file: builtins.path { path = sources.smos + "/mime/${file}"; }) [ "smos.desktop" "smos.mime-type" ];
    };
    intray = accepted {
      checkPkgs = pkgsOf sources.intray;
      known = import ./known/intray.nix;
      packages = released sources.intray;
      isOurs = ofAuthor "intray";
    };
    # It compiles in skylighting, under the GPL 2.0, and polyparse, under the
    # LGPL, which both ask for its source.
    centjes = rejected {
      checkPkgs = pkgsOf sources.centjes;
      known = import ./known/centjes.nix;
      packages = released sources.centjes;
      isOurs = ofAuthor "centjes";
      # centjes-switzerland runs typst, whose store path is spliced into its
      # wrapper.
      extraRoots = [ (pkgsOf sources.centjes).typst ];
    };
    autorecorder = accepted {
      checkPkgs = pkgsOf sources.autorecorder;
      known = import ./known/autorecorder.nix;
      packages = [ (default sources.autorecorder) ];
      isOurs = ofAuthor "autorecorder";
      parts.ncurses = none "Only GHC is built with it, for its own interactive use, and autorecorder links none of it.";
    };
    dnscheck = accepted {
      checkPkgs = pkgsOf sources.dnscheck;
      known = import ./known/dnscheck.nix;
      packages = [ (default sources.dnscheck) ];
      isOurs = ofAuthor "dnscheck";
    };
    linkcheck = accepted {
      checkPkgs = pkgsOf sources.linkcheck;
      known = import ./known/linkcheck.nix;
      packages = [ (default sources.linkcheck) ];
      isOurs = ofAuthor "linkcheck";
    };
    upcheck = accepted {
      checkPkgs = pkgsOf sources.upcheck;
      known = import ./known/upcheck.nix;
      packages = [ (default sources.upcheck) ];
      isOurs = ofAuthor "upcheck";
    };
    # It compiles in nucleo-matcher, under the MPL 2.0, which asks for its
    # source.
    bevel = rejected {
      checkPkgs = pkgsOf sources.bevel;
      known = import ./known/bevel.nix;
      packages = released sources.bevel;
      isOurs = ofAuthor "bevel";
      parts.x86_64-unknown-linux-musl-gcc = none "It only compiles the static archives of sqlite and zlib that bevel-gather links with musl-gcc, which takes the runtime of GCC from the gcc that links it.";
    };
    ripgrep = accepted {
      packages = [ pkgs.ripgrep ];
      parts.ripgrep = {
        licenses = [ "Unlicense" ];
        reason = "It is under the Unlicense or MIT, at the recipient's choice, which nixpkgs lists as if both applied.";
        vendored = {
          code = [ ];
          reason = "Its workspace holds only crates of its own; those it depends on are crates of their own.";
        };
      };
    };
    # It compiles in LibXDiff, under the LGPL, and portions of the headers of
    # OpenSSL, under its license, through libgit2-sys.
    marginalia = rejected {
      checkPkgs = pkgsOf sources.marginalia;
      known = import ./known/marginalia.nix;
      packages = [ (default sources.marginalia) ];
      isOurs = name: name == "marginalia";
      parts = {
        libgit2 = none "marginalia compiles in its own copy of libgit2 from the crate libgit2-sys, with none of nixpkgs'.";
        llhttp = none "Only libgit2 of nixpkgs links it, which marginalia does not use.";
        pcre2 = none "Only libgit2 of nixpkgs links it, which marginalia does not use.";
        python3 = none "Only libgit2 of nixpkgs is built with it, which marginalia does not use.";
        libssh2 = none "Only libgit2 and curl of nixpkgs link it, which marginalia does not use.";
        zstd = none "crane only compresses the artifacts of a build with it.";
        rsync = none "crane only copies the artifacts of a build with it.";
      } // pkgs.lib.genAttrs [
        "cargoHelperFunctionsHook"
        "configureCargoCommonVarsHook"
        "configureCargoVendoredDepsHook"
        "inheritCargoArtifactsHook"
        "installCargoArtifactsHook"
        "installFromCargoBuildLogHook"
        "removeReferencesToRustToolchainHook"
        "removeReferencesToVendoredSourcesHook"
        "replaceCargoLockHook"
      ]
        (_: none "It is a setup hook of crane, which only runs shell functions while building.");
    };
  };
in
{
  inherit programs;

  # Every program's results, by its name, for licensure-e2e-golden.
  results = pkgs.linkFarm "licensure-e2e-programs" (pkgs.lib.concatLists (pkgs.lib.mapAttrsToList
    (name: program: pkgs.lib.mapAttrsToList (file: path: { name = "${name}/${file}"; inherit path; }) program.files)
    programs));

  # That every entry of each program's known file still applies.
  knownChecks = pkgs.linkFarm "licensure-e2e-programs-known" (pkgs.lib.mapAttrsToList
    (name: program: { inherit name; path = program.knownCheck; })
    programs);
}
