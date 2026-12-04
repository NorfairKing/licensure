# licensure over real programs, as a distributor of each would run it: those
# of nixpkgs, distributed as they are, so not ours, and others from their own
# repositories, as their author would.
# What each owes and what its licenses page lists, or for one that licensure
# rejects, what it says is wrong, are golden files that licensure-e2e-golden
# compares them with.
{ pkgs }:
let
  sources = import ./sources.nix { inherit pkgs; };

  # What a distributor accepts, the same for every program here, so that a
  # difference between their results is one of the programs.
  policy = import ./policy.nix;

  # A program licensure accepts.
  accepted = { packages, isOurs ? _: false, parts ? { }, fulfilments ? { } }:
    let
      obligations = pkgs.licensure.obligations { inherit packages isOurs parts policy; };
    in
    {
      "obligations.json" = obligations;
      "licenses.json" = pkgs.licensure.fulfil { inherit obligations fulfilments; };
    };

  # A program licensure rejects, with what it says is wrong.
  rejected = { packages, isOurs ? _: false, parts ? { } }: {
    "problems.txt" = pkgs.runCommand "problems.txt"
      { failed = pkgs.testers.testBuildFailure (pkgs.licensure.obligations { inherit packages isOurs parts policy; }); }
      "cp $failed/testBuildFailure.log $out";
  };

  none = reason: { use = { is = "none"; inherit reason; }; };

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
      packages = [ sources.feedback ];
      isOurs = name: name == "feedback";
    };
    hopinion = accepted {
      packages = [ sources.hopinion ];
      isOurs = name: builtins.elem name [ "hopinion" "hopinion-rules" "hopinion-hie" "opt-env-conf" ];
      # hopinion-hie links the ghc library, so GHC is built with these.
      parts = pkgs.lib.genAttrs [ "bash-interactive" "hadrian" "ghc-settings-edit" "hscolour" "perl" "python3" "sphinx" ]
        (_: none "GHC only builds itself and its documentation with it, and the code of its runtime and libraries is its own.") // {
        postgresql = none "Only the test suites of the libraries that link libpq run a PostgreSQL server with it, and hopinion loads no libpq.";
        postgresql-test-hook = none "It is a setup hook, which only runs shell functions while building.";
      };
    };
    # Their crates are vendored where licensure cannot see them, and nothing
    # here says how they are accounted for.
    ripgrep = rejected { packages = [ pkgs.ripgrep ]; };
    marginalia = rejected {
      packages = [ sources.marginalia ];
      isOurs = name: name == "marginalia";
      parts = {
        libgit2 = none "marginalia compiles in its own copy of libgit2 from the crate libgit2-sys, with none of nixpkgs'.";
        llhttp = none "Only libgit2 of nixpkgs links it, which marginalia does not use.";
        pcre2 = none "Only libgit2 of nixpkgs links it, which marginalia does not use.";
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
    (name: results: pkgs.lib.mapAttrsToList (file: path: { name = "${name}/${file}"; inherit path; }) results)
    programs));
}
