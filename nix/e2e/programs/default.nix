# licensure over real programs, as a distributor of each would run it: those
# of nixpkgs, distributed as they are, so not ours, and others from their own
# flakes, as their author would.
# What each owes and what its licenses page lists are golden files that
# licensure-e2e-golden compares them with.
{ pkgs }:
let
  sources = import ./sources.nix;

  # What a distributor accepts, the same for every program here, so that a
  # difference between their results is one of the programs.
  policy = import ./policy.nix;

  program = { packages, isOurs ? _: false, extraRoots ? [ ], parts ? { }, systemLibraries ? { }, extraParts ? [ ], fulfilments ? { } }:
    let
      obligations = pkgs.licensure.obligations {
        inherit packages isOurs extraRoots parts systemLibraries extraParts policy;
      };
    in
    {
      inherit obligations;
      licenses = pkgs.licensure.fulfil { inherit obligations fulfilments; };
    };

  programs = {
    hello = program { packages = [ pkgs.hello ]; };
    jq = program { packages = [ pkgs.jq ]; };
    curl = program { packages = [ pkgs.curl ]; };
    git = program { packages = [ pkgs.git ]; };
    ripgrep = program { packages = [ pkgs.ripgrep ]; };
    sqlite = program { packages = [ pkgs.sqlite ]; };
    feedback = program {
      packages = [ sources.feedback ];
      isOurs = name: name == "feedback";
    };
    hopinion = program {
      packages = [ sources.hopinion ];
      isOurs = name: builtins.elem name [ "hopinion" "hopinion-rules" ];
    };
    marginalia = program {
      packages = [ sources.marginalia ];
      isOurs = name: name == "marginalia";
    };
  };
in
{
  inherit programs;

  # Every program's results, by its name, for licensure-e2e-golden.
  results = pkgs.linkFarm "licensure-e2e-programs" (pkgs.lib.concatLists (pkgs.lib.mapAttrsToList
    (name: results: [
      { name = "${name}/obligations.json"; path = results.obligations; }
      { name = "${name}/licenses.json"; path = results.licenses; }
    ])
    programs));
}
