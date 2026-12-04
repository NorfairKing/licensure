{
  description = "licensure";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    weeder-nix.url = "github:NorfairKing/weeder-nix";
    weeder-nix.flake = false;
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    autodocodec.url = "github:NorfairKing/autodocodec";
    autodocodec.flake = false;
    safe-coloured-text.url = "github:NorfairKing/safe-coloured-text";
    safe-coloured-text.flake = false;
    sydtest.url = "github:NorfairKing/sydtest";
    sydtest.flake = false;
    opt-env-conf.url = "github:NorfairKing/opt-env-conf";
    opt-env-conf.flake = false;
    hopinion.url = "github:NorfairKing/hopinion";
    hopinion.flake = false;
    release-to-hackage.url = "github:NorfairKing/release-to-hackage";
    marginalia.url = "github:NorfairKing/marginalia";
  };

  outputs =
    { self
    , nixpkgs
    , pre-commit-hooks
    , weeder-nix
    , validity
    , autodocodec
    , safe-coloured-text
    , sydtest
    , opt-env-conf
    , hopinion
    , marginalia
    , release-to-hackage
    }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        overlays = [
          self.overlays.default
          (import (validity + "/nix/overlay.nix"))
          (import (autodocodec + "/nix/overlay.nix"))
          (import (safe-coloured-text + "/nix/overlay.nix"))
          (import (sydtest + "/nix/overlay.nix"))
          (import (opt-env-conf + "/nix/overlay.nix"))
          (import (weeder-nix + "/nix/overlay.nix"))
          (import (hopinion + "/nix/overlay.nix"))
        ];
      };
      # Only .nix files, and never the cabal2nix-generated ones, which the nix
      # linters have no say over.
      nixSources = pkgs.lib.cleanSourceWith {
        src = ./.;
        filter = path: type:
          let
            baseName = baseNameOf path;
          in
          (type == "directory" || pkgs.lib.hasSuffix ".nix" baseName) &&
          baseName != "default.nix";
      };
      haskellSources = name: pkgs.lib.cleanSourceWith {
        src = ./${name};
        filter = path: type:
          type == "directory" || pkgs.lib.hasSuffix ".hs" (baseNameOf path);
      };
    in
    {
      overlays.default = import ./nix/overlay.nix;
      packages.${system} = {
        default = pkgs.licensure;
        # What licensure makes of each program of nix/e2e/programs, which
        # licensure-e2e-golden compares with its golden files.
        e2e-programs = (import ./nix/e2e/programs { inherit pkgs; }).results;
        # Uploads exactly those packages whose version is not on Hackage yet,
        # so a push that bumps no version releases nothing.
        # Nothing runs it yet: the packages are not ready to be released.
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = pkgs.haskellPackages.licensurePackages;
        };
      };
      checks.${system} = {
        release = self.packages.${system}.default;
        tests = pkgs.haskellPackages.licensure-gen;
        shell = self.devShells.${system}.default;
        e2e = pkgs.linkFarm "e2e" (import ./nix/e2e { inherit pkgs; });
        self = import ./nix/self.nix { inherit pkgs; };
        known = import ./nix/known-check { inherit pkgs; };
        e2e-programs = pkgs.runCommand "e2e-programs"
          {
            nativeBuildInputs = [ pkgs.haskellPackages.licensure-gen ];
            LICENSURE_E2E_RESULTS = self.packages.${system}.e2e-programs;
            LICENSURE_E2E_GOLDEN = ./nix/e2e/programs/golden;
          } "licensure-e2e-golden && touch $out";
        # Mutation testing over the one instrumented library.
        # The test suite lives in licensure-gen, so that package supplies the
        # coverage rather than being instrumented itself.
        mutation = pkgs.haskellPackages.sydtest.mutationCheck {
          name = "licensure";
          configFile = ./mutation.yaml;
          libraries = [ "licensure" ];
          tests = [ "licensure-gen" ];
        };
        weeder-check = pkgs.weeder-nix.makeWeederCheck {
          weederToml = ./weeder.toml;
          packages = builtins.attrNames pkgs.haskellPackages.licensurePackages;
          # The test suites count as users, so an export that only the tests
          # reach for is still an export something uses, and the exception
          # list stays about things nothing uses at all.
          includeTests = true;
        };
        hopinion = pkgs.hopinion.makeHopinionCheck {
          src = ./.;
          packages = builtins.attrNames pkgs.haskellPackages.licensurePackages;
        };
        hlint-check =
          let
            mkHlintCheck = name:
              pkgs.runCommand "hlint-check-${name}"
                {
                  nativeBuildInputs = [ pkgs.haskellPackages.hlint ];
                } ''
                hlint --hint=${./.hlint.yaml} ${haskellSources name}
                touch $out
              '';
          in
          pkgs.linkFarm "hlint-check" (builtins.listToAttrs (map
            (name: {
              name = "hlint-${name}";
              value = mkHlintCheck name;
            })
            (builtins.attrNames pkgs.haskellPackages.licensurePackages)));
        statix-check = pkgs.runCommand "statix-check"
          {
            nativeBuildInputs = [ pkgs.statix ];
          } ''
          statix check --config ${./statix.toml} ${nixSources}
          touch $out
        '';
        deadnix-check = pkgs.runCommand "deadnix-check"
          {
            nativeBuildInputs = [ pkgs.deadnix ];
          } ''
          cd ${nixSources}
          deadnix --fail .
          touch $out
        '';
        pre-commit = pre-commit-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            # Only formatters here. The linters are separate checks above, with
            # filtered sources, so that a formatting hook cannot block a commit
            # for a reason that is not formatting.
            hpack.enable = true;
            ormolu.enable = true;
            nixpkgs-fmt.enable = true;
            nixpkgs-fmt.excludes = [
              ".*/default.nix"
            ];
            cabal2nix.enable = true;
            tagref.enable = true;
            marginalia = {
              enable = true;
              name = "marginalia";
              description = "Show [check] annotations near changed lines";
              package = marginalia.packages.${system}.default;
              entry = "${marginalia.packages.${system}.default}/bin/marginalia --base master";
              language = "system";
              pass_filenames = false;
              stages = [ "pre-commit" ];
              verbose = true;
            };
          };
        };
      };
      devShells.${system}.default = pkgs.haskellPackages.shellFor {
        name = "licensure-shell";
        packages = p: builtins.attrValues p.licensurePackages;
        withHoogle = true;
        buildInputs = with pkgs; [
          cabal-install
          git
          haskellPackages.weeder
          zlib
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
