{
  description = "licensure";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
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
    # Until a release has these, which the rules about 'show' and about module
    # qualifiers in .hlint.yaml need:
    # https://github.com/ndmitchell/hlint/pull/1637
    # https://github.com/ndmitchell/hlint/pull/1701
    hlint.url = "github:ndmitchell/hlint/15d11e90f48c87232368fa97aed4a3efba85fe45";
    hlint.flake = false;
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
    , hlint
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
      # Only .nix files, without the default.nix that cabal2nix generates for
      # each package, because cabal2nix, not the nix linters, decides their
      # form.
      nixSources = pkgs.lib.cleanSourceWith {
        src = ./.;
        filter = path: type:
          let
            baseName = baseNameOf path;
          in
          (type == "directory" || pkgs.lib.hasSuffix ".nix" baseName) &&
          builtins.match "[^/]+/default.nix" (pkgs.lib.removePrefix "${toString ./.}/" (toString path)) == null;
      };
      haskellSources = name: pkgs.lib.cleanSourceWith {
        src = ./${name};
        filter = path: type:
          type == "directory" || pkgs.lib.hasSuffix ".hs" (baseNameOf path);
      };
      # The date of the revision of a flake, as YYYY-MM-DD.
      dateOf = flake:
        let
          date = flake.lastModifiedDate;
        in
        "${builtins.substring 0 4 date}-${builtins.substring 4 2 date}-${builtins.substring 6 2 date}";
      # The revision date of nixpkgs, as the date by which every change
      # nixpkgs makes to a part was made.
      # licensure's checks pass it explicitly, because nixpkgs imported with
      # `import` does not record it in lib.trivial.versionSuffix.
      modificationDate = dateOf nixpkgs;
      # The revision of nixpkgs, which `import` does not record in its lib
      # either, by which licenses pages point at its files.
      nixpkgsRevision = nixpkgs.rev;
      # licensure's packages built strictly, for its own checks alone: from an
      # sdist, so a file the cabal file forgot to list fails here rather than
      # on Hackage, and with warnings as errors, which stays out of the cabal
      # files and the overlay so that a warning a later GHC or library invents
      # fails these checks and not the builds of whoever uses licensure.
      strictHaskellPackages = pkgs.haskellPackages.extend (_: super:
        builtins.mapAttrs (name: _: pkgs.haskell.lib.buildStrictly super.${name}) super.licensurePackages);
      mutationCheck = library: pkgs.haskellPackages.sydtest.mutationCheck {
        name = library;
        configFile = ./mutation.yaml;
        libraries = [ library ];
        tests = [ "${library}-gen" ];
      };
      e2e = import ./nix/e2e {
        inherit pkgs modificationDate nixpkgsRevision;
        flakePkgs = nixpkgs.legacyPackages.${system}.extend self.overlays.default;
      };
      e2ePrograms = import ./nix/e2e/programs {
        inherit pkgs;
        inherit dateOf modificationDate nixpkgsRevision;
        overlay = self.overlays.default;
      };
    in
    {
      overlays.default = import ./nix/overlay.nix;
      # What licensure makes of each e2e program, so that the golden files can
      # be written from it with --golden-reset.
      # It is not a package, because evaluating every program at once, each
      # with the nixpkgs of its own flake, takes more memory than a CI's
      # evaluation of one attribute may.
      legacyPackages.${system}.e2e-programs = e2ePrograms.results;
      packages.${system} = {
        default = pkgs.licensure;
        # What licensure makes of the small packages of nix/e2e, as a package of
        # its own so that the golden files of its failures can be written from
        # it with --golden-reset.
        e2e-results = e2e.results;
        # Uploads exactly those packages whose version is not on Hackage yet,
        # so a push that bumps no version releases nothing.
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = pkgs.haskellPackages.licensurePackages;
        };
      };
      checks.${system} = {
        release = self.packages.${system}.default;
        # Each builds what it depends on strictly as well, so between them
        # they build every package of licensure strictly.
        tests = strictHaskellPackages.licensure-gen;
        tests-records = strictHaskellPackages.licensure-records-gen;
        tests-store = strictHaskellPackages.licensure-store-gen;
        shell = self.devShells.${system}.default;
        # The overlay adds licensure to every Haskell package set of nixpkgs,
        # including those kept in a set of package sets of their own.
        # It is applied alone, as a consuming flake may, because the overlays
        # of the libraries licensure pins do not handle such sets.
        haskell-package-sets =
          let
            overlaid = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };
          in
          pkgs.writeText "haskell-package-sets"
            (builtins.unsafeDiscardStringContext overlaid.haskell.packages.native-bignum.ghc912.licensure.drvPath);
        # The overlay builds licensure with the libraries of whoever applies
        # it, so a warning that one of those causes must not fail that build.
        overlay-not-strict =
          let
            overlaid = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };
            strict = builtins.filter
              (name: pkgs.lib.hasInfix "-Werror" (toString overlaid.haskellPackages.${name}.configureFlags))
              (builtins.attrNames overlaid.haskellPackages.licensurePackages);
          in
          pkgs.runCommand "overlay-not-strict" { }
            (if strict == [ ] then "touch $out" else "echo 'The overlay builds these with warnings as errors: ${toString strict}'; exit 1");
        e2e = pkgs.linkFarm "e2e" e2e;
        self = import ./nix/self.nix { inherit pkgs modificationDate nixpkgsRevision opt-env-conf; };
        known = import ./nix/known-check { inherit pkgs modificationDate nixpkgsRevision opt-env-conf; };
      }
      # One check per program, as evaluating one evaluates its flake's nixpkgs.
      // pkgs.lib.mapAttrs'
        (name: program: pkgs.lib.nameValuePair "e2e-programs-${name}" (pkgs.runCommand "e2e-programs-${name}"
          {
            nativeBuildInputs = [ pkgs.haskellPackages.licensure-gen ];
            LICENSURE_E2E_RESULTS = e2ePrograms.resultsOf name program;
            LICENSURE_E2E_GOLDEN = ./nix/e2e/programs/golden;
          } "licensure-e2e-golden && touch $out"))
        e2ePrograms.programs
      // pkgs.lib.mapAttrs'
        (name: program: pkgs.lib.nameValuePair "e2e-programs-known-${name}" (pkgs.runCommand "e2e-programs-known-${name}"
          {
            nativeBuildInputs = [ pkgs.haskellPackages.licensure-gen ];
            LICENSURE_E2E_KNOWN_RESULTS = e2ePrograms.knownResultsOf name program;
          } "licensure-e2e-known && touch $out"))
        e2ePrograms.programs
      // {
        # Mutation testing, one check per library, each against only the test
        # suite of its own -gen package, so that the checks run in parallel
        # and each library's own tests kill every mutant of it.
        # The test suites live in the -gen packages, so those supply the
        # coverage rather than being instrumented themselves.
        mutation-licensure = mutationCheck "licensure";
        mutation-licensure-records = mutationCheck "licensure-records";
        mutation-licensure-store = mutationCheck "licensure-store";
        weeder-check = pkgs.weeder-nix.makeWeederCheck {
          weederToml = ./weeder.toml;
          packages = builtins.attrNames pkgs.haskellPackages.licensurePackages;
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
                  nativeBuildInputs = [
                    (pkgs.haskell.lib.dontCheck (pkgs.haskell.lib.overrideCabal pkgs.haskellPackages.hlint (_: { src = hlint; })))
                  ];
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
            # nix holds Haskell too: what the builders compile, and the
            # programs that the e2e checks build.
            ([ "nix" ] ++ builtins.attrNames pkgs.haskellPackages.licensurePackages)));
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
            hpack.enable = true;
            ormolu.enable = true;
            # The tests read the files under test_resources byte for byte, so
            # no hook may rewrite them.
            ormolu.excludes = [ "^licensure-records-gen/test_resources/" ];
            nixpkgs-fmt.enable = true;
            nixpkgs-fmt.excludes = [
              "^[^/]+/default.nix$"
            ];
            statix.enable = true;
            statix.settings.config = "statix.toml";
            deadnix.enable = true;
            deadnix.excludes = [
              "^[^/]+/default.nix$"
            ];
            cabal2nix.enable = true;
            # A cabal file under test_resources is a file a test reads, some of
            # them deliberately unparseable, not a package to make a default.nix
            # for.
            cabal2nix.excludes = [
              "^licensure-gen/test_resources/"
              "^licensure-records-gen/test_resources/"
            ];
            tagref.enable = true;
            marginalia = {
              enable = true;
              name = "marginalia";
              description = "Show [check] annotations near changed lines";
              package = marginalia.packages.${system}.default;
              entry = "${marginalia.packages.${system}.default}/bin/marginalia";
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
