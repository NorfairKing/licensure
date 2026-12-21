# licensure over real programs, as a distributor of each would run it.
# Programs of nixpkgs are distributed as they are, so none of them is ours,
# and are checked with licensure's nixpkgs.
# Other programs are checked as their own flake's check would check them: with
# the flake's nixpkgs and the overlays of the libraries it pins.
# That way licensure is built with the same versions of those libraries as the
# flake's programs.
# What each owes and what its licenses page lists, or for one that licensure
# rejects, what it says is wrong, are compared with golden files.
{ pkgs
  # licensure's overlay.
, overlay
  # The date of the revision of a flake, as YYYY-MM-DD.
, dateOf
  # The date of licensure's nixpkgs revision, which dates the changes nixpkgs
  # makes to its programs here.
, modificationDate
  # The revision of licensure's nixpkgs, by which licenses pages point at its
  # files.
, nixpkgsRevision
}:
let
  sources = import ./sources.nix;
  nixpkgsDate = modificationDate;
  licensureNixpkgsRevision = nixpkgsRevision;

  # The nixpkgs of a flake, as a check of it that uses licensure would have it.
  pkgsOf = flake: import flake.inputs.nixpkgs {
    system = "x86_64-linux";
    overlays = map (name: import (flake.inputs.${name} + "/nix/overlay.nix"))
      (builtins.filter (name: flake.inputs ? ${name}) [ "validity" "autodocodec" "safe-coloured-text" "opt-env-conf" ])
    ++ [ overlay ];
  };

  # What a check of a flake that uses licensure runs it with: the flake's
  # nixpkgs, the date of its revision, and the revision.
  flakeOf = flake: {
    checkPkgs = pkgsOf flake;
    modificationDate = dateOf flake.inputs.nixpkgs;
    nixpkgsRevision = flake.inputs.nixpkgs.rev;
  };

  default = flake: flake.packages.x86_64-linux.default;

  # The packages of a release, which joins them into one store path, through
  # which no walk can find them.
  released = flake: builtins.filter pkgs.lib.isDerivation (builtins.attrValues (default flake).passthru);

  # What a distributor accepts, the same for every program here, so that a
  # difference between their results is one of the programs.
  # A program only adds to it what licenses that only it has ask.
  shared = import ./policy.nix;
  sharedPolicy = shared.policy;

  mainKnown = import ../../known.nix;
  noKnown = { parts = { }; fulfilments = { }; };

  # A program's run of licensure, as a user of it would run it, with what
  # licensure knows and what its known file replaces of that, entry by entry,
  # and the check that every entry of its known file still applies, with them
  # as its own.
  # [ref:Known]
  run = { checkPkgs ? pkgs, modificationDate ? nixpkgsDate, nixpkgsRevision ? licensureNixpkgsRevision, packages, ours ? { }, extraRoots ? [ ], parts ? { }, known ? noKnown, licenseTerms ? { }, declared ? { } }: rec {
    # One act, which gives the program to whom a distributor of it would.
    acts.release = {
      gives = packages;
      to = builtins.attrNames shared.audiences;
      inherit extraRoots;
    };
    policy = sharedPolicy // { inherit licenseTerms; declared = (sharedPolicy.declared or { }) // declared; };
    licenses = checkPkgs.licensure.licenses {
      inherit acts ours parts policy;
      inherit (shared) audiences;
      inherit modificationDate nixpkgsRevision;
      known = {
        parts = mainKnown.parts // known.parts;
        fulfilments = mainKnown.fulfilments // known.fulfilments;
        inherit (mainKnown) licenseTerms;
      };
    };
    inherit (licenses) obligations;
    split = checkPkgs.licensure.stages.entries { inherit ours parts; };
    # Taken as the user's own overrides, the known file's use of a part applies
    # even where licensure could tell otherwise.
    # So where it names GCC, GCC's runtime counts as compiled in, and eligible
    # compilation must be declared.
    knownPolicy = policy // { declared = pkgs.lib.optionalAttrs (known.parts ? gcc) { inherit eligibleCompilation; } // policy.declared; };
    knownObligations = checkPkgs.licensure.stages.obligations {
      inherit acts nixpkgsRevision;
      inherit (shared) audiences;
      policy = knownPolicy;
      inherit (split) isOurs copyrightHeld ourPaths;
      parts = split.parts // known.parts;
      knownParts = mainKnown.parts;
    };
    knownLicenses = checkPkgs.licensure.stages.fulfil {
      inherit modificationDate nixpkgsRevision;
      obligations = knownObligations;
      fulfilments = split.fulfilments // known.fulfilments;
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
      # With its known file as its own, what licensure makes of it.
      knownResult = { name = "licenses.json"; path = ran.knownLicenses; };
    };

  # A program licensure rejects, with what it says is wrong.
  rejected = args:
    let
      ran = run args;
    in
    {
      files."problems.txt" = "${pkgs.testers.testBuildFailure ran.obligations}/testBuildFailure.log";
      # With its known file as its own, what licensure says is wrong, so that it
      # can be asserted that no entry of the known file has gone stale.
      knownResult = { name = "refused.log"; path = "${pkgs.testers.testBuildFailure ran.knownObligations}/testBuildFailure.log"; };
    };

  none = reason: { use = { is = "none"; inherit reason; }; };

  # The entries that say where the source of each of the given Haskell
  # packages of a program's flake can be fetched from: each is built from a
  # tarball that a derivation makes of the flake itself or of one of its
  # inputs, which no derivation fetches, so it points at the repository and
  # locked revision of the one that holds the package's directory, as the
  # flake's reference and lock file say.
  sdistOrigins = flake: packages:
    let
      inherit (pkgs) lib;
      lock = builtins.fromJSON (builtins.readFile "${flake}/flake.lock");
      githubOf = locked:
        if locked.type or null != "github"
        then throw "licensure's e2e programs: ${builtins.toJSON locked} is not a GitHub repository"
        else { repository = "https://github.com/${locked.owner}/${locked.repo}"; revision = locked.rev; hash = locked.narHash; };
      # The flake itself, by its reference, and each of its inputs that is a
      # node of its own, by its lock file.
      ownRef = builtins.match "github:([^/]+)/([^/]+)/([0-9a-f]+)\\?narHash=.*" flake.ref;
      repositories =
        [{ path = flake.outPath; git = { repository = "https://github.com/${builtins.elemAt ownRef 0}/${builtins.elemAt ownRef 1}"; revision = builtins.elemAt ownRef 2; hash = flake.narHash; }; }]
        ++ lib.mapAttrsToList (name: node: { path = flake.inputs.${name}.outPath; git = githubOf lock.nodes.${node}.locked; })
          (lib.filterAttrs (_: node: builtins.isString node) lock.nodes.root.inputs);
      # Where a package's directory is in a repository: its root or the
      # directory of its name, whichever holds its cabal file.
      directoriesOf = name: repository:
        builtins.filter (subpath: builtins.pathExists "${repository.path}/${if subpath == null then "" else "${subpath}/"}${name}.cabal") [ null name ];
      originOf = pkg:
        let
          name = pkg.pname;
          found = lib.concatMap (repository: map (subpath: { inherit repository subpath; }) (directoriesOf name repository)) repositories;
          only = builtins.head found;
        in
        if builtins.length found != 1
        then throw "licensure's e2e programs: ${toString (builtins.length found)} repositories of ${flake.ref} hold ${name}"
        else {
          sources = {
            origins.${(import ../../derivations.nix).sourceNameOf pkg.src}.git = only.repository.git // lib.optionalAttrs (only.subpath != null) { inherit (only) subpath; };
            reason = "Its tarball is made of its directory of this repository, at the revision the flake of the program locks it to.";
          };
        };
    in
    builtins.listToAttrs (map (pkg: lib.nameValuePair pkg.pname (originOf pkg)) packages);

  # How we know that GCC's runtime, where it is compiled into or loaded into a
  # program, is there under its exception: only nixpkgs' compilers compile
  # these programs.
  eligibleCompilation = "Only nixpkgs' compilers compile it, GCC, GHC or rustc, which are GPL-compatible free software, without any plugin.";

  # What a program that runs its checks with sydtest declares.
  # sydtest is under the Sydtest License, not a free one, so the terms of what
  # is distributed are its author's.
  sydtestModificationPermitted = "Its author, who holds the whole copyright of it and of sydtest, permits modifying them for one's own use, and reverse engineering them to debug that.";

  soleAuthor = names: pkgs.lib.genAttrs names (_: "Only its author has committed to it.");

  authorHolds = names: pkgs.lib.genAttrs names (_: "Its author holds the whole copyright of it.");

  # The packages of a program by the author of these, and of the author's
  # libraries that the program is built with.
  ofAuthor = program: name: builtins.any (prefix: pkgs.lib.hasPrefix prefix name) [ program "dirforest" "opt-env-conf" "sydtest" "ical" "really-safe-money" "mergeless" "validity" ];

  programs = {
    hello = accepted {
      packages = [ pkgs.hello ];
      declared = { inherit eligibleCompilation; };
    };
    jq = accepted {
      packages = [ pkgs.jq ];
      declared = {
        inherit eligibleCompilation;
        # It compiles in a parser that Bison generates.
        notAParserGenerator = "jq is a JSON processor, which generates no parsers.";
      };
    };
    curl = accepted {
      packages = [ pkgs.curl ];
      parts = {
        perl = none "curl only runs its own scripts with it while building.";
      };
    };
    sqlite = accepted {
      packages = [ pkgs.sqlite ];
      declared = { inherit eligibleCompilation; };
    };
    feedback = accepted {
      inherit (flakeOf sources.feedback) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/feedback.nix;
      packages = [ (default sources.feedback) ];
      ours.packages = name: name == "feedback";
      parts = pkgs.lib.recursiveUpdate (sdistOrigins sources.feedback ([ (default sources.feedback) ] ++ map (name: (pkgsOf sources.feedback).haskellPackages.${name}) [ "autodocodec" "autodocodec-schema" "autodocodec-yaml" "safe-coloured-text" "safe-coloured-text-layout" "safe-coloured-text-terminfo" "validity" "validity-aeson" "validity-bytestring" "validity-containers" "validity-scientific" "validity-text" "validity-unordered-containers" "validity-vector" ])) {
        # Its source holds no license file of its own, but that of its
        # repository.
        feedback.notice.text = sources.feedback + "/LICENSE";
        xz.notice = {
          files = [ "COPYING" "COPYING.0BSD" ];
          excludedFiles = [ "COPYING.GPLv2" "COPYING.GPLv3" "COPYING.LGPLv2.1" ];
          reason = "COPYING says liblzma is under 0BSD, whose text COPYING.0BSD is; the GPL and the LGPL are those of its programs and scripts, in its bin output.";
        };
      };
    };
    hopinion = accepted {
      inherit (flakeOf sources.hopinion) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/hopinion.nix;
      packages = [ (default sources.hopinion) ];
      ours.packages = name: builtins.elem name [ "hopinion" "hopinion-rules" "hopinion-hie" "opt-env-conf" ];
      # They declare no license, and only their author has committed to them.
      ours.copyrightHeld = soleAuthor [ "hopinion" "hopinion-rules" "hopinion-hie" ];
      parts = sdistOrigins sources.hopinion [ (pkgsOf sources.hopinion).haskellPackages.opt-env-conf ];
    };
    smos = accepted {
      inherit (flakeOf sources.smos) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/smos.nix;
      # What it releases, but for the test libraries its packages also build,
      # which hold sydtest, and its end-to-end tests.
      packages = builtins.filter (pkg: !(pkgs.lib.hasSuffix "-gen" (pkgs.lib.getName pkg)) && pkgs.lib.getName pkg != "smos-e2e") (released sources.smos);
      ours = {
        packages = ofAuthor "smos";
        # They declare no license nixpkgs knows, or MIT, but hold no license
        # file to give its notice with.
        copyrightHeld = authorHolds [ "smos-stripe-client" "ical" "ical-recurrence" "sydtest" ]
          // soleAuthor [ "conformance" "cursor-dirforest" "cursor-dirforest-brick" "dirforest" "prometheus-ghc-stats" "prometheus-wai" "template-haskell-reload" "validity-case-insensitive" "validity-network-uri" ];
        # Its release links to these files of its source rather than copying
        # them.
        paths = map (file: builtins.path { path = sources.smos + "/mime/${file}"; }) [ "smos.desktop" "smos.mime-type" ];
      };
      # Others have contributed to the packages of smos's repository, whose
      # LICENSE is their notice.
      parts = sdistOrigins sources.smos [ (pkgsOf sources.smos).haskellPackages.opt-env-conf ] // {
        bash = none "Only the tz database is built with it, for the shebang of its tzselect; smos's packages take the tz database for their test suites alone, so neither is distributed.";
      }
        // pkgs.lib.genAttrs [ "smos" "smos-api" "smos-archive" "smos-calendar-import" "smos-cli" "smos-client" "smos-cursor" "smos-data" "smos-directory" "smos-docs-site" "smos-e2e" "smos-github" "smos-jobhunt" "smos-notify" "smos-query" "smos-report" "smos-report-cursor" "smos-scheduler" "smos-server" "smos-single" "smos-sync" "smos-web-assets" "smos-web-server" ]
        (name: {
          notice = {
            text = sources.smos + "/LICENSE";
            reason = "Its source holds no license file of its own, but its repository holds that of all its packages.";
          };
        } // pkgs.lib.optionalAttrs (name == "smos-cursor") {
          licenses = {
            are = [ "MIT" ];
            reason = "It declares no license, but the LICENSE of the smos repository it is in is MIT.";
          };
        });
    };
    intray = accepted {
      inherit (flakeOf sources.intray) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/intray.nix;
      # What it releases, but for the test libraries its packages also build.
      packages = builtins.filter (pkg: !(pkgs.lib.hasSuffix "-gen" (pkgs.lib.getName pkg))) (released sources.intray);
      ours.packages = ofAuthor "intray";
      # They declare no license nixpkgs knows, or hold no license file to give
      # their notice with, and their author holds the whole copyright of them.
      ours.copyrightHeld = authorHolds [ "intray-api" "intray-cli" "intray-cli-data" "intray-client" "intray-notification" ]
        // soleAuthor [ "mergeless" "mergeless-persistent" ];
      parts = sdistOrigins sources.intray [ (pkgsOf sources.intray).haskellPackages.opt-env-conf ];
    };
    # It compiles skylighting, which is under GPL-2.0-only, into code its author
    # holds alone.
    # The GPL asks that the whole be offered under it, and that code is not.
    centjes = rejected {
      inherit (flakeOf sources.centjes) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/centjes.nix;
      packages = released sources.centjes;
      ours.packages = ofAuthor "centjes";
      # They declare no license nixpkgs knows, or an unfree one.
      ours.copyrightHeld = authorHolds [ "centjes" "centjes-chart" "centjes-cryptocurrencies" "centjes-gen" "centjes-import-cornercard" "centjes-import-neon" "centjes-import-revolut" "centjes-stocks" "centjes-stripe" "centjes-switzerland" "centjes-vim" "opt-env-conf-test" "really-safe-money" "really-safe-money-gen" "sydtest" "sydtest-aeson" "sydtest-mutation-runtime" ];
      # centjes-switzerland runs typst, whose store path is spliced into its
      # wrapper.
      extraRoots = [ (pkgsOf sources.centjes).typst ];
      parts.centjes-vim.vendored = { code = [ ]; reason = "Its source is the vim syntax and filetype files of its own."; };
    };
    autorecorder = accepted {
      inherit (flakeOf sources.autorecorder) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/autorecorder.nix;
      packages = [ (default sources.autorecorder) ];
      # Its wrapper puts a copy of util-linux's setsid on its PATH.
      extraRoots = [ (default sources.autorecorder).passthru.setsid ];
      ours.packages = ofAuthor "autorecorder";
      # They declare MIT, but hold no license file to give its notice with.
      ours.copyrightHeld = soleAuthor [ "autorecorder" "dirforest" ];
    };
    dnscheck = accepted {
      inherit (flakeOf sources.dnscheck) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/dnscheck.nix;
      packages = [ (default sources.dnscheck) ];
      ours.packages = ofAuthor "dnscheck";
      # They declare no license, or one of their own, and their author holds
      # the whole copyright of them.
      ours.copyrightHeld = authorHolds [ "dnscheck" "sydtest" "sydtest-mutation-runtime" ];
      declared.modificationPermitted = sydtestModificationPermitted;
    };
    linkcheck = accepted {
      inherit (flakeOf sources.linkcheck) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/linkcheck.nix;
      packages = [ (default sources.linkcheck) ];
      ours.packages = ofAuthor "linkcheck";
      # It declares MIT, but its release holds no license file to give its
      # notice with.
      ours.copyrightHeld = soleAuthor [ "validity-network-uri" ];
      parts = sdistOrigins sources.linkcheck [ (pkgsOf sources.linkcheck).haskellPackages.opt-env-conf ];
    };
    upcheck = accepted {
      inherit (flakeOf sources.upcheck) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/upcheck.nix;
      packages = [ (default sources.upcheck) ];
      ours.packages = ofAuthor "upcheck";
      # They declare no license, or one of their own, and their author holds
      # the whole copyright of them.
      ours.copyrightHeld = authorHolds [ "upcheck" "sydtest" "sydtest-mutation-runtime" ];
      declared.modificationPermitted = sydtestModificationPermitted;
    };
    bevel = accepted {
      inherit (flakeOf sources.bevel) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/bevel.nix;
      # What it releases, but for the test libraries its packages also build.
      packages = builtins.filter (pkg: !(pkgs.lib.hasSuffix "-gen" (pkgs.lib.getName pkg))) (released sources.bevel);
      declared = { inherit eligibleCompilation; };
      ours.packages = ofAuthor "bevel";
      # They declare no license nixpkgs knows, or an unfree one, or MIT, but
      # hold no license file to give its notice with.
      ours.copyrightHeld = authorHolds [ "bevel-api" "bevel-api-server" "bevel-api-server-data" "bevel-cli" "bevel-client" "bevel-client-data" "bevel-data" "bevel-gather" "bevel-harness" "bevel-select" "sydtest" ]
        // soleAuthor [ "appendful" "appendful-persistent" "genvalidity-appendful" "prometheus-ghc-stats" "prometheus-wai" ];
      parts = sdistOrigins sources.bevel [ (pkgsOf sources.bevel).haskellPackages.opt-env-conf ] // {
        x86_64-unknown-linux-musl-gcc = none "It only compiles the static archives of sqlite and zlib that bevel-gather links with musl-gcc, which takes the runtime of GCC from the gcc that links it.";
        bevel-gather.vendored = { code = [ ]; reason = "Its source is one C file of its own, which only includes the headers of libc and sqlite."; };
        bevel-harness.vendored = { code = [ ]; reason = "Its source is the bash and zsh scripts of its own."; };
        bevel-select.vendored = { code = [ ]; reason = "Its workspace holds only its own crate; those it depends on are crates of their own."; };
      };
    };
    ripgrep = accepted {
      packages = [ pkgs.ripgrep ];
      parts = {
        bstr = {
          notice = {
            files = [ "COPYING" "LICENSE-MIT" ];
            reason = "It is taken under MIT, and COPYING says it is under Apache-2.0 or MIT, at the recipient's choice.";
          };
        };
        encoding_rs = {
          notice = {
            files = [ "COPYRIGHT" "LICENSE-APACHE" "LICENSE-WHATWG" ];
            reason = "It is taken under Apache-2.0, with the data of the WHATWG under BSD-3-Clause in LICENSE-WHATWG, as COPYRIGHT says.";
          };
        };
        encoding_rs_io = {
          notice = {
            files = [ "COPYING" "LICENSE-MIT" ];
            reason = "It is taken under MIT, and COPYING says it is under Apache-2.0 or MIT, at the recipient's choice.";
          };
        };
        pcre2-sys = {
          versions = [ "0.2.10" ];
          cSources = {
            unused = [ "upstream/" ];
            reason = "Its build script links the pcre2 that pkg-config finds, which nixpkgs provides, and compiles the PCRE2 it vendors only for a static build; rg needs libpcre2-8.so.0.";
          };
        };
        ripgrep = {
          licenses = {
            are = [ "Unlicense" ];
            reason = "It is under the Unlicense or MIT, at the recipient's choice, which nixpkgs lists as if both applied.";
          };
          vendored = {
            code = [ ];
            reason = "Its workspace holds only crates of its own; those it depends on are crates of their own.";
          };
        };
      };
    };
    marginalia = accepted {
      inherit (flakeOf sources.marginalia) checkPkgs modificationDate nixpkgsRevision;
      known = import ./known/marginalia.nix;
      packages = [ (default sources.marginalia) ];
      declared = {
        inherit eligibleCompilation;
        # libgit2-sys compiles in code of OpenSSL, whose condition 5 forbids
        # calling what is derived from it OpenSSL.
        distinctName = "marginalia is not called OpenSSL, nor has it in its name.";
      };
      ours.packages = name: name == "marginalia";
      # It declares no license.
      ours.copyrightHeld = authorHolds [ "marginalia" ];
      # libgit2-sys compiles in the wildmatch of Rich Salz.
      licenseTerms."LicenseRef-Rich-Salz" = {
        asks = "notice";
        reason = "Its terms ask that its source keeps its notice, that what is distributed acknowledges Rich Salz in its documentation, and that an altered version is marked as such; its notice on the licenses page names him, and the comment it is given with says who modified it.";
      };
      # The build script reads languages.json from the flake's input of tokei.
      parts = {
        marginalia.vendored = {
          code = [{
            name = "The comment syntax of tokei's languages.json";
            licenses = [ "MIT" ];
            texts = [ (sources.marginalia.inputs.tokei + "/LICENCE-MIT") ];
          }];
          reason = "Its build script generates its table of comment syntax from the languages.json of tokei, which is under MIT or Apache-2.0, taken here under MIT; the rest of its source is its own.";
        };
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

  # Every program's results, by its name.
  results = pkgs.linkFarm "licensure-e2e-programs" (pkgs.lib.concatLists (pkgs.lib.mapAttrsToList
    (name: program: pkgs.lib.mapAttrsToList (file: path: { name = "${name}/${file}"; inherit path; }) program.files)
    programs));

  # What licensure makes of every program with its known file as its own
  # overrides, to assert that every entry of each known file still applies.
  knownResults = pkgs.linkFarm "licensure-e2e-programs-known" (pkgs.lib.mapAttrsToList
    (name: program: { name = "${name}/${program.knownResult.name}"; inherit (program.knownResult) path; })
    programs);
}
