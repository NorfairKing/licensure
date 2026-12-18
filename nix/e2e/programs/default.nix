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
  # The date of the revision of a flake, as YYYY-MM-DD.
, dateOf
  # That of licensure's nixpkgs, by which it made the changes it makes to the
  # programs of nixpkgs here.
, modificationDate
}:
let
  sources = import ./sources.nix;
  nixpkgsDate = modificationDate;

  # The nixpkgs of a flake, as a check of it that uses licensure would have it.
  pkgsOf = flake: import flake.inputs.nixpkgs {
    system = "x86_64-linux";
    overlays = map (name: import (flake.inputs.${name} + "/nix/overlay.nix"))
      (builtins.filter (name: flake.inputs ? ${name}) [ "validity" "autodocodec" "safe-coloured-text" "opt-env-conf" ])
    ++ [ overlay ];
  };

  # What a check of a flake that uses licensure runs it with: the flake's
  # nixpkgs, and the date of its revision.
  flakeOf = flake: {
    checkPkgs = pkgsOf flake;
    modificationDate = dateOf flake.inputs.nixpkgs;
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
  # licensure knows and what its known file adds to that, and the check that
  # every entry of its known file still applies, with them as its own.
  # [ref:Known]
  run = { checkPkgs ? pkgs, modificationDate ? nixpkgsDate, packages, ours ? { }, extraRoots ? [ ], parts ? { }, known ? noKnown, licenseTerms ? { }, declared ? { } }: rec {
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
      inherit modificationDate;
      known = {
        parts = mainKnown.parts // known.parts;
        fulfilments = mainKnown.fulfilments // known.fulfilments;
        inherit (mainKnown) licenseTerms;
      };
    };
    inherit (licenses) obligations;
    split = checkPkgs.licensure.stages.entries { inherit ours parts; };
    # With its known file as its own, what that says of how a part is used
    # holds even where licensure could tell, so where it names GCC, GCC's
    # runtime is compiled in wherever it is in what is distributed.
    knownPolicy = policy // { declared = pkgs.lib.optionalAttrs (known.parts ? gcc) { inherit eligibleCompilation; } // policy.declared; };
    knownObligations = checkPkgs.licensure.stages.obligations {
      inherit acts;
      inherit (shared) audiences;
      policy = knownPolicy;
      inherit (split) isOurs copyrightHeld ourPaths;
      parts = split.parts // known.parts;
      knownParts = mainKnown.parts;
    };
    knownLicenses = checkPkgs.licensure.stages.fulfil {
      inherit modificationDate;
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
      # With its known file as its own, what licensure says is wrong, none of
      # which licensure-e2e-known checks is that an entry can go.
      knownResult = { name = "refused.log"; path = "${pkgs.testers.testBuildFailure ran.knownObligations}/testBuildFailure.log"; };
    };

  none = reason: { use = { is = "none"; inherit reason; }; };

  # How we know that GCC's runtime, where it is compiled into or loaded into a
  # program, is there under its exception: only nixpkgs' compilers compile
  # these programs.
  eligibleCompilation = "Only nixpkgs' compilers compile it, GCC, GHC or rustc, which are GPL-compatible free software, without any plugin.";

  # The source of a part of the author of these, which comes along with what
  # is distributed, as the policy says, is what nixpkgs builds it from.
  ownSources = names: pkgs.lib.genAttrs names (_: { sources.reason = "It is built from its src alone, which its author publishes."; });

  # Only its author has committed to it.
  soleAuthor = names: pkgs.lib.genAttrs names (_: "Only its author has committed to it.");

  # Its author holds the whole copyright of it, as they say.
  authorHolds = names: pkgs.lib.genAttrs names (_: "Its author holds the whole copyright of it.");

  # The packages of a program of the author of these, and the libraries of
  # theirs it is built with, which their own builds build.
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
      inherit (flakeOf sources.feedback) checkPkgs modificationDate;
      known = import ./known/feedback.nix;
      packages = [ (default sources.feedback) ];
      ours.packages = name: name == "feedback";
      # Its source holds no license file of its own, but that of its
      # repository.
      parts.feedback = {
        notice.text = sources.feedback + "/LICENSE";
        sources.reason = "It is built from its src alone, which its author publishes.";
      };
    };
    hopinion = accepted {
      inherit (flakeOf sources.hopinion) checkPkgs modificationDate;
      known = import ./known/hopinion.nix;
      packages = [ (default sources.hopinion) ];
      ours.packages = name: builtins.elem name [ "hopinion" "hopinion-rules" "hopinion-hie" "opt-env-conf" ];
      # They declare no license, and only their author has committed to them.
      ours.copyrightHeld = soleAuthor [ "hopinion" "hopinion-rules" "hopinion-hie" ];
      parts = ownSources [ "opt-env-conf" ];
    };
    smos = accepted {
      inherit (flakeOf sources.smos) checkPkgs modificationDate;
      known = import ./known/smos.nix;
      # What it releases, but for the test libraries its packages also build,
      # which hold sydtest.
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
      parts = ownSources [ "opt-env-conf" ]
        // {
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
      inherit (flakeOf sources.intray) checkPkgs modificationDate;
      known = import ./known/intray.nix;
      # What it releases, but for the test libraries its packages also build.
      packages = builtins.filter (pkg: !(pkgs.lib.hasSuffix "-gen" (pkgs.lib.getName pkg))) (released sources.intray);
      ours.packages = ofAuthor "intray";
      # They declare no license nixpkgs knows, or hold no license file to give
      # their notice with, and their author holds the whole copyright of them.
      ours.copyrightHeld = authorHolds [ "intray-api" "intray-cli" "intray-cli-data" "intray-client" "intray-notification" ]
        // soleAuthor [ "mergeless" "mergeless-persistent" ];
      parts = ownSources [ "opt-env-conf" ];
    };
    # It compiles in skylighting, under the GPL 2.0 only, into what is its
    # author's alone, which the GPL asks to be offered under it.
    centjes = rejected {
      inherit (flakeOf sources.centjes) checkPkgs modificationDate;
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
      inherit (flakeOf sources.autorecorder) checkPkgs modificationDate;
      known = import ./known/autorecorder.nix;
      packages = [ (default sources.autorecorder) ];
      # Its wrapper puts a copy of util-linux's setsid on its PATH.
      extraRoots = [ (default sources.autorecorder).passthru.setsid ];
      ours.packages = ofAuthor "autorecorder";
      # They declare MIT, but hold no license file to give its notice with.
      ours.copyrightHeld = soleAuthor [ "autorecorder" "dirforest" ];
    };
    dnscheck = accepted {
      inherit (flakeOf sources.dnscheck) checkPkgs modificationDate;
      known = import ./known/dnscheck.nix;
      packages = [ (default sources.dnscheck) ];
      ours.packages = ofAuthor "dnscheck";
      # They declare no license, or one of their own, and their author holds
      # the whole copyright of them.
      ours.copyrightHeld = authorHolds [ "dnscheck" "sydtest" "sydtest-mutation-runtime" ];
      # It runs its checks with sydtest, which is under the Sydtest License,
      # not a free one, so the terms of what is distributed are its author's.
      declared.modificationPermitted = "Its author, who holds the whole copyright of it and of sydtest, permits modifying them for one's own use, and reverse engineering them to debug that.";
      parts = ownSources [ "opt-env-conf" ];
    };
    linkcheck = accepted {
      inherit (flakeOf sources.linkcheck) checkPkgs modificationDate;
      known = import ./known/linkcheck.nix;
      packages = [ (default sources.linkcheck) ];
      ours.packages = ofAuthor "linkcheck";
      # It declares MIT, but its release holds no license file to give its
      # notice with.
      ours.copyrightHeld = soleAuthor [ "validity-network-uri" ];
      parts = ownSources [ "opt-env-conf" ];
    };
    upcheck = accepted {
      inherit (flakeOf sources.upcheck) checkPkgs modificationDate;
      known = import ./known/upcheck.nix;
      packages = [ (default sources.upcheck) ];
      ours.packages = ofAuthor "upcheck";
      # They declare no license, or one of their own, and their author holds
      # the whole copyright of them.
      ours.copyrightHeld = authorHolds [ "upcheck" "sydtest" "sydtest-mutation-runtime" ];
      # It runs its checks with sydtest, which is under the Sydtest License,
      # not a free one, so the terms of what is distributed are its author's.
      declared.modificationPermitted = "Its author, who holds the whole copyright of it and of sydtest, permits modifying them for one's own use, and reverse engineering them to debug that.";
      parts = ownSources [ "opt-env-conf" ];
    };
    bevel = accepted {
      inherit (flakeOf sources.bevel) checkPkgs modificationDate;
      known = import ./known/bevel.nix;
      # What it releases, but for the test libraries its packages also build.
      packages = builtins.filter (pkg: !(pkgs.lib.hasSuffix "-gen" (pkgs.lib.getName pkg))) (released sources.bevel);
      declared = { inherit eligibleCompilation; };
      ours.packages = ofAuthor "bevel";
      # They declare no license nixpkgs knows, or an unfree one, or MIT, but
      # hold no license file to give its notice with.
      ours.copyrightHeld = authorHolds [ "bevel-api" "bevel-api-server" "bevel-api-server-data" "bevel-cli" "bevel-client" "bevel-client-data" "bevel-data" "bevel-gather" "bevel-harness" "bevel-select" "sydtest" ]
        // soleAuthor [ "appendful" "appendful-persistent" "genvalidity-appendful" "prometheus-ghc-stats" "prometheus-wai" ];
      parts = ownSources [ "opt-env-conf" ] // {
        x86_64-unknown-linux-musl-gcc = none "It only compiles the static archives of sqlite and zlib that bevel-gather links with musl-gcc, which takes the runtime of GCC from the gcc that links it.";
        bevel-gather.vendored = { code = [ ]; reason = "Its source is one C file of its own, which only includes the headers of libc and sqlite."; };
        bevel-harness.vendored = { code = [ ]; reason = "Its source is the bash and zsh scripts of its own."; };
        bevel-select.vendored = { code = [ ]; reason = "Its workspace holds only its own crate; those it depends on are crates of their own."; };
      };
    };
    ripgrep = accepted {
      packages = [ pkgs.ripgrep ];
      declared = { inherit eligibleCompilation; };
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
      inherit (flakeOf sources.marginalia) checkPkgs modificationDate;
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

  # Every program's results, by its name, for licensure-e2e-golden.
  results = pkgs.linkFarm "licensure-e2e-programs" (pkgs.lib.concatLists (pkgs.lib.mapAttrsToList
    (name: program: pkgs.lib.mapAttrsToList (file: path: { name = "${name}/${file}"; inherit path; }) program.files)
    programs));

  # That every entry of each program's known file still applies.
  # What licensure makes of every program with its known file as its own, for
  # licensure-e2e-known.
  knownResults = pkgs.linkFarm "licensure-e2e-programs-known" (pkgs.lib.mapAttrsToList
    (name: program: { name = "${name}/${program.knownResult.name}"; inherit (program.knownResult) path; })
    programs);
}
