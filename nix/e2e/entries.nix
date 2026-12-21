# How the builder's entries are split into what the two stages read, checked
# as it evaluates: each case, what it is given, and what each stage must get.
{ pkgs }:
let
  inherit (pkgs) lib;
  inherit (pkgs.licensure.stages) entries;

  # Whether evaluating something fails, as a key the builder does not know or
  # a declaration without its reason must.
  fails = value: !(builtins.tryEval (builtins.deepSeq value value)).success;

  full = entries {
    parts = {
      lib = {
        versions = [ "1" "2" ];
        licenses = { are = [ "MIT" ]; reason = "It says so."; };
        vendored = {
          code = [{ name = "zlib"; licenses = [ "Zlib" ]; noticeFiles = [ "zlib/zlib.h" ]; }];
          reason = "It holds zlib.";
        };
        notice = { files = [ "LICENSE" ]; excludedFiles = [ "COPYING" ]; reason = "COPYING is its programs'."; };
        sources = {
          paths = [ ./entries.nix ];
          origins."lib-sdist/lib-1.tar.gz".git = { repository = "https://example.org/lib.git"; revision = "v1"; subpath = "lib"; };
          reason = "It is built from this, which nixpkgs does not name.";
        };
      };
      binding.cSources = {
        own = [ "cbits/" ];
        vendored = [{ name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash/" ]; inPartLicenseFiles = true; }];
        reason = "Its cbits are its own.";
      };
      crate.choice = { are = [ "MIT" ]; reason = "It is taken under MIT."; };
      scripts.form = { is = "object"; reason = "Its scripts are compiled to bytecode as they are installed."; };
      only-notice.notice.text = ./entries.nix;
      spdx-notice.notice = { license = "MIT"; copyright = "Copyright (c) 2025 Jane Doe"; reason = "Its cabal file says it is MIT, but it holds no license file."; };
    };
    extraParts.bulma = { version = "1.0.4"; licenses = [ "MIT" ]; use = "embedded"; form = { is = "source"; reason = "It is served as it is."; }; notice.text = ./entries.nix; };
  };

  cases = {
    "an entry's declarations go to the stage that reads each" = full.parts == {
      lib = {
        versions = [ "1" "2" ];
        licenses = [ "MIT" ];
        vendored = { code = [{ name = "zlib"; licenses = [ "Zlib" ]; }]; reason = "It holds zlib."; };
        reason = "It says so.";
      };
      binding = {
        cSources = { own = [ "cbits/" ]; vendored = [{ name = "xxHash"; licenses = [ "BSD-2-Clause" ]; files = [ "xxHash/" ]; }]; };
        reason = "Its cbits are its own.";
      };
      crate.choice = { licenses = [ "MIT" ]; reason = "It is taken under MIT."; };
      scripts.form = { is = "object"; reason = "Its scripts are compiled to bytecode as they are installed."; };
      bulma.form = { is = "source"; reason = "It is served as it is."; };
    };
    "an entry's notices and sources go to the second stage, scoped to its versions" = full.fulfilments == {
      lib = {
        versions = [ "1" "2" ];
        licenseFiles = [ "LICENSE" ];
        excludedLicenseFiles = [ "COPYING" ];
        reason = "COPYING is its programs'.";
        sources = {
          paths = [ ./entries.nix ];
          origins."lib-sdist/lib-1.tar.gz".git = { repository = "https://example.org/lib.git"; revision = "v1"; subpath = "lib"; };
          reason = "It is built from this, which nixpkgs does not name.";
        };
        vendored.zlib.noticeFiles = [ "zlib/zlib.h" ];
      };
      binding.vendored.xxHash.inPartLicenseFiles = true;
      only-notice.text = ./entries.nix;
      spdx-notice = { spdxNotice = { license = "MIT"; copyright = "Copyright (c) 2025 Jane Doe"; }; reason = "Its cabal file says it is MIT, but it holds no license file."; };
      bulma.text = ./entries.nix;
    };
    "a part no walk finds is listed as one" = full.extraParts == [{ name = "bulma"; version = "1.0.4"; licenses = [ "MIT" ]; use = "embedded"; }];
    "what is ours can be named in a list" = (entries { ours.packages = [ "app" ]; }).isOurs "app" && !((entries { ours.packages = [ "app" ]; }).isOurs "other");
    "what is ours can be a predicate" = (entries { ours.packages = lib.hasPrefix "app-"; }).isOurs "app-cli";
    "a key it does not know fails" = fails (entries { parts.lib.licence = [ "MIT" ]; }).parts;
    "a key it does not know fails in a nested declaration" = fails (entries { parts.lib.notice.file = [ "LICENSE" ]; }).fulfilments;
    "a notice of a license without its copyright fails" = fails (entries { parts.lib.notice.license = "MIT"; }).fulfilments;
    "a notice of a copyright without its license fails" = fails (entries { parts.lib.notice.copyright = "Copyright (c) 2025 Jane Doe"; }).fulfilments;
    "a notice of a license with its text too fails" = fails (entries { parts.lib.notice = { license = "MIT"; copyright = "Copyright (c) 2025 Jane Doe"; text = ./entries.nix; }; }).fulfilments;
    "a notice of a license with license files too fails" = fails (entries { parts.lib.notice = { license = "MIT"; copyright = "Copyright (c) 2025 Jane Doe"; files = [ "LICENSE" ]; }; }).fulfilments;
    "a notice of a license with excluded license files too fails" = fails (entries { parts.lib.notice = { license = "MIT"; copyright = "Copyright (c) 2025 Jane Doe"; excludedFiles = [ "COPYING" ]; }; }).fulfilments;
    "a key it does not know fails in ours" = fails (entries { ours.copyright = { }; }).copyrightHeld;
    "licenses without why fail" = fails (entries { parts.lib.licenses.are = [ "MIT" ]; }).parts;
    "a form without why fails" = fails (entries { parts.lib.form.is = "source"; }).parts;
    "a key it does not know fails in a form" = fails (entries { parts.lib.form = { is = "source"; reason = "It is."; was = "object"; }; }).parts;
    "a key it does not know fails in obligations" = fails (entries { parts.lib.obligations = { sources = false; reason = "It is beside it."; }; }).parts;
    "a key it does not know fails in a use" = fails (entries { parts.lib.use = { is = "static"; reason = "It is."; was = "none"; }; }).parts;
    "a key it does not know fails in sources" = fails (entries { parts.lib.sources = { path = [ ./entries.nix ]; reason = "It is built from this."; }; }).fulfilments;
    "a key it does not know fails in where a source can be fetched from" = fails (entries { parts.lib.sources = { origins.a.fetched = { urls = [ "https://example.org/a.tar.gz" ]; sha256 = ""; }; reason = "It is fetched from there."; }; }).fulfilments;
    "where a source can be fetched from is no edits" = fails (entries { parts.lib.sources = { origins.a.edits = ""; reason = "It is edited."; }; }).fulfilments;
    "where a source can be fetched from is of one kind" = fails (entries { parts.lib.sources = { origins.a = { fetched.urls = [ "https://example.org/a.tar.gz" ]; git = { repository = "https://example.org/a.git"; revision = "v1"; }; }; reason = "It is fetched from there."; }; }).fulfilments;
    "where a source can be fetched from says what a licenses page needs" = fails (entries { parts.lib.sources = { origins.a.git.repository = "https://example.org/a.git"; reason = "It is fetched from there."; }; }).fulfilments;
    "an extra part named in parts too fails" = fails (entries { parts.bulma.notice.text = ./entries.nix; extraParts.bulma = { version = "1"; licenses = [ "MIT" ]; use = "embedded"; }; }).fulfilments;
    "an act's own entries are split as those in parts are" =
      let
        entry = { use = { is = "none"; reason = "Only its build runs it."; }; notice.text = ./entries.nix; };
        inParts = entries { parts.which = entry; };
        inAct = entries { actParts.release.which = entry; };
      in
      inAct.actParts == { release = inParts.parts; } && inAct.actFulfilments == { release = inParts.fulfilments; };
    "an entry that says nothing but its versions goes to the first stage, which fails on it" =
      (entries { parts.lib.versions = [ "1" ]; }).parts == { lib.versions = [ "1" ]; };
    "an empty entry goes to the first stage, which fails on it" =
      (entries { parts.lib = { }; }).parts == { lib = { }; };
    "an act's own entry that says nothing but its versions goes to the first stage, which fails on it" =
      (entries { actParts.release.lib.versions = [ "1" ]; }).actParts == { release.lib.versions = [ "1" ]; };
    "an act's own empty entry goes to the first stage, which fails on it" =
      (entries { actParts.release.lib = { }; }).actParts == { release.lib = { }; };
    "an entry of a notice alone goes to the second stage alone" =
      let
        split = entries { parts.lib.notice.text = ./entries.nix; actParts.release.lib.notice.text = ./entries.nix; };
      in
      split.parts == { } && split.actParts == { release = { }; };
    "an extra part whose entry says nothing besides is no entry" =
      (entries { extraParts.bulma = { version = "1"; licenses = [ "MIT" ]; use = "embedded"; }; }).parts == { };
    "a key it does not know fails in an act's own entry" = fails (entries { actParts.release.lib.licence = [ "MIT" ]; }).actParts;
    "an extra part named in an act's own entries fails" = fails (entries { actParts.release.bulma.notice.text = ./entries.nix; extraParts.bulma = { version = "1"; licenses = [ "MIT" ]; use = "embedded"; }; }).actFulfilments;
  };
  failed = builtins.attrNames (lib.filterAttrs (_: passed: !passed) cases);
in
assert lib.assertMsg (failed == [ ]) "licensure's entries: these cases failed: ${lib.concatStringsSep "; " failed}";
pkgs.runCommand "e2e-entries" { } "touch $out"
