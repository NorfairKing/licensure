# licensure's two stages over small fixtures, and once its builder as a
# consuming flake calls it: mostly C packages, a library compiled in, a
# library loaded at run time and a program shipped alongside, all used by one
# app, and besides them a Haskell program and a NixOS system that runs a
# service.
{ pkgs
, modificationDate
, nixpkgsRevision
  # nixpkgs as the README's flake takes it, whose lib records the revision of
  # nixpkgs, so that licensure finds its date and revision itself.
, flakePkgs
}:
let
  inherit (pkgs) lib stdenv;

  # A fixture as though it were fetched as fetchurl fetches a source, by a URL
  # and the hash of its contents, so that a licenses page can point at it,
  # as at the source of any part of others.
  # It copies the fixture rather than fetching it, so that no check needs the
  # network, so its hash must be that of the fixture.
  fetchedFixtureOf = name: fixture: hash: pkgs.runCommand name
    {
      outputHashMode = "recursive";
      outputHash = hash;
      urls = [ "https://example.org/${name}.tar.gz" ];
    } "cp -r ${fixture} $out";

  libstatic = stdenv.mkDerivation {
    pname = "libstatic";
    version = "1.0";
    src = ./fixtures/libstatic;
    buildPhase = ''
      $CC -c static.c -o static.o
      $AR rcs libstatic.a static.o
    '';
    installPhase = ''
      install -D libstatic.a $out/lib/libstatic.a
    '';
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  libdynamic = stdenv.mkDerivation {
    pname = "libdynamic";
    version = "2.0";
    src = fetchedFixtureOf "libdynamic" ./fixtures/libdynamic "sha256-44tlZAMB4z7EGTl1ud1S5PH+sTaKeKrT3pw82Bcp6FA=";
    buildPhase = ''
      $CC -shared -fPIC dynamic.c -o libdynamic.so
    '';
    installPhase = ''
      install -D libdynamic.so $out/lib/libdynamic.so
    '';
    meta.license = lib.licenses.lgpl21Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  tool = stdenv.mkDerivation {
    pname = "tool";
    version = "3.0";
    src = fetchedFixtureOf "tool" ./fixtures/tool "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0=";
    buildPhase = ''
      $CC tool.c -o tool
    '';
    installPhase = ''
      install -D tool $out/bin/tool
    '';
    meta.license = lib.licenses.gpl3Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # A patch as fetchpatch fetches one, given what it fetches, the hash of
  # that and fetchpatch's arguments but its URL and hash, with the script
  # fetchpatch runs on what it fetches given those.
  # It copies the patch rather than fetching it, so that no check needs the
  # network, so the patch must be what that script makes of what is fetched.
  fetchedPatchOf = name: patch: hash: args: pkgs.runCommand name
    {
      outputHash = hash;
      urls = [ "https://example.org/${name}" ];
      inherit (pkgs.fetchpatch ({ url = "https://example.org/${name}"; hash = lib.fakeHash; } // args)) postFetch;
    } "cp ${patch} $out";

  # The tool, from a source fetched as fetchurl fetches one, by a URL and by
  # mirrors, one of which nixpkgs knows, with patches fetched as fetchpatch
  # fetches them, one of which it reverses, and built with a file of nixpkgs,
  # so that what a licenses page says of where each can be fetched can be
  # compared with what is known.
  # It copies the tool's own source rather than fetching it, so that no check
  # needs the network.
  fetchedTool = tool.overrideAttrs {
    pname = "fetched-tool";
    src = pkgs.runCommand "fetched-tool-source"
      {
        outputHashMode = "recursive";
        outputHash = "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0=";
        urls = [ "https://example.org/fetched-tool-3.0.tar.gz" "mirror://hackage/fetched-tool-3.0/fetched-tool-3.0.tar.gz" "mirror://nowhere/fetched-tool-3.0.tar.gz" ];
      } "cp -r ${./fixtures/tool} $out";
    patches = [
      (fetchedPatchOf "tool-patched.patch" ./fixtures/tool-patched.patch "sha256-wKtnGtY+urQH3ZZ6sug2tdXKTHnY6PPn4t56KhoDE00=" { })
      (fetchedPatchOf "tool-reverted.patch" ./fixtures/tool-unpatched.patch "sha256-ZEIepMxnajEXySX4OL2jEMR65Ilayac0udnrM1I2tSc=" { revert = true; })
    ];
    nixpkgsFile = pkgs.path + "/COPYING";
  };
  fetchedObligations = obligationsOf {
    packages = [ fetchedTool ];
    extraRoots = [ ];
    without = [ "libstatic" "libdynamic" "tool" ];
    # Nothing given loads a library under the LGPL.
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    parts.fetched-tool = fixturePart;
  };
  fetchedLicenses = fulfilOf { obligations = fetchedObligations; };
  # The tool, from its fixture checked out of a repository as fetchFromGitHub
  # checks one out, with a patch applied by applyPatches, which passes on what
  # its src says of where it was fetched from, though what it makes is not
  # what was fetched there.
  # It copies the tool's own source rather than fetching it, so that no check
  # needs the network.
  appliedPatchesObligations = obligationsOf {
    packages = [
      (tool.overrideAttrs {
        pname = "applied-patches-tool";
        src = pkgs.applyPatches {
          src = pkgs.runCommand "applied-patches-tool-source"
            {
              outputHashMode = "recursive";
              outputHash = "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0=";
              rev = "v3.0";
              passthru.gitRepoUrl = "https://example.org/tool.git";
            } "cp -r ${./fixtures/tool} $out";
          patches = [ ./fixtures/tool-patched.patch ];
        };
      })
    ];
    extraRoots = [ ];
    without = [ "libstatic" "libdynamic" "tool" ];
    # Nothing given loads a library under the LGPL.
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    parts.applied-patches-tool = fixturePart;
  };

  # The tool, from a directory of a tree fetched as fetchzip fetches one, with
  # its attributes structured as fetchurl's are, and from a directory of a
  # revision of a git repository as fetchgit fetches one, as a package of a
  # repository that holds several is built from its directory there.
  # Each copies the source of the nested tool rather than fetching it, so
  # that no check needs the network.
  fetchedTreeOf = name: attrs: pkgs.runCommand name
    ({
      outputHashMode = "recursive";
      outputHash = "sha256-HzqCyXHP3RIVnDj8bKV+Txr9uIrkSb4m7mWFrolAkzw=";
    } // attrs) "cp -r ${./fixtures/nested-tool} $out";
  subpathTools = [
    (tool.overrideAttrs {
      pname = "fetched-subpath-tool";
      src = "${fetchedTreeOf "fetched-tree" { __structuredAttrs = true; urls = [ "https://example.org/fetched-tree-3.0.tar.gz" ]; }}/sub";
    })
    (tool.overrideAttrs {
      pname = "git-subpath-tool";
      src = "${fetchedTreeOf "git-tree" { url = "https://example.org/tree.git"; rev = "v3.0"; leaveDotGit = false; }}/sub";
    })
    # The same, by the attributes of a derivation that checks out only the
    # directory sub of the repository, as fetchgit's rootDir does, and the
    # source is all of it.
    (tool.overrideAttrs {
      pname = "git-root-tool";
      src = pkgs.runCommand "git-root"
        {
          outputHashMode = "recursive";
          outputHash = "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0=";
          url = "https://example.org/tree.git";
          rev = "v3.0";
          leaveDotGit = false;
          rootDir = "sub";
          sparseCheckout = [ "sub" ];
        } "cp -r ${./fixtures/nested-tool/sub} $out";
    })
    # The same, by the .drv file of a derivation that checks out only the
    # directory lib of the repository, and the source is its directory sub.
    (tool.overrideAttrs {
      pname = "git-root-subpath-tool";
      src = "${fetchedTreeOf "git-root-tree" { __structuredAttrs = true; url = "https://example.org/tree.git"; rev = "v3.0"; leaveDotGit = false; rootDir = "lib"; sparseCheckout = [ "lib" ]; }}/sub";
    })
  ];
  # The tool, from a source tarball made by a derivation of its own, as
  # Haskell packages are built from the sdist that a derivation makes of a
  # repository, which no one else has, so no licenses page can point at it.
  generatedTool = tool.overrideAttrs {
    pname = "generated-tool";
    src = "${pkgs.runCommand "generated-tool-sdist" { } ''
      mkdir -p generated-tool-3.0 "$out"
      cp ${./fixtures/tool}/* generated-tool-3.0
      tar -czf "$out/generated-tool-3.0.tar.gz" generated-tool-3.0
    ''}/generated-tool-3.0.tar.gz";
  };
  generatedObligations = obligationsOf {
    packages = [ generatedTool ];
    extraRoots = [ ];
    without = [ "libstatic" "libdynamic" "tool" ];
    # Nothing given loads a library under the LGPL.
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    parts.generated-tool = fixturePart;
  };
  # The same, through the builder, with its entry saying where its source can
  # be fetched from, as the repository its tarball is made of.
  generatedLicenses = pkgs.licensure.licenses {
    acts.release = { gives = [ generatedTool ]; to = [ "recipients" ]; };
    inherit audiences modificationDate nixpkgsRevision;
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    parts.generated-tool = fixturePart // {
      sources = {
        origins."generated-tool-sdist/generated-tool-3.0.tar.gz".git = { repository = "https://example.org/generated-tool.git"; revision = "v3.0"; };
        reason = "Its tarball is made of this revision of its repository.";
      };
    };
  };

  subpathOriginsLicenses = fulfilOf {
    obligations = obligationsOf {
      packages = subpathTools;
      extraRoots = [ ];
      without = [ "libstatic" "libdynamic" "tool" ];
      # Nothing given loads a library under the LGPL.
      policy = removeAttrs policy [ "permitsModifyingOurs" ];
      parts = lib.genAttrs [ "fetched-subpath-tool" "git-subpath-tool" "git-root-tool" "git-root-subpath-tool" ] (_: fixturePart);
    };
  };

  # A program under the AGPL, changed by its build or not, for a NixOS system
  # to run as a network service.
  agplService = changed: tool.overrideAttrs (old: {
    pname = if changed then "agpl-changed" else "agpl-unchanged";
    postPatch = lib.optionalString changed "echo '// Changed.' >> tool.c";
    meta = old.meta // { license = lib.licenses.agpl3Only; };
  });
  # A system that runs a program as a service, and little else.
  servingSystem = program: import ../container-system.nix { inherit pkgs; } {
    documentation.enable = false;
    systemd.services.served = {
      wantedBy = [ "multi-user.target" ];
      serviceConfig.ExecStart = "${program}/bin/tool";
    };
  };

  libgpl = stdenv.mkDerivation {
    pname = "libgpl";
    version = "4.0";
    src = ./fixtures/libgpl;
    buildPhase = ''
      $CC -shared -fPIC gpl.c -o libgpl.so
    '';
    installPhase = ''
      install -D libgpl.so $out/lib/libgpl.so
    '';
    meta.license = lib.licenses.gpl3Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # Loads libgpl, which only it links against.
  libchained = stdenv.mkDerivation {
    pname = "libchained";
    version = "5.0";
    src = ./fixtures/libchained;
    buildInputs = [ libgpl ];
    buildPhase = ''
      $CC -shared -fPIC chained.c -o libchained.so -L${libgpl}/lib -lgpl
    '';
    installPhase = ''
      install -D libchained.so $out/lib/libchained.so
    '';
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # Ships a plugin that needs libchained without any search path that finds
  # it, which licensure refuses: the dynamic loader would not load it.
  pluginApp = stdenv.mkDerivation {
    name = "plugin-app";
    # Under the GPL, as what loads a library under it must be.
    meta.license = lib.licenses.gpl3Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
    src = ./fixtures/plugin;
    buildPhase = ''
      $CC -shared -fPIC plugin.c -o libplugin.so -L${libchained}/lib -lchained
    '';
    installPhase = ''
      install -D libplugin.so $out/lib/libplugin.so
    '';
    postFixup = "patchelf --remove-rpath $out/lib/libplugin.so";
  };

  # A source tarball whose members are named from ./, as tar names them when
  # it archives the directory it is run in.
  dottedSrc = ./fixtures/dotted-1.0.tar.gz;
  dotted = stdenv.mkDerivation {
    pname = "dotted";
    version = "1.0";
    src = dottedSrc;
    dontBuild = true;
    installPhase = "install -D LICENSE $out/share/dotted/LICENSE";
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # A source tarball whose license file is below its root, as acl keeps its
  # own in doc/.
  docLicensedSrc = ./fixtures/doc-licensed-1.0.tar.gz;
  docLicensed = stdenv.mkDerivation {
    pname = "doc-licensed";
    version = "1.0";
    src = docLicensedSrc;
    dontBuild = true;
    installPhase = "install -D data.txt $out/share/doc-licensed/data.txt";
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # Two packages built from directories of the same name in different store
  # paths, as many in nixpkgs are built from a directory of a repository,
  # each with a license file of its own.
  subpathPackageOf = name: fixture: pkgs.stdenvNoCC.mkDerivation {
    pname = name;
    version = "1.0";
    src = "${fixture}/sub";
    dontBuild = true;
    installPhase = "install -D data.txt $out/share/${name}/data.txt";
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };
  subpathA = subpathPackageOf "subpath-a" ./fixtures/subpath-a;
  subpathB = subpathPackageOf "subpath-b" ./fixtures/subpath-b;

  mkApp = { name ? "app", extraBuildInputs ? [ ], spliced ? tool, static ? libstatic, postFixup ? "" }: stdenv.mkDerivation {
    inherit name postFixup;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
    src = ./fixtures/app;
    buildInputs = [ static libdynamic ] ++ extraBuildInputs;
    buildPhase = ''
      $CC app.c -o app -DTOOL='"${spliced}/bin/tool"' \
        ${static}/lib/libstatic.a -L${libdynamic}/lib -ldynamic \
        -Wl,-rpath,${libdynamic}/lib
    '';
    installPhase = ''
      install -D app $out/bin/app
    '';
  };

  app = mkApp { };

  # Needs a library from the system it runs on, as one that draws with OpenGL
  # does.
  appWithSystemLibrary = mkApp {
    name = "app-with-system-library";
    postFixup = "patchelf --add-needed libGL.so.1 $out/bin/app";
  };

  # Depends on a boot library of GHC that no Haskell library it links
  # against does.
  haskellApp = pkgs.haskell.lib.justStaticExecutables (pkgs.haskellPackages.callPackage
    ({ mkDerivation, base, containers }: mkDerivation {
      pname = "haskell-app";
      version = "0";
      src = ./fixtures/haskell-app;
      isLibrary = false;
      isExecutable = true;
      executableHaskellDepends = [ base containers ];
      license = lib.licenses.mit;
    })
    { });

  # A Haskell program of ours, which owes what its own license asks.
  haskellObligations = pkgs.licensure.stages.obligations {
    acts.release = { gives = [ haskellApp ]; to = [ "users" ]; };
    inherit (import ../self-policy.nix) audiences;
    inherit nixpkgsRevision;
    isOurs = name: name == "haskell-app";
  };

  # The same, given by its bin output alone, as a NixOS system names a
  # program of a package with several outputs.
  haskellBinObligations = pkgs.licensure.stages.obligations {
    acts.release = { gives = [ (pkgs.haskell.lib.enableSeparateBinOutput haskellApp).bin ]; to = [ "users" ]; };
    inherit (import ../self-policy.nix) audiences;
    inherit nixpkgsRevision;
    isOurs = name: name == "haskell-app";
  };

  # Depends on aeson-pretty, which nixpkgs hands on with what its executable
  # depends on, cmdargs, and on vector, which nixpkgs hands on with what a
  # sub-library of its depends on, tasty, though neither library links those.
  haskellPrettyApp = pkgs.haskell.lib.justStaticExecutables (pkgs.haskellPackages.callPackage ./fixtures/haskell-pretty-app { });
  haskellLinkedObligations = pkgs.licensure.stages.obligations {
    acts.release = { gives = [ haskellPrettyApp ]; to = [ "users" ]; };
    inherit (import ../self-policy.nix) audiences;
    inherit nixpkgsRevision;
    isOurs = name: name == "haskell-pretty-app";
  };

  wrapperScript = pkgs.writeShellScriptBin "wrapper" "exec ${app}/bin/app";

  # Built with the library it links against as a tool as well.
  appAlsoBuiltWithLibrary = (mkApp { name = "app-also-built-with-library"; }).overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ libdynamic ];
  });

  # A build tool that puts code of its own into what it builds, as a parser
  # generator does, from a tarball, which is unpacked only where it is used,
  # and the app built with it.
  generatorSrc = ./fixtures/generator-1.0.tar.gz;
  generator = libstatic.overrideAttrs { pname = "generator"; src = generatorSrc; };
  appBuiltWithGenerator = app.overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ generator ];
  });

  # Those the fixtures are distributed to receive the programs, and not
  # their source.
  audiences.recipients = { advertising = false; userProduct = false; };

  # The fixtures are under no license, so the terms they are offered under are
  # stated here: they may be modified for one's own use, and reverse
  # engineered to debug that, as the LGPL of the libraries they load asks.
  policy.permitsModifyingOurs = true;

  ours = [ "app" "linker" "app-fetching" "app-splicing" "app-with-system-library" "app-also-built-with-library" "wrapper" "rg-wrapper" "plugin-app" ];
  isOurs = name: builtins.elem name ours;
  # Of the packages given, those that are ours are fixtures written for these
  # checks alone, so their whole copyright is held.
  copyrightHeldOf = packages: lib.genAttrs
    (builtins.filter (name: builtins.elem name ours) (map (pkg: (builtins.parseDrvName pkg.name).name) packages))
    (_: "It is a fixture of licensure's own checks.");

  # Each fixture is built here from files of its own, which hold no code of
  # any other project.
  fixturePart = {
    vendored = { code = [ ]; reason = "It is built from fixtures of its own."; };
  };
  fixtureParts = lib.genAttrs [ "libstatic" "libdynamic" "tool" ] (_: fixturePart);

  # The obligations of fixtures, with the fixture entries added to what a test
  # says.
  # Unless the test names its acts, there is one act that gives the packages
  # to the recipients, with the tool as its extra root unless the test names
  # others.
  # A test can drop the fixture entries that would be stale because it gives
  # no such fixture.
  # The tool is spliced into the app, which runs it, so no input leads to it.
  obligationsOf = obligationsWith pkgs.licensure.stages;
  obligationsWith = stages: args:
    let
      acts = args.acts or {
        release = {
          gives = args.packages;
          to = [ "recipients" ];
          extraRoots = args.extraRoots or [ tool ];
        };
      };
      given = lib.concatMap (act: act.gives or [ ]) (builtins.attrValues acts);
      copyrightHeld = copyrightHeldOf given // (args.copyrightHeld or { });
    in
    stages.obligations ({ inherit isOurs audiences policy nixpkgsRevision; } // removeAttrs args [ "packages" "extraRoots" "without" ] // {
      inherit acts copyrightHeld;
      parts = removeAttrs (fixtureParts // builtins.mapAttrs (_: _: fixturePart) copyrightHeld // (args.parts or { })) (args.without or [ ]);
    });

  pluginObligations = pkgs.licensure.stages.obligations {
    acts.release = { gives = [ pluginApp ]; to = [ "recipients" ]; extraRoots = [ libchained ]; };
    inherit isOurs;
    inherit nixpkgsRevision;
    # Its recipients receive its source too, as the GPL asks.
    audiences.recipients = { ourSource = true; advertising = false; userProduct = false; };
    copyrightHeld = copyrightHeldOf [ pluginApp ];
    parts = lib.genAttrs [ "plugin-app" "libchained" "libgpl" ] (_: fixturePart);
  };

  fulfilOf = fulfilWith pkgs.licensure.stages;
  fulfilWith = stages: args: stages.fulfil ({ inherit modificationDate nixpkgsRevision; } // args);

  # What fulfils the obligations given, with the license file of doc-licensed
  # below the root of its source.
  deeperNoticeOf = obligations: fulfilOf {
    inherit obligations;
    fulfilments.doc-licensed.licenseFiles = [ "doc/COPYING" ];
  };

  deeperNotice = deeperNoticeOf (obligationsOf {
    packages = [ app docLicensed ];
    parts.doc-licensed = fixturePart;
  });

  # What the C toolchain and its libc ship with every program, licensure
  # knows, so this says nothing about them.
  obligations = obligationsOf {
    packages = [ app ];
  };

  # The app with a program spliced in whose output refers to a file it is
  # built with, which no package outputs.
  sourceFileObligations = obligationsOf {
    packages = [ (mkApp { spliced = fileTool; }) ];
    extraRoots = [ fileTool ];
  };

  # Only a script that runs the app is distributed.
  wrapped = obligationsOf {
    packages = [ wrapperScript ];
    extraRoots = [ tool app pkgs.runtimeShellPackage ];
    copyrightHeld = copyrightHeldOf [ app ];
    parts.bash.vendored = { code = [ ]; reason = "Not looked through, for a test of wrappers alone."; };
  };

  licenses = fulfilOf {
    inherit obligations;
  };

  # Only a script that runs the given ripgrep, a Rust program of others, is
  # distributed, which ships that program with the crates compiled into it.
  rustWrappedOf = ripgrep: obligationsOf {
    packages = [ (pkgs.writeShellScriptBin "rg-wrapper" "exec ${ripgrep}/bin/rg \"$@\"") ];
    extraRoots = [ ripgrep pkgs.runtimeShellPackage ];
    without = [ "libstatic" "libdynamic" "tool" ];
    # What is ours is a script, which nothing is compiled into and which
    # loads nothing.
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    parts = {
      bash.vendored = { code = [ ]; reason = "Not looked through, for a test of wrappers alone."; };
      pcre2-sys = {
        cSources = { unused = [ "upstream/" ]; vendored = [ ]; };
        reason = "Its build script links the pcre2 that pkg-config finds, which nixpkgs provides, and compiles the PCRE2 it vendors only for a static build.";
      };
      ripgrep = {
        licenses = [ "Unlicense" ];
        reason = "It is under the Unlicense or MIT, at the recipient's choice, which nixpkgs lists as if both applied.";
        vendored = {
          code = [ ];
          reason = "Its workspace holds only crates of its own; those it depends on are crates of their own.";
        };
      };
    };
  };

  # A Rust package with the crates it vendors in a tarball, as nixpkgs'
  # fetchCargoTarball made them, which cargoSetupHook unpacks beside its
  # source, where its build can edit them.
  withCargoDepsTarball = pkg: pkg.overrideAttrs (old: {
    cargoDeps = pkgs.runCommand "${old.cargoDeps.name}.tar.gz" { } ''
      cp -rL ${old.cargoDeps} "$name"
      chmod -R u+w "$name"
      tar -czf $out "$name"
    '';
  });

  # The notice of a crate under MIT or Apache-2.0, used under MIT, whose
  # COPYING only says which licenses it is under.
  mitOverCopying = {
    licenseFiles = [ "LICENSE-MIT" ];
    excludedLicenseFiles = [ "COPYING" ];
    reason = "COPYING only says it is under MIT or Apache-2.0.";
  };

  # A program under the GPL shipped as a script, which is its own source.
  scriptTool = (pkgs.writeShellScriptBin "script-tool" "echo script-tool").overrideAttrs (old: {
    meta = (old.meta or { }) // { license = lib.licenses.gpl3Only; };
  });

  # The tool, edited after it is unpacked, without a patch.
  editedTool = tool.overrideAttrs { postPatch = "echo '/* edited */' >> tool.c"; };

  # The tool, edited after it is unpacked, under Apache 2.0.
  editedApacheTool = editedTool.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.asl20; }; });

  # These checks offer what they change of the tool under its license.
  editedObligations = obligationsOf {
    packages = [ (mkApp { spliced = editedTool; }) ];
    extraRoots = [ editedTool ];
    parts.tool = fixturePart // { offersChangesUnderPartLicenses = true; };
  };

  # The tool, with a file whose name is not ASCII added after it is unpacked,
  # where the build runs without a locale.
  nonAsciiTool = tool.overrideAttrs { postPatch = "echo '/* edited */' > naïve.c"; };
  # The tool, with an empty file created after it is unpacked, which diff
  # shows nothing of.
  emptyFileTool = tool.overrideAttrs { postPatch = "touch empty-file"; };
  # The tool, edited after it is unpacked into one of its outputs and its
  # source root renamed, as nixpkgs unpacks the Linux kernel.
  outputUnpackedTool = editedTool.overrideAttrs {
    outputs = [ "out" "dev" ];
    preUnpack = ''
      mkdir -p "$dev/src"
      cd "$dev/src"
    '';
    postUnpack = ''
      mv -Tn "$sourceRoot" source
      sourceRoot=source
    '';
  };
  # The tool, unpacked into the build directory itself rather than a
  # directory of its own, with a file created and one edited after that.
  flatTool = tool.overrideAttrs {
    src = ./fixtures/tool/tool.c;
    unpackPhase = "cp $src tool.c && chmod u+w tool.c";
    postPatch = "echo 'all: ; cc tool.c' > Makefile && echo '/* edited */' >> tool.c";
  };
  # The tool, in a directory below the root of its source, which its build
  # changes into after unpacking it, as cabal2nix's --subpath does.
  nestedTool = editedTool.overrideAttrs {
    src = ./fixtures/nested-tool;
    postUnpack = "sourceRoot+=/sub";
  };
  # The tool, in a directory below the root of its source that its sourceRoot
  # names, with a file of its source outside that directory edited after it
  # is unpacked.
  outsideEditedTool = tool.overrideAttrs {
    src = ./fixtures/outside-tool;
    sourceRoot = "outside-tool/sub";
    # stdenv makes only the source root writable.
    postPatch = "chmod u+w ../README && echo 'Edited.' >> ../README";
  };
  # The tool, edited by a patch phase of its own between the hooks of
  # stdenv's, where nothing tells whether a patch or a hook edited it.
  ownPatchPhaseTool = tool.overrideAttrs {
    patchPhase = ''
      runHook prePatch
      echo '/* edited */' >> tool.c
      runHook postPatch
    '';
  };
  # The tool, made executable after it is unpacked, and nothing else.
  executableTool = tool.overrideAttrs { postPatch = "chmod +x tool.c"; };
  # The tool, made executable and edited after it is unpacked.
  executableEditedTool = tool.overrideAttrs { postPatch = "chmod +x tool.c && echo '/* edited */' >> tool.c"; };
  # The tool, edited after it is unpacked by a setup hook of what builds it,
  # as nixpkgs' pyprojectVersionPatchHook edits what it builds, rather than by
  # anything its own derivation says.
  hookedTool = tool.overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [
      (pkgs.makeSetupHook { name = "edit-tool-hook"; meta.license = lib.licenses.mit; } (pkgs.writeText "edit-tool-hook.sh" ''
        editTool() {
          echo '/* edited */' >> tool.c
        }
        postPatchHooks+=(editTool)
      ''))
    ];
  });

  licensureRecords = pkgs.haskell.lib.justStaticExecutables pkgs.haskellPackages.licensure-records;
  changes = pkgs.callPackage ../changes.nix { licensure-records = licensureRecords; };
  cargoMetadataOf = import ../cargo-metadata.nix { inherit lib; licensure-records = licensureRecords; };

  # The tool, with a hook of its patch phase that changes no file.
  idleHookTool = tool.overrideAttrs { postPatch = "echo 'It changes nothing.'"; };

  # A program whose output refers to a file it is built with besides its src,
  # as nixpkgs' nix-info refers to the Nix expressions it runs.
  fileTool = tool.overrideAttrs {
    data = ./fixtures/tool-data.txt;
    postFixup = ''echo "$data" > $out/data-path'';
  };

  # A Rust program whose build turns on a feature, and with it an optional
  # dependency, in the flags it passes to cargo build alone.
  featured = pkgs.rustPlatform.buildRustPackage {
    pname = "featured";
    version = "0.1.0";
    src = ./fixtures/featured;
    cargoLock.lockFile = ./fixtures/featured/Cargo.lock;
    cargoBuildFlags = [ "--features=extra" ];
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # A Rust program that vendors one crate, with importCargoLock, which links
  # each crate it vendors by its name.
  vendoring = pkgs.rustPlatform.buildRustPackage {
    pname = "vendoring";
    version = "0.1.0";
    src = ./fixtures/vendoring;
    cargoLock.lockFile = ./fixtures/vendoring/Cargo.lock;
    meta.license = lib.licenses.mit;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # The program, with a build that compiles a copy of its vendored crates of
  # its own, other than the one cargoSetupHook makes, and edits it.
  movedVendoring = vendoring.overrideAttrs {
    postPatch = ''
      cp -r "$cargoDepsCopy" ../moved
      echo '// edited' >> ../moved/memchr-2.8.3/src/lib.rs
      substituteInPlace ../.cargo/config.toml --replace-fail '"cargo-vendor-dir"' '"moved"'
    '';
  };

  # The obligations of a Rust program of others given as it is.
  # Nothing of ours is given with it, so nothing is compiled or loaded into
  # what is ours, and what the libraries it loads ask of that needs nothing
  # stated.
  rustObligationsOf = program: obligationsOf {
    packages = [ program ];
    extraRoots = [ ];
    without = [ "libstatic" "libdynamic" "tool" ];
    parts.${program.pname} = fixturePart;
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
  };

  # A program under Perl's own terms, which nixpkgs lists as two licenses.
  perlTermsTool = tool.overrideAttrs (old: {
    meta = old.meta // { license = with lib.licenses; [ artistic1 gpl1Plus ]; };
  });

  # A program whose license nixpkgs gives as an SPDX expression in a string,
  # as cabal2nix does for a Haskell package under more than one license.
  spdxStringTool = tool.overrideAttrs (old: {
    meta = old.meta // { license = "MIT AND BSD-3-Clause"; };
  });

  # A script under the GPL that the fixup phase edits after it is built,
  # naming its interpreter by its path in the store, as nixpkgs does.
  greet = stdenv.mkDerivation {
    pname = "greet";
    version = "6.0";
    src = ./fixtures/script;
    dontBuild = true;
    buildInputs = [ pkgs.runtimeShellPackage ];
    installPhase = "install -D greet.sh $out/bin/greet";
    meta.license = lib.licenses.gpl3Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };
  greetApache = greet.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.asl20; }; });
  # The script under Apache 2.0, also installed into an output of its own,
  # which nothing given refers to, so it is not handed on.
  greetApacheTwoOutputs = greetApache.overrideAttrs {
    outputs = [ "out" "examples" ];
    installPhase = "install -D greet.sh $out/bin/greet; install -D greet.sh $examples/bin/greet-example";
  };
  # What a script under the GPL asks, that the changes made to it are offered
  # under its license, which licensure cannot tell of a fixture, is stated in
  # its entry.
  greetObligationsOf = script: claims: obligationsOf {
    packages = [ app script ];
    extraRoots = [ tool pkgs.runtimeShellPackage ];
    parts.greet = fixturePart // claims;
    parts.bash.vendored = { code = [ ]; reason = "Not looked through, for a test of edits after the build alone."; };
  };

  libapache = stdenv.mkDerivation {
    pname = "libapache";
    version = "7.0";
    src = ./fixtures/libapache;
    buildPhase = ''
      $CC -shared -fPIC apache.c -o libapache.so
    '';
    installPhase = ''
      install -D libapache.so $out/lib/libapache.so
    '';
    meta.license = lib.licenses.asl20;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # A program of others under GPL-2.0-only that loads a library under
  # Apache-2.0.
  # GPL 2 does not allow that combination, but the program's authors made it,
  # not whoever hands it on.
  # So a distributor owes only what the license of each copy asks.
  gpl2Tool = stdenv.mkDerivation {
    pname = "tool";
    version = "8.0";
    src = ./fixtures/gpl2tool;
    buildInputs = [ libapache ];
    buildPhase = ''
      $CC gpl2tool.c -o gpl2tool -L${libapache}/lib -lapache -Wl,-rpath,${libapache}/lib
    '';
    installPhase = ''
      install -D gpl2tool $out/bin/gpl2tool
    '';
    meta.license = lib.licenses.gpl2Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };
  toolObligationsOf = programOfOthers: obligationsOf {
    packages = [ (mkApp { spliced = programOfOthers; }) ];
    extraRoots = [ programOfOthers ];
    parts.libapache = fixturePart;
  };

  # A program of others that loads libgpl, which nothing of ours loads.
  gplTool = stdenv.mkDerivation {
    pname = "gpl-tool";
    version = "9.0";
    src = ./fixtures/gpltool;
    buildInputs = [ libgpl ];
    buildPhase = ''
      $CC gpltool.c -o gpl-tool -L${libgpl}/lib -lgpl -Wl,-rpath,${libgpl}/lib
    '';
    installPhase = ''
      install -D gpl-tool $out/bin/gpl-tool
    '';
    meta.license = lib.licenses.gpl3Only;
    meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
  };

  # A program of ours that calls a function of each library given, as a
  # program that uses readline calls it, under the given license, or under
  # none, so that only its copyright says what it is offered under.
  linkerOf = { name ? "linker", libraries, license ? null }: stdenv.mkDerivation {
    inherit name;
    dontUnpack = true;
    buildInputs = map (library: library.package) libraries;
    buildPhase = ''
      echo '${lib.concatMapStrings (library: "int ${library.function}(void); ") libraries}int main(void) { return ${lib.concatMapStringsSep " + " (library: "${library.function}()") libraries}; }' > main.c
      $CC main.c -o ${name} ${lib.concatMapStringsSep " " (library: library.link) libraries}
    '';
    installPhase = "install -D ${name} $out/bin/${name}";
    meta = { sourceProvenance = [ lib.sourceTypes.fromSource ]; } // lib.optionalAttrs (license != null) { inherit license; };
  };
  # A shared library of the fixtures, as linkerOf links it, by the name of its
  # file and the function it calls.
  sharedOf = package: library: function: {
    inherit package function;
    link = "-L${package}/lib -l${library} -Wl,-rpath,${package}/lib";
  };
  # libstatic, or a fixture built as it is, as linkerOf compiles it in.
  staticOf = package: {
    inherit package;
    function = "static_answer";
    link = "${package}/lib/libstatic.a";
  };
  # The given library under the given license, under a name of its own.
  relicensed = pname: license: package: package.overrideAttrs (old: { inherit pname; meta = old.meta // { inherit license; }; });
  # The obligations of a program of ours with contributions of others that we
  # hold no copyright of, so that its own license, and not only ours, binds
  # the whole.
  # It is given to recipients who receive its source, as its license asks, so
  # that only whether its license may be combined with those of its libraries
  # is left.
  contributedObligationsOf = { license, libraries }: obligationsOf {
    packages = [ (linkerOf { name = "contributed-linker"; inherit license; libraries = map (library: library.linked) libraries; }) ];
    extraRoots = [ ];
    without = lib.subtractLists (map (library: library.name) libraries) [ "libstatic" "libdynamic" "tool" ];
    isOurs = name: name == "contributed-linker";
    # What is ours is under licenses that permit modifying it.
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    audiences.recipients = { ourSource = true; advertising = false; userProduct = false; };
    parts = { contributed-linker = fixturePart; } // lib.genAttrs (map (library: library.name) libraries) (_: fixturePart);
  };
  libagpl = relicensed "libagpl" lib.licenses.agpl3Only libdynamic;
  # A program of ours that links a library under the AGPL, run as a service
  # for visitors, with what they receive.
  servedLinkerOf = { license ? null, visitors }: obligationsOf {
    acts.hosting = {
      runs.packages = [ (linkerOf { inherit license; libraries = [ (sharedOf libagpl "dynamic" "dynamic_answer") ]; }) ];
      to = [ "visitors" ];
    };
    audiences.visitors = visitors;
    copyrightHeld.linker = "It is a fixture of licensure's own checks.";
    without = [ "libstatic" "libdynamic" "tool" ];
    # Nothing that asks that we permit modifying what is ours is given.
    policy = removeAttrs policy [ "permitsModifyingOurs" ];
    parts.libagpl = fixturePart;
  };
  # A program of ours that links libgpl, as one that uses readline links it,
  # given to recipients as given.
  gplLinkerOf = { license ? null, recipients }: obligationsOf {
    packages = [ (linkerOf { inherit license; libraries = [ (sharedOf libgpl "gpl" "gpl_answer") ]; }) ];
    extraRoots = [ ];
    without = [ "libstatic" "libdynamic" "tool" ];
    audiences = { inherit recipients; };
    # What is ours is under no license, or under one that permits modifying
    # it.
    policy = if license == null then policy else removeAttrs policy [ "permitsModifyingOurs" ];
    parts.libgpl = fixturePart;
  };
  # A program of ours that links the given library, which is built as
  # libdynamic is, under a name of its own.
  dynamicLinkerOf = package: obligationsOf {
    packages = [ (linkerOf { libraries = [ (sharedOf package "dynamic" "dynamic_answer") ]; }) ];
    extraRoots = [ ];
    without = lib.remove package.pname [ "libstatic" "libdynamic" "tool" ];
    parts.${package.pname} = fixturePart;
  };
  # libapache, with a NOTICE file at the root of its source beside its
  # LICENSE, as Apache-2.0 asks that a NOTICE be passed on.
  libapacheNotice = libapache.overrideAttrs { pname = "libapache-notice"; src = ./fixtures/libapache-notice; };
  apacheNoticeObligations = obligationsOf {
    packages = [ (linkerOf { libraries = [ (sharedOf libapacheNotice "apache" "apache") ]; }) ];
    extraRoots = [ ];
    without = [ "libstatic" "libdynamic" "tool" ];
    parts.libapache-notice = fixturePart;
  };
  # libstatic under BSD-4-Clause, whose advertising clause binds only what is
  # advertised.
  bsd4App = mkApp { static = relicensed "libbsd4" lib.licenses.bsdOriginal libstatic; };
  # The app given to recipients whom we advertise it to.
  advertisedObligationsOf = stated: obligationsOf {
    packages = [ bsd4App ];
    audiences.recipients = { advertising = true; userProduct = false; };
    policy = policy // stated;
    without = [ "libstatic" ];
    parts.libbsd4 = fixturePart;
  };
  # The app, which ships the tool, under the GPL 3, given in a consumer
  # device.
  userProductObligationsOf = stated: obligationsOf {
    packages = [ app ];
    audiences.recipients = { advertising = false; userProduct = true; };
    policy = policy // stated;
  };
  # libdynamic, and libstatic under MPL-2.0, each with a patch of our own.
  patchedLibdynamic = libdynamic.overrideAttrs { patches = [ ./fixtures/libdynamic-ours.patch ]; };
  patchedMplLibstatic = (relicensed "libstatic" lib.licenses.mpl20 libstatic).overrideAttrs { patches = [ ./fixtures/libstatic-ours.patch ]; };
  # libstatic under MPL-2.0, compiled into the app, which is under no
  # license.
  mplApp = mkApp { static = relicensed "libstatic" lib.licenses.mpl20 libstatic; };

  # The app given alone, by an act that leaves the rest of its runtime
  # closure for its recipients to fetch from elsewhere, where it runs what it
  # splices in, and loads libdynamic, which is under the LGPL.
  fetchingObligationsOf = { spliced, parts ? { } }: obligationsOf {
    acts.release = {
      gives = [ (mkApp { name = "app-fetching"; inherit spliced; }) ];
      to = [ "recipients" ];
      extraRoots = [ spliced ];
      handsOn = "given";
    };
    without = [ "tool" ];
    inherit parts;
  };

  # The program of others that loads libgpl beside the app, which needs no
  # entry, as nothing of it is handed on.
  fetchingObligations = fetchingObligationsOf { spliced = gplTool; };

  # The app with a library under the LGPL compiled in, which only our source,
  # or what else relinking needs, lets those we give it to relink.
  lgplApp = mkApp {
    static = libstatic.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.lgpl21Only; }; });
  };

  # The app given to developers, who receive our source, and in another act
  # to customers, who do not, with the given facts stated besides.
  twoActsOf = stated: obligationsOf {
    acts = {
      source = { gives = [ lgplApp ]; to = [ "developers" ]; extraRoots = [ tool ]; };
      binaries = { gives = [ lgplApp ]; to = [ "customers" ]; extraRoots = [ tool ]; };
    };
    audiences = {
      developers = { ourSource = true; advertising = false; userProduct = false; };
      customers = { advertising = false; userProduct = false; };
    };
    policy = policy // stated;
  };

  # [check:ref ReadmeExample] The example of the README.
  readmeExample = readmeExampleWith { };
  # The README's example with more said to the builder.
  readmeExampleWith = more:
    let
      myapp = flakePkgs.stdenv.mkDerivation {
        name = "myapp";
        dontUnpack = true;
        buildPhase = "echo 'int main(void) { return 0; }' > main.c && $CC main.c -o myapp";
        installPhase = "install -D myapp $out/bin/myapp";
        meta.license = flakePkgs.lib.licenses.mit;
        meta.sourceProvenance = [ flakePkgs.lib.sourceTypes.fromSource ];
      };
    in
    flakePkgs.licensure.licenses ({
      audiences.customers = { advertising = false; userProduct = false; };
      acts.release = {
        gives = [ myapp ];
        to = [ "customers" ];
        handsOn = "given";
      };
      ours = {
        packages = [ "myapp" ];
        copyrightHeld.myapp = "No one else has contributed to it.";
      };
      parts.myapp.vendored = {
        code = [ ];
        reason = "Its source holds no code of other projects.";
      };
    } // more);

  # A web asset that holds no license file, with its notice made of the SPDX
  # text of the license given.
  spdxNoticeWidget = license: {
    version = "1.0";
    licenses = [ license ];
    use = "served";
    notice = {
      inherit license;
      copyright = "Copyright (c) 2025 Jane Doe";
    };
  };

  # The builder over two acts, one of which only builds the app with the
  # generator, as its own entry of the generator says, and the other of which
  # ships the generator, spliced into another app, giving its notice outright
  # in its own entry.
  # An entry in parts saying the generator is used by none would be false of
  # the act that ships it.
  actPartsLicenses =
    let
      shipping = mkApp { name = "app-splicing"; spliced = generator; };
    in
    pkgs.licensure.licenses {
      acts = {
        release = {
          gives = [ appBuiltWithGenerator ];
          to = [ "recipients" ];
          extraRoots = [ tool ];
          parts.generator.use = { is = "none"; reason = "It generates nothing into the app."; };
        };
        tools = {
          gives = [ shipping ];
          to = [ "recipients" ];
          extraRoots = [ generator ];
          parts.generator.notice.text = pkgs.writeText "generator-notice" "The notice of the generator, as the tools act gives it.\n";
        };
      };
      inherit audiences policy;
      ours = {
        packages = isOurs;
        copyrightHeld = copyrightHeldOf [ appBuiltWithGenerator shipping ];
      };
      parts = fixtureParts // lib.genAttrs [ "app" "app-splicing" "generator" ] (_: fixturePart);
      inherit modificationDate nixpkgsRevision;
    };

  # An act that runs a system serving a changed program under the AGPL, which
  # only the system's unit names, with the given programs beside the system.
  runsOf = programs: obligationsOf {
    acts.hosting = {
      runs = {
        nixos = [ (servingSystem (agplService true)) ];
        packages = programs;
      };
      to = [ "visitors" ];
    };
    audiences.visitors = { advertising = false; userProduct = false; };
    policy = {
      # Terms of licenses licensure does not know, among what the system runs.
      # They are taken to ask for at most their notice, which running the
      # system owes no one.
      licenseTerms = lib.genAttrs [ "CC-BY-SA-2.5" "BSD-ask-to-endorse" "free" ] (_: { asks = "notice"; reason = "This check runs it, which every license nixpkgs calls free permits, and gives it to no one."; });
    };
    # These checks offer what they change of the program they serve under its
    # license.
    parts = lib.genAttrs (map (program: program.pname) programs) (name: fixturePart // lib.optionalAttrs (name == "agpl-changed") { offersChangesUnderPartLicenses = true; }) // {
      # Its EUPL code is in a library of systemd that visitors never reach.
      util-linux-minimal.obligations = { networkSource = false; reason = "The system runs it, but visitors use only the served program over a network."; };
    };
    without = [ "libstatic" "libdynamic" "tool" ];
  };

  # The check that an act owes visitors nothing, of an act that runs the
  # given programs as a service, or gives them, with the given extra parts.
  owingNothingOf = { runs ? [ ], gives ? [ ], extraParts ? { } }: pkgs.licensure.checkOwesNothing {
    acts.hosting = (if gives == [ ] then { runs.packages = runs; } else { inherit gives; }) // { to = [ "visitors" ]; };
    audiences.visitors = { advertising = false; userProduct = false; commercial = false; };
    parts = lib.genAttrs (map (program: program.pname) (runs ++ gives)) (_: fixturePart);
    inherit extraParts nixpkgsRevision;
  };
  # A program of these checks under MIT, and one under a license no one read,
  # which permits nothing.
  mitTool = tool.overrideAttrs (old: { pname = "mit-tool"; meta = old.meta // { license = lib.licenses.mit; }; });
  unreadTool = tool.overrideAttrs (old: { pname = "unread-tool"; meta = old.meta // { license = "LicenseRef-Unread"; }; });
  # Changed programs under licenses whose conditions bind only what we give
  # or serve, which running them shares with no one.
  changedToolUnder = pname: license: tool.overrideAttrs (old: {
    inherit pname;
    postPatch = "echo '// Changed.' >> tool.c";
    meta = old.meta // { inherit license; };
  });
  ccByTool = changedToolUnder "cc-by-tool" lib.licenses.cc-by-40;
  rsaTool = changedToolUnder "rsa-tool" "RSA-MD";
  # A program under BSD-4.3TAHOE, which grants no modification, whose
  # acknowledgement binds only what we give or serve, too.
  tahoeTool = tool.overrideAttrs (old: { pname = "tahoe-tool"; meta = old.meta // { license = "BSD-4.3TAHOE"; }; });
  # A web asset that what runs serves to visitors' browsers, which owes them
  # its notice.
  servedAsset = {
    version = "1.0";
    licenses = [ "MIT" ];
    use = "served";
  };

  # What a stage logs and the code it exits with, as files of what it builds,
  # whether it fails or not.
  # A stage that passes where it must refuse then fails only the check of it,
  # rather than the build of every other check besides.
  outcomeOf = stage: stage.overrideAttrs (old: {
    name = "${old.name}-outcome";
    buildCommand = ''
      mkdir "$out"
      status=0
      out="$out/result" ${pkgs.runtimeShell} -e ${pkgs.writeText "stage.sh" old.buildCommand} > "$out/log" 2>&1 || status=$?
      echo "$status" > "$out/exit"
    '';
  });

  # Inputs licensure must refuse.
  # The outcome of each is kept, to assert that licensure refuses it and what
  # it says.
  failures = {
    # The app built with a tool beside the compiler stdenv offers, under a
    # license licensure does not know, which may have compiled it.
    unfree-build-tool = obligationsOf {
      packages = [
        (app.overrideAttrs (old: {
          nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [
            ((pkgs.writeShellScriptBin "fakecc" "exec gcc \"$@\"").overrideAttrs (o: { meta = (o.meta or { }) // { license = lib.licenses.free; }; }))
          ];
        }))
      ];
      parts.fakecc.use = { is = "none"; reason = "It only runs gcc, whose runtime licensure finds as that of gcc."; };
    };
    # A copy of a program of ours that loads the runtime of GCC, made by a
    # derivation without a C compiler, so that nothing says what compiled it.
    stdenv-nocc-binary = obligationsOf {
      packages = [
        (pkgs.stdenvNoCC.mkDerivation {
          name = "copied-app";
          dontUnpack = true;
          installPhase = "install -D ${app.overrideAttrs { NIX_LDFLAGS = "-lgcc_s"; }}/bin/app $out/bin/app";
          meta.license = lib.licenses.mit;
        })
      ];
      extraRoots = [ tool libdynamic stdenv.cc.cc ];
      without = [ "libstatic" ];
      isOurs = name: name == "copied-app";
      copyrightHeld.copied-app = "It is a fixture of licensure's own checks.";
      parts.copied-app = fixturePart;
      policy = removeAttrs policy [ "permitsModifyingOurs" ];
    };
    # The app as though the C compiler of its stdenv were under a license that
    # is not free, which nixpkgs would refuse to evaluate as it builds it, so
    # only what the walk reads of it is said so.
    unfree-stdenv-cc = obligationsOf {
      packages = [
        (app // {
          stdenv = stdenv // { cc = stdenv.cc // { cc = stdenv.cc.cc // { meta = stdenv.cc.cc.meta // { license = lib.licenses.unfree; }; }; }; };
        })
      ];
    };
    # GNU Hello as an overlay changes it in a hook of its build, which no
    # source it is built from shows.
    overlay-hook-edit = obligationsOf {
      packages = [ (pkgs.hello.overrideAttrs (o: { postPatch = (o.postPatch or "") + "echo '/* ours */' >> src/hello.c"; })) ];
      extraRoots = [ ];
      without = [ "libstatic" "libdynamic" "tool" ];
      policy = removeAttrs policy [ "permitsModifyingOurs" ];
    };
    # GNU Hello with a patch of our own fetched from our own host.
    own-fetched-patch = obligationsOf {
      packages = [ (pkgs.hello.overrideAttrs (o: { patches = (o.patches or [ ]) ++ [ (fetchedPatchOf "hello-ours.patch" ./fixtures/hello-ours.patch "sha256-DvGovjgqQhh+ecI627iskWVsbGvYe57LbE9LpdlzTxw=" { }) ]; })) ];
      extraRoots = [ ];
      without = [ "libstatic" "libdynamic" "tool" ];
      policy = removeAttrs policy [ "permitsModifyingOurs" ];
    };
    # The app, which loads a library under the LGPL, given by a distributor
    # that does not publish the scripts that build it, which the LGPL asks
    # for, and that its terms restrict further.
    facts-unmet = obligationsOf {
      packages = [ app ];
      policy = policy // { publishesBuildScripts = false; imposesFurtherRestrictions = true; };
    };
    # The app as though nixpkgs built it from a binary its vendor compiled,
    # whose compiler nothing says the licenses of, beside the runtime of GCC.
    prebuilt-compiler = obligationsOf {
      packages = [ (app.overrideAttrs (old: { meta = (old.meta or { }) // { sourceProvenance = [ lib.sourceTypes.binaryNativeCode ]; }; })) ];
    };
    # An act that must owe visitors nothing, but gives them a program, whose
    # licenses ask for their notices.
    owes-nothing-notice = owingNothingOf { gives = [ mitTool ]; };
    # One that runs a changed program under the AGPL, which owes visitors its
    # source.
    owes-nothing-network = owingNothingOf { runs = [ (agplService true) ]; };
    # One that runs a program under a license that permits nothing, and
    # serves a web asset under one.
    owes-nothing-forbidden = owingNothingOf {
      runs = [ unreadTool ];
      extraParts.unread-asset = servedAsset // { licenses = [ "LicenseRef-Unread" ]; };
    };
    # A notice of a license whose SPDX text has its copyright in an appendix.
    spdx-notice-refused = (readmeExampleWith { extraParts.widget = spdxNoticeWidget "Apache-2.0"; }).notices.widget;
    # A package of npm whose license file is not where its entry says.
    npm-license-missing = (pkgs.licensure.lib.npmPart {
      name = "instant.page";
      version = "5.2.0";
      hash = "sha256-dumA7OUWkZ3o5Q1rTsecQzk6Jw5QeiVIP68ghBnITHY=";
      licenses = [ "MIT" ];
      use = "served";
      licenseFile = "LICENCE";
    }).notice.text;
    # The program a system runs, which only its unit names, not listed in the
    # runs.packages of the act, though no package of nixpkgs is it.
    # It is built of a source of its own, so it is no part of NixOS.
    runs-unlisted = runsOf [ ];
    # A plugin whose library the dynamic loader cannot find.
    plugin-library-not-found = pluginObligations;
    # A library under the GPL compiled into what is ours, which is under no
    # license the GPL may be offered under.
    combined-under-gpl =
      obligationsOf {
        packages = [
          (mkApp {
            static = libstatic.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.gpl3Only; }; });
          })
        ];
      };
    # A library under the GPL that what is ours loads with dlopen, from a path
    # spliced into it, which its entry says, as the documentation of acts asks.
    dlopen-under-gpl =
      let
        libgpl = libdynamic.overrideAttrs (old: { pname = "libgpl"; meta = old.meta // { license = lib.licenses.gpl3Only; }; });
      in
      obligationsOf {
        packages = [ (mkApp { spliced = libgpl; }) ];
        extraRoots = [ libgpl ];
        without = [ "tool" ];
        parts.libgpl = fixturePart // { use = { is = "dynamic"; reason = "The app loads it with dlopen."; }; };
      };
    # The same, by an act that hands on only the app, whose recipients fetch
    # the library from elsewhere, which is still combined with what is ours.
    fetched-dlopen-under-gpl =
      let
        libgpl = libdynamic.overrideAttrs (old: { pname = "libgpl"; meta = old.meta // { license = lib.licenses.gpl3Only; }; });
      in
      fetchingObligationsOf {
        spliced = libgpl;
        parts.libgpl = fixturePart // { use = { is = "dynamic"; reason = "The app loads it with dlopen."; }; };
      };
    # A library under the LGPL compiled into what is ours, for recipients who
    # do not receive our source to relink it with.
    relinkable = obligationsOf { packages = [ lgplApp ]; };
    # The same, given in one act to those who receive our source, which needs
    # nothing more, and in another to those who do not.
    acts-relinkable = twoActsOf { };
    unknown-path =
      obligationsOf {
        packages = [ (mkApp { name = "app-splicing"; spliced = pkgs.hello; }) ];
        extraRoots = [ ];
        without = [ "tool" ];
      };
    stale-override =
      obligationsOf {
        packages = [ app ];
        parts.nothing-like-it.licenses = [ "MIT" ];
      };
    # A build has no locale, and a problem can name what is not ASCII.
    non-ascii-problem =
      obligationsOf {
        packages = [ app ];
        parts."naïve-part".licenses = [ "MIT" ];
      };
    stale-fulfilment =
      fulfilOf {
        inherit obligations;
        fulfilments.nothing-like-it.licenseFiles = [ "LICENSE" ];
      };
    # The tool owes its source, which is a tarball a derivation made, which
    # no one else has, so no licenses page can point at it.
    generated-source = fulfilOf { obligations = generatedObligations; };
    # The tool owes its source, which is what applyPatches made of what was
    # fetched, which no one else has, though applyPatches passes on where
    # that was fetched from.
    applied-patches-source = fulfilOf { obligations = appliedPatchesObligations; };
    # The tool owes its source, which a derivation checked out of only some
    # of a repository, as fetchgit's sparseCheckout does, so its hash is of
    # neither a revision of the repository nor a directory of one.
    sparse-checkout-source = fulfilOf {
      obligations = obligationsOf {
        packages = [
          (tool.overrideAttrs {
            pname = "sparse-checkout-tool";
            src = pkgs.runCommand "sparse-checkout"
              {
                outputHashMode = "recursive";
                outputHash = "sha256-6RqOp7aEWLctETqvtiFEkEZzo4oTjj9GMY8z4uduIh0=";
                url = "https://example.org/tree.git";
                rev = "v3.0";
                leaveDotGit = false;
                sparseCheckout = [ "sub" "doc" ];
              } "cp -r ${./fixtures/nested-tool/sub} $out";
          })
        ];
        extraRoots = [ ];
        without = [ "libstatic" "libdynamic" "tool" ];
        # Nothing given loads a library under the LGPL.
        policy = removeAttrs policy [ "permitsModifyingOurs" ];
        parts.sparse-checkout-tool = fixturePart;
      };
    };
    # The entry of the tool says where its source, and a source it does not
    # have, can be fetched from, which licensure knows of the first already.
    stale-origins =
      fulfilOf {
        inherit obligations;
        fulfilments.tool.sources = {
          origins = {
            tool.fetched.urls = [ "https://example.org/tool.tar.gz" ];
            nothing-like-it.git = { repository = "https://example.org/nothing.git"; revision = "v1"; };
          };
          reason = "Its source is fetched from these.";
        };
      };
    # The tool owes its source, which is what nixpkgs builds it from, so an
    # entry that only says why that is all of it can go.
    stale-sources =
      fulfilOf {
        inherit obligations;
        fulfilments.tool.sources.reason = "It is built from its fixture alone.";
      };
    missing-library =
      obligationsOf {
        packages = [ appWithSystemLibrary ];
      };
    stale-system-library =
      obligationsOf {
        packages = [ app ];
        systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";
      };
    undated-changes =
      fulfilOf {
        obligations = editedObligations;
        modificationDate = null;
      };
    stale-form =
      obligationsOf {
        packages = [ app ];
        parts.tool = fixturePart // { form = { is = "object"; reason = "It is a program."; }; };
      };
    stale-use =
      obligationsOf {
        packages = [ app ];
        parts.tool = fixturePart // { use = { is = "shipped"; reason = "It is shipped."; }; };
      };
    # A library the dynamic loader cannot find, and an override about
    # nothing, which the first stage reports at once.
    every-problem-at-once =
      obligationsOf {
        packages = [ appWithSystemLibrary ];
        parts.nothing-like-it.licenses = [ "MIT" ];
      };
    # An extra root that no store path in the runtime closure is an output
    # of, which changes nothing for the act.
    stale-extra-root =
      obligationsOf {
        packages = [ app ];
        extraRoots = [ tool libapache ];
      };
    # The edited tool, spliced into the app and among what builds it, so that
    # the walk finds it as a tool alone, though it is in the runtime closure,
    # where licensure cannot tell whether it was changed without walking it
    # as code.
    spliced-tool =
      obligationsOf {
        packages = [
          ((mkApp { spliced = editedTool; }).overrideAttrs (old: {
            nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ editedTool ];
          }))
        ];
        extraRoots = [ ];
      };
    # The own entry of an act of a part it does not hold, though another act
    # holds it.
    act-parts-stale =
      obligationsOf {
        acts = {
          release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; };
          library = { gives = [ libdynamic ]; to = [ "recipients" ]; parts.tool.use = { is = "none"; reason = "Only the app runs it."; }; };
        };
      };
    # The own entry of an act, written to the builder, that says nothing but
    # a version the part is not of, which changes nothing.
    act-parts-unsaying =
      (pkgs.licensure.licenses {
        acts.release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; parts.tool.versions = [ "0" ]; };
        inherit audiences policy modificationDate nixpkgsRevision;
        ours = {
          packages = isOurs;
          copyrightHeld = copyrightHeldOf [ app ];
        };
        parts = fixtureParts // { app = fixturePart; };
      }).obligations;
    # The tool is in the runtime closure, which an override says is not used,
    # though a copy of it is handed on all the same.
    use-none-in-closure =
      obligationsOf {
        packages = [ app ];
        parts.tool.use = { is = "none"; reason = "The app only names it in a message."; };
      };
    # ripgrep, with the crates it vendors in a tarball, and one of them edited
    # in its patch phase, which licensure cannot compare with its source.
    cargo-deps-tarball = rustWrappedOf (withCargoDepsTarball (pkgs.ripgrep.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + ''
        edited=$(find "$cargoDepsCopy" -path '*/memchr-*/src/lib.rs')
        test -n "$edited"
        for file in $edited; do
          echo '// edited' >> "$file"
        done
      '';
    })));
    # A Rust program whose build edits a copy of a crate it vendors that is
    # neither in the store nor in the copy that cargoSetupHook makes, though
    # cargoDeps holds a crate of its name.
    cargo-deps-moved = rustObligationsOf movedVendoring;
    # A library under the GPL that a program of ours links, which is offered
    # under no license, so that the GPL's whole cannot be offered under it.
    gpl-linked-proprietary = gplLinkerOf { recipients = { advertising = false; userProduct = false; }; };
    # The same, with the program under MIT, which the GPL's whole may be
    # offered under, but whose source its recipients do not receive.
    gpl-linked-unsourced = gplLinkerOf { license = lib.licenses.mit; recipients = { advertising = false; userProduct = false; }; };
    # A program of ours under GPL-2.0-only that links a library under
    # Apache-2.0, whose patent terms GPL-2.0 does not allow.
    gpl2-only-with-apache = contributedObligationsOf {
      license = lib.licenses.gpl2Only;
      libraries = [{ name = "libapache"; linked = sharedOf libapache "apache" "apache"; }];
    };
    # A program of ours under GPL-2.0-only that links a library under
    # GPL-3.0-only, neither of which allows the other's terms on the whole.
    gpl2-only-with-gpl3 = contributedObligationsOf {
      license = lib.licenses.gpl2Only;
      libraries = [{ name = "libgpl"; linked = sharedOf libgpl "gpl" "gpl_answer"; }];
    };
    # A program of ours, under no license, that links a library under the
    # AGPL, run as a service, which the AGPL asks the whole of be offered
    # under it to those who use it over a network.
    agpl-linked-service = servedLinkerOf { visitors = { advertising = false; userProduct = false; }; };
    # A library that states no license, linked into a program of ours.
    part-without-license = dynamicLinkerOf (libdynamic.overrideAttrs (old: { pname = "libnolicense"; meta = removeAttrs old.meta [ "license" ]; }));
    # A library under a license that is not free, linked into a program of
    # ours.
    # nixpkgs refuses to evaluate a derivation under such a license unless
    # its configuration allows that, so only the stdenv that builds the
    # library is of a nixpkgs that does.
    part-unfree = dynamicLinkerOf ((import pkgs.path { inherit (stdenv.hostPlatform) system; config.allowUnfree = true; }).stdenv.mkDerivation {
      pname = "libunfree";
      version = "2.0";
      src = ./fixtures/libdynamic;
      buildPhase = ''
        $CC -shared -fPIC dynamic.c -o libdynamic.so
      '';
      installPhase = ''
        install -D libdynamic.so $out/lib/libdynamic.so
      '';
      meta.license = lib.licenses.unfree;
      meta.sourceProvenance = [ lib.sourceTypes.fromSource ];
    });
    # A library under BSD-4-Clause compiled into the app, which we advertise,
    # without saying whether our advertising acknowledges it.
    advertising-clause = advertisedObligationsOf { };
    # A library under Apache-2.0 whose source holds both a LICENSE and a
    # NOTICE, without its entry saying which make its notice.
    apache-notice = fulfilOf { obligations = apacheNoticeObligations; };
    # A library under the LGPL with a patch of our own, without saying whether
    # we offer that change under its license.
    own-patch-lgpl = dynamicLinkerOf patchedLibdynamic;
    # The same, of a library under MPL-2.0 compiled in.
    own-patch-mpl = obligationsOf {
      packages = [ (linkerOf { libraries = [ (staticOf patchedMplLibstatic) ]; }) ];
      extraRoots = [ ];
      without = [ "libdynamic" "tool" ];
    };
    # A library under MPL-2.0 without its Exhibit A's allowance of secondary
    # licenses, compiled into a program of ours under the GPL, which may then
    # not be offered under the GPL as a whole.
    mpl-no-copyleft-exception = contributedObligationsOf {
      license = lib.licenses.gpl3Only;
      libraries = [{ name = "libstatic"; linked = staticOf (relicensed "libstatic" "MPL-2.0-no-copyleft-exception" libstatic); }];
    };
    # The app, which ships a program under GPL-3.0-only, given in a consumer
    # device, without saying whether we give what is needed to install a
    # modified version of it there.
    user-product = userProductObligationsOf { };
  };

  # The entry of a source in the sources a call reads.
  sourcesEntryOf = stage: src: "${stage.sources}/${(import ../derivations.nix).sourceEntryOf src}";
  # The store paths that the scans the first stage depends on cover, one per
  # line.
  scannedOf = stage: pkgs.writeText "scanned" (lib.concatMapStrings (path: "${path}\n") (builtins.attrNames stage.scans));
  # The system of runs/obligations.json.
  unrunSystem = servingSystem (agplService true);

  # What licensure makes of the fixtures, each at a path named for the
  # property asserted of it.
  results = pkgs.linkFarm "licensure-e2e-results" ({
    "sections/obligations.json" = obligations;
    "sections/licenses.json" = licenses;
    # A licenses page points at where the sources it names can be fetched,
    # so the runtime closure of the page holds none of them.
    "pointed-sources/obligations.json" = fetchedObligations;
    "pointed-sources/licenses.json" = fetchedLicenses;
    # What fetchpatch runs on a patch it reverses, which a licenses page
    # gives with where that patch can be fetched from.
    "pointed-sources/reverted-post-fetch" = pkgs.writeText "reverted-post-fetch" (pkgs.fetchpatch { url = "https://example.org/tool-reverted.patch"; hash = lib.fakeHash; revert = true; }).postFetch;
    "pointed-sources/closure" = "${pkgs.closureInfo { rootPaths = [ fetchedLicenses ]; }}/store-paths";
    # A source that is a directory of what was fetched can be fetched where
    # that was, from that directory.
    "pointed-sources/subpaths.json" = subpathOriginsLicenses;
    # A source no one else has can be fetched where its part's entry says.
    "pointed-sources/declared.json" = generatedLicenses;
    # What the program a wrapper script runs loads and compiles in is found as
    # though that program were distributed, because it is shipped, and is
    # ours.
    "wrapper/obligations.json" = wrapped;
    # The app given beside a program of others that loads a library under
    # the GPL, which recipients without our source may receive, because the
    # program's authors combined that library with it, not us.
    # The app given alone, beside a program of others under the GPL that
    # loads a library under the GPL, by an act whose recipients fetch both,
    # and what the app loads, from elsewhere.
    "fetched-elsewhere/obligations.json" = fetchingObligations;
    "fetched-elsewhere/licenses.json" = fulfilOf { obligations = fetchingObligations; };
    "given-program-of-others/obligations.json" = obligationsOf {
      packages = [ app gplTool ];
      parts = lib.genAttrs [ "gpl-tool" "libgpl" ] (_: fixturePart);
    };
    # How many records of changes there are of the app, a library compiled
    # into it and a tool that only builds it, which can be no part.
    "walk/records.json" = pkgs.writeText "records.json" (builtins.toJSON (builtins.listToAttrs (map
      (package: lib.nameValuePair package.name (builtins.length package.changes))
      (builtins.filter (package: builtins.elem package.name [ "app" "libstatic" "generator" ])
        (obligationsOf {
          packages = [ appBuiltWithGenerator ];
          parts.generator.use = { is = "none"; reason = "It generates nothing into the app."; };
        }).passthru.packages))));
    # The crates compiled into a Rust program of others that is shipped are
    # parts like any other library compiled into it.
    "rust-of-others/obligations.json" = rustWrappedOf pkgs.ripgrep;
    "rust-of-others/licenses.json" = fulfilOf {
      obligations = rustWrappedOf pkgs.ripgrep;
      fulfilments = {
        bstr = mitOverCopying;
        encoding_rs_io = mitOverCopying;
        encoding_rs.licenseFiles = [ "COPYRIGHT" "LICENSE-APACHE" "LICENSE-WHATWG" ];
      };
    };
    # ripgrep, with a crate it vendors edited in its patch phase, through the
    # copy of its vendored crates that nixpkgs' cargoSetupHook makes beside
    # its source, as nixpkgs edits the crates of some Rust programs.
    "cargo-deps-edited/obligations.json" = rustWrappedOf (pkgs.ripgrep.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + ''
        edited=$(find "$cargoDepsCopy" -path '*/memchr-*/src/lib.rs')
        test -n "$edited"
        for file in $edited; do
          echo '// edited' >> "$file"
        done
      '';
    }));
    # A Rust program that vendors its crates as a directory, which licensure
    # compares with the copy its build compiles.
    "cargo-deps-directory/obligations.json" = rustObligationsOf vendoring;
    # A Rust program with no vendored crates, whose cargoDeps, a tarball,
    # holds none for licensure to compare.
    "cargo-deps-none/obligations.json" = rustObligationsOf (withCargoDepsTarball featured);
    "perl-terms/obligations.json" = obligationsOf {
      packages = [ (mkApp { spliced = perlTermsTool; }) ];
      extraRoots = [ perlTermsTool ];
    };
    "spdx-string/obligations.json" = obligationsOf {
      packages = [ (mkApp { spliced = spdxStringTool; }) ];
      extraRoots = [ spdxStringTool ];
    };
    "linked-and-tool/licenses.json" = fulfilOf {
      obligations = obligationsOf { packages = [ appAlsoBuiltWithLibrary ]; };
    };
    "modified-by-hooks/edited.json" = editedObligations;
    "modified-by-hooks/non-ascii" = changes.changesOf nonAsciiTool;
    "modified-by-hooks/empty-file" = changes.changesOf emptyFileTool;
    "modified-by-hooks/output-unpacked" = changes.changesOf outputUnpackedTool;
    # The output the record's build unpacked the source into.
    "modified-by-hooks/output-unpacked-dev" = (changes.changesOf outputUnpackedTool).dev;
    "modified-by-hooks/flat" = changes.changesOf flatTool;
    "modified-by-hooks/nested" = changes.changesOf nestedTool;
    "modified-by-hooks/outside" = changes.changesOf outsideEditedTool;
    "modified-by-hooks/own-patch-phase" = changes.changesOf ownPatchPhaseTool;
    "modified-by-hooks/executable" = changes.changesOf executableTool;
    "modified-by-hooks/executable-edited" = changes.changesOf executableEditedTool;
    "modified-by-hooks/setup-hook.json" = obligationsOf {
      packages = [ (mkApp { spliced = hookedTool; }) ];
      extraRoots = [ hookedTool ];
      parts.tool = fixturePart // { offersChangesUnderPartLicenses = true; };
    };
    "cargo-features/build-flags" = cargoMetadataOf featured;
    "source-file/obligations.json" = sourceFileObligations;
    "modified-by-hooks/idle.json" = obligationsOf {
      packages = [ (mkApp { spliced = idleHookTool; }) ];
      extraRoots = [ idleHookTool ];
    };
    "changes-listed/gpl.json" = fulfilOf { obligations = editedObligations; };
    # Dated by a flake's lastModifiedDate, as nixpkgs' flake gives it.
    "changes-listed/flake-date.json" = fulfilOf {
      obligations = editedObligations;
      modificationDate = "20261208123456";
    };
    "changes-listed/apache.json" = fulfilOf {
      obligations = obligationsOf {
        packages = [ (mkApp { spliced = editedApacheTool; }) ];
        extraRoots = [ editedApacheTool ];
      };
      fulfilments.tool = { };
    };
    "edited-after-build/obligations.json" = greetObligationsOf greet { offersChangesUnderPartLicenses = true; };
    "edited-after-build/licenses.json" = fulfilOf {
      obligations = greetObligationsOf greetApache { };
      fulfilments.greet = { };
    };
    "edited-after-build/other-output.json" = fulfilOf {
      obligations = greetObligationsOf greetApacheTwoOutputs { };
      fulfilments.greet = { };
    };
    "haskell/obligations.json" = haskellObligations;
    "haskell-bin/obligations.json" = haskellBinObligations;
    "haskell-linked/obligations.json" = haskellLinkedObligations;
    "readme-example/licenses.json" = readmeExample;
    # What the README's example relies on the defaults of the policy for.
    "readme-example/obligations.json" = readmeExample.obligations;
    # A web asset whose notice is made of the SPDX text of its license.
    "spdx-notice/licenses.json" = readmeExampleWith { extraParts.widget = spdxNoticeWidget "MIT"; };
    # Web assets that are packages of npm, one of which owes its source.
    # Their tarballs are fetched from npm, as the helper is about where npm
    # serves them.
    "npm-parts/licenses.json" = readmeExampleWith {
      extraParts = {
        "instant.page" = pkgs.licensure.lib.npmPart {
          name = "instant.page";
          version = "5.2.0";
          hash = "sha256-dumA7OUWkZ3o5Q1rTsecQzk6Jw5QeiVIP68ghBnITHY=";
          licenses = [ "MIT" ];
          use = "served";
        };
        webextension-polyfill = pkgs.licensure.lib.npmPart {
          name = "webextension-polyfill";
          version = "0.12.0";
          hash = "sha256-+CLBYE9Yh1DPZjFumZK6RXHwTAGTFt3LxYAQtbLHjkY=";
          licenses = [ "MPL-2.0" ];
          use = "served";
          withSource = true;
        };
        # Its license asks for no notice.
        "htmx.org" = pkgs.licensure.lib.npmPart {
          name = "htmx.org";
          version = "2.0.8";
          hash = "sha256-UTUbKsSzvAZWkqTdE0moL5C/fFJhNJN8yyXTkyyM6VQ=";
          licenses = [ "0BSD" ];
          use = "served";
          licenseFile = null;
        };
      };
    };
    # A license file below the root of a source, which its entry names.
    "deeper-notice/licenses.json" = deeperNotice;
    "subpath-sources/licenses.json" = fulfilOf {
      obligations = obligationsOf {
        packages = [ subpathA subpathB ];
        extraRoots = [ ];
        without = [ "libstatic" "libdynamic" "tool" ];
        # Their license asks for nothing that a licenses page cannot show.
        policy = { };
        parts = lib.genAttrs [ "subpath-a" "subpath-b" ] (_: fixturePart);
      };
    };
    # Whether two calls over packages that share a source link, in each
    # stage, to the very same unpacking of it, rather than each holding a copy
    # of its own.
    # Each links to the entry of the source in the sources of a call.
    "shared-sources/first-stage/obligations" = sourcesEntryOf obligations tool.src;
    "shared-sources/first-stage/wrapped" = sourcesEntryOf wrapped tool.src;
    "shared-sources/second-stage/deeper-notice" = sourcesEntryOf deeperNotice docLicensedSrc;
    "shared-sources/second-stage/doc-licensed-alone" = sourcesEntryOf
      (deeperNoticeOf (obligationsOf {
        packages = [ docLicensed ];
        parts.doc-licensed = fixturePart;
      }))
      docLicensedSrc;
    # Whether two calls over packages that share an output depend on the very
    # same scan of that output, rather than each scanning it again.
    "shared-scans/shared.json" =
      let
        scanOf = stage: pkg: stage.scans.${builtins.unsafeDiscardStringContext pkg.outPath};
      in
      pkgs.writeText "shared.json" (builtins.toJSON {
        libdynamic = (scanOf obligations libdynamic).drvPath == (scanOf wrapped libdynamic).drvPath;
      });
    # The store paths of the runtime closure of each call, and those of them
    # that a scan made beforehand covers, by which the first stage scans the
    # rest itself.
    "shared-scans/unscanned/app/closure" = "${obligations.closure}/store-paths";
    "shared-scans/unscanned/app/scanned" = scannedOf obligations;
    "shared-scans/unscanned/source-file/closure" = "${sourceFileObligations.closure}/store-paths";
    "shared-scans/unscanned/source-file/scanned" = scannedOf sourceFileObligations;
    # Whether each of these evaluates, which none should: licensure reads no
    # key it does not know of an audience, an act or the policy, as a
    # misspelling makes, or a key it no longer reads,
    # and an audience must say whether it is advertised to and receives a
    # consumer product.
    "rejected/evaluated.json" = pkgs.writeText "evaluated.json" (builtins.toJSON (builtins.mapAttrs (_: drv: (builtins.tryEval drv.drvPath).success) {
      # Each of the others without what it gets wrong, which does evaluate.
      accepted = obligationsOf { acts.release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; }; };
      audience-key = obligationsOf { packages = [ app ]; audiences.recipients = { advertising = false; userProduct = false; binaries = true; }; };
      audience-unsaid = obligationsOf { packages = [ app ]; audiences.recipients.userProduct = false; };
      act-key = obligationsOf { acts.release = { gives = [ app ]; to = [ "recipients" ]; extraRoot = [ tool ]; }; };
      ours-name = obligationsOf { acts.release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; }; ourPackageNames = [ "no-such-package" ]; };
      policy-key = obligationsOf { acts.release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; }; policy.licenceTerms = { }; };
      policy-declared = obligationsOf { acts.release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; }; policy.declared.buildScripts = "We publish the flake."; };
      gives-and-runs = obligationsOf { acts.release = { gives = [ app ]; runs.packages = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; }; };
      hands-on-runs = obligationsOf { acts.release = { runs.packages = [ app ]; handsOn = "given"; to = [ "recipients" ]; extraRoots = [ tool ]; }; };
      hands-on-unknown = obligationsOf { acts.release = { gives = [ app ]; handsOn = "ours"; to = [ "recipients" ]; extraRoots = [ tool ]; }; };
    }));
    # Whether the derivations licensure makes of a package, which are named
    # after it, depend on the very dependencies its builder fetches under the
    # package's own name, so that none is fetched again.
    "renamed/fetched.json" = pkgs.writeText "fetched.json" (builtins.toJSON (builtins.mapAttrs (_: same: same.original.drvPath == same.renamed.drvPath) {
      changes-cargo-deps = { original = pkgs.ripgrep.cargoDeps; renamed = (changes.changesOf pkgs.ripgrep).cargoDeps; };
      cargo-metadata-cargo-deps = { original = pkgs.ripgrep.cargoDeps; renamed = (cargoMetadataOf pkgs.ripgrep).cargoDeps; };
      changes-go-modules = { original = pkgs.fzf.goModules; renamed = (changes.changesOf pkgs.fzf).goModules; };
    }));
    # The program the system runs, which only its unit names, and another
    # beside it.
    "runs/obligations.json" = runsOf [ (agplService true) (agplService false) ];
    # What only runs programs under MIT, the GPL, CC-BY 4.0, RSA-MD and
    # BSD-4.3TAHOE, and serves a web asset whose notice it owes, as the
    # program that serves it is to meet that, which owes visitors nothing.
    "owes-nothing/obligations.json" = owingNothingOf {
      runs = [ mitTool tool ccByTool rsaTool tahoeTool ];
      extraParts.asset = servedAsset;
    };
    # The runtime closure of the system of runs/obligations.json, and the
    # packages licensure knows a NixOS system can hold, each on a line of its
    # own as its name and the store paths of its outputs, by which the system
    # holds some of them and not others.
    "runs/unrun/closure" = "${pkgs.closureInfo { rootPaths = [ unrunSystem.config.system.build.toplevel ]; }}/store-paths";
    "runs/unrun/usable" =
      let
        inherit (import ../derivations.nix) nameOf;
        inherit (import ../nixos.nix { inherit lib; inherit (pkgs) runCommand licensure; } {
          system = unrunSystem;
          nixosUses = (import ../known.nix).nixos;
        }) usable;
      in
      # By their store paths alone, so that none of them is built.
      pkgs.writeText "usable" (lib.concatMapStrings (pkg: "${nameOf pkg} ${lib.concatMapStringsSep " " (output: builtins.unsafeDiscardStringContext pkg.${output}.outPath) (pkg.outputs or [ "out" ])}\n") usable);
    # The tool is spliced into the app, which the release act gives, and is
    # in no part of what the library act gives, though its entry says it is
    # compiled in.
    "acts-roots/obligations.json" = obligationsOf {
      acts = {
        release = { gives = [ app ]; to = [ "recipients" ]; extraRoots = [ tool ]; };
        library = { gives = [ libdynamic ]; to = [ "readers" ]; };
      };
      audiences = {
        recipients = { advertising = false; userProduct = false; };
        readers = { advertising = false; userProduct = false; };
      };
      parts.tool = fixturePart // {
        licenses = [ "MIT" ];
        reason = "Taken under MIT for this check alone.";
        use = { is = "static"; reason = "Taken to be compiled into the app for this check alone."; };
      };
    };
    # The generator is compiled in by licensure's entry for it alone, which a
    # user's entry for it that says other things leaves standing.
    "known-use/licenses.json" = fulfilOf {
      obligations = obligationsOf {
        packages = [ appBuiltWithGenerator ];
        knownParts = (import ../known.nix).parts // {
          generator.use = { is = "static"; reason = "The code it generates holds code of its own."; };
        };
        parts.generator = fixturePart;
      };
    };
    # A library under the GPL that a program of ours links, which is under a
    # license the GPL's whole may be offered under, for recipients who
    # receive its source.
    "gotchas/gpl-linked.json" = gplLinkerOf { license = lib.licenses.gpl3Plus; recipients = { ourSource = true; advertising = false; userProduct = false; }; };
    # A program of ours under GPL-2.0-or-later that links a library under
    # Apache-2.0, whose whole may be offered under GPL-3.0.
    "gotchas/gpl2-or-later-with-apache.json" = contributedObligationsOf {
      license = lib.licenses.gpl2Plus;
      libraries = [{ name = "libapache"; linked = sharedOf libapache "apache" "apache"; }];
    };
    # A program of ours under the AGPL that links a library under it, run as
    # a service for visitors who receive its source.
    "gotchas/agpl-linked-service.json" = servedLinkerOf { license = lib.licenses.agpl3Only; visitors = { ourSource = true; advertising = false; userProduct = false; }; };
    # A library under BSD-4-Clause compiled into the app, whose advertising
    # acknowledges it and endorses nothing with its authors' names.
    "gotchas/advertising-clause.json" = advertisedObligationsOf { acknowledgesInAdvertising = true; endorsesWithReservedNames = false; };
    # A library under Apache-2.0 whose LICENSE and NOTICE both make its
    # notice.
    "gotchas/apache-notice.json" = fulfilOf {
      obligations = apacheNoticeObligations;
      fulfilments.libapache-notice.licenseFiles = [ "LICENSE" "NOTICE" ];
    };
    # A library under MPL-2.0 compiled into the app, which is under no
    # license.
    "gotchas/mpl-file-level.json" = obligationsOf { packages = [ mplApp ]; };
    # A library under the LGPL with a patch of our own, which we offer under
    # its license.
    "gotchas/own-patch-lgpl.json" = obligationsOf {
      packages = [ (linkerOf { libraries = [ (sharedOf patchedLibdynamic "dynamic" "dynamic_answer") ]; }) ];
      extraRoots = [ ];
      without = [ "libstatic" "tool" ];
      parts.libdynamic = fixturePart // { offersChangesUnderPartLicenses = true; };
    };
    # The app, which ships a program under GPL-3.0-only, given in a consumer
    # device with what is needed to install a modified version of it there.
    "gotchas/user-product.json" = userProductObligationsOf { givesInstallationInformation = true; };
    # One part of two acts, which owes what each owes those it gives it to.
    "acts/obligations.json" = twoActsOf { givesObjectFiles = true; };
    "act-parts/obligations.json" = actPartsLicenses.obligations;
    "act-parts/licenses.json" = actPartsLicenses;
    "forms/obligations.json" = obligationsOf {
      packages = [ app scriptTool ];
      # Its shebang names bash, which no input leads to.
      extraRoots = [ tool pkgs.runtimeShellPackage ];
      parts.script-tool = fixturePart;
      parts.bash.vendored = { code = [ ]; reason = "Not looked through, for a test of forms alone."; };
    };
    # The license files at the root of a source are found whatever its
    # tarball names its members from, and nothing below them is unpacked.
    "dotted-source" = "${(pkgs.licensure.stages.obligations { acts.release = { gives = [ dotted ]; to = [ "recipients" ]; }; inherit audiences policy nixpkgsRevision; }).sources}/${(import ../derivations.nix).sourceEntryOf dottedSrc}/dotted-1.0";
  } // lib.mapAttrs' (name: drv: lib.nameValuePair "failures/${name}" (outcomeOf drv)) failures);

in
{
  # What the app owes and what its licenses page lists, to read.
  inherit obligations licenses;

  inherit results;

  checks = pkgs.runCommand "e2e-checks"
    {
      nativeBuildInputs = [ pkgs.haskellPackages.licensure-gen ];
      LICENSURE_E2E_RESULTS = results;
      LICENSURE_E2E_GOLDEN = ./golden;
      LICENSURE_E2E_MODIFICATION_DATE = modificationDate;
      LICENSURE_E2E_NIXPKGS_REVISION = nixpkgsRevision;
    } "licensure-e2e-check && touch $out";

  system-library = obligationsOf {
    packages = [ appWithSystemLibrary ];
    systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";
  };

  program-of-others = toolObligationsOf gpl2Tool;

  entries = import ./entries.nix { inherit pkgs; };

  helpers = import ./lib.nix { inherit pkgs; };

  # A change to licensure's checking changes none of the derivations that
  # unpack a source or scan an output, of which a large build has thousands,
  # so that none of them is built again.
  # It fails as it is evaluated, naming each derivation that the change would
  # build again.
  store-independent =
    let
      changed = pkgs.extend (_: prev: {
        haskellPackages = prev.haskellPackages.override (old: {
          overrides = lib.composeExtensions (old.overrides or (_: _: { })) (_: super: {
            licensure = super.licensure.overrideAttrs (_: { licensureChanged = true; });
          });
        });
      });
      derivationsOf = stages:
        let
          obligations = obligationsWith stages {
            packages = [ app docLicensed ];
            parts.doc-licensed = fixturePart;
          };
          licenses = fulfilWith stages {
            inherit obligations;
            fulfilments.doc-licensed.licenseFiles = [ "doc/COPYING" ];
          };
          drvPathOf = drv: builtins.unsafeDiscardStringContext drv.drvPath;
        in
        {
          stages = map drvPathOf [ obligations licenses ];
          ofStore = {
            unpacked = builtins.mapAttrs (_: drvPathOf) obligations.unpackedSources;
            scans = builtins.mapAttrs (_: drvPathOf) obligations.scans;
            extracted = builtins.mapAttrs (_: drvPathOf) licenses.extracted;
          };
        };
      before = derivationsOf pkgs.licensure.stages;
      after = derivationsOf changed.licensure.stages;
      rebuilt = lib.concatLists (lib.mapAttrsToList
        (kind: drvs: map (path: "${kind} ${path}") (builtins.attrNames (lib.filterAttrs (path: drv: after.ofStore.${kind}.${path} or null != drv) drvs)))
        before.ofStore);
    in
    if lib.any (drvs: drvs == { }) (builtins.attrValues before.ofStore)
    then throw "e2e: store-independent: there is no derivation of some kind, so this tells nothing of that kind"
    else if lib.any (stage: builtins.elem stage after.stages) before.stages
    then throw "e2e: store-independent: the change to licensure changes some stage not at all, so this tells nothing"
    else if rebuilt != [ ]
    then throw "e2e: store-independent: a change to licensure changes these derivations: ${lib.concatStringsSep ", " rebuilt}"
    else pkgs.writeText "store-independent.json" (builtins.toJSON (builtins.mapAttrs (_: builtins.attrNames) before.ofStore));

  splices = import ./splices.nix { inherit pkgs; };

  # What the first stage depends on and unpacks, checked as it evaluates,
  # without building anything.
  inputs =
    let
      # Links against zlib, whose headers are in a dev output that no runtime
      # closure holds.
      appWithZlib = mkApp { name = "app-with-zlib"; extraBuildInputs = [ pkgs.zlib ]; };
      zlibObligations = obligationsOf {
        packages = [ appWithZlib ];
        copyrightHeld = copyrightHeldOf [ appWithZlib ];
      };
      # The outputs the derivation depends on directly, by the .drv of each.
      dependedOn = drv: lib.mapAttrs (_: context: context.outputs or [ ]) (builtins.getContext (builtins.toJSON drv.drvAttrs));
      # Built with a Haskell program as a tool alone, as many are with
      # hspec-discover, which puts no code of its own into what it builds.
      haskellAppWithTool = pkgs.haskell.lib.addBuildTool haskellApp pkgs.haskellPackages.hspec-discover;
      haskellToolObligations = pkgs.licensure.stages.obligations {
        acts.release = { gives = [ haskellAppWithTool ]; to = [ "users" ]; };
        inherit (import ../self-policy.nix) audiences;
        inherit nixpkgsRevision;
        isOurs = name: name == "haskell-app";
      };
      cases = {
        "the first stage takes no list of the outputs of the parts" =
          !(zlibObligations.drvAttrs ? packageOutputs);
        "the first stage does not depend on the dev output of a library that is only linked against" =
          !(builtins.elem "dev" (dependedOn zlibObligations).${builtins.unsafeDiscardStringContext pkgs.zlib.drvPath} or [ ]);
        "the first stage unpacks nothing of a Haskell package that is only a tool" =
          !(haskellToolObligations.unpackedSources ? ${builtins.unsafeDiscardStringContext pkgs.haskellPackages.hspec-discover.src});
        # As licensure's own tests lay sources out.
        "the entry of each source is named as licensure looks it up" =
          map (import ../derivations.nix).sourceEntryOf [ "/nix/store/h-a/sub" "/nix/store/h-c/x%2Fy" "/elsewhere/h-d" ]
          == [ "h-a%2Fsub" "h-c%2Fx%252Fy" "%2Felsewhere%2Fh-d" ];
        "a NixOS system whose CA bundle is of the cacert licensure takes NixOS to build it of holds that cacert" =
          builtins.elem ownCacert.drvPath (map (drv: drv.drvPath) (caBundleUsable ownCacert));
        "a NixOS system whose CA bundle is of no cacert licensure takes NixOS to build it of fails" =
          !(builtins.tryEval (builtins.deepSeq (map (drv: drv.drvPath) (caBundleUsable pkgs.hello)) null)).success;
        "a NixOS system holds the package of nixpkgs a unit names by a store path, though its attribute is not the name it is built under" =
          builtins.elem pkgs.prometheus-node-exporter.drvPath (map (drv: drv.drvPath) (byStorePath { }).packages);
        "a NixOS system holds a Perl module a unit names by a store path, which nixpkgs builds under a name of its own" =
          builtins.elem pkgs.perlPackages.ListCompare.drvPath (map (drv: drv.drvPath) (byStorePath { }).packages);
        "a NixOS system holds what its activation script names by a store path" =
          builtins.elem pkgs.age.drvPath (map (drv: drv.drvPath) (byStorePath { }).packages);
        "a NixOS system can hold the emulator of a system it emulates, which only a wrapper NixOS makes names" =
          builtins.elem pkgs.qemu-user.drvPath (map (drv: drv.drvPath) (byStorePath { }).usable);
        "a NixOS system holds the package of nixpkgs a unit names by a store path, whose attribute is that name in camel case" =
          builtins.elem pkgs.sqitchPg.drvPath (map (drv: drv.drvPath) (byStorePath { }).packages);
        "libwww-perl holds the Perl modules its tests need, which its scripts load from" =
          builtins.elem pkgs.perlPackages.HTTPDaemon.drvPath (map (drv: drv.drvPath) (((import ../known.nix).splices [ pkgs ]).libwww-perl pkgs.perlPackages.LWP));
        "what is ours can be named, said by a predicate on names, or be a derivation of its name" =
          map ((import ../entries.nix) { ours.packages = [ "named" (name: name == "predicated") pkgs.hello ]; }).isOurs [ "named" "predicated" "hello" "other" ]
          == [ true true true false ];
        "a NixOS system holds a package that is not of nixpkgs, which a unit names by a store path, where it is given" =
          builtins.elem notOfNixpkgs.drvPath (map (drv: drv.drvPath) (byStorePath { namedPackages = [ notOfNixpkgs ]; }).packages);
        "a NixOS system holds no package that is not of nixpkgs, which a unit names by a store path, where it is not given" =
          !(builtins.elem notOfNixpkgs.drvPath (map (drv: drv.drvPath) (byStorePath { }).packages));
      };
      # A program built of a source of its own, which no attribute of nixpkgs
      # builds.
      notOfNixpkgs = agplService false;
      # What licensure takes a NixOS system to run of what its units name only
      # by store paths: a program whose attribute is not the name nixpkgs
      # builds it under, a Perl module and a program not of nixpkgs, and of
      # what its activation script names and what it emulates.
      byStorePath = args: import ../nixos.nix { inherit lib; inherit (pkgs) runCommand licensure; } ({
        system = import ../container-system.nix { inherit pkgs; } {
          documentation.enable = false;
          systemd.services.served = {
            wantedBy = [ "multi-user.target" ];
            script = ''
              ${pkgs.prometheus-node-exporter}/bin/node_exporter --version
              ${pkgs.perlPackages.ListCompare}/lib/perl5
              ${pkgs.sqitchPg}/bin/sqitch --version
              ${notOfNixpkgs}/bin/tool
            '';
          };
          system.activationScripts.decrypt.text = "${pkgs.age}/bin/age --version";
          boot.binfmt.emulatedSystems = [ "aarch64-linux" ];
        };
        nixosUses = (import ../known.nix).nixos;
      } // args);
      # What licensure takes a NixOS system to hold of those NixOS can, where
      # all the system says is that its CA bundle is of the package given.
      caBundleUsable = cacert:
        (import ../nixos.nix { inherit lib; inherit (pkgs) runCommand licensure; } {
          system = {
            inherit pkgs;
            config = {
              nix.enable = false;
              security.pki = {
                caBundle = "${cacert}/etc/ssl/certs/ca-bundle.crt";
                caCertificateBlacklist = [ ];
                certificateFiles = [ ];
                certificates = [ ];
              };
            };
          };
          nixosUses = builtins.filter builtins.isFunction (import ../known.nix).nixos;
        }).usable;
      ownCacert = pkgs.cacert.override { blacklist = [ ]; extraCertificateFiles = [ ]; extraCertificateStrings = [ ]; };
      failed = builtins.attrNames (lib.filterAttrs (_: passed: !passed) cases);
    in
    assert lib.assertMsg (failed == [ ]) "e2e: inputs: these cases failed: ${lib.concatStringsSep "; " failed}";
    pkgs.runCommand "e2e-inputs" { } "touch $out";
}
