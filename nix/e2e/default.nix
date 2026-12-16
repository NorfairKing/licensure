# licensure as a consuming flake calls it, over small C packages, so that
# these checks assume no language either: a library compiled in, a library
# loaded at run time, and a program shipped alongside, all used by one app.
{ pkgs, modificationDate }:
let
  inherit (pkgs) lib stdenv;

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
  };

  libdynamic = stdenv.mkDerivation {
    pname = "libdynamic";
    version = "2.0";
    src = ./fixtures/libdynamic;
    buildPhase = ''
      $CC -shared -fPIC dynamic.c -o libdynamic.so
    '';
    installPhase = ''
      install -D libdynamic.so $out/lib/libdynamic.so
    '';
    meta.license = lib.licenses.lgpl21Only;
  };

  tool = stdenv.mkDerivation {
    pname = "tool";
    version = "3.0";
    src = ./fixtures/tool;
    buildPhase = ''
      $CC tool.c -o tool
    '';
    installPhase = ''
      install -D tool $out/bin/tool
    '';
    meta.license = lib.licenses.gpl3Only;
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
  };

  # Another library of the same file name as libchained.
  libchainedOther = libchained.overrideAttrs { pname = "libchained-other"; };

  # Ships a plugin that needs libchained without any search path that finds
  # it, as one that whatever loads it is meant to find its libraries for.
  # It names the libraries it may be loaded beside only by their paths, so
  # that nothing it links against loads them.
  pluginApp = stdenv.mkDerivation {
    name = "plugin-app";
    # Under the GPL, as what loads a library under it must be.
    meta.license = lib.licenses.gpl3Only;
    src = ./fixtures/plugin;
    buildPhase = ''
      $CC -shared -fPIC plugin.c -o libplugin.so -L${libchained}/lib -lchained
    '';
    installPhase = ''
      install -D libplugin.so $out/lib/libplugin.so
      mkdir -p $out/share
      echo ${libchained}/lib ${libchainedOther}/lib > $out/share/plugin-search-path
    '';
    postFixup = "patchelf --remove-rpath $out/lib/libplugin.so";
  };

  # A source tarball whose members are named from ./, as tar names them when
  # it archives the directory it is run in.
  dottedSrc = pkgs.runCommand "dotted-1.0.tar.gz" { } ''
    mkdir -p dotted-1.0/sub
    cp ${./fixtures/libstatic/LICENSE} dotted-1.0/LICENSE
    echo deeper > dotted-1.0/sub/deeper
    tar -czf $out ./dotted-1.0
  '';
  dotted = stdenv.mkDerivation {
    pname = "dotted";
    version = "1.0";
    src = dottedSrc;
    dontBuild = true;
    installPhase = "install -D LICENSE $out/share/dotted/LICENSE";
    meta.license = lib.licenses.mit;
  };

  mkApp = { name ? "app", extraBuildInputs ? [ ], spliced ? tool, static ? libstatic, postFixup ? "" }: stdenv.mkDerivation {
    inherit name postFixup;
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
    packages = [ haskellApp ];
    inherit (import ../self-policy.nix) policy;
    isOurs = name: name == "haskell-app";
  };

  wrapperScript = pkgs.writeShellScriptBin "wrapper" "exec ${app}/bin/app";

  # Built with the library it links against as a tool as well.
  appAlsoBuiltWithLibrary = (mkApp { name = "app-also-built-with-library"; }).overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ libdynamic ];
  });

  # Those the fixtures are distributed to receive the programs, and not
  # their source.
  # The fixtures are under no license, so their terms are declared to permit
  # what the LGPL of the libraries they load asks.
  policy = {
    audiences.recipients.binaries = true;
    declared = {
      modificationPermitted = "The fixtures may be modified for one's own use, and reverse engineered to debug that.";
      inherit eligibleCompilation;
    } // fixtureDeclared;
  };

  # How what the licenses of what the fixtures are built with ask, which no
  # licenses page can show, would be met, for checks that distribute nothing.
  fixtureDeclared = {
    noFurtherRestrictions = "These checks distribute nothing, and their fixtures are offered under no terms.";
    noConflictingObligations = "These checks distribute nothing, and nothing binds them about what their fixtures are built with.";
    runtimeNotices = "The fixtures show no copyright notices as they run, and read no commands interactively.";
    changesLicensed = "Every change made to a part the fixtures are built with is nixpkgs' own, under its MIT license, or one these checks make to a fixture, which they offer under its license.";
    buildScripts = "These checks distribute nothing, and are built from licensure's flake, which pins the nixpkgs that builds every part.";
    replaceable = "The fixtures load their libraries from where the dynamic loader finds them, which LD_LIBRARY_PATH changes.";
  };

  # nixpkgs' GCC compiles every fixture, which GCC's runtime is compiled
  # into.
  eligibleCompilation = "nixpkgs' GCC compiles every fixture, without any plugin.";

  ours = [ "app" "app-splicing" "app-with-system-library" "app-also-built-with-library" "wrapper" "plugin-app" ];
  isOurs = name: builtins.elem name ours;
  # The fixtures of these checks are written for them alone, by no one else,
  # each of those distributed.
  copyrightHeldOf = packages: lib.genAttrs
    (builtins.filter (name: builtins.elem name ours) (map (pkg: (builtins.parseDrvName pkg.name).name) packages))
    (_: "It is a fixture of licensure's own checks.");

  # Each fixture is built here from files of its own, which hold no code of
  # any other project.
  fixturePart = {
    vendored = { code = [ ]; reason = "It is built from fixtures of its own."; };
  };
  fixtureParts = lib.genAttrs [ "libstatic" "libdynamic" "tool" ] (_: fixturePart);

  # Its fixture is all it is built from.
  fixtureFulfilments = lib.genAttrs [ "libdynamic" "tool" ] (_: {
    sources.reason = "It is built from its fixture alone.";
  });

  # The obligations of the e2e programs, with what is said about the fixtures
  # beside what a test says.
  # The tool is spliced into the app, which runs it, so no input leads to it.
  obligationsOf = args:
    let
      copyrightHeld = copyrightHeldOf args.packages // (args.copyrightHeld or { });
    in
    pkgs.licensure.stages.obligations ({ inherit isOurs policy; extraRoots = [ tool ]; } // args // {
      inherit copyrightHeld;
      parts = fixtureParts // builtins.mapAttrs (_: _: fixturePart) copyrightHeld // (args.parts or { });
    });

  pluginObligations = pkgs.licensure.stages.obligations {
    packages = [ pluginApp ];
    inherit isOurs;
    # Its recipients receive its source too, as the GPL asks.
    policy = {
      audiences.recipients = { binaries = true; ourSource = true; };
      declared = { inherit eligibleCompilation; } // removeAttrs fixtureDeclared [ "replaceable" ];
    };
    copyrightHeld = copyrightHeldOf [ pluginApp ];
    extraRoots = [ libchained libchainedOther ];
    parts = lib.genAttrs [ "plugin-app" "libchained" "libchained-other" "libgpl" ] (_: fixturePart);
  };

  fulfilOf = args: pkgs.licensure.stages.fulfil ({ inherit modificationDate; } // args // {
    fulfilments = fixtureFulfilments // (args.fulfilments or { });
  });

  # What the C toolchain and its libc ship with every program, licensure
  # knows, so this says nothing about them.
  obligations = obligationsOf {
    packages = [ app ];
  };

  # Only a script that runs the app is distributed.
  wrapped = obligationsOf {
    packages = [ wrapperScript ];
    extraRoots = [ tool app pkgs.runtimeShellPackage ];
    copyrightHeld = copyrightHeldOf [ app ];
    # Not looked through: this is only about what a wrapper runs.
    parts.bash.vendored = { code = [ ]; reason = "Not looked through, for a test of wrappers alone."; };
  };

  licenses = fulfilOf {
    inherit obligations;
  };

  # A program under the GPL shipped as a script, which is its own source.
  scriptTool = (pkgs.writeShellScriptBin "script-tool" "echo script-tool").overrideAttrs (old: {
    meta = (old.meta or { }) // { license = lib.licenses.gpl3Only; };
  });

  # The tool, edited after it is unpacked, without a patch.
  editedTool = tool.overrideAttrs { postPatch = "echo '/* edited */' >> tool.c"; };

  # The tool, edited after it is unpacked, under Apache 2.0.
  editedApacheTool = editedTool.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.asl20; }; });

  editedObligations = obligationsOf {
    packages = [ (mkApp { spliced = editedTool; }) ];
    extraRoots = [ editedTool ];
  };

  # The tool, with a hook of its patch phase that changes no file.
  idleHookTool = tool.overrideAttrs { postPatch = "echo 'It changes nothing.'"; };

  # A program under Perl's own terms, which nixpkgs lists as two licenses.
  perlTermsTool = tool.overrideAttrs (old: {
    meta = old.meta // { license = with lib.licenses; [ artistic1 gpl1Plus ]; };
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
  };
  greetApache = greet.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.asl20; }; });
  greetObligationsOf = script: obligationsOf {
    packages = [ app script ];
    extraRoots = [ tool pkgs.runtimeShellPackage ];
    parts.greet = fixturePart;
    # Not looked through: this is only about what the fixup phase edits.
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
  };

  # A program of others under version 2 of the GPL alone, which loads a
  # library under Apache 2.0, which that version does not let be part of a
  # whole under it.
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
  };
  # The same program, under version 3 of the GPL, which does.
  gpl3Tool = gpl2Tool.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.gpl3Only; }; });
  toolObligationsOf = programOfOthers: obligationsOf {
    packages = [ (mkApp { spliced = programOfOthers; }) ];
    extraRoots = [ programOfOthers ];
    parts.libapache = fixturePart;
  };

  # Fails to build, and says why.
  failsWith = name: message: drv:
    pkgs.runCommand "e2e-${name}" { failed = pkgs.testers.testBuildFailure drv; } ''
      grep --fixed-strings ${lib.escapeShellArg message} $failed/testBuildFailure.log
      touch $out
    '';

  # What licensure makes of the fixtures, each in a file named for what
  # licensure-e2e-check asserts of it.
  results = pkgs.linkFarm "licensure-e2e-results" {
    "sections/obligations.json" = obligations;
    "sections/licenses.json" = licenses;
    # What the program a wrapper script runs loads and compiles in is found as
    # though that program were distributed, because it is shipped, and is
    # ours.
    "wrapper/obligations.json" = wrapped;
    "perl-terms/obligations.json" = obligationsOf {
      packages = [ (mkApp { spliced = perlTermsTool; }) ];
      extraRoots = [ perlTermsTool ];
    };
    "linked-and-tool/licenses.json" = fulfilOf {
      obligations = obligationsOf { packages = [ appAlsoBuiltWithLibrary ]; };
    };
    "modified-by-hooks/edited.json" = editedObligations;
    "modified-by-hooks/idle.json" = obligationsOf {
      packages = [ (mkApp { spliced = idleHookTool; }) ];
      extraRoots = [ idleHookTool ];
    };
    "changes-listed/gpl.json" = fulfilOf { obligations = editedObligations; };
    "changes-listed/apache.json" = fulfilOf {
      obligations = obligationsOf {
        packages = [ (mkApp { spliced = editedApacheTool; }) ];
        extraRoots = [ editedApacheTool ];
      };
      fulfilments.tool = { };
    };
    "edited-after-build/obligations.json" = greetObligationsOf greet;
    "edited-after-build/licenses.json" = fulfilOf {
      obligations = greetObligationsOf greetApache;
      fulfilments.greet = { };
    };
    # The tool is in the runtime closure, but say the app never runs it.
    "use/obligations.json" = obligationsOf {
      packages = [ app ];
      parts.tool.use = { is = "none"; reason = "The app only names it in a message."; };
    };
    "haskell/obligations.json" = haskellObligations;
    "forms/obligations.json" = obligationsOf {
      packages = [ app scriptTool ];
      # Its shebang names bash, which no input leads to.
      extraRoots = [ tool pkgs.runtimeShellPackage ];
      parts.script-tool = fixturePart;
      # Not looked through: this is only about the form of a script.
      parts.bash.vendored = { code = [ ]; reason = "Not looked through, for a test of forms alone."; };
    };
    "closure-fallback-loads/obligations.json" = pluginObligations;
  };

in
{
  # What the app owes and what its licenses page lists, to read.
  inherit obligations licenses;

  inherit results;

  checks = pkgs.runCommand "e2e-checks"
    {
      nativeBuildInputs = [ pkgs.haskellPackages.licensure-gen ];
      LICENSURE_E2E_RESULTS = results;
      LICENSURE_E2E_MODIFICATION_DATE = modificationDate;
    } "licensure-e2e-check && touch $out";

  # A library under the GPL compiled into what is ours, which is under no
  # license the GPL may be offered under.
  combined-under-gpl = failsWith "combined-under-gpl" "libstatic: it owes recipients that the whole of what it is compiled or loaded into is offered under GPL-3.0-only (GPL-3.0-only, §5(c)), which cannot be met"
    (obligationsOf {
      packages = [
        (mkApp {
          static = libstatic.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.gpl3Only; }; });
        })
      ];
    });

  # A library under the LGPL compiled into what is ours, for recipients who
  # do not receive our source to relink it with.
  relinkable = failsWith "relinkable" "libstatic: it owes recipients that what it is compiled into can be relinked with a modified version of it (LGPL-2.1-only, §6(a)), which cannot be met"
    (obligationsOf {
      packages = [
        (mkApp {
          static = libstatic.overrideAttrs (old: { meta = old.meta // { license = lib.licenses.lgpl21Only; }; });
        })
      ];
    });

  unknown-path = failsWith "unknown-path" "is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots, or, if it is a file of our own, to ours.paths."
    (obligationsOf {
      packages = [ (mkApp { name = "app-splicing"; spliced = pkgs.hello; }) ];
    });

  stale-override = failsWith "stale-override" "nothing-like-it: it is overridden, but is not part of what is distributed any more, or not of the versions and outputs the override is about, so the override can go."
    (obligationsOf {
      packages = [ app ];
      parts.nothing-like-it.licenses = [ "MIT" ];
    });

  # A build has no locale, and a problem can name what is not ASCII.
  non-ascii-problem = failsWith "non-ascii-problem" "naïve-part: it is overridden, but is not part of what is distributed any more"
    (obligationsOf {
      packages = [ app ];
      parts."naïve-part".licenses = [ "MIT" ];
    });

  stale-fulfilment = failsWith "stale-fulfilment" "nothing-like-it: its entry says how what it owes is met, but it owes nothing any more, so that can go."
    (fulfilOf {
      inherit obligations;
      fulfilments.nothing-like-it.licenseFiles = [ "LICENSE" ];
    });

  missing-library = failsWith "missing-library" "needs libGL.so.1, which is in none of:"
    (obligationsOf {
      packages = [ appWithSystemLibrary ];
    });

  system-library = obligationsOf {
    packages = [ appWithSystemLibrary ];
    systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";
  };

  stale-system-library = failsWith "stale-system-library" "systemLibraries.\"libGL.so.1\": nothing needs it from outside the search path of the dynamic loader any more, so it can go."
    (obligationsOf {
      packages = [ app ];
      systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";
    });

  undated-changes = failsWith "undated-changes" "tool: its licenses ask for the date of the changes made to it, so give the date by which they were made"
    (fulfilOf {
      obligations = editedObligations;
      modificationDate = null;
    });

  stale-form = failsWith "stale-form" "tool: its form is overridden as object, which is the form licensure finds it in, so the override can go."
    (obligationsOf {
      packages = [ app ];
      parts.tool.form = { is = "object"; reason = "It is a program."; };
    });

  stale-use = failsWith "stale-use" "tool: its use is overridden as shipped, which is how licensure finds it used, so the override can go."
    (obligationsOf {
      packages = [ app ];
      parts.tool.use = { is = "shipped"; reason = "It is shipped."; };
    });

  # A program of others shipped beside what is ours is a whole of its own
  # with what it loads, which we hand on, and which its license binds.
  program-of-others-combined = failsWith "program-of-others-combined" "tool: it asks that the whole of what it is compiled or loaded into is offered under GPL-2.0-only, but in tool as nixpkgs builds it, libapache is loaded into that too, under Apache-2.0, which may not be:"
    (toolObligationsOf gpl2Tool);

  program-of-others-permitted = toolObligationsOf gpl3Tool;

  # The license files at the root of a source are found whatever its tarball
  # names its members from, and nothing below them is unpacked.
  entries = import ./entries.nix { inherit pkgs; };

  dotted-source = pkgs.runCommand "e2e-dotted-source" { } ''
    root=${(pkgs.licensure.stages.obligations { packages = [ dotted ]; inherit policy; }).sources}/${baseNameOf "${dottedSrc}"}/dotted-1.0
    test -f $root/LICENSE
    test ! -e $root/sub/deeper
    touch $out
  '';
}
