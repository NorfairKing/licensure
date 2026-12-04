# licensure as a consuming flake calls it, over small C packages, so that
# these checks assume no language either: a library compiled in, a library
# loaded at run time, and a program shipped alongside, all used by one app.
{ pkgs }:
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

  mkApp = { name ? "app", extraBuildInputs ? [ ], spliced ? tool, postFixup ? "" }: stdenv.mkDerivation {
    inherit name postFixup;
    src = ./fixtures/app;
    buildInputs = [ libstatic libdynamic tool ] ++ extraBuildInputs;
    buildPhase = ''
      $CC app.c -o app -DTOOL='"${spliced}/bin/tool"' \
        ${libstatic}/lib/libstatic.a -L${libdynamic}/lib -ldynamic \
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

  wrapper = pkgs.writeShellScriptBin "wrapper" "exec ${app}/bin/app";

  policy = {
    allowedStaticLicenses = [ "MIT" ];
    allowedDynamicLicenses = [ "LGPL-2.0-or-later" "LGPL-2.1-only" ];
  };

  # What the C toolchain and its libc ship with every program, licensure
  # knows, so this says nothing about them.
  obligations = pkgs.licensure.obligations {
    packages = [ app ];
    inherit policy;
  };

  licenses = pkgs.licensure.fulfil {
    inherit obligations;
  };

  # Fails to build, and says why.
  failsWith = name: message: drv:
    pkgs.runCommand "e2e-${name}" { failed = pkgs.testers.testBuildFailure drv; } ''
      grep --fixed-strings ${lib.escapeShellArg message} $failed/testBuildFailure.log
      touch $out
    '';
in
{
  # What the app owes and what its licenses page lists, to read.
  inherit obligations licenses;

  # Each part lands in the section of how it is used.
  sections = pkgs.runCommand "e2e-sections" { nativeBuildInputs = [ pkgs.jq ]; } ''
    jq --exit-status 'any(.static[]; .name == "libstatic")' ${licenses}
    jq --exit-status 'any(.dynamic[]; .name == "libdynamic")' ${licenses}
    jq --exit-status 'any(.shipped[]; .name == "tool")' ${licenses}
    jq --exit-status '.shipped[] | select(.name == "tool") | .sources | length > 0' ${licenses}
    jq --exit-status '.static[] | select(.name == "libstatic") | .text | startswith("Copyright (c) 2026 Static Author")' ${licenses}
    jq --exit-status '[.. | objects | select(has("name")) | .name] | index("app") == null' ${obligations}
    jq --exit-status 'any(.parts[]; .name == "xgcc" and .overridden[0].what == "licenses")' ${obligations}
    touch $out
  '';

  not-allowed-static = failsWith "not-allowed-static" "libstatic: it is compiled into what is distributed, under licenses not in allowedStaticLicenses: MIT"
    (pkgs.licensure.obligations {
      packages = [ app ];
      policy = policy // { allowedStaticLicenses = [ "BSD-3-Clause" ]; };
    });

  unknown-path = failsWith "unknown-path" "is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots."
    (pkgs.licensure.obligations {
      packages = [ (mkApp { name = "app-splicing"; spliced = pkgs.hello; }) ];
      inherit policy;
    });

  stale-override = failsWith "stale-override" "nothing-like-it: it is overridden, but is not part of what is distributed any more, so the override can go."
    (pkgs.licensure.obligations {
      packages = [ app ];
      inherit policy;
      parts.nothing-like-it.licenses = [ "MIT" ];
    });

  stale-fulfilment = failsWith "stale-fulfilment" "nothing-like-it: it has a fulfilment, but owes nothing any more, so the fulfilment can go."
    (pkgs.licensure.fulfil {
      inherit obligations;
      fulfilments.nothing-like-it.licenseFiles = [ "LICENSE" ];
    });

  # A wrapper script would hide what the program it runs links.
  not-elf = failsWith "not-elf" "is not an ELF executable, so what it links cannot be found."
    (pkgs.licensure.obligations {
      packages = [ wrapper ];
      inherit policy;
    });

  # Unless what it runs is distributed too.
  script = pkgs.licensure.obligations {
    packages = [ app wrapper ];
    extraRoots = [ pkgs.runtimeShellPackage ];
    inherit policy;
    scripts.wrapper = "It runs app, which is distributed too.";
  };

  stale-script = failsWith "stale-script" "scripts.nothing-like-it: no distributed package has a bin/nothing-like-it that is not an ELF executable any more, so it can go."
    (pkgs.licensure.obligations {
      packages = [ app ];
      inherit policy;
      scripts.nothing-like-it = "It used to be a wrapper.";
    });

  missing-library = failsWith "missing-library" "needs libGL.so.1, which is in none of:"
    (pkgs.licensure.obligations {
      packages = [ appWithSystemLibrary ];
      inherit policy;
    });

  system-library = pkgs.licensure.obligations {
    packages = [ appWithSystemLibrary ];
    inherit policy;
    systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";
  };

  stale-system-library = failsWith "stale-system-library" "systemLibraries.\"libGL.so.1\": no executable needs it from outside its RUNPATH any more, so it can go."
    (pkgs.licensure.obligations {
      packages = [ app ];
      inherit policy;
      systemLibraries."libGL.so.1" = "The graphics driver of the system it runs on provides it.";
    });

  # The tool is in the runtime closure, but say the app never runs it.
  use = pkgs.runCommand "e2e-use" { nativeBuildInputs = [ pkgs.jq ]; } ''
    jq --exit-status '[.parts[] | select(.name == "tool")] == []' ${pkgs.licensure.obligations {
      packages = [ app ];
      inherit policy;
      parts.tool.use = { is = "none"; reason = "The app only names it in a message."; };
    }}
    touch $out
  '';

  stale-use = failsWith "stale-use" "tool: its use is overridden as shipped, which is how licensure finds it used, so the override can go."
    (pkgs.licensure.obligations {
      packages = [ app ];
      inherit policy;
      parts.tool.use = { is = "shipped"; reason = "It is shipped."; };
    });
}
