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

  mkApp = { name ? "app", extraBuildInputs ? [ ], spliced ? tool }: stdenv.mkDerivation {
    inherit name;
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

  policy = {
    allowedStaticLicenses = [ "MIT" ];
    allowedDynamicLicenses = [ "LGPL-2.0-or-later" "LGPL-2.1-only" ];
  };

  # What the C toolchain and its libc ship with every program, which every
  # consumer that builds C needs to say.
  toolchainParts = { };
  toolchainFulfilments = {
    # With the notices of the parts of it under other licences.
    glibc.licenseFiles = [ "COPYING.LIB" "LICENSES" ];
    # The library is under the LGPL-3 or the GPL-2, its programs are under
    # the GPL-3, and it holds tables of Unicode data.
    libidn2.licenseFiles = [ "COPYING.LESSERv3" "COPYINGv2" "COPYING" "COPYING.unicode" ];
    libunistring.licenseFiles = [ "COPYING.LIB" "COPYING" ];
    # With the GCC Runtime Library Exception.
    xgcc.licenseFiles = [ "COPYING3" "COPYING.RUNTIME" ];
  };

  obligations = pkgs.licensure.obligations {
    packages = [ app ];
    inherit policy;
    parts = toolchainParts;
  };

  licenses = pkgs.licensure.fulfil {
    inherit obligations;
    fulfilments = toolchainFulfilments;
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
    jq --exit-status '.static | has("libstatic")' ${licenses}
    jq --exit-status '.dynamic | has("libdynamic")' ${licenses}
    jq --exit-status '.shipped | has("tool")' ${licenses}
    jq --exit-status '.shipped.tool.sources | length > 0' ${licenses}
    jq --exit-status '.static.libstatic.text | startswith("Copyright (c) 2026 Static Author")' ${licenses}
    jq --exit-status '[.. | objects | select(has("name")) | .name] | index("app") == null' ${obligations}
    touch $out
  '';

  not-allowed-static = failsWith "not-allowed-static" "libstatic: it is compiled into what is distributed, under licenses not in allowedStaticLicenses: MIT"
    (pkgs.licensure.obligations {
      packages = [ app ];
      policy = policy // { allowedStaticLicenses = [ "BSD-3-Clause" ]; };
      parts = toolchainParts;
    });

  unknown-path = failsWith "unknown-path" "is in the runtime closure of what is distributed, but is no output of any package found, so add its package to extraRoots."
    (pkgs.licensure.obligations {
      packages = [ (mkApp { name = "app-splicing"; spliced = pkgs.hello; }) ];
      inherit policy;
      parts = toolchainParts;
    });

  stale-override = failsWith "stale-override" "nothing-like-it: it is overridden, but is not part of what is distributed any more, so the override can go."
    (pkgs.licensure.obligations {
      packages = [ app ];
      inherit policy;
      parts = toolchainParts // { nothing-like-it.licenses = [ "MIT" ]; };
    });

  stale-fulfilment = failsWith "stale-fulfilment" "nothing-like-it: it has a fulfilment, but owes nothing any more, so the fulfilment can go."
    (pkgs.licensure.fulfil {
      inherit obligations;
      fulfilments = toolchainFulfilments // { nothing-like-it.licenseFiles = [ "LICENSE" ]; };
    });
}
