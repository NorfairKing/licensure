# What licensure knows packages splice into themselves, checked as it
# evaluates, without building anything.
{ pkgs }:
let
  inherit (pkgs) lib;
  inherit (import ../known.nix) splices;

  # A nixpkgs other than the one licensure is built with, whose sandbox shell
  # differs, as one a NixOS system is evaluated with can.
  other = import pkgs.path {
    inherit (pkgs) system;
    overlays = [
      (_: prev: {
        busybox-sandbox-shell = prev.busybox-sandbox-shell.overrideAttrs (_: { licensureOther = true; });
      })
    ];
  };

  drvPaths = map (pkg: builtins.unsafeDiscardStringContext pkg.drvPath);

  cases = {
    "nix-store splices the sandbox shell of the nixpkgs it is built with" =
      drvPaths ((splices [ pkgs ]).nix-store pkgs.nix.libs.nix-store) == drvPaths [ pkgs.busybox-sandbox-shell ];
    "nix-store of another nixpkgs splices that nixpkgs' sandbox shell" =
      drvPaths ((splices [ pkgs other ]).nix-store other.nix.libs.nix-store) == drvPaths [ other.busybox-sandbox-shell ];
    "nix-store splices no shell of a nixpkgs it is not built with" =
      (splices [ pkgs ]).nix-store other.nix.libs.nix-store == [ ];
  };
  failed = builtins.attrNames (lib.filterAttrs (_: passed: !passed) cases);
in
assert lib.assertMsg (failed == [ ]) "licensure's splices: these cases failed: ${lib.concatStringsSep "; " failed}";
pkgs.runCommand "e2e-splices" { } "touch $out"
