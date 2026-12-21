# What licensure knows packages splice into themselves, checked as it
# evaluates, without building anything.
{ pkgs }:
let
  inherit (pkgs) lib;
  inherit (import ../known.nix) splices nixos;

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

  # A Nix for Linux of a nixpkgs whose scope of the components of Nix has no
  # namespace wrapper, as that of nixpkgs before 26.05 has none.
  # It is data for the rule of nix: what its overrideScope makes of the scope.
  unwrappedNix =
    let
      scope = { nix-cli = pkgs.hello; nix-manual = pkgs.jq; };
    in
    {
      overrideScope = extension: (extension scope { }).nix-everything;
      stdenv.hostPlatform.isLinux = true;
    };

  cases = {
    "nix-store splices the sandbox shell of the nixpkgs it is built with" =
      drvPaths ((splices [ pkgs ]).nix-store pkgs.nix.libs.nix-store) == drvPaths [ pkgs.busybox-sandbox-shell ];
    "nix-store of another nixpkgs splices that nixpkgs' sandbox shell" =
      drvPaths ((splices [ pkgs other ]).nix-store other.nix.libs.nix-store) == drvPaths [ other.busybox-sandbox-shell ];
    "nix-store splices no shell of a nixpkgs it is not built with" =
      (splices [ pkgs ]).nix-store other.nix.libs.nix-store == [ ];
    "nix without a namespace wrapper splices the components it has" =
      let
        spliced = drvPaths ((splices [ pkgs ]).nix unwrappedNix);
      in
      builtins.deepSeq spliced (spliced == drvPaths [ pkgs.hello pkgs.jq ]);
    "a NixOS system whose Nix has no namespace wrapper holds the components it has" =
      let
        system = {
          inherit pkgs;
          config.nix = { enable = true; package = unwrappedNix; };
        };
        held = drvPaths (lib.concatMap (use: if builtins.isFunction use then use system else [ ]) nixos);
      in
      builtins.deepSeq held (builtins.all (pkg: builtins.elem pkg held) (drvPaths [ pkgs.hello pkgs.jq ]));
  };
  failed = builtins.attrNames (lib.filterAttrs (_: passed: !passed) cases);
in
assert lib.assertMsg (failed == [ ]) "licensure's splices: these cases failed: ${lib.concatStringsSep "; " failed}";
pkgs.runCommand "e2e-splices" { } "touch $out"
