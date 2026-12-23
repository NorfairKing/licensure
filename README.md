# licensure

Check that you may distribute, or run as a service, what a set of Nix packages
builds, and write what a licenses page needs to list.

For example, to give customers a little C program of your own, while they
fetch everything it runs with from cache.nixos.org:

<!-- [check:tag ReadmeExample] nix/e2e/default.nix calls licensure with this -->
<!-- example's arguments, so keep the two in step. -->
```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    licensure.url = "github:NorfairKing/licensure";
  };
  outputs = { nixpkgs, licensure, ... }:
    let
      pkgs = nixpkgs.legacyPackages.x86_64-linux.extend licensure.overlays.default;
      myapp = pkgs.stdenv.mkDerivation {
        name = "myapp";
        dontUnpack = true;
        buildPhase = "echo 'int main(void) { return 0; }' > main.c && $CC main.c -o myapp";
        installPhase = "install -D myapp $out/bin/myapp";
        meta.license = pkgs.lib.licenses.mit;
        meta.sourceProvenance = [ pkgs.lib.sourceTypes.fromSource ];
      };
    in
    {
      checks.x86_64-linux.licenses = pkgs.licensure.licenses {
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
      };
    };
}
```

`nix build .#checks.x86_64-linux.licenses` fails, listing everything that is
missing and how to say it, until nothing is; then it builds `licenses.json`
for a licenses page to read.
The example relies on defaults of the policy, which the build names as it
runs, and which, with the other arguments, are documented in
[`nix/licenses.nix`](nix/licenses.nix).
