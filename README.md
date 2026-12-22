# licensure

Check that you may distribute, or run as a service, what a set of Nix packages
builds, and write what a licenses page needs to list.

Status: not released yet; NixCI is adopting it.

## How to use

Add the flake's `overlays.default`, and call `pkgs.licensure.licenses`, whose
arguments are documented in [`nix/licenses.nix`](nix/licenses.nix).
For example, to check what a flake gives its customers, for a C program of
yours that holds no code of others:

<!-- [check:tag ReadmeExample] nix/e2e/default.nix builds this example's -->
<!-- arguments over a program like it, so keep the two in step. -->
```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    licensure.url = "github:NorfairKing/licensure";
  };
  outputs = { nixpkgs, licensure, ... }:
    let
      pkgs = import nixpkgs {
        system = "x86_64-linux";
        overlays = [ licensure.overlays.default ];
      };
      myapp = pkgs.stdenv.mkDerivation {
        pname = "myapp";
        version = "1";
        src = ./.;
        buildPhase = "$CC main.c -o myapp";
        installPhase = "install -D myapp $out/bin/myapp";
        meta.license = pkgs.lib.licenses.mit;
      };
    in
    {
      checks.x86_64-linux.licenses = pkgs.licensure.licenses {
        audiences.customers = { advertising = false; userProduct = false; };
        acts.release = {
          gives = [ myapp ];
          to = [ "customers" ];
        };
        ours = {
          packages = [ "myapp" ];
          copyrightHeld.myapp = "No one else has contributed to it.";
        };
        parts.myapp.vendored = {
          code = [ ];
          reason = "Its source holds no code of other projects.";
        };
        policy.declared = {
          noFurtherRestrictions = "Our terms restrict nothing the licenses of its parts permit.";
          noConflictingObligations = "No patent license or other obligation binds us about any part.";
          runtimeNotices = "myapp shows no copyright notices as it runs.";
          changesLicensed = "Every change made to a part is nixpkgs', under its MIT license.";
          buildScripts = "We publish the flake every part is built from.";
          eligibleCompilation = "nixpkgs' GCC compiles all of it, without any plugin.";
        };
        # import nixpkgs keeps neither the date of its revision nor the revision.
        modificationDate = nixpkgs.lastModifiedDate;
        nixpkgsRevision = nixpkgs.rev;
      };
    };
}
```

`nix build .#checks.x86_64-linux.licenses` fails until everything it needs is
said, listing each problem with what would resolve it.
Once it passes, its output is `licenses.json`: ship it with what you
distribute, by referring to it from there, and have a licenses page read it.

## Checking that you owe nothing

Where nothing you run lists the licenses of what it runs, such as servers
that offer no licenses page, call `pkgs.licensure.checkOwesNothing`, whose
arguments are documented in [`nix/owes-nothing.nix`](nix/owes-nothing.nix).
It fails on anything whose licenses do not permit what you do with it, and on
anything that owes anyone anything, such as a notice or a source under a
network clause, saying which license asks it.
For example, beside the check above, for a NixOS system that runs `myapp`
for those who visit it:

```nix
checks.x86_64-linux.hosting = pkgs.licensure.checkOwesNothing {
  audiences.visitors = { advertising = false; userProduct = false; };
  acts.hosting = {
    runs.nixos = [ self.nixosConfigurations.server ];
    to = [ "visitors" ];
  };
  ours.packages = [ myapp ];
};
```
