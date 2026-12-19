# A NixOS system that runs as a container, so that it needs no bootloader or
# file systems, for licensure's own checks of what a system runs.
{ pkgs }:
module:
import (pkgs.path + "/nixos/lib/eval-config.nix") {
  system = "x86_64-linux";
  modules = [
    {
      boot.isContainer = true;
      system.stateVersion = pkgs.lib.trivial.release;
      # The nix package splices in derivations that are not packages of
      # nixpkgs, which licensure could only account for through entries of
      # their own, so the checks' systems leave Nix out.
      nix.enable = false;
    }
    module
  ];
}
