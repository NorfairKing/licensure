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
    }
    module
  ];
}
