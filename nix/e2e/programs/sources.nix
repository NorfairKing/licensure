# Programs that nixpkgs does not build, as their own repositories build them,
# at a pinned revision, fetched while evaluating rather than as flake inputs,
# so that they appear in no lock file and none of them can come to depend on
# licensure through it.
# Where a repository has an overlay, it is applied to licensure's nixpkgs, so
# that what the programs are built from is what licensure knows about.
{ pkgs }:
let
  withOverlay = src: pkgs.extend (import "${src}/nix/overlay.nix");

  feedbackSrc = builtins.fetchTree {
    type = "github";
    owner = "NorfairKing";
    repo = "feedback";
    rev = "15c1e7c90c79ee3814a7f49f31a4eceabecfcc3d";
    narHash = "sha256-Lss3dRoxrzK+L/B9p9OrBswtWxm2NDJh9UP4OK3ONkc=";
  };
  hopinionSrc = builtins.fetchTree {
    type = "github";
    owner = "NorfairKing";
    repo = "hopinion";
    rev = "7c6119ba8ad7dce9f1c6a25f4ba32c84a9e5c237";
    narHash = "sha256-+Z/2i8Ri/q0LO2gKBIlm8zkYPJ/MEh2TiWPdkXHICSA=";
  };
in
{
  feedback = (withOverlay feedbackSrc).feedback;
  hopinion = (withOverlay hopinionSrc).hopinion;
  # It has no overlay, and its flake pins the nixpkgs licensure does.
  marginalia = (builtins.getFlake "github:NorfairKing/marginalia/ae15b91ede71201ac780d978b5a9ffac8afd1c95?narHash=sha256-pNuwh3ibtTxpwS89sZzIcJFcqU8SWqK08PS34z/R/VI%3D").packages.x86_64-linux.default;
}
