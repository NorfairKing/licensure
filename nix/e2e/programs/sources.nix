# Programs that nixpkgs does not build, as their own flakes build them, at a
# pinned revision.
# They are fetched while evaluating rather than as flake inputs, so that they
# appear in no lock file and none of them can come to depend on licensure
# through it.
let
  fromFlake = ref: (builtins.getFlake ref).packages.x86_64-linux.default;
in
{
  feedback = fromFlake "github:NorfairKing/feedback/15c1e7c90c79ee3814a7f49f31a4eceabecfcc3d?narHash=sha256-Lss3dRoxrzK%2BL/B9p9OrBswtWxm2NDJh9UP4OK3ONkc%3D";
  hopinion = fromFlake "github:NorfairKing/hopinion/7c6119ba8ad7dce9f1c6a25f4ba32c84a9e5c237?narHash=sha256-%2BZ/2i8Ri/q0LO2gKBIlm8zkYPJ/MEh2TiWPdkXHICSA%3D";
  marginalia = fromFlake "github:NorfairKing/marginalia/ae15b91ede71201ac780d978b5a9ffac8afd1c95?narHash=sha256-pNuwh3ibtTxpwS89sZzIcJFcqU8SWqK08PS34z/R/VI%3D";
}
