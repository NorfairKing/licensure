# The flakes of programs that nixpkgs does not build, at a pinned revision,
# fetched while evaluating rather than as flake inputs, so that they appear in
# no lock file and none of them can come to depend on licensure through it.
{
  feedback = builtins.getFlake "github:NorfairKing/feedback/15c1e7c90c79ee3814a7f49f31a4eceabecfcc3d?narHash=sha256-Lss3dRoxrzK%2BL/B9p9OrBswtWxm2NDJh9UP4OK3ONkc%3D";
  hopinion = builtins.getFlake "github:NorfairKing/hopinion/7c6119ba8ad7dce9f1c6a25f4ba32c84a9e5c237?narHash=sha256-%2BZ/2i8Ri/q0LO2gKBIlm8zkYPJ/MEh2TiWPdkXHICSA%3D";
  marginalia = builtins.getFlake "github:NorfairKing/marginalia/ae15b91ede71201ac780d978b5a9ffac8afd1c95?narHash=sha256-pNuwh3ibtTxpwS89sZzIcJFcqU8SWqK08PS34z/R/VI%3D";
  smos = builtins.getFlake "github:NorfairKing/smos/11e040a13e02789f33c8ab77fa3b297728221ef1?narHash=sha256-MRaDXsXQ2SIluChHQ0m23uqPoOAlyNHQb4WMAzJhwVQ%3D";
  intray = builtins.getFlake "github:NorfairKing/intray/b71c50be137b076e6f484e0b21ef0c17dd0c05da?narHash=sha256-qpVugbD2TCTUr20LfXWJBHiMxgmUlrtp7%2BI5z1ijLA0%3D";
  centjes = builtins.getFlake "github:NorfairKing/centjes/bd9f4fe58820719f55c5fb2284b637a429e02fb8?narHash=sha256-WxKEzoENXO1tG%2BmdsM%2BIKf1GzwqK65A72PropFPiAjY%3D";
  bevel = builtins.getFlake "github:NorfairKing/bevel/cb1bf132c471f50b69dd04d075e0936fda8d93a7?narHash=sha256-LC9ukpXD8CA9JNxsHfcUwh/RPF/VektaykJ6uHftIPM%3D";
  autorecorder = builtins.getFlake "github:NorfairKing/autorecorder/ac43fd538a2489424b82f7cbd08c992750350a5b?narHash=sha256-PN%2BE/rlqOz/7YJcfMqPz5MdnSGiJlj23UVZtK9fGKps%3D";
  dnscheck = builtins.getFlake "github:NorfairKing/dnscheck/753a963de4381c9249f6e770fcc4b4fa39d70b86?narHash=sha256-sDByEVe9uH4FgNgvoYVqFsTZUHn3mwQsdr8kEKkXW9s%3D";
  linkcheck = builtins.getFlake "github:NorfairKing/linkcheck/d33d2ab4c41856c02881775baca3dda56d87e506?narHash=sha256-9CsrdrfPF3KGRJh3PW95EzJ2r5liKYqcQIijIGNpVfU%3D";
  upcheck = builtins.getFlake "github:NorfairKing/upcheck/4e9e7c2d39e732129e5f6703c659ebe5578e6a84?narHash=sha256-cFrihfH7YggIVpvgbYsxVrfcPJWKU%2BboGowxFYEQs44%3D";
}
