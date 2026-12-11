# The flakes of programs that nixpkgs does not build, at a pinned revision,
# fetched while evaluating rather than as flake inputs, so that they appear in
# no lock file and none of them can come to depend on licensure through it.
{
  feedback = builtins.getFlake "github:NorfairKing/feedback/5bfc0aac34fcc824e0cd35925ba2c2e90c9c75dd?narHash=sha256-6FV7iSwG2R1unHSA5nJsdeuoG2SYDHHhBLxkiCiuNro%3D";
  hopinion = builtins.getFlake "github:NorfairKing/hopinion/1fdc6f73e9220a396b61708b12eb7a538f017313?narHash=sha256-U/QPYoUBE1WE5hox%2BlHlbYY/qCmoFkoC5l7iclw3IOw%3D";
  marginalia = builtins.getFlake "github:NorfairKing/marginalia/dee16e470593f019966bbf7c0461be03dc80f80b?narHash=sha256-UabtYLELJ1nDxg0T3AvWhlB%2BoccL7dNp6sSnFUnnmtQ%3D";
  smos = builtins.getFlake "github:NorfairKing/smos/093ecdb57b8e765192f9cf8eee1fd7cb02906131?narHash=sha256-VnqlzOLFmoQ2JH8z7%2BtS14DMyY2/JblH0GbOoEnMX2Q%3D";
  intray = builtins.getFlake "github:NorfairKing/intray/b71a5ac7cede7452ae65f209c5b9ea09b249afcb?narHash=sha256-5VOF1FBXqgxVZlDv%2Bzq/qWlatuBuDNkc2%2BgkBrRd5oQ%3D";
  centjes = builtins.getFlake "github:NorfairKing/centjes/5d2f71acc061eea2bf495ad35c496ceeed0523bb?narHash=sha256-eeDzjYLMF9g3Q5tSHCe7TlV2pPpIe53uBXAywNvByBc%3D";
  bevel = builtins.getFlake "github:NorfairKing/bevel/13a4ad0ac83091d74854c83dc7f8accd5cc5f255?narHash=sha256-dpHbAcTORyLRfwIt1poS86CHuuIU9z2STz5tBlgmvIU%3D";
  autorecorder = builtins.getFlake "github:NorfairKing/autorecorder/9d6b0683bc1a59b157b158a197124c92a789aa21?narHash=sha256-L0BzWq75ZX61X/tOAf%2BsPYneTstVXIONgIAj3%2BzVZwU%3D";
  dnscheck = builtins.getFlake "github:NorfairKing/dnscheck/6f3a6b4f9d4d035eabcda7c4ff8b9cf570250f33?narHash=sha256-UsDmYyScDuLdpfpxs0i5vA8DF5ypTjIxYXCW2eFxzks%3D";
  linkcheck = builtins.getFlake "github:NorfairKing/linkcheck/5753ec459d2a1b322a2d0578ac0e968ce5000896?narHash=sha256-vYPM3O4LBMK1rbt2btLigmQJyv0TnRq39wMpCRoMVuM%3D";
  upcheck = builtins.getFlake "github:NorfairKing/upcheck/252cf26d858530c43a1b235f3b201c11ce5dd746?narHash=sha256-VSSJt629HR9sjTc/z5gz%2BImj2bD/hJaZBJJL2rUbdFo%3D";
}
