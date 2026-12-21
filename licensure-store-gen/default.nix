{ mkDerivation, aeson-pretty, autodocodec, base, bytestring
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-text, lib, licensure-store
, opt-env-conf-test, path, path-io, sydtest, sydtest-discover, text
, typed-process
}:
mkDerivation {
  pname = "licensure-store-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-containers genvalidity-path
    genvalidity-text licensure-store text
  ];
  testHaskellDepends = [
    aeson-pretty autodocodec base bytestring containers
    genvalidity-sydtest licensure-store opt-env-conf-test path path-io
    sydtest text typed-process
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators and tests for licensure-store";
  license = lib.licenses.mit;
}
