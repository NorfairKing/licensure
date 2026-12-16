{ mkDerivation, base, bytestring, containers, lib
, licensure-records, opt-env-conf-test, path, path-io, QuickCheck
, sydtest, sydtest-discover, text, unix
}:
mkDerivation {
  pname = "licensure-records-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base licensure-records QuickCheck text ];
  testHaskellDepends = [
    base bytestring containers licensure-records opt-env-conf-test path
    path-io QuickCheck sydtest text unix
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Tests for licensure-records";
  license = lib.licenses.mit;
}
