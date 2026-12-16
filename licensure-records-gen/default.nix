{ mkDerivation, base, bytestring, containers, lib
, licensure-records, opt-env-conf-test, QuickCheck, sydtest
, sydtest-discover, text
}:
mkDerivation {
  pname = "licensure-records-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base licensure-records QuickCheck text ];
  testHaskellDepends = [
    base bytestring containers licensure-records opt-env-conf-test
    QuickCheck sydtest
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Tests for licensure-records";
  license = lib.licenses.mit;
}
