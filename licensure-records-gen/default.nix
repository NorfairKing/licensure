{ mkDerivation, aeson, autodocodec, base, bytestring, containers
, genvalidity, genvalidity-sydtest, genvalidity-text, lib
, licensure-records, opt-env-conf-test, path, path-io, sydtest
, sydtest-discover, text, typed-process, unix
}:
mkDerivation {
  pname = "licensure-records-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-text licensure-records
  ];
  testHaskellDepends = [
    aeson autodocodec base bytestring containers genvalidity-sydtest
    licensure-records opt-env-conf-test path path-io sydtest text
    typed-process unix
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators and tests for licensure-records";
  license = lib.licenses.mit;
}
