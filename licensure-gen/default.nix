{ mkDerivation, aeson, aeson-pretty, autodocodec, base, bytestring
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-text, lib, licensure
, licensure-records, opt-env-conf-test, path, path-io, QuickCheck
, sydtest, sydtest-discover, text, time, typed-process
}:
mkDerivation {
  pname = "licensure-gen";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson aeson-pretty autodocodec base bytestring containers
    genvalidity genvalidity-containers genvalidity-path
    genvalidity-text licensure path path-io QuickCheck sydtest text
    time
  ];
  executableHaskellDepends = [ base licensure-records ];
  testHaskellDepends = [
    aeson aeson-pretty autodocodec base bytestring containers
    genvalidity-sydtest licensure licensure-records opt-env-conf-test
    path path-io QuickCheck sydtest text time typed-process
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators, test utilities and end-to-end checks for licensure";
  license = lib.licenses.mit;
}
