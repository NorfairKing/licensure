{ mkDerivation, aeson, aeson-pretty, autodocodec, base, bytestring
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-text, lib, licensure
, licensure-records, licensure-store, licensure-store-gen
, opt-env-conf-test, path, path-io, QuickCheck, sydtest
, sydtest-discover, text, time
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
    genvalidity-text licensure licensure-records licensure-store-gen
    path path-io QuickCheck sydtest text time
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    aeson aeson-pretty autodocodec base bytestring containers
    genvalidity-sydtest licensure licensure-records licensure-store
    opt-env-conf-test path path-io QuickCheck sydtest text time
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators, test utilities and end-to-end checks for licensure";
  license = lib.licenses.mit;
}
