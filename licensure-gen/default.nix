{ mkDerivation, aeson, aeson-pretty, autodocodec, base, bytestring
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-text, lib, licensure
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
    aeson aeson-pretty base bytestring containers genvalidity
    genvalidity-containers genvalidity-path genvalidity-text licensure
    path path-io QuickCheck sydtest time
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    aeson-pretty autodocodec base bytestring containers
    genvalidity-sydtest licensure opt-env-conf-test path path-io
    QuickCheck sydtest text time
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators for licensure";
  license = lib.licenses.mit;
  mainProgram = "licensure-e2e-golden";
}
