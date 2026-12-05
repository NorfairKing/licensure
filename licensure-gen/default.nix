{ mkDerivation, aeson, aeson-pretty, autodocodec, base, bytestring
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-text, lib, licensure
, opt-env-conf-test, path, path-io, QuickCheck, sydtest
, sydtest-discover, text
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
    path path-io QuickCheck sydtest
  ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [
    aeson-pretty autodocodec base bytestring containers
    genvalidity-sydtest licensure opt-env-conf-test path path-io
    QuickCheck sydtest text
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators for licensure";
  license = lib.licenses.mit;
  mainProgram = "licensure-e2e-golden";
}
