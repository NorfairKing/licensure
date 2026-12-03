{ mkDerivation, aeson-pretty, autodocodec, base, bytestring
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-text, lib, licensure
, opt-env-conf-test, path, path-io, sydtest, sydtest-discover, text
}:
mkDerivation {
  pname = "licensure-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base containers genvalidity genvalidity-containers genvalidity-path
    genvalidity-text licensure path
  ];
  testHaskellDepends = [
    aeson-pretty autodocodec base bytestring containers
    genvalidity-sydtest licensure opt-env-conf-test path path-io
    sydtest text
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Generators for licensure";
  license = lib.licenses.unfree;
  hydraPlatforms = lib.platforms.none;
}
