{ mkDerivation, autodocodec, base, bytestring, Cabal-syntax
, containers, lib, opt-env-conf, path, path-io, text, validity
, validity-containers, validity-path, validity-text
}:
mkDerivation {
  pname = "licensure";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    autodocodec base bytestring Cabal-syntax containers opt-env-conf
    path path-io text validity validity-containers validity-path
    validity-text
  ];
  executableHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Check that what a set of Nix packages distributes may be distributed";
  license = lib.licenses.unfree;
  hydraPlatforms = lib.platforms.none;
  mainProgram = "licensure";
}
