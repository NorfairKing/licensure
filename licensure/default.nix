{ mkDerivation, aeson, autodocodec, base, base16-bytestring
, base64-bytestring, bytestring, Cabal-syntax, containers, lib
, licensure-store, opt-env-conf, path, path-io, text, time
, validity, validity-containers, validity-path, validity-text
, validity-time
}:
mkDerivation {
  pname = "licensure";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson autodocodec base base16-bytestring base64-bytestring
    bytestring Cabal-syntax containers licensure-store opt-env-conf
    path path-io text time validity validity-containers validity-path
    validity-text validity-time
  ];
  executableHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Check that what a set of Nix packages distributes may be distributed";
  license = lib.licenses.mit;
  mainProgram = "licensure";
}
