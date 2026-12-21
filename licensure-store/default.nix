{ mkDerivation, autodocodec, base, bytestring, containers, lib
, opt-env-conf, path, path-io, text, typed-process, validity
, validity-containers, validity-path, validity-text
}:
mkDerivation {
  pname = "licensure-store";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    autodocodec base bytestring containers opt-env-conf path path-io
    text typed-process validity validity-containers validity-path
    validity-text
  ];
  executableHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Unpack the sources and scan the package outputs that licensure reads";
  license = lib.licenses.mit;
  mainProgram = "licensure-store";
}
