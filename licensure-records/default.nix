{ mkDerivation, autodocodec, base, bytestring, lib, opt-env-conf
, path, path-io, text
}:
mkDerivation {
  pname = "licensure-records";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    autodocodec base bytestring opt-env-conf path path-io text
  ];
  executableHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Write records of how nixpkgs changes what it builds, for licensure";
  license = lib.licenses.mit;
  mainProgram = "licensure-records";
}
