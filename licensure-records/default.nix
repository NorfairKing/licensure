{ mkDerivation, aeson, autodocodec, base, bytestring, containers
, cryptohash-sha256, directory, filepath, lib, opt-env-conf, path
, path-io, text, typed-process, unix, validity, validity-text
}:
mkDerivation {
  pname = "licensure-records";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson autodocodec base bytestring containers cryptohash-sha256
    directory filepath opt-env-conf path path-io text typed-process
    unix validity validity-text
  ];
  executableHaskellDepends = [ base ];
  homepage = "https://github.com/NorfairKing/licensure#readme";
  description = "Write records of how nixpkgs changes what it builds, for licensure";
  license = lib.licenses.mit;
  mainProgram = "licensure-records";
}
