{ mkDerivation, base, containers, lib }:
mkDerivation {
  pname = "haskell-app";
  version = "0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [ base containers ];
  license = lib.meta.getLicenseFromSpdxId "MIT";
  mainProgram = "haskell-app";
}
