{ mkDerivation, aeson, aeson-pretty, base, bytestring, lib }:
mkDerivation {
  pname = "haskell-pretty-app";
  version = "0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [ aeson aeson-pretty base bytestring ];
  license = lib.meta.getLicenseFromSpdxId "MIT";
  mainProgram = "haskell-pretty-app";
}
