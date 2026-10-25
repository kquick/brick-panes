{ mkDerivation, base, fetchgit, lib, vty, vty-unix }:
mkDerivation {
  pname = "vty-crossplatform";
  version = "0.5.0.0";
  src = fetchgit {
    url = "https://github.com/jtdaugherty/vty-crossplatform";
    sha256 = "1q0d5l3lrxabsqsj0jr8glff497bd9qvp79whwxyz7krlgg3nlhf";
    rev = "50c826578ecbaba58cada1292c78c16a120d3d7a";
    fetchSubmodules = true;
  };
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [ base vty vty-unix ];
  description = "Cross-platform support for Vty";
  license = lib.licenses.bsd3;
}
