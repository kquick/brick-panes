{ mkDerivation, base, binary, blaze-builder, bytestring, deepseq
, directory, fetchgit, filepath, lib, microlens, microlens-mtl, mtl
, parsec, stm, text, utf8-string, vector
}:
mkDerivation {
  pname = "vty";
  version = "6.6";
  src = fetchgit {
    url = "https://github.com/jtdaugherty/vty";
    sha256 = "0yavbs7cd7y2hbhcp6hkn494p8gw24hvccpy9ypmjhjvwrkwans7";
    rev = "b1772f5c4ff55e98682ec116b592d16a13405194";
    fetchSubmodules = true;
  };
  libraryHaskellDepends = [
    base binary blaze-builder bytestring deepseq directory filepath
    microlens microlens-mtl mtl parsec stm text utf8-string vector
  ];
  homepage = "https://github.com/jtdaugherty/vty";
  description = "A simple terminal UI library";
  license = lib.licenses.bsd3;
}
