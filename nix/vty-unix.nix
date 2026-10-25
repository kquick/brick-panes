{ mkDerivation, ansi-terminal, base, blaze-builder, bytestring
, containers, deepseq, fetchgit, lib, microlens, microlens-mtl
, microlens-th, mtl, parsec, stm, terminfo, transformers, unix
, utf8-string, vector, vty
}:
mkDerivation {
  pname = "vty-unix";
  version = "0.5.0.0";
  src = fetchgit {
    url = "https://github.com/jtdaugherty/vty-unix";
    sha256 = "05y6lffy051fk8qfdh102w8bk9hiqnd5l8b8bpqwixv302jx4lh6";
    rev = "39a2a5db120e130d4ae06ea55cb6c5951154b6c2";
    fetchSubmodules = true;
  };
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base blaze-builder bytestring containers deepseq microlens
    microlens-mtl microlens-th mtl parsec stm terminfo transformers
    unix utf8-string vector vty
  ];
  executableHaskellDepends = [ ansi-terminal base vty ];
  description = "Unix backend for Vty";
  license = lib.licenses.bsd3;
  mainProgram = "vty-unix-build-width-table";
}
