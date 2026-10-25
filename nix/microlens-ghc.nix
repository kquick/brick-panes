{ mkDerivation, array, base, bytestring, containers, fetchgit, lib
, microlens, transformers
}:
mkDerivation {
  pname = "microlens-ghc";
  version = "0.4.15.2";
  src = fetchgit {
    url = "https://github.com/stevenfontanella/microlens";
    sha256 = "12hmnb63nzj49mfc3xcbyk6xgpyxayayhnkd75szqz87jxfr12lv";
    rev = "7d509d465c54dba45b182f9c60452b3b3aa71d1a";
    fetchSubmodules = true;
  };
  postUnpack = "sourceRoot+=/microlens-ghc; echo source root reset to $sourceRoot";
  libraryHaskellDepends = [
    array base bytestring containers microlens transformers
  ];
  homepage = "http://github.com/stevenfontanella/microlens";
  description = "microlens + array, bytestring, containers, transformers";
  license = lib.licenses.bsd3;
}
