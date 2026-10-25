{ mkDerivation, base, fetchgit, lib, microlens, mtl, transformers
, transformers-compat
}:
mkDerivation {
  pname = "microlens-mtl";
  version = "0.2.1.1";
  src = fetchgit {
    url = "https://github.com/stevenfontanella/microlens";
    sha256 = "12hmnb63nzj49mfc3xcbyk6xgpyxayayhnkd75szqz87jxfr12lv";
    rev = "7d509d465c54dba45b182f9c60452b3b3aa71d1a";
    fetchSubmodules = true;
  };
  postUnpack = "sourceRoot+=/microlens-mtl; echo source root reset to $sourceRoot";
  libraryHaskellDepends = [
    base microlens mtl transformers transformers-compat
  ];
  homepage = "http://github.com/stevenfontanella/microlens";
  description = "microlens support for Reader/Writer/State from mtl";
  license = lib.licenses.bsd3;
}
