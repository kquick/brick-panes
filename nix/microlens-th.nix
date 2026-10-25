{ mkDerivation, base, containers, fetchgit, lib, microlens, tagged
, template-haskell, th-abstraction, transformers
}:
mkDerivation {
  pname = "microlens-th";
  version = "0.4.3.18";
  src = fetchgit {
    url = "https://github.com/stevenfontanella/microlens";
    sha256 = "12hmnb63nzj49mfc3xcbyk6xgpyxayayhnkd75szqz87jxfr12lv";
    rev = "7d509d465c54dba45b182f9c60452b3b3aa71d1a";
    fetchSubmodules = true;
  };
  postUnpack = "sourceRoot+=/microlens-th; echo source root reset to $sourceRoot";
  libraryHaskellDepends = [
    base containers microlens template-haskell th-abstraction
    transformers
  ];
  testHaskellDepends = [ base microlens tagged ];
  homepage = "http://github.com/stevenfontanella/microlens";
  description = "Automatic generation of record lenses for microlens";
  license = lib.licenses.bsd3;
}
