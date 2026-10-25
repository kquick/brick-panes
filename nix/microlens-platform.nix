{ mkDerivation, base, fetchgit, hashable, lib, microlens
, microlens-ghc, microlens-mtl, microlens-th, text
, unordered-containers, vector
}:
mkDerivation {
  pname = "microlens-platform";
  version = "0.4.4.2";
  src = fetchgit {
    url = "https://github.com/stevenfontanella/microlens";
    sha256 = "12hmnb63nzj49mfc3xcbyk6xgpyxayayhnkd75szqz87jxfr12lv";
    rev = "7d509d465c54dba45b182f9c60452b3b3aa71d1a";
    fetchSubmodules = true;
  };
  postUnpack = "sourceRoot+=/microlens-platform; echo source root reset to $sourceRoot";
  libraryHaskellDepends = [
    base hashable microlens microlens-ghc microlens-mtl microlens-th
    text unordered-containers vector
  ];
  homepage = "http://github.com/stevenfontanella/microlens";
  description = "microlens + all batteries included (best for apps)";
  license = lib.licenses.bsd3;
}
