{ mkDerivation, base, bimap, bytestring, config-ini, containers
, data-clist, deepseq, directory, exceptions, fetchgit, filepath
, hashable, lib, microlens, microlens-mtl, microlens-platform
, microlens-th, mtl, QuickCheck, stm, template-haskell, text
, text-zipper, time, unix-compat, unordered-containers, vector, vty
, vty-crossplatform, word-wrap
}:
mkDerivation {
  pname = "brick";
  version = "3.0";
  src = fetchgit {
    url = "https://github.com/jtdaugherty/brick";
    sha256 = "1vs0xlhwlbfpkr5z8x07viw1nsqv9y4k19qbjx97h7pvvbzw5jlc";
    rev = "41e389bca0852ca336d50e246c16daa453b85ddf";
    fetchSubmodules = true;
  };
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base bimap bytestring config-ini containers data-clist deepseq
    directory exceptions filepath hashable microlens microlens-mtl
    microlens-platform microlens-th mtl stm template-haskell text
    text-zipper time unix-compat unordered-containers vector vty
    vty-crossplatform word-wrap
  ];
  testHaskellDepends = [
    base containers microlens QuickCheck vector vty vty-crossplatform
  ];
  homepage = "https://github.com/jtdaugherty/brick/";
  description = "A declarative terminal user interface library";
  license = lib.licenses.bsd3;
}
