{ mkDerivation, base, deepseq, fetchgit, hspec, hspec-discover, lib
, QuickCheck, text, vector
}:
mkDerivation {
  pname = "text-zipper";
  version = "0.13";
  src = fetchgit {
    url = "https://github.com/jtdaugherty/text-zipper";
    sha256 = "0v6h50rh1qwd3kkgyrkh1lpqy1vjmry0pfyrp253wsqrlqva2gvc";
    rev = "6738ef31e3473df2f8d7f4d221e558fa2d4ffeff";
    fetchSubmodules = true;
  };
  enableSeparateDataOutput = true;
  libraryHaskellDepends = [ base deepseq text vector ];
  testHaskellDepends = [ base hspec QuickCheck text ];
  testToolDepends = [ hspec-discover ];
  homepage = "https://github.com/jtdaugherty/text-zipper/";
  description = "A text editor zipper library";
  license = lib.licenses.bsd3;
}
