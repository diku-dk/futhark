{ mkDerivation, base, binary, bytestring, bytestring-to-vector
, containers, half, lib, megaparsec, mtl, QuickCheck, scientific
, tasty, tasty-hunit, tasty-quickcheck, text, vector
, vector-binary-instances
}:
mkDerivation {
  pname = "futhark-data";
  version = "1.1.5.0";
  sha256 = "f59383c03561507a9dcb8ae3f1c70779b5ae29716bcae412989127bfeb6ff35f";
  libraryHaskellDepends = [
    base binary bytestring bytestring-to-vector containers half
    megaparsec mtl scientific text vector vector-binary-instances
  ];
  testHaskellDepends = [
    base binary bytestring half megaparsec QuickCheck tasty tasty-hunit
    tasty-quickcheck text vector
  ];
  doCheck = false;
  description = "An implementation of the Futhark data format";
  license = lib.meta.getLicenseFromSpdxId "ISC";
}
