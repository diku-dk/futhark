{ mkDerivation, async, base, binary, bytestring, directory
, futhark-data, lib, mtl, process, temporary, text
}:
mkDerivation {
  pname = "futhark-server";
  version = "1.6.0.0";
  sha256 = "a1e1ca84d26c6ff1027710a7849701195cfac5c8b4cd9d2f2b2c3ae821503b72";
  libraryHaskellDepends = [
    async base binary bytestring directory futhark-data mtl process
    temporary text
  ];
  doCheck = false;
  description = "Client implementation of the Futhark server protocol";
  license = lib.meta.getLicenseFromSpdxId "ISC";
}
