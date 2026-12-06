{ mkDerivation, async, base, binary, bytestring, directory
, futhark-data, lib, mtl, process, temporary, text
}:
mkDerivation {
  pname = "futhark-server";
  version = "1.5.1.0";
  sha256 = "e4ca52b0ce08365b31b4346234c44f6c9ccd3425c5401adb1a0f873c5c154f35";
  libraryHaskellDepends = [
    async base binary bytestring directory futhark-data mtl process
    temporary text
  ];
  doCheck = false;
  description = "Client implementation of the Futhark server protocol";
  license = lib.meta.getLicenseFromSpdxId "ISC";
}
