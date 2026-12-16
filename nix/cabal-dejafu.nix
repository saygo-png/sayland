{ mkDerivation, base, binary, bytestring, concurrency, containers
, deepseq, dejafu, directory, exceptions, filepath, lib, mtl
, process, random, tasty, template-haskell, text, xml
}:
mkDerivation {
  pname = "sayland";
  version = "0.0.0";
  src = ./.;
  configureFlags = [ "-fdejafu" ];
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    base binary bytestring concurrency containers dejafu exceptions
    filepath mtl template-haskell text xml
  ];
  executableHaskellDepends = [
    base directory filepath process text
  ];
  testHaskellDepends = [
    base bytestring containers deepseq dejafu mtl random tasty
  ];
  doHaddock = false;
  homepage = "https://github.com/saygo-png/sayland";
  description = "Generic, simple Wayland library without C bindings";
  license = lib.meta.getLicenseFromSpdxId "GPL-3.0-or-later";
}
