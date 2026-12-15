{
  lib,
  niceHaskell,
  doCheck ? false,
  ...
}:
niceHaskell.mkPackageNoIFD {
  # Only the files the build reads, so changing any other file does not build it again.
  src = lib.fileset.toSource {
    root = ./..;
    fileset = lib.fileset.unions [../sayland.cabal ../LICENSE.txt ../xml-protocols ../seam/io ../lib-wire ../lib ../debug ../demos ../test];
  };
  cabal2nix = ./cabal.nix;
  compiler = "ghc912";
  inherit doCheck;
}
