{
  lib,
  niceHaskell,
  doCheck ? false,
  # Build with the dejafu flag, which runs the race tests.
  dejafu ? false,
  ...
}:
niceHaskell.mkPackageNoIFD {
  # Only the files the build reads, so changing any other file does not build it again.
  src = lib.fileset.toSource {
    root = ./..;
    fileset = lib.fileset.unions (
      [../sayland.cabal ../LICENSE.txt ../xml-protocols ../lib-wire ../lib ../debug]
      ++ (
        if dejafu
        then [../seam/dejafu ../test-races]
        else [../seam/io ../demos ../test]
      )
    );
  };
  cabal2nix =
    if dejafu
    then ./cabal-dejafu.nix
    else ./cabal.nix;
  compiler = "ghc912";
  inherit doCheck;
}
