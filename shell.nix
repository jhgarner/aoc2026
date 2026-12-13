let
  pkgs = import <nixpkgs> { };
  # hls = import ~/sources/haskell-language-server/out.nix;
  # st = import ~/sources/haskell-language-server/plugins/hls-semantic-tokens-plugin/out.nix;
  noCheck = pkgs.haskell.lib.dontCheck;
  noDocs = pkgs.haskell.lib.dontHaddock;
  noErrors = pkgs.haskell.lib.doJailbreak;
  buildHaskell = pkgs.haskell.packages.ghc981.callPackage;
  mk = package: extra: noCheck (noDocs (buildHaskell package extra));
in
pkgs.mkShell {
  buildInputs = [
    # pkgs.haskell.packages.ghc912.ghc
    # (noCheck (noDocs pkgs.haskell.packages.ghc912.haskell-language-server))
    # (noCheck (noDocs pkgs.haskell.packages.ghc912.fourmolu))
    pkgs.haskellPackages.cabal-fmt
    pkgs.cabal2nix
    pkgs.cabal-install
    pkgs.icu
    pkgs.zlib
    pkgs.gmp
    pkgs.pkg-config
    pkgs.libevdev
    pkgs.udev
    pkgs.libcap
    pkgs.z3
    pkgs.blas
    pkgs.lapack
  ];
}
