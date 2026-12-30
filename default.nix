let
  # nixos-26.11
  pkgs = import (builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/2b3e32f383b898dd2d63f0133062d3f176925674.tar.gz";
    sha256 = "01vk6bbz23c360lflr50vjyx7j0phlmzid2h3jmp3l770wpxspq1";
  }) { };
  hs = pkgs.haskell;
  ghc = hs.packages.ghc912;
in
ghc.developPackage {
  root = ./.;
  modifier =
    drv:
    hs.lib.addBuildTools drv [
      ghc.cabal-gild
      ghc.cabal-install
      ghc.haskell-language-server
      ghc.hlint
      ghc.ormolu
      pkgs.nixd
      pkgs.nixfmt
      pkgs.pinact
      pkgs.pkg-config
      pkgs.postgresql
      pkgs.zlib
    ];
}
