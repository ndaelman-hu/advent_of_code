{
  description = "Advent of Code: Haskell dev shell (GHC, cabal, HLS and the libraries the solutions use)";

  # Same nixpkgs revision as ~/config (2026-11-16), so nothing extra is downloaded.
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/5d2b81a7a3be3e2f832879028e4d60abbf58e9a0";

  outputs = { nixpkgs, ... }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      # Libraries come with the compiler: cabal finds them without Hackage. Add more here, then `direnv reload`.
      ghc = pkgs.haskellPackages.ghcWithPackages (p: with p; [
        parsec containers array text split vector unordered-containers hedgehog
      ]);
    in {
      devShells.${system}.default = pkgs.mkShell {
        packages = [ ghc pkgs.cabal-install pkgs.haskell-language-server pkgs.hlint ];
      };
    };
}
