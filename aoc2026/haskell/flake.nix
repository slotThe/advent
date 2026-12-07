{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { self, nixpkgs }:
    let
      package = "haskell";
      system  = "x86_64-linux";
      pkgs    = nixpkgs.legacyPackages.${system};
      overlay = final: prev: {
        main = prev.callCabal2nix package ./. { };
        haskell-aoc-util = prev.callCabal2nix "haskell-aoc-util" ../../util/haskell-aoc-util { };
      };
      haskellPackages = pkgs.haskellPackages.extend overlay;
    in {
      packages.${system}.default = haskellPackages.main;

      devShells.${system}.default = haskellPackages.shellFor {
        packages = p: [ p.main ];
        buildInputs = with haskellPackages; [
          ghc
          cabal-install
          haskell-language-server
          pkgs.z3
        ];
      };
    };
}
