{
  description = "Development shells for pinch";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs =
    { nixpkgs, ... }:
    {
      devShells = nixpkgs.lib.genAttrs [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ] (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          shellFor = compiler: pkgs.mkShell {
            packages = [
              pkgs.haskell.compiler.${compiler}
              pkgs.cabal-install
              pkgs.hpack
            ];
            buildInputs = [ pkgs.zlib ];
          };
        in
        rec {
          default = ghc9103;
          ghc9103 = shellFor "ghc9103";
          ghc9124 = shellFor "ghc9124";
          ghc9142 = shellFor "ghc9142";
        }
      );
    };
}
