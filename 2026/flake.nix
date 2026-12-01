{
  description = "aoc2026";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs { inherit system; };
        nativeBuildInputs = with pkgs; [
		ghc
		gnumake
        ];
      in
      with pkgs;
      {
        devShell = mkShell {
          inherit nativeBuildInputs;
          name = "aoc2026";
        };
      }
    );
}
