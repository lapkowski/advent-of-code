{
  description = "aoc2025";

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
          dune_3
          opam
          fswatch
          ocamlformat
          ocamlPackages.ocaml-lsp
        ];
      in
      with pkgs;
      {
        devShell = mkShell {
          inherit nativeBuildInputs;
          name = "aoc2025";
        };
      }
    );
}
