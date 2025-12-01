# 2025

2025 puzzle solutions are written in [OCaml](https://ocaml.org) and are built using the [dune build system](https://dune.build).

For easy setup of the OCaml environment, a [nix](https://nixos.org) flake is provided. Issue `nix develop` to start a development shell with all dependencies available.

To build all puzzle solutions run `dune build`
To run just one - issue `dune exec [path_to_src]/day[day number][_part2].exe` and redirect the input file to it.

All solution files are in `src/` following the `day[day number][_part2].ml` naming convention.
