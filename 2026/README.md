# 2026

2026 puzzle solutions are written in [Haskell](https://haskell.org).

For easy setup of the Haskell environment, a [nix](https://nixos.org) flake is provided. Issue `nix develop` to start a development shell with all dependencies available.

To build all puzzle solutions run `make`
To run just one - issue `make run_day[day number][_part2]` and redirect the input file to it.

All solution files are in `src/` following the `day[day number][_part2].hs` naming convention.
