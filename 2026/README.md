# Advent of Code 2026 (Haskell)

One cabal package for the year: a small shared library in `lib/` and two executables per day.

```
./new-day 2                                  # creates day_02 from template/, adds d02s1 and d02s2
cabal run d02s1                              # reads day_02/input.txt
cabal run d02s1 -- day_02/input.test.txt     # the example from the puzzle text
cabal repl d02s1                             # try things out
```

- `day_NN/Common.hs`: the input type and parser both parts share; `solution1.hs` / `solution2.hs`: the parts.
- `lib/AoC.hs`: `run` (parse a file, print the answer), `int`, `linesOf`, `grid`.
- `lib/Data/Grid.hs`, `lib/Data/Grid/Convolution.hs`: the grid modules from 2025.
- Toolchain: the repo's `flake.nix` dev shell (GHC, cabal, HLS, hlint and the libraries). With direnv:
  `direnv allow` once in the repo root; without: `nix develop`. New library: add it to `flake.nix` and to
  `build-depends` in `aoc2026.cabal`.
- `input.txt` files are not committed (`.gitignore`); the examples (`input.test.txt`) are.
