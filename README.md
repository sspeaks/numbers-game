# number-game

Find expressions that combine the supplied numbers with arithmetic to reach a
target. The optimized solver uses every supplied number exactly once.

Run it directly from the repository with Nix:

```sh
nix run github:sspeaks/numbers-game# -- 1 2 3 4 10
```

By default, only integer inputs and the four basic arithmetic operations are
enabled. Optional operations and decimal matching can be enabled explicitly:

```sh
nix run github:sspeaks/numbers-game# -- --factorial --sqrt --thrt 1 2 3 4 10
nix run github:sspeaks/numbers-game# -- --float 0.1 0.2 0.3
```

`--factorial` enables factorial, `--sqrt` enables square root, `--thrt` enables
cube root, and `--float` accepts decimal inputs and uses a small tolerance when
comparing results to the target. Each option is independent.

Without `--float`, the solver uses exact fractions instead of floating point.
Intermediate results may be fractions, so `6 / (1 - 5/7)` reaches exactly 21,
but the result must equal the target exactly. Roots are allowed only when they
stay exact (`(9/4) SR` but not `2 SR`).

## Layout

- `src/Fours.hs` and `app/Main.hs`: the solver and CLI, built by Nix. The
  solver builds expression trees and evaluates them directly.
- `legacy/`: the original solver, which generates parenthesized strings and
  parses them back with Parsec. Kept for reference only; it is not built.
