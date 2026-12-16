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
