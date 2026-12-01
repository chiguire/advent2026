# advent2026

Haskell solutions to [Advent of Code 2026](https://adventofcode.com/2026).

## Layout

- `src/AdventN.hs` - one module per day, exporting `adventN_1` and `adventN_2`
- `src/Lib.hs` - dispatches a name like `advent1_1` to the matching answer
- `app/Main.hs` - command line entry point

## Running

```
stack build
stack run advent2026 -- advent1_1
```

Save each day's puzzle input as `inputs/dayN.txt`; it is loaded at compile time with `there`. Paste example inputs into the `example_input` heredoc.

`inputs/` is gitignored, so after a fresh clone create `inputs/day1.txt` ... `inputs/day24.txt` (empty files are fine) before building, because the day modules load them at compile time.
