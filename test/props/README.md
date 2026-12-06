# Property tests

[QCheck](https://github.com/c-cube/qcheck) properties for Karuta's parser and compiler, run through [Alcotest](https://github.com/mirage/alcotest).

They live in their own executable (`property_runner`). `dune runtest` runs both this and `test/runner`, but a focused run of this one does not compile the integration examples first.

## Running

```sh
dune runtest
dune exec -- test/props/property_runner.exe
dune exec -- test/props/property_runner.exe list
dune exec -- test/props/property_runner.exe test "Parser - whole file"
```

## Replaying a failure

When a property fails, QCheck prints the counterexample it shrank to. QCheck prints `qcheck random seed: N` on startup stdout, while constructing the test cases before Alcotest runs. Rerun with that seed to reproduce the same cases:

```sh
QCHECK_SEED=196890516 dune exec -- test/props/property_runner.exe
```

- Alcotest captures individual test output and shows it for failing tests.
- The startup seed is printed even when every test passes.

## Longer runs

`QCHECK_LONG=1` multiplies every count by the test's `long_factor`. A test only benefits from this once it sets a `long_factor` above the default of 1.

## Conventions

- One claim per property.
- Every test sets `~count` explicitly. QCheck's default is 100.
- Generators build valid inputs by construction. Where `assume` is unavoidable, the test sets `` ~if_assumptions_fail:(`Fatal, 0.9) `` so discarded cases cannot pass silently.
- `~collect` labels each case's outcome. Check the split with `QCHECK_VERBOSE=1`; a property whose cases all land in one class is testing little.
- `to_test_case` passes `` `Quick `` so Alcotest never skips a property.
- A failure is either a filed finding or a bug in the test. Never narrow a generator to make one go away.
- Before merging a PR that adds properties: break the oracle once, watch the property fail and shrink, replay it from the printed seed, then restore.

## Known gaps

- The parser's internal "unreachable" branches also raise `Exit`, so the whole-file property counts them as ordinary rejections.
- A parser that loops forever hangs the run instead of failing it.
- About 4% of generated sources parse successfully. Most cases exercise rejection paths.
