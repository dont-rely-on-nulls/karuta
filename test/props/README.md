# Property tests

QCheck2 properties for Karuta's parser and compiler, run through Alcotest.

They live in their own executable (`property_runner`). `dune runtest` runs both
this and `test/runner`, but a focused run of this one does not compile the
integration examples first.

## Running

```sh
dune runtest
dune exec -- test/props/property_runner.exe
dune exec -- test/props/property_runner.exe list
dune exec -- test/props/property_runner.exe test "Parser - literal"
```

## Replaying a failure

When a property fails, QCheck prints the counterexample it shrank to. QCheck
prints `qcheck random seed: N` on startup stdout, while constructing the test
cases before Alcotest runs. Rerun with that seed
to reproduce the same cases:

```sh
QCHECK_SEED=196890516 dune exec -- test/props/property_runner.exe
```

Alcotest captures individual test output and shows it for failing tests; the
startup seed is printed even when every test passes.

## Longer runs

`QCHECK_LONG=1` multiplies every count by the test's `long_factor`. A test only
benefits from this once it sets a `long_factor` above the default of 1.

## Conventions

- One claim per property, and one concrete example case next to it.
- Every test sets `~count` explicitly. QCheck's default is 100.
- Generators build valid inputs by construction. Where `assume` is unavoidable,
  the test sets `` ~if_assumptions_fail:(`Fatal, 0.9) `` so discarded cases cannot
  pass silently.
- `to_test_case` passes `` `Quick `` so Alcotest never skips a property.
- A failure is either a filed finding or a bug in the test. Never narrow a
  generator to make one go away.
- Before merging a PR that adds properties: break the oracle once, watch the
  property fail and shrink, replay it from the printed seed, then restore.

## What is deliberately not asserted yet

The `literal` properties check the remaining text and the byte offset only.
Line and column tracking waits for the coordinate properties. Code inspection
suggests `Location.plus_str` mis-tracks `line_offset` for text that has a newline
followed by more characters; confirm that lead before adding the assertions.

## Scratchbook

The system model, surface inventory, property catalog and findings ledger are
kept in `antithesis/scratchbook/` at the repository root. That directory is
local only: it is listed in `.git/info/exclude` and is never committed.
