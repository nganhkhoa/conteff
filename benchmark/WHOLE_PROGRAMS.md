# Whole-program workload benchmark

This separate suite compares `Contract.run` (the shallow handler) with a real
`[%contract_main]` entry point (which uses `Contract.run_deep`). Both execute the **same** workload functions and the same
PPX-generated `[%mon ...]` monitors; both cases use the same monitor expansion. Each invocation installs one handler around the complete
program. No effect-contract boundaries are used. This complements the
check-loop microbenchmark in [RUN_WRAPPERS.md](RUN_WRAPPERS.md); these are
small synthetic applications, not measurements of external applications.

## Workloads

* **invoice** validates input prices and quantities, applies a monitored
  function contract to each subtotal, discounts, and totals the invoice.
* **ledger** receives and dispatches stock while checking transaction inputs
  and the running balance.
* **tree** builds and recursively sums a balanced measurement tree, checking
  every value and subtree total. Tree allocation is timed too.

The size is the number of invoice lines, ledger transactions, or tree nodes.
Before timing, each workload runs at sizes 0, 1, 7, and the requested size:
both handlers must match an uninstrumented reference result. A deliberately
invalid input must raise `Contract.Blame` with the same, explicitly expected
party and contract under both handlers. Failures abort the benchmark. Timed
runs use valid inputs only.

## Run

Requires OCaml 5 and the project dependencies. From the repository root:

```sh
dune runtest
dune exec --profile release benchmark/whole_programs.exe
# Optional: size, runs per sample, samples (defaults: 100 100 5)
dune exec --profile release benchmark/whole_programs.exe -- 100 100 5
```

Arguments must be positive integers, bounded respectively by 10000, 100000,
and 101. Large values, especially with the shallow handler, can take a long
time. Each workload/handler pair is warmed up, then measured in fixed order;
a full major GC precedes each sample outside the timed interval. The table
reports median wall-clock seconds per sample, microseconds per whole program
run, and the ratio of median deep to shallow times. Each timed run includes
handler setup, all monitor and application work, and allocation. No baseline
is subtracted, no check counters are inserted, and these are not per-check
costs. Ratios are `n/a` if the shallow clock interval is nonpositive. For tiny
settings timer resolution can make results zero. `Unix.gettimeofday` is not
monotonic; clock changes, GC during samples, CPU scheduling, fixed execution
order, and machine load can affect results. Repeat measurements before drawing
conclusions; there is no randomization or confidence interval.

## Example run

2026-11-29, OCaml 5.4.1, dune 3.24.2, release profile, command
`dune exec --profile release benchmark/whole_programs.exe -- 100 100 5`.
Validation passed. This historical run predates the switch of `[%contract_main]`
to the deep handler: it compared the same shallow and deep runtime handlers,
but the macro was on the shallow side. Times are illustrative, not general
performance claims; rerun the updated benchmark for current results.

| Workload | Shallow µs/run | Deep µs/run | Deep/shallow |
|---|---:|---:|---:|
| invoice | 409.23 | 8.56 | 0.021 |
| ledger | 234.51 | 6.12 | 0.026 |
| tree | 107.90 | 4.73 | 0.044 |
