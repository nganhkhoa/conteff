# Whole-program contract handler microbenchmark

This is separate from the effect-boundary benchmark. It compares `Contract.run`
(the shallow whole-program `Check` handler) and `Contract.run_deep` using the
**same functions and PPX-generated `[@contract ...]` monitors**. No
`[@effect_contract]` or explicit effect boundaries are used. Each timed scope
installs one selected handler and performs 1, 10, 50, or 100 uses of an
attributed local value. The flat predicate increments a counter and tests a
positive integer. The nested predicate increments its counter and uses another
attributed local value, causing an inner check while the outer predicate is
executing. Thus the nested case performs twice as many total checks as the flat
case at the same number of outer uses. Both variants return the same sum.

## Reproduce

From the repository root, with OCaml 5 and the project dependencies installed:

```sh
dune runtest tests/unit
dune exec --profile release benchmark/run_wrappers.exe -- 2000 7
```

The optional arguments are scopes per sample and sample count (defaults 2000
and 7). Before timing, the executable verifies results and predicate counts for
both handlers at all sizes and zero, flat and nested failures, equal blame
labels, and catching blame followed by another successful check. It also
verifies the predicate counts in every timed sample. Counters are enabled in
both cases and included in timings. Each case is warmed up and a full major GC
runs before each sample, outside the timed interval. The output rows contain
shape, outer checks/scope, shallow and deep median seconds/sample, shallow and
deep ns/total check, and the ratio of medians deep/shallow. The denominator for
nested ns/check is **2 × outer checks**. Time includes handler installation,
loop, counter, predicate, PPX monitor, and continuation overhead, not just the
marginal cost of a check.

## Measured results

2026-11-29; release profile; OCaml 5.4.1, dune 3.24.2, Linux x86-64,
Intel Core Ultra 5 125H; 2,000 scopes/sample, 7 samples. Command above;
validation passed. These numbers are from the checkout's implementations of
`Contract.run` and `Contract.run_deep`, not a prototype.

| Predicate | Outer checks/scope | Shallow s/sample | Deep s/sample | Shallow ns/check | Deep ns/check | Deep / shallow |
|---|---:|---:|---:|---:|---:|---:|
| flat | 1 | 0.000291 | 0.000073 | 145.4 | 36.5 | 0.251 |
| flat | 10 | 0.002225 | 0.000527 | 111.3 | 26.4 | 0.237 |
| flat | 50 | 0.016744 | 0.002081 | 167.4 | 20.8 | 0.124 |
| flat | 100 | 0.051790 | 0.004168 | 258.9 | 20.8 | 0.080 |
| nested | 1 | 0.000406 | 0.000106 | 101.5 | 26.5 | 0.261 |
| nested | 10 | 0.003778 | 0.000861 | 94.4 | 21.5 | 0.228 |
| nested | 50 | 0.033358 | 0.004179 | 166.8 | 20.9 | 0.125 |
| nested | 100 | 0.118165 | 0.008316 | 295.4 | 20.8 | 0.070 |

On this run the deep handler was faster for these specific workloads, with a
larger gap at higher check counts. This is exploratory, not a general speedup
claim: cases run in fixed order without CPU pinning, randomized ordering,
confidence intervals, or baseline subtraction. The short deep samples are
especially susceptible to noise; `Unix.gettimeofday` is a wall clock and can be
adjusted. Repeat the measurements on representative programs and machines.
