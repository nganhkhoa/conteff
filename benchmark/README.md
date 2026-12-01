# Effect boundary microbenchmark

This compares `Contract.effectful_function` (shallow) with
`Contract.deep_effectful_function` (deep), using the same interceptor,
predicates, outside handler, check policy, inputs, and effect-producing loop.
It includes **real PPX input**: `attributed` uses `[@effect_contract ...]` and
is built with `(preprocess (pps conteff))`. The PPX currently emits a shallow
boundary for that attribute; the deep comparison wraps the *same attributed
function* in an additional, explicitly selected deep boundary. The matching
shallow case adds the same extra shallow boundary. It does **not** claim to
compare two different PPX expansions. The `raw + ...` cases compare one
explicit boundary without an attribute; `raw` and `attribute` are baselines.

## Run

Requires OCaml 5, dune, ppxlib, and a version of this checkout with
`Contract.deep_effectful_function : effect_contract -> ('a -> 'b) -> 'a -> 'b`
implemented. From the repository root:

```sh
dune exec --profile release benchmark/effect_boundaries.exe
# Optional: effects per call, calls per sample, number of samples
# Defaults: 100 1000 7
dune exec --profile release benchmark/effect_boundaries.exe -- 100 1000 7
```

Before timing, the executable checks the result, request and response counts
for each boundary, repeated operations, the zero-effect case, blame on an
invalid request/response, and forwarding an unrelated effect. It exits with an
error if any check fails. Each timed call installs the normal `Contract.run`
check handler and an outside deep `Query` handler. All predicates and the
handler increment counters even during timing, so their cost is included.
A call performs the given number of operations; ns/effect divides the **whole
call time**, including boundary setup and loop/handler overhead, by the number
of operations. It is not an isolated cost of the effect boundary. Each case
gets a warm-up call and a full major collection before each sample; the table
reports median wall-clock time and ratios of medians. Cases run in fixed order;
there is no CPU pinning, randomized ordering, confidence interval or subtraction
of baseline overhead. Compare multiple runs and settings before drawing
conclusions, especially for small differences. `Unix.gettimeofday` is a wall
clock, not a monotonic clock; clock adjustments and other system activity can
influence results.

## Measurement, 2026-11-29

Measured against the actual project implementation, release profile, OCaml
5.4.1, dune 3.24.2, Linux x86-64, Intel Core Ultra 5 125H. Command:
`dune exec --profile release benchmark/effect_boundaries.exe -- 100 1000 7`.
Validation passed.

| Case | Median s/sample | ns/effect |
|---|---:|---:|
| raw | 0.000956 | 9.6 |
| attribute | 0.107129 | 1071.3 |
| raw + shallow | 0.107079 | 1070.8 |
| raw + deep | 0.106625 | 1066.2 |
| attribute + shallow | 0.413823 | 4138.2 |
| attribute + deep | 0.414064 | 4140.6 |

Deep/shallow median ratios: 0.996x (raw) and 1.001x (attribute).
These single-run numbers do not establish a meaningful difference. For the
whole-program check-handler comparison, see [RUN_WRAPPERS.md](RUN_WRAPPERS.md).
