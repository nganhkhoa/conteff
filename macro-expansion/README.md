# Macro expansion snapshots

This folder contains source snapshots and the generated OCaml produced by the
`conteff` PPX. It is intentionally checked in for inspection.

- `inputs/` contains copies of test and example sources.
- `expanded/` contains output from `tests/expand/pp.exe -- --impl FILE`.

Regenerate from the repository root:

```sh
rm -rf macro-expansion/expanded
mkdir -p macro-expansion/expanded
for f in tests/unit/*.ml examples/*/*.ml; do
  case "$f" in examples/*/output/*) continue;; esac
  out="macro-expansion/expanded/${f%.ml}.expanded.ml"
  mkdir -p "$(dirname "$out")"
  dune exec tests/expand/pp.exe -- --impl "$f" > "$out"
done
```

The `let%contract_main () = expression` extension expands to `Contract.run (fun () -> expression)`.
`[%contract_main_state initial] expression`
expands to `Contract.with_state ~initial (fun () -> expression)`, handling state
and checks together and discarding the final state.
