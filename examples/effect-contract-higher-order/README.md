# Higher-order effect contract example

`higher_order.ml` demonstrates an effect whose request and response are both
functions. Each has a contract requiring a positive argument and an even result.
The five scenarios exercise success and all four callback blame directions.

From the `../impl` repository root, generate and run the macro-expanded code:

```sh
dune exec tests/expand/pp.exe -- --impl \
  examples/effect-contract-higher-order/higher_order.ml \
  > examples/effect-contract-higher-order/higher_order_expanded.ml
dune exec examples/effect-contract-higher-order/higher_order_expanded.exe
```

The expanded executable is compiled directly, without PPX preprocessing. To
compare it with the original source, run:

```sh
dune exec examples/effect-contract-higher-order/higher_order.exe
```

The labels come from the original input filename and enclosing binding, so the
expanded executable reports `Higher_order` labels as well. The expected output
is in `output.txt`.
