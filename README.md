# CONtract To EFFects

This project tries to implement software contracts using effects and effect handlers. OCaml has support for effects, but not contracts, which is an ideal choice for implementation.

## Installation and use

The implementation requires **OCaml 5** (for effect handlers), Dune 3.20 or
later, and opam. For example, create an OCaml 5.3 switch and install the
package from the `main` branch:

```sh
opam switch create conteff 5.3.0
eval "$(opam env)"
opam pin add conteff 'git+https://github.com/nganhkhoa/conteff.git#main'
```

Opam installs Dune, `ppxlib`, and the other declared dependencies. The CESK
examples are not installed as part of the package; building those examples
separately also requires `sexplib` and `ppx_deriving`.

In an application, set `(lang dune 3.20)` in `dune-project` and enable the
PPX and runtime in `dune`:

```dune
(executable
 (name main)
 (preprocess (pps conteff))
 (libraries conteff.lib))
```

For example, `main.ml` can install a handler around a flat check:

```ocaml
let positive x = x > 0

let main () =
  let[@contract positive] value = 5 in
  Printf.printf "%d\n" value

let%contract_main () = main ()
```

Run `dune exec ./main.exe`. It prints `5`; replacing `5` with `-1` raises a
`Conteff_lib.Contract.Blame` exception. For contract syntax and handler
configuration, see [docs/contract-rewrite.md](docs/contract-rewrite.md).
If the application publishes an opam package, declare `conteff` among its
package dependencies.

## Build and test

```sh
$ dune build lib src
$ dune test tests/unit tests/expand

# show what the ppx produces for a file
$ dune exec tests/expand/pp.exe -- --impl tests/unit/test_let.ml
```

`tests/unit` holds the Alcotest suites. `tests/expand` holds cram tests of the ppx output
for each compile rule. Runnable programs are under `examples/`; the previous implementation
is kept under `legacy/` and is not built.

### Handler-placement example

`examples/wrap/input.ml` contrasts a handler around creation of a protected function with
a handler around its application. Its generated PPX code and runtime output are checked in:

- `examples/wrap/output/expanded.ml`
- `examples/wrap/output/run.txt`

Regenerate them with:

```sh
$ dune exec tests/expand/pp.exe -- --impl examples/wrap/input.ml \
    > examples/wrap/output/expanded.ml
$ dune exec examples/wrap/input.exe > examples/wrap/output/run.txt
```

### ECDH Example

```sh
$ dune build examples/ecdh

# some unit tests
$ dune exec examples/ecdh/test_add_points.exe
$ dune exec examples/ecdh/test_scalar_mult.exe
$ dune exec examples/ecdh/test_ecdh_protocol.exe

# working server/client ECDH key exchange
$ dune exec examples/ecdh/server.exe
$ dune exec examples/ecdh/client.exe
```

Useful parameters for `server` and `client` to test:

- `--malicious` will send malform point bytes
- `--curve curvename` will change curve point generated

Using these params, point decode will crash, the contract should catch.

### Check handlers and contract-controlled state

`Conteff_lib.Contract.run` uses a shallow check handler; `Contract.run_deep`
uses a deep check handler for the same `Contract` effects and blame exception.
The `[%contract_main]` and `let%contract_main` forms use `run_deep`. The separate
`Conteff_lib.Contract_deep` runtime has distinct effects and blame exceptions;
PPX-generated monitors use `Contract`.

Stateful predicates use `Contract.get_state ()` and `Contract.set_state n`.
Install the state handler around **function applications**, not
only around construction of the contracted function:

```ocaml
let increasing_input input =
  let previous = Contract.get_state () in
  if input < previous then false
  else (Contract.set_state input; true)

let[@contract increasing_input @-> Contract.any] f x = x + 100

let result = [%contract_main_state 0] (
  let a = f 2 in
  let b = f 5 in
  (a, b))
```

`[%contract_main_state initial]` expands to `with_state`
and discards final state; `with_state_result` returns `(result, state)`.
The initial integer is an explicit prior input for an input-history contract.
The shallow state handler wraps a separate `Contract.run_deep` check handler;
state is passed through handler answers rather than a mutable reference.
Nested checks in predicates share the state, and their updates reach both the
enclosing predicate and the resumed program. `contract_main` and the state
entry points can be nested in either order. A nearer policy handler can change
which checks are enforced or whether their predicates run. State operations
without a state handler are unhandled effects.

A false predicate injects `Blame` at the monitor with the predicate's final
state. If the predicate itself raises an exception, it is also injected at the
monitor. The outer state handler covers predicate evaluation and the resumed
program, so state updates before either failure remain visible
to code that catches the exception. State is not rolled back.

Run the state tests and the increment example:

```sh
dune exec tests/unit/test_state.exe
dune exec examples/state/increment.exe
# Results: (11, 21)
# Calls: 2
```

The increment example's function returns `x + 1`; its always-true domain
predicate also increments the state exactly once per call. The codomain is
unrestricted, avoiding an extra counter update for the result check.

### Multiple named contract states

An optional whole-file pass supports independently typed state slots with a
shallow state handler wrapping a separate deep check handler:

```ocaml
[%%contract_states
  let calls : int = 0
  and last : string = ""]

let count name =
  [%contract_set_calls ([%contract_get_calls] + 1)];
  [%contract_set_last name];
  true

let[@contract count @-> Contract.any] greet name = "Hello " ^ name

let () = [%contract_main_states] (
  ignore (greet "Ada");
  Printf.printf "%d: %s\n" [%contract_get_calls] [%contract_get_last])
```

Use an OCaml structure extension and underscore names: hyphens in the proposed
extension names are parsed as subtraction by OCaml. Each slot requires an
explicit type. Declare the slots before their uses, once per module; the pass
operates on one compilation unit and does not discover states across files.
Initializers run once per invocation, in declaration order, and the handler
returns the body result (discarding the final states). Read final values inside
the body when needed. State operations outside the generated handler are
unhandled. The existing `[%contract_main_state initial]` remains available for
single integer state.

For a full reference to the macro syntax, expansions, state handlers, and blame
labels, see [docs/macros.md](docs/macros.md).

## CESK machines

See [the proxy-aware CESK README](examples/cesk-proxy/README.md) for usage and tests.

### Effect contracts on function calls

An effect contract can be attached directly to a single-argument function:

```ocaml
let[@effect_contract Query (positive |> nonnegative)] fetch n = query n
```

The operation's request is checked by `positive` on its way out, and its
response by `nonnegative` on its way back in. Either side can instead use a
structured contract, including a higher-order callback contract; checks inside
the resulting wrappers occur when those values are used. See the complete
runnable [identity-effect example](examples/effect-contract/query.ml) and the
[macro documentation](docs/macros.md#effect-contracts-on-functions) for callback
polarity, dynamic handler placement, blame, and current limitations.

The runtime also offers an **open** effect boundary. Define a typed interceptor
for each operation to monitor, and wrap a function with `effectful_function`:

```ocaml
open Conteff_lib

type _ Effect.t += Query : int -> int Effect.t
let query n = Effect.perform (Query n)

let query_contract : Contract.effect_contract =
  let intercept : type a. a Effect.t -> (unit -> a) option = function
    | Query n ->
        Some (fun () ->
          Contract.forward_effect ~pos:"function" ~neg:"handler" ~loc:"query"
            ~request:(fun n -> n > 0) ~response:(fun n -> n >= 0)
            query n)
    | _ -> None
  in
  { intercept }

let fetch n = query n
let checked_fetch = Contract.effectful_function query_contract fetch
(* Run checked_fetch under both Contract.run and an outside Query handler. *)
```

Each call installs a fresh handler around the function body. A matching request
is checked before the operation is performed again outside that handler; its
response is checked before the function resumes. A failed request blames `pos`,
a failed response blames `neg`, and both use `loc`. As with other flat
contracts, checks require a `Contract.run` or other `Check` handler and obey
its policy. Exceptions from forwarding and checking are raised at the original
perform site. If the outside handler never resumes, there is no response to
check. Effects handled inside the function never cross the boundary, and
unmatched effects pass through unchanged. Nested boundaries check in crossing
order. The interceptor runs outside its own boundary; effects produced by its
checks can therefore reach outer handlers.

This open interceptor is a typed runtime API, distinct from the
`[@effect_contract ...]` syntax above. The `forward_effect` helper checks flat
request and response predicates; custom interceptors can implement other
policies. The attribute supports structured contracts by generating monitors
and a typed interceptor. OCaml's open effect GADT requires matching and
reconstructing specific effect constructors rather than automatically
inspecting all payloads.
