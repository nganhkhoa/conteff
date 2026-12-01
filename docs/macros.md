# Macros, expansion, and blame

Conteff's ppx rewrites OCaml surface syntax into ordinary OCaml plus the
`Conteff_lib` runtime. It runs the named-state pass before the contract pass.
The macros are compile-time syntax, not ordinary functions. Enable the ppx for
the relevant compilation unit as described in [running.md](running.md). For
the underlying contract rules, see [contract-rewrite.md](contract-rewrite.md).

To inspect the actual output (generated names and source labels depend on the
file and the rest of its contents):

```sh
dune exec tests/expand/pp.exe -- --impl path/to/file.ml
```

## Surface forms

| Form | Meaning |
|---|---|
| `[%mon c ~pos:p ~neg:n ~loc:j] e` | Monitor `e` with contract `c`; all three labels are optional. |
| `let[@contract c] x = e` | Bind a contracted value; supported at structure and expression level, including `rec`. |
| `[%hijack] e`, `[%hijack policy] e` | Handle checks in `e` with `unchecked` or the given policy. |
| `[%contract_main] e` | Run `e` under the deep check handler (`Contract.run_deep`). |
| `let%contract_main () = e` | Structure-level unit binding whose RHS runs under `Contract.run_deep`. |
| `[%contract_main_state initial] e` | Run `e` with one integer state around a separate deep check handler, returning only its result. |
| `[%%contract_states let a : t = init and ...]` | Declare a group of typed named states and generate its operations and handler. |
| `[%contract_get_a]`, `[%contract_set_a e]` | Get or set the declared named state `a`. |
| `[%contract_main_states] e` | Run `e` with the generated handler and fresh initial values, returning only its result. |

### Contract language

* `pred` is a flat contract: an expression of type `'a -> bool`.
* `custom projection` installs a user-defined projection of type
  `pos:string -> neg:string -> loc:string -> 'a -> 'a`. The projection gets
  the current boundary labels, including swaps in function domains. It is
  responsible for monitoring and blame; it may call `Contract.check`, perform
  state effects, and wrap higher-order values. It composes with other contract
  forms. Its expression is hoisted like a predicate, not its application.
  Like ordinary monitors, it does not install a check or state handler.
* `c1 @-> c2` is a function contract; arrows associate to the right.
* `dep c1 (fun x -> c2)` is a dependent function contract. Its range can
  refer to `x`; the range must be syntactically a single-parameter `fun`.
* `dep_args [(x, c1); (y, c2)] (fun x y -> result_contract)` is
  readable sugar for curried dependent contracts. Each later argument contract
  may refer to earlier names; the result contract may refer to all of them.
  The list must be a nonempty **literal** list of pairs, with distinct,
  unqualified identifier names. The result must be a syntactic `fun` with
  exactly those names, in that order, as unlabelled variable parameters (not
  patterns, optional parameters, or labelled parameters). This is a contract
  on curried arguments, not a single tuple argument.
* `(c1, c2, ...)` monitors a tuple component by component, left to right.
* `box c` and `vector c` monitor `Conteff_lib.Box.t` and
  `Conteff_lib.Vector.t`, respectively, not arbitrary OCaml refs or arrays.

For example, the second argument must exceed the first and the result must
be their sum:

```ocaml
let is_pos x = x > 0
let gt x y = y > x

let[@contract dep_args [(x, is_pos); (y, gt x)]
  (fun x y -> fun result -> result = x + y)] add x y =
  x + y

let () = [%contract_main] (assert (add 1 2 = 3))
```

This expands to `dep is_pos (fun x -> dep (gt x) (fun y ->
fun result -> result = x + y))`. It retains the same checking, blame,
partial-application behavior, and staged evaluation as nested `dep` contracts.
The older `dep` syntax remains available. The shorthand also works in `[%mon]`.
A name is in scope only in later domains and the result, not its own domain:
`[(x, gt x); (y, gt x)]` uses an outer `x` in the first domain and the
argument `x` in the second. A `dep` binder can be a pattern such as
`fun (x, y) -> ...`; `dep_args` binders cannot.

At each curried stage, the current domain predicate is constructed before the
monitored function or partial application at that stage; the next domain is
constructed when the preceding argument is supplied. Each dependent domain
is monitored twice per application, as described below. Thus stateful or
otherwise effectful predicates must account for both checks.

The older type-payload binding syntax remains supported, e.g.
`let[@contract : is_pos -> is_pos] f x = x` and
`let[@contract : is_pos -> above dep] f x = x`, where `above x result`
produces the dependent range predicate. Expression payloads are more general.

At each monitor construction, predicate expressions outside dependent ranges
are hoisted and evaluated once, left to right, before the monitored expression.
A dependent range is hoisted later, under its binder on each call; nested
ranges are staged in the same way. For contracted bindings, a monitor may be
constructed again at each rewritten use (and, for an exported function, on
application), so this is not necessarily once per binding. Function calls,
box operations, and vector operations are checked when used, not merely when
the wrapper is constructed.

## Monitor expansions

The following are actual `pp` output excerpts from one file named
`macro_examples.ml`; fresh numbers are incidental. For example:

```ocaml
let a = [%mon pred ~pos:"k" ~neg:"l" ~loc:"j"] value
```

expands to:

```ocaml
let a =
  let __conteff_pred1 = pred in
  Conteff_lib.Contract.check ~pos:"k" ~loc:"j" __conteff_pred1 value
```

`check` performs the `Check` effect; the monitor does **not** install a
handler. Under the default handler a false predicate raises `Contract.Blame`
at the monitor, and a predicate exception is propagated there. Without a handler
the effect is unhandled (`Effect.Unhandled`).

For `let f = [%mon (yes @-> no) ~pos:"k" ~neg:"l" ~loc:"j"] g`,
`pp` emits:

```ocaml
let f =
  let __conteff_pred2 = yes in
  let __conteff_pred3 = no in
  let __conteff_f4 = g in
  fun __conteff_x5 ->
    Conteff_lib.Contract.check ~pos:"k" ~loc:"j" __conteff_pred3
      (__conteff_f4
         (Conteff_lib.Contract.check ~pos:"l" ~loc:"j" __conteff_pred2
            __conteff_x5))
```

For `let d = [%mon dep yes (fun y -> gt y) ~pos:"k" ~neg:"l" ~loc:"j"] g`:

```ocaml
let d =
  let __conteff_pred6 = yes in
  let __conteff_f7 = g in
  fun __conteff_x8 ->
    let y =
      Conteff_lib.Contract.check ~pos:"l" ~loc:"j" __conteff_pred6
        __conteff_x8 in
    let __conteff_pred9 = gt y in
    Conteff_lib.Contract.check ~pos:"k" ~loc:"j" __conteff_pred9
      (__conteff_f7
         (Conteff_lib.Contract.check ~pos:"l" ~loc:"j" __conteff_pred6
            __conteff_x8))
```

The domain is monitored twice: the range's dependent argument uses labels
`(l, j, j)` and the argument passed to `g` uses `(l, k, j)`. This matters for
higher-order domains; for effectful flat predicates the two checks also mean
the predicate can run twice per function call.

For `let p = [%mon (yes, no) ~pos:"k" ~neg:"l" ~loc:"j"] (1, 2)`:

```ocaml
let p =
  let __conteff_pred10 = yes in
  let __conteff_pred11 = no in
  let (__conteff_v12, __conteff_v13) = (1, 2) in
  let __conteff_r14 =
    Conteff_lib.Contract.check ~pos:"k" ~loc:"j" __conteff_pred10
      __conteff_v12 in
  let __conteff_r15 =
    Conteff_lib.Contract.check ~pos:"k" ~loc:"j" __conteff_pred11
      __conteff_v13 in
  (__conteff_r14, __conteff_r15)
```

For a box or vector, expansion constructs a view over the original object:
reads monitor with `(pos, neg, loc)` and writes monitor with
`(neg, pos, loc)` before updating the underlying object. A vector view also
captures the underlying length. Nested contracts apply recursively to values
read or written; the view is not a copy.

## Blame labels

A default-handler failure raises
`Conteff_lib.Contract.Blame { party; contract }`. The labels are strings;
`party` identifies the responsible party and `contract` identifies the
contract. Explicit monitor labels can themselves be expressions. In
`[%mon c ~pos:k ~neg:l ~loc:j] e`, `k` is the provider, `l` the client, and
`j` the contract. Defaults are `"server"`, `"client"`, and the source
basename plus line (e.g. `"main_state.ml:1"`), respectively. Defaults do not
infer an enclosing definition for an explicit `[%mon]`. Label expressions are
inserted into generated checks rather than bound once; avoid side effects in
them, especially for delayed or repeated checks.

| Failure in a monitor with `(k, l, j)` | Default-handler blame |
|---|---|
| Flat predicate, tuple component, or box/vector read | `party = k; contract = j` |
| Function argument or box/vector write | `party = l; contract = j` |
| Function result | `party = k; contract = j` |
| Higher-order argument's result, supplied by the client | `party = l; contract = j` |
| Bad argument supplied by the server to a higher-order argument | `party = k; contract = j` |
| Dependent range misuses its higher-order dependent argument | `party = j; contract = j` (indy blame) |

These rules recurse: each function-domain or write boundary swaps positive and
negative labels, while `loc` stays fixed. In particular, the dependent case
monitors the range's view of the argument with `j` as its client; it does not
assign all dependent-contract failures to `j`. A predicate raising its own
exception propagates that exception rather than manufacturing blame. Custom
policies can skip checks, report instead of raising, or change the party.

### Labels for contracted bindings

For a binding `x` in module path `M`, the generated monitor has positive and
contract labels `"M.x"`. Each unqualified use in the same compilation unit
passes the path of the enclosing definition as negative label. For example,
`tests/unit/test_let.ml` checks:

| Scenario | `party` | `contract` |
|---|---|---|
| `f` returns a bad result | `Test_let.f` | `Test_let.f` |
| `test_client` calls `f` with a bad argument | `Test_let.test_client` | `Test_let.f` |
| `Server.local_use` calls its local `g` badly | `Test_let.Server.local_use` | `Test_let.Server.g` |
| A qualified `Server.g` use fails its domain | `external` | `Test_let.Server.g` |
| Local flat `n` fails in `local_flat_fail` | `Test_let.local_flat_fail.n` | `Test_let.local_flat_fail.n` |

The root is the capitalized source-file basename without extension; nested
module and definition names extend the path. A first-class unqualified use also
gets the enclosing definition's label. Recursive unqualified calls are
monitored and use the recursive function's own label as client. Qualified uses
go through the exported binding, whose client is `"external"`, even when the
qualified use appears in the same compilation unit. Shadowing by let bindings,
function parameters, match patterns and for-loop variables is respected.

For example, in `macro_examples.ml`, the following:

```ocaml
let[@contract pos @-> pos] id x = x
let client () = id 1
```

produces the following `pp` output (the function export is eta-expanded):

```ocaml
let __conteff_raw_id_17 x = x
let __conteff_mon_id_16 __conteff_neg18 =
  let __conteff_pred19 = pos in
  let __conteff_pred20 = pos in
  let __conteff_f21 = __conteff_raw_id_17 in
  fun __conteff_x22 ->
    Conteff_lib.Contract.check ~pos:"Macro_examples.id"
      ~loc:"Macro_examples.id" __conteff_pred20
      (__conteff_f21
         (Conteff_lib.Contract.check ~pos:__conteff_neg18
            ~loc:"Macro_examples.id" __conteff_pred19 __conteff_x22))
let id __conteff_a23 = __conteff_mon_id_16 "external" __conteff_a23[@@warning
                                                                    "-32"]
let client () = (__conteff_mon_id_16 "Macro_examples.client") 1
```

A top-level flat contracted binding is checked while its exported binding is
initialized, so a suitable handler must cover that initialization. Local
contracted bindings generate raw and monitor bindings in their lexical scope;
there is no exported `external` binding for them.

## Handlers and entry points

From `pp`, `let h = [%hijack] work`, `let m = [%contract_main] work`, and
`let s = [%contract_main_state 0] work` become:

```ocaml
let h =
  Conteff_lib.Contract.with_policy Conteff_lib.Contract.unchecked
    (fun () -> work)
let m = Conteff_lib.Contract.run_deep (fun () -> work)
let s = Conteff_lib.Contract.with_state ~initial:0 (fun () -> work)
```

`let%contract_main () = e` similarly wraps the RHS in `Contract.run_deep`; it
requires one nonrecursive unit binding. `[%contract_main]` takes no payload.
The handler covers the dynamic execution of its body, not later calls to a
function returned by it. The same is true for hijacking: a wrapper created
inside a hijack but called afterwards has its later checks handled outside it.

`[%hijack policy] e` uses `Contract.with_policy policy (fun () -> e)`.
Built-in policies include `unchecked` (skip predicate and return the value),
`enforce`, `delegate` (forward to an outer handler), `warn report`,
`observe callback next`, and `reassign party next`. A custom `Contract.policy`
provides a polymorphic `on_check`; its returned value resumes the check and its
exception is raised at the monitor. Nested handlers determine which policy sees
each check. `enforce` and `warn` run their predicates under a fresh default
handler, so nested checks inside those predicates are enforced rather than passed
back to the same custom policy. Other custom policies choose how to run their
predicates.

## State-aware contracts

### One integer state

`[%contract_main_state initial] e` evaluates the initial integer expression
and runs `e` with `Contract.with_state`. Use `Contract.get_state ()` and
`Contract.set_state n` in the body or predicates. The macro returns the body
result and discards final state; use the runtime
`Contract.with_state_result ~initial (fun () -> e)` or
`Contract.run_state (fun () -> e) initial` when the final `(result, state)`
pair is needed. For example:

```ocaml
open Conteff_lib

let increasing x =
  let previous = Contract.get_state () in
  if x < previous then false
  else (Contract.set_state x; true)

let[@contract increasing @-> Contract.any] double x = x * 2

let () = [%contract_main_state 0] (
  let values = List.map double [1; 2; 4] in
  Printf.printf "last: %d\n" (Contract.get_state ());
  ignore values)
```

Here the state is initialized to `0`, so negative first inputs are rejected.
The handler covers the calls to `double`, not just creation of its wrapper.
`examples/state/increment.ml` provides another runnable example:

```sh
dune exec examples/state/increment.exe
```

These operations require a state handler.

### Multiple named, heterogeneous states

```ocaml
[%%contract_states let a : int = 0 and b : string = ""]
let result = [%contract_main_states]
  (let x = [%contract_get_a] in
   [%contract_set_a (x + 1)];
   [%contract_get_b])
```

The declaration generates typed `Get`/`Set` effects and helper functions for
each name plus one shared shallow state handler. Each entry-point execution evaluates
each initializer once, in declaration order, and starts a fresh state. These
expressions are evaluated **before** the generated handler is installed: they
cannot use this fresh state or rely on it to handle checks. They have ordinary
lexical scope at the declaration, not the entry point. The handler internally
threads a heterogeneous nested tuple and discards final state on normal return;
the macro does not expose a final-state pair. The `pp` output for the result is:

```ocaml
let result =
  __conteff_contract_states_run
    (fun () ->
       let x = __conteff_contract_state_a_get () in
       __conteff_contract_state_a_set (x + 1);
       __conteff_contract_state_b_get ())
```

For a program with `int` and `string` slots, the generated code includes
these pieces (formatting simplified):

```ocaml
type _ Effect.t +=
  | Conteff_contract_state_calls_Get : int Effect.t
  | Conteff_contract_state_calls_Set : int -> unit Effect.t

type _ Effect.t +=
  | Conteff_contract_state_last_argument_Get : string Effect.t
  | Conteff_contract_state_last_argument_Set : string -> unit Effect.t

let __conteff_contract_state_calls_get () =
  Effect.perform Conteff_contract_state_calls_Get
let __conteff_contract_state_calls_set value =
  Effect.perform (Conteff_contract_state_calls_Set value)
```

Its runner initializes both states and uses an answer type containing
`int * (string * unit)`. Its `effc` has one branch for each get and set; it
does not handle `Contract.Check`. Instead, the shallow state handler wraps
`Contract.run_deep thunk`, so state effects from predicates and the resumed
program are threaded together. Inspect the current output or run the source with:

```sh
dune exec tests/expand/pp.exe -- --impl examples/state/multiple.ml
dune exec examples/state/multiple.exe
```

For a contract that rejects inputs below the previous accepted input, run
`dune exec examples/state/increasing.exe`. Its initial state is `None`, so the
first integer is accepted regardless of sign.

Use the declaration before references to its generated operations and entry
point, in their lexical scope. Names must be unique within the declaration;
get has no payload, set takes one expression. The generated runner has a fixed
name, so avoid multiple declaration groups in the same scope. Named operations
without their corresponding generated handler are unhandled effects if no
appropriate outer handler exists.

Both state entry points wrap a separate deep `Check` handler inside the
shallow state handler. Predicates, nested checks, and the resumed continuation
share the state. Predicate updates survive a failed check or predicate exception
when that exception is caught inside the handled body, and subsequent state
operations still work. `contract_main` can be nested inside or outside either
state entry point; a nearer policy handler may instead alter check behavior.
See `tests/unit/test_state.ml` and `tests/unit/test_multi_state.ml`.

## Diagnostics and verification

The ppx rejects an unapplied `[%mon]`, `[%hijack]`, or entry-point extension;
`dep` without a syntactic single-parameter `fun` range; and `[@contract]` on a
non-variable pattern. It also rejects malformed `dep_args` lists, duplicate
names, mismatched result parameters, and incorrect arity. State declarations
require a nonempty nonrecursive group of typed, uniquely named bindings. Missing
state names, unexpected get payloads, missing set expressions, and malformed
entry-point payloads are errors. A nonempty but undeclared state name instead
rewrites to a helper name and normally produces an OCaml unbound-value error. See
`tests/expand/errors.t/run.t` for exact diagnostics and
`tests/expand/compile.t/run.t` for reproducible expansion snapshots. Runtime
blame and higher-order cases are exercised in `tests/unit/test_flat.ml`,
`test_function.ml`, `test_dependent.ml`, `test_tuple.ml`, `test_box.ml`, and
`test_let.ml`.

## Effect contracts on functions

A function binding can specify checks for an effect crossing its dynamic
boundary, using `K1 |> K2` for the outgoing request and incoming response:

```ocaml
type _ Effect.t += Query : int -> int Effect.t
let positive n = n > 0
let nonnegative n = n >= 0
let[@effect_contract Query (positive |> nonnegative)] fetch n =
  Effect.perform (Query n)
```

Here `|>` is contract syntax, not function application. `Query` must be a
unary effect constructor (qualified names are supported); for an operation
without data, define it with a `unit` payload. Each side accepts the contract
language above, including functions, dependent functions, tuples, boxes,
vectors, and custom projections, as well as flat predicates. The annotated
binding must denote a function accepting one unlabelled argument; use a tuple
for multiple arguments. The handler covers that application, not later calls to
a function returned by it. Explicit syntactically multi-argument bindings are
rejected to avoid silently leaving later applications unmonitored.

Each call installs an effect boundary. The request is monitored before the same
operation is re-performed to an outer handler; the response is monitored before
resuming the function. The request's positive party is the annotated binding;
the response's positive party is the use site (or `external` for an exported
function). Both use the binding's qualified name as the contract label. For
flat contracts, a failed request blames the binding and a failed response
blames the use site. `Contract.run` or another `Check` handler must cover each
actual check, in addition to the outer application effect handler. Exceptions
from forwarding or immediate checks are raised at the original perform site;
if the outer handler does not resume, there is no response to monitor. Effects
handled inside the function and unrelated effects are not intercepted.

For example, both the request and response of this operation are callbacks:

```ocaml
type _ Effect.t += Callback : (int -> int) -> (int -> int) Effect.t
let is_pos n = n > 0
let is_even n = n mod 2 = 0
let[@effect_contract Callback ((is_pos @-> is_even) |> (is_pos @-> is_even))]
    use_callback () =
  let reply = Effect.perform (Callback (fun n -> n + 1)) in
  reply 1
```

The outgoing request callback is provided by the binding: a bad callback result
blames the binding, while a bad argument supplied to it blames the use site.
The incoming response callback is provided by the context: a bad result blames
the use site, while a bad argument supplied to it blames the binding. Nested
function domains reverse polarity again; the contract label remains the binding.
These are the usual monitor rules, not special callback checks.

Higher-order monitoring passes a wrapped value across the boundary; checks on
its arguments and results happen when the wrapper is subsequently used, not
necessarily when the effect crosses. In particular, an outer effect handler may
save the request callback or return a callback that escapes. A suitable `Check`
handler must cover those later calls too: the handler dynamically enclosing
each use determines its policy, and may differ from the one around the original
function application. The effect boundary is not captured in the callback: a
request callback invoked by the outer operation handler runs outside that
boundary, whereas a response callback invoked by the resumed function runs
inside it. If either is invoked later, its effects see the handlers at that use.

Attributes can be repeated for distinct effects and combined with `[@contract
...]`. The ordinary function contract wraps the effect boundary, so its domain
and result checks happen outside that boundary. Predicate and projection
expressions outside dependent ranges are constructed when the monitored binding
is used; dependent ranges are constructed when their arguments are supplied.
Flat checks reached while monitoring a value run at each crossing; checks
inside wrappers occur on use as described above. The example
[`query.ml`](../examples/effect-contract/query.ml) contains a complete
executable with an `Identity` effect and an outer handler, showing overlapping
request and response ranges. Callback polarity and handler placement are also
exercised in `tests/unit/test_effect_attribute.ml`.
