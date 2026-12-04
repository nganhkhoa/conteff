(* Stateful capability building block, corresponding to the Non_reentrant Redex
   example in rewrite/redex/capabilities.

   OCaml 5 and the Conteff PPX are required. The state
   handler surrounds applications as well as the checks they trigger. The
   macro returns only the body result, so tests read the final state inside it.

   All state and instrumentation must be trusted/private. Untrusted state
   operations, bypassing a wrapper/checkpoint, or a custom policy intercepting
   Check can defeat these protocols. This example uses one shared busy flag per
   execution, not per object or invocation. None is a security theorem. *)
open Conteff_lib

let expect_blame expected_party expected_contract thunk =
  match thunk () with
  | _ -> failwith "expected contract blame"
  | exception Contract.Blame { party; contract } ->
      assert (party = expected_party);
      assert (contract = expected_contract)

[%%contract_states
let busy : bool = false]

let run thunk =
  [%contract_main_states]
    (let result = thunk () in
     (result, [%contract_get_busy]))

module Non_reentrant = struct
  let enter _ =
    if not [%contract_get_busy] then ([%contract_set_busy true]; true)
    else false

  (* The result predicate runs after a normal return. It ignores the returned
     value, clears the busy bit, and accepts the result. *)
  let leave _result =
    [%contract_set_busy false];
    true

  (* Entry instrumentation and the range check must both be used. Clearing
     happens on normal return only, not on blame, exceptions, or divergence. *)
  let[@contract enter @-> leave] f callback =
    callback 1

  let test () =
    assert (run (fun () -> f (fun x -> x + 2)) = (3, false));
    assert (run (fun () -> f Fun.id + f (fun x -> x + 1)) = (3, false));
    assert (run (fun () ->
        expect_blame "Non_reentrant.Non_reentrant.test" "Non_reentrant.Non_reentrant.f"
          (fun () -> f (fun _ -> f Fun.id))) = ((), true));
    assert (run (fun () ->
        [%contract_set_busy true];
        expect_blame "Non_reentrant.Non_reentrant.test" "Non_reentrant.Non_reentrant.f" (fun () -> f Fun.id)) = ((), true))
end


let () =
  Non_reentrant.test ();
  print_endline "Non_reentrant stateful capability example passed."
