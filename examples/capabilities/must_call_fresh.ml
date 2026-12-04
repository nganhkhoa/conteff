(* A must-call obligation scoped to each program invocation. State and
   instrumentation must be trusted; a forged write can defeat the check. *)
open Conteff_lib

let expect_blame thunk =
  match thunk () with
  | _ -> failwith "expected contract blame"
  | exception Contract.Blame { party; contract } ->
      assert (party = "Must_call_fresh.checked_program");
      assert (contract = "Must_call_fresh.checked_program")

[%%contract_states
let has_called : bool = false]

let record_call _ =
  [%contract_set_has_called true];
  true

(* No reset is needed: the state handler is installed anew for each call. *)
let called _ = [%contract_get_has_called]

let[@contract record_call @-> Contract.any] callback x = x + 1
let[@contract Contract.any @-> called] checked_program body = body callback

let program body =
  [%contract_main_states] (checked_program body)

let () =
  expect_blame (fun () -> program (fun _ -> 7));
  assert (program (fun cb -> cb 4) = 5);
  assert (program (fun cb -> cb 1 + cb 2) = 5);
  (* A successful or aborted invocation must not satisfy the next one. *)
  expect_blame (fun () -> program (fun _ -> 7));
  (try
     ignore (program (fun cb -> ignore (cb 1); raise Exit));
     failwith "expected exception"
   with Exit -> ());
  expect_blame (fun () -> program (fun _ -> 7));
  (* Nested invocations have independent obligations in both directions. *)
  expect_blame (fun () ->
    program (fun cb -> ignore (cb 0); program (fun _ -> 7)));
  expect_blame (fun () ->
    program (fun _ -> program (fun cb -> cb 0)));
  assert (program (fun cb -> ignore (cb 0); program (fun inner -> inner 4)) = 5);
  print_endline "Must_call fresh state capability example passed."
