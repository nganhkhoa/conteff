(* From ../impl: dune exec examples/effect-contract-higher-order/higher_order.exe *)
open Conteff_lib

type _ Effect.t += Exchange : (int -> int) -> (int -> int) Effect.t

let positive n = n > 0
let even n = n mod 2 = 0

(* Both the outgoing callback and incoming callback require positive arguments
   and even results. The request belongs to checked; the response belongs to
   its context (the handler). *)
let[@effect_contract Exchange ((positive @-> even) |> (positive @-> even))]
    checked (request_result, response_argument) =
  let callback _ = request_result in
  let response = Effect.perform (Exchange callback) in
  response response_argument

let handle_exchange ~request_argument ~response_result thunk =
  Effect.Deep.try_with thunk ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Exchange callback ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
              let value = callback request_argument in
              Printf.printf "  handler received callback result: %d\n" value;
              Effect.Deep.continue k (fun _ -> response_result))
        | _ -> None) }

let scenario title ~request_argument ~request_result ~response_argument ~response_result =
  Printf.printf "%s\n" title;
  try
    let result =
      handle_exchange ~request_argument ~response_result (fun () ->
        checked (request_result, response_argument))
    in
    Printf.printf "  result: %d\n" result
  with Contract.Blame { party; contract } ->
    Printf.printf "  blame: %s (contract: %s)\n" party contract

let%contract_main () =
  scenario "All checks pass" ~request_argument:1 ~request_result:2
    ~response_argument:1 ~response_result:4;
  scenario "Request callback: bad argument" ~request_argument:0 ~request_result:2
    ~response_argument:1 ~response_result:4;
  scenario "Request callback: bad result" ~request_argument:1 ~request_result:3
    ~response_argument:1 ~response_result:4;
  scenario "Response callback: bad argument" ~request_argument:1 ~request_result:2
    ~response_argument:0 ~response_result:4;
  scenario "Response callback: bad result" ~request_argument:1 ~request_result:2
    ~response_argument:1 ~response_result:3
