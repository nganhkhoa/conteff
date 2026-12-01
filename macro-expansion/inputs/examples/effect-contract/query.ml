(* Run from the repository root: dune exec examples/effect-contract/query.exe *)
open Conteff_lib

(* The handler returns the number it receives, unchanged. *)
type _ Effect.t += Identity : int -> int Effect.t

let identity n = Effect.perform (Identity n)

let input_in_range n = 0 <= n && n <= 20
let output_in_range n = 10 <= n && n <= 30

(* Requests must be in [0, 20], responses in [10, 30]. Since the
   handler returns its input, only numbers in [10, 20] satisfy both. *)
let[@effect_contract Identity (input_in_range |> output_in_range)] checked n =
  identity n

let handle_identity body =
  Effect.Deep.try_with body ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Identity n ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
              Effect.Deep.continue k n)
        | _ -> None) }

let scenario n =
  Printf.printf "Input %d\n" n;
  try
    let result = handle_identity (fun () -> checked n) in
    Printf.printf "  result: %d\n" result
  with Contract.Blame { party; contract } ->
    Printf.printf "  blame: %s (%s)\n" party contract

let%contract_main () =
  scenario 5;  (* Input passes, output fails. *)
  scenario 10; (* Both pass: lower boundary of the overlap. *)
  scenario 15; (* Both pass. *)
  scenario 20; (* Both pass: upper boundary of the overlap. *)
  scenario 25  (* Input fails before it reaches the handler. *)
