(* A tuple whose first component is a monitored function. *)
open Conteff_lib
open Helpers

let tuple_with_function () =
  let is_pos n = n >= 0 in
  let is_neg n = n < 0 in
  let any = Contract.any in
  let f, v = [%mon (any @-> is_pos, is_neg)] ((fun () -> 1), -1) in
  let result = f () in
  Alcotest.(check int) "function result" 1 result;
  Alcotest.(check int) "second component" (-1) v

let%contract_main () =
  Alcotest.run "tuple function example"
    [ ("tuple", [case "function and negative value" tuple_with_function]) ]
