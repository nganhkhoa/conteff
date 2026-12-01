(* Explicit dependent contracts must use the dependent value in their ranges,
   even when a contracted binding has the same name. *)
open Helpers

let dep_args_scope () = Conteff_lib.Contract.run (fun () ->
  let[@contract yes] x = 3 in
  let[@contract yes] y = 10 in
  let f =
    [%mon dep_args [(x, gt x); (y, gt (x + y))]
      (fun x y -> gt (x + y))] (fun a b -> a + b + 1)
  in
  check_int 20 (fun () -> f 4 15);
  (* The first domain sees outer x=3, and the second sees the bound x=4
     but outer y=10, before y itself is bound. *)
  check_party "client" (fun () -> f 3 15);
  check_party "client" (fun () -> f 4 14))

let dep_pattern_scope () = Conteff_lib.Contract.run (fun () ->
  let[@contract yes] x = 3 in
  let[@contract yes] y = 10 in
  ignore (x + y);
  let f = [%mon dep yes (fun (x, y) -> gt (x + y))] (fun (a, b) -> a + b + 1) in
  check_int 6 (fun () -> f (2, 3)))

let () =
  Alcotest.run "explicit monitor scope"
    [ ("scope", [case "dep_args" dep_args_scope; case "dep pattern" dep_pattern_scope]) ]
