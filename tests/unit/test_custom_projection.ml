open Conteff_lib
open Helpers

let projection ~pos ~neg:_ ~loc value =
  Contract.check ~pos ~loc (fun n -> n > 0) value

let labels_and_composition () =
  check_blame ~party:"caller" ~contract:"boundary" (fun () ->
    let f = [%mon (custom projection @-> Contract.any)
      ~pos:"provider" ~neg:"caller" ~loc:"boundary"] Fun.id in
    f 0);
  check_blame ~party:"provider" ~contract:"boundary" (fun () ->
    let f = [%mon (Contract.any @-> custom projection)
      ~pos:"provider" ~neg:"caller" ~loc:"boundary"] (fun _ -> 0) in
    f 1);
  check_int 3 (fun () ->
    let a, b = [%mon (custom projection, custom projection)] (1, 2) in
    a + b)

let evaluation_and_dependency () =
  let constructions = ref 0 in
  let make () = incr constructions; projection in
  let f = [%mon (custom (make ()) @-> Contract.any)] Fun.id in
  assert (!constructions = 1);
  Contract.run (fun () -> assert (f 1 = 1); assert (f 2 = 2));
  assert (!constructions = 1);
  let f = [%mon (dep Contract.any (fun n -> custom (fun ~pos ~neg:_ ~loc v ->
    Contract.check ~pos ~loc (fun x -> x > n) v)))
    ~pos:"provider" ~neg:"caller" ~loc:"dependent"] Fun.id in
  check_blame ~party:"provider" ~contract:"dependent" (fun () -> f 2)

let contracted_binding () =
  let[@contract custom projection] x = 3 in
  check_int 3 (fun () -> x)

let () = Alcotest.run "custom projection"
  ["projection", [case "labels and composition" labels_and_composition;
                   case "evaluation and dependency" evaluation_and_dependency;
                   case "binding" contracted_binding]]
