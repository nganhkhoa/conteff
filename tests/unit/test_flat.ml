(* [%mon] with flat contracts: C-Mon-Flat *)

open Conteff_lib
open Helpers

let pass () = check_int 0 (fun () -> [%mon is_zero ~pos:"k" ~neg:"l" ~loc:"j"] 0)

let fail () =
  check_blame ~party:"k" ~contract:"j" (fun () -> [%mon is_zero ~pos:"k" ~neg:"l" ~loc:"j"] 1)

let in_context () = check_int 4 (fun () -> [%mon yes] 2 + 2)

let in_context_fail () = check_party "k" (fun () -> [%mon no ~pos:"k"] 2 + 2)

let default_labels () =
  let b = blamed (fun () -> [%mon no] 1) in
  Alcotest.(check string) "party" "server" b.party;
  Alcotest.(check bool) "contract location" true
    (String.starts_with ~prefix:"test_flat.ml:" b.contract)

let closure_predicate () =
  check_int 11 (fun () -> [%mon gt 10] 11);
  check_party "k" (fun () -> [%mon gt 10 ~pos:"k"] 10)

let predicate_after_value () =
  let log = ref [] in
  let note s = log := s :: !log in
  ignore (Contract.run (fun () -> [%mon (note "pred"; is_pos)] (note "value"; 1)));
  Alcotest.(check (list string)) "order" [ "value"; "pred" ] (List.rev !log)


let lazy_predicate_handlers () =
  let count = ref 0 in
  let make () = incr count; fun x -> x > 0 in
  let value = Contract.with_policy Contract.unchecked (fun () -> [%mon make ()] 1) in
  Alcotest.(check int) "unchecked value" 1 value;
  Alcotest.(check int) "unchecked skips construction" 0 !count;
  (match [%mon make ()] 1 with
   | _ -> Alcotest.fail "expected unhandled Check"
   | exception Effect.Unhandled (Contract.Check _) -> ());
  Alcotest.(check int) "unhandled skips construction" 0 !count;
  check_int 1 (fun () -> [%mon make ()] 1);
  Alcotest.(check int) "enforced once" 1 !count

let lazy_predicate_per_check () =
  let constructions = ref 0 and calls = ref 0 in
  let make () = incr constructions; fun x -> incr calls; x > 0 in
  let f = [%mon make () @-> make ()] Fun.id in
  Alcotest.(check int) "wrapper does not construct predicates" 0 !constructions;
  check_int 1 (fun () -> f 1);
  check_int 2 (fun () -> f 2);
  Alcotest.(check int) "constructed per check" 4 !constructions;
  Alcotest.(check int) "called per check" 4 !calls

let lazy_predicate_nested_check () =
  let make () =
    ignore ([%mon no ~pos:"inside-construction"] 1);
    yes in
  check_party "inside-construction" (fun () ->
      Contract.with_policy (Contract.warn ignore) (fun () -> [%mon make ()] 1));
  check_party "inside-construction" (fun () ->
      Contract.run_deep (fun () -> [%mon make ()] 1))

let lazy_predicate_exception () =
  let make () : int -> bool = failwith "predicate construction" in
  let result = Contract.run (fun () ->
      try [%mon make ()] 1 with Failure _ -> 7) in
  Alcotest.(check int) "exception raised at monitor" 7 result

let nested_inner_fails () =
  check_party "inner" (fun () -> [%mon gt 0 ~pos:"outer"] ([%mon lt 10 ~pos:"inner"] 20))

let nested_outer_fails () =
  check_party "outer" (fun () -> [%mon gt 100 ~pos:"outer"] ([%mon lt 10 ~pos:"inner"] 5))

let other_types () =
  Alcotest.(check string) "string" "abc"
    (Contract.run (fun () -> [%mon fun s -> String.length s > 2] "abc"));
  check_bool true (fun () -> [%mon fun b -> b] true)

let label_expressions () =
  let who = "dynamic" and where = "here" in
  check_blame ~party:"dynamic" ~contract:"here" (fun () -> [%mon no ~pos:who ~loc:where] 1)

let contract_in_predicate () =
  let p x = [%mon no ~pos:"pred-body"] x > 0 in
  check_party "pred-body" (fun () -> [%mon p ~pos:"k"] 1)

let no_handler_installed () =
  match [%mon is_pos] 3 with
  | _ -> Alcotest.fail "expected unhandled Check"
  | exception Effect.Unhandled (Contract.Check _) -> ()

let () =
  Alcotest.run "flat"
    [ ( "flat",
        [ case "pass" pass;
          case "fail" fail;
          case "in context" in_context;
          case "in context fail" in_context_fail;
          case "default labels" default_labels;
          case "closure predicate" closure_predicate;
          case "predicate after value" predicate_after_value;
          case "lazy predicate handlers" lazy_predicate_handlers;
          case "lazy predicate per check" lazy_predicate_per_check;
          case "lazy predicate exception" lazy_predicate_exception;
          case "lazy predicate nested check" lazy_predicate_nested_check;
          case "nested inner fails" nested_inner_fails;
          case "nested outer fails" nested_outer_fails;
          case "other types" other_types;
          case "label expressions" label_expressions;
          case "contract in predicate" contract_in_predicate;
          case "no handler installed" no_handler_installed ] ) ]
