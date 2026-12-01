(* Exercise the deep boundary against the same observable contract as the
   shallow boundary.  In particular, forwarding executes outside the monitor,
   but every resumed continuation is monitored again. *)
open Conteff_lib
open Helpers

type _ Effect.t += Query : int -> int Effect.t | Other : string Effect.t
exception Handler_failure
exception Predicate_failure
exception Body_failure

let query n = Effect.perform (Query n)

let monitor ?(request : int -> bool = fun _ -> true)
    ?(response : int -> bool = fun _ -> true) () : Contract.effect_contract =
  let intercept : type a. a Effect.t -> (unit -> a) option = function
    | Query n -> Some (fun () ->
        Contract.forward_effect ~pos:"provider" ~neg:"handler" ~loc:"query/c"
          ~request ~response query n)
    | _ -> None
  in
  { intercept }

let handle (f : int -> int) thunk =
  Effect.Deep.try_with thunk ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Query n -> Some (fun (k : (a, _) Effect.Deep.continuation) ->
            match f n with
            | v -> Effect.Deep.continue k v
            | exception e -> Effect.Deep.discontinue k e)
        | Other -> Some (fun (k : (a, _) Effect.Deep.continuation) ->
            Effect.Deep.continue k "outside")
        | _ -> None) }

let standard_run thunk = Contract.run (fun () -> handle (fun n -> n + 1) thunk)

let repeated_and_unselected () =
  let requests = ref [] and responses = ref [] in
  let c = monitor ~request:(fun n -> requests := n :: !requests; true)
      ~response:(fun n -> responses := n :: !responses; true) () in
  let result = standard_run (fun () ->
      Contract.with_deep_effect_contract c (fun () ->
          let a = query 1 in
          let s = Effect.perform Other in
          let b = query 2 in
          (a, s, b))) in
  Alcotest.(check (triple int string int)) "results" (2, "outside", 3) result;
  Alcotest.(check (list int)) "requests" [1; 2] (List.rev !requests);
  Alcotest.(check (list int)) "responses" [2; 3] (List.rev !responses)

let request_and_response_blame () =
  let calls = ref 0 in
  let run c = Contract.run (fun () -> handle (fun n -> incr calls; n)
      (fun () -> Contract.with_deep_effect_contract c (fun () -> query 1))) in
  check_blame ~party:"provider" ~contract:"query/c"
    (fun () -> run (monitor ~request:(fun _ -> false) ()));
  Alcotest.(check int) "invalid request not forwarded" 0 !calls;
  check_blame ~party:"handler" ~contract:"query/c"
    (fun () -> run (monitor ~response:(fun _ -> false) ()));
  Alcotest.(check int) "invalid response forwarded once" 1 !calls

let caught_exceptions_and_reinstallation () =
  let calls = ref [] in
  let c = monitor
      ~request:(fun n -> if n = 1 then raise Predicate_failure else n <> 2)
      ~response:(fun n -> n <> 4) () in
  let result = Contract.run (fun () ->
      handle (fun n -> calls := n :: !calls; if n = 5 then raise Handler_failure else n)
        (fun () -> Contract.with_deep_effect_contract c (fun () ->
            let a = try query 1 with Predicate_failure -> 10 in
            let b = try query 2 with Contract.Blame { party = "provider"; _ } -> 20 in
            let c = try query 4 with Contract.Blame { party = "handler"; _ } -> 40 in
            let d = try query 5 with Handler_failure -> 50 in
            a + b + c + d + query 6))) in
  Alcotest.(check int) "all exceptions delivered at perform" 126 result;
  Alcotest.(check (list int)) "still monitored after exceptions" [4; 5; 6] (List.rev !calls)

let escaping_exceptions () =
  let c = monitor () in
  Alcotest.check_raises "body exception" Body_failure (fun () ->
      Contract.with_deep_effect_contract c (fun () -> raise Body_failure));
  Alcotest.check_raises "exception after resume is not re-injected" Body_failure (fun () ->
      standard_run (fun () -> Contract.with_deep_effect_contract c (fun () ->
          ignore (query 1); raise Body_failure)));
  Alcotest.check_raises "forwarding exception escapes" Handler_failure (fun () ->
      ignore (Contract.run (fun () -> handle (fun _ -> raise Handler_failure) (fun () ->
          Contract.with_deep_effect_contract c (fun () -> query 1)))))

let nested_boundaries () =
  let events = ref [] in
  let record s n = events := s :: !events; n > 0 in
  let inner = monitor ~request:(record "inner request") ~response:(record "inner response") () in
  let outer = monitor ~request:(record "outer request") ~response:(record "outer response") () in
  let result = Contract.run (fun () -> handle (fun n -> events := "handler" :: !events; n + 1)
      (fun () -> Contract.with_deep_effect_contract outer (fun () ->
          Contract.with_deep_effect_contract inner (fun () -> query 1)))) in
  Alcotest.(check int) "result" 2 result;
  Alcotest.(check (list string)) "cross boundaries"
    ["inner request"; "outer request"; "handler"; "outer response"; "inner response"]
    (List.rev !events)

let wrapper_per_application () =
  let events = ref [] in
  let c = monitor ~request:(fun n -> events := n :: !events; true) () in
  let f = Contract.deep_effectful_function c (fun n -> let a = query n in let b = query (n + 1) in a + b) in
  Alcotest.(check (list int)) "no work at wrapping" [] !events;
  let result = standard_run (fun () -> let a = f 1 in let b = f 3 in a + b) in
  Alcotest.(check int) "two applications" 14 result;
  Alcotest.(check (list int)) "each invocation monitored" [1; 2; 3; 4] (List.rev !events)

let policy_and_unhandled () =
  let c = monitor ~request:(fun _ -> false) () in
  let result = Contract.with_policy Contract.unchecked (fun () ->
      handle Fun.id (fun () -> Contract.with_deep_effect_contract c (fun () -> query 9))) in
  Alcotest.(check int) "normal check policies apply" 9 result;
  Alcotest.check_raises "unhandled effect propagates" (Effect.Unhandled Other) (fun () ->
      ignore (Contract.with_deep_effect_contract c (fun () -> Effect.perform Other)))

let () =
  Alcotest.run "deep effect contract"
    ["monitor", [case "repeated and unselected" repeated_and_unselected;
                 case "request and response blame" request_and_response_blame;
                 case "catch and reinstall" caught_exceptions_and_reinstallation;
                 case "escaping exceptions" escaping_exceptions;
                 case "nested boundaries" nested_boundaries;
                 case "function applications" wrapper_per_application;
                 case "policy and unhandled effect" policy_and_unhandled]]
