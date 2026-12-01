(* Integration tests for the binding attribute, including the labels inserted
   by the PPX. The handler is deliberately outside the generated boundary. *)
open Conteff_lib
open Helpers

type _ Effect.t += Query : int -> int Effect.t | Second : int -> int Effect.t | Other : string Effect.t
exception Handler_failure
exception Predicate_failure

let query n = Effect.perform (Query n)

let handle ~(query : int -> int) thunk =
  Effect.Deep.try_with thunk ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Query n ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
                match query n with
                | value -> Effect.Deep.continue k value
                | exception e -> Effect.Deep.discontinue k e)
        | Second n ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
                match query n with
                | value -> Effect.Deep.continue k value
                | exception e -> Effect.Deep.discontinue k e)
        | Other ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
                Effect.Deep.continue k "other")
        | _ -> None) }

let[@effect_contract Query (is_pos |> is_even)] top x = query x

let top_pass () =
  let seen = ref [] in
  check_int 4 (fun () ->
      handle ~query:(fun n -> seen := n :: !seen; n + 1) (fun () -> top 3));
  Alcotest.(check (list int)) "request forwarded" [3] !seen

let top_request_blame () =
  let calls = ref 0 in
  check_blame ~party:"Test_effect_attribute.top" ~contract:"Test_effect_attribute.top"
    (fun () -> handle ~query:(fun n -> incr calls; n) (fun () -> top 0));
  Alcotest.(check int) "invalid request not forwarded" 0 !calls

let top_response_blame () =
  let calls = ref 0 in
  check_blame ~party:"Test_effect_attribute.top_response_blame" ~contract:"Test_effect_attribute.top"
    (fun () -> handle ~query:(fun _ -> incr calls; 3) (fun () -> top 1));
  Alcotest.(check int) "handler called once" 1 !calls

let local_binding () =
  let[@effect_contract Query (is_pos |> is_even)] local x = query x in
  check_int 4 (fun () -> handle ~query:(fun n -> n + 1) (fun () -> local 3));
  check_blame ~party:"Test_effect_attribute.local_binding.local"
    ~contract:"Test_effect_attribute.local_binding.local"
    (fun () -> handle ~query:Fun.id (fun () -> local 0));
  check_blame ~party:"Test_effect_attribute.local_binding"
    ~contract:"Test_effect_attribute.local_binding.local"
    (fun () -> handle ~query:Fun.id (fun () -> local 1))

let[@contract is_pos @-> is_even]
    [@effect_contract Query (is_pos |> is_even)] combined x = query (x - 1)

let combined_contracts () =
  check_int 4 (fun () -> handle ~query:(fun n -> n + 2) (fun () -> combined 3));
  check_blame ~party:"Test_effect_attribute.combined_contracts"
    ~contract:"Test_effect_attribute.combined"
    (fun () -> handle ~query:Fun.id (fun () -> combined 0));
  check_blame ~party:"Test_effect_attribute.combined"
    ~contract:"Test_effect_attribute.combined"
    (fun () -> handle ~query:Fun.id (fun () -> combined 1));
  check_blame ~party:"Test_effect_attribute.combined_contracts"
    ~contract:"Test_effect_attribute.combined"
    (fun () -> handle ~query:Fun.id (fun () -> combined 2))

(* The effect result passes its own check but the final result violates the
   ordinary result contract. *)
let[@effect_contract Query (is_pos |> is_even)]
    [@contract is_pos @-> is_even] combined_bad_result x = query x + 1

let combined_result_blame () =
  check_blame ~party:"Test_effect_attribute.combined_bad_result"
    ~contract:"Test_effect_attribute.combined_bad_result"
    (fun () -> handle ~query:(fun n -> n + 1) (fun () -> combined_bad_result 1))

let[@effect_contract Query (is_pos |> yes)] rec recursive n =
  if n = 0 then query 0 else
    let value = query n in
    value + recursive (n - 1)

let recursive_calls () =
  let seen = ref [] in
  check_blame ~party:"Test_effect_attribute.recursive" ~contract:"Test_effect_attribute.recursive"
    (fun () -> handle ~query:(fun n -> seen := n :: !seen; n) (fun () -> recursive 2));
  Alcotest.(check (list int)) "recursive requests before failure" [2; 1] (List.rev !seen)

let nested_boundaries () =
  let events = ref [] in
  let record label n = events := label :: !events; n > 0 in
  let[@effect_contract Query (record "outer request" |> record "outer response")] outer f = f () in
  let[@effect_contract Query (record "inner request" |> record "inner response")] inner x = query x in
  let result = Contract.run (fun () ->
      handle ~query:(fun n -> events := "handler" :: !events; n + 1)
        (fun () -> outer (fun () -> inner 1))) in
  Alcotest.(check int) "result" 2 result;
  Alcotest.(check (list string)) "boundary order"
    ["inner request"; "outer request"; "handler"; "outer response"; "inner response"]
    (List.rev !events)

let repeated_effects () =
  let events = ref [] in
  let request n = events := ("request", n) :: !events; n > 0 in
  let response n = events := ("response", n) :: !events; n > 0 in
  let[@effect_contract Query (request |> response)] twice () =
    let a = query 1 in
    let b = query 2 in
    a + b
  in
  check_int 6 (fun () -> handle ~query:(fun n -> events := ("handler", n) :: !events; n * 2) twice);
  Alcotest.(check (list (pair string int))) "each effect checked"
    [("request", 1); ("handler", 1); ("response", 2);
     ("request", 2); ("handler", 2); ("response", 4)] (List.rev !events)

let multiple_attributes () =
  let[@effect_contract Query (is_pos |> is_even)]
      [@effect_contract Second (is_even |> is_pos)] f (first, n) =
    if first then query n else Effect.perform (Second n)
  in
  let run first n response =
    handle ~query:(fun _ -> response) (fun () -> f (first, n))
  in
  check_int 4 (fun () -> run true 1 4);
  check_int 3 (fun () -> run false 2 3);
  check_blame ~party:"Test_effect_attribute.multiple_attributes.f"
    ~contract:"Test_effect_attribute.multiple_attributes.f"
    (fun () -> run false 1 3);
  check_blame ~party:"Test_effect_attribute.multiple_attributes.run"
    ~contract:"Test_effect_attribute.multiple_attributes.f"
    (fun () -> run false 2 0);
  check_blame ~party:"Test_effect_attribute.multiple_attributes.run"
    ~contract:"Test_effect_attribute.multiple_attributes.f"
    (fun () -> run true 1 3)

let unmentioned_effect_forwarded () =
  let[@effect_contract Query (is_pos |> is_even)] both () =
    let other = Effect.perform Other in
    (other, query 1)
  in
  let result = Contract.run (fun () -> handle ~query:(fun n -> n + 1) both) in
  Alcotest.(check (pair string int)) "unmentioned and mentioned effects" ("other", 2) result

module Ops = struct
  type _ Effect.t += Lookup : int -> int Effect.t
end

let qualified_operation () =
  let[@effect_contract Ops.Lookup (is_pos |> is_even)] f x = Effect.perform (Ops.Lookup x) in
  let result = Contract.run (fun () ->
      Effect.Deep.try_with (fun () -> f 1) ()
        { effc = (fun (type a) (e : a Effect.t) -> match e with
            | Ops.Lookup n -> Some (fun (k : (a, _) Effect.Deep.continuation) -> Effect.Deep.continue k (n + 1))
            | _ -> None) }) in
  Alcotest.(check int) "qualified operation" 2 result

let handler_exception () =
  let[@effect_contract Query (is_pos |> is_even)] f () =
    let first = try query 1 with Handler_failure -> 10 in
    first + query 3
  in
  check_int 14 (fun () -> handle ~query:(fun n -> if n = 1 then raise Handler_failure else n + 1) f)

let predicate_exception () =
  let request n = if n = 1 then raise Predicate_failure else true in
  let[@effect_contract Query (request |> yes)] f () =
    let first = try query 1 with Predicate_failure -> 10 in
    first + query 2
  in
  check_int 12 (fun () -> handle ~query:Fun.id f)

let caught_blame () =
  let[@effect_contract Query (is_pos |> yes)] f () =
    let first = try query 0 with
      | Contract.Blame {party = "Test_effect_attribute.caught_blame.f"; contract = "Test_effect_attribute.caught_blame.f"} -> 10
    in first + query 2
  in
  check_int 12 (fun () -> handle ~query:Fun.id f)

(* Predicate expressions construct predicates at each use of the protected
   binding. The resulting wrapper may be applied repeatedly without rebuilding
   the predicates; checks themselves run once per operation. *)
let predicate_evaluation () =
  let constructions = ref 0 and checks = ref 0 in
  let make () = incr constructions; fun n -> incr checks; n > 0 in
  let[@effect_contract Query (make () |> make ())] f x = query x in
  Alcotest.(check int) "no eager construction" 0 !constructions;
  let saved = f in
  Alcotest.(check int) "one construction per predicate" 2 !constructions;
  Alcotest.(check int) "no eager checks" 0 !checks;
  check_int 3 (fun () -> handle ~query:Fun.id (fun () -> saved 1 + saved 2));
  Alcotest.(check int) "wrapper reused" 2 !constructions;
  Alcotest.(check int) "two checks per effect" 4 !checks

(* Both sides of this operation carry functions. The handler invokes the
   request callback before resuming; the protected body invokes the response
   callback after resumption. *)
type _ Effect.t +=
  | Callback : (int -> int) -> (int -> int) Effect.t
  | Higher_callback : ((int -> int) -> int) -> ((int -> int) -> int) Effect.t

let handle_callback (handler : (int -> int) -> (int -> int)) thunk =
  Effect.Deep.try_with thunk ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Callback request ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
                let response = handler request in
                Effect.Deep.continue k response)
        | _ -> None) }

let handle_higher_callback
    (handler : ((int -> int) -> int) -> ((int -> int) -> int)) thunk =
  Effect.Deep.try_with thunk ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Higher_callback request ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
                let response = handler request in
                Effect.Deep.continue k response)
        | _ -> None) }

let callback_contracts () =
  let request_calls = ref 0 and response_calls = ref 0 in
  let[@effect_contract Callback ((is_pos @-> is_even) |> (is_pos @-> is_even))]
      f (request_result, response_arg) =
    let response = Effect.perform (Callback (fun _ -> incr request_calls; request_result)) in
    response response_arg
  in
  let run request_arg request_result response_arg response_result =
    handle_callback
      (fun request ->
        ignore (request request_arg);
        fun _ -> incr response_calls; response_result)
      (fun () -> f (request_result, response_arg))
  in
  let provider = "Test_effect_attribute.callback_contracts.f" in
  let context = "Test_effect_attribute.callback_contracts.run" in
  check_int 4 (fun () -> run 1 2 3 4);
  Alcotest.(check (pair int int)) "both callbacks invoked" (1, 1)
    (!request_calls, !response_calls);
  request_calls := 0; response_calls := 0;
  check_blame ~party:context ~contract:provider (fun () -> run 0 2 3 4);
  Alcotest.(check (pair int int)) "bad request callback argument blocked" (0, 0)
    (!request_calls, !response_calls);
  check_blame ~party:provider ~contract:provider (fun () -> run 1 3 3 4);
  Alcotest.(check (pair int int)) "bad request callback result blocked" (1, 0)
    (!request_calls, !response_calls);
  request_calls := 0;
  check_blame ~party:provider ~contract:provider (fun () -> run 1 2 0 4);
  Alcotest.(check (pair int int)) "bad response callback argument blocked" (1, 0)
    (!request_calls, !response_calls);
  request_calls := 0;
  check_blame ~party:context ~contract:provider (fun () -> run 1 2 3 3);
  Alcotest.(check (pair int int)) "bad response callback result checked" (1, 1)
    (!request_calls, !response_calls)

(* The domain is itself a function: each nested domain reverses blame once
   more. Exercise both the inner domain and range on each side of the effect. *)
let higher_order_callback_blame () =
  let[@effect_contract Higher_callback
      (((is_pos @-> is_even) @-> is_pos) |> ((is_pos @-> is_even) @-> is_pos))]
      f (request_arg, response_result) =
    let response = Effect.perform (Higher_callback (fun g -> g request_arg)) in
    response (fun _ -> response_result)
  in
  let run request_arg request_result response_arg response_result =
    handle_higher_callback
      (fun request ->
        ignore (request (fun _ -> request_result));
        fun g -> g response_arg)
      (fun () -> f (request_arg, response_result))
  in
  let provider = "Test_effect_attribute.higher_order_callback_blame.f" in
  let context = "Test_effect_attribute.higher_order_callback_blame.run" in
  check_int 2 (fun () -> run 1 2 1 2);
  check_blame ~party:provider ~contract:provider (fun () -> run 0 2 1 2);
  check_blame ~party:context ~contract:provider (fun () -> run 1 3 1 2);
  check_blame ~party:context ~contract:provider (fun () -> run 1 2 0 2);
  check_blame ~party:provider ~contract:provider (fun () -> run 1 2 1 3)

(* The handler invokes the request callback outside the protected boundary;
   the response callback is invoked after resumption, inside that boundary.
   Their Query effects must therefore see different sets of handlers. *)
let callback_handler_boundaries () =
  let events = ref [] in
  let record event = events := event :: !events in
  let check_request n = record ("check request", n); true in
  let check_response n = record ("check response", n); true in
  let[@effect_contract Callback ((is_pos @-> is_even) |> (is_pos @-> is_even))]
      [@effect_contract Query (check_request |> check_response)] f () =
    let response = Effect.perform (Callback (fun n -> query n + 1)) in
    response 2
  in
  let result = Contract.run (fun () ->
      handle ~query:(fun n -> record ("query handler", n); n) (fun () ->
        handle_callback
          (fun request ->
            record ("callback handler", 0);
            ignore (request 1);
            fun n -> query n)
          f))
  in
  Alcotest.(check int) "response callback result" 2 result;
  Alcotest.(check (list (pair string int))) "dynamic handler boundaries"
    [("callback handler", 0); ("query handler", 1);
     ("check request", 2); ("query handler", 2); ("check response", 2)]
    (List.rev !events)

let () =
  Alcotest.run "effect attribute"
    ["attribute", [
       case "top-level pass" top_pass;
       case "request blame" top_request_blame;
       case "response blame" top_response_blame;
       case "local binding" local_binding;
       case "combined contracts" combined_contracts;
       case "ordinary result blame" combined_result_blame;
       case "recursive calls" recursive_calls;
       case "nested boundaries" nested_boundaries;
       case "repeated effects" repeated_effects;
       case "multiple attributes" multiple_attributes;
       case "unmentioned effect" unmentioned_effect_forwarded;
       case "qualified operation" qualified_operation;
       case "handler exception" handler_exception;
       case "predicate exception" predicate_exception;
       case "caught blame" caught_blame;
       case "predicate evaluation" predicate_evaluation;
       case "callback contracts" callback_contracts;
       case "higher-order callback blame" higher_order_callback_blame;
       case "callback handler boundaries" callback_handler_boundaries;
     ]]
