(* The whole-program deep check handler uses the same Check and Blame as run. *)
open Conteff_lib
open Helpers

exception Predicate_failure
exception Body_failure
type _ Effect.t += Other : int Effect.t

let chk ?(pos = "provider") ?(loc = "outer/c") pred value =
  Contract.check ~pos ~loc pred value

let nested_checks () =
  let events = ref [] in
  let result = Contract.run_deep (fun () ->
      chk (fun x ->
          events := "outer" :: !events;
          chk ~pos:"inner" ~loc:"inner/c" (fun n ->
              events := "inner" :: !events;
              chk ~pos:"deep" (fun n -> n > 0) n > 0) x > 0) 7) in
  Alcotest.(check int) "value" 7 result;
  Alcotest.(check (list string)) "predicates once" ["outer"; "inner"] (List.rev !events);
  Alcotest.check_raises "nested blame labels"
    (Contract.Blame { party = "inner"; contract = "inner/c" })
    (fun () -> ignore (Contract.run_deep (fun () ->
        chk (fun x -> chk ~pos:"inner" ~loc:"inner/c" (fun _ -> false) x > 0) 1)))

let repeated_and_catchable () =
  let seen = ref [] in
  let result = Contract.run_deep (fun () ->
      let a = chk (fun x -> seen := x :: !seen; true) 1 in
      let b = try chk ~pos:"bad" ~loc:"bad/c" (fun x -> seen := x :: !seen; false) 2
        with Contract.Blame { party = "bad"; contract = "bad/c" } -> 10 in
      let c = try chk (fun x -> seen := x :: !seen; raise Predicate_failure) 3
        with Predicate_failure -> 20 in
      let d = chk (fun x -> seen := x :: !seen; true) 4 in
      a + b + c + d) in
  Alcotest.(check int) "resumes after exceptions" 35 result;
  Alcotest.(check (list int)) "every check once" [1; 2; 3; 4] (List.rev !seen)

let predicate_catches_nested_blame () =
  let result = Contract.run_deep (fun () ->
      chk (fun x ->
          (try ignore (chk ~pos:"nested" (fun _ -> false) x); false
           with Contract.Blame { party = "nested"; _ } -> true)) 42) in
  Alcotest.(check int) "caught inside predicate" 42 result

let exceptions_and_other_effects () =
  Alcotest.check_raises "body exception after resume" Body_failure (fun () ->
      Contract.run_deep (fun () -> ignore (chk (fun _ -> true) 1); raise Body_failure));
  Alcotest.check_raises "unhandled effect passes through" (Effect.Unhandled Other) (fun () ->
      ignore (Contract.run_deep (fun () -> Effect.perform Other)));
  let value = Effect.Deep.try_with (fun () ->
      Contract.run_deep (fun () -> chk (fun x -> Effect.perform Other = x) 9)) ()
      { effc = (fun (type a) (eff : a Effect.t) -> match eff with
          | Other -> Some (fun (k : (a, _) Effect.Deep.continuation) -> Effect.Deep.continue k 9)
          | _ -> None) } in
  Alcotest.(check int) "other effect in predicate forwarded" 9 value

let policy_scoping () =
  let v = Contract.run_deep (fun () ->
      Contract.with_policy Contract.unchecked (fun () -> chk (fun _ -> false) 3)) in
  Alcotest.(check int) "inner policy handles check" 3 v;
  Alcotest.check_raises "deep handler beats outer policy"
    (Contract.Blame { party = "provider"; contract = "outer/c" })
    (fun () -> ignore (Contract.with_policy Contract.unchecked (fun () ->
        Contract.run_deep (fun () -> chk (fun _ -> false) 3))))

(* Exercise both public forms, not just [run_deep] directly. *)
let%contract_main () =
  let calls = ref 0 in
  let value = chk (fun x ->
      incr calls;
      chk ~pos:"inner" (fun y -> incr calls; y > 0) x = x) 5 in
  Alcotest.(check int) "structure contract_main value" 5 value;
  Alcotest.(check int) "structure nested predicates" 2 !calls

let macro_boundary () =
  let calls = ref [] in
  let result = [%contract_main]
    (let a = chk (fun x -> calls := x :: !calls; true) 1 in
     let b = try chk ~pos:"bad" ~loc:"macro" (fun x ->
         calls := x :: !calls; false) 2
       with Contract.Blame { party = "bad"; contract = "macro" } -> 10 in
     let c = chk (fun x ->
         try ignore (chk ~pos:"inner" (fun _ -> false) x); false
         with Contract.Blame { party = "inner"; _ } -> true) 3 in
     a + b + c) in
  Alcotest.(check int) "macro resumes after caught failure" 14 result;
  Alcotest.(check (list int)) "macro predicates run once" [1; 2] (List.rev !calls)


let () =
  Alcotest.run "deep run"
    ["checks", [case "nested checks" nested_checks;
                 case "repeated and catchable" repeated_and_catchable;
                 case "predicate catches nested blame" predicate_catches_nested_blame;
                 case "exceptions and other effects" exceptions_and_other_effects;
                 case "policy scoping" policy_scoping];
     "macro", [case "nested and caught checks" macro_boundary]]
