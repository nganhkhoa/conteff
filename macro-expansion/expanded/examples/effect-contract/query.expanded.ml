open Conteff_lib
type _ Effect.t +=
  | Identity: int -> int Effect.t
let identity n = Effect.perform (Identity n)
let input_in_range n = (0 <= n) && (n <= 20)
let output_in_range n = (10 <= n) && (n <= 30)
let __conteff_raw_checked_2 n = identity n
let __conteff_mon_checked_1 __conteff_neg3 =
  let __conteff_pred4 = input_in_range in
  let __conteff_pred5 = output_in_range in
  let __conteff_intercept6 : type a. a Effect.t -> (unit -> a) option =
    function
    | Identity __conteff_payload7 ->
        Some
          ((fun () ->
              let __conteff_checked_request8 =
                Conteff_lib.Contract.check ~pos:"Query.checked"
                  ~loc:"Query.checked" __conteff_pred4 __conteff_payload7 in
              let __conteff_effect_result9 =
                Effect.perform (Identity __conteff_checked_request8) in
              Conteff_lib.Contract.check ~pos:__conteff_neg3
                ~loc:"Query.checked" __conteff_pred5 __conteff_effect_result9))
    | _ -> None in
  Conteff_lib.Contract.effectful_function
    { Conteff_lib.Contract.intercept = __conteff_intercept6 }
    __conteff_raw_checked_2
let checked __conteff_a10 = __conteff_mon_checked_1 "external" __conteff_a10
  [@@warning "-32"]
let handle_identity body =
  Effect.Deep.try_with body ()
    {
      effc =
        (fun (type a) (eff : a Effect.t) ->
           match eff with
           | Identity n ->
               Some
                 ((fun (k : (a, _) Effect.Deep.continuation) ->
                     Effect.Deep.continue k n))
           | _ -> None)
    }
let scenario n =
  Printf.printf "Input %d\n" n;
  (try
     let result =
       handle_identity
         (fun () -> (__conteff_mon_checked_1 "Query.scenario.result") n) in
     Printf.printf "  result: %d\n" result
   with
   | Contract.Blame { party; contract } ->
       Printf.printf "  blame: %s (%s)\n" party contract)
let () =
  Conteff_lib.Contract.run_deep
    (fun () -> scenario 5; scenario 10; scenario 15; scenario 20; scenario 25)
