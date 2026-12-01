open Conteff_lib
type _ Effect.t +=
  | Exchange: (int -> int) -> (int -> int) Effect.t
let positive n = n > 0
let even n = (n mod 2) = 0
let __conteff_raw_checked_2 (request_result, response_argument) =
  let callback _ = request_result in
  let response = Effect.perform (Exchange callback) in
  response response_argument
let __conteff_mon_checked_1 __conteff_neg3 =
  let __conteff_pred4 = positive in
  let __conteff_pred5 = even in
  let __conteff_pred6 = positive in
  let __conteff_pred7 = even in
  let __conteff_intercept8 : type a. a Effect.t -> (unit -> a) option =
    function
    | Exchange __conteff_payload9 ->
        Some
          ((fun () ->
              let __conteff_checked_request10 =
                let __conteff_f12 = __conteff_payload9 in
                fun __conteff_x13 ->
                  Conteff_lib.Contract.check ~pos:"Higher_order.checked"
                    ~loc:"Higher_order.checked" __conteff_pred5
                    (__conteff_f12
                       (Conteff_lib.Contract.check ~pos:__conteff_neg3
                          ~loc:"Higher_order.checked" __conteff_pred4
                          __conteff_x13)) in
              let __conteff_effect_result11 =
                Effect.perform (Exchange __conteff_checked_request10) in
              let __conteff_f14 = __conteff_effect_result11 in
              fun __conteff_x15 ->
                Conteff_lib.Contract.check ~pos:__conteff_neg3
                  ~loc:"Higher_order.checked" __conteff_pred7
                  (__conteff_f14
                     (Conteff_lib.Contract.check ~pos:"Higher_order.checked"
                        ~loc:"Higher_order.checked" __conteff_pred6
                        __conteff_x15))))
    | _ -> None in
  Conteff_lib.Contract.effectful_function
    { Conteff_lib.Contract.intercept = __conteff_intercept8 }
    __conteff_raw_checked_2
let checked __conteff_a16 = __conteff_mon_checked_1 "external" __conteff_a16
  [@@warning "-32"]
let handle_exchange ~request_argument ~response_result thunk =
  Effect.Deep.try_with thunk ()
    {
      effc =
        (fun (type a) (eff : a Effect.t) ->
           match eff with
           | Exchange callback ->
               Some
                 ((fun (k : (a, _) Effect.Deep.continuation) ->
                     let value = callback request_argument in
                     Printf.printf "  handler received callback result: %d\n"
                       value;
                     Effect.Deep.continue k (fun _ -> response_result)))
           | _ -> None)
    }
let scenario title ~request_argument ~request_result ~response_argument
  ~response_result =
  Printf.printf "%s\n" title;
  (try
     let result =
       handle_exchange ~request_argument ~response_result
         (fun () ->
            (__conteff_mon_checked_1 "Higher_order.scenario.result")
              (request_result, response_argument)) in
     Printf.printf "  result: %d\n" result
   with
   | Contract.Blame { party; contract } ->
       Printf.printf "  blame: %s (contract: %s)\n" party contract)
let () =
  Conteff_lib.Contract.run_deep
    (fun () ->
       scenario "All checks pass" ~request_argument:1 ~request_result:2
         ~response_argument:1 ~response_result:4;
       scenario "Request callback: bad argument" ~request_argument:0
         ~request_result:2 ~response_argument:1 ~response_result:4;
       scenario "Request callback: bad result" ~request_argument:1
         ~request_result:3 ~response_argument:1 ~response_result:4;
       scenario "Response callback: bad argument" ~request_argument:1
         ~request_result:2 ~response_argument:0 ~response_result:4;
       scenario "Response callback: bad result" ~request_argument:1
         ~request_result:2 ~response_argument:1 ~response_result:3)
