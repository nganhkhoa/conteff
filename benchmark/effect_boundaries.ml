(* Compare the runtime boundaries on identical work. The attributed function is
   deliberately real PPX input, rather than a hand-written imitation. *)
open Conteff_lib

type _ Effect.t += Query : int -> int Effect.t | Other : int Effect.t
let query n = Effect.perform (Query n)

(* Count checks in both the validation and timed runs. This costs time, but
   keeps the work identical and confirms that neither boundary skips checks. *)
let attr_requests = ref 0
let attr_responses = ref 0
let outer_requests = ref 0
let outer_responses = ref 0
let handled = ref 0
let attr_request n = incr attr_requests; n > 0
let attr_response n = incr attr_responses; n > 0
let outer_request n = incr outer_requests; n > 0
let outer_response n = incr outer_responses; n > 0

let rec loop n acc =
  if n = 0 then acc else loop (n - 1) (acc + query n)
let raw n = loop n 0
let[@effect_contract Query (attr_request |> attr_response)] attributed n =
  loop n 0

let boundary : Contract.effect_contract =
  let intercept : type a. a Effect.t -> (unit -> a) option = function
    | Query n ->
        Some (fun () ->
            Contract.forward_effect ~pos:"producer" ~neg:"handler" ~loc:"benchmark"
              ~request:outer_request ~response:outer_response query n)
    | _ -> None
  in
  { intercept }

let shallow f x = Contract.effectful_function boundary f x
let deep f x = Contract.deep_effectful_function boundary f x

(* Wrapping the *same attributed function* adds a second, variable boundary;
   this isolates deep vs shallow while retaining real PPX-generated work. *)
let cases =
  [ ("raw", raw, 0, 0);
    ("attribute", attributed, 1, 0);
    ("raw + shallow", shallow raw, 0, 1);
    ("raw + deep", deep raw, 0, 1);
    ("attribute + shallow", shallow attributed, 1, 1);
    ("attribute + deep", deep attributed, 1, 1) ]

let handle ?(answer : int -> int = Fun.id) thunk =
  Effect.Deep.try_with thunk ()
    { effc = (fun (type a) (eff : a Effect.t) ->
        match eff with
        | Query n -> Some (fun (k : (a, _) Effect.Deep.continuation) ->
            incr handled; Effect.Deep.continue k (answer n))
        | Other -> Some (fun (k : (a, _) Effect.Deep.continuation) ->
            Effect.Deep.continue k 17)
        | _ -> None) }

let reset () =
  List.iter (fun r -> r := 0)
    [attr_requests; attr_responses; outer_requests; outer_responses; handled]
let counts () =
  (!attr_requests, !attr_responses, !outer_requests, !outer_responses, !handled)
let require condition message = if not condition then failwith message
let run ?(answer = Fun.id) f n =
  Contract.run (fun () -> handle ~answer (fun () -> f n))

let validate () =
  List.iter (fun (name, f, a, b) ->
      reset ();
      let result = run f 7 in
      require (result = 28) (name ^ ": incorrect result");
      require (counts () = (7*a, 7*a, 7*b, 7*b, 7))
        (name ^ ": incorrect check or handler counts");
      reset ();
      require (run f 0 = 0 && counts () = (0, 0, 0, 0, 0))
        (name ^ ": zero-effects case")) cases;
  (* Each test runs through the same attributed body under both outer variants.
     A bad request never reaches the outside handler; a bad response does. *)
  List.iter (fun (name, wrap) ->
      let invalid_request () =
        let[@effect_contract Query (attr_request |> attr_response)] f n = query n in
        wrap f 0 in
      let invalid_response () = wrap attributed 1 in
      let expect_blame thunk =
        match thunk () with
        | _ -> failwith (name ^ ": expected blame")
        | exception Contract.Blame _ -> () in
      reset ();
      expect_blame (fun () -> Contract.run (fun () -> handle invalid_request));
      require (counts () = (1, 0, 0, 0, 0)) (name ^ ": bad request counts");
      reset ();
      expect_blame (fun () -> Contract.run (fun () -> handle ~answer:(fun _ -> 0) invalid_response));
      require (counts () = (1, 0, 1, 1, 1)) (name ^ ": bad response counts");
      reset ();
      let pass_other () =
        let[@effect_contract Query (attr_request |> attr_response)] f n =
          Effect.perform Other + query n in
        wrap f 1 in
      let value = Contract.run (fun () -> handle pass_other) in
      require (value = 18 && counts () = (1, 1, 1, 1, 1))
        (name ^ ": unrelated effect forwarding"))
    ["shallow", shallow; "deep", deep];
  print_endline "Validation passed: results, repeated checks, zero effects, request/response blame and unrelated effect forwarding."

let positive_arg i default =
  if Array.length Sys.argv <= i then default
  else match int_of_string_opt Sys.argv.(i) with
    | Some n when n > 0 -> n
    | _ -> Printf.eprintf "arguments must be positive integers\n%!"; exit 2

let () =
  let effects = positive_arg 1 100 in
  let iterations = positive_arg 2 1000 in
  let samples = positive_arg 3 7 in
  if Array.length Sys.argv > 4 || effects > 100000 || iterations > 10000000 || samples > 101 then
    (Printf.eprintf "usage: %s [effects<=100000] [iterations<=10000000] [samples<=101]\n%!" Sys.argv.(0); exit 2);
  validate ();
  Printf.printf "OCaml %s; effects/call=%d iterations/sample=%d samples=%d\n%!"
    Sys.ocaml_version effects iterations samples;
  let measure f =
    let start = Unix.gettimeofday () in
    for _ = 1 to iterations do ignore (run f effects) done;
    Unix.gettimeofday () -. start in
  let results = List.map (fun (name, f, _, _) ->
      reset (); ignore (run f effects); (* warm-up *)
      let times = Array.init samples (fun _ -> Gc.full_major (); reset (); measure f) in
      Array.sort Float.compare times;
      let median = if samples mod 2 = 1 then times.(samples / 2)
        else (times.(samples/2 - 1) +. times.(samples/2)) /. 2. in
      Printf.printf "%-20s %9.6f s/sample  %10.1f ns/effect\n%!" name median
        (median *. 1e9 /. float_of_int iterations /. float_of_int effects);
      (name, median)) cases in
  let ratio numerator denominator =
    List.assoc numerator results /. List.assoc denominator results in
  Printf.printf "deep/shallow: raw %.3fx; attribute %.3fx\n%!"
    (ratio "raw + deep" "raw + shallow")
    (ratio "attribute + deep" "attribute + shallow")
