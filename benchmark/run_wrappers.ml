(* Compare whole-program Check handlers on exactly the same PPX-generated
   contract monitors. No effect-contract boundaries are involved. *)
open Conteff_lib

let outer_calls = ref 0
let inner_calls = ref 0
let reset () = outer_calls := 0; inner_calls := 0
let flat_pred x = incr outer_calls; x > 0
let inner_pred x = incr inner_calls; x > 0

(* The inner attributed value is checked while the outer predicate runs. *)
let nested_pred x =
  incr outer_calls;
  let[@contract inner_pred] checked = x in
  checked > 0

let flat_step x =
  let[@contract flat_pred] checked = x in
  checked

let nested_step x =
  let[@contract nested_pred] checked = x in
  checked

let workload step checks () =
  let sum = ref 0 in
  for _ = 1 to checks do sum := !sum + step 1 done;
  !sum

let require condition message = if not condition then failwith message
let runners = ["shallow", Contract.run; "deep", Contract.run_deep]
let counts () = (!outer_calls, !inner_calls)

let validate () =
  List.iter (fun (name, run) ->
      List.iter (fun checks ->
          List.iter (fun (shape, step, expected) ->
              reset ();
              require (run (workload step checks) = checks) (name ^ ": " ^ shape ^ " result");
              require (counts () = expected) (name ^ ": " ^ shape ^ " counts"))
            ["flat", flat_step, (checks, 0); "nested", nested_step, (checks, checks)])
        [0; 1; 10; 50; 100];
      reset ();
      let flat_blame =
        match run (fun () -> flat_step 0) with
        | _ -> failwith (name ^ ": expected flat blame")
        | exception Contract.Blame b -> b in
      require (counts () = (1, 0)) (name ^ ": flat failure counts");
      reset ();
      let nested_blame =
        match run (fun () -> nested_step 0) with
        | _ -> failwith (name ^ ": expected nested blame")
        | exception Contract.Blame b -> b in
      require (counts () = (1, 1)) (name ^ ": nested failure counts");
      require (flat_blame.contract <> nested_blame.contract) (name ^ ": expected inner blame");
      reset ();
      let continued = run (fun () ->
          let first = flat_step 1 in
          let caught = try ignore (nested_step 0); 10 with Contract.Blame _ -> 0 in
          first + caught + nested_step 1) in
      require (continued = 2 && counts () = (3, 2)) (name ^ ": caught blame and continuation")) runners;
  (* Identical use sites should report identical blame under both handlers. *)
  List.iter (fun step ->
      let blame run = match run (fun () -> step 0) with
        | _ -> failwith "expected blame"
        | exception Contract.Blame b -> b in
      require (blame Contract.run = blame Contract.run_deep) "handler blame mismatch")
    [flat_step; nested_step];
  print_endline "Validation passed: results, predicate counts, flat/inner blame, catch and continuation, matching blame labels."

let positive_arg i default =
  if Array.length Sys.argv <= i then default
  else match int_of_string_opt Sys.argv.(i) with
    | Some n when n > 0 -> n
    | _ -> Printf.eprintf "arguments must be positive integers\n%!"; exit 2

let () =
  let scopes = positive_arg 1 2000 in
  let samples = positive_arg 2 7 in
  if Array.length Sys.argv > 3 || scopes > 1000000 || samples > 101 then
    (Printf.eprintf "usage: %s [scopes/sample<=1000000] [samples<=101]\n%!" Sys.argv.(0); exit 2);
  validate ();
  Printf.printf "OCaml %s; scopes/sample=%d; samples=%d\n%!" Sys.ocaml_version scopes samples;
  List.iter (fun (shape, step, per_iteration) ->
      List.iter (fun checks ->
          let measure run =
            reset (); ignore (run (workload step checks));
            let times = Array.init samples (fun _ ->
                Gc.full_major (); reset ();
                let start = Unix.gettimeofday () in
                for _ = 1 to scopes do ignore (run (workload step checks)) done;
                let elapsed = Unix.gettimeofday () -. start in
                require (counts () = (scopes * checks, scopes * checks * (per_iteration - 1)))
                  "timed predicate counts";
                elapsed) in
            Array.sort Float.compare times;
            if samples mod 2 = 1 then times.(samples / 2)
            else (times.(samples / 2 - 1) +. times.(samples / 2)) /. 2. in
          let shallow = measure Contract.run in
          let deep = measure Contract.run_deep in
          let ns t = t *. 1e9 /. float_of_int scopes /. float_of_int (checks * per_iteration) in
          Printf.printf "%-6s %3d %9.6f %9.6f %9.1f %9.1f %7.3f\n%!"
            shape checks shallow deep (ns shallow) (ns deep) (deep /. shallow))
        [1; 10; 50; 100])
    ["flat", flat_step, 1; "nested", nested_step, 2]
