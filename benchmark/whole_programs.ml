open Conteff_lib

(* Both entry points call precisely the same PPX-instrumented workload. *)
let shallow f = Contract.run f
let deep f = [%contract_main] (f ())
let require condition message = if not condition then failwith message

let validate size =
  List.iter (fun (w : Programs.workload) ->
      List.iter (fun n ->
          let expected = w.reference n in
          let a = shallow (fun () -> w.run n false) in
          let b = deep (fun () -> w.run n false) in
          require (a = expected && b = expected)
            (Printf.sprintf "%s size %d: output mismatch (reference=%d shallow=%d deep=%d)"
               w.name n expected a b)) [0; 1; 7; size];
      let failure run =
        match run (fun () -> w.run (max 1 size) true) with
        | _ -> failwith (w.name ^ ": expected blame")
        | exception Contract.Blame b -> b in
      let a = failure shallow and b = failure deep in
      require (a = b) (w.name ^ ": handler blame mismatch");
      require (a.party = w.failure_party && a.contract = w.failure_contract)
        (Printf.sprintf "%s: unexpected blame %s / %s" w.name a.party a.contract)) Programs.all;
  print_endline "Validation passed: reference outputs and matching expected blame for all workloads."

let arg i default =
  if Array.length Sys.argv <= i then default else
    match int_of_string_opt Sys.argv.(i) with
    | Some n when n > 0 -> n
    | _ -> Printf.eprintf "arguments must be positive integers\n%!"; exit 2

let median a =
  Array.sort Float.compare a;
  let n = Array.length a in
  if n mod 2 = 1 then a.(n / 2)
  else (a.(n / 2 - 1) +. a.(n / 2)) /. 2.

let () =
  let size = arg 1 100 and iterations = arg 2 100 and samples = arg 3 5 in
  if Array.length Sys.argv > 4 || size > 10000 || iterations > 100000 || samples > 101 then
    (Printf.eprintf "usage: %s [size<=10000] [runs/sample<=100000] [samples<=101]\n%!" Sys.argv.(0); exit 2);
  validate size;
  Printf.printf "OCaml %s; size=%d; runs/sample=%d; samples=%d\n" Sys.ocaml_version size iterations samples;
  Printf.printf "%-10s %12s %12s %14s %14s %12s\n%!"
    "workload" "shallow s" "deep s" "shallow us/run" "deep us/run" "deep/shallow";
  List.iter (fun (w : Programs.workload) ->
      let measure run =
        ignore (run (fun () -> w.run size false));
        Array.init samples (fun _ ->
            Gc.full_major ();
            let start = Unix.gettimeofday () in
            for _ = 1 to iterations do ignore (run (fun () -> w.run size false)) done;
            Unix.gettimeofday () -. start) |> median in
      let a = measure shallow and b = measure deep in
      let ratio = if a <= 0. then "n/a" else Printf.sprintf "%.3f" (b /. a) in
      Printf.printf "%-10s %12.6f %12.6f %14.2f %14.2f %12s\n%!"
        w.name a b (a *. 1e6 /. float_of_int iterations)
        (b *. 1e6 /. float_of_int iterations) ratio) Programs.all
