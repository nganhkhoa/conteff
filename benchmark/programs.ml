(* The workloads are deliberately self-contained.  [bad] corrupts one input,
   so the same PPX monitor is exercised on both successful and failing runs. *)
let nonnegative x = x >= 0
let positive x = x > 0

(* Invoice lines: validate quantities and prices, apply a monitored pricing
   function, then aggregate a total. *)
let invoice_reference n =
  let total = ref 0 in
  for i = 0 to n - 1 do
    let price = 10 + i mod 90 and quantity = 1 + i mod 5 in
    let subtotal = price * quantity in
    total := !total + subtotal - subtotal / 10
  done;
  !total

let invoice n bad =
  let price_line =
    [%mon (nonnegative @-> nonnegative) ~pos:"pricing" ~neg:"invoice" ~loc:"invoice/discount"]
      (fun subtotal -> subtotal - subtotal / 10) in
  let total = ref 0 in
  for i = 0 to n - 1 do
    let price = if bad && i = n / 2 then -1 else 10 + i mod 90 in
    let price = [%mon nonnegative ~pos:"input" ~loc:"invoice/price"] price in
    let quantity = [%mon positive ~pos:"input" ~loc:"invoice/quantity"] (1 + i mod 5) in
    total := !total + price_line (price * quantity)
  done;
  !total

(* A simple stock ledger: each operation receives stock then dispatches some of
   it.  The balance check protects the running invariant at every step. *)
let ledger_reference n =
  let stock = ref 100 and shipped = ref 0 in
  for i = 0 to n - 1 do
    let received = 1 + i mod 7 and sent = i mod 5 in
    stock := !stock + received - sent;
    shipped := !shipped + sent
  done;
  !stock + !shipped

let ledger n bad =
  let stock = ref 100 and shipped = ref 0 in
  for i = 0 to n - 1 do
    let received = if bad && i = n / 2 then -1 else 1 + i mod 7 in
    let received = [%mon nonnegative ~pos:"input" ~loc:"ledger/received"] received in
    let sent = [%mon nonnegative ~pos:"input" ~loc:"ledger/sent"] (i mod 5) in
    stock := [%mon nonnegative ~pos:"ledger" ~loc:"ledger/balance"] (!stock + received - sent);
    shipped := !shipped + sent
  done;
  !stock + !shipped

(* A balanced tree of measurements: construction and recursive traversal are
   part of the program, not precomputed outside the timed handler scope. *)
type tree = Empty | Node of int * tree * tree

let make_tree n bad =
  let rec build start count =
    if count = 0 then Empty else
      let left = count / 2 in
      let index = start + left in
      let value = if bad && index = n / 2 then -1 else 1 + index mod 100 in
      Node (value, build start left, build (index + 1) (count - left - 1))
  in build 0 n

let tree_reference n =
  let rec sum = function Empty -> 0 | Node (v, l, r) -> v + sum l + sum r in
  sum (make_tree n false)

let tree n bad =
  let rec sum = function
    | Empty -> 0
    | Node (v, l, r) ->
        let v = [%mon positive ~pos:"input" ~loc:"tree/value"] v in
        let subtotal = v + sum l + sum r in
        [%mon nonnegative ~pos:"tree" ~loc:"tree/subtotal"] subtotal
  in sum (make_tree n bad)

type workload = {
  name : string;
  run : int -> bool -> int;
  reference : int -> int;
  failure_party : string;
  failure_contract : string;
}

let all = [
  { name = "invoice"; run = invoice; reference = invoice_reference;
    failure_party = "input"; failure_contract = "invoice/price" };
  { name = "ledger"; run = ledger; reference = ledger_reference;
    failure_party = "input"; failure_contract = "ledger/received" };
  { name = "tree"; run = tree; reference = tree_reference;
    failure_party = "input"; failure_contract = "tree/value" };
]
