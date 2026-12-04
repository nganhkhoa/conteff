(* Compiling (mon k l j κ e), following the `compile` judgment of
   redex/compiler.rkt. Labels: pos = k (the party providing the value),
   neg = l (its context), cl = j (the contract location).

   Flat contracts become a [Check] perform (C-Mon-Flat) and nothing else: no
   handler is installed here. Function contracts are padded with wrapper
   lambdas that re-monitor the argument with swapped labels and the result
   (C-Mon-Func, C-Mon-Dep). Tuples are split (C-Mon-Tuple). The handler for
   [Check] lives outside, so the context decides what a check means. *)

open Ppxlib
open Ast_builder.Default

let counter = ref 0

let gensym hint =
  incr counter;
  Printf.sprintf "__conteff_%s%d" hint !counter

let runtime ~loc m name =
  pexp_ident ~loc { txt = Ldot (Ldot (Lident "Conteff_lib", m), name); loc }

let evar ~loc x = pexp_ident ~loc { txt = Lident x; loc }

let pvar ~loc x = ppat_var ~loc { txt = x; loc }

let let_ ~loc pat rhs body =
  pexp_let ~loc Nonrecursive [ value_binding ~loc ~pat ~expr:rhs ] body

let fun_ ~loc x body = pexp_fun ~loc Nolabel None (pvar ~loc x) body

let app ~loc f args = pexp_apply ~loc f (List.map (fun a -> (Nolabel, a)) args)

(* Bind predicate closures before the monitored expression to preserve lexical
   scope, but evaluate each predicate expression only when a handler calls it.
   Custom projections remain eagerly constructed. Dependent range closures
   are bound later, under their binder. *)
let rec hoist (c : Syntax.t) : (string * expression) list * Syntax.t =
  match c with
  | Flat ({ pexp_desc = Pexp_extension ({ txt; _ },
        PStr [{ pstr_desc = Pstr_eval (projection, _); _ }]); _ } as e)
      when String.equal txt Syntax.custom_marker ->
      let x = gensym "projection" in
      ([ (x, projection) ], Syntax.custom ~loc:e.pexp_loc (evar ~loc:e.pexp_loc x))
  | Flat e ->
      let x = gensym "pred" in
      let arg = gensym "value" in
      let pred = fun_ ~loc:e.pexp_loc arg (app ~loc:e.pexp_loc e [ evar ~loc:e.pexp_loc arg ]) in
      ([ (x, pred) ], Flat (evar ~loc:e.pexp_loc x))
  | Fun (a, b) ->
      let ba, a = hoist a in
      let bb, b = hoist b in
      (ba @ bb, Fun (a, b))
  | Dep (a, p, b) ->
      let ba, a = hoist a in
      (ba, Dep (a, p, b))
  | Tuple cs ->
      let bs, cs = List.split (List.map hoist cs) in
      (List.concat bs, Tuple cs)
  | Box c ->
      let b, c = hoist c in
      (b, Box c)
  | Vector c ->
      let b, c = hoist c in
      (b, Vector c)

let bind_all ~loc binds body =
  List.fold_right (fun (x, e) acc -> let_ ~loc (pvar ~loc x) e acc) binds body

let rec mon ~loc ~pos ~neg ~cl (c : Syntax.t) (e : expression) : expression =
  match c with
  | Flat { pexp_desc = Pexp_extension ({ txt; _ },
        PStr [{ pstr_desc = Pstr_eval (projection, _); _ }]); _ }
      when String.equal txt Syntax.custom_marker ->
      pexp_apply ~loc projection
        [ (Labelled "pos", pos); (Labelled "neg", neg); (Labelled "loc", cl); (Nolabel, e) ]
  (* C-Mon-Flat: (perform 𝒞) (pred, e) *)
  | Flat pred ->
      pexp_apply ~loc (runtime ~loc "Contract" "check")
        [ (Labelled "pos", pos); (Labelled "loc", cl); (Nolabel, pred); (Nolabel, e) ]
  (* C-Mon-Func: (λf. λx. mon k l j κ2 (f (mon l k j κ1 x))) e *)
  | Fun (dom, rng) ->
      let f = gensym "f" and x = gensym "x" in
      let arg = mon ~loc ~pos:neg ~neg:pos ~cl dom (evar ~loc x) in
      let_ ~loc (pvar ~loc f) e
        (fun_ ~loc x (mon ~loc ~pos ~neg ~cl rng (app ~loc (evar ~loc f) [ arg ])))
  (* C-Mon-Dep:
       (λf. λx. (λy. mon k l j κ2 (f (mon l k j κ1 x))) (mon l j j κ1 x)) e *)
  | Dep (dom, y, rng) ->
      let f = gensym "f" and x = gensym "x" in
      let dep_arg = mon ~loc ~pos:neg ~neg:cl ~cl dom (evar ~loc x) in
      let arg = mon ~loc ~pos:neg ~neg:pos ~cl dom (evar ~loc x) in
      let binds, rng = hoist rng in
      let_ ~loc (pvar ~loc f) e
        (fun_ ~loc x
           (let_ ~loc y dep_arg
              (bind_all ~loc binds
                 (mon ~loc ~pos ~neg ~cl rng (app ~loc (evar ~loc f) [ arg ])))))
  (* C-Mon-Tuple: monitor each component, left to right *)
  | Tuple cs ->
      let vs = List.map (fun _ -> gensym "v") cs in
      let rs = List.map (fun _ -> gensym "r") cs in
      let tuple xs = pexp_tuple ~loc (List.map (evar ~loc) xs) in
      let body =
        List.fold_right2
          (fun (c, v) r acc -> let_ ~loc (pvar ~loc r) (mon ~loc ~pos ~neg ~cl c (evar ~loc v)) acc)
          (List.combine cs vs) rs (tuple rs)
      in
      let_ ~loc (ppat_tuple ~loc (List.map (pvar ~loc) vs)) e body
  (* A box is its pair of operations: reads are monitored like results
     (unit -> κ), writes like arguments (κ -> unit). *)
  | Box c ->
      let b = gensym "box" and v = gensym "v" in
      let get = app ~loc (runtime ~loc "Box" "get") [ evar ~loc b ] in
      let set w = app ~loc (runtime ~loc "Box" "set") [ evar ~loc b; w ] in
      let_ ~loc (pvar ~loc b) e
        (pexp_apply ~loc (runtime ~loc "Box" "make")
           [ (Labelled "get",
              pexp_fun ~loc Nolabel None (punit ~loc) (mon ~loc ~pos ~neg ~cl c get));
             (Labelled "set",
              fun_ ~loc v (set (mon ~loc ~pos:neg ~neg:pos ~cl c (evar ~loc v)))) ])
  | Vector c ->
      let b = gensym "vec" and i = gensym "i" and v = gensym "v" in
      let get = app ~loc (runtime ~loc "Vector" "get") [ evar ~loc b; evar ~loc i ] in
      let set w = app ~loc (runtime ~loc "Vector" "set") [ evar ~loc b; evar ~loc i; w ] in
      let_ ~loc (pvar ~loc b) e
        (pexp_apply ~loc (runtime ~loc "Vector" "make")
           [ (Labelled "length", app ~loc (runtime ~loc "Vector" "length") [ evar ~loc b ]);
             (Labelled "get", fun_ ~loc i (mon ~loc ~pos ~neg ~cl c get));
             (Labelled "set",
              fun_ ~loc i (fun_ ~loc v (set (mon ~loc ~pos:neg ~neg:pos ~cl c (evar ~loc v))))) ])

(* Entry point: (mon pos neg cl c e), capturing predicates in their lexical scope. *)
let monitor ~loc ~pos ~neg ~cl (c : Syntax.t) (e : expression) : expression =
  let binds, c = hoist c in
  bind_all ~loc binds (mon ~loc ~pos ~neg ~cl c e)

let is_function_contract : Syntax.t -> bool = function
  | Fun _ | Dep _ -> true
  | _ -> false

(* The typed interceptor's forwarding thunk runs outside the effect boundary.
   Compile monitors as value transformers, not predicates: in particular the
   forwarded payload and resumed result may themselves be wrapped values. *)
let effect_monitor ~loc ~pos ~neg ~cl (c : Syntax.effect_contract) f =
  let request_binds, request = hoist (Syntax.decode_effect_contract c.request) in
  let response_binds, response = hoist (Syntax.decode_effect_contract c.response) in
  let interceptor = gensym "intercept" and payload = gensym "payload" in
  let checked = gensym "checked_request" and result = gensym "effect_result" in
  let operation = Format.asprintf "%a" Pprintast.longident c.operation.txt in
  let source = Printf.sprintf
    "let %s : type a. a Effect.t -> (unit -> a) option = function \
     | %s %s -> Some (fun () -> \
       let %s = __conteff_request_marker in \
       let %s = Effect.perform (%s %s) in __conteff_response_marker) \
     | _ -> None in \
     Conteff_lib.Contract.effectful_function \
       { Conteff_lib.Contract.intercept = %s } __conteff_fun_marker"
    interceptor operation payload checked result operation checked interceptor in
  let template = Parse.expression (Lexing.from_string source) in
  let request = mon ~loc ~pos ~neg ~cl request (evar ~loc payload) in
  let response = mon ~loc ~pos:neg ~neg:pos ~cl response (evar ~loc result) in
  let mapper = object
    inherit Ast_traverse.map as super
    method! expression e =
      match e.pexp_desc with
      | Pexp_ident { txt = Lident "__conteff_request_marker"; _ } -> request
      | Pexp_ident { txt = Lident "__conteff_response_marker"; _ } -> response
      | Pexp_ident { txt = Lident "__conteff_fun_marker"; _ } -> f
      | _ -> super#expression e
  end in
  bind_all ~loc (request_binds @ response_binds) (mapper#expression template)
