Explicit monitors parse dependent binders before rewriting contracted uses.  A
binder shadows only in its range: its own domain and the monitor argument and
labels still see outer contracted bindings.  Earlier dep_args binders scope
across later domains and the result; an ordinary dep supports pattern binders.

  $ cat > scope.ml <<'X'
  > let[@contract yes] x = 3
  > let[@contract yes] y = 4
  > let f = [%mon dep_args [(x, gt x); (y, between x y)] (fun x y -> gt (x + y)) ~pos:(label x)] (make x y)
  > let g = [%mon dep yes (fun (x, y) -> (gt x, box (vector (gt y))))] pair_fn
  > X
  $ ../pp.exe --impl scope.ml > expanded.ml
  $ cat expanded.ml
  let __conteff_raw_x_2 = 3
  let __conteff_mon_x_1 __conteff_neg3 =
    let __conteff_pred4 = yes in
    Conteff_lib.Contract.check ~pos:"Scope.x" ~loc:"Scope.x" __conteff_pred4
      __conteff_raw_x_2
  let x = __conteff_mon_x_1 "external"[@@warning "-32"]
  let __conteff_raw_y_6 = 4
  let __conteff_mon_y_5 __conteff_neg7 =
    let __conteff_pred8 = yes in
    Conteff_lib.Contract.check ~pos:"Scope.y" ~loc:"Scope.y" __conteff_pred8
      __conteff_raw_y_6
  let y = __conteff_mon_y_5 "external"[@@warning "-32"]
  let f =
    let __conteff_pred9 = gt (__conteff_mon_x_1 "Scope.f") in
    let __conteff_f10 =
      make (__conteff_mon_x_1 "Scope.f") (__conteff_mon_y_5 "Scope.f") in
    fun __conteff_x11 ->
      let x =
        Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
          __conteff_pred9 __conteff_x11 in
      let __conteff_pred12 = between x (__conteff_mon_y_5 "Scope.f") in
      let __conteff_f13 =
        __conteff_f10
          (Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
             __conteff_pred9 __conteff_x11) in
      fun __conteff_x14 ->
        let y =
          Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
            __conteff_pred12 __conteff_x14 in
        let __conteff_pred15 = gt (x + y) in
        Conteff_lib.Contract.check ~pos:(label (__conteff_mon_x_1 "Scope.f"))
          ~loc:"scope.ml:3" __conteff_pred15
          (__conteff_f13
             (Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
                __conteff_pred12 __conteff_x14))
  let g =
    let __conteff_pred16 = yes in
    let __conteff_f17 = pair_fn in
    fun __conteff_x18 ->
      let (x, y) =
        Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:4"
          __conteff_pred16 __conteff_x18 in
      let __conteff_pred19 = gt x in
      let __conteff_pred20 = gt y in
      let (__conteff_v21, __conteff_v22) =
        __conteff_f17
          (Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:4"
             __conteff_pred16 __conteff_x18) in
      let __conteff_r23 =
        Conteff_lib.Contract.check ~pos:"server" ~loc:"scope.ml:4"
          __conteff_pred19 __conteff_v21 in
      let __conteff_r24 =
        let __conteff_box25 = __conteff_v22 in
        Conteff_lib.Box.make
          ~get:(fun () ->
                  let __conteff_vec30 = Conteff_lib.Box.get __conteff_box25 in
                  Conteff_lib.Vector.make
                    ~length:(Conteff_lib.Vector.length __conteff_vec30)
                    ~get:(fun __conteff_i31 ->
                            Conteff_lib.Contract.check ~pos:"server"
                              ~loc:"scope.ml:4" __conteff_pred20
                              (Conteff_lib.Vector.get __conteff_vec30
                                 __conteff_i31))
                    ~set:(fun __conteff_i31 __conteff_v32 ->
                            Conteff_lib.Vector.set __conteff_vec30
                              __conteff_i31
                              (Conteff_lib.Contract.check ~pos:"client"
                                 ~loc:"scope.ml:4" __conteff_pred20
                                 __conteff_v32)))
          ~set:(fun __conteff_v26 ->
                  Conteff_lib.Box.set __conteff_box25
                    (let __conteff_vec27 = __conteff_v26 in
                     Conteff_lib.Vector.make
                       ~length:(Conteff_lib.Vector.length __conteff_vec27)
                       ~get:(fun __conteff_i28 ->
                               Conteff_lib.Contract.check ~pos:"client"
                                 ~loc:"scope.ml:4" __conteff_pred20
                                 (Conteff_lib.Vector.get __conteff_vec27
                                    __conteff_i28))
                       ~set:(fun __conteff_i28 __conteff_v29 ->
                               Conteff_lib.Vector.set __conteff_vec27
                                 __conteff_i28
                                 (Conteff_lib.Contract.check ~pos:"server"
                                    ~loc:"scope.ml:4" __conteff_pred20
                                    __conteff_v29)))) in
      (__conteff_r23, __conteff_r24)
