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
    let __conteff_pred4 __conteff_value5 = yes __conteff_value5 in
    Conteff_lib.Contract.check ~pos:"Scope.x" ~loc:"Scope.x" __conteff_pred4
      __conteff_raw_x_2
  let x = __conteff_mon_x_1 "external"[@@warning "-32"]
  let __conteff_raw_y_7 = 4
  let __conteff_mon_y_6 __conteff_neg8 =
    let __conteff_pred9 __conteff_value10 = yes __conteff_value10 in
    Conteff_lib.Contract.check ~pos:"Scope.y" ~loc:"Scope.y" __conteff_pred9
      __conteff_raw_y_7
  let y = __conteff_mon_y_6 "external"[@@warning "-32"]
  let f =
    let __conteff_pred11 __conteff_value12 =
      gt (__conteff_mon_x_1 "Scope.f") __conteff_value12 in
    let __conteff_f13 =
      make (__conteff_mon_x_1 "Scope.f") (__conteff_mon_y_6 "Scope.f") in
    fun __conteff_x14 ->
      let x =
        Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
          __conteff_pred11 __conteff_x14 in
      let __conteff_pred15 __conteff_value16 =
        between x (__conteff_mon_y_6 "Scope.f") __conteff_value16 in
      let __conteff_f17 =
        __conteff_f13
          (Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
             __conteff_pred11 __conteff_x14) in
      fun __conteff_x18 ->
        let y =
          Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
            __conteff_pred15 __conteff_x18 in
        let __conteff_pred19 __conteff_value20 = gt (x + y) __conteff_value20 in
        Conteff_lib.Contract.check ~pos:(label (__conteff_mon_x_1 "Scope.f"))
          ~loc:"scope.ml:3" __conteff_pred19
          (__conteff_f17
             (Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:3"
                __conteff_pred15 __conteff_x18))
  let g =
    let __conteff_pred21 __conteff_value22 = yes __conteff_value22 in
    let __conteff_f23 = pair_fn in
    fun __conteff_x24 ->
      let (x, y) =
        Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:4"
          __conteff_pred21 __conteff_x24 in
      let __conteff_pred25 __conteff_value26 = gt x __conteff_value26 in
      let __conteff_pred27 __conteff_value28 = gt y __conteff_value28 in
      let (__conteff_v29, __conteff_v30) =
        __conteff_f23
          (Conteff_lib.Contract.check ~pos:"client" ~loc:"scope.ml:4"
             __conteff_pred21 __conteff_x24) in
      let __conteff_r31 =
        Conteff_lib.Contract.check ~pos:"server" ~loc:"scope.ml:4"
          __conteff_pred25 __conteff_v29 in
      let __conteff_r32 =
        let __conteff_box33 = __conteff_v30 in
        Conteff_lib.Box.make
          ~get:(fun () ->
                  let __conteff_vec38 = Conteff_lib.Box.get __conteff_box33 in
                  Conteff_lib.Vector.make
                    ~length:(Conteff_lib.Vector.length __conteff_vec38)
                    ~get:(fun __conteff_i39 ->
                            Conteff_lib.Contract.check ~pos:"server"
                              ~loc:"scope.ml:4" __conteff_pred27
                              (Conteff_lib.Vector.get __conteff_vec38
                                 __conteff_i39))
                    ~set:(fun __conteff_i39 __conteff_v40 ->
                            Conteff_lib.Vector.set __conteff_vec38
                              __conteff_i39
                              (Conteff_lib.Contract.check ~pos:"client"
                                 ~loc:"scope.ml:4" __conteff_pred27
                                 __conteff_v40)))
          ~set:(fun __conteff_v34 ->
                  Conteff_lib.Box.set __conteff_box33
                    (let __conteff_vec35 = __conteff_v34 in
                     Conteff_lib.Vector.make
                       ~length:(Conteff_lib.Vector.length __conteff_vec35)
                       ~get:(fun __conteff_i36 ->
                               Conteff_lib.Contract.check ~pos:"client"
                                 ~loc:"scope.ml:4" __conteff_pred27
                                 (Conteff_lib.Vector.get __conteff_vec35
                                    __conteff_i36))
                       ~set:(fun __conteff_i36 __conteff_v37 ->
                               Conteff_lib.Vector.set __conteff_vec35
                                 __conteff_i36
                                 (Conteff_lib.Contract.check ~pos:"server"
                                    ~loc:"scope.ml:4" __conteff_pred27
                                    __conteff_v37)))) in
      (__conteff_r31, __conteff_r32)
