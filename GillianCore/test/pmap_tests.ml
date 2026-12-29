open Gillian
open Gil_syntax
open Monadic
open Combinators

let expr = Alcotest.testable Expr.pp Expr.equal

let one pc op =
  match Delayed.resolve ~curr_pc:pc op with
  | [ branch ] when not (Pc.is_trivially_false (Branch.pc branch)) ->
      Branch.value branch
  | branches ->
      Alcotest.failf "Expected one live branch, got %d branches"
        (List.length branches)

let consume_last () =
  let module M =
    PMap.MakeOpen (PMap.BaseImplSat (PMap.LocationIndex)) (Exclusive)
  in
  let ex = Option.get (M.pred_from_str "ex") in
  let request = Expr.LVar "#b" and key = Expr.ALoc "#loc_0" in
  let value = Expr.string "value" in
  let pc = Pc.extend (Pc.init ()) [ Expr.Infix.(request == key) ] in
  let add h = one pc (M.produce ex h [ key; value ]) in
  let h = add (M.empty ()) in
  let binding = Result.get_ok (one pc (M.get h request)) in
  Alcotest.check expr "resolved location" key binding.key;
  let h, _ = Result.get_ok (one pc (M.consume ex h [ request ])) in
  Alcotest.(check bool) "last binding removed" true (M.is_empty h);
  Alcotest.(check bool)
    "cannot consume twice" true
    (Result.is_error (one pc (M.consume ex h [ key ])));
  let h = add h in
  Alcotest.(check int)
    "one binding after return" 1
    (List.length (M.assertions h));
  let h, _ = Result.get_ok (one pc (M.consume ex h [ key ])) in
  Alcotest.(check bool) "direct consume" true (M.is_empty h)

let consume_property () =
  let module M = PMap.Make (PMap.BaseImplSat (PMap.StringIndex)) (Exclusive) in
  let ex = Option.get (M.pred_from_str "ex") in
  let domain = Option.get (M.pred_from_str "domainset") in
  let x = Expr.string "x" and y = Expr.string "y" in
  let p = Expr.LVar "#property" in
  let pc = Pc.init () in
  let add k h = one pc (M.produce ex h [ k; k ]) in
  let h = M.empty () |> add x |> add y in
  let keys = Expr.ESet [ x; y ] in
  let h = one pc (M.produce domain h [ keys ]) in
  let pc = Pc.extend pc [ Expr.Infix.(p == x || p == y) ] in
  let branches = Delayed.resolve ~curr_pc:pc (M.consume ex h [ p ]) in
  let check_branch b =
    let h, vs = Result.get_ok (Branch.value b) in
    let removed =
      match vs with
      | [ v ] -> v
      | _ -> Alcotest.fail "Expected one field value"
    in
    let other = if Expr.equal removed x then y else x in
    let pc = Branch.pc b in
    Alcotest.(check bool)
      "matched branch is feasible" true
      (one pc (Delayed.check_sat Expr.Infix.(p == removed)));
    Alcotest.(check bool)
      "other property excluded" false
      (one pc (Delayed.check_sat Expr.Infix.(p == other)));
    let h, ds = Result.get_ok (one pc (M.consume domain h [])) in
    Alcotest.(check (list expr)) "domain unchanged" [ keys ] ds;
    let h, rest = Result.get_ok (one pc (M.consume ex h [ other ])) in
    Alcotest.(check (list expr)) "other field intact" [ other ] rest;
    Alcotest.(check bool) "both fields consumed" true (M.is_empty h);
    removed
  in
  Alcotest.(check (list expr))
    "one branch per property" [ x; y ]
    (List.map check_branch branches |> List.sort Expr.compare)

module Split = PMap.SplitImplSat (PMap.IntegerIndex)
module Share = Fractional.Make (Fractional.Classic_fracA)

let split_store
    (module M : PMap.CommonPMapType with type Entry.t = Exclusive.t)
    () =
  let ex = Option.get (M.pred_from_str "ex") in
  let store = Option.get (M.action_from_str "store") in
  let x = Expr.int 1 and p = Expr.LVar "#alias" in
  let pc = Pc.extend (Pc.init ()) [ Expr.Infix.(p == x) ] in
  let h = one pc (M.produce ex (M.empty ()) [ x; Expr.string "old" ]) in
  let v = Expr.LVar "#new" in
  let h, outs = Result.get_ok (one pc (M.execute_action store h [ p; v ])) in
  Alcotest.(check (list expr)) "return the matched key" [ x ] outs;
  Alcotest.(check int)
    "one binding across partitions" 1
    (List.length (M.assertions h));
  let binding = Result.get_ok (one pc (M.get h x)) in
  Alcotest.(check (option expr)) "updated value" (Some v) binding.entry;
  let value = Expr.int 42 in
  let h = one pc (M.substitution (Symbolic.Subst.init [ (v, value) ]) h) in
  let binding = Result.get_ok (one pc (M.get h x)) in
  Alcotest.(check (option expr)) "substituted value" (Some value) binding.entry

let split_produce
    (module M : PMap.CommonPMapType with type Entry.t = Share.t)
    () =
  let frac = Option.get (M.pred_from_str "frac") in
  let key = Expr.int 1 and alias = Expr.LVar "#alias" in
  let pc = Pc.extend (Pc.init ()) [ Expr.Infix.(alias == key) ] in
  let add k q h = one pc (M.produce frac h [ k; q; Expr.string "data" ]) in
  let half = Expr.num 0.5 and q = Expr.LVar "#share" in
  let h = M.empty () |> add key half |> add alias q in
  Alcotest.(check int) "one combined share" 1 (List.length (M.assertions h));
  let binding = Result.get_ok (one pc (M.get h key)) in
  let data, amount = Option.get binding.entry in
  Alcotest.check expr "unchanged data" (Expr.string "data") data;
  Alcotest.check expr "combined permission" Expr.Infix.(half +. q) amount;
  let subst = Symbolic.Subst.init [ (q, Expr.num 0.25) ] in
  let h = one pc (M.substitution subst h) in
  let binding = Result.get_ok (one pc (M.get h key)) in
  let _, amount = Option.get binding.entry in
  Alcotest.check expr "substituted permission" (Expr.num 0.75)
    (one pc (Delayed.reduce amount))

module DynamicLocation = struct
  include PMap.LocationIndex

  let mode = PMap.Dynamic
end

module DynamicMap = PMap.Make (PMap.BaseImplSat (DynamicLocation)) (Exclusive)

let dynamic_miss () =
  let module M = DynamicMap in
  let domain = Option.get (M.pred_from_str "domainset") in
  let request = Expr.LVar "#b" and key = Expr.ALoc "#loc_0" in
  let pc = Pc.extend (Pc.init ()) [ Expr.Infix.(request == key) ] in
  let h = one pc (M.produce domain (M.empty ()) [ Expr.ESet [] ]) in
  let binding = Result.get_ok (one pc (M.get h request)) in
  Alcotest.check expr "validated location" key binding.key;
  let stored = Result.get_ok (one pc (M.get binding.map binding.key)) in
  Alcotest.check expr "installed at the returned key" binding.key stored.key;
  Alcotest.(check (option expr))
    "entry persists" (Some (Expr.Lit Undefined)) stored.entry;
  let _, dom = Result.get_ok (one pc (M.consume domain binding.map [])) in
  Alcotest.(check (list expr)) "validated domain key" [ Expr.ESet [ key ] ] dom

let scoped_update () =
  let module M = DynamicMap in
  let module DR = Delayed_result in
  let domain = Option.get (M.pred_from_str "domainset") in
  let request = Expr.LVar "#b" and key = Expr.ALoc "#loc_0" in
  let pc = Pc.extend (Pc.init ()) [ Expr.Infix.(request == key) ] in
  let h = one pc (M.produce domain (M.empty ()) [ Expr.ESet [] ]) in
  let update k = M.update h k ~lookup_error:(fun _ -> `Lookup) in
  let invalid =
    update (Expr.int 0) (fun _ _ ->
        Alcotest.fail "invalid key reached callback")
  in
  Alcotest.(check bool) "lookup error" true (one pc invalid = Error `Lookup);
  let transform found entry =
    Alcotest.check expr "matched key" key found;
    Alcotest.(check (option expr))
      "instantiated entry" (Some (Expr.Lit Undefined)) entry;
    Delayed.branches
      [
        DR.ok (Some (Expr.int 7), `Store);
        DR.ok (None, `Remove);
        DR.error `Operation;
        Delayed.vanish ();
      ]
  in
  let check b =
    match Branch.value b with
    | Error `Operation -> "error"
    | Error `Lookup -> Alcotest.fail "unexpected lookup error"
    | Ok (h, out) -> (
        let pc = Branch.pc b in
        let h, dom = Result.get_ok (one pc (M.consume domain h [])) in
        Alcotest.(check (list expr))
          "domain survives update" [ Expr.ESet [ key ] ] dom;
        match out with
        | `Store ->
            let binding = Result.get_ok (one pc (M.get h key)) in
            Alcotest.(check (option expr))
              "stored"
              (Some (Expr.int 7))
              binding.entry;
            "store"
        | `Remove ->
            Alcotest.(check bool) "removed" true (M.is_empty h);
            "remove")
  in
  let results = Delayed.resolve ~curr_pc:pc (update request transform) in
  Alcotest.(check (list string))
    "surviving branches"
    [ "error"; "remove"; "store" ]
    (List.map check results |> List.sort String.compare)

let lookup_failure () =
  let module M =
    PMap.MakeOpen (PMap.BaseImplSat (PMap.LocationIndex)) (Exclusive)
  in
  let pc = Pc.init () and h = M.empty () and bad = Expr.int 0 in
  let load = Option.get (M.action_from_str "load") in
  let ex = Option.get (M.pred_from_str "ex") in
  Alcotest.(check bool)
    "action reports invalid key" true
    (Result.is_error (one pc (M.execute_action load h [ bad ])));
  Alcotest.(check bool)
    "consume reports invalid key" true
    (Result.is_error (one pc (M.consume ex h [ bad ])));
  let branches =
    Delayed.resolve ~curr_pc:pc (M.produce ex h [ bad; Expr.int 1 ])
  in
  Alcotest.(check int) "produce vanishes" 0 (List.length branches)

let recovery_key () =
  let module M =
    PMap.MakeOpen (PMap.BaseImplSat (PMap.LocationIndex)) (Exclusive)
  in
  let request = Expr.LVar "#b" and key = Expr.ALoc "#loc_0" in
  let pc = Pc.extend (Pc.init ()) [ Expr.Infix.(request == key) ] in
  let load = Option.get (M.action_from_str "load") in
  let ex = Option.get (M.pred_from_str "ex") in
  let check op =
    let error = Result.get_error (one pc op) in
    match M.get_fixes error with
    | [ [ Fix.CorePred (_, [ location ], _) ] ] ->
        Alcotest.check expr "repair the resolved location" key location
    | _ -> Alcotest.fail "Expected one missing field"
  in
  check (M.execute_action load (M.empty ()) [ request ]);
  check (M.consume ex (M.empty ()) [ request ])

let tests =
  List.map
    (fun (name, f) -> Alcotest.test_case name `Quick f)
    [
      ("consume last resource through a location alias", consume_last);
      ("consume a symbolic property on each branch", consume_property);
      ( "split store with domain",
        split_store (module PMap.Make (Split) (Exclusive)) );
      ( "open split store",
        split_store (module PMap.MakeOpen (Split) (Exclusive)) );
      ( "split produce with domain",
        split_produce (module PMap.Make (Split) (Share)) );
      ( "open split produce",
        split_produce (module PMap.MakeOpen (Split) (Share)) );
      ("scope each update to its lookup branch", scoped_update);
      ("use the resolved key for recovery", recovery_key);
      ("preserve lookup failure semantics", lookup_failure);
      ("instantiate at the validated key on a dynamic miss", dynamic_miss);
    ]
