open Gillian
open Gil_syntax
open Monadic
open Delayed.Syntax

module type Memory = Combinators.MyMonadicSMemory.S

let outputs = Alcotest.(list (testable Expr.pp Expr.equal))

let execute (type t) (module M : Memory with type t = t) state name args =
  let action = Option.get (M.action_from_str name) in
  let+ result = M.execute_action action state args in
  match result with
  | Ok result -> result
  | Error e -> Alcotest.failf "%s failed: %a" name M.pp_err_t e

let run op =
  match Delayed.resolve ~curr_pc:(Pc.init ()) op with
  | [ branch ] when not (Pc.is_trivially_false (Branch.pc branch)) -> ()
  | branches ->
      Alcotest.failf "Expected one live branch, got %d" (List.length branches)

let js_alloc (module M : Memory) () =
  let exec = execute (module M) in
  let global = Expr.Lit (Loc "$lg") and null = Expr.Lit Null in
  run
    (let* h, fresh = exec (M.empty ()) "Alloc" [ Expr.Lit Empty; null ] in
     let metadata =
       match fresh with
       | [ (Expr.ALoc _ as loc) ] -> loc
       | _ -> Alcotest.fail "Expected a fresh abstract location"
     in
     let* h, allocated = exec h "Alloc" [ global; metadata ] in
     Alcotest.check outputs "explicit address" [ global ] allocated;
     let* h, obj = exec h "GetMetadata" [ global ] in
     Alcotest.check outputs "object metadata" [ global; metadata ] obj;
     let+ _, meta = exec h "GetMetadata" [ metadata ] in
     Alcotest.check outputs "fresh object intact" [ metadata; null ] meta)

let c_move (module M : Memory) () =
  let exec = execute (module M) in
  let zero = Expr.int 0 and size = Expr.int 4 and chunk = Expr.string "int32" in
  let value = Expr.EList [ Expr.string "int"; Expr.int 42 ] in
  let alloc h =
    let+ h, addresses = exec h "mem_alloc" [ zero; size ] in
    match addresses with
    | [ loc ] -> (h, loc)
    | _ -> Alcotest.fail "Expected one block address"
  in
  run
    (let* h, src = alloc (M.empty ()) in
     let* h, dst = alloc h in
     Alcotest.(check bool) "distinct blocks" false (Expr.equal src dst);
     let* h, _ = exec h "mem_store" [ chunk; src; zero; value ] in
     let alias = Expr.LVar "#dst" in
     let* () = Delayed.return ~learned:[ Expr.Infix.(alias == dst) ] () in
     let* h, outs = exec h "mem_move" [ alias; zero; src; zero; size ] in
     Alcotest.check outputs "move outputs" [] outs;
     let* h, copied = exec h "mem_load" [ chunk; dst; zero ] in
     Alcotest.check outputs "destination" [ value ] copied;
     let+ _, original = exec h "mem_load" [ chunk; src; zero ] in
     Alcotest.check outputs "source intact" [ value ] original)

let () =
  let open Prebuilt_js.Lib in
  let open Prebuilt_c.Lib in
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "PMap consumers"
    [
      ( "JS Alloc",
        [
          test "base" (js_alloc (module JSIL_Base.MonadicSMemory));
          test "split" (js_alloc (module JSIL_Split.MonadicSMemory));
          test "ALoc" (js_alloc (module JSIL_ALoc.MonadicSMemory));
          test "ALoc split" (js_alloc (module JSIL_ALocSplit.MonadicSMemory));
        ] );
      ( "C mem_move",
        [
          test "base" (c_move (module C_Base.MonadicSMemory));
          test "split" (c_move (module C_Split.MonadicSMemory));
          test "ALoc" (c_move (module C_ALoc.MonadicSMemory));
        ] );
    ]
