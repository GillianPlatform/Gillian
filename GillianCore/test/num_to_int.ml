open Gillian.Gil_syntax
open Gil_syntax_tests.Ast_check
module Gamma = Gillian.Symbolic.Type_env
module Reduction = Gillian.Logic.Reduction

let test_symbolic op () =
  let gamma = Gamma.init () in
  Gamma.update gamma "#x" NumberType;
  Gamma.update gamma "#y" NumberType;
  let term = Expr.(UnOp (NumToInt, BinOp (LVar "#x", op, LVar "#y"))) in
  Alcotest.check expr "Convert the result of the operation" term
    (Reduction.reduce_lexpr ~gamma term)

let test_concrete op a b expected () =
  let term = Expr.(UnOp (NumToInt, BinOp (num a, op, num b))) in
  Alcotest.check expr "Convert after arithmetic" (Expr.int expected)
    (Reduction.reduce_lexpr term)

let tests =
  [
    ("symbolic addition", `Quick, test_symbolic FPlus);
    ("symbolic multiplication", `Quick, test_symbolic FTimes);
    ("fractional sum", `Quick, test_concrete FPlus 0.6 0.5 1);
    ("exact product", `Quick, test_concrete FTimes 0.5 4. 2);
    ("integer operands", `Quick, test_concrete FPlus 1. 2. 3);
  ]
