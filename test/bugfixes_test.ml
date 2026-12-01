module E = Libterm.Sexpr.Expr
module U = Greysynth_utils.Utils

let require cond msg = if not cond then failwith msg
let c width v = E.constant (Bitvector.of_int ~size:width v)

let test_binsec_simplify () =
  let x = E.var "x" 64 "x"
  and y = E.var "y" 64 "y"
  and z = E.var "z" 64 "z" in
  (* a - 1 must not rewrite to ~a *)
  let sub1 = E.binary E.Minus x (c 64 1) in
  let simp_sub1 = U.binsec_simplify sub1 in
  require (not (E.is_equal simp_sub1 (E.unary E.Not x)))
    "binsec_simplify must not rewrite (x - 1) to (~x)";
  (* associative bitwise ops must preserve bitwidth *)
  let nested_and = E.binary E.And x (E.binary E.And y z) in
  let simp_and = U.binsec_simplify nested_and in
  require (E.sizeof simp_and = 64)
    "binsec_simplify associative And changed bitwidth";
  (* division by zero rules must not fold unsoundly *)
  let zero_div = E.binary E.Udiv (c 64 0) x in
  let self_div = E.binary E.Udiv x x in
  require (not (E.is_equal (U.binsec_simplify zero_div) (c 64 0)))
    "binsec_simplify must not fold 0 / x to 0";
  require (not (E.is_equal (U.binsec_simplify self_div) (c 64 1)))
    "binsec_simplify must not fold x / x to 1"

let () =
  test_binsec_simplify ();
  Printf.printf "bugfixes_test: passed\n"
