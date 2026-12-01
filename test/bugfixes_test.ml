module E = Libterm.Sexpr.Expr
module U = Greysynth_utils.Utils
module Config = Greysynth__Config
module Synthesis = Greysynth__Synthesis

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

let test_global_timeout_clamp () =
  let x = E.var "x" 64 "x" in
  let expr = E.binary E.Plus x (c 64 1) in
  let leaves = Hashtbl.create 1 in
  Hashtbl.add leaves x x;
  let seen_timeout = ref None in
  let prev_synth = !Config.c_synthesizer in
  let prev_total = !Config.g_total_timeout in
  let prev_start = !Config.g_start_time in
  Config.evaluator := Sample_evaluator.make 4;
  Config.c_nb_samples := 4;
  Config.c_synthesizer :=
    (fun p ->
      seen_timeout := Some p.timeout;
      None);
  Config.g_total_timeout := 3.0;
  Config.g_start_time := Unix.gettimeofday () -. 1.2;
  ignore (Synthesis.synthesize expr leaves 30 1);
  let timed_out =
    Config.g_start_time := Unix.gettimeofday () -. 2.5;
    try
      ignore (Synthesis.synthesize expr leaves 30 1);
      false
    with Config.Timeout_exception -> true
  in
  Config.c_synthesizer := prev_synth;
  Config.g_total_timeout := prev_total;
  Config.g_start_time := prev_start;
  require (Option.fold ~none:false ~some:(fun t -> t <= 2) !seen_timeout)
    "synthesize must clamp per-call timeout to remaining global deadline";
  require timed_out
    "synthesize must raise Timeout_exception when < 1s remains"

let () =
  test_binsec_simplify ();
  test_global_timeout_clamp ();
  Printf.printf "bugfixes_test: passed\n"
