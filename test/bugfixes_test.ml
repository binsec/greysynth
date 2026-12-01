module E = Libterm.Sexpr.Expr
module U = Greysynth_utils.Utils
module Config = Greysynth__Config
module Oes = Greysynth__Oes
module Synthesis = Greysynth__Synthesis

let require cond msg = if not cond then failwith msg
let c width v = E.constant (Bitvector.of_int ~size:width v)
let c_z width z = E.constant (Bitvector.create z width)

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

let test_sampling_semantics () =
  let ev = Sample_evaluator.make 16 in
  let x = E.var "x" 64 "x" and y = E.var "y" 64 "y" in
  (* Oversized shift follows SMT-LIB (0 / sign-fill), not mod 64 *)
  let shl64 = E.binary E.Lsl (c 64 1) (c 64 64) in
  require (Bitvector.is_zeros (ev.eval shl64 0)) "1 << 64 must be 0";
  let asr64 = E.binary E.Asr (c 64 (-1)) (c 64 64) in
  require (Bitvector.is_fill (ev.eval asr64 0)) "(-1) >>s 64 must be ~0";
  (* eval and eval_label agree on oversized shifts *)
  let rel = Hashtbl.create 4 in
  let a = E.var "a" 64 "a" and b = E.var "b" 64 "b" in
  Hashtbl.add rel a (c 64 1);
  Hashtbl.add rel b (c 64 64);
  require
    (Bitvector.equal (ev.eval shl64 0)
       (ev.eval_label (E.binary E.Lsl a b) 0 rel))
    "eval and eval_label disagree on oversized shift";
  (* Large rotate count must not raise Z.Overflow *)
  let huge = c_z 64 (Z.shift_left Z.one 63) in
  ignore (ev.eval (E.binary E.Rol x huge) 1);
  ignore (ev.eval (E.binary E.Ror x huge) 1);
  (* Total SMT-LIB division/remainder by zero *)
  require (Bitvector.is_fill (ev.eval (E.binary E.Udiv (c 8 5) (c 8 0)) 0))
    "udiv(5, 0) must be ~0";
  require (Bitvector.equal (ev.eval (E.binary E.Umod (c 8 5) (c 8 0)) 0)
             (Bitvector.of_int ~size:8 5))
    "umod(5, 0) must be 5";
  require (Bitvector.equal (ev.eval (E.binary E.Sdiv (c 8 (-5)) (c 8 0)) 0)
             (Bitvector.ones 8))
    "sdiv(-5, 0) must be 1";
  require (Bitvector.equal (ev.eval (E.binary E.Smod (c 8 (-5)) (c 8 0)) 0)
             (Bitvector.of_int ~size:8 (-5)))
    "smod(-5, 0) must be -5";
  (* 64-bit and 128-bit corner samples must not overflow OCaml int *)
  let v128 = E.var "w" 128 "w" in
  require (Bitvector.equal (ev.eval v128 3) (Bitvector.max_sbv 128))
    "128-bit max_sbv sample mismatch";
  require (Bitvector.equal (ev.eval v128 4) (Bitvector.min_sbv 128))
    "128-bit min_sbv sample mismatch";
  (* Previously known shift limitation: (x << (y & 63)) ^ (x << y) != 0 *)
  Config.evaluator := Sample_evaluator.make 64;
  let masked = E.binary E.And y (c 64 63) in
  let shift_diff = E.binary E.Xor (E.binary E.Lsl x masked) (E.binary E.Lsl x y) in
  let simp, _ = Oes.linear_simplify ~seed:false shift_diff in
  require (not (E.is_equal simp (c 64 0)))
    "OES must not simplify (x << (y & 63)) ^ (x << y) to 0"

let test_full_signature_equality () =
  (* Concrete bounded-Hashtbl.hash collision repro: no shifts, pure + and ^ *)
  Config.evaluator := Sample_evaluator.make 100;
  Config.c_reject_non_equiv_simplifications := false;
  let x = E.var "x" 64 "x" and y = E.var "y" 64 "y" in
  let big = c_z 64 (Z.shift_left Z.one 62) in
  let expr =
    E.binary E.Xor
      (E.binary E.Plus x big)
      (E.binary E.Plus (E.binary E.Plus y big) (c 64 0))
  in
  let simp, _ = Oes.linear_simplify ~seed:false expr in
  require (not (E.is_equal simp (c 64 0)))
    "OES collapsed (x + 2^62) ^ ((y + 2^62) + 0) to 0 via hash collision";
  (* Different widths must produce distinct outhashes *)
  let ev = Sample_evaluator.make 8 in
  require (ev.node_to_outhash (c 8 0) <> ev.node_to_outhash (c 64 0))
    "8-bit and 64-bit zero constants must not share an outhash"

let () =
  test_binsec_simplify ();
  test_global_timeout_clamp ();
  test_sampling_semantics ();
  test_full_signature_equality ();
  Printf.printf "bugfixes_test: passed\n"
