(* Tests for FloatRungeKutta and for RungeKuttaFn's continuous steppers:
   accuracy of DOPRI5 on y' = -y, which stages each call reuses, and the
   interpolant's end points.  Plain print-based PASS/FAIL harness; build
   with frktest.mlb. *)

structure F = FloatRungeKutta

val failures = ref 0
val total = ref 0

fun report (name, ok) =
    (total := !total + 1;
     print (name ^ ": " ^ (if ok then "PASS\n" else "FAIL\n"));
     if not ok then failures := !failures + 1 else ())

val nf = ref 0
fun decay (t: real, y: real array, dy: real array) =
    (nf := !nf + 1; Array.update (dy, 0, ~ (Array.sub (y, 0))); dy)

val step = F.make_stepper (F.dopri5, 1)
val interp = F.make_hinterp (F.dopri5, 1)
val nod = Array.array (0, 0.0)
val nor = Array.array (0, false)

fun calls f = let val n0 = !nf val r = f () in (r, !nf - n0) end

val y0 = Array.fromList [1.0]
val y1 = Array.array (1, 0.0)
val y2 = Array.array (1, 0.0)
val h = 0.1

val ((_, err, w), n1) = calls (fn () => step (decay, nod, nor, 1E~6, 1E~3, h, 0.0, y0, y1))
val () = report ("first step evaluates all 7 stages (" ^ Int.toString n1 ^ ")", n1 = 7)
val () = report ("one step of e^-t is accurate to 1e-8: " ^ Real.toString (Array.sub (y1, 0)),
                 Real.abs (Array.sub (y1, 0) - Math.exp (~ h)) < 1E~8)
val () = report ("the scaled error estimate is small", Real.abs (Array.sub (err, 0)) < 1.0)

val (_, n2) = calls (fn () => step (decay, nod, nor, 1E~6, 1E~3, h, 0.0, y0, y1))
val () = report ("a retry from the same point reuses the first stage (" ^ Int.toString n2 ^ ")", n2 = 6)

val (_, n3) = calls (fn () => step (decay, nod, nor, 1E~6, 1E~3, h, h, y1, y2))
val () = report ("a step from the last result reuses the last stage (" ^ Int.toString n3 ^ ")", n3 = 6)
val () = report ("two steps of e^-t: " ^ Real.toString (Array.sub (y2, 0)),
                 Real.abs (Array.sub (y2, 0) - Math.exp (~ (2.0 * h))) < 1E~8)

val (_, n4) = calls (fn () => step (decay, nod, nor, 1E~6, 1E~3, h, 0.5, Array.fromList [0.3], y2))
val () = report ("a step from elsewhere evaluates all 7 stages (" ^ Int.toString n4 ^ ")", n4 = 7)

(* the interpolant of a step from (0, y0) *)
val ((_, _, w), _) = calls (fn () => step (decay, nod, nor, 1E~6, 1E~3, h, 0.0, y0, y1))
val f = interp (h, w, 0.0, y0)
val () = report ("interpolant at theta 0 is y0", Real.== (Array.sub (f 0.0, 0), 1.0))
val () = report ("interpolant at theta 1 is the result", Real.== (Array.sub (f 1.0, 0), Array.sub (y1, 0)))
val () = report ("interpolant at theta 0.5 is e^-h/2 to 1e-7: " ^ Real.toString (Array.sub (f 0.5, 0)),
                 Real.abs (Array.sub (f 0.5, 0) - Math.exp (~ (0.5 * h))) < 1E~7)

(* a change of discrete state blocks reuse of the last stage *)
val (_, _) = calls (fn () => step (decay, Array.fromList [0.0], nor, 1E~6, 1E~3, h, 0.0, y0, y1))
val (_, n5) = calls (fn () => step (decay, Array.fromList [1.0], nor, 1E~6, 1E~3, h, h, y1, y2))
val () = report ("a changed discrete state evaluates all 7 stages (" ^ Int.toString n5 ^ ")", n5 = 7)

(* RungeKuttaFn's DOPRI5 (rational coefficient lists) reuses stages by
   the same rule *)
structure ArrayState =
struct
  type state = real array
  fun state () = Array.array (1, 0.0)
  fun unop f (x, y) = (Array.modifyi (fn (i, _) => f (Array.sub (x, i))) y; y)
  fun copy (x, y) = unop (fn v => v) (x, y)
  fun scale (a: real, b, y) = unop (fn v => a * v) (b, y)
  fun sum (a: real array, b: real array, y) = (Array.modifyi (fn (i, _) => Array.sub (a, i) + Array.sub (b, i)) y; y)
  fun mul (a: real array, b: real array, y) = (Array.modifyi (fn (i, _) => Array.sub (a, i) * Array.sub (b, i)) y; y)
  fun apply (f, x, y) = unop f (x, y)
  fun equal (a, b) = F.reals_equal (a, b)
  fun show a = Real.toString (Array.sub (a, 0))
end
structure RK = RungeKuttaFn (structure S = ArrayState)

fun rstep (d, x, y, yout) = RK.cerkdp_dr decay (d, nor) (1E~6, 1E~3, h) (x, y, yout)
val z1 = Array.array (1, 0.0)
val z2 = Array.array (1, 0.0)
val (_, m1) = calls (fn () => rstep (nod, 0.0, y0, z1))
val () = report ("rcl: first step evaluates all 7 stages (" ^ Int.toString m1 ^ ")", m1 = 7)
val (_, m2) = calls (fn () => rstep (nod, 0.0, y0, z1))
val () = report ("rcl: a retry reuses the first stage (" ^ Int.toString m2 ^ ")", m2 = 6)
val (_, m3) = calls (fn () => rstep (nod, h, z1, z2))
val () = report ("rcl: a step from the last result reuses the last stage (" ^ Int.toString m3 ^ ")", m3 = 6)
val () = report ("rcl: two steps of e^-t: " ^ Real.toString (Array.sub (z2, 0)),
                 Real.abs (Array.sub (z2, 0) - Math.exp (~ (2.0 * h))) < 1E~8)
val (_, m4) = calls (fn () => rstep (nod, 0.5, Array.fromList [0.3], z2))
val () = report ("rcl: a step from elsewhere evaluates all 7 stages (" ^ Int.toString m4 ^ ")", m4 = 7)
val (_, _) = calls (fn () => rstep (Array.fromList [0.0], 0.0, y0, z1))
val (_, m5) = calls (fn () => rstep (Array.fromList [1.0], h, z1, z2))
val () = report ("rcl: a changed discrete state evaluates all 7 stages (" ^ Int.toString m5 ^ ")", m5 = 7)
(* a step that reuses the last stage gives the same value as the same
   step from a fresh stepper *)
val () = report ("rcl: reuse leaves the result unchanged (y' = -y does not depend on t)",
                 let val a = Array.array (1, 0.0) val b = Array.array (1, 0.0)
                     val s1 = RK.core3 (RK.cs_dp, RK.as_dp, RK.bs_dp, RK.ds_dp, RK.ws_dp)
                     val s2 = RK.core3 (RK.cs_dp, RK.as_dp, RK.bs_dp, RK.ds_dp, RK.ws_dp)
                     val _ = s1 decay (nod, nor) (1E~6, 1E~3, h) (0.0, y0, a)
                     val _ = s1 decay (nod, nor) (1E~6, 1E~3, h) (h, a, b)
                     val c = Array.array (1, 0.0)
                     val _ = s2 decay (nod, nor) (1E~6, 1E~3, h) (h, Array.fromList [Array.sub (a, 0)], c)
                 in Real.== (Array.sub (b, 0), Array.sub (c, 0)) end)

val () = print ("\n" ^ Int.toString (!total) ^ " cases, "
                ^ Int.toString (!total - !failures) ^ " passed, "
                ^ Int.toString (!failures) ^ " failed\n")
val () = OS.Process.exit (if !failures = 0 then OS.Process.success else OS.Process.failure)
