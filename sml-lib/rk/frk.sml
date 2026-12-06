(*
 * Explicit Runge-Kutta steppers with floating-point coefficients.
 *
 * Each stage value, the new solution and the error estimate are one
 * linear combination over the nonzero coefficients of a row of the
 * tableau: for each component i,
 *
 *   dst_i = x_i + h * (c_1 k_j1,i + c_2 k_j2,i + ...)
 *
 * with the sum accumulated from 0.0 in coefficient order.  The dense
 * output weights at theta are b_i(theta) = sum_p W_ip theta^(p+1),
 * accumulated from 0.0 with the powers of theta formed by repeated
 * multiplication.  These are the operations of the 'float kernel of the
 * ode egg, in the same order, so that both compute the same values.
 *
 * A stepper reuses stages of its last call: a retry from the same
 * point (same time, state, discrete state and regime flags) reuses the
 * first stage, and a step from the result of the last call (same
 * state, discrete state and regime flags) starts from its last stage,
 * which for a first-same-as-last method is f at that point.  Any other
 * step evaluates every stage.
 *
 * The error estimate is scaled per component by the last stage k_s:
 * err_i := err_i * 1/(abstol + reltol |k_s,i| + 1e-30).
 *)

structure FloatRungeKutta =
struct

(* Nonzero coefficients of a row, and the indices of their stages. *)
type terms = real vector * int vector

type tableau = {stages: int, c: real vector, a: terms vector, b: terms, e: terms,
                w: real vector vector, fsal: bool}

(* Continuous Dormand-Prince 5(4) with Shampine's interpolant; the
   coefficients are the binary64 values nearest the exact fractions. *)
val dopri5: tableau =
    {stages = 7,
     c = Vector.fromList [0.0, 0.20000000000000001, 0.29999999999999999, 0.80000000000000004,
                          0.88888888888888884, 1.0, 1.0],
     a = Vector.fromList
             [(Vector.fromList [], Vector.fromList []),
              (Vector.fromList [0.20000000000000001], Vector.fromList [0]),
              (Vector.fromList [0.074999999999999997, 0.22500000000000001], Vector.fromList [0, 1]),
              (Vector.fromList [0.97777777777777775, ~3.7333333333333334, 3.5555555555555554],
               Vector.fromList [0, 1, 2]),
              (Vector.fromList [2.9525986892242035, ~11.595793324188385, 9.8228928516994358,
                                ~0.29080932784636487],
               Vector.fromList [0, 1, 2, 3]),
              (Vector.fromList [2.8462752525252526, ~10.757575757575758, 8.9064227177434727,
                                0.27840909090909088, ~0.2735313036020583],
               Vector.fromList [0, 1, 2, 3, 4]),
              (Vector.fromList [0.091145833333333329, 0.44923629829290207, 0.65104166666666663,
                                ~0.322376179245283, 0.13095238095238096],
               Vector.fromList [0, 2, 3, 4, 5])],
     b = (Vector.fromList [0.091145833333333329, 0.44923629829290207, 0.65104166666666663,
                           ~0.322376179245283, 0.13095238095238096],
          Vector.fromList [0, 2, 3, 4, 5]),
     e = (Vector.fromList [0.0012326388888888888, ~0.0042527702905061394, 0.036979166666666667,
                           ~0.05086379716981132, 0.041904761904761903, ~0.025000000000000001],
          Vector.fromList [0, 2, 3, 4, 5, 6]),
     w = Vector.fromList
             [Vector.fromList [1.0, ~2.7854166666666669, 2.8861111111111111, ~1.0095486111111112],
              Vector.fromList [0.0, 0.0, 0.0, 0.0],
              Vector.fromList [0.0, 3.7879604672057501, ~5.6088649296196467, 2.2701407607067985],
              Vector.fromList [0.0, ~1.6875, 4.5, ~2.1614583333333335],
              Vector.fromList [0.0, ~0.25790094339622643, 1.2608490566037736, ~1.3253242924528301],
              Vector.fromList [0.0, 0.94285714285714284, ~3.038095238095238, 2.2261904761904763],
              Vector.fromList [0.0, 0.0, 0.0, 0.0]],
     fsal = true}

(* dst_i := x_i + h * sum_j cs_j k_(js_j),i, or h * sum without x. *)
fun lincomb (dst: real array, x: real array option, h: real, (cs, js): terms, ks: real array vector) =
    let
        val n = Array.length dst
        val m = Vector.length cs
        fun comp i =
            let
                fun loop (j, s) =
                    if j = m then s
                    else loop (j + 1, s + Vector.sub (cs, j) * Array.sub (Vector.sub (ks, Vector.sub (js, j)), i))
                val s = loop (0, 0.0)
            in
                Array.update (dst, i, case x of SOME xs => Array.sub (xs, i) + h * s | NONE => h * s)
            end
        fun all i = if i = n then () else (comp i; all (i + 1))
    in
        all 0; dst
    end

fun copy_into (dst: real array, src: real array) = Array.copy {src = src, dst = dst, di = 0}

fun reals_equal (a: real array, b: real array) =
    Array.length a = Array.length b andalso
    let val n = Array.length a
        fun loop i = i = n orelse (Real.== (Array.sub (a, i), Array.sub (b, i)) andalso loop (i + 1))
    in loop 0 end

fun bools_equal (a: bool array, b: bool array) =
    Array.length a = Array.length b andalso
    let val n = Array.length a
        fun loop i = i = n orelse (Array.sub (a, i) = Array.sub (b, i) andalso loop (i + 1))
    in loop 0 end

(* A stepper for tableau tab on states of dimension n:

     fn (der_fn, d, r, abstol, reltol, h, x, y, yout) => (yout, err, w)

   takes one step of size h from (x, y) into yout, with der_fn (t, y,
   dy) writing f(t, y) into dy and returning it.  d and r are the
   discrete state and regime flags the right-hand side is evaluated
   with (empty arrays for a model without them), used only to decide
   which stages can be reused.  err is the scaled error estimate, and w
   the stages followed by a copy of the result, for make_hinterp.  The
   stages, err and the copy are buffers of the stepper, overwritten by
   its next call. *)
fun make_stepper (tab: tableau, n: int) =
    let
        val {stages = s, c, a, b, e, fsal, ...} = tab
        val ks = Vector.tabulate (s, fn _ => Array.array (n, 0.0))
        val ytmp = Array.array (n, 0.0)
        val err = Array.array (n, 0.0)
        (* first-stage cache: k_1 holds f at the last start point; the
           last stage is to become k_1 of the next step *)
        val k1_valid = ref false
        val fsal_pending = ref false
        (* the last call *)
        val called = ref false
        val mx = ref 0.0
        val my0 = Array.array (n, 0.0)
        val my1 = Array.array (n, 0.0)
        val md = ref (Array.array (0, 0.0))
        val mr = ref (Array.array (0, false))
        val w = Vector.foldr (op ::) [my1] ks
        fun invalidate () = (k1_valid := false; fsal_pending := false)
        fun prepare (x, y, d, r) =
            if not (!called) then invalidate ()
            else if Real.== (x, !mx) andalso reals_equal (y, my0) andalso
                    reals_equal (d, !md) andalso bools_equal (r, !mr)
            then ()
            else if reals_equal (y, my1) andalso reals_equal (d, !md) andalso bools_equal (r, !mr)
            then (k1_valid := false; if fsal then fsal_pending := true else ())
            else invalidate ()
        fun stage (der_fn, t, yy, k) =
            let val v = der_fn (t, yy, k)
            in if v = k then () else copy_into (k, v) end
    in
        fn (der_fn, d: real array, r: bool array, abstol: real, reltol: real, h: real, x: real,
            y: real array, yout: real array) =>
           let
               val () = prepare (x, y, d, r)
               val () = if !fsal_pending then copy_into (Vector.sub (ks, 0), Vector.sub (ks, s - 1))
                        else if !k1_valid then ()
                        else stage (der_fn, x, y, Vector.sub (ks, 0))
               val () = (fsal_pending := false; k1_valid := true)
               fun stages i =
                   if i = s then ()
                   else (lincomb (ytmp, SOME y, h, Vector.sub (a, i), ks);
                         stage (der_fn, x + Vector.sub (c, i) * h, ytmp, Vector.sub (ks, i));
                         stages (i + 1))
               val () = stages 1
               val _ = lincomb (yout, SOME y, h, b, ks)
               val _ = lincomb (err, NONE, h, e, ks)
               val () = (called := true; mx := x; copy_into (my0, y); copy_into (my1, yout);
                         md := Array.tabulate (Array.length d, fn i => Array.sub (d, i));
                         mr := Array.tabulate (Array.length r, fn i => Array.sub (r, i)))
               val klast = Vector.sub (ks, s - 1)
               fun scale i =
                   if i = n then ()
                   else (Array.update (err, i, Array.sub (err, i) *
                                               (1.0 / ((abstol + reltol * Real.abs (Array.sub (klast, i))) + 1.0E~30)));
                         scale (i + 1))
               val () = scale 0
           in
               (yout, err, w)
           end
    end

(* The interpolant of tableau tab on states of dimension n:

     fn (h, w, x, y0) => fn theta => y(x + theta h)

   for a step of size h from (x, y0) by a stepper of make_stepper, whose
   stages and result are in w.  theta = 0 gives y0 and theta = 1 the
   result; other values use the dense output weights.  The value is a
   buffer of the interpolant, overwritten by its next use. *)
fun make_hinterp (tab: tableau, n: int) =
    let
        val {stages = s, w = wm, ...} = tab
        val out = Array.array (n, 0.0)
        val q = Vector.length (Vector.sub (wm, 0))
        fun weight (row, theta) =
            let fun loop (p, tp, acc) =
                    if p = q then acc
                    else loop (p + 1, tp * theta, acc + Vector.sub (row, p) * tp)
            in loop (0, theta, 0.0) end
    in
        fn (h: real, w: real array list, x: real, y0: real array) =>
           let
               val ks = Vector.fromList (List.take (w, s))
               val y1 = List.nth (w, s)
           in
               fn (theta: real) =>
                  if Real.== (theta, 0.0) then (copy_into (out, y0); out)
                  else if Real.== (theta, 1.0) then (copy_into (out, y1); out)
                  else
                      let
                          val ws = List.filter (fn (wi, _) => not (Real.== (wi, 0.0)))
                                               (List.tabulate (s, fn i => (weight (Vector.sub (wm, i), theta), i)))
                          val terms = (Vector.fromList (map #1 ws), Vector.fromList (map #2 ws))
                      in
                          lincomb (out, SOME y0, h, terms, ks)
                      end
           end
    end

end
