structure D = FunctionalHybridDynamics

val hused = ref 0.0
val seen = ref (0.0, 0.0)

(* Heun step for y' = -y with Euler embedded; error scaled as in rk.sml. *)
fun heun (h, abstol, reltol, y, yout) =
    let val y0 = Array.sub (y, 0)
        val k1 = ~y0
        val k2 = ~(y0 + h * k1)
        val yh = y0 + 0.5 * h * (k1 + k2)
        val ye = y0 + h * k1
        val sc = 1.0 / (abstol + reltol * Real.abs k2 + 1E~30)
    in hused := h; seen := (abstol, reltol);
       Array.update (yout, 0, yh);
       (yout, Array.fromList [(yh - ye) * sc], [])
    end

val contStepper = D.ContStepper (fn (ext, extev, h, abstol, reltol, x, y, yout) => heun (h, abstol, reltol, y, yout))
fun interp (h, w, x, y) = fn (theta: real) => y

val ext : real array = Array.fromList []
val f = D.integral (contStepper, interp, NONE, NONE, NONE, NONE, NONE)

fun loop (s, n) =
    if n = 0 then ()
    else case s of
             D.ContState (x, cx, y, _, _, _, cst) =>
             let val s' = f s
             in case s' of
                    D.ContState (x', _, y', _, _, _, _) =>
                    (print ("x = " ^ Real.toString x' ^ "  h used = " ^ Real.toString (!hused)
                            ^ "  x'-x = " ^ Real.toString (x' - x)
                            ^ "  y = " ^ Real.toString (Array.sub (y', 0))
                            ^ "  exp(-x) = " ^ Real.toString (Math.exp (~x')) ^ "\n");
                     loop (s', n - 1))
                  | _ => ()
             end
           | _ => ()

val () = print "-- ContState, y' = -y, h0 = 0.5 --\n"
val () = loop (D.ContState (0.0, 0.0, Array.fromList [1.0], ext, ext, Array.fromList [1.0],
                            D.Right {h = 0.5, cst = 0.5, r = 0.0, tevent = Real.posInf, hist = D.NoHistory}), 4)

(* Tolerances seen through adaptive_stepper and adaptive_regime_stepper. *)
val _ = D.adaptive_stepper (fn (ext, extev, h, abstol, reltol, x, y, yout) => heun (h, abstol, reltol, y, yout))
                           (ext, ext, 0.01, 0.0, Array.fromList [1.0], Array.fromList [1.0],
                            D.Right {h = 0.01, cst = 0.01, r = 0.0, tevent = Real.posInf, hist = D.NoHistory})
val () = print ("adaptive_stepper:        abstol = " ^ Real.toString (#1 (!seen)) ^ " reltol = " ^ Real.toString (#2 (!seen)) ^ "\n")
val _ = D.adaptive_regime_stepper (fn (d, r, ext, extev, h, abstol, reltol, x, y, yout) => heun (h, abstol, reltol, y, yout))
                           (ext, Array.fromList [true], ext, ext, 0.01, 0.0, Array.fromList [1.0], Array.fromList [1.0],
                            D.Right {h = 0.01, cst = 0.01, r = 0.0, tevent = Real.posInf, hist = D.NoHistory})
val () = print ("adaptive_regime_stepper: abstol = " ^ Real.toString (#1 (!seen)) ^ " reltol = " ^ Real.toString (#2 (!seen)) ^ "\n")
