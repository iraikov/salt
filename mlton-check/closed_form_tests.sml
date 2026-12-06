(* Property-based tests validating dynamics.sml's event-localization
   MATH against closed-form event times, independent of
   mlton-check/harness.sml's structural (step-scheduler->SML vs. dynamics.sml)
   comparison. Hand-constructs model_stepper/model_condition/
   model_response values directly against a trivial linear-drift RHS
   (dx/dt = a, integrated exactly in closed form -- no RK library, no
   truncation error) so the only source of discrepancy between a
   detected event time and its closed-form t* = (c - x0) / a is the
   root-localization machinery itself: thr2, FindRoot.brent (via
   event_rootval/regime_rootval), and csum's compensated summation.

   Uses a constant step size h0 = maxstep (dynamics.sml's default 0.5)
   throughout: with zero step error, the controller's accept branch
   computes h_next = max(min(2.0*h_prev, maxstep), float_eps), so
   starting at h0 = maxstep keeps h fixed at exactly maxstep for every
   step -- this makes each step's start/end x values exactly
   x0 + k*h0, so a condition threshold c can be placed at an exact,
   predictable fraction of a step by construction, without any
   step-size "settling" phase.

   See hybrid-semantics-testing-plan.md (memory bank, project
   Scheme_Hybrid_Dynamical_Systems), section 2.

   Achieved accuracy (observed on first run, all 35 cases): every
   detected crossing time matched its closed-form t* exactly
   (Real.toString showed identical digits, well inside the
   16*float_eps*max(|t*|,1.0) tolerance below) -- for this base-2-exact
   h0/theta grid, root-localization introduces no observable error
   beyond what Real.toString's 12-digit default rounding would hide
   anyway. *)

structure D = FunctionalHybridDynamics

val failures = ref 0
val total = ref 0

fun report (name, ok) =
    (total := !total + 1;
     print (name ^ ": " ^ (if ok then "PASS\n" else "FAIL\n"));
     if not ok then failures := !failures + 1 else ())

val fe = D.float_eps
val h0 = 0.5                   (* == dynamics.sml's default maxstep *)

fun tol t = 16.0 * fe * Real.max (Real.abs t, 1.0)
fun closeEnough (actual, expected) = Real.abs (actual - expected) <= tol expected

val ext : real array = Array.fromList []
val extev : real array = Array.fromList []

fun mkController h = D.Right {h = h, cst = h, r = 0.0, tevent = Real.posInf, hist = D.NoHistory}

(* ================= EVENT shape (EventStepper) ================= *)

(* dx/dt = a, integrated exactly -- no RK stepper, no truncation
   error. *)
fun linearEventStepper a =
    D.EventStepper (fn (ext, extev, h, abstol, reltol, x, y, yout) =>
        (Array.update (yout, 0, Array.sub (y, 0) + a * h);
         (yout, Array.fromList [0.0], [])))

fun linearInterp a (h: real, w: real array list, x: real, y: real array) =
    fn (theta: real) => Array.fromList [Array.sub (y, 0) + a * theta * h]

(* g(x) = x - !cRef; a mutable ref so tests can share the "current
   threshold" between building the initial state's e array and the
   condition function passed to D.integral. *)
fun linearCond cRef =
    D.SCondition (fn (x, y, e, ext, extev, enext) =>
        (Array.update (enext, 0, x - !cRef); enext))

(* g1(x) = x - !c1Ref, g2(x) = x - !c2Ref, two independent linear
   conditions sharing one event_state array -- for the
   near-simultaneous multi-condition test. *)
fun twoLinearCond (c1Ref, c2Ref) =
    D.SCondition (fn (x, y, e, ext, extev, enext) =>
        (Array.update (enext, 0, x - !c1Ref);
         Array.update (enext, 1, x - !c2Ref);
         enext))

(* g(x) = (x - t0)^2 -- touches zero at t0 without changing sign;
   t0 is deliberately placed strictly inside a step (never sampled at
   a step endpoint), so every sampled value is strictly positive. *)
fun tangentCond t0 =
    D.SCondition (fn (x, y, e, ext, extev, enext) =>
        (Array.update (enext, 0, (x - t0) * (x - t0)); enext))

fun identityResponse () =
    D.SResponse (fn (x, y, e, ext, extev, y_out) =>
        (Array.copy {src = y, dst = y_out, di = 0}; y_out))

fun eventRootOf (D.EventState (_, _, _, _, _, _, _, _, _, _, root)) = root
fun eventXOf   (D.EventState (x, _, _, _, _, _, _, _, _, _, _)) = x

fun buildEventInitial (x0, e0) =
    D.EventState (x0, 0.0, Array.fromList [x0], e0,
                  ext, extev, Array.fromList [x0], Array.fromList [x0],
                  Array.fromList (List.tabulate (Array.length e0, fn _ => 0.0)),
                  mkController h0, D.RootBefore)

(* Steps until root becomes RootFound (returning the state's x and the
   crossing index at that instant -- dynamics.sml's RootFound-arriving
   states already carry the refined crossing x in their x field, see
   regime_rootval/event_rootval) or maxSteps is exhausted (NONE). *)
fun runEvent (f, s0, maxSteps) =
    let fun loop (s, n) =
            case eventRootOf s of
                D.RootFound (i, _) => SOME (eventXOf s, i)
              | _ => if n <= 0 then NONE else loop (f s, n - 1)
    in loop (s0, maxSteps) end

fun eventIntegral (a, cond, response) =
    D.integral (linearEventStepper a, linearInterp a, SOME cond,
                SOME response, NONE, NONE, NONE)

(* ---- 1: ordinary crossing, closed form t* = (c - x0) / a ---- *)
fun test_ordinary_crossing () =
    let
        val a = 1.0
        val x0 = 0.0
        val c = 0.5 * a * h0          (* mid-step: theta = 0.5 *)
        val tstar = (c - x0) / a
        val cRef = ref c
        val f = eventIntegral (a, linearCond cRef, identityResponse ())
        val s0 = buildEventInitial (x0, Array.fromList [x0 - c])
    in
        case runEvent (f, s0, 10) of
            SOME (x, i) =>
            report ("closed-form EVENT ordinary crossing: detected t = "
                    ^ Real.toString x ^ ", expected t* = " ^ Real.toString tstar,
                    i = 0 andalso closeEnough (x, tstar))
          | NONE => report ("closed-form EVENT ordinary crossing: no event detected", false)
    end

(* ---- 2: no crossing ---- *)
fun test_no_crossing () =
    let
        val a = 1.0
        val x0 = 0.0
        val c = ~100.0                (* c - x0 and a have opposite signs *)
        val cRef = ref c
        val f = eventIntegral (a, linearCond cRef, identityResponse ())
        val s0 = buildEventInitial (x0, Array.fromList [x0 - c])
    in
        report ("closed-form EVENT no crossing when sign(a) <> sign(c - x0)",
                not (isSome (runEvent (f, s0, 200))))
    end

(* ---- 3: phase sweep -- Near / Far / Mid at controlled theta ---- *)
fun test_phase_sweep () =
    let
        val a = 1.0
        val x0 = 0.0

        fun runAt (c, label) =
            let
                val cRef = ref c
                val f = eventIntegral (a, linearCond cRef, identityResponse ())
                val s0 = buildEventInitial (x0, Array.fromList [x0 - c])
                val tstar = (c - x0) / a
            in
                case runEvent (f, s0, 10) of
                    SOME (x, i) =>
                    report ("closed-form EVENT phase sweep " ^ label
                            ^ ": detected t = " ^ Real.toString x
                            ^ ", expected t* = " ^ Real.toString tstar,
                            i = 0 andalso closeEnough (x, tstar))
                  | NONE => report ("closed-form EVENT phase sweep " ^ label ^ ": no event detected", false)
            end

        val thetas = [0.0001, 0.001, 0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99, 0.999, 0.9999]
    in
        runAt (x0, "Near (theta=0)");
        runAt (x0 + a * h0, "Far (theta=1)");
        List.app (fn theta =>
                     runAt (x0 + a * h0 * theta, "Mid (theta=" ^ Real.toString theta ^ ")"))
                 thetas
    end

(* ---- 4: tangential condition never fires ---- *)
fun test_tangential () =
    let
        val a = 1.0
        val x0 = 0.0
        val t0 = 0.25 * h0            (* strictly inside the first step *)
        val f = eventIntegral (a, tangentCond t0, identityResponse ())
        val s0 = buildEventInitial (x0, Array.fromList [(x0 - t0) * (x0 - t0)])
    in
        report ("closed-form EVENT tangential condition (touches, does not cross) never fires",
                not (isSome (runEvent (f, s0, 20))))
    end

(* ---- 5: near-simultaneous multi-condition crossing ---- *)
fun test_near_simultaneous () =
    let
        val a = 1.0
        val x0 = 0.0
        val cMid = 0.5 * a * h0

        fun runWith (c1, c2, label) =
            let
                val c1Ref = ref c1
                val c2Ref = ref c2
                val f = eventIntegral (a, twoLinearCond (c1Ref, c2Ref), identityResponse ())
                val s0 = buildEventInitial (x0, Array.fromList [x0 - c1, x0 - c2])
            in
                runEvent (f, s0, 10)
            end

        fun checkK k =
            let
                val c1 = cMid
                val c2 = cMid + real k * fe
                val expectedIndex = if k = 0 then 1 else 0 (* tie -> higher index wins, see event_rootval's foldl + posdetect's cons order *)
                val r1 = runWith (c1, c2, "")
                val r2 = runWith (c1, c2, "")
                fun sameResult (SOME (x1, i1), SOME (x2, i2)) = Real.== (x1, x2) andalso i1 = i2
                  | sameResult (NONE, NONE) = true
                  | sameResult _ = false
            in
                report ("closed-form EVENT near-simultaneous crossing k=" ^ Int.toString k
                        ^ " deterministic across repeated runs", sameResult (r1, r2));
                case r1 of
                    SOME (_, i) =>
                    report ("closed-form EVENT near-simultaneous crossing k=" ^ Int.toString k
                            ^ ": earlier (or, at k=0, higher-index tie-break) condition wins, got index " ^ Int.toString i,
                            i = expectedIndex)
                  | NONE => report ("closed-form EVENT near-simultaneous crossing k=" ^ Int.toString k
                                     ^ ": no event detected", false)
            end

        (* swap which threshold is earlier, to confirm the winner tracks
           time, not a fixed index *)
        fun checkSwapped () =
            let
                val c1 = cMid + fe     (* index 0 crosses later *)
                val c2 = cMid          (* index 1 crosses earlier *)
            in
                case runWith (c1, c2, "") of
                    SOME (_, i) => report ("closed-form EVENT near-simultaneous crossing: winner tracks time, not index (index 1 earlier)", i = 1)
                  | NONE => report ("closed-form EVENT near-simultaneous crossing (swapped): no event detected", false)
            end
    in
        List.app checkK [0, 1, 10, 1000];
        checkSwapped ()
    end

(* ================= REGIME shape (RegimeStepper) ================= *)
(* Same linear-drift base case, wrapped in the trivial single-regime
   RegimeStepper/RegimeCondition/RegimeResponse shape -- exercises
   RegimeStepper's code path, the shape the plan's motivating bug lived
   in one clause of but not the other. d/r are present but inert
   (fdiscrete = NONE, fregime = identity). *)

fun linearRegimeStepper a =
    D.RegimeStepper (fn (d, r, ext, extev, h, reltol, abstol, x, y, yout) =>
        (Array.update (yout, 0, Array.sub (y, 0) + a * h);
         (yout, Array.fromList [0.0], [])))

fun linearRegimeCond cRef =
    D.RegimeCondition (fn (x, y, e, d, r, ext, extev, enext) =>
        (Array.update (enext, 0, x - !cRef); enext))

fun identityRegimeResponse () =
    D.RegimeResponse (fn (x, y, e, d, r, ext, extev, y_out) =>
        (Array.copy {src = y, dst = y_out, di = 0}; y_out))

val emptyDsc : real array = Array.fromList []
val emptyRegime : bool array = Array.fromList []

fun regimeRootOf (D.RegimeState (_, _, _, _, _, _, _, _, _, _, _, _, root)) = root
fun regimeXOf   (D.RegimeState (x, _, _, _, _, _, _, _, _, _, _, _, _)) = x

fun buildRegimeInitial (x0, e0) =
    D.RegimeState (x0, 0.0, Array.fromList [x0], e0, emptyDsc, emptyRegime,
                   ext, extev, Array.fromList [x0], Array.fromList [x0],
                   Array.fromList (List.tabulate (Array.length e0, fn _ => 0.0)),
                   mkController h0, D.RootBefore)

fun runRegime (f, s0, maxSteps) =
    let fun loop (s, n) =
            case regimeRootOf s of
                D.RootFound (i, _) => SOME (regimeXOf s, i)
              | _ => if n <= 0 then NONE else loop (f s, n - 1)
    in loop (s0, maxSteps) end

fun regimeIntegral (a, cond, response) =
    D.integral (linearRegimeStepper a, linearInterp a, SOME cond,
                SOME response, NONE, NONE, SOME (fn (e, r) => r))

fun test_regime_ordinary_crossing () =
    let
        val a = 1.0
        val x0 = 0.0
        val c = 0.5 * a * h0
        val tstar = (c - x0) / a
        val cRef = ref c
        val f = regimeIntegral (a, linearRegimeCond cRef, identityRegimeResponse ())
        val s0 = buildRegimeInitial (x0, Array.fromList [x0 - c])
    in
        case runRegime (f, s0, 10) of
            SOME (x, i) =>
            report ("closed-form REGIME ordinary crossing: detected t = "
                    ^ Real.toString x ^ ", expected t* = " ^ Real.toString tstar,
                    i = 0 andalso closeEnough (x, tstar))
          | NONE => report ("closed-form REGIME ordinary crossing: no event detected", false)
    end

fun test_regime_phase_sweep () =
    let
        val a = 1.0
        val x0 = 0.0

        fun runAt (c, label) =
            let
                val cRef = ref c
                val f = regimeIntegral (a, linearRegimeCond cRef, identityRegimeResponse ())
                val s0 = buildRegimeInitial (x0, Array.fromList [x0 - c])
                val tstar = (c - x0) / a
            in
                case runRegime (f, s0, 10) of
                    SOME (x, i) =>
                    report ("closed-form REGIME phase sweep " ^ label
                            ^ ": detected t = " ^ Real.toString x
                            ^ ", expected t* = " ^ Real.toString tstar,
                            i = 0 andalso closeEnough (x, tstar))
                  | NONE => report ("closed-form REGIME phase sweep " ^ label ^ ": no event detected", false)
            end

        val thetas = [0.0001, 0.001, 0.01, 0.5, 0.99, 0.999, 0.9999]
    in
        runAt (x0, "Near (theta=0)");
        runAt (x0 + a * h0, "Far (theta=1)");
        List.app (fn theta =>
                     runAt (x0 + a * h0 * theta, "Mid (theta=" ^ Real.toString theta ^ ")"))
                 thetas
    end

(* ================= Shared buffers in the root search ================= *)
(* The runtime's interpolant (rk.sml's hinterp) returns the same buffer on
   every call; sharedInterp does the same. *)

val sharedBuf : real array = Array.array (1, 0.0)
fun sharedInterp a (h: real, w: real array list, x: real, y: real array) =
    fn (theta: real) => (Array.update (sharedBuf, 0, Array.sub (y, 0) + a * theta * h); sharedBuf)

fun eventYOf (D.EventState (_, _, y, _, _, _, _, _, _, _, _)) = y
fun eventEOf (D.EventState (_, _, _, e, _, _, _, _, _, _, _)) = e

fun runEventState (f, s0, maxSteps) =
    let fun loop (s, n) =
            case eventRootOf s of
                D.RootFound _ => SOME s
              | _ => if n <= 0 then NONE else loop (f s, n - 1)
    in loop (s0, maxSteps) end

fun sharedIntegral (a, cond) =
    D.integral (linearEventStepper a, sharedInterp a, SOME cond,
                SOME (identityResponse ()), NONE, NONE, NONE)

(* Two Mid crossings in one step, the earlier one at the higher index (so
   it is located first): the located state must belong to the located
   time (y = x, since y' = 1 from y = x = 0). *)
fun test_two_mid_state () =
    let
        val f = sharedIntegral (1.0, twoLinearCond (ref (0.6 * h0), ref (0.4 * h0)))
        val s0 = buildEventInitial (0.0, Array.fromList [~0.6 * h0, ~0.4 * h0])
    in
        case runEventState (f, s0, 10) of
            SOME s =>
            report ("shared buffers: two Mid crossings, located state matches located time: x = "
                    ^ Real.toString (eventXOf s) ^ ", y = " ^ Real.toString (Array.sub (eventYOf s, 0)),
                    closeEnough (Array.sub (eventYOf s, 0), eventXOf s)
                    andalso closeEnough (eventXOf s, 0.4 * h0))
          | NONE => report ("shared buffers: two Mid crossings: no event detected", false)
    end

(* A Near crossing at index 0 wins over a Mid crossing at index 1 that is
   located first: the state keeps the end-of-step threshold values, so
   e[1] = x0 + h0 - c1. *)
fun test_near_after_mid_thresholds () =
    let
        val c1 = 0.4 * h0
        val f = sharedIntegral (1.0, twoLinearCond (ref 0.0, ref c1))
        val s0 = buildEventInitial (0.0, Array.fromList [0.0, ~c1])
    in
        case runEventState (f, s0, 10) of
            SOME s =>
            report ("shared buffers: Near after Mid keeps end-of-step thresholds: e[1] = "
                    ^ Real.toString (Array.sub (eventEOf s, 1)) ^ ", expected " ^ Real.toString (h0 - c1),
                    closeEnough (Array.sub (eventEOf s, 1), h0 - c1))
          | NONE => report ("shared buffers: Near after Mid: no event detected", false)
    end

val () = test_ordinary_crossing ()
val () = test_no_crossing ()
val () = test_phase_sweep ()
val () = test_tangential ()
val () = test_near_simultaneous ()
val () = test_regime_ordinary_crossing ()
val () = test_regime_phase_sweep ()
val () = test_two_mid_state ()
val () = test_near_after_mid_thresholds ()

val () = print ("\n" ^ Int.toString (!total) ^ " cases, "
                ^ Int.toString (!total - !failures) ^ " passed, "
                ^ Int.toString (!failures) ^ " failed\n")

val () = OS.Process.exit (if !failures = 0 then OS.Process.success else OS.Process.failure)
