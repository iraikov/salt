(* Standalone unit tests for the numerical event-classification
   primitives in dynamics.sml -- thr2, posdetect, fixthr, fixthr_s,
   resthr -- independent of any ODE integration. See
   dynamics_unit_test.mlb for the build recipe and
   hybrid-semantics-testing-plan.md (memory bank, project
   Scheme_Hybrid_Dynamical_Systems) for the rationale. Plain
   print-based PASS/FAIL harness, no external test framework, matching
   this codebase's existing convention (tests/run.scm). *)

structure D = FunctionalHybridDynamics

val failures = ref 0
val total = ref 0

fun report (name, ok) =
    (total := !total + 1;
     print (name ^ ": " ^ (if ok then "PASS\n" else "FAIL\n"));
     if not ok then failures := !failures + 1 else ())

(* ---- thr2 ---- *)

fun showTernary NONE = "NONE"
  | showTernary (SOME (D.Near i)) = "SOME (Near " ^ Int.toString i ^ ")"
  | showTernary (SOME (D.Mid i))  = "SOME (Mid " ^ Int.toString i ^ ")"
  | showTernary (SOME (D.Far i))  = "SOME (Far " ^ Int.toString i ^ ")"

fun eqTernary (NONE, NONE) = true
  | eqTernary (SOME (D.Near a), SOME (D.Near b)) = a = b
  | eqTernary (SOME (D.Mid a),  SOME (D.Mid b))  = a = b
  | eqTernary (SOME (D.Far a),  SOME (D.Far b))  = a = b
  | eqTernary _ = false

fun checkThr2 (name, i, v1, v2, expected) =
    let val actual = D.thr2 (i, v1, v2)
    in
        report (name ^ "  [thr2(" ^ Int.toString i ^ ", " ^ Real.toString v1
                ^ ", " ^ Real.toString v2 ^ ") = " ^ showTernary actual
                ^ ", expected " ^ showTernary expected ^ "]",
                eqTernary (actual, expected))
    end

val fe = D.float_eps

fun test_thr2 () =
    (checkThr2 ("thr2 01 ordinary crossing (-,+)",      0, ~1.0, 1.0, SOME (D.Mid 0));
     checkThr2 ("thr2 02 (-,0)",                          0, ~1.0, 0.0, SOME (D.Far 0));
     checkThr2 ("thr2 03 (0,+)",                          0, 0.0, 1.0,  SOME (D.Near 0));
     checkThr2 ("thr2 04 falling (+,-) is NONE",          0, 1.0, ~1.0, NONE);
     checkThr2 ("thr2 05 falling (+,0) is NONE",          0, 1.0, 0.0,  NONE);
     checkThr2 ("thr2 06 falling (0,-) is NONE",          0, 0.0, ~1.0, NONE);
     checkThr2 ("thr2 07 no change (+,+) is NONE",        0, 1.0, 1.0,  NONE);
     checkThr2 ("thr2 08 no change (-,-) is NONE",        0, ~1.0, ~1.0, NONE);
     checkThr2 ("thr2 09 no change (0,0) is NONE",        0, 0.0, 0.0,  NONE);
     checkThr2 ("thr2 10a |v1| strictly > float_eps -> Mid",
                0, ~2.0 * fe, 1.0, SOME (D.Mid 0));
     checkThr2 ("thr2 10b |v1| strictly < float_eps -> Near",
                0, ~0.5 * fe, 1.0, SOME (D.Near 0));
     checkThr2 ("thr2 10c |v1| = float_eps exactly (Real.> is strict) -> Near",
                0, ~fe, 1.0, SOME (D.Near 0));
     checkThr2 ("thr2 11 negative zero: Real.sign(~0.0) = 0, same as 0.0 -> Near",
                0, ~0.0, 1.0, SOME (D.Near 0)))

(* ---- posdetect ---- *)

(* Compares the *set* of (index, tag) pairs a posdetect result
   represents, not list order -- posdetect's underlying vfoldi2 walks
   indices ascending but conses each new hit onto the front, so the
   returned list order (descending index among hits) is an
   implementation detail of the fold, not part of the primitive's
   contract. *)

fun tagOf (D.Near i) = ("Near", i)
  | tagOf (D.Mid i)  = ("Mid", i)
  | tagOf (D.Far i)  = ("Far", i)

fun resultTags lst = List.map (fn (t, _, _) => tagOf t) lst

fun sameSet (a, b) =
    length a = length b
    andalso List.all (fn x => List.exists (fn y => x = y) b) a
    andalso List.all (fn y => List.exists (fn x => x = y) a) b

fun checkPosdetect (name, x, e, x', e', excl, expectedTags) =
    let val actual = resultTags (D.posdetect (x, e, x', e', excl))
        val ok = sameSet (actual, expectedTags)
        fun showTags ts = String.concatWith ", "
            (map (fn (s,i) => s ^ " " ^ Int.toString i) ts)
    in
        report (name ^ "  [got {" ^ showTags actual ^ "}, expected {"
                ^ showTags expectedTags ^ "}]", ok)
    end

fun arr xs = Array.fromList xs

fun test_posdetect () =
    let
        (* three components: 0 crosses (-,+) Mid, 1 stays (+,+) NONE,
           2 crosses (-,0) Far *)
        val e  = arr [~1.0, 1.0, ~1.0]
        val e' = arr [1.0, 1.0, 0.0]
    in
        checkPosdetect ("posdetect aggregates exactly the classified components",
                        0.0, e, 1.0, e', NONE, [("Mid", 0), ("Far", 2)]);
        checkPosdetect ("posdetect excl skips the excluded index even if it would classify",
                        0.0, e, 1.0, e', SOME 0, [("Far", 2)]);
        checkPosdetect ("posdetect excl skips a different index, others unaffected",
                        0.0, e, 1.0, e', SOME 2, [("Mid", 0)]);
        checkPosdetect ("posdetect: zero-length step (x'=x) returns [] unconditionally",
                        1.0, e, 1.0, e', NONE, []);
        checkPosdetect ("posdetect: negative-length step (x'<x) returns [] unconditionally",
                        1.0, e, 0.5, e', NONE, []);
        checkPosdetect ("posdetect: no components classify -> []",
                        0.0, arr [1.0, 1.0], 1.0, arr [1.0, 1.0], NONE, [])
    end

(* ---- fixthr / fixthr_s / resthr ---- *)

fun test_fixthr () =
    (report ("fixthr_s zeroes a value exactly at float_eps (strict >)",
             Real.== (D.fixthr_s fe, 0.0));
     report ("fixthr_s zeroes a value strictly below float_eps",
             Real.== (D.fixthr_s (0.5 * fe), 0.0));
     report ("fixthr_s passes through a value strictly above float_eps unchanged",
             Real.== (D.fixthr_s (2.0 * fe), 2.0 * fe));
     report ("fixthr_s zeroes a negative value at the boundary (uses abs)",
             Real.== (D.fixthr_s (~0.5 * fe), 0.0));
     report ("fixthr_s passes through a negative value above the boundary",
             Real.== (D.fixthr_s (~2.0 * fe), ~2.0 * fe));
     let
         val v = arr [fe, 0.5 * fe, 2.0 * fe, ~2.0 * fe, 0.0]
         val v' = D.fixthr v
     in
         report ("fixthr zeroes exactly the sub-float_eps entries of a mixed array",
                 Real.== (Array.sub (v', 0), 0.0)
                 andalso Real.== (Array.sub (v', 1), 0.0)
                 andalso Real.== (Array.sub (v', 2), 2.0 * fe)
                 andalso Real.== (Array.sub (v', 3), ~2.0 * fe)
                 andalso Real.== (Array.sub (v', 4), 0.0))
     end;
     let
         val v = arr [1.0, 2.0, 3.0]
         val v' = D.resthr (v, 1)
     in
         report ("resthr zeroes exactly the given index, others untouched",
                 Real.== (Array.sub (v', 0), 1.0)
                 andalso Real.== (Array.sub (v', 1), 0.0)
                 andalso Real.== (Array.sub (v', 2), 3.0))
     end)

(* ---- controller ---- *)

(* A rejected step is retried with a smaller step than the one attempted,
   even when the controller's stored step size is larger (an owed
   remainder after a crossing). *)
fun test_controller () =
    let
        val prev = D.Right {h = 0.4, cst = 0.4, r = 0.0, tevent = Real.posInf}
        val h = 0.001
        val y = arr [0.0]
        val expected = 0.9 * Math.pow (4.0, ~0.25) * h
    in
        case D.controller (1E~6, 1E~3) (h, y, [], arr [4.0], prev) of
            D.Left {h = h', ...} =>
            report ("controller: retry after rejection is shorter than the attempted step ("
                    ^ Real.toString h' ^ ")",
                    h' < h andalso Real.abs (h' - expected) <= 1E~18)
          | D.Right _ => report ("controller: a scaled error of 4 is rejected", false)
    end

val () = test_thr2 ()
val () = test_posdetect ()
val () = test_fixthr ()
val () = test_controller ()

val () = print ("\n" ^ Int.toString (!total) ^ " cases, "
                ^ Int.toString (!total - !failures) ^ " passed, "
                ^ Int.toString (!failures) ^ " failed\n")

val () = OS.Process.exit (if !failures = 0 then OS.Process.success else OS.Process.failure)
