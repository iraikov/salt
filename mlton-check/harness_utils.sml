(* Utility functions for the numeric validation harness. Deliberately
   compiled BEFORE dynamics.mlb/open_dynamics.sml in harness.mlb --
   dynamics.sml does `open Real` / `open Math` at FunctionalHybridDynamics's
   own top level (not scoped to an inner structure), so `open Dynamics`
   later shadows the default overloaded +/-/>= with Real's monomorphic
   versions for the rest of the compilation unit. Keeping int-arithmetic
   helpers here, ahead of that `open`, avoids the resulting int/real
   unification errors. *)

fun maxAbsDiff (a: real array, b: real array) =
    let
        val n = Int.min (Array.length a, Array.length b)
        fun loop (i, acc) =
            if i >= n then acc
            else loop (i + 1,
                       Real.max (acc, Real.abs (Real.- (Array.sub (a, i), Array.sub (b, i)))))
    in
        loop (0, 0.0)
    end

fun showArr (a: real array) =
    String.concatWith " " (List.tabulate (Array.length a, fn i => Real.toString (Array.sub (a, i))))

fun report (name, diff, tol) =
    print (name ^ ": max abs diff = " ^ Real.toString diff
           ^ (if diff <= tol then "  PASS\n" else "  FAIL\n"))

fun iterate (f, s, 0) = s
  | iterate (f, s, n : int) = iterate (f, f s, n - 1)
