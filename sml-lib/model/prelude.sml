
functor ModelPreludeFn (val n: int) =
struct

open Real
open Math
open Dynamics
         
structure RKArrayState =
struct

type state = RealArrayState.state
fun copy (x,y) = RealArrayState.unop (fn(x) => x) x y
fun state () = RealArrayState.state n
fun scale (a,b,y) = RealArrayState.unop (fn(x) => Real.* (a, x)) b y
fun sum (a,b,y) = RealArrayState.binop Real.+ a b y 
fun mul (a,b,y) = RealArrayState.binop Real.* a b y 
fun apply (f,x,y) = RealArrayState.unop f x y
fun equal (a,b) =
    let val n = RealArrayState.length a
        fun loop i = i = n orelse (Real.== (RealArrayState.getindex (a, i), RealArrayState.getindex (b, i))
                                   andalso loop (Int.+ (i, 1)))
    in n = RealArrayState.length b andalso loop 0 end
val show = RealArrayState.show
end

fun make_real_state n = RealArrayState.state n
fun make_bool_state n = BoolArrayState.state n
                                             
fun make_real_initial (n, f: RealArrayState.state -> RealArrayState.state) =
  fn () => f(RealArrayState.state n)
val empty_real_initial: RealArrayState.state = RealArrayState.state 0
fun make_ext (n, f) = let val a = RealArrayState.state n in fn () => f(a) end
fun make_dresponse (n, f) = fn (x,y,e,d) => f(x,y,e,d,RealArrayState.state n)
fun make_transition (n, f) = fn (e,r) => f(e,r,BoolArrayState.state n)
fun make_cond (p, fld, f) = f
fun make_regime_cond (p, fld, f) = f

structure RungeKutta = RungeKuttaFn(structure S = RKArrayState)
open RungeKutta

val getindex = Unsafe.Array.sub
val setindex = Unsafe.Array.update

(* The steppers of RungeKutta, reusing stages between steps.  A model
   without regimes uses make_stepper_<solver>; a model with regimes uses
   make_regime_stepper_<solver>, given a function from its closure to its
   discrete state and regime flags, which decide whether stages can be
   reused. *)
fun make_stepper_rkdp deriv =
  fn (clos: 'a, h, abstol, reltol, x, y, yout) => (cerkdp (deriv clos)) (abstol,reltol,h) (x,y,yout) 

fun make_stepper_rkoz5 deriv =
  fn (clos: 'a, h, abstol, reltol, x, y, yout) => (cerkoz5 (deriv clos)) (abstol,reltol,h) (x,y,yout) 

fun make_stepper_rkoz4 deriv =
  fn (clos: 'a, h, abstol, reltol, x, y, yout) => (cerkoz4 (deriv clos)) (abstol,reltol,h) (x,y,yout) 

fun make_stepper_rkoz3 deriv =
  fn (clos: 'a, h, abstol, reltol, x, y, yout) => (cerkoz3 (deriv clos)) (abstol,reltol,h) (x,y,yout) 

fun regime_stepper stepper (deriv, discrete) =
  fn (clos: 'a, h, abstol, reltol, x, y, yout) =>
     (stepper (deriv clos) (discrete clos)) (abstol,reltol,h) (x,y,yout)

fun make_regime_stepper_rkdp args = regime_stepper cerkdp_dr args
fun make_regime_stepper_rkoz5 args = regime_stepper cerkoz5_dr args
fun make_regime_stepper_rkoz4 args = regime_stepper cerkoz4_dr args
fun make_regime_stepper_rkoz3 args = regime_stepper cerkoz3_dr args

(* DOPRI5 with floating-point coefficients (FloatRungeKutta), reusing
   stages between steps as the RungeKutta steppers do.  A model without regimes uses
   make_stepper_fdp; a model with regimes uses make_regime_stepper_fdp,
   given a function from its closure to its discrete state and regime
   flags, which decide whether stages can be reused. *)
fun make_stepper_fdp deriv =
  let
      val solver = FloatRungeKutta.make_stepper (FloatRungeKutta.dopri5, n)
      val nod = Array.array (0, 0.0)
      val nor = Array.array (0, false)
  in
      fn (clos: 'a, h, abstol, reltol, x, y, yout) => solver (deriv clos, nod, nor, abstol, reltol, h, x, y, yout)
  end

fun make_regime_stepper_fdp (deriv, discrete) =
  let
      val solver = FloatRungeKutta.make_stepper (FloatRungeKutta.dopri5, n)
  in
      fn (clos: 'a, h, abstol, reltol, x, y, yout) =>
         let val (d, r) = discrete clos
         in solver (deriv clos, d, r, abstol, reltol, h, x, y, yout) end
  end

val interp_fdp = FloatRungeKutta.make_hinterp (FloatRungeKutta.dopri5, n)

val prioq_insert      = SignalQueue.insert                                                         
val prioq_empty       = SignalQueue.empty                                                         
val prioq_findMinDflt = SignalQueue.findMinDflt
                   
end
