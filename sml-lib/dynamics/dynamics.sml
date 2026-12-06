(*

Definitions for numerical simulations of functional hybrid dynamical
systems.  modeling and simulation of systems that can be described by
ordinary differential equations (ODEs) or differential-algebraic
equations (DAEs) with discontinuities that are represented as
conditional equations.

*)

structure FunctionalHybridDynamics =
struct

structure SignalMath =
struct

open Real
open Math

val float_eps = 1E~15

fun fpeq (a, b, epsilon) =
  let val a_abs = abs a
      val b_abs = abs b
  in
      abs(a - b) <= (if a_abs > b_abs then b_abs else a_abs) * epsilon
  end

fun fpgt (a, b, epsilon) =
  let val a_abs = abs a
      val b_abs = abs b
  in
      (a - b) > (if a_abs < b_abs then b_abs else a_abs) * epsilon
  end

fun fplt (a, b, epsilon) =
  let val a_abs = abs a
      val b_abs = abs b
  in
      (b - a) > (if a_abs < b_abs then b_abs else a_abs) * epsilon
  end

val signal_sign = sign
val signal_eqnum = fpeq
val signal_neg = op ~
val signal_add = op +
val signal_sub = op -
val signal_mul = op *
val signal_div = op /
val signal_pow = pow

val signal_sin = sin
val signal_cos = cos
val signal_cosh = cosh
val signal_tanh = tanh
val signal_ln = ln
val signal_exp = exp

val signal_max = max
val signal_min = min
fun signal_gt (a, b)  = fpgt(a, b, float_eps)
fun signal_gte (a, b) = fpeq(a, b, float_eps) orelse fpgt(a, b, float_eps)
fun signal_lt (a, b)  = fplt(a, b, float_eps)
fun signal_lte (a, b) = fpeq(a, b, float_eps) orelse fplt(a, b, float_eps)

fun signal_heaviside (x) =
    if x < 0.0 then 0.0 else 1.0

end

open Real
open Math
open SignalMath

val controller_debug = false
val debug = false

val B = Printf.B
val I = Printf.I
val R = Printf.R
val RA = Printf.RSeq Array.foldr
val ` = Printf.`
val $ = Printf.$

type regime_state  = bool array
type dsc_state     = real array
type event_state   = real array
type cont_state    = real array
type external_state = real array
type externalev_state = real array

val maxiter = 100
val abstol  = ref (SOME (1E~6))
val reltol  = ref (SOME (1E~3))
val maxstep = ref 0.5

datatype ('a, 'b) either = Left of 'a | Right of 'b
datatype ('a, 'b, 'c) ternary = Near of 'a | Mid of 'b | Far of 'c

(* The error history of a controller of the PI or digital filter
   family (see step_controller): for a PI controller, the error norm of
   the last accepted step; for a filter, the error measures c1, c2 and
   the step-size ratios rho1, rho2 of the last two accepted steps; for
   both, whether the last attempt was rejected.  NoHistory is a fresh
   history; the rcl controller (controller) keeps none. *)
datatype controller_history =
         NoHistory
       | PIHistory of {err_prev: real, after_reject: bool}
       | FilterHistory of {c1: real, c2: real, rho1: real, rho2: real, after_reject: bool}

type controller_state' = {h: real, cst: real, r: real, tevent: real, hist: controller_history}
type controller_state = (controller_state', controller_state') either

fun controller_h (x: controller_state as Left {h,...}) = h
  | controller_h (x: controller_state as Right {h,...}) = h

fun controller_r (x: controller_state as Left {r,...}) = r
  | controller_r (x: controller_state as Right {r,...}) = r

fun controller_cst (x: controller_state as Left {cst,...}) = cst
  | controller_cst (x: controller_state as Right {cst,...}) = cst

fun controller_tevent (x: controller_state as Left {tevent,...}) = tevent
  | controller_tevent (x: controller_state as Right {tevent,...}) = tevent



fun controller_update_h (Left {h,cst,r,tevent,hist},h') =
  (if h' < float_eps
   then raise Fail ("controller_update_h: new h = (" ^ (Real.toString h') ^ ") < float_eps")
   else Left {h=min(h,h'),cst=cst,r=r,tevent=tevent,hist=hist})
  | controller_update_h (Right {h,cst,r,tevent,hist},h') =
    (if h' < float_eps
     then raise Fail ("controller_update_h: new h (" ^ (Real.toString h') ^ ") < float_eps")
     else Right {h=min(h,h'),cst=cst,r=r,tevent=tevent,hist=hist})



exception ConvergenceError

datatype model_root = RootBefore | RootFound of int * real list | RootAfter of int * real list | RootStep of real list

fun showRoot (RootFound (i,lst)) = ("RootFound " ^ (Int.toString i) ^ " " ^ (String.concatWith ", " (map Real.toString lst)))
  | showRoot (RootStep lst)  = ("RootStep " ^ (String.concatWith ", " (map Real.toString lst)))
  | showRoot (RootAfter (i,lst))  = ("RootAfter " ^ (Int.toString i) ^ " " ^ (String.concatWith ", " (map Real.toString lst)))
  | showRoot RootBefore    = "RootBefore"

datatype model_state =
         RegimeState of real * real * cont_state * event_state * dsc_state * regime_state * external_state * externalev_state *
                        cont_state * cont_state * event_state * controller_state * model_root
         | EventState of real * real * cont_state * event_state * external_state * externalev_state *
                         cont_state * cont_state * event_state * controller_state * model_root
         | ContState  of real * real * cont_state * external_state * externalev_state * cont_state * controller_state


datatype model_stepper =
         RegimeStepper of (dsc_state * regime_state * external_state * externalev_state *
                           real * real * real * real * cont_state * cont_state) ->
                          (cont_state * cont_state * (real array) list)
         | EventStepper of (external_state * externalev_state * real * real * real * real * cont_state * cont_state) ->
                           (cont_state * cont_state * (real array) list)
         | ContStepper of (external_state * externalev_state * real * real * real * real * cont_state * cont_state) ->
                          (cont_state * cont_state * (real array) list)

datatype model_condition =
         RegimeCondition of (real * cont_state * event_state * dsc_state * regime_state * external_state * externalev_state * event_state) -> event_state
         | SCondition of (real * cont_state * event_state * external_state * externalev_state * event_state) -> event_state

datatype model_response =
         RegimeResponse of (real * cont_state * event_state * dsc_state * regime_state * external_state * externalev_state * cont_state) -> cont_state
         | SResponse of (real * cont_state * event_state * external_state * externalev_state * cont_state) -> cont_state

val getindex = Unsafe.Array.sub
val update = Unsafe.Array.update

val vfind = Array.find
val vfindi = Array.findi

fun vfind2 f (v1,v2) =
    let
        val n = Array.length v1
        fun recur i =
            (if Int.<(i, n)
             then (if f (getindex (v1,i), getindex (v2,i)) then SOME(i) else recur (Int.+(i,1)))
             else NONE)
    in
        recur 0
    end

fun vfindi2 f (v1,v2) =
    let
        val n = Array.length v1
        fun recur i =
            (if Int.<(i, n)
             then (if f (getindex (v1,i), getindex (v2,i)) then SOME(i,getindex(v2,i)) else recur (Int.+(i,1)))
             else NONE)
    in
        recur 0
    end

fun vfoldi2 f init (v1,v2) =
    let
        val n = Array.length v1
        fun recur (i, ax) =
            if Int.<(i, n)
            then recur (Int.+(i,1), f (i, getindex (v1,i), getindex (v2,i), ax))
            else ax
    in
      recur (0, init)
    end


(* After an event: the next step is at most half the smallest decrease
   of any threshold between ev and ev', and the controller's error
   history starts afresh. *)
fun controller_update_event (st, ev, ev') =
  let
      val tevent'  = vfoldi2 (fn(i,a,b,ax) => let val d = a-b
                                              in
                                                  if d > 0.0 then min(abs(a-b),ax) else ax
                                              end)
                             posInf (ev, ev')
      val h  = controller_h st
      val h' = max(min(0.5*tevent',h),float_eps)
      val _ = if debug then Printf.printf `"controller_update_event: tevent' = "R `" h' = "R `"\n" $ tevent' h' else ()
  in
      case st of
          Left {h,cst,r,tevent,...} =>
          Left{h=h',cst=cst,r=r,tevent=tevent',hist=NoHistory}
        | Right {h,cst,r,tevent,...} =>
          Right{h=h',cst=cst,r=r,tevent=tevent',hist=NoHistory}
  end

fun error_norm (xs) =
  let
      val n = Array.length xs
  in
      if Int.>(n, 0)
      then Math.sqrt((Array.foldl (fn (e,ax) => e*e + ax) 0.0 xs)/(Real.fromInt n))
      else 0.0
  end

fun controller (abstol,reltol) (h,ys,yps,es,prev) =
  let
      val safety = 0.9
      val p0     = ~0.25
      val p1     = ~0.2
      val fmax   = 2.0
      val fmin   = 0.1
      val cerr   = error_norm es
      val (cst_prev, h_prev, r_prev, tevent_prev) =
          case prev of
              Left {h=h_prev, cst=cst_prev, r=r_prev, tevent=tevent_prev, ...}  => (cst_prev, h_prev, r_prev, tevent_prev)
           |  Right {h=h_prev, cst=cst_prev, r=r_prev, tevent=tevent_prev, ...} => (cst_prev, h_prev, r_prev, tevent_prev)
  in
      if cerr > 1.0
      then
          let (* step rejected: the retry is a fraction of the step just
                 attempted, which may be shorter than the stored step size *)
              val cst_next  = safety * Math.pow(cerr, p0)
              val ratio     = if h > float_eps
                              then max(cst_next, fmin)
                              else min(cst_next, fmin)
              val h_next    = max(min(ratio * h, (!maxstep)), float_eps)
              val cerr_prev = cerr

              val _ = if controller_debug
                      then Printf.printf `"controller: step rejected: cerr = "R `" ratio = "R `" h_next = "R  `"\n" $ cerr ratio h_next
                      else ()
          in
              Left {h=h_next, cst=cerr_prev, r=cerr, tevent=tevent_prev, hist=NoHistory}
          end
      else
          (* step accepted *)
          (let
              val k      = Math.pow (5.0 / safety, 1.0 / p1)
              val ratio  = if cerr > k then safety * Math.pow(cerr, p1) else fmax
              val h_next = max(min(ratio * h_prev, (!maxstep)), float_eps)
              val cerr_prev = cerr

              val _ = if controller_debug
                      then Printf.printf `"controller: step accepted: abstol = "R `" cerr = "R `" ratio = "R `" h_next = "R  `"\n" $ abstol cerr ratio h_next
                      else ()
          in
              Right {h=h_next, cst=cerr_prev, r=cerr, tevent=tevent_prev, hist=NoHistory}
          end)
  end



(* Compensated summation *)
(* Step-size controllers of the PI and digital filter families, with the
   arithmetic of the ode egg's controllers (ode-control), in the same
   order.  The PI controller proposes

     h_new = h * clip(safety * err^(-alpha) * err_prev^beta)

   clipped to [facmin, facmax], and to at most 1 after a rejection.  A
   digital filter, with c_j = (1/err_j)^(1/k) for the current step and
   the two accepted steps before it, and rho_1, rho_2 the step-size
   ratios it proposed after those steps, proposes

     h_new = h * limit(safety * c_0^b1 c_1^b2 c_2^b3 rho_1^(-a2) rho_2^(-a3))

   with the coefficients (k b1, k b2, k b3, a2, a3) of the filter; the
   step after a rejection never grows, and a rejected step is retried
   with limit(safety * c_0), capped at 1.  limit is the smooth limiter
   1 + kappa atan((x - 1)/kappa), or clipping to [facmin, facmax]. *)
datatype step_controller =
         RclController
       | PIController of {alpha: real, beta: real, safety: real, facmin: real, facmax: real}
       | FilterController of {k: real, kb1: real, kb2: real, kb3: real, a2: real, a3: real,
                              smooth: bool, kappa: real, safety: real, facmin: real, facmax: real}

(* The controller of the adaptive steppers; by default RclController, the rcl controller (controller). *)
val step_controller = ref RclController

(* The PI and I controllers for error estimates of order q. *)
fun pi_controller q =
    let val k = Real.fromInt (Int.+ (q, 1))
    in PIController {alpha = 0.7 / k, beta = 0.4 / k, safety = 0.9, facmin = 0.2, facmax = 10.0} end
fun i_controller q =
    let val k = Real.fromInt (Int.+ (q, 1))
    in PIController {alpha = 1.0 / k, beta = 0.0, safety = 0.9, facmin = 0.2, facmax = 10.0} end

(* The digital filters by name, as (scale, (kb1, kb2, kb3), (a2, a3)):
   each coefficient is the integer divided by scale. *)
val filter_table =
    [("basic",   (1,  (1, 0, 0),   (0, 0))),
     ("pi30",    (3,  (1, 0, 0),   (0, 0))),
     ("pi42",    (5,  (3, ~1, 0),  (0, 0))),
     ("pi33",    (3,  (2, ~1, 0),  (0, 0))),
     ("pi34",    (10, (7, ~4, 0),  (0, 0))),
     ("pc11",    (1,  (2, ~1, 0),  (~1, 0))),
     ("pc47",    (10, (11, ~7, 0), (~10, 0))),
     ("pc36",    (10, (9, ~6, 0),  (~10, 0))),
     ("h0211",   (2,  (1, 1, 0),   (1, 0))),
     ("h211b",   (4,  (1, 1, 0),   (1, 0))),
     ("h211pi",  (6,  (1, 1, 0),   (0, 0))),
     ("h0312",   (4,  (1, 2, 1),   (3, 1))),
     ("h312b",   (8,  (1, 2, 1),   (3, 1))),
     ("h312pid", (18, (1, 2, 1),   (0, 0))),
     ("h0321",   (4,  (5, 2, ~3),  (~1, ~3))),
     ("h321",    (18, (6, 1, ~5),  (~15, ~3)))]

(* The digital filter controller of the named filter, for error
   estimates of order q, with the smooth limiter (kappa 1). *)
fun filter_controller (q, name) =
    case List.find (fn (n, _) => n = name) filter_table of
        NONE => raise Fail ("filter_controller: unknown filter " ^ name)
      | SOME (_, (scale, (kb1, kb2, kb3), (a2, a3))) =>
        let val sc = Real.fromInt scale
            fun co x = Real.fromInt x / sc
        in
            FilterController {k = Real.fromInt (Int.+ (q, 1)),
                              kb1 = co kb1, kb2 = co kb2, kb3 = co kb3, a2 = co a2, a3 = co a3,
                              smooth = true, kappa = 1.0, safety = 0.9, facmin = 0.2, facmax = 10.0}
        end

(* The step size proposed after a step of size h with error norm err,
   accepted or not, from history hist; returns it with the new
   history. *)
fun controller_propose (PIController {alpha, beta, safety, facmin, facmax}, hist, h, err, accepted) =
    let
        val (err_prev, after_reject) =
            case hist of PIHistory {err_prev, after_reject} => (err_prev, after_reject)
                       | _ => (1.0, false)
        val e   = Real.max (err, 1E~10)
        val fac = safety * (Math.pow (e, ~ alpha) * Math.pow (err_prev, beta))
        val hi  = if after_reject orelse not accepted then Real.min (1.0, facmax) else facmax
        val fac = Real.min (hi, Real.max (facmin, fac))
        val hist' = if accepted
                    then PIHistory {err_prev = Real.max (err, 1E~4), after_reject = false}
                    else PIHistory {err_prev = err_prev, after_reject = true}
    in
        (h * fac, hist')
    end
  | controller_propose (FilterController {k, kb1, kb2, kb3, a2, a3, smooth, kappa, safety, facmin, facmax},
                        hist, h, err, accepted) =
    let
        val (c1, c2, rho1, rho2, after_reject) =
            case hist of FilterHistory {c1, c2, rho1, rho2, after_reject} => (c1, c2, rho1, rho2, after_reject)
                       | _ => (1.0, 1.0, 1.0, 1.0, false)
        fun limit x = if smooth
                      then 1.0 + kappa * Math.atan ((x - 1.0) / kappa)
                      else Real.min (facmax, Real.max (facmin, x))
        val c0 = Math.pow (1.0 / Real.max (err, 1E~10), 1.0 / k)
    in
        if accepted
        then
            let
                val rho = Math.pow (c0, kb1) * Math.pow (c1, kb2) * Math.pow (c2, kb3) *
                          Math.pow (rho1, ~ a2) * Math.pow (rho2, ~ a3)
                val fac = limit (safety * rho)
                val fac = if after_reject then Real.min (fac, 1.0) else fac
            in
                (h * fac, FilterHistory {c1 = c0, c2 = c1, rho1 = fac, rho2 = rho1, after_reject = false})
            end
        else
            (h * Real.min (1.0, limit (safety * c0)),
             FilterHistory {c1 = c1, c2 = c2, rho1 = rho1, rho2 = rho2, after_reject = true})
    end
  | controller_propose (RclController, _, _, _, _) =
    raise Fail "controller_propose: the rcl controller keeps no history"

(* The controller state after a step of size h with scaled error
   estimate es, for a controller ctl of the PI or filter family: the
   step is accepted when the root mean square of es is at most 1, and
   ctl, given the history in prev, proposes the next step size, bounded
   by maxstep above and float_eps below. *)
fun history_controller (ctl, es, h, prev: controller_state) =
    let
        val cerr = error_norm es
        val accepted = not (cerr > 1.0)
        val (hist, tevent) = case prev of Left {hist, tevent, ...} => (hist, tevent)
                                        | Right {hist, tevent, ...} => (hist, tevent)
        val (hp, hist') = controller_propose (ctl, hist, h, cerr, accepted)
        val h_next = Real.max (Real.min (hp, !maxstep), float_eps)
        val st = {h = h_next, cst = cerr, r = cerr, tevent = tevent, hist = hist'}
    in
        if accepted then Right st else Left st
    end

(* The selected controller (step_controller) after a step. *)
fun step_control tols (h, ys, yps, es, prev) =
    case !step_controller of
        RclController => controller tols (h, ys, yps, es, prev)
      | ctl => history_controller (ctl, es, h, prev)

fun csum (x, cx, h) =
  let
      val dx  = h + cx
      val x'  = x + dx
      val cx' = (x - x') + dx
  in
      (x', cx')
  end



fun thr2 (i,v1,v2) =
    let
        val s1 = Real.sign v1
        val s2 = Real.sign v2
    in
        case (s1,s2) of
            (~1,1) =>
            if Real.>(Real.abs(v1), float_eps)
            then (SOME (Mid i)) else SOME (Near i)
          | (~1,0) =>
            SOME (Far i)
          | (0,1)  =>
            SOME (Near i)
          | _      => NONE
    end


fun fixthr_s v =
  if Real.>(Real.abs(v), float_eps) then v else 0.0

fun fixthr v =
    (Array.modify (fn(x) => if Real.>(Real.abs(x), float_eps) then x else 0.0) v; v)

fun resthr (v, i) = (Array.update (v, i, 0.0); v)


fun posdetect (x, e, x', e', excl) =
  case excl of
      NONE =>
      if fpgt(x', x, float_eps)
      then vfoldi2 (fn(i,v1,v2,lst) =>
                       case thr2 (i,v1,v2) of
                           SOME t => (t,v1,v2)::lst
                         | NONE   => lst) []
                   (e, e')
      else []
    | SOME iexcl =>
      vfoldi2 (fn(i,v1,v2,lst) =>
                  if not (i=iexcl)
                  then (case thr2 (i,v1,v2) of
                            SOME t => (t,v1,v2)::lst
                          | NONE   => lst)
                  else lst)
              [] (e, e')




fun condApply (SOME (RegimeCondition fcond)) =
  (fn(RegimeState (x,cx,y,e,d,r,ext,extev,ynext,yrsp,enext,err,root)) =>
        let val e' = fixthr (fcond (x,y,e,d,r,ext,extev,enext))
        in
            RegimeState (x,cx,y,e',d,r,ext,extev,ynext,yrsp,e,err,root)
        end
    | _ => raise Fail "condApply")
  | condApply (SOME (SCondition fcond)) =
    (fn(EventState(x,cx,y,e,ext,extev,ynext,yrsp,enext,err,root)) =>
        let val e' = fixthr (fcond (x,y,e,ext,extev,enext))
        in
            EventState(x,cx,y,e',ext,extev,ynext,yrsp,e,err,root)
        end
    | _ => raise Fail "condApply")
  | condApply (NONE) = raise Fail "condApply"

fun evresponse_regime (fpos,fneg,fdiscrete,fregime) =
  fn(i,x,y,e,d,r,ext,extev,yrsp) =>
     let
         val y'  = case fpos of
                       SOME (RegimeResponse f) =>
                       f (x,y,e,d,r,ext,extev,yrsp)
                     | NONE => (Array.copy {src=y, dst=yrsp, di=0}; yrsp)
                     | _ => raise Fail "evresponse_regime: RegimeState integral response"
         val y'' = case fneg of
                       NONE => y'
                     | SOME (RegimeResponse f) => f (x,y',e,d,r,ext,extev,yrsp)
                     | _ => raise Fail "evresponse_regime: RegimeState integral response"
         val d'  =  (case fdiscrete of
                         SOME f => f (x,y,e,d)
                       | NONE => d)
         val r'  = fregime (e,r)
     in
         (y'',d',r')
     end


fun evresponse (fpos,fneg) =
    case fpos of
        SOME (SResponse fpos) =>
        (fn(i,x,y,e,ext,extev,yrsp) =>
            let
                val y' = case fneg of
                             NONE => fpos(x,y,e,ext,extev,yrsp)
                           | SOME (SResponse f) => f (x,fpos(x,y,e,ext,extev,yrsp),e,ext,extev,yrsp)
                           | _ => raise Fail "evresponse: EventState integral response"
            in
                y'
            end)
      | _ => raise Fail "evresponse: unsupported event response configuration"


fun adaptive_regime_stepper stepper =
  let
      val tiny = 1.0E~30
      fun f iter (d,r,ext,extev,h,x,ys,yout,cst) =
        if Int.<(iter,maxiter)
        then
            (let
                val (ys',err,w) = stepper (d,r,ext,extev,h,getOpt(!abstol,1.0),getOpt(!reltol,1.0),x,ys,yout)
            in
                case !abstol of
                    SOME tolv =>
                    let
                        val cst' = step_control (tolv, getOpt(!reltol,1.0)) (h,ys',w,err,cst)
                    in
                        (* on acceptance, return the step size actually used *)
                        case cst' of
                            Right _ =>
                            (ys',h,cst',w)
                          | Left {h=h',...}  =>
                            f (Int.+(iter,1)) (d,r,ext,extev,h',x,ys,yout,cst')
                    end
                  | NONE => (ys',h,cst,w)
                end)
        else raise Fail "convergence error in adaptive regime stepper"
    in
        f 0
    end


fun adaptive_stepper stepper =
    let
        fun f iter (ext,extev,h,x,ys,yout,cst) =
            if Int.<(iter,maxiter)
            then
                (let
                    val (ys',err,w) = stepper (ext,extev,h,getOpt(!abstol,1.0),getOpt(!reltol,1.0),x,ys,yout)
                in
                    case !abstol of
                        SOME tolv =>
                        let
                            val cst' = step_control (tolv, getOpt(!reltol,1.0)) (h,ys',w,err,cst)
                        in
                            (* on acceptance, return the step size actually used *)
                            case cst' of
                                Right _ =>
                                (ys',h,cst',w)
                              | Left {h=h',...}  =>
                                f (Int.+(iter,1)) (ext,extev,h',x,ys,yout,cst')
                        end
                     |  NONE =>
                        (ys',h,cst,w)
                end)
            else raise Fail "convergence error in adaptive stepper"
    in
        f 0
    end

(* Locates the earliest crossing over a step (shared by event_rootval and
   regime_rootval).  condAt (x, y, eout) evaluates the conditions at
   (x, y) into eout.  Brent's evaluations write into a scratch array owned
   by this closure (allocated on first use, reused afterwards), never into
   a buffer the caller still holds; a Mid winner's state is interpolated
   once, after all crossings have been compared, since the interpolant
   returns a shared buffer. *)
fun rootval_core (finterp, condAt) =
  let
      val scratch = ref (Array.array (0, 0.0))
      fun scratchFor e =
        (if Array.length (!scratch) = Array.length e then ()
         else scratch := Array.array (Array.length e, 0.0);
         !scratch)
  in
      fn (h,w,x,cx,y,e,x',cx',y',e',excl) =>
         case posdetect (x,e,x',e',excl) of
             [] => NONE
           | lst =>
             let
                 val res =
                     foldl (fn((t,_,_),ax) =>
                               (case t of
                                    Near i => (* threshold crossing is at first time point *)
                                    SOME (t, x, cx, 0.0, SOME y)
                                  | Far i =>  (* threshold crossing is at second time point *)
                                    (case ax of
                                         NONE   => SOME (t, x', cx', 1.0, SOME y')
                                       | SOME _ => ax)
                                  | Mid i =>
                                    (let
                                        val finterp' = finterp (h,w,x,y)
                                        val eout = scratchFor e
                                        fun evtest (theta) =
                                          let
                                              val (e_x,_) = csum(x,cx,theta*h)
                                          in
                                              getindex(condAt (e_x, finterp' theta, eout), i)
                                          end
                                        val theta = FindRoot.brent float_eps evtest 0.0 1.0
                                        val (xinterp, cxinterp) = csum(x,cx,theta*h)
                                    in
                                        case ax of
                                            NONE => SOME (t, xinterp, cxinterp, theta, NONE)
                                          | SOME (_,xinterp',_,_,_) =>
                                            if xinterp < xinterp'
                                            then SOME (t, xinterp, cxinterp, theta, NONE)
                                            else ax
                                    end)))
                           NONE lst
             in
                 case res of
                     NONE => NONE
                   | SOME (t, xr, cxr, theta, SOME yr) => SOME (t, xr, cxr, theta, yr)
                   | SOME (t, xr, cxr, theta, NONE) => SOME (t, xr, cxr, theta, finterp (h,w,x,y) theta)
             end
  end

(* The condition's extra arguments change from call to call, so the shared
   core reads them through a ref; the core and its scratch persist. *)
fun regime_rootval (finterp,fcond) =
  let
      val empty = Array.array (0, 0.0)
      val argsRef = ref (empty, empty, Array.array (0, false), empty, empty)
      val c = rootval_core (finterp, fn (x', y', eout) =>
                                       let val (e,d,r,ext,extev) = !argsRef
                                       in fcond (x',y',e,d,r,ext,extev,eout) end)
  in
      fn (h,w,x,cx,y,e,x',cx',y',e',ext,extev,d,r,enext,excl) =>
         (argsRef := (e,d,r,ext,extev);
          c (h,w,x,cx,y,e,x',cx',y',e',excl))
  end


fun event_rootval (finterp,fcond) =
  let
      val empty = Array.array (0, 0.0)
      val argsRef = ref (empty, empty, empty)
      val c = rootval_core (finterp, fn (x', y', eout) =>
                                       let val (e,ext,extev) = !argsRef
                                       in fcond (x',y',e,ext,extev,eout) end)
  in
      fn (h,w,x,cx,y,e,x',cx',y',e',ext,extev,enext,excl) =>
         (argsRef := (e,ext,extev);
          c (h,w,x,cx,y,e,x',cx',y',e',excl))
  end



fun subtract_h (h, h1::hs) =
  if h1>h then (max((~ h)+h1,float_eps)::hs) else subtract_h ((~ h1)+h, hs)
  | subtract_h (h, hs) = hs

fun integral (RegimeStepper stepper, finterp, SOME (RegimeCondition fcond), fpos, fneg, fdiscrete, SOME fregime) =
  let
      val fstepper = adaptive_regime_stepper stepper
      val frootval = regime_rootval (finterp, fcond)
      fun integral' (RegimeState (
   x,
   cx,
   y,
   e,
   d,
   r,
   ext,
   extev,
   ynext,
   yrsp,
   enext,
   cst,
   root
  )) =
        (case root of
             RootBefore => let
            val e2 = fixthr (fcond (x, y, e, d, r, ext, extev, enext))
        in
            RegimeState (
             x,
             cx,
             y,
             e2,
             d,
             r,
             ext,
             extev,
             ynext,
             yrsp,
             e,
             cst,
             RootStep ([controller_h cst])
            )
        end
         | RootStep (hs) => (case hs of
            (h::hs2) => let
                val (y2, hu, cst2, w) = fstepper (
                 d,
                 r,
                 ext,
                 extev,
                 h,
                 x,
                 y,
                 ynext,
                 cst
                )
            in
                let
                    val (x2, cx2) = csum (x, cx, hu)
                in
                    let
                        val yi = finterp (hu, w, x, y) 1.0
                    in
                        let
                            val e2 = fixthr (fcond (
                             x2,
                             yi,
                             e,
                             d,
                             r,
                             ext,
                             extev,
                             enext
                            ))
                        in
                            (case frootval (
                             hu,
                             w,
                             x,
                             cx,
                             y,
                             e,
                             x2,
                             cx2,
                             y2,
                             e2,
                             ext,
                             extev,
                             d,
                             r,
                             enext,
                             NONE
                            ) of
                                SOME (Near i,e_x,e_cx,e_theta,e_y) => RegimeState (
                                 x,
                                 cx,
                                 y,
                                 e2,
                                 d,
                                 r,
                                 ext,
                                 extev,
                                 ynext,
                                 yrsp,
                                 e,
                                 cst,
                                 RootFound (i, (hu::hs2))
                                )
                                 | SOME (Far i,e_x,e_cx,e_theta,e_y) => RegimeState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 d,
                                 r,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst2,
                                 RootFound (i, hs2)
                                )
                                 | SOME (Mid i,e_x,e_cx,e_theta,e_y) => (if ((signal_gt(x2,e_x)))
                                    then let
                                        val hpp = (signal_mul(e_theta,hu))
                                    in
                                        let
                                            val ypp = y2
                                            val _ = Array.copy {src=e_y, dst=ypp, di=0}
                                        in
                                            let
                                                val econd = fixthr (fcond (
                                                 e_x,
                                                 ypp,
                                                 e,
                                                 d,
                                                 r,
                                                 ext,
                                                 extev,
                                                 enext
                                                ))
                                            in
                                                let
                                                    val epp = resthr (econd, i)
                                                in
                                                    RegimeState (
                                                     e_x,
                                                     e_cx,
                                                     ypp,
                                                     epp,
                                                     d,
                                                     r,
                                                     ext,
                                                     extev,
                                                     y,
                                                     yrsp,
                                                     e,
                                                     cst2,
                                                     RootFound (
                                                      i,
                                                      subtract_h (
                                                       hpp,
                                                       (hu::hs2)
                                                      )
                                                     )
                                                    )
                                                end
                                            end
                                        end
                                    end
                                    else RegimeState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     d,
                                     r,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst2,
                                     RootFound (i, hs2)
                                    ))
                                 | NONE => (if ((null hs2))
                                    then RegimeState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     d,
                                     r,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst2,
                                     RootBefore
                                    )
                                    else RegimeState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     d,
                                     r,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst2,
                                     RootStep (hs2)
                                    )))
                        end
                    end
                end
            end
         | [] => raise Fail "hs-pop: empty substep stack")
         | RootFound (i, hs) => let
            val (y2, d2, r2) = evresponse_regime (
             fpos,
             fneg,
             fdiscrete,
             fregime
            ) (i, x, y, e, d, r, ext, extev, yrsp)
        in
            let
                val cst2 = controller_update_event (cst, enext, e)
            in
                RegimeState (
                 x,
                 cx,
                 y2,
                 e,
                 d2,
                 r2,
                 ext,
                 extev,
                 y,
                 ynext,
                 enext,
                 cst2,
                 RootAfter (i, hs)
                )
            end
        end
         | RootAfter (ei, hs) => let
            val hev = (signal_mul(0.5,float_eps))
        in
            let
                val (y2, hu, _, w) = fstepper (
                 d,
                 r,
                 ext,
                 extev,
                 hev,
                 x,
                 y,
                 ynext,
                 cst
                )
            in
                let
                    val (x2, cx2) = csum (x, cx, hu)
                in
                    let
                        val e2 = fixthr (fcond (
                         x2,
                         y2,
                         e,
                         d,
                         r,
                         ext,
                         extev,
                         enext
                        ))
                    in
                        (case frootval (
                         hu,
                         w,
                         x,
                         cx,
                         y,
                         e,
                         x2,
                         cx2,
                         y2,
                         e2,
                         ext,
                         extev,
                         d,
                         r,
                         enext,
                         SOME ei
                        ) of
                            SOME (Near i,e_x,e_cx,e_theta,e_y) => RegimeState (
                             x2,
                             cx2,
                             y2,
                             e2,
                             d,
                             r,
                             ext,
                             extev,
                             y,
                             yrsp,
                             e,
                             cst,
                             RootFound (i, subtract_h (hu, hs))
                            )
                             | SOME (Far i,e_x,e_cx,e_theta,e_y) => (if ((null hs))
                                then RegimeState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 d,
                                 r,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootBefore
                                )
                                else RegimeState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 d,
                                 r,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootFound (i, subtract_h (hu, hs))
                                ))
                             | SOME (Mid i,e_x,e_cx,e_theta,e_y) => (if ((signal_gt(x2,e_x)))
                                then let
                                    val hpp = (signal_mul(e_theta,hu))
                                in
                                    let
                                        val ypp = y2
                                        val _ = Array.copy {src=e_y, dst=ypp, di=0}
                                    in
                                        let
                                            val econd = fixthr (fcond (
                                             e_x,
                                             ypp,
                                             e,
                                             d,
                                             r,
                                             ext,
                                             extev,
                                             enext
                                            ))
                                        in
                                            let
                                                val epp = resthr (econd, i)
                                            in
                                                (if ((null hs))
                                                    then RegimeState (
                                                     e_x,
                                                     e_cx,
                                                     ypp,
                                                     epp,
                                                     d,
                                                     r,
                                                     ext,
                                                     extev,
                                                     y,
                                                     yrsp,
                                                     e,
                                                     cst,
                                                     RootFound (i, nil)
                                                    )
                                                    else RegimeState (
                                                     e_x,
                                                     e_cx,
                                                     ypp,
                                                     epp,
                                                     d,
                                                     r,
                                                     ext,
                                                     extev,
                                                     y,
                                                     yrsp,
                                                     e,
                                                     cst,
                                                     RootFound (
                                                      i,
                                                      subtract_h (hpp, hs)
                                                     )
                                                    ))
                                            end
                                        end
                                    end
                                end
                                else (if ((null hs))
                                    then RegimeState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     d,
                                     r,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst,
                                     RootFound (i, nil)
                                    )
                                    else RegimeState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     d,
                                     r,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst,
                                     RootFound (i, subtract_h (hu, hs))
                                    )))
                             | NONE => (if ((null hs))
                                then RegimeState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 d,
                                 r,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootBefore
                                )
                                else RegimeState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 d,
                                 r,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootStep (subtract_h (hu, hs))
                                )))
                    end
                end
            end
        end
        )
      | integral' _ = raise Fail "integral: invalid state"
  in integral' end
  | integral (EventStepper stepper, finterp, SOME (SCondition fcond), fpos, fneg, NONE, NONE) =
  let
      val fstepper = adaptive_stepper stepper
      val frootval = event_rootval (finterp, fcond)
      fun integral' (EventState (
   x,
   cx,
   y,
   e,
   ext,
   extev,
   ynext,
   yrsp,
   enext,
   cst,
   root
  )) =
        (case root of
             RootBefore => let
            val e2 = fixthr (fcond (x, y, e, ext, extev, enext))
        in
            EventState (
             x,
             cx,
             y,
             e2,
             ext,
             extev,
             ynext,
             yrsp,
             e,
             cst,
             RootStep ([controller_h cst])
            )
        end
         | RootStep (hs) => (case hs of
            (h::hs2) => let
                val (y2, hu, cst2, w) = fstepper (
                 ext,
                 extev,
                 h,
                 x,
                 y,
                 ynext,
                 cst
                )
            in
                let
                    val (x2, cx2) = csum (x, cx, hu)
                in
                    let
                        val yi = finterp (hu, w, x, y) 1.0
                    in
                        let
                            val e2 = fixthr (fcond (
                             x2,
                             yi,
                             e,
                             ext,
                             extev,
                             enext
                            ))
                        in
                            (case frootval (
                             hu,
                             w,
                             x,
                             cx,
                             y,
                             e,
                             x2,
                             cx2,
                             y2,
                             e2,
                             ext,
                             extev,
                             enext,
                             NONE
                            ) of
                                SOME (Near i,e_x,e_cx,e_theta,e_y) => EventState (
                                 x,
                                 cx,
                                 y,
                                 e2,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootFound (i, (hu::hs2))
                                )
                                 | SOME (Far i,e_x,e_cx,e_theta,e_y) => EventState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootFound (i, hs2)
                                )
                                 | SOME (Mid i,e_x,e_cx,e_theta,e_y) => let
                                    val hpp = (signal_mul(e_theta,hu))
                                in
                                    let
                                        val ypp = y2
                                        val _ = Array.copy {src=e_y, dst=ypp, di=0}
                                    in
                                        let
                                            val econd = fixthr (fcond (
                                             e_x,
                                             ypp,
                                             e,
                                             ext,
                                             extev,
                                             enext
                                            ))
                                        in
                                            let
                                                val epp = resthr (econd, i)
                                            in
                                                EventState (
                                                 e_x,
                                                 e_cx,
                                                 ypp,
                                                 epp,
                                                 ext,
                                                 extev,
                                                 y,
                                                 yrsp,
                                                 e,
                                                 cst2,
                                                 RootFound (
                                                  i,
                                                  subtract_h (hpp, (hu::hs2))
                                                 )
                                                )
                                            end
                                        end
                                    end
                                end
                                 | NONE => (if ((null hs2))
                                    then EventState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst2,
                                     RootBefore
                                    )
                                    else EventState (
                                     x2,
                                     cx2,
                                     y2,
                                     e2,
                                     ext,
                                     extev,
                                     y,
                                     yrsp,
                                     e,
                                     cst2,
                                     RootStep (hs2)
                                    )))
                        end
                    end
                end
            end
         | [] => raise Fail "hs-pop: empty substep stack")
         | RootFound (i, hs) => let
            val y2 = evresponse (fpos, fneg) (i, x, y, e, ext, extev, yrsp)
        in
            let
                val cst2 = controller_update_event (cst, enext, e)
            in
                EventState (
                 x,
                 cx,
                 y2,
                 e,
                 ext,
                 extev,
                 y,
                 ynext,
                 enext,
                 cst2,
                 RootAfter (i, hs)
                )
            end
        end
         | RootAfter (ei, hs) => let
            val hev = (signal_mul(0.5,float_eps))
        in
            let
                val (y2, hu, _, w) = fstepper (
                 ext,
                 extev,
                 hev,
                 x,
                 y,
                 ynext,
                 cst
                )
            in
                let
                    val (x2, cx2) = csum (x, cx, hu)
                in
                    let
                        val e2 = fixthr (fcond (x2, y2, e, ext, extev, enext))
                    in
                        (case frootval (
                         hu,
                         w,
                         x,
                         cx,
                         y,
                         e,
                         x2,
                         cx2,
                         y2,
                         e2,
                         ext,
                         extev,
                         enext,
                         SOME ei
                        ) of
                            SOME (Near i,e_x,e_cx,e_theta,e_y) => EventState (
                             x2,
                             cx2,
                             y2,
                             e2,
                             ext,
                             extev,
                             ynext,
                             yrsp,
                             e,
                             cst,
                             RootFound (i, subtract_h (hu, hs))
                            )
                             | SOME (Far i,e_x,e_cx,e_theta,e_y) => (if ((null hs))
                                then EventState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootFound (i, nil)
                                )
                                else EventState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootFound (i, subtract_h (hu, hs))
                                ))
                             | SOME (Mid i,e_x,e_cx,e_theta,e_y) => let
                                val hpp = (signal_mul(e_theta,hu))
                            in
                                let
                                    val ypp = y2
                                    val _ = Array.copy {src=e_y, dst=ypp, di=0}
                                in
                                    let
                                        val econd = fixthr (fcond (
                                         e_x,
                                         ypp,
                                         e,
                                         ext,
                                         extev,
                                         enext
                                        ))
                                    in
                                        let
                                            val epp = resthr (econd, i)
                                        in
                                            (if ((null hs))
                                                then EventState (
                                                 e_x,
                                                 e_cx,
                                                 ypp,
                                                 epp,
                                                 ext,
                                                 extev,
                                                 y,
                                                 yrsp,
                                                 e,
                                                 cst,
                                                 RootFound (i, nil)
                                                )
                                                else EventState (
                                                 e_x,
                                                 e_cx,
                                                 ypp,
                                                 epp,
                                                 ext,
                                                 extev,
                                                 y,
                                                 yrsp,
                                                 e,
                                                 cst,
                                                 RootFound (
                                                  i,
                                                  subtract_h (hpp, hs)
                                                 )
                                                ))
                                        end
                                    end
                                end
                            end
                             | NONE => (if ((null hs))
                                then EventState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootBefore
                                )
                                else EventState (
                                 x2,
                                 cx2,
                                 y2,
                                 e2,
                                 ext,
                                 extev,
                                 y,
                                 yrsp,
                                 e,
                                 cst,
                                 RootStep (subtract_h (hu, hs))
                                )))
                    end
                end
            end
        end
        )
      | integral' _ = raise Fail "integral: invalid state"
  in integral' end
  | integral (ContStepper stepper, finterp, NONE, fpos, fneg, NONE, NONE) =
  let val fstepper = adaptive_stepper stepper
  in fn (ContState (x, cx, y, ext, extev, ynext, cst)) =>
      let
          val h = controller_h cst
      in
          let
              val (y2, hu, cst2, w) = fstepper (ext, extev, h, x, y, ynext, cst)
          in
              let
                  val (x2, cx2) = csum (x, cx, hu)
              in
                  ContState (x2, cx2, y2, ext, extev, y, cst2)
              end
          end
      end
    | _ => raise Fail "integral: invalid continuous state"
  end
  | integral _ = raise Fail "integral: unsupported stepper configuration"

end
