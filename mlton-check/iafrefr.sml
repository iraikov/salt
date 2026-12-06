structure Model : MODEL =
struct

val n = 1

val nev = 2

val nregime = 2

val ndsc = 1

val next = 0

structure ModelPrelude = ModelPreludeFn(val n = n
                                        val nev = nev
                                        val nregime = nregime
                                        val ndsc = ndsc)
open ModelPrelude
val stepcontroller = Dynamics.RclController
val make_stepper = make_stepper_rkdp
fun make_regime_stepper deriv = make_regime_stepper_rkdp (deriv, fn (clos: {p: real array, fld: real array, d: real array, r: bool array, ext: real array, extev: real array}) => (#d clos, #r clos))
val interpfun = interp_cerkdp
val paramfun = (make_real_initial(7,(fn (p_out) => ((setindex (p_out, 6, 5.0)); (setindex (p_out, 5, ~65.0)); (setindex (p_out, 4, 25.0)); (setindex (p_out, 3, 1.0)); (setindex (p_out, 2, ~70.0)); (setindex (p_out, 1, 0.2)); (setindex (p_out, 0, 20.0)); p_out))))

val fieldfun = (fn () => empty_real_initial)

val initfun = (fn (p,fld) => (fn (y_out) => ((setindex (y_out, 0, getindex (p, 5))); y_out)))

val dinitfun = (SOME ((fn (p,fld) => (fn (d_out) => ((setindex (d_out, 0, 0.0)); d_out)))))

val stepfun = (make_regime_stepper ((fn (clos) => let 
val p = (#p(clos))
val d = (#d(clos))
val r = (#r(clos))

in 
(fn (t,y,dy_out) => ((setindex (dy_out, 0, (if (getindex (r, 1)) then 0.0 else (if (getindex (r, 0)) then (signal_div((signal_add((signal_mul((signal_neg (getindex (p, 1))),(signal_sub(getindex (y, 0),getindex (p, 2))))),getindex (p, 0))),getindex (p, 3))) else 0.0)))); dy_out))
end
)))

val odefun = (fn (p,fld) => (RegimeStepper ((fn (d,r,ext,extev,h,abstol,reltol,x,y,yout) => (stepfun({ p=p,fld=fld,d=d,r=r,ext=ext,extev=extev },h,abstol,reltol,x,y,yout))))))

val initcondfun = (SOME ((fn (c_out) => ((setindex (c_out, 0, negInf)); (setindex (c_out, 1, negInf)); c_out))))

val initextfun = (fn (p,fld) => (make_ext(0,(fn (ext_out) => (ext_out)))))

val initextevfun = (fn (p,fld) => (make_ext(0,(fn (extev_out) => (extev_out)))))

val linkextevfun = (fn (extev,extev_out) => (extev_out))

val condfun = (SOME ((fn (p,fld) => (RegimeCondition ((make_regime_cond(p,fld,(fn (t,y,c,d,r,ext,extev,c_out) => ((setindex (c_out, 1, (if (getindex (r, 1)) then (signal_sub(t,getindex (d, 0))) else ~1.0))); (setindex (c_out, 0, (if (getindex (r, 0)) then (signal_sub(getindex (y, 0),getindex (p, 4))) else ~1.0))); c_out)))))))))

val posfun = (SOME ((fn (p,fld) => (RegimeResponse ((fn (t,y,c,d,r,ext,extev,y_out) => ((setindex (y_out, 0, (if ((signal_gte(getindex (c, 0),0.0))) then getindex (p, 5) else getindex (y, 0)))); y_out)))))))

val negfun = (SOME ((fn (p,fld) => (RegimeResponse ((fn (t,y,c,d,r,ext,extev,y_out) => ((setindex (y_out, 0, getindex (y, 0))); y_out)))))))

val dposfun = (SOME ((fn (p,fld) => (make_dresponse(1,(fn (t,y,c,d,d_out) => ((setindex (d_out, 0, (if ((signal_gte(getindex (c, 0),0.0))) then (signal_add(t,getindex (p, 6))) else getindex (d, 0)))); d_out)))))))

val initregfun = (SOME ((fn (r_out) => ((setindex (r_out, 0, true)); (setindex (r_out, 1, false)); r_out))))

val regfun = (SOME ((make_transition(2,(fn (c,r,r_out) => ((setindex (r_out, 1, (if ((signal_gte(getindex (c, 0),0.0))) then true else (if ((signal_gte(getindex (c, 1),0.0))) then false else getindex (r, 1))))); (setindex (r_out, 0, (if ((signal_gte(getindex (c, 0),0.0))) then false else (if ((signal_gte(getindex (c, 1),0.0))) then true else getindex (r, 0))))); r_out))))))


end
