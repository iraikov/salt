structure Model : MODEL =
struct

val n = 1

val nev = 1

val nregime = 0

val ndsc = 0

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
val paramfun = (make_real_initial(8,(fn (p_out) => ((setindex (p_out, 7, ~65.0)); (setindex (p_out, 6, 25.0)); (setindex (p_out, 5, 1.0)); (setindex (p_out, 4, ~70.0)); (setindex (p_out, 3, 0.2)); (setindex (p_out, 2, 0.5)); (setindex (p_out, 1, 10.0)); (setindex (p_out, 0, 20.0)); p_out))))

val fieldfun = (fn () => empty_real_initial)

val initfun = (fn (p,fld) => (fn (y_out) => ((setindex (y_out, 0, getindex (p, 7))); y_out)))

val dinitfun = NONE

val stepfun = (make_stepper ((fn (clos) => let 
val p = (#p(clos))

in 
(fn (t,y,dy_out) => ((setindex (dy_out, 0, (signal_div((signal_add((signal_add((signal_mul((signal_neg (getindex (p, 3))),(signal_sub(getindex (y, 0),getindex (p, 4))))),getindex (p, 0))),(signal_mul(getindex (p, 1),(signal_sin ((signal_mul(getindex (p, 2),t)))))))),getindex (p, 5))))); dy_out))
end
)))

val odefun = (fn (p,fld) => (EventStepper ((fn (ext,extev,h,abstol,reltol,x,y,yout) => (stepfun({ p=p,fld=fld,ext=ext,extev=extev },h,abstol,reltol,x,y,yout))))))

val initcondfun = (SOME ((fn (c_out) => ((setindex (c_out, 0, negInf)); c_out))))

val initextfun = (fn (p,fld) => (make_ext(0,(fn (ext_out) => (ext_out)))))

val initextevfun = (fn (p,fld) => (make_ext(0,(fn (extev_out) => (extev_out)))))

val linkextevfun = (fn (extev,extev_out) => (extev_out))

val condfun = (SOME ((fn (p,fld) => (SCondition ((make_cond(p,fld,(fn (t,y,c,ext,extev,c_out) => ((setindex (c_out, 0, (signal_sub(getindex (y, 0),getindex (p, 6))))); c_out)))))))))

val posfun = (SOME ((fn (p,fld) => (SResponse ((fn (t,y,c,ext,extev,y_out) => ((setindex (y_out, 0, (if ((signal_gte(getindex (c, 0),0.0))) then getindex (p, 7) else getindex (y, 0)))); y_out)))))))

val negfun = (SOME ((fn (p,fld) => (SResponse ((fn (t,y,c,ext,extev,y_out) => ((setindex (y_out, 0, getindex (y, 0))); y_out)))))))

val dposfun = NONE

val initregfun = NONE

val regfun = NONE


end
