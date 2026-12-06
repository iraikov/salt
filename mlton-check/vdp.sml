structure Model : MODEL =
struct

val n = 2

val nev = 0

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
val paramfun = (fn () => empty_real_initial)

val fieldfun = (fn () => empty_real_initial)

val initfun = (fn (p,fld) => (fn (y_out) => ((setindex (y_out, 1, 1.0)); (setindex (y_out, 0, ~0.25)); y_out)))

val dinitfun = NONE

val stepfun = (make_stepper ((fn (clos) => let 

in 
(fn (t,y,dy_out) => ((setindex (dy_out, 1, getindex (y, 0))); (setindex (dy_out, 0, (signal_sub((signal_mul((signal_sub(1.0,(signal_pow(getindex (y, 1),2.0)))),getindex (y, 0))),getindex (y, 1))))); dy_out))
end
)))

val odefun = (fn (p,fld) => (ContStepper ((fn (ext,extev,h,abstol,reltol,x,y,yout) => (stepfun({ p=p,fld=fld,ext=ext,extev=extev },h,abstol,reltol,x,y,yout))))))

val initcondfun = NONE

val initextfun = (fn (p,fld) => (make_ext(0,(fn (ext_out) => (ext_out)))))

val initextevfun = (fn (p,fld) => (make_ext(0,(fn (extev_out) => (extev_out)))))

val linkextevfun = (fn (extev,extev_out) => (extev_out))

val condfun = NONE

val posfun = (SOME ((fn (p,fld) => (SResponse ((fn (t,y,c,ext,extev,y_out) => ((setindex (y_out, 1, getindex (y, 1))); (setindex (y_out, 0, getindex (y, 0))); y_out)))))))

val negfun = (SOME ((fn (p,fld) => (SResponse ((fn (t,y,c,ext,extev,y_out) => ((setindex (y_out, 1, getindex (y, 1))); (setindex (y_out, 0, getindex (y, 0))); y_out)))))))

val dposfun = NONE

val initregfun = NONE

val regfun = NONE


end
