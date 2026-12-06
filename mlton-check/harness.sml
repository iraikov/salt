(* Numeric validation harness: runs each model shape's real dynamics.sml
   driver (Dynamics.integral) and the corresponding step-scheduler->SML-generated
   driver on independent copies of the same initial state, then compares
   the final states numerically. See hybrid-machine-ir-plan.md Phase 1.
   maxAbsDiff/showArr/report/iterate come from harness_utils.sml. *)

(* ---- vdp (CONT) ---- *)
local
    open VdpModel
    val p = paramfun ()
    val fld = fieldfun ()
    val h0 = 0.001
    val nsteps = 20000
    fun buildInitial () =
        Dynamics.ContState (0.0, 0.0, initfun (p, fld) (make_real_state n),
                             initextfun (p, fld) (), initextevfun (p, fld) (),
                             initfun (p, fld) (make_real_state n),
                             Dynamics.Right {h = h0, cst = h0, r = 0.0, tevent = Real.posInf, hist = Dynamics.NoHistory})
    val fOracle = Dynamics.integral (odefun (p, fld), interpfun, NONE, NONE, NONE, NONE, NONE)
    val fGen    = vdp_integral (odefun (p, fld), interpfun, NONE, NONE, NONE, NONE, NONE)
    val sOracle = iterate (fOracle, buildInitial (), nsteps)
    val sGen    = iterate (fGen, buildInitial (), nsteps)
in
val () =
    case (sOracle, sGen) of
        (Dynamics.ContState (xo, _, yo, _, _, _, _), Dynamics.ContState (xg, _, yg, _, _, _, _)) =>
        (print ("vdp: xOracle=" ^ Real.toString xo ^ " xGen=" ^ Real.toString xg ^ "\n");
         print ("vdp: yOracle=" ^ showArr yo ^ "\n");
         print ("vdp: yGen=" ^ showArr yg ^ "\n");
         report ("vdp", maxAbsDiff (yo, yg), 1E~9))
      | _ => print "vdp: FAIL (unexpected state shape)\n"
end

(* ---- iaf (EVENT) ---- *)
local
    open IafModel
    val p = paramfun ()
    val fld = fieldfun ()
    val h0 = 0.001
    val nsteps = 20000
    fun buildInitial () =
        case initcondfun of
            SOME icf =>
            Dynamics.EventState (0.0, 0.0, initfun (p, fld) (make_real_state n), icf (make_real_state nev),
                                  initextfun (p, fld) (), initextevfun (p, fld) (),
                                  initfun (p, fld) (make_real_state n),
                                  initfun (p, fld) (make_real_state n),
                                  icf (make_real_state nev),
                                  Dynamics.Right {h = h0, cst = h0, r = 0.0, tevent = Real.posInf, hist = Dynamics.NoHistory},
                                  Dynamics.RootBefore)
          | NONE => raise Fail "iaf: expected initcondfun"
    val fcondOpt = case condfun of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fposOpt  = case posfun  of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fnegOpt  = case negfun  of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fOracle = Dynamics.integral (odefun (p, fld), interpfun, fcondOpt, fposOpt, fnegOpt, NONE, NONE)
    val fGen    = iaf_integral (odefun (p, fld), interpfun, fcondOpt, fposOpt, fnegOpt, NONE, NONE)
    val sOracle = iterate (fOracle, buildInitial (), nsteps)
    val sGen    = iterate (fGen, buildInitial (), nsteps)
in
val () =
    case (sOracle, sGen) of
        (Dynamics.EventState (xo, _, yo, _, _, _, _, _, _, _, _),
         Dynamics.EventState (xg, _, yg, _, _, _, _, _, _, _, _)) =>
        (print ("iaf: xOracle=" ^ Real.toString xo ^ " xGen=" ^ Real.toString xg ^ "\n");
         print ("iaf: yOracle=" ^ showArr yo ^ "\n");
         print ("iaf: yGen=" ^ showArr yg ^ "\n");
         report ("iaf", maxAbsDiff (yo, yg), 1E~9))
      | _ => print "iaf: FAIL (unexpected state shape)\n"
end

(* ---- iafrefr (REGIME) ---- *)
local
    open IafrefrModel
    val p = paramfun ()
    val fld = fieldfun ()
    val h0 = 0.001
    val nsteps = 20000
    fun buildInitial () =
        case (initcondfun, dinitfun, initregfun) of
            (SOME icf, SOME dif, SOME irf) =>
            Dynamics.RegimeState (0.0, 0.0, initfun (p, fld) (make_real_state n), icf (make_real_state nev),
                                   dif (p, fld) (make_real_state ndsc), irf (make_bool_state nregime),
                                   initextfun (p, fld) (), initextevfun (p, fld) (),
                                   initfun (p, fld) (make_real_state n),
                                   initfun (p, fld) (make_real_state n),
                                   icf (make_real_state nev),
                                   Dynamics.Right {h = h0, cst = h0, r = 0.0, tevent = Real.posInf, hist = Dynamics.NoHistory},
                                   Dynamics.RootBefore)
          | _ => raise Fail "iafrefr: expected initcondfun/dinitfun/initregfun"
    val fcondOpt = case condfun of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fposOpt  = case posfun  of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fnegOpt  = case negfun  of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fdiscreteOpt = case dposfun of SOME f => SOME (f (p, fld)) | NONE => NONE
    val fregimeOpt = regfun
    val fOracle = Dynamics.integral (odefun (p, fld), interpfun, fcondOpt, fposOpt, fnegOpt, fdiscreteOpt, fregimeOpt)
    val fGen    = iafrefr_integral (odefun (p, fld), interpfun, fcondOpt, fposOpt, fnegOpt, fdiscreteOpt, fregimeOpt)
    val sOracle = iterate (fOracle, buildInitial (), nsteps)
    val sGen    = iterate (fGen, buildInitial (), nsteps)
in
val () =
    case (sOracle, sGen) of
        (Dynamics.RegimeState (xo, _, yo, _, _, _, _, _, _, _, _, _, _),
         Dynamics.RegimeState (xg, _, yg, _, _, _, _, _, _, _, _, _, _)) =>
        (print ("iafrefr: xOracle=" ^ Real.toString xo ^ " xGen=" ^ Real.toString xg ^ "\n");
         print ("iafrefr: yOracle=" ^ showArr yo ^ "\n");
         print ("iafrefr: yGen=" ^ showArr yg ^ "\n");
         report ("iafrefr", maxAbsDiff (yo, yg), 1E~9))
      | _ => print "iafrefr: FAIL (unexpected state shape)\n"
end
