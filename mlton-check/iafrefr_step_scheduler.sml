fun iafrefr_integral (RegimeStepper stepper, finterp, SOME (RegimeCondition fcond), fpos, fneg, fdiscrete, SOME fregime) =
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
  | iafrefr_integral _ = raise Fail "integral: unsupported stepper configuration"