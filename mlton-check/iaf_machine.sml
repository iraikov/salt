fun iaf_integral (EventStepper stepper, finterp, SOME (SCondition fcond), fpos, fneg, NONE, NONE) =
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
                val (x2, cx2) = csum (x, cx, h)
            in
                let
                    val (y2, hstep, cst2, w) = fstepper (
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
                        val yi = finterp (h, w, x, y) 1.0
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
                             h,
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
                                 RootFound (i, (h::hs2))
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
                                    val hpp = (signal_mul(e_theta,h))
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
                                                  subtract_h (hpp, (h::hs2))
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
                val (x2, cx2) = csum (x, cx, hev)
            in
                let
                    val (y2, _, _, w) = fstepper (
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
                        val e2 = fixthr (fcond (x2, y2, e, ext, extev, enext))
                    in
                        (case frootval (
                         hev,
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
                             RootFound (i, subtract_h (hev, hs))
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
                                 RootFound (i, subtract_h (hev, hs))
                                ))
                             | SOME (Mid i,e_x,e_cx,e_theta,e_y) => let
                                val hpp = (signal_mul(e_theta,hev))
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
                                 RootStep (subtract_h (hev, hs))
                                )))
                    end
                end
            end
        end
        )
      | integral' _ = raise Fail "integral: invalid state"
  in integral' end
  | iaf_integral _ = raise Fail "integral: unsupported stepper configuration"