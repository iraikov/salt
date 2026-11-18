fun vdp_integral (ContStepper stepper, finterp, NONE, fpos, fneg, NONE, NONE) =
  let val fstepper = adaptive_stepper stepper
  in fn (ContState (x, cx, y, ext, extev, ynext, cst)) =>
      let
          val h = controller_h cst
      in
          let
              val (x2, cx2) = csum (x, cx, h)
          in
              let
                  val (y2, h2, cst2, w) = fstepper (
                   ext,
                   extev,
                   h,
                   x,
                   y,
                   ynext,
                   cst
                  )
              in
                  ContState (x2, cx2, y2, ext, extev, y, cst2)
              end
          end
      end
    | _ => raise Fail "integral: invalid continuous state"
  end
  | vdp_integral _ = raise Fail "integral: unsupported stepper configuration"