;;;; Regenerates mlton-check/{vdp,iaf,iafrefr,forced}.sml,
;;;; mlton-check/{vdp,iaf,iafrefr,forced}_fdp.sml (with the floating-point DOPRI5
;;;; stepper) and mlton-check/{vdp,iaf,iafrefr,forced}_step_scheduler.sml from the current salt
;;;; codegen.scm/step-scheduler.scm. Run from the repo root:
;;;;
;;;;   /home/igr/bin/chicken6/bin/csi -s mlton-check/generate_models.scm
;;;;
;;;; then rebuild+run the harness per mlton-check/README.md. Not part of
;;;; the salt egg or the tests/run.scm suite -- a standalone reproduction
;;;; script for the numeric validation described in
;;;; hybrid-machine-ir-plan.md section 9.

(import scheme scheme.base (chicken base) (chicken pathname) salt)

(define (gen name model)
  (let* ((elab (elaborate model))
         (sim (simcreate elab))
         (sml-path (string-append "mlton-check/" (symbol->string name) ".sml"))
         (scheduler-path (string-append "mlton-check/" (symbol->string name) "_step_scheduler.sml")))
    (let ((p (open-output-file sml-path)))
      (codegen-ODE/ML name sim out: p libs: '() solver: 'rkdp)
      (close-output-port p))
    (let ((p (open-output-file scheduler-path)))
      (codegen-ODE/StepSchedulerSML name sim out: p)
      (close-output-port p))
    (print "generated " sml-path " and " scheduler-path)
    ;; the same model with the floating-point DOPRI5 stepper, for the oracle of
    ;; the ode egg's engine options
    (let* ((fdp-path (string-append "mlton-check/" (symbol->string name) "_fdp.sml"))
           (p (open-output-file fdp-path)))
      (codegen-ODE/ML name sim out: p libs: '() solver: 'fdp)
      (close-output-port p)
      (print "generated " fdp-path))))

;; Van der Pol oscillator (CONT)
(define vdp
  (parse
   `(
     (define x = unknown -0.25)
     (define y = unknown 1.0)
     ((der(x)) = (1 - y ^ 2) * x - y )
     ((der(y)) = x)
     )
   ))

;; Leaky integrate-and-fire neuron (EVENT)
(define iaf
  (parse
   `(
     (define Isyn = parameter 20.0)
     (define gL   = parameter 0.2)
     (define vL   = parameter -70.0)
     (define C    = parameter 1.0)
     (define theta  = parameter 25.0)
     (define vreset = parameter -65.0)

     (define v = unknown vreset)

     ((der(v)) = ( ((- gL) * (v - vL)) + Isyn) / C)

     (event (v - theta)
            ((v := vreset))
            )
     )
   ))

;; Leaky integrate-and-fire neuron with refractory period (REGIME)
(define iafrefr
  (parse
   `(
     (define Isyn = parameter 20.0)
     (define gL   = parameter 0.2)
     (define vL   = parameter -70.0)
     (define C    = parameter 1.0)
     (define theta  = parameter 25.0)
     (define vreset = parameter -65.0)
     (define trefractory = parameter (dim Time) 5.0 * ms)

     (define v = unknown vreset)
     (define trefr = discrete (dim Time) 0.0 * ms)

     (structural-event subthreshold
      (
       ((der(v)) = ( ((- gL) * (v - vL)) + Isyn) / C)
       )
      (refractory (v - theta)
       (
        (v := vreset)
        (trefr := t + trefractory)
        )
       ))

      (structural-event refractory
        (
         ((der(v)) = 0.0)
        )
        (subthreshold (t - trefr) ())
        )
     )
   ))

;; Leaky integrate-and-fire neuron with a sinusoidal input current
;; (EVENT; the right-hand side depends on t)
(define forced
  (parse
   `(
     (define Isyn = parameter 20.0)
     (define Iamp = parameter 10.0)
     (define omega = parameter 0.5)
     (define gL   = parameter 0.2)
     (define vL   = parameter -70.0)
     (define C    = parameter 1.0)
     (define theta  = parameter 25.0)
     (define vreset = parameter -65.0)

     (define v = unknown vreset)

     ((der(v)) = ( ((- gL) * (v - vL)) + Isyn + (Iamp * sin(omega * t))) / C)

     (event (v - theta)
            ((v := vreset))
            )
     )
   ))

(gen 'vdp vdp)
(gen 'iaf iaf)
(gen 'iafrefr iafrefr)
(gen 'forced forced)
