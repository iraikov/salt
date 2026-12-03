;;;; regenerate.scm -- regenerates dynamics.sml's `integral` function
;;;; from step-scheduler.scm's IR and writes the result to
;;;; sml-lib/dynamics/integral.generated.sml for review. Standalone
;;;; (like mlton-check/generate_models.scm) -- not part of tests/run.scm
;;;; or any build step. Run from the repo root:
;;;;
;;;;   /home/igr/bin/chicken6/bin/csi -s sml-lib/dynamics/regenerate.scm
;;;;
;;;; then compare the output against dynamics.sml's hand-written
;;;; `integral` (the span from `fun integral (RegimeStepper stepper,...)`
;;;; through the final `| integral _ = raise Fail "integral: unsupported
;;;; stepper configuration"`) before splicing. See
;;;; hybrid-semantics-testing-plan.md (memory bank, project
;;;; Scheme_Hybrid_Dynamical_Systems), section 4b.

(import scheme scheme.base (chicken base) (chicken port) salt (prefix wl-pprint wl:))

(define out-path "sml-lib/dynamics/integral.generated.sml")

(let* ((regime-m (make-phase-cycle-scheduler has-regime?: #t))
       (event-m  (make-phase-cycle-scheduler has-regime?: #f))
       (flat-m   (make-flat-step-scheduler))
       (doc (step-scheduler->SML-combined (list regime-m event-m flat-m))))
  (let ((p (open-output-file out-path)))
    (wl:pretty 1.0 80 p doc)
    (close-output-port p))
  (print "generated " out-path))
