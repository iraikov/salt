;;;; tests/run.scm
;;;;
;;;; salt's test suite: elaboration and code generation of every test
;;;; model, structural tests of the step-scheduler IR and the CRUNCH
;;;; helpers, the per-point kernels compiled with CRUNCH, and simulations
;;;; of every model on the drivers of the ode egg, including the compiled
;;;; driver.  Run by chicken-install -test, or with csi -s run.scm from
;;;; this directory.
;;;; Nothing here needs MLton.

(import scheme (scheme base) (chicken base) (chicken format) (chicken condition)
        (chicken port) (chicken file) (chicken file posix) (chicken pathname) (chicken string)
        (only srfi-1 filter every fold iota last append-map) (only srfi-13 string-suffix?)
        srfi-4 (chicken flonum) datatype test salt salt-crunch ode-hybrid
        (only ode-crunch crunch-unit-locals))

;; assert in the included structural tests reports through the test egg.
(define-syntax assert
  (syntax-rules ()
    ((_ e) (test-assert (format "~s" 'e) e))))

(include "models.scm")

(test-begin "salt")

(test-group "elaboration and code generation"
  (for-each
   (lambda (entry)
     (let ((name (car entry)) (model (cdr entry)))
       (test-assert (format "~a: elaborate, simcreate, codegen-ODE" name)
                    (let* ((sim (simcreate (elaborate model)))
                           (sysdefs (codegen-ODE sim)))
                      (and (assq 'rhsfun sysdefs) #t)))))
   test-models))

(test-begin "step-scheduler IR and CRUNCH helpers (structural)")
(include "structural.scm")
(test-end "step-scheduler IR and CRUNCH helpers (structural)")

(include "kernels.scm")
(include "simulate.scm")

(test-end "salt")
(test-exit)
