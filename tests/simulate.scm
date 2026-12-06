;;;; tests/simulate.scm
;;;;
;;;; Simulations of the test models with compiled kernels on the drivers of
;;;; the ode egg: compiled and interpreted kernels, and the compiled
;;;; stepper and ode-erk's Scheme stepper, give the same trajectories bit
;;;; for bit; the compiled driver gives the Scheme driver's states; integrate-and-fire spike times match their
;;;; closed forms; models with events produce them.  Included from run.scm
;;;; after kernels.scm (which defines kernel-cache).

;; The states of a phase-cycle simulation: a list of (x . y-copy).
(define (trajectory cm tmax . opts)
  (let ((states '()))
    (apply salt-simulate cm tmax
           on-state: (lambda (st sch)
                       (set! states (cons (cons (hybrid-state-ref sch st 'x)
                                                (f64vector->list (hybrid-state-ref sch st 'y)))
                                          states)))
           opts)
    (reverse states)))

;; Times of the states where an event was located (root RootFound).
(define (spike-times cm tmax . opts)
  (let ((times '()))
    (apply salt-simulate cm tmax
           on-state: (lambda (st sch)
                       (when (eq? (hybrid-root-tag (hybrid-state-ref sch st 'root)) 'found)
                         (set! times (cons (hybrid-state-ref sch st 'x) times))))
           opts)
    (reverse times)))

;; Every state of a simulation as a list of its field values (the root as
;; tag, index and owed steps, the controller state as a list), without the
;; recycled buffers ynext, yrsp and enext.
(define (full-states cm tmax . opts)
  (let ((states '()))
    (apply salt-simulate cm tmax
           on-state: (lambda (st sch)
                       (define (ref f) (hybrid-state-ref sch st f))
                       (set! states
                             (cons (map (lambda (f)
                                          (let ((v (ref f)))
                                            (case f
                                              ((y e d) (and v (f64vector->list v)))
                                              ((r) (and v (vector->list v)))
                                              ((cst) (list (controller-state-accepted? v) (controller-state-h v)
                                                           (controller-state-cst v) (controller-state-r v)
                                                           (controller-state-tevent v)))
                                              ((root) (and v (cases hybrid-root v
                                                               (RootBefore () '(before))
                                                               (RootStep (hs) (list 'step hs))
                                                               (RootFound (i hs) (list 'found i hs))
                                                               (RootAfter (i hs) (list 'after i hs)))))
                                              (else v))))
                                        (filter (lambda (f) (not (memq f '(ynext yrsp enext ext extev))))
                                                (hybrid-state-fields sch)))
                                   states)))
           opts)
    (reverse states)))

(define simulation-times
  '((vdp . 20.0) (iaf . 100.0) (iafrefr . 100.0) (izhfs . 100.0) (iafdelta . 50.0)
    (iafalpha . 50.0) (ml . 100.0) (adex . 100.0) (hr . 100.0) (wb . 50.0) (pr . 50.0)
    (forced . 100.0)))

(test-group "compiled and interpreted kernels simulate alike"
  (for-each
   (lambda (entry)
     (let* ((name (car entry)) (model (cdr entry))
            (tmax (alist-ref name simulation-times))
            (cm (compile-model name model cache-directory: kernel-cache))
            (a (trajectory cm tmax))
            (b (trajectory (compile-model name model backend: 'interpreted) tmax))
            (c (trajectory cm tmax stepper: 'scheme)))
       (test-assert (format "~a: ~a states to t = ~a" name (length a) tmax)
                    (and (> (length a) 10) (>= (car (last a)) tmax)))
       (test-assert (format "~a: compiled and interpreted, bit for bit" name) (equal? a b))
       (test-assert (format "~a: compiled stepper equals ode-erk's Scheme stepper, bit for bit" name)
                    (equal? a c))
       (test-assert (format "~a: finite states" name)
                    (every (lambda (s) (every finite? (cdr s))) a))))
   test-models))

(test-group "compiled driver equals the Scheme phase-cycle driver"
  (for-each
   (lambda (entry)
     (let* ((name (car entry)) (model (cdr entry))
            (tmax (alist-ref name simulation-times))
            (cm (compile-model name model cache-directory: kernel-cache))
            (a (full-states cm tmax))
            (b (full-states cm tmax driver: 'phase-cycle))
            (c (full-states cm tmax)))
       (test-assert (format "~a: the module holds the compiled driver" name)
                    (procedure? (compiled-model-kernel cm 'driver)))
       (test-assert (format "~a: ~a states, every field bit for bit" name (length a))
                    (and (> (length a) 10) (equal? a b)))
       (test-assert (format "~a: a second simulation reusing the run context is the same" name)
                    (equal? a c))))
   test-models))

(test-group "event times"
  (define (max-error ts expected) (fold (lambda (t e acc) (max acc (abs (- t e)))) 0.0 ts expected))
  ;; integrate-and-fire: period T = tau ln((vreset - vinf)/(theta - vinf)),
  ;; vinf = vL + Isyn/gL, tau = C/gL; with Isyn 20, gL 0.2, vL -70, C 1,
  ;; theta 25, vreset -65: T = 5 ln 19
  (let* ((T (* 5.0 (log 19.0)))
         (iaf-cm (compile-model 'iaf iaf cache-directory: kernel-cache))
         (ts (spike-times iaf-cm 100.0 abstol: 1e-10 reltol: 1e-10))
         (expected (map (lambda (k) (* (+ k 1) T)) (iota (length ts)))))
    (test "iaf: spikes in 100 time units" 6 (length ts))
    (test-assert (format "iaf: spike times k T, max error ~a" (max-error ts expected))
                 (< (max-error ts expected) 1e-7))
    ;; with a refractory period of 5 after each spike, events alternate:
    ;; spike k at k T + (k - 1) 5, release at k (T + 5)
    (let* ((cm (compile-model 'iafrefr iafrefr cache-directory: kernel-cache))
           (ts (spike-times cm 100.0 abstol: 1e-10 reltol: 1e-10))
           (expected (append-map (lambda (k) (list (+ (* (+ k 1) T) (* k 5.0))
                                                   (* (+ k 1) (+ T 5.0))))
                                 (iota (quotient (+ (length ts) 1) 2)))))
      (test-assert (format "iafrefr: spike and release times, max error ~a over ~a events"
                           (max-error ts expected) (length ts))
                   (and (> (length ts) 6) (< (max-error ts expected) 1e-7)))))
  (for-each
   (lambda (name)
     (let ((cm (compile-model name (alist-ref name test-models) cache-directory: kernel-cache)))
       (test-assert (format "~a: events occur" name)
                    (pair? (spike-times cm (alist-ref name simulation-times))))))
   '(izhfs adex iafalpha iafdelta)))

(test-group "assignments are ordered by dependency"
  ;; iafalpha's synaptic current sums conductances that are themselves
  ;; assignments; the sum must be computed after them, so dv/dt depends on
  ;; the synaptic state S (here every state but v).
  (let* ((cm (compile-model 'iafalpha iafalpha cache-directory: kernel-cache))
         (data (compiled-model-initial-data cm))
         (y0 (alist-ref 'y data))
         (n (f64vector-length y0))
         (vi (let loop ((i 0)) (if (= (f64vector-ref y0 i) -35.0) i (loop (+ i 1)))))
         (rhs (compiled-model-kernel cm 'rhs))
         (dv (lambda (fill)
               (let ((y (make-f64vector n fill)) (dy (make-f64vector n 0.0)))
                 (f64vector-set! y vi -35.0)
                 (rhs (f64vector 0.0) y (alist-ref 'p data) (alist-ref 'fld data)
                      (make-f64vector 0) (make-s64vector 0)
                      (alist-ref 'ext data) (alist-ref 'extev data) dy)
                 (f64vector-ref dy vi)))))
    (test-assert "iafalpha: dv/dt depends on the synaptic state"
                 (not (= (dv 0.0) (dv 0.5))))))

(test-group "phase-cycle engine: float kernel and controllers"
  ;; the compiled 'float stepper and ode-erk's Scheme 'float stepper give
  ;; the same trajectories bit for bit, with each controller
  (for-each
   (lambda (name)
     (let ((cm (compile-model name (alist-ref name test-models) stepper-kernel: 'float
                              cache-directory: kernel-cache))
           (tmax (alist-ref name simulation-times)))
       (for-each
        (lambda (controller)
          (let ((a (trajectory cm tmax kernel: 'float controller: controller))
                (b (trajectory cm tmax kernel: 'float controller: controller stepper: 'scheme)))
            (test-assert (format "~a, ~a controller: ~a states, compiled and Scheme float steppers bit for bit"
                                 name controller (length a))
                         (and (> (length a) 10) (>= (car (last a)) tmax) (equal? a b)))))
        '(rcl pi h211b))))
   '(iaf iafrefr izhfs pr forced))
  ;; the compiled driver with the 'float kernel equals the Scheme
  ;; phase-cycle driver with the compiled float stepper, field by field
  (for-each
   (lambda (entry)
     (let* ((name (car entry))
            (cm (compile-model name (cdr entry) stepper-kernel: 'float cache-directory: kernel-cache))
            (tmax (alist-ref name simulation-times))
            (a (full-states cm tmax kernel: 'float))
            (b (full-states cm tmax kernel: 'float driver: 'phase-cycle)))
       (test-assert (format "~a, float kernel: the module holds the compiled driver" name)
                    (procedure? (compiled-model-kernel cm 'driver)))
       (test-assert (format "~a, float kernel: compiled driver equals the phase-cycle driver, ~a states"
                            name (length a))
                    (and (> (length a) 10) (equal? a b)))))
   test-models)
  ;; integrate-and-fire spike times k T with every combination
  (let* ((T (* 5.0 (log 19.0)))
         (cm (compile-model 'iaf iaf stepper-kernel: 'float cache-directory: kernel-cache)))
    (for-each
     (lambda (kernel)
       (for-each
        (lambda (controller)
          (let* ((ts (spike-times cm 100.0 kernel: kernel controller: controller abstol: 1e-10 reltol: 1e-10))
                 (err (fold (lambda (t k acc) (max acc (abs (- t (* (+ k 1) T))))) 0.0 ts (iota (length ts)))))
            (test-assert (format "iaf, ~a kernel, ~a controller: ~a spikes, max error ~a" kernel controller
                                 (length ts) err)
                         (and (= (length ts) 6) (< err 1e-7)))))
        '(rcl pi i h312pid)))
     '(rcl float)))
  ;; SML code generation: the stepper and controller of the model
  (let* ((sim (simcreate (elaborate iafrefr)))
         (sml (lambda opts
                (call-with-output-string (lambda (p) (apply codegen-ODE/ML 'iafrefr sim out: p opts))))))
    (test-assert "codegen-ODE/ML: the default controller is the rcl controller"
                 (substring-index "val stepcontroller = Dynamics.RclController" (sml)))
    (test-assert "codegen-ODE/ML: solver 'fdp selects the floating-point DOPRI5 stepper and interpolant"
                 (let ((s (sml solver: 'fdp)))
                   (and (substring-index "make_stepper_fdp" s) (substring-index "make_regime_stepper_fdp" s)
                        (substring-index "interp_fdp" s))))
    (test-assert "codegen-ODE/ML: a filter controller"
                 (substring-index "Dynamics.filter_controller (4, \"h211b\")"
                                  (sml solver: 'fdp controller: 'h211b)))
    (test-assert "codegen-ODE/ML: the PI controller needs DOPRI5"
                 (condition-case (begin (sml solver: 'rkoz3 controller: 'pi) #f) ((exn) #t)))
    (test-assert "codegen-ODE/ML: unknown solver"
                 (condition-case (begin (sml solver: 'nonesuch) #f) ((exn) #t)))))

(delete-directory kernel-cache #t)
