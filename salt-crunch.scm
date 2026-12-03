;;;; salt-crunch.scm
;;;;
;;;; Compiles the per-point kernels of a salt model (codegen-ODE/Kernels)
;;;; with the embedded CRUNCH compiler, loads them into the running
;;;; process, and simulates the model with the drivers of the ode egg.
;;;;
;;;; compile-model generates the kernel module of a model and compiles and
;;;; loads it with crunch-compile-module (ode-crunch): compiled libraries
;;;; are cached under a hash of their source, and when the compiler fails
;;;; or is missing the same kernels are interpreted instead, with a
;;;; warning; the compiled model records which happened.
;;;;
;;;; The module also holds an explicit Runge-Kutta stepper for one tableau
;;;; (ode-codegen's tableau->crunch), which calls the model's rhs kernel
;;;; directly, so that a whole adaptive step runs in compiled code.
;;;;
;;;; With salt's stepper arithmetic ('rcl), the module also holds the
;;;; model's step scheduler compiled with ode-crunch-hybrid, so that a
;;;; whole simulation runs in one call into compiled code.
;;;;
;;;; compiled-model->hybrid-model adapts the kernels to ode-hybrid's model
;;;; procedures, and salt-simulate runs a model with the compiled driver
;;;; (the default), with ode-hybrid's phase-cycle driver (the same
;;;; semantics, salt's SML runtime, in Scheme) or with hybrid-solve (event
;;;; location in ode-solver).

(module salt-crunch

  (compile-model compiled-model? compiled-model-name compiled-model-kernels
   compiled-model-info compiled-model-backend compiled-model-definitions
   compiled-model-kernel compiled-model-initial-data compiled-model-stepper
   compiled-model->hybrid-model salt-simulate)

  (import scheme (scheme base) (chicken base) (chicken format) (chicken fixnum)
          srfi-4
          salt
          ode-tableau ode-crunch ode-codegen ode-hybrid ode-tableau-catalog
          ode-step-scheduler ode-crunch-hybrid)

  (define (warn fmt . args)
    (let ((p (current-error-port)))
      (display "salt-crunch: " p)
      (display (apply format #f fmt args) p)
      (newline p)))

  ;;;; ------------------------------------------------------------
  ;;;; Compiled models
  ;;;; ------------------------------------------------------------

  (define-record-type compiled-model
    (make-compiled-model name kernels info backend definitions stepper context)
    compiled-model?
    (name compiled-model-name) (kernels compiled-model-kernels)
    (info compiled-model-info) (backend compiled-model-backend)
    (definitions compiled-model-definitions)
    ;; (tableau . kernel) of the compiled stepper, or #f
    (stepper compiled-model-stepper)
    ;; the run context of the compiled driver, made on first use
    (context compiled-model-context compiled-model-context-set!))

  ;; The step scheduler for a model with the given kernel kinds (as
  ;; hybrid-model-step-scheduler chooses it).
  (define (kinds->step-scheduler kinds)
    (cond ((memq 'regime kinds) (make-phase-cycle-scheduler has-regime?: #t))
          ((memq 'cond kinds) (make-phase-cycle-scheduler has-regime?: #f))
          (else (make-flat-step-scheduler))))

  ;; The CRUNCH forms of the compiled driver of a model whose kernels are
  ;; named prefix_<kind>, stepping with the stepper kernels of
  ;; stepper-names: (values forms install).
  (define (driver-forms prefix kinds tab stepper-names)
    (let* ((kn (lambda (k) (string->symbol (string-append prefix "_" (symbol->string k)))))
           (call (lambda (k) (and (memq k kinds)
                                  (lambda (tv y e d r out) `(,(kn k) ,tv ,y ,e p fld ,d ,r ext extev ,out))))))
      (receive (run forms)
          (step-scheduler->crunch (kinds->step-scheduler kinds) (string-append prefix "_drv")
                                  stepper: stepper-names stages: (tableau-stages tab)
                                  cond-call: (call 'cond) pos-call: (call 'pos) neg-call: (call 'neg)
                                  dsc-call: (and (memq 'dsc kinds)
                                                 (lambda (tv y e d out) `(,(kn 'dsc) ,tv ,y ,e ,d p fld ,out)))
                                  regime-call: (and (memq 'regime kinds)
                                                    (lambda (e r out) `(,(kn 'regime) ,e ,r ,out))))
        (values forms (list (cons 'driver run))))))

  ;; Arguments every stepper kernel passes through to the rhs kernel.
  (define stepper-extra-args
    '((p . f64vector) (fld . f64vector) (d . f64vector) (r . s64vector)
      (ext . f64vector) (extev . f64vector)))

  ;; The kernel of the given kind, or #f.
  (define (compiled-model-kernel cm kind)
    (alist-ref kind (compiled-model-kernels cm)))

  ;; Generates, compiles and loads the kernels of model (a parsed model, as
  ;; returned by parse, or a simulation description from simcreate).
  ;;
  ;;   backend          'compiled (default) or 'interpreted
  ;;   tab              explicit tableau of the compiled stepper (default
  ;;                    DOPRI5), or #f for none
  ;;   stepper-kernel   'rcl (default: salt's arithmetic) or 'fast; with
  ;;                    'rcl the module also holds the compiled driver (a
  ;;                    step scheduler compiled by ode-crunch-hybrid)
  ;;   cache-directory  as ode-crunch-cache-directory
  ;;   csc              as ode-crunch-csc
  ;;
  ;; A failed compilation falls back to interpreted kernels with a warning.
  (define (compile-model name model #!key (backend 'compiled) (libs '())
                         (tab dopri5) (stepper-kernel 'rcl)
                         (cache-directory (ode-crunch-cache-directory))
                         (csc (ode-crunch-csc)))
    (let* ((sim (if (astdecls? model) (simcreate (elaborate model)) model))
           (prefix (kernel-prefix name))
           (rhs-name (string->symbol (string-append prefix "_rhs"))))
      (receive (stepper-forms stepper-install)
          (if tab
              (tableau->crunch tab kernel: stepper-kernel prefix: prefix
                               rhs-call: (lambda (tv y out) `(,rhs-name ,tv ,y p fld d r ext extev ,out))
                               extra-args: stepper-extra-args)
              (values '() '()))
        (let-values (((text definitions info)
                      (codegen-ODE/Kernels name sim libs: libs extra-forms: stepper-forms
                                           extra-install: (map (lambda (k)
                                                                 (cons (symbol-append 'stepper- (car k)) (cdr k)))
                                                               stepper-install)
                                           driver-forms: (and tab (eq? stepper-kernel 'rcl)
                                                              (lambda (kinds)
                                                                (driver-forms prefix kinds tab stepper-install))))))
          (receive (kernels compiled?)
              (crunch-compile-module text backend: backend cache-directory: cache-directory csc: csc
                                     on-failure: (lambda (msg)
                                                   (warn "~a: ~a; using interpreted kernels" name msg)))
            (make-compiled-model name kernels info (if compiled? 'compiled 'interpreted) definitions
                                 (and tab (cons tab stepper-kernel)) #f))))))

  ;; Initial data of a compiled model, as an alist: p, fld, y, d, r (a
  ;; vector of booleans), ext, extev and e (thresholds, all -inf).
  (define (compiled-model-initial-data cm)
    (let* ((info (compiled-model-info cm))
           (size (lambda (k) (or (alist-ref k info) 0)))
           (k (lambda (kind) (compiled-model-kernel cm kind)))
           (p (make-f64vector (size 'nparam) 0.0))
           (fld (make-f64vector (size 'nfield) 0.0))
           (y (make-f64vector (size 'n) 0.0))
           (d (make-f64vector (size 'ndsc) 0.0))
           (ext (make-f64vector (size 'next) 0.0))
           (extev (make-f64vector (size 'nextev) 0.0)))
      (when (k 'param) ((k 'param) p))
      (when (k 'field) ((k 'field) fld))
      ((k 'init) p fld y)
      (when (k 'dinit) ((k 'dinit) p fld d))
      (when (k 'initext) ((k 'initext) p fld ext))
      (when (k 'initextev) ((k 'initextev) p fld extev))
      `((p . ,p) (fld . ,fld) (y . ,y) (d . ,d)
        (r . ,(list->vector (alist-ref 'r0 info)))
        (ext . ,ext) (extev . ,extev)
        (e . ,(make-f64vector (size 'nev) -inf.0)))))

  ;; An ode-hybrid model calling the kernels of cm, and the initial data
  ;; (see compiled-model-initial-data): (values hybrid-model data).
  (define (compiled-model->hybrid-model cm)
    (let* ((data (compiled-model-initial-data cm))
           (info (compiled-model-info cm))
           (k (lambda (kind) (compiled-model-kernel cm kind)))
           (p (alist-ref 'p data)) (fld (alist-ref 'fld data))
           (ext (alist-ref 'ext data)) (extev (alist-ref 'extev data))
           (nregime (alist-ref 'nregime info)) (ndsc (alist-ref 'ndsc info))
           (empty (make-f64vector 0))
           (tv (make-f64vector 1 0.0))
           (rs (make-s64vector nregime 0))
           (rhs (k 'rhs)) (cnd (k 'cond)) (pos (k 'pos)) (neg (k 'neg))
           (dsc (k 'dsc)) (reg (k 'regime)))
      ;; regime flags: vector of booleans <-> s64vector of 1/0
      (define (flags->s64 r)
        (when r
          (do ((i 0 (fx+ i 1))) ((fx= i nregime))
            (s64vector-set! rs i (if (vector-ref r i) 1 0))))
        rs)
      (define (dv d) (or d empty))
      (values
       (make-hybrid-model
        n: (alist-ref 'n info) nev: (alist-ref 'nev info)
        rhs!: (lambda (t y d r ydot)
                (f64vector-set! tv 0 t)
                (rhs tv y p fld (dv d) (flags->s64 r) ext extev ydot))
        cond!: (and cnd (lambda (t y e d r eout)
                          (f64vector-set! tv 0 t)
                          (cnd tv y e p fld (dv d) (flags->s64 r) ext extev eout)
                          eout))
        pos!: (and pos (lambda (t y e d r yout)
                         (f64vector-set! tv 0 t)
                         (pos tv y e p fld (dv d) (flags->s64 r) ext extev yout)
                         yout))
        neg!: (and neg (lambda (t y e d r yout)
                         (f64vector-set! tv 0 t)
                         (neg tv y e p fld (dv d) (flags->s64 r) ext extev yout)
                         yout))
        dsc: (and dsc (lambda (t y e d)
                        (let ((dout (make-f64vector ndsc 0.0)))
                          (f64vector-set! tv 0 t)
                          (dsc tv y e d p fld dout)
                          dout)))
        regime: (and reg (lambda (e r)
                           (let ((rout (make-s64vector nregime 0)))
                             (reg e (flags->s64 r) rout)
                             (list->vector (map (lambda (x) (not (= x 0))) (s64vector->list rout)))))))
       data)))

  ;; A stepper over the compiled stepper kernels of cm, and the procedure
  ;; that gives it the current discrete state and regime flags:
  ;; (values stepper set-context!).
  (define (compiled-stepper cm data)
    (let* ((info (compiled-model-info cm))
           (tab (car (compiled-model-stepper cm)))
           (kernel (cdr (compiled-model-stepper cm)))
           (nregime (alist-ref 'nregime info))
           (empty (make-f64vector 0))
           (d empty)
           (rs (make-s64vector nregime 0))
           (args (list (alist-ref 'p data) (alist-ref 'fld data)))
           (tail (list (alist-ref 'ext data) (alist-ref 'extev data)))
           (kernels (map (lambda (k) (cons k (compiled-model-kernel cm (symbol-append 'stepper- k))))
                         '(step dense salt-error))))
      (values
       (make-crunch-stepper tab kernels (alist-ref 'n info) kernel: kernel
                            extra: (lambda () (append args (list d rs) tail)))
       (lambda (dd r)
         (set! d (or dd empty))
         (when r
           (do ((i 0 (fx+ i 1))) ((fx= i nregime))
             (s64vector-set! rs i (if (vector-ref r i) 1 0))))))))

  ;; The run context of cm's compiled driver, made on first use and reset
  ;; to the initial data for every simulation.
  (define (driver-context cm data h0)
    (let* ((info (compiled-model-info cm))
           (k (lambda (kind) (compiled-model-kernel cm kind)))
           (regime? (and (k 'regime) #t))
           (nd (if regime? (alist-ref 'ndsc info) 0))
           (nr (alist-ref 'nregime info))
           (ctx (or (compiled-model-context cm)
                    (let ((c (make-crunch-hybrid-context
                              (k 'driver) (alist-ref 'n info)
                              nev: (alist-ref 'nev info) nd: nd nr: nr
                              stages: (tableau-stages (car (compiled-model-stepper cm)))
                              phase-cycle?: (and (k 'cond) #t)
                              p: (alist-ref 'p data) fld: (alist-ref 'fld data)
                              ext: (alist-ref 'ext data) extev: (alist-ref 'extev data))))
                      (compiled-model-context-set! cm c)
                      c))))
      (crunch-hybrid-context-reset! ctx 0.0 (alist-ref 'y data) h0
                                    e0: (alist-ref 'e data)
                                    d0: (and (> nd 0) (alist-ref 'd data))
                                    r0: (and (> nr 0) (alist-ref 'r data)))))

  ;; A recorded state of the compiled driver as a state of scheduler sch
  ;; (make-hybrid-state's layout); the buffers ynext, yrsp and enext are
  ;; not recorded and read as #f.
  (define (record->state rc sch data)
    (receive (x cx tag i ctl hs y e d r) (apply values rc)
      (let* ((hs* (lambda () (or hs (error 'salt-simulate "owed-step stack deeper than recorded" x))))
             (vals `((x . ,x) (cx . ,cx) (y . ,(list->f64vector y)) (e . ,(list->f64vector e))
                     (d . ,(and (pair? d) (list->f64vector d))) (r . ,(and (pair? r) (list->vector r)))
                     (ext . ,(alist-ref 'ext data)) (extev . ,(alist-ref 'extev data))
                     (ynext . #f) (yrsp . #f) (enext . #f)
                     (cst . ,(make-controller-state (list-ref ctl 4) (list-ref ctl 0) (list-ref ctl 1)
                                                    (list-ref ctl 2) (list-ref ctl 3)))
                     (root . ,(case tag
                                ((before) (RootBefore)) ((step) (RootStep (hs*)))
                                ((found) (RootFound i (hs*))) ((after) (RootAfter i (hs*)))
                                (else #f))))))
        (list->vector (map (lambda (f) (cdr (assq f vals))) (hybrid-state-fields sch))))))

  ;; Simulates cm from t = 0 to tmax.
  ;;
  ;;   driver   'compiled (default): the step scheduler of the model
  ;;            compiled with the stepper into cm's module (salt's SML
  ;;            runtime semantics, as 'phase-cycle with the compiled
  ;;            stepper), run in one call per tmax; used when cm has a
  ;;            compiled 'rcl stepper for tab and stepper is 'compiled,
  ;;            otherwise 'phase-cycle is used.
  ;;            'phase-cycle: ode-hybrid's phase-cycle driver with the salt
  ;;            engine, tableau tab; stepper 'compiled (default) uses the
  ;;            compiled stepper of cm when it is for tab, 'scheme ode-erk's
  ;;            rcl stepper.
  ;;            Both take the initial step h0, tolerances abstol/reltol,
  ;;            maxstep and max-steps; (on-state state step-scheduler) is
  ;;            called with every state, and the result is (values
  ;;            final-state step-scheduler); hybrid-state-ref reads a
  ;;            state's fields.
  ;;            'solver: hybrid-solve with tab, rtol/atol; on-event is called
  ;;            at every event, and the result is hybrid-solve's.
  (define (salt-simulate cm tmax #!key (driver 'compiled) (tab dopri5) (h0 0.001) (stepper 'compiled)
                         (abstol 1e-6) (reltol 1e-3) (maxstep 0.5) (on-state #f)
                         (rtol 1e-8) (atol 1e-10) (on-event #f) (max-steps 10000000))
    (receive (hm data) (compiled-model->hybrid-model cm)
      (let* ((info (compiled-model-info cm))
             (compiled-stepper? (and (eq? stepper 'compiled) (compiled-model-stepper cm)
                                     (eq? (car (compiled-model-stepper cm)) tab)
                                     (eq? (cdr (compiled-model-stepper cm)) 'rcl)))
             (driver (if (and (eq? driver 'compiled)
                              (not (and compiled-stepper? (compiled-model-kernel cm 'driver))))
                         'phase-cycle
                         driver)))
        (define (opt-d) (and (> (alist-ref 'ndsc info) 0) (alist-ref 'd data)))
        (define (opt-r) (and (> (alist-ref 'nregime info) 0) (alist-ref 'r data)))
        (case driver
          ((compiled)
           (let* ((sch (hybrid-model-step-scheduler hm))
                  (ctx (driver-context cm data h0))
                  (count (crunch-hybrid-run! ctx tmax max-steps: max-steps
                                             abstol: abstol reltol: reltol maxstep: maxstep)))
             (let loop ((k 0) (last #f))
               (if (= k count)
                   (values (or last (make-hybrid-state hm sch 0.0 (alist-ref 'y data) h0
                                                       e0: (alist-ref 'e data) d0: (opt-d) r0: (opt-r)))
                           sch)
                   (let ((st (record->state (crunch-hybrid-record ctx k) sch data)))
                     (when on-state (on-state st sch))
                     (loop (+ k 1) st))))))
          ((phase-cycle)
           (let ((eng (if compiled-stepper?
                          (receive (st set-context!) (compiled-stepper cm data)
                            (make-salt-engine hm tab abstol: abstol reltol: reltol maxstep: maxstep
                                              stepper: st set-context!: set-context!))
                          (make-salt-engine hm tab abstol: abstol reltol: reltol maxstep: maxstep))))
             (receive (step sch) (make-hybrid-integral hm engine: eng)
               (values (hybrid-run step sch
                                   (make-hybrid-state hm sch 0.0 (alist-ref 'y data) h0
                                                      e0: (alist-ref 'e data) d0: (opt-d) r0: (opt-r))
                                   tmax max-steps: max-steps
                                   on-state: (and on-state (lambda (st) (on-state st sch))))
                       sch))))
          ((solver)
           (hybrid-solve hm tab 0.0 (alist-ref 'y data) tmax d0: (opt-d) r0: (opt-r)
                         rtol: rtol atol: atol on-event: on-event))
          (else (error 'salt-simulate "unknown driver" driver))))))

) ; end module salt-crunch
