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
;;;; compiled-model->hybrid-model adapts the kernels to ode-hybrid's model
;;;; procedures, and salt-simulate runs a model with ode-hybrid's
;;;; phase-cycle driver (the semantics of salt's SML runtime, with the
;;;; compiled stepper) or with hybrid-solve (event location in ode-solver).

(module salt-crunch

  (compile-model compiled-model? compiled-model-name compiled-model-kernels
   compiled-model-info compiled-model-backend compiled-model-definitions
   compiled-model-kernel compiled-model-initial-data compiled-model-stepper
   compiled-model->hybrid-model salt-simulate)

  (import scheme (scheme base) (chicken base) (chicken format) (chicken fixnum)
          srfi-4
          salt
          ode-tableau ode-crunch ode-codegen ode-hybrid ode-tableau-catalog)

  (define (warn fmt . args)
    (let ((p (current-error-port)))
      (display "salt-crunch: " p)
      (display (apply format #f fmt args) p)
      (newline p)))

  ;;;; ------------------------------------------------------------
  ;;;; Compiled models
  ;;;; ------------------------------------------------------------

  (define-record-type compiled-model
    (make-compiled-model name kernels info backend definitions stepper)
    compiled-model?
    (name compiled-model-name) (kernels compiled-model-kernels)
    (info compiled-model-info) (backend compiled-model-backend)
    (definitions compiled-model-definitions)
    ;; (tableau . kernel) of the compiled stepper, or #f
    (stepper compiled-model-stepper))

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
  ;;   stepper-kernel   'rcl (default: salt's arithmetic) or 'fast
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
                                                               stepper-install))))
          (receive (kernels compiled?)
              (crunch-compile-module text backend: backend cache-directory: cache-directory csc: csc
                                     on-failure: (lambda (msg)
                                                   (warn "~a: ~a; using interpreted kernels" name msg)))
            (make-compiled-model name kernels info (if compiled? 'compiled 'interpreted) definitions
                                 (and tab (cons tab stepper-kernel))))))))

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

  ;; Simulates cm from t = 0 to tmax.
  ;;
  ;;   driver   'phase-cycle (default): ode-hybrid's phase-cycle driver
  ;;            with the salt engine (salt's SML runtime semantics), tableau
  ;;            tab, initial step h0, tolerances abstol/reltol and maxstep;
  ;;            stepper 'compiled (default) uses the compiled stepper of cm
  ;;            when it is for tab, 'scheme ode-erk's rcl stepper;
  ;;            (on-state state step-scheduler) is called with every
  ;;            state, and the result is (values final-state
  ;;            step-scheduler); hybrid-state-ref reads a state's fields.
  ;;            'solver: hybrid-solve with tab, rtol/atol; on-event is called
  ;;            at every event, and the result is hybrid-solve's.
  (define (salt-simulate cm tmax #!key (driver 'phase-cycle) (tab dopri5) (h0 0.001) (stepper 'compiled)
                         (abstol 1e-6) (reltol 1e-3) (maxstep 0.5) (on-state #f)
                         (rtol 1e-8) (atol 1e-10) (on-event #f) (max-steps 10000000))
    (receive (hm data) (compiled-model->hybrid-model cm)
      (let ((info (compiled-model-info cm)))
        (define (opt-d) (and (> (alist-ref 'ndsc info) 0) (alist-ref 'd data)))
        (define (opt-r) (and (> (alist-ref 'nregime info) 0) (alist-ref 'r data)))
        (case driver
          ((phase-cycle)
           (let ((eng (if (and (eq? stepper 'compiled) (compiled-model-stepper cm)
                               (eq? (car (compiled-model-stepper cm)) tab)
                               (eq? (cdr (compiled-model-stepper cm)) 'rcl))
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
