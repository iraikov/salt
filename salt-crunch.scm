;;;; salt-crunch.scm
;;;;
;;;; Compiles the per-point kernels of a salt model (codegen-ODE/Kernels)
;;;; with the embedded CRUNCH compiler, loads them into the running
;;;; process, and simulates the model with the drivers of the ode egg.
;;;;
;;;; compile-model writes the kernel module of a model to a cache directory,
;;;; compiles it with csc into a loadable library and loads it.  The library
;;;; is named after a hash of its source, so a later process with the same
;;;; model loads it without compiling.  When csc fails or is missing, a
;;;; warning is printed and the same kernel definitions are evaluated by the
;;;; Scheme interpreter instead; the compiled model records which happened.
;;;;
;;;; compiled-model->hybrid-model adapts the kernels to ode-hybrid's model
;;;; procedures, and salt-simulate runs a model with ode-hybrid's
;;;; phase-cycle driver (the semantics of salt's SML runtime) or with
;;;; hybrid-solve (event location in ode-solver).

(module salt-crunch

  (salt-crunch-install-module!
   salt-kernel-cache-directory salt-kernel-csc
   compile-model compiled-model? compiled-model-name compiled-model-kernels
   compiled-model-info compiled-model-backend compiled-model-definitions
   compiled-model-kernel compiled-model-initial-data
   compiled-model->hybrid-model salt-simulate)

  (import scheme (scheme base) (chicken base) (chicken foreign) (chicken file) (chicken pathname)
          (chicken process) (chicken process-context) (chicken process-context posix) (chicken platform)
          (chicken string) (chicken format) (chicken port) (chicken condition)
          (chicken bitwise) (chicken eval) (chicken flonum) (chicken fixnum) (chicken io)
          (only srfi-1 filter-map find append-map)
          (only srfi-13 string-index)
          srfi-4 srfi-69
          salt
          ode-hybrid ode-tableau-catalog)
  (import-for-syntax scheme (chicken base) (chicken io))

  ;;;; ------------------------------------------------------------
  ;;;; Settings
  ;;;; ------------------------------------------------------------

  ;; The directory holding compiled kernel modules: $SALT_KERNEL_CACHE,
  ;; else $XDG_CACHE_HOME/salt/kernels, else ~/.cache/salt/kernels.  #f
  ;; compiles in a new temporary directory.
  (define (default-cache-directory)
    (let ((env (get-environment-variable "SALT_KERNEL_CACHE")))
      (if (and env (not (string=? env "")))
          env
          (let ((xdg (get-environment-variable "XDG_CACHE_HOME"))
                (home (get-environment-variable "HOME")))
            (cond ((and xdg (not (string=? xdg ""))) (make-pathname (list xdg "salt") "kernels"))
                  (home (make-pathname (list home ".cache" "salt") "kernels"))
                  (else #f))))))

  (define salt-kernel-cache-directory (make-parameter (default-cache-directory)))

  ;; The csc program that compiles kernel modules.
  (define salt-kernel-csc
    (make-parameter (make-pathname (foreign-value "C_INSTALL_BIN_HOME" c-string) "csc")))

  ;; Compiled kernels compute what interpreted ones compute:
  ;; -ffp-contract=off keeps the C compiler from fusing a multiplication
  ;; and an addition into one instruction that rounds once, and
  ;; -fno-builtin from evaluating or rewriting libm calls itself.
  (define csc-options
    '("-s" "-O2" "-d1" "-C" "-O3 -DNDEBUG -ffp-contract=off -fno-builtin"))

  ;; The directory of crunch.h, read from the crunch egg's installed-file
  ;; list, else taken from $CHICKEN_INSTALL_PREFIX; #f when not found.
  (define (find-crunch-include-directory)
    (define (egg-info-directories repo)
      (let ((info (make-pathname repo "crunch" "egg-info")))
        (if (file-exists? info)
            (let* ((data (handle-exceptions e #f (call-with-input-file info read)))
                   (files (cond ((and (pair? data) (assq 'installed-files data)) => cdr)
                                (else '()))))
              (filter-map (lambda (f)
                            (and (string? f)
                                 (equal? (pathname-strip-directory f) "crunch.h")
                                 (pathname-directory f)))
                          files))
            '())))
    (let ((prefix (get-environment-variable "CHICKEN_INSTALL_PREFIX")))
      (find (lambda (d) (file-exists? (make-pathname d "crunch.h")))
            (append (append-map egg-info-directories (repository-path))
                    (if prefix
                        (list (make-pathname prefix "include")
                              (make-pathname (list prefix "include") "chicken"))
                        '())))))

  (define crunch-include-options
    (let ((opts 'unknown))
      (lambda ()
        (when (eq? opts 'unknown)
          (set! opts (let ((d (find-crunch-include-directory)))
                       (if d (list "-C" (string-append "-I" d)) '()))))
        opts)))

  ;; The text of a file of salt's source directory, read when this module
  ;; is compiled.
  (define-syntax file-text
    (er-macro-transformer
     (lambda (form r c)
       (call-with-input-file (cadr form) (lambda (p) (read-string #f p))))))

  (define support-files
    (list (cons "crunch-numvector-fix.scm" (file-text "crunch-numvector-fix.scm"))))

  ;;;; ------------------------------------------------------------
  ;;;; Text utilities
  ;;;; ------------------------------------------------------------

  ;; 16 hex digits from two 32-bit FNV-1a hashes of s.
  (define (source-hash s)
    (define (fnv offset)
      (let ((n (string-length s)))
        (do ((k 0 (+ k 1))
             (h offset (bitwise-and (* (bitwise-xor h (char->integer (string-ref s k))) 16777619)
                                    #xffffffff)))
            ((= k n) h))))
    (define (hex8 x)
      (let ((t (number->string x 16)))
        (string-append (make-string (- 8 (string-length t)) #\0) t)))
    (string-append (hex8 (fnv 2166136261)) (hex8 (fnv 84696351))))

  (define (string-replace-all s from to)
    (let ((n (string-length from)))
      (let loop ((start 0) (acc '()))
        (let ((k (substring-index from s start)))
          (if k
              (loop (+ k n) (cons to (cons (substring s start k) acc)))
              (apply string-append (reverse (cons (substring s start) acc))))))))

  (define (read-file path)
    (and (file-exists? path) (call-with-input-file path (lambda (p) (read-string #f p)))))

  (define (write-file path text)
    (call-with-output-file path (lambda (p) (display text p))))

  (define (warn fmt . args)
    (let ((p (current-error-port)))
      (display "salt-crunch: " p)
      (display (apply format #f fmt args) p)
      (newline p)))

  ;;;; ------------------------------------------------------------
  ;;;; Compiling and loading
  ;;;; ------------------------------------------------------------

  ;; Kernel alists installed by loaded modules, by module id.
  (define installed-modules (make-hash-table equal?))

  ;; Called by a kernel module when it is loaded.
  (define (salt-crunch-install-module! id kernels)
    (hash-table-set! installed-modules id kernels))

  (define (ensure-directory dir)
    (handle-exceptions e #f
      (unless (directory-exists? dir) (create-directory dir #t))
      (and (directory-exists? dir) dir)))

  (define (work-directory dir)
    (or (and dir (ensure-directory dir))
        (create-temporary-directory)))

  ;; Loads the kernel module id from dir, compiling source first unless
  ;; dir holds a module compiled from the same key text.  Returns the
  ;; kernel alist and #f, or #f and a message.
  (define (load-module dir id key-text source csc)
    (let* ((base (make-pathname dir (string-append "salt-kernels-" id)))
           (so (string-append base ".so"))
           (keyfile (string-append base ".key"))
           (cached? (and (file-exists? so) (equal? (read-file keyfile) key-text))))
      (define (do-load)
        (let ((ks (hash-table-ref/default installed-modules id #f)))
          (if ks
              (values ks #f)
              (handle-exceptions e
                  (values #f (string-append "loading " so " failed: "
                                            (or ((condition-property-accessor 'exn 'message #f) e) "")))
                (load so)
                (let ((ks (hash-table-ref/default installed-modules id #f)))
                  (if ks
                      (values ks #f)
                      (values #f (string-append so " did not install its kernels"))))))))
      (if cached?
          (do-load)
          (let* ((tag (string-append "." (number->string (current-process-id))))
                 (src (string-append base tag ".scm"))
                 (tmp (string-append base tag ".so"))
                 (log (string-append base ".log")))
            (for-each (lambda (f)
                        (let ((path (make-pathname dir (car f))))
                          (unless (equal? (read-file path) (cdr f))
                            (write-file path (cdr f)))))
                      support-files)
            (write-file src source)
            (let* ((cmd (string-append
                         (shell-quote1 csc) " "
                         (string-intersperse (map shell-quote1 (append csc-options (crunch-include-options))) " ")
                         " -I " (shell-quote1 dir) " " (shell-quote1 src) " -o " (shell-quote1 tmp) " > " (shell-quote1 log) " 2>&1"))
                   (status (handle-exceptions e 1 (system cmd))))
              (cond ((and (eqv? status 0) (file-exists? tmp))
                     (rename-file tmp so #t)
                     (rename-file src (string-append base ".scm") #t)
                     (write-file keyfile key-text)
                     (do-load))
                    (else
                     (when (file-exists? tmp) (delete-file tmp))
                     (values #f (string-append "compiling " src " failed; see " log)))))))))

  ;;;; ------------------------------------------------------------
  ;;;; Interpreted kernels
  ;;;; ------------------------------------------------------------

  ;; libm functions that have no CRUNCH primitive, for interpreted kernels.
  (define libm-procedures
    `((tgamma . ,(foreign-lambda double "tgamma" double))
      (lgamma . ,(foreign-lambda double "lgamma" double))
      (log10 . ,(foreign-lambda double "log10" double))
      (log2 . ,(foreign-lambda double "log2" double))
      (log1p . ,(foreign-lambda double "log1p" double))
      (hypot . ,(foreign-lambda double "hypot" double double))))

  (define interpreter-ready #f)

  ;; The kernels of definitions (from codegen-ODE/Kernels), evaluated.
  (define (interpret-kernels name definitions libm)
    (unless interpreter-ready
      (eval '(import scheme (chicken base) (chicken flonum) (chicken number-vector)))
      (set! interpreter-ready #t))
    (let ((prefix (string-append "salt_" kernel-id-placeholder "_"
                                 (symbol->string (name/Crunch name)))))
      (for-each (lambda (f)
                  (eval `(define ,(string->symbol (string-append prefix "_" (symbol->string f)))
                           ',(cdr (assq f libm-procedures)))))
                libm)
      (map (lambda (d)
             (let ((def (cddr d)))
               ;; (define (name . args) body) -> (lambda args body)
               (cons (car d) (eval `(lambda ,(cdadr def) ,@(cddr def))))))
           definitions)))

  ;;;; ------------------------------------------------------------
  ;;;; Compiled models
  ;;;; ------------------------------------------------------------

  (define-record-type compiled-model
    (make-compiled-model name kernels info backend definitions)
    compiled-model?
    (name compiled-model-name) (kernels compiled-model-kernels)
    (info compiled-model-info) (backend compiled-model-backend)
    (definitions compiled-model-definitions))

  ;; The kernel of the given kind, or #f.
  (define (compiled-model-kernel cm kind)
    (alist-ref kind (compiled-model-kernels cm)))

  ;; Generates, compiles and loads the kernels of model (a parsed model, as
  ;; returned by parse, or a simulation description from simcreate).
  ;;
  ;;   backend          'compiled (default) or 'interpreted
  ;;   cache-directory  as salt-kernel-cache-directory
  ;;   csc              as salt-kernel-csc
  ;;
  ;; A failed compilation falls back to interpreted kernels with a warning.
  (define (compile-model name model #!key (backend 'compiled) (libs '())
                         (cache-directory (salt-kernel-cache-directory))
                         (csc (salt-kernel-csc)))
    (let ((sim (if (astdecls? model) (simcreate (elaborate model)) model)))
      (let-values (((text definitions info) (codegen-ODE/Kernels name sim libs: libs)))
        (define (interpreted)
          (make-compiled-model name (interpret-kernels name definitions (alist-ref 'libm info))
                               info 'interpreted definitions))
        (if (eq? backend 'interpreted)
            (interpreted)
            (let* ((id (source-hash text))
                   (source (string-replace-all text kernel-id-placeholder id)))
              (receive (kernels msg) (load-module (work-directory cache-directory) id text source csc)
                (if kernels
                    (make-compiled-model name kernels info 'compiled definitions)
                    (begin
                      (warn "~a: ~a; using interpreted kernels" name msg)
                      (interpreted)))))))))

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

  ;; Simulates cm from t = 0 to tmax.
  ;;
  ;;   driver   'phase-cycle (default): ode-hybrid's phase-cycle driver
  ;;            with the salt engine (salt's SML runtime semantics), tableau
  ;;            tab, initial step h0, tolerances abstol/reltol and maxstep;
  ;;            (on-state state step-scheduler) is called with every
  ;;            state, and the result is (values final-state
  ;;            step-scheduler); hybrid-state-ref reads a state's fields.
  ;;            'solver: hybrid-solve with tab, rtol/atol; on-event is called
  ;;            at every event, and the result is hybrid-solve's.
  (define (salt-simulate cm tmax #!key (driver 'phase-cycle) (tab dopri5) (h0 0.001)
                         (abstol 1e-6) (reltol 1e-3) (maxstep 0.5) (on-state #f)
                         (rtol 1e-8) (atol 1e-10) (on-event #f) (max-steps 10000000))
    (receive (hm data) (compiled-model->hybrid-model cm)
      (let ((info (compiled-model-info cm)))
        (define (opt-d) (and (> (alist-ref 'ndsc info) 0) (alist-ref 'd data)))
        (define (opt-r) (and (> (alist-ref 'nregime info) 0) (alist-ref 'r data)))
        (case driver
          ((phase-cycle)
           (let ((eng (make-salt-engine hm tab abstol: abstol reltol: reltol maxstep: maxstep)))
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

  ;; Shell quoting for one argument.
  (define (shell-quote1 s) (string-append "'" (string-translate* s '(("'" . "'\\''"))) "'"))

) ; end module salt-crunch
