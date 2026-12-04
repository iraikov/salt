;;;; tests/kernels.scm
;;;;
;;;; Tests of the per-point kernels (codegen-ODE/Kernels) and of their
;;;; compilation (salt-crunch): every model generates its kernels, the
;;;; compiled kernels compute the same values as the interpreted ones bit
;;;; for bit, compiled modules are loaded from the cache, and a failing
;;;; compiler falls back to interpreted kernels.  Included from run.scm.

;; Elementwise identity of two f64vectors (eqv? tells -0.0 from 0.0).
(define (same-f64? a b)
  (and (= (f64vector-length a) (f64vector-length b))
       (let loop ((i 0))
         (or (= i (f64vector-length a))
             (and (eqv? (f64vector-ref a i) (f64vector-ref b i)) (loop (+ i 1)))))))

(define (same-s64? a b) (equal? (s64vector->list a) (s64vector->list b)))

;; A vector of n sample values starting at x0 with step dx.
(define (samples n x0 dx)
  (let ((v (make-f64vector n 0.0)))
    (do ((i 0 (+ i 1))) ((= i n) v)
      (f64vector-set! v i (+ x0 (* i dx))))))

;; Calls kernel kind of cm on sample arguments and returns its output.
(define (run-kernel cm kind)
  (let* ((info (compiled-model-info cm))
         (size (lambda (k) (alist-ref k info)))
         (data (compiled-model-initial-data cm))
         (k (compiled-model-kernel cm kind))
         (tv (f64vector 1.25))
         (y (samples (size 'n) -61.5 3.25))
         (c (samples (size 'nev) -0.75 0.5))
         (p (alist-ref 'p data)) (fld (alist-ref 'fld data))
         (d (samples (size 'ndsc) 2.5 1.0))
         (r (let ((v (make-s64vector (size 'nregime) 0)))
              (do ((i 0 (+ i 1))) ((= i (s64vector-length v)) v)
                (s64vector-set! v i (modulo (+ i 1) 2)))))
         (ext (samples (size 'next) 0.5 0.25))
         (extev (samples (size 'nextev) 0.75 1.0)))
    (case kind
      ((param) (let ((o (make-f64vector (size 'nparam) 0.0))) (k o) o))
      ((field) (let ((o (make-f64vector (size 'nfield) 0.0))) (k o) o))
      ((init) (let ((o (make-f64vector (size 'n) 0.0))) (k p fld o) o))
      ((dinit) (let ((o (make-f64vector (size 'ndsc) 0.0))) (k p fld o) o))
      ((initext) (let ((o (make-f64vector (size 'next) 0.0))) (k p fld o) o))
      ((initextev) (let ((o (make-f64vector (size 'nextev) 0.0))) (k p fld o) o))
      ((rhs) (let ((o (make-f64vector (size 'n) 0.0))) (k tv y p fld d r ext extev o) o))
      ((cond) (let ((o (make-f64vector (size 'nev) 0.0))) (k tv y c p fld d r ext extev o) o))
      ((pos neg) (let ((o (make-f64vector (size 'n) 0.0))) (k tv y c p fld d r ext extev o) o))
      ((dsc) (let ((o (make-f64vector (size 'ndsc) 0.0))) (k tv y c d p fld o) o))
      ((regime) (let ((o (make-s64vector (size 'nregime) 0))) (k c r o) o)))))

;; An independent evaluator of codegen-ODE's value/stmt algebra, used to
;; check the lowering of kernels: it interprets a kernel's body as
;; codegen-ODE produced it, with each signal.* operation as the
;; corresponding Scheme procedure.
(define (signal-op name)
  (case name
    ((signal.add) +) ((signal.sub) -) ((signal.mul) *) ((signal.div) /) ((signal.neg) -)
    ((signal.pow) fpexpt) ((signal.exp) exp) ((signal.ln) log) ((signal.sqrt) sqrt)
    ((signal.sin) sin) ((signal.cos) cos) ((signal.tan) tan) ((signal.abs) abs)
    ((signal.asin) asin) ((signal.acos) acos) ((signal.atan) atan)
    ((signal.sinh) fpsinh) ((signal.cosh) fpcosh) ((signal.tanh) fptanh)
    ((signal.gte) >=) ((signal.gt) >) ((signal.lte) <=) ((signal.lt) <) ((signal.eqnum) =)
    ((signal.min) (lambda (a b) (if (< a b) a b))) ((signal.max) (lambda (a b) (if (> a b) a b)))
    ((signal.heaviside) (lambda (a) (if (< a 0.0) 0.0 1.0)))
    ((signal.and) (lambda (a b) (and a b))) ((signal.or) (lambda (a b) (or a b)))
    (else (error "signal-op: no reference for" name))))

(define (truthy? x) (if (number? x) (not (zero? x)) x))

(define (eval-value v env)
  (cases value v
    (V:C (c) (cond ((boolean? c) c) ((number? c) (exact->inexact c))
                   ((memq c '(negInf -inf)) -inf.0) ((memq c '(posInf +inf)) +inf.0)
                   (else (error "eval-value: constant" c))))
    (V:Var (n) (cdr (or (assq n env) (error "eval-value: unbound" n))))
    (V:Sub (sv i) (let ((vec (eval-value sv env)))
                    (if (s64vector? vec) (s64vector-ref vec i) (f64vector-ref vec i))))
    (V:Op (name args)
      (let ((xs (map (lambda (a) (eval-value a env)) args)))
        (case name
          ((signal.add signal.mul) (let loop ((acc (car xs)) (xs (cdr xs)))
                                     (if (null? xs) acc (loop ((signal-op name) acc (car xs)) (cdr xs)))))
          (else (apply (signal-op name) xs)))))
    (V:Ifv (test ift iff) (if (truthy? (eval-value test env)) (eval-value ift env) (eval-value iff env)))
    (else (error "eval-value: unsupported" v))))

(define (eval-stmt s env)
  (cases stmt s
    (E:Ife (test ift iff) (if (truthy? (eval-value test env)) (eval-stmt ift env) (eval-stmt iff env)))
    (E:Let (bnds body)
      (eval-stmt body
                 (fold (lambda (b env)
                         (cases binding b
                           (B:Val (name v) (if (pair? name) env (cons (cons name (eval-value v env)) env)))))
                       env bnds)))
    (E:Begin (ss) (for-each (lambda (x) (eval-stmt x env)) ss))
    (E:Set (out i x)
      (let ((vec (eval-value out env)) (val (eval-value x env)))
        (if (s64vector? vec)
            (s64vector-set! vec i (if (boolean? val) (if val 1 0) (inexact->exact val)))
            (f64vector-set! vec i val))))
    (E:Ret (v) #f)
    (E:Noop () #f)))

;; Arguments of a kernel call on sample inputs, as an alist by ABI name;
;; the output vector is fresh.
(define (sample-arguments cm kind)
  (let* ((info (compiled-model-info cm))
         (size (lambda (k) (alist-ref k info)))
         (data (compiled-model-initial-data cm))
         (r (let ((v (make-s64vector (size 'nregime) 0)))
              (do ((i 0 (+ i 1))) ((= i (s64vector-length v)) v)
                (s64vector-set! v i (modulo (+ i 1) 2)))))
         (out (case kind
                ((param) (make-f64vector (size 'nparam) 0.0))
                ((field) (make-f64vector (size 'nfield) 0.0))
                ((init rhs pos neg) (make-f64vector (size 'n) 0.0))
                ((dinit dsc) (make-f64vector (size 'ndsc) 0.0))
                ((initext) (make-f64vector (size 'next) 0.0))
                ((initextev) (make-f64vector (size 'nextev) 0.0))
                ((cond) (make-f64vector (size 'nev) 0.0))
                ((regime) (make-s64vector (size 'nregime) 0)))))
    (map (lambda (a)
           (cons a
                 (case a
                   ((tv) (f64vector 1.25))
                   ((y) (samples (size 'n) -61.5 3.25))
                   ((c) (samples (size 'nev) -0.75 0.5))
                   ((p) (alist-ref 'p data)) ((fld) (alist-ref 'fld data))
                   ((d) (samples (size 'ndsc) 2.5 1.0))
                   ((r) r)
                   ((ext) (samples (size 'next) 0.5 0.25))
                   ((extev) (samples (size 'nextev) 0.75 1.0))
                   (else out))))
         (cdr (assq kind kernel-abi)))))

;; Output of kernel kind of cm, and of the reference evaluation of the
;; same codegen-ODE function, on the same sample arguments.
(define (kernel-and-reference cm kind body)
  (let* ((args (sample-arguments cm kind))
         (ref-args (map (lambda (a) (cons (car a) (let ((v (cdr a)))
                                                    (if (s64vector? v) (list->s64vector (s64vector->list v))
                                                        (list->f64vector (f64vector->list v))))))
                        args))
         (env (if (assq 'tv ref-args)
                  (cons (cons 't (f64vector-ref (alist-ref 'tv ref-args) 0)) ref-args)
                  ref-args)))
    (apply (compiled-model-kernel cm kind) (map cdr args))
    (eval-stmt body env)
    (values (cdr (last args)) (cdr (last ref-args)))))

(define kernel-cache (create-temporary-directory))

(test-group "kernel generation"
  (for-each
   (lambda (entry)
     (let ((name (car entry)) (model (cdr entry)))
       (receive (unit defs info) (codegen-ODE/Kernels name (simcreate (elaborate model)))
         (test-assert (format "~a: init and rhs kernels" name)
                      (and (assq 'init defs) (assq 'rhs defs)))
         (test (format "~a: a cond kernel exactly when there are conditions" name)
               (> (alist-ref 'nev info) 0) (and (assq 'cond defs) #t))
         (test (format "~a: dsc and regime kernels exactly when there are regimes" name)
               (list (> (alist-ref 'ndsc info) 0) (> (alist-ref 'nregime info) 0))
               (list (and (assq 'dsc defs) #t) (and (assq 'regime defs) #t)))
         (test-assert (format "~a: every kernel has the ABI's arguments" name)
                      (every (lambda (d)
                               (equal? (cdadr (cddr d)) (cdr (assq (car d) kernel-abi))))
                             defs))
         (test-assert (format "~a: every kernel is a local name of the model's unit" name)
                      (every (lambda (d) (memq (cadr d) (crunch-unit-locals unit))) defs)))))
   test-models))

(test-group "compiled kernels equal interpreted kernels"
  (for-each
   (lambda (entry)
     (let* ((name (car entry)) (model (cdr entry))
            (compiled (compile-model name model cache-directory: kernel-cache))
            (interpreted (compile-model name model backend: 'interpreted)))
       (test (format "~a: compiled" name) 'compiled (compiled-model-backend compiled))
       (for-each
        (lambda (kind)
          (let ((a (run-kernel compiled kind)) (b (run-kernel interpreted kind)))
            (test-assert (format "~a: ~a kernel bit for bit" name kind)
                         (if (s64vector? a) (same-s64? a b) (same-f64? a b)))))
        ;; the model's kernels; the stepper's are tested in ode and through
        ;; whole simulations
        (filter (lambda (k) (assq k kernel-abi)) (map car (compiled-model-kernels compiled))))))
   test-models))

(test-group "kernels compute what codegen-ODE describes"
  (for-each
   (lambda (entry)
     (let* ((name (car entry)) (model (cdr entry))
            (cm (compile-model name model cache-directory: kernel-cache))
            (bodies (sysdefs->kernels (codegen-ODE (simcreate (elaborate model))))))
       (for-each
        (lambda (kb)
          (receive (a b) (kernel-and-reference cm (car kb) (cdr kb))
            (test-assert (format "~a: ~a kernel equals the reference evaluation" name (car kb))
                         (if (s64vector? a) (same-s64? a b) (same-f64? a b)))))
        bodies)))
   test-models))

(test-group "kernel cache and compiler failure"
  ;; a module compiled before is loaded, not compiled again
  (let* ((files (lambda () (filter (lambda (f) (string-suffix? ".so" f)) (directory kernel-cache))))
         (before (files))
         (stamps (map (lambda (f) (file-modification-time (make-pathname kernel-cache f))) before))
         (cm (compile-model 'vdp vdp cache-directory: kernel-cache)))
    (test "a cached module is reused" 'compiled (compiled-model-backend cm))
    (test "no new module is compiled" before (files))
    (test "the cached module is not rebuilt" stamps
          (map (lambda (f) (file-modification-time (make-pathname kernel-cache f))) before)))
  ;; a compiler that fails, or does not exist, gives interpreted kernels
  (for-each
   (lambda (csc what)
     (let* ((dir (create-temporary-directory))
            (msg (open-output-string))
            (cm (parameterize ((current-error-port msg))
                  (compile-model 'iaf iaf cache-directory: dir csc: csc))))
       (test (format "~a: interpreted kernels" what) 'interpreted (compiled-model-backend cm))
       (test-assert (format "~a: a warning is printed" what)
                    (substring-index "using interpreted kernels" (get-output-string msg)))
       (test-assert (format "~a: the kernels still work" what)
                    (same-f64? (run-kernel cm 'rhs)
                               (run-kernel (compile-model 'iaf iaf backend: 'interpreted) 'rhs)))
       (delete-directory dir #t)))
   '("/bin/false" "/nonexistent/csc")
   '("a failing compiler" "a missing compiler")))
