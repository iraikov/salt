;;;; kernels.scm -- per-point kernels of a model, as CRUNCH source for the
;;;; embedded compiler of the crunch egg.
;;;;
;;;; codegen-ODE describes a model as a set of functions in the
;;;; value/stmt algebra (codegen.scm), several of them shaped for the SML
;;;; runtime (curried over parameters, wrapped in SOME, make_* and
;;;; response constructors).  This file turns each of them into a flat
;;;; kernel with a fixed argument list (the kernel ABI below) and prints it
;;;; as a Scheme definition that is valid both inside a (crunch ...) form
;;;; and as ordinary Scheme, so the same text can be compiled to C or
;;;; evaluated.
;;;;
;;;; Kernel ABI.  Every argument is a numeric vector: f64vector, except the
;;;; regime flags r and r_out, which are s64vectors holding 1 (true) or 0.
;;;; Time is passed as the one-element f64vector tv, since a scalar float
;;;; crosses the crunch boundary in single precision.  Missing pieces
;;;; (discrete state, regimes, external inputs) are empty vectors.
;;;;
;;;;   param      (p_out)
;;;;   field      (fld_out)
;;;;   init       (p fld y_out)
;;;;   dinit      (p fld d_out)
;;;;   initext    (p fld ext_out)
;;;;   initextev  (p fld extev_out)
;;;;   rhs        (tv y p fld d r ext extev dy_out)
;;;;   cond       (tv y c p fld d r ext extev c_out)
;;;;   pos, neg   (tv y c p fld d r ext extev y_out)
;;;;   dsc        (tv y c d p fld d_out)
;;;;   regime     (c r r_out)
;;;;
;;;; Every kernel writes its results into its last argument and returns
;;;; nothing.  The kernels of a model form one CRUNCH unit (ode-crunch),
;;;; in which the kernel of kind k is named kernel_k and the c-external
;;;; declaration of a libm function f is named libm_f; linking gives these
;;;; local names C names that differ from those of every other module.

(define kernel-abi
  '((param p_out) (field fld_out)
    (init p fld y_out) (dinit p fld d_out)
    (initext p fld ext_out) (initextev p fld extev_out)
    (rhs tv y p fld d r ext extev dy_out)
    (cond tv y c p fld d r ext extev c_out)
    (pos tv y c p fld d r ext extev y_out)
    (neg tv y c p fld d r ext extev y_out)
    (dsc tv y c d p fld d_out)
    (regime c r r_out)))

;; The vector type of a kernel argument: 's64 for regime flags, else 'f64.
(define (kernel-arg-type name)
  (if (memq name '(r r_out)) 's64 'f64))

;;;; ------------------------------------------------------------
;;;; Normalization of codegen-ODE's functions
;;;; ------------------------------------------------------------

(define (kernel-shape-error what v)
  (error 'codegen-ODE/Kernels (string-append "unexpected shape of " what) v))

;; The value inside (V:Op SOME (x)), or #f for (V:C NONE).
(define (unwrap-some v)
  (cases value v
    (V:C (c) #f)
    (V:Op (name args) (if (eq? name 'SOME) (car args) v))
    (else v)))

;; (V:Fn (p fld) (E:Ret x)) -> x
(define (unwrap-p-fld what v)
  (cases value v
    (V:Fn (args body)
      (cases stmt body
        (E:Ret (x) x)
        (else (kernel-shape-error what v))))
    (else (kernel-shape-error what v))))

;; (V:Op TAG (... fn)) -> fn, for the constructors wrapping an inner
;; function (SResponse, RegimeResponse, make_dresponse, make_transition,
;; make_ext, make_real_initial).
(define (unwrap-constructor what v)
  (cases value v
    (V:Op (name args) (last args))
    (else (kernel-shape-error what v))))

;; The body of (V:Fn args body), checking the argument names.
(define (fn-body what v expected-args)
  (cases value v
    (V:Fn (args body)
      (let ((names (map (lambda (a) (if (pair? a) (cdr a) a)) args)))
        (unless (every (lambda (a) (or (memq a expected-args) (memq a '(t clos)))) names)
          (kernel-shape-error what v))
        body))
    (else (kernel-shape-error what v))))

;; Number of elements written by a make_* constructor, (V:Op name ((V:C n) fn)).
(define (constructor-size v)
  (cases value v
    (V:Op (name args)
      (cases value (car args)
        (V:C (n) n)
        (else 0)))
    (else 0)))

;; The kernels of a model, as a list of (kind . body), in ABI order, for
;; the functions the model defines.
(define (sysdefs->kernels sysdefs)
  (define (ref k) (alist-ref k sysdefs))
  (define abi (lambda (kind) (cdr (assq kind kernel-abi))))
  (define (initial-fn what v out)
    ;; paramfun/fieldfun: make_real_initial (n, fn (out) ...), or a
    ;; constant function when there is nothing to set
    (cases value v
      (V:Op (name args) (fn-body what (last args) (list out)))
      (else #f)))
  (filter
   cdr
   (list
    (cons 'param (initial-fn "paramfun" (ref 'paramfun) 'p_out))
    (cons 'field (initial-fn "fieldfun" (ref 'fieldfun) 'fld_out))
    (cons 'init (fn-body "initfun" (unwrap-p-fld "initfun" (ref 'initfun)) '(y_out)))
    (cons 'dinit (let ((v (unwrap-some (ref 'dinitfun))))
                   (and v (fn-body "dinitfun" (unwrap-p-fld "dinitfun" v) '(d_out)))))
    (cons 'initext (fn-body "initextfun"
                            (unwrap-constructor "initextfun" (unwrap-p-fld "initextfun" (ref 'initextfun)))
                            '(ext_out)))
    (cons 'initextev (fn-body "initextevfun"
                              (unwrap-constructor "initextevfun" (unwrap-p-fld "initextevfun" (ref 'initextevfun)))
                              '(extev_out)))
    (cons 'rhs (fn-body "rhsfun" (ref 'rhsfun) (abi 'rhs)))
    (cons 'cond (let ((v (ref 'condrhsfun)))
                  (and v (fn-body "condrhsfun" v (abi 'cond)))))
    (cons 'pos (let ((v (unwrap-some (ref 'posfun))))
                 (and v (fn-body "posfun"
                                 (unwrap-constructor "posfun" (unwrap-p-fld "posfun" v))
                                 (cons 't (abi 'pos))))))
    (cons 'neg (let ((v (unwrap-some (ref 'negfun))))
                 (and v (fn-body "negfun"
                                 (unwrap-constructor "negfun" (unwrap-p-fld "negfun" v))
                                 (cons 't (abi 'neg))))))
    (cons 'dsc (let ((v (unwrap-some (ref 'dposfun))))
                 (and v (fn-body "dposfun"
                                 (unwrap-constructor "dposfun" (unwrap-p-fld "dposfun" v))
                                 (cons 't (abi 'dsc))))))
    (cons 'regime (let ((v (unwrap-some (ref 'regfun))))
                    (and v (fn-body "regfun" (unwrap-constructor "regfun" v) (abi 'regime))))))))

;; Constant data of a model: sizes, initial thresholds and regime flags.
(define (sysdefs->kernel-info sysdefs)
  (define (ref k) (alist-ref k sysdefs))
  (define (initial-size v)
    (cases value v (V:Op (name args) (constructor-size v)) (else 0)))
  (let* ((nregime (or (ref 'regime-n) 0))
         (r0 (let ((v (unwrap-some (ref 'initregfun))))
               (if v
                   (let ((flags (make-vector nregime #f)))
                     (let scan ((s (fn-body "initregfun" v '(r_out))))
                       (cases stmt s
                         (E:Begin (ss) (for-each scan ss))
                         (E:Set (out i x) (cases value x
                                            (V:C (b) (vector-set! flags i b))
                                            (else (kernel-shape-error "initregfun" x))))
                         (else #f)))
                     (vector->list flags))
                   '()))))
    `((n . ,(ref 'ode-n)) (nev . ,(or (ref 'cond-n) 0)) (ndsc . ,(or (ref 'dsc-n) 0))
      (nregime . ,nregime) (next . ,(or (ref 'ext-n) 0))
      (nextev . ,(constructor-size (unwrap-p-fld "initextevfun" (ref 'initextevfun))))
      (nparam . ,(initial-size (ref 'paramfun)))
      (nfield . ,(initial-size (ref 'fieldfun)))
      (r0 . ,r0))))

;;;; ------------------------------------------------------------
;;;; Lowering to CRUNCH/Scheme source
;;;; ------------------------------------------------------------

;; libm functions without a CRUNCH primitive, called through c-external
;; declarations named libm_<function>; collected while lowering.
(define kernel-libm-used (make-parameter #f))

;; How a signal.* operation is written in a kernel: like mathop->crunch,
;; except that hyperbolic functions and powers use the (chicken flonum)
;; operations, which CRUNCH and Scheme both map to the same libm calls,
;; and that min, max, and, or are added.
(define (kernel-op name args)
  ;; (op x1 x2 x3 ...) as nested two-argument applications; a single
  ;; argument of - is negated.
  (define (nest op xs)
    (if (and (eq? op '-) (null? (cdr xs)))
        (list '- (car xs))
        (let loop ((acc (car xs)) (xs (cdr xs)))
          (if (null? xs) acc (loop (list op acc (car xs)) (cdr xs))))))
  (case name
    ((signal.add) (nest '+ args))
    ((signal.mul) (nest '* args))
    ((signal.sub signal.neg) (nest '- args))
    ((signal.div) (nest '/ args))
    ((signal.pow) `(fpexpt ,(car args) ,(cadr args)))
    ((signal.cosh) `(fpcosh ,(car args)))
    ((signal.sinh) `(fpsinh ,(car args)))
    ((signal.tanh) `(fptanh ,(car args)))
    ((signal.min) `(let ((a ,(car args)) (b ,(cadr args))) (if (< a b) a b)))
    ((signal.max) `(let ((a ,(car args)) (b ,(cadr args))) (if (> a b) a b)))
    ((signal.and) (nest 'and args))
    ((signal.or) (nest 'or args))
    (else
     (let ((lowered (mathop->crunch name)))
       (case (car lowered)
         ((native) (if (memq (cadr lowered) '(+ - * /))
                       (nest (cadr lowered) args)
                       (cons (cadr lowered) args)))
         ((c-external)
          (let ((fname (kernel-libm-name (cadr lowered))))
            (when (kernel-libm-used)
              (kernel-libm-used (lset-union eq? (kernel-libm-used) (list (cadr lowered)))))
            (cons fname args)))
         ((inline) (apply (cadr lowered) args)))))))

(define kernel-comparison-ops
  '(signal.gte signal.gt signal.lt signal.lte signal.eqnum signal.and signal.or))

;; Lowers a value.  env maps vector arguments to 'f64 or 's64; ctx is
;; 'real or 'int (an element of r_out).
(define (kernel-value v env ctx)
  (define (rec x) (kernel-value x env ctx))
  (cases value v
    (V:C (c)
      (cond ((boolean? c) (if (eq? ctx 'int) (if c 1 0) c))
            ((number? c) (if (eq? ctx 'int) (inexact->exact c) (crunch-flonum (exact->inexact c))))
            ((memq c '(negInf -inf)) '(/ -1.0 0.0))
            ((memq c '(posInf +inf inf)) '(/ 1.0 0.0))
            (else (error 'codegen-ODE/Kernels "unsupported constant" c))))
    (V:Var (name) (name/Crunch name))
    (V:Sub (sv index)
      (cases value sv
        (V:Var (name)
          (case (alist-ref name env)
            ((f64) `(f64vector-ref ,(name/Crunch name) ,index))
            ((s64) `(s64vector-ref ,(name/Crunch name) ,index))
            (else (error 'codegen-ODE/Kernels "indexing a variable that is not a kernel argument" name))))
        (else (error 'codegen-ODE/Kernels "indexing a value that is not a variable" sv))))
    (V:Op (name args)
      (kernel-op name (map (lambda (a) (kernel-value a env 'real)) args)))
    (V:Ifv (test ift iff)
      `(if ,(kernel-test test env) ,(rec ift) ,(rec iff)))
    (else (error 'codegen-ODE/Kernels "unsupported value" v))))

;; A V:Ifv test: a comparison or boolean is used as it is; any other value
;; is true when nonzero, as in C.
(define (kernel-test test env)
  (let ((boolean-valued?
         (cases value test
           (V:C (c) (boolean? c))
           (V:Op (name args) (memq name kernel-comparison-ops))
           (else #f))))
    (if boolean-valued?
        (kernel-value test env 'real)
        `(not (zero? ,(kernel-value test env 'real))))))

(define (kernel-stmt s env)
  (define (rec x) (kernel-stmt x env))
  (cases stmt s
    (E:Ife (test ift iff) `(if ,(kernel-test test env) ,(rec ift) ,(rec iff)))
    (E:Let (bnds body)
      ;; typed bindings unpack the closure array of rhsfun; the kernel
      ;; receives those vectors as arguments instead
      (let ((clauses (filter-map
                      (lambda (b)
                        (cases binding b
                          (B:Val (name v)
                            (and (not (pair? name))
                                 (list (name/Crunch name) (kernel-value v env 'real))))))
                      bnds)))
        (if (null? clauses) (rec body) `(let* ,clauses ,(rec body)))))
    (E:Begin (stmts)
      (let ((ss (filter-map (lambda (x)
                              (cases stmt x
                                (E:Ret (v) #f)
                                (E:Noop () #f)
                                (else (rec x))))
                            stmts)))
        (if (null? ss) '(begin) (cons 'begin ss))))
    (E:Set (out index x)
      (cases value out
        (V:Var (name)
          (case (alist-ref name env)
            ((f64) `(f64vector-set! ,(name/Crunch name) ,index ,(kernel-value x env 'real)))
            ((s64) `(s64vector-set! ,(name/Crunch name) ,index ,(kernel-value x env 'int)))
            (else (error 'codegen-ODE/Kernels "writing a variable that is not a kernel argument" name))))
        (else (error 'codegen-ODE/Kernels "writing a value that is not a variable" out))))
    (E:Ret (v) '(begin))
    (E:Noop () '(begin))))

;; The definition of one kernel, named name, with the ABI arguments of kind.
(define (kernel-definition kind name body)
  (let* ((args (cdr (assq kind kernel-abi)))
         (env (map (lambda (a) (cons a (kernel-arg-type a))) args))
         (body* (kernel-stmt body env)))
    `(define (,name . ,args)
       ,(if (memq 'tv args) `(let ((t (f64vector-ref tv 0))) ,body*) body*))))

;; The crunch type declaration of one kernel.
(define (kernel-declaration kind name)
  `(: (,name . ,(map (lambda (a) (if (eq? (kernel-arg-type a) 's64) 's64vector 'f64vector))
                     (cdr (assq kind kernel-abi))))
      void))

;; Kernels of model name: (values unit definitions info).
;;
;;   unit         a CRUNCH unit (ode-crunch) named after the model, which
;;                defines every kernel and the libm declarations they use
;;   definitions  alist from kind to (name . definition), the kernels'
;;                local names and definitions in the unit.
;;   info         sizes and initial data (see sysdefs->kernel-info), plus
;;                (libm . functions) for the c-external libm functions used
;;                and (unit . name), the unit's name.
(define (codegen-ODE/Kernels name sim #!key (libs '()))
  (if (memq 'random libs)
      (error 'codegen-ODE/Kernels "'random is not supported by this backend" name))
  (let* ((sysdefs (codegen-ODE sim libs: libs))
         (unit-name (kernel-unit-name name))
         (libm '())
         (defs
          (parameterize ((kernel-libm-used '()))
            (let ((ds (map (lambda (k)
                             (let* ((kind (car k)) (kname (kernel-local-name kind)))
                               (cons kind (cons kname (kernel-definition kind kname (cdr k))))))
                           (sysdefs->kernels sysdefs))))
              (set! libm (kernel-libm-used))
              ds)))
         (libm-decls (map (lambda (f)
                            `(define ,(kernel-libm-name f)
                               (c-external "math.h" ,f ,(if (eq? f 'hypot) '(float float) '(float)) float)))
                          libm))
         (unit (make-crunch-unit unit-name
                                 (append libm-decls
                                         (append-map (lambda (d)
                                                       (list (kernel-declaration (car d) (cadr d)) (cddr d)))
                                                     defs)))))
    (values unit defs (append (sysdefs->kernel-info sysdefs)
                              `((libm . ,libm) (unit . ,unit-name))))))

;; The name of the unit of the kernels of model name.
(define (kernel-unit-name name)
  (string->symbol (string-append "salt_" (symbol->string (name/Crunch name)))))

;; The local name of the kernel of the given kind in a model's unit.
(define (kernel-local-name kind)
  (string->symbol (string-append "kernel_" (symbol->string kind))))

;; The local name of the c-external declaration of libm function f.
(define (kernel-libm-name f)
  (string->symbol (string-append "libm_" (symbol->string f))))
