;;;; crunch.scm -- a third backend for the value/binding/stmt algebra
;;;; (see codegen.scm), printing the same restricted subset the plain-C
;;;; backend (codegen-ODE/C) already covers -- rhsfun and condrhsfun,
;;;; the flat, closure-array-based per-point math functions -- as
;;;; CRUNCH-compilable Scheme source instead of C text. CRUNCH
;;;; (chicken-crunch) compiles a statically typed Scheme subset straight
;;;; to C, so a generated module produces the same exported C symbol
;;;; names and signatures as the plain-C backend (for example, `void
;;;; vdp(double t, double *y, double *dy_out, void **clos)`), and is a
;;;; drop-in link target for sml-lib/rk/crklib.c either way.
;;;;
;;;; Everything else codegen-ODE produces (stepfun, odefun, paramfun,
;;;; and the rest of the sysdefs alist) uses closures, curried
;;;; functions, and tagged constructors CRUNCH cannot represent -- it
;;;; has no closures at all, and passing any Scheme procedure value
;;;; across a c-external call boundary crashes the compiler. Lowering
;;;; those is a separate concern from this file.
;;;;
;;;; CRUNCH's own memory module has two relevant gaps this file works
;;;; around with a small permanent C helper library
;;;; (sml-lib/rk/crk_crunch_helpers.h/.c): its pointer-index-set!
;;;; specialization emits a C symbol name that fails to link, and it has
;;;; no pointer-cast operation, needed to recover a closure slot's real
;;;; element type (double* or int*) from the generic void* the closure
;;;; array stores. Writes go through set_double instead of
;;;; pointer-index-set!; a double-typed closure slot is unpacked once,
;;;; through get_double_ptr, into a genuinely (pointer float)-typed
;;;; local, so later element reads are cheap plain pointer-index-ref
;;;; calls. An int-typed closure slot (the regime-flags array) is kept
;;;; opaque instead: CRUNCH's integer type is a 64-bit long, but the
;;;; real buffer is a 32-bit int array, so giving it any typed Crunch
;;;; pointer type would either misread it or break the C calling
;;;; convention at an exported function's boundary. Every element read
;;;; from it goes through get_int, which does the cast and widens the
;;;; result in C.

;; Converts a symbol into one legal in an exported CRUNCH/C name: every
;; character that is not alphanumeric or `_` becomes `_`. Unlike
;; name/ML, no character is ever left as anything but alnum/`_` --
;; CRUNCH mangles a hyphen in an exported name into `_X2d` rather than
;; treating it as C-safe, and this backend depends on exported names
;; matching the plain-C backend's names exactly (for example `vdp`,
;; `condiaf`) so both remain link-compatible with sml-lib/rk/crklib.c.
;;
;; Argument:
;;   s -- the symbol to convert.
(define (name/Crunch s)
  (let ((cs (string->list (->string s))))
    (string->symbol
     (list->string
      (map (lambda (c) (if (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)) c #\_))
           cs)))))

;; Classifies a codegen.scm type tag (as used in a V:Fn argument pair or
;; a clos-unpacking B:Val name pair) into the internal symbol this file
;; uses to decide how a variable of that type is read: 'double for a
;; bare scalar, 'double-ptr for a genuine (pointer float), 'opaque-int
;; for the regime-flags array (kept as an untyped `pointer`, see the
;; module header comment), 'opaque-ptr for the closure array itself.
;; Errors on any other tag (only ever reached by a 'random-enabled
;; model's uint64_t closure slots, out of scope for this backend).
;;
;; Argument:
;;   type-tag -- the codegen.scm type tag to classify.
(define (crunch-elem-type type-tag)
  (cond
   ((equal? type-tag 'double) 'double)
   ((equal? type-tag '(%pointer double)) 'double-ptr)
   ((equal? type-tag '(%pointer int)) 'opaque-int)
   ((equal? type-tag '(%pointer (%pointer void))) 'opaque-ptr)
   (else (error "crunch-elem-type: unsupported type tag" type-tag))))

;; Converts a codegen.scm type tag into the matching CRUNCH type sexpr,
;; for use in a `:` declaration or a c-external ARGTYPE/RTYPE list. An
;; int-typed slot is deliberately mapped to plain `pointer` (opaque),
;; never `(pointer integer)` -- see the module header comment for why.
;;
;; Argument:
;;   type-tag -- the codegen.scm type tag to convert.
(define (crunch-type-sexpr type-tag)
  (case (crunch-elem-type type-tag)
    ((double) 'float)
    ((double-ptr) '(pointer float))
    ((opaque-int) 'pointer)
    ((opaque-ptr) '(pointer pointer))))

;; Lowers one signal.* primitive name to how value->Crunch should call
;; it: a native CRUNCH/R7RS operator needing no declaration, a libm
;; function needing a c-external declaration to "math.h" (collected by
;; codegen-ODE/Crunch and emitted once per module, regardless of
;; whether every declared function is actually used -- harmless if
;; unused), or a form synthesized directly from its arguments with no C
;; call at all.
;;
;; Built independently from codegen.scm's mathop->cfun (the plain-C
;; backend's own primop table) rather than copied from it, so it does
;; not inherit that table's three bugs: signal.gt mapped to `<=`
;; instead of `>`; signal.heaviside left unmapped; signal.cube mapped
;; to a C function that does not exist.
;;
;; Argument:
;;   op -- the signal.* symbol to look up.
;;
;; Returns one of:
;;   ('native SYMBOL)              -- call (SYMBOL . args) directly.
;;   ('c-external SYMBOL)          -- call (SYMBOL . args); the caller
;;                                     must emit one c-external
;;                                     declaration for SYMBOL to "math.h".
;;   ('inline PROCEDURE)           -- call PROCEDURE on the (already
;;                                     printed) argument sexprs to build
;;                                     the result sexpr directly.
(define (mathop->crunch op)
  (case op
    ((signal.add) (list 'native '+))
    ((signal.sub) (list 'native '-))
    ((signal.mul) (list 'native '*))
    ((signal.div) (list 'native '/))
    ((signal.pow) (list 'native 'expt))
    ((signal.gte) (list 'native '>=))
    ((signal.gt)  (list 'native '>))
    ((signal.lt)  (list 'native '<))
    ((signal.lte) (list 'native '<=))
    ((signal.eqnum) (list 'native '=))
    ((signal.neg) (list 'native '-))
    ((signal.abs) (list 'native 'abs))
    ((signal.atan) (list 'native 'atan))
    ((signal.asin) (list 'native 'asin))
    ((signal.acos) (list 'native 'acos))
    ((signal.sin)  (list 'native 'sin))
    ((signal.cos)  (list 'native 'cos))
    ((signal.exp)  (list 'native 'exp))
    ((signal.ln)   (list 'native 'log))
    ((signal.sqrt) (list 'native 'sqrt))
    ((signal.tan)  (list 'native 'tan))
    ((signal.round)   (list 'native 'round))
    ((signal.ceiling) (list 'native 'ceiling))
    ((signal.floor)   (list 'native 'floor))
    ((signal.cosh)   (list 'c-external 'cosh))
    ((signal.sinh)   (list 'c-external 'sinh))
    ((signal.tanh)   (list 'c-external 'tanh))
    ((signal.hypot)  (list 'c-external 'hypot))
    ((signal.gamma)  (list 'c-external 'tgamma))
    ((signal.lgamma) (list 'c-external 'lgamma))
    ((signal.log10)  (list 'c-external 'log10))
    ((signal.log2)   (list 'c-external 'log2))
    ((signal.log1p)  (list 'c-external 'log1p))
    ((signal.ldexp)
     (list 'inline (lambda (a b) `(ldexp ,a (exact (truncate ,b))))))
    ((signal.cube)   (list 'inline (lambda (a) `(* ,a (* ,a ,a)))))
    ((signal.heaviside) (list 'inline (lambda (a) `(if (< ,a 0.0) 0.0 1.0))))
    (else (error "mathop->crunch: unsupported primitive" op))))

;; The set of signal.* comparison operators: a value produced by one of
;; these is already a genuine Crunch boolean, so a V:Ifv test built
;; directly from one does not need the C-truthiness wrap described at
;; value->Crunch's V:Ifv case.
(define crunch-comparison-ops
  '(signal.gte signal.gt signal.lt signal.lte signal.eqnum))

;; Renders a `value` as a CRUNCH-Scheme sexpr.
;;
;; Arguments:
;;   v -- the value to render.
;;   tyenv -- an alist of symbol -> 'double-ptr | 'opaque-int |
;;     'opaque-ptr, recording how each in-scope pointer-typed variable
;;     was classified (see crunch-elem-type), consulted whenever v
;;     indexes a bare variable.
(define (value->Crunch v tyenv)
  (cases value v
    (V:C (c) (cond ((number? c) (exact->inexact c))
                   ((boolean? c) c)
                   (else (name/Crunch c))))
    (V:Var (name) (name/Crunch name))
    (V:Sub (sv index)
      (cases value sv
        (V:Var (name)
          (case (cdr (or (assq name tyenv)
                         (error "value->Crunch: V:Sub on an unclassified variable" name)))
            ((double-ptr) `(pointer-index-ref ,(name/Crunch name) ,index))
            ((opaque-int) `(get_int ,(name/Crunch name) ,index))
            ((opaque-ptr) `(pointer-index-ref ,(name/Crunch name) ,index))
            (else (error "value->Crunch: V:Sub on a non-pointer variable" name))))
        (else (error "value->Crunch: V:Sub on a non-variable" sv))))
    (V:Op (name args)
      (let ((args* (map (lambda (a) (value->Crunch a tyenv)) args)))
        (let ((lowered (mathop->crunch name)))
          (case (car lowered)
            ((native) (cons (cadr lowered) args*))
            ((c-external) (cons (cadr lowered) args*))
            ((inline) (apply (cadr lowered) args*))))))
    (V:Ifv (test ift iff)
      `(if ,(ifv-test->Crunch test tyenv) ,(value->Crunch ift tyenv) ,(value->Crunch iff tyenv)))
    (else (error "value->Crunch: unsupported value shape" v))))

;; Renders a V:Ifv's test, replicating C's "any nonzero value is true"
;; rule for a test that is not already a genuine boolean. A raw
;; variable, array read, or arithmetic V:Op is wrapped in `(not
;; (zero? ...))`; a value already built from a signal.* comparison, or
;; a literal boolean, passes through unwrapped since it is already a
;; real Crunch boolean.
;;
;; Arguments:
;;   test -- the V:Ifv's test value.
;;   tyenv -- as in value->Crunch.
(define (ifv-test->Crunch test tyenv)
  (let ((already-boolean?
         (cases value test
           (V:C (c) (boolean? c))
           (V:Op (name args) (memq name crunch-comparison-ops))
           (else #f))))
    (if already-boolean?
        (value->Crunch test tyenv)
        `(not (zero? ,(value->Crunch test tyenv))))))

;; Renders one binding as a CRUNCH-Scheme `let*` clause `(name value)`,
;; special-casing a clos-array unpack -- a binding whose value is
;; exactly (V:Sub clos i) and whose name carries a declared type --
;; since clos itself is only ever typed as an opaque pointer-to-pointer
;; and its slots need a real C-level reinterpretation before they are
;; usable. Extends tyenv for a pointer-typed binding; leaves it
;; unchanged for a plain scalar.
;;
;; Arguments:
;;   b -- the B:Val binding to render.
;;   tyenv -- as in value->Crunch.
;;
;; Returns two values: the let* clause sexpr, and the (possibly
;; extended) tyenv for bindings/body that follow it.
(define (crunch-let-clause b tyenv)
  (cases binding b
    (B:Val (name v)
      (if (pair? name)
          (let* ((var (car name)) (type-tag (cdr name))
                 (elem-type (crunch-elem-type type-tag)))
            (cases value v
              (V:Sub (sv index)
                (cases value sv
                  (V:Var (clos-name)
                    (values
                     (case elem-type
                       ((double-ptr) `(,(name/Crunch var) (get_double_ptr ,(name/Crunch clos-name) ,index)))
                       ((opaque-int) `(,(name/Crunch var) (pointer-index-ref ,(name/Crunch clos-name) ,index)))
                       (else (error "crunch-let-clause: unexpected closure-slot type" type-tag)))
                     (cons (cons var elem-type) tyenv)))
                  (else (error "crunch-let-clause: expected a clos-array unpack" v))))
              (else (error "crunch-let-clause: expected a clos-array unpack" v))))
          (values `(,(name/Crunch name) ,(value->Crunch v tyenv)) tyenv)))))

;; Renders a `stmt` as a CRUNCH-Scheme sexpr.
;;
;; Arguments:
;;   s -- the stmt to render.
;;   tyenv -- as in value->Crunch.
(define (stmt->Crunch s tyenv)
  (cases stmt s
    (E:Ife (test ift iff)
      `(if ,(value->Crunch test tyenv) ,(stmt->Crunch ift tyenv) ,(stmt->Crunch iff tyenv)))
    (E:Let (bnds body)
      (let loop ((bnds bnds) (tyenv tyenv) (clauses '()))
        (if (null? bnds)
            `(let* ,(reverse clauses) ,(stmt->Crunch body tyenv))
            (let-values (((clause tyenv*) (crunch-let-clause (car bnds) tyenv)))
              (loop (cdr bnds) tyenv* (cons clause clauses))))))
    (E:Begin (stmts)
      (if (null? stmts) '(begin) (cons 'begin (map (lambda (s2) (stmt->Crunch s2 tyenv)) stmts))))
    (E:Set (v index x)
      `(set_double ,(value->Crunch v tyenv) ,index ,(value->Crunch x tyenv)))
    ;; Every E:Ret this backend ever reaches is either unreachable
    ;; (rhsfun/condrhsfun, built without one) or -- from a response
    ;; function such as posfun/negfun -- exactly (E:Ret (V:Var out)),
    ;; returning the very out-parameter buffer it just wrote through
    ;; E:Set, aliased and already visible to the caller. Its value is
    ;; therefore never needed under this backend's void/out-parameter
    ;; convention, and is dropped rather than given a return type.
    (E:Ret (v) '(begin))
    (E:Noop () '(begin))))

;; Renders a top-level (B:Val name (V:Fn args body)) binding -- the only
;; binding->Crunch is ever called on, since rhsfun/condrhsfun are always
;; a single, non-curried function -- as a CRUNCH function definition and
;; its accompanying `:` type declaration. The two are returned
;; separately, since a function's exported type must be declared before
;; codegen-ODE/Crunch can finish building the module's export list.
;;
;; Argument:
;;   b -- the (B:Val name (V:Fn args body)) binding to render.
;;
;; Returns two values: the `(: (name argtype...) rettype)` declaration
;; sexpr, and the `(define (name . arg-names) body)` definition sexpr.
(define (binding->Crunch b)
  (cases binding b
    (B:Val (name v)
      (cases value v
        (V:Fn (args body)
          (let* ((arg-names (map cdr args))
                 (arg-types (map car args))
                 (tyenv (filter-map (lambda (a)
                                       (let ((elem-type (crunch-elem-type (car a))))
                                         (and (not (eq? elem-type 'double))
                                              (cons (cdr a) elem-type))))
                                     args)))
            (values
             `(: (,(name/Crunch name) . ,(map crunch-type-sexpr arg-types)) void)
             `(define (,(name/Crunch name) . ,(map name/Crunch arg-names))
                ,(stmt->Crunch body tyenv)))))
        (else (error "binding->Crunch: expected a top-level function binding" v))))))

;; ============================================================
;; Response-function lowering (posfun/negfun -- the model's reaction to
;; a located threshold crossing, called by phase-cycle's `found` phase
;; via apply-response). Unlike rhsfun/condrhsfun, these are curried
;; closures in codegen.scm's own construction (an outer V:Fn (p fld)
;; closing over the model's parameters/fields for an inner per-event
;; function, codegen.scm:1016-1075) -- CRUNCH has no closures, so the
;; functions below strip that outer layer and rebuild the inner one
;; with an added `clos` parameter and a p/fld unpack ahead of its body,
;; the same convention rhsfun's own closure already uses.
;;
;; Only the has-regime?=#f argument shape is handled -- dposfun/regfun/
;; initregfun and posfun/negfun's has-regime?=#t shape (extra d/r
;; arguments) exist only for regime-carrying models, out of scope for
;; this backend along with every other regime-only feature.
;; ============================================================

;; The C type for one of posfun/negfun's non-regime inner-argument
;; names. codegen.scm builds this argument list as bare symbols
;; (codegen.scm:1024), with no type tags, since only the ML backend
;; consumed them before now.
(define (crunch-response-arg-type sym)
  (case sym
    ((t) 'double)
    ((y c ext extev y_out) '(%pointer double))
    (else (error "crunch-response-arg-type: unrecognized response-function argument" sym))))

;; Wraps a list of bare response-function argument symbols into
;; codegen.scm's (type . name) pair convention.
(define (crunch-response-args syms)
  (map (lambda (s) (cons (crunch-response-arg-type s) s)) syms))

;; Prepends an E:Let unpacking p/fld from `clos`, the same convention
;; rhsfun's own closure unpacking uses, in front of a response
;; function's body.
(define (crunch-unpack-p-fld body)
  (E:Let (list (B:Val (cons 'p '(%pointer double)) (V:Sub (V:Var 'clos) 0))
               (B:Val (cons 'fld '(%pointer double)) (V:Sub (V:Var 'clos) 1)))
         body))

;; Extracts the flat, closure-free inner function from a posfun/negfun
;; value and rebuilds it as a plain (V:Fn typed-args body) with an
;; added `clos` parameter, ready for binding->Crunch. Returns #f for
;; (V:C 'NONE) (no response defined in that direction).
;;
;; Argument:
;;   v -- the raw posfun or negfun value, as codegen-ODE produces it.
(define (crunch-strip-response-closure v)
  (cases value v
    (V:C (c) #f)
    (V:Op (some-tag some-args)
      (cases value (car some-args)
        (V:Fn (outer-args outer-body)
          (cases stmt outer-body
            (E:Ret (ret-val)
              (cases value ret-val
                (V:Op (resp-tag resp-args)
                  (if (not (eq? resp-tag 'SResponse))
                      (error "crunch-strip-response-closure: has-regime? responses are not supported by this backend" resp-tag))
                  (cases value (car resp-args)
                    (V:Fn (inner-args inner-body)
                      (if (not (equal? inner-args '(t y c ext extev y_out)))
                          (error "crunch-strip-response-closure: unexpected response argument list" inner-args))
                      (V:Fn (append (crunch-response-args inner-args)
                                    (list (cons '(%pointer (%pointer void)) 'clos)))
                            (crunch-unpack-p-fld inner-body)))
                    (else (error "crunch-strip-response-closure: expected an inner V:Fn" (car resp-args)))))
                (else (error "crunch-strip-response-closure: expected E:Ret of a tagged response" ret-val))))
            (else (error "crunch-strip-response-closure: expected an E:Ret body" outer-body))))
        (else (error "crunch-strip-response-closure: expected an outer (p fld) V:Fn" (car some-args)))))
    (else (error "crunch-strip-response-closure: expected V:C or V:Op SOME" v))))

;; Renders one model's posfun/negfun as a named CRUNCH function, ready
;; to splice into a module the same way binding->Crunch's own two
;; return values are.
;;
;; Arguments:
;;   name -- the response function's CRUNCH name (e.g. "<model>_posfun").
;;   v -- the raw posfun or negfun value.
;;
;; Returns two values: the `:` declaration and the `define`, or
;; (values #f #f) if that direction has no response defined.
(define (response-fn->Crunch name v)
  (let ((stripped (crunch-strip-response-closure v)))
    (if stripped
        (binding->Crunch (B:Val (string->symbol name) stripped))
        (values #f #f))))

;; Collects the c-external symbol names for every libm function actually
;; used by a value/stmt tree, by walking every V:Op it contains.
;;
;; Argument:
;;   x -- a value or stmt tree to scan.
(define (crunch-used-libm-ops x)
  (delete-duplicates
   (let scan ((x x))
     (cond
      ((value? x)
       (cases value x
         (V:Op (name args)
           (let ((lowered (mathop->crunch name)))
             (append (if (eq? (car lowered) 'c-external) (list (cadr lowered)) '())
                     (apply append (map scan args)))))
         (V:Sub (sv index) (scan sv))
         (V:Fn (args body) (scan body))
         (V:Ifv (test ift iff) (append (scan test) (scan ift) (scan iff)))
         (else '())))
      ((stmt? x)
       (cases stmt x
         (E:Ife (test ift iff) (append (scan test) (scan ift) (scan iff)))
         (E:Let (bnds body) (append (apply append (map (lambda (b) (cases binding b (B:Val (name v) (scan v)))) bnds)) (scan body)))
         (E:Begin (stmts) (apply append (map scan stmts)))
         (E:Set (v index xv) (append (scan v) (scan xv)))
         (E:Ret (v) (scan v))
         (E:Noop () '())))
      (else '())))))

;; codegen-ODE/Crunch -- entry point printing a model's rhsfun and (if
;; present) condrhsfun as one self-contained CRUNCH module, analogous to
;; codegen-ODE/C (codegen.scm). Reuses codegen-ODE exactly as the other
;; backends do; codegen.scm itself is not modified.
;;
;; Arguments:
;;   name -- the model name; the generated functions are named
;;     "<name>" (rhsfun) and "cond<name>" (condrhsfun).
;;   sim -- the elaborated model to print.
;;   out -- the output port to print to (default: the current output
;;     port).
;;   libs -- extra codegen-ODE libraries to enable. 'random is not
;;     supported by this backend (it would add closure slots of a type
;;     this file has no opaque-pointer handling for) and raises an
;;     error rather than producing incorrect Crunch code.
(define (codegen-ODE/Crunch name sim #!key (out (current-output-port)) (libs '()))
  (if (memq 'random libs)
      (error "codegen-ODE/Crunch: 'random is not supported by this backend" name))
  (let* ((sysdefs (codegen-ODE sim libs: libs))
         (rhs-def (alist-ref 'rhsfun sysdefs))
         (cond-def (alist-ref 'condrhsfun sysdefs))
         (rhs-name (name/Crunch name))
         (cond-name (name/Crunch (string->symbol (string-append "cond" (symbol->string name)))))
         (rhs-binding (B:Val name rhs-def))
         (cond-binding (and cond-def (B:Val (string->symbol (string-append "cond" (symbol->string name))) cond-def)))
         (libm-ops (delete-duplicates
                    (append (crunch-used-libm-ops rhs-def)
                            (if cond-def (crunch-used-libm-ops cond-def) '())))))
    (let-values (((rhs-decl rhs-fn) (binding->Crunch rhs-binding)))
      (let-values (((cond-decl cond-fn) (if cond-binding (binding->Crunch cond-binding) (values #f #f))))
        (pp
         `(module ,(string->symbol (string-append (symbol->string rhs-name) "_rhs"))
              ,(if cond-fn (list rhs-name cond-name) (list rhs-name))
            (import (scheme base))
            (import (crunch c))
            (import (crunch memory))
            (import (crunch declarations))
            (define get_double_ptr
              (c-external "crk_crunch_helpers.h" get_double_ptr ((pointer pointer) integer) (pointer float)))
            (define get_int
              (c-external "crk_crunch_helpers.h" get_int (pointer integer) integer))
            (define set_double
              (c-external "crk_crunch_helpers.h" set_double ((pointer float) integer float) void))
            ,@(map (lambda (op) `(define ,op (c-external "math.h" ,op ,(if (eq? op 'hypot) '(float float) '(float)) float)))
                   libm-ops)
            ,rhs-decl
            ,rhs-fn
            ,@(if cond-fn (list cond-decl cond-fn) '()))
         out)))))
