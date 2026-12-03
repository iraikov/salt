;;;; crunch.scm -- helpers shared by the CRUNCH printers of salt
;;;; (kernels.scm): legal CRUNCH names, and the lowering of signal.*
;;;; primitives to CRUNCH operators and libm functions.

;; Converts a symbol into one legal in a CRUNCH/C name: every character
;; that is not alphanumeric or `_` becomes `_` (CRUNCH would otherwise
;; mangle a hyphen into `_X2d`).
;;
;; Argument:
;;   s -- the symbol to convert.
(define (name/Crunch s)
  (let ((cs (string->list (->string s))))
    (string->symbol
     (list->string
      (map (lambda (c) (if (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)) c #\_))
           cs)))))

;; Lowers one signal.* primitive name to how a CRUNCH printer should call
;; it: a native CRUNCH/R7RS operator needing no declaration, a libm
;; function needing a c-external declaration to "math.h", or a form
;; synthesized directly from its arguments with no C call at all.
;;
;; The table is independent of codegen.scm's mathop->cfun (the plain-C
;; backend's primop table) and avoids three of that table's errors:
;; signal.gt mapped to `<=` instead of `>`, signal.heaviside unmapped, and
;; signal.cube mapped to a C function that does not exist.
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
