;;;; step-scheduler-codegen.scm -- printer of the step-scheduler IR
;;;; (module ode-step-scheduler, from the ode egg) as SML text for the
;;;; dynamics.sml runtime.  Leaf values of the IR are converted to salt's
;;;; own `value` algebra before printing, so the expression printers of
;;;; codegen.scm are reused unchanged.

;; Converts a step-scheduler leaf value into a salt `value`.
(define (step-schedule-value->value v)
  (cases step-schedule-value v
    (SV:C (c) (V:C c))
    (SV:Var (n) (V:Var n))
    (SV:Op (n args) (V:Op n (map step-schedule-value->value args)))))

;; ============================================================
;; step-scheduler->SML and helpers print a `step-scheduler` as SML source text, as a
;; wl-pprint document rendered via wl:pretty. The generated function's
;; calling convention matches the SML integration runtime it is meant
;; to link against, so it is a drop-in replacement rather than a
;; freestanding one -- see flat-step->SML-clause/phase-cycle->SML-clause
;; for the exact parameter shapes.
;;
;; codegen.scm's value->ML/stmt->ML/binding->ML are unchanged
;; (string-fragment lists); frags->doc bridges their output into a
;; wl-pprint document.
;;
;; One normalization versus that runtime's own source: a `RootStep`
;; carrying a non-empty stack is, there, matched and popped in one
;; combined pattern (tag and list-cons together); the scheduler IR keeps
;; these as two separate nodes (S:MatchRoot, then a separate hs-pop
;; S:Act), so this printer emits two nested `case` expressions instead
;; of one combined pattern. Same meaning, different shape.
;; ============================================================

;; Bridges a codegen.scm string-fragment value into a wl-pprint
;; document.
(define (frags->doc frags)
  ;; value->ML can return a bare atom, not a list; print-fragments
  ;; needs a list, so wrap unconditionally.
  (wl:text-lines (call-with-output-string (lambda (p) (print-fragments (list frags) p)))))

;; A tight (a, b, c) argument list: one line if it fits, else one
;; argument per line with a trailing comma.
(define sml-args (wl:seq1 "(" "," ")"))

;; Renders a `value` as an SML document. Handles the scheduler IR's
;; substep-stack/controller/option operations directly (hs-push,
;; hs-singleton, hs-empty?, subtract-h, resthr, controller_*
;; accessors, some, V:C 'none), since value->ML has no real SML syntax
;; for them; everything else delegates to value->ML via frags->doc.
;;
;; Returns a wl-pprint document.
(define (value->SML v0)
  (define v (if (step-schedule-value? v0) (step-schedule-value->value v0) v0))
  (cases value v
    (V:C (c) (if (eq? c 'none) (wl:text "NONE") (frags->doc (value->ML v))))
    (V:Op (name args)
      (case name
        ((hs-push)      (wl:parens (wl:dcat (value->SML (car args)) (wl:text "::") (value->SML (cadr args)))))
        ((hs-singleton) (wl:brackets (value->SML (car args))))
        ((hs-empty?)    (wl:parens (wl:dcat (wl:text "null ") (value->SML (car args)))))
        ((subtract-h)   (wl:dcat (wl:text "subtract_h ") (sml-args (list (value->SML (car args)) (value->SML (cadr args))))))
        ((resthr)       (wl:dcat (wl:text "resthr ") (sml-args (list (value->SML (car args)) (value->SML (cadr args))))))
        ((controller-h) (wl:dcat (wl:text "controller_h ") (value->SML (car args))))
        ((controller-r) (wl:dcat (wl:text "controller_r ") (value->SML (car args))))
        ((controller-cst) (wl:dcat (wl:text "controller_cst ") (value->SML (car args))))
        ((controller-tevent) (wl:dcat (wl:text "controller_tevent ") (value->SML (car args))))
        ((some) (wl:dcat (wl:text "SOME ") (value->SML (car args))))
        (else (frags->doc (value->ML v)))))
    (else (frags->doc (value->ML v)))))

;; Renders a step-schedule-root as an SML expression, e.g. `RootFound (i, hs)`.
(define (step-schedule-root->SML r)
  (cases step-schedule-root r
    (S:RootBefore () (wl:text "RootBefore"))
    (S:RootFound (i hs) (wl:dcat (wl:text "RootFound ") (sml-args (list (value->SML i) (value->SML hs)))))
    (S:RootAfter (i hs) (wl:dcat (wl:text "RootAfter ") (sml-args (list (value->SML i) (value->SML hs)))))
    ;; Always parenthesized: a compound argument (e.g. subtract_h
    ;; (...)) would otherwise mis-parse as curried application in SML.
    ;; Harmless for the bare-variable case.
    (S:RootStep  (hs)   (wl:dcat (wl:text "RootStep ") (wl:parens (value->SML hs))))))

;; Converts a phase-output symbol into its SML name. A name starting
;; with "discard" (an unread S:Act output) becomes the wildcard `_`.
(define (out-name->SML s)
  (let ((str (symbol->string s)))
    (wl:text (if (and (>= (string-length str) 7) (string=? (substring str 0 7) "discard"))
                 "_"
                 (symbol->string (name/ML s))))))

;; Renders a phase-output list as the left side of an SML `val`
;; binding: a bare name for one output, else a parenthesized tuple.
(define (outs->SML outs)
  (if (= (length outs) 1)
      (out-name->SML (car outs))
      (sml-args (map out-name->SML outs))))

;; Converts a step-schedule-root tag into its SML constructor name.
(define (root-tag->SML tag)
  (wl:text (case tag
             ((before) "RootBefore")
             ((step) "RootStep")
             ((found) "RootFound")
             ((after) "RootAfter"))))

;; Renders one of S:Act's ordinary primitives -- everything except
;; detect-events, hs-pop, and copy, which step-schedule-act->SML renders directly.
;;
;; Arguments:
;;   has-regime? -- selects apply-response's output count.
;;   posfun-name, negfun-name, dposfun-name, regfun-name -- the model's
;;     callback names, substituted into apply-response's call.
(define (prim->SML prim args has-regime? posfun-name negfun-name dposfun-name regfun-name)
  (case prim
    ((csum) (wl:dcat (wl:text "csum ") (sml-args (map value->SML args))))
    ((adapt-step!) (wl:dcat (wl:text "fstepper ") (sml-args (map value->SML args))))
    ((eval-condition) (wl:dcat (wl:text "fixthr (fcond ") (sml-args (map value->SML args)) (wl:text ")")))
    ((interp-at)
     (wl:dcat (wl:text "finterp ") (sml-args (map value->SML (take args 4))) wl:space (value->SML (list-ref args 4))))
    ((apply-response)
     (if has-regime?
         (wl:dcat (wl:text "evresponse_regime ")
                  (sml-args (list (wl:text posfun-name) (wl:text negfun-name) (wl:text dposfun-name) (wl:text regfun-name)))
                  wl:space (sml-args (map value->SML args)))
         (wl:dcat (wl:text "evresponse ") (sml-args (list (wl:text posfun-name) (wl:text negfun-name)))
                  wl:space (sml-args (map value->SML args)))))
    ((controller-update-event)
     (wl:dcat (wl:text "controller_update_event ") (sml-args (map value->SML args))))
    (else (error "step-scheduler->SML: unknown primitive" prim))))

;; Renders one SML `val name = value` binding, no trailing newline --
;; callers join bindings with wl:hardline themselves.
(define (binding->SML-doc b)
  (cases step-schedule-binding b
    (SB:Val (name v) (wl:dcat (wl:text "val ") (wl:text (symbol->string (name/ML name))) (wl:text " = ") (value->SML v)))))

;; Joins a list of documents, one per line.
(define (join-hardline docs)
  (wl:fold1 (lambda (a b) (wl:dcat a wl:hardline b)) docs))

;; An SML `let ... in ... end` block, bindings and body each on their
;; own line, indented four spaces under `let`/`in`.
(define (sml-let bindings-doc body-doc)
  (wl:dcat (wl:text "let") (wl:nest 4 (wl:dcat wl:hardline bindings-doc))
           wl:hardline (wl:text "in") (wl:nest 4 (wl:dcat wl:hardline body-doc))
           wl:hardline (wl:text "end")))

;; Renders one phase body (a step-schedule-stmt tree) as an SML expression.
;;
;; Arguments:
;;   state-ctor -- the SML state constructor name (e.g. "ContState").
;;   value-fields -- the scheduler's field list with `root` removed;
;;     orders an S:Trans's output tuple.
;;   has-regime?, posfun-name, negfun-name, dposfun-name, regfun-name --
;;     threaded through to prim->SML.
(define (step-schedule-stmt->SML s state-ctor value-fields has-regime? posfun-name negfun-name dposfun-name regfun-name)
  (define (rec s2) (step-schedule-stmt->SML s2 state-ctor value-fields has-regime? posfun-name negfun-name dposfun-name regfun-name))
  (cases step-schedule-stmt s
    (S:Let (bnds rest)
      (sml-let (join-hardline (map binding->SML-doc bnds)) (rec rest)))
    (S:Act (outs prim args rest)
      (step-schedule-act->SML outs prim args rest rec has-regime? posfun-name negfun-name dposfun-name regfun-name))
    (S:MatchRoot (tag outs rest)
      (wl:dcat (wl:text "(case root of")
               (wl:nest 4 (wl:dcat wl:hardline (root-tag->SML tag) wl:space (sml-args (map out-name->SML outs))
                                    (wl:text " => ") (rec rest)))
               wl:hardline (wl:text " | _ => raise Fail \"integral: invalid root for phase ")
               (wl:text (symbol->string tag)) (wl:text "\")")))
    (S:If (test ift iff)
      (wl:group
        (wl:dcat (wl:text "(if ") (wl:parens (value->SML test))
                 (wl:nest 4 (wl:dcat wl:break1 (wl:text "then ") (rec ift)))
                 (wl:nest 4 (wl:dcat wl:break1 (wl:text "else ") (rec iff)))
                 (wl:text ")"))))
    (S:Case (subject arms)
      (wl:dcat (wl:text "(case ") (wl:text (symbol->string subject)) (wl:text " of")
               (wl:nest 4
                 (wl:dcat wl:hardline
                          (join-hardline
                           (let loop ((arms arms) (first #t))
                             (if (null? arms)
                                 '()
                                 (cons (wl:dcat (wl:text (if first "  " " | ")) (wl:text (symbol->string (car (car arms))))
                                                (wl:text " => ") (rec (cdr (car arms))))
                                       (loop (cdr arms) #f)))))))
               (wl:text ")")))
    (S:Trans (phase fields-alist root)
      (let ((field-docs (map (lambda (fname) (value->SML (cdr (assq fname fields-alist)))) value-fields)))
        (wl:dcat (wl:text state-ctor) wl:space
                 (sml-args (if root (append field-docs (list (step-schedule-root->SML root))) field-docs)))))
    ))

;; Renders one S:Act node's primitive call. detect-events, hs-pop, and
;; copy each have their own SML shape; everything else falls back to
;; prim->SML's plain `val` binding.
(define (step-schedule-act->SML outs prim args rest rec has-regime? posfun-name negfun-name dposfun-name regfun-name)
  (case prim
    ((detect-events) (detect-events->SML args rest rec))
    ((hs-pop)
     (wl:dcat (wl:text "(case ") (value->SML (car args)) (wl:text " of")
              (wl:nest 4 (wl:dcat wl:hardline (wl:text "(") (out-name->SML (car outs)) (wl:text "::")
                                   (out-name->SML (cadr outs)) (wl:text ") => ") (rec rest)))
              wl:hardline (wl:text " | [] => raise Fail \"hs-pop: empty substep stack\")")))
    ((copy)
     (sml-let (wl:dcat (wl:text "val ") (out-name->SML (car outs)) (wl:text " = y2") wl:hardline
                        (wl:text "val _ = Array.copy {src=") (value->SML (car args)) (wl:text ", dst=")
                        (out-name->SML (car outs)) (wl:text ", di=0}"))
              (rec rest)))
    (else
     (sml-let (wl:dcat (wl:text "val ") (outs->SML outs) (wl:text " = ")
                        (prim->SML prim args has-regime? posfun-name negfun-name dposfun-name regfun-name))
              (rec rest)))))

;; Renders a detect-events S:Act together with the S:Case that must
;; follow it, as one `case frootval (...) of ...` expression -- the
;; runtime's root-value function returns an option whose payload is
;; bound inside each SML case pattern, not by a separate val binding.
(define (detect-events->SML args rest rec)
  (cases step-schedule-stmt rest
    (S:Case (subject arms)
      (wl:dcat (wl:text "(case frootval ") (sml-args (map value->SML args)) (wl:text " of")
               (wl:nest 4
                 (wl:dcat wl:hardline
                          (wl:text "SOME (Near i,e_x,e_cx,e_theta,e_y) => ") (rec (cdr (assq 'near arms))) wl:hardline
                          (wl:text " | SOME (Far i,e_x,e_cx,e_theta,e_y) => ") (rec (cdr (assq 'far arms))) wl:hardline
                          (wl:text " | SOME (Mid i,e_x,e_cx,e_theta,e_y) => ") (rec (cdr (assq 'mid arms))) wl:hardline
                          (wl:text " | NONE => ") (rec (cdr (assq 'none arms)))))
               (wl:text ")")))
    (else (error "step-scheduler->SML: detect-events must be followed by S:Case"))))

;; Renders one scheduler's clause head and body, no trailing catch-all.
;; `fname`/`first?` (rather than a fixed "<name>_integral"/"fun ")
;; let step-scheduler->SML-combined merge several schedulers' clauses into one
;; SML function, one clause per topology/regime combination.
(define (step-scheduler->SML-clause m #!key
                              (fname "integral")
                              (first? #t)
                              (posfun-name "fpos")
                              (negfun-name "fneg")
                              (dposfun-name "fdiscrete")
                              (regfun-name "fregime"))
  (cases step-scheduler m
    (S:Scheduler (topology has-regime? fields phases init-phase)
      (let* ((value-fields (filter (lambda (f) (not (eq? f 'root))) fields))
             (state-ctor (case topology
                           ((flat-step) "ContState")
                           ((phase-cycle) (if has-regime? "RegimeState" "EventState"))))
             (find-phase (lambda (nm)
                           (car (filter (lambda (ph) (cases step-schedule-phase ph (S:Phase (n b) (eq? n nm))))
                                        phases))))
             (phase-body (lambda (ph) (cases step-schedule-phase ph (S:Phase (n b) b))))
             (step-schedule-stmt->SML1 (lambda (s)
                            (step-schedule-stmt->SML s state-ctor value-fields has-regime?
                                        posfun-name negfun-name dposfun-name regfun-name))))
        (case topology
          ((flat-step) (flat-step->SML-clause fname first? state-ctor value-fields
                                               (phase-body (find-phase 'run)) step-schedule-stmt->SML1))
          ((phase-cycle)
           (phase-cycle->SML-clause fname first? state-ctor value-fields has-regime?
                              (phase-body (find-phase 'before))
                              (phase-body (find-phase 'step))
                              (phase-body (find-phase 'found))
                              (phase-body (find-phase 'after))
                              step-schedule-stmt->SML1)))))))

;; Renders one scheduler as a self-contained SML function,
;; "<name>_integral", with its own catch-all arm.
;;
;; Returns a wl-pprint document; render it with wl:pretty.
(define (step-scheduler->SML m #!key
                       (name "model")
                       (posfun-name "fpos")
                       (negfun-name "fneg")
                       (dposfun-name "fdiscrete")
                       (regfun-name "fregime"))
  (let ((fname (string-append name "_integral")))
    (wl:dcat
     (step-scheduler->SML-clause m fname: fname first?: #t
                           posfun-name: posfun-name negfun-name: negfun-name
                           dposfun-name: dposfun-name regfun-name: regfun-name)
     wl:hardline
     (wl:text "  | ") (wl:text fname) (wl:text " _ = raise Fail \"integral: unsupported stepper configuration\""))))

;; Renders several schedulers' clauses as one shared SML function (all
;; using `fname`, default "integral"), in order, with one catch-all.
(define (step-scheduler->SML-combined schedulers #!key
                                (fname "integral")
                                (posfun-name "fpos")
                                (negfun-name "fneg")
                                (dposfun-name "fdiscrete")
                                (regfun-name "fregime"))
  (wl:dcat
   (join-hardline
    (map (lambda (m first?)
           (step-scheduler->SML-clause m fname: fname first?: first?
                                 posfun-name: posfun-name negfun-name: negfun-name
                                 dposfun-name: dposfun-name regfun-name: regfun-name))
         schedulers
         (cons #t (map (lambda (x) #f) (cdr schedulers)))))
   wl:hardline
   (wl:text "  | ") (wl:text fname) (wl:text " _ = raise Fail \"integral: unsupported stepper configuration\"")))

;; Renders a flat-step scheduler's clause. The parameter pattern matches
;; the linked runtime's real calling convention (`ContStepper stepper,
;; finterp, NONE, fpos, fneg, NONE, NONE`), not a bare `stepper`, so
;; the result is a drop-in replacement for it.
;;
;; Arguments:
;;   first? -- true for `fun <fname> (...)`, false for ` | <fname>
;;     (...)` with no catch-all of its own (the caller adds one).
(define (flat-step->SML-clause fname first? state-ctor value-fields run-body step-schedule-stmt->SML1)
  (wl:dcat
   (wl:text (if first? "fun " "  | ")) (wl:text fname)
   (wl:text " (ContStepper stepper, finterp, NONE, fpos, fneg, NONE, NONE) =")
   (wl:nest 2
     (wl:dcat wl:hardline
              (wl:text "let val fstepper = adaptive_stepper stepper") wl:hardline
              (wl:text "in fn (") (wl:text state-ctor) wl:space
              (sml-args (map (lambda (f) (wl:text (symbol->string f))) value-fields)) (wl:text ") =>")
              (wl:nest 4 (wl:dcat wl:hardline (step-schedule-stmt->SML1 run-body)))
              wl:hardline
              (wl:text "  | _ => raise Fail \"integral: invalid continuous state\"") wl:hardline
              (wl:text "end")))))

;; Renders one phase-cycle arm (step, found, or after), whose body
;; starts with S:MatchRoot -- handled here, not through step-schedule-stmt->SML's
;; own case, so the surrounding case-of-root stays one `case`
;; expression instead of nesting a second one.
(define (match-root-arm->SML body step-schedule-stmt->SML1)
  (cases step-schedule-stmt body
    (S:MatchRoot (tag outs rest)
      (wl:dcat (wl:text " | ") (root-tag->SML tag) wl:space (sml-args (map out-name->SML outs))
               (wl:text " => ") (step-schedule-stmt->SML1 rest)))
    (else (error "step-scheduler->SML: expected phase body to start with S:MatchRoot"))))

;; Renders a phase-cycle scheduler's clause. The parameter pattern
;; matches the linked runtime's real calling convention
;; (`RegimeStepper stepper, finterp, SOME (RegimeCondition fcond),
;; fpos, fneg, fdiscrete, SOME fregime` or `EventStepper stepper,
;; finterp, SOME (SCondition fcond), fpos, fneg, NONE, NONE`), so the
;; result is a drop-in replacement for it.
;;
;; Arguments:
;;   fname, first? -- as in flat-step->SML-clause.
;;   has-regime? -- selects RegimeStepper vs. EventStepper parameters.
(define (phase-cycle->SML-clause fname first? state-ctor value-fields has-regime?
                           before-body step-body found-body after-body step-schedule-stmt->SML1)
  (wl:dcat
   (wl:text (if first? "fun " "  | ")) (wl:text fname) (wl:text " (")
   (wl:text (if has-regime?
                "RegimeStepper stepper, finterp, SOME (RegimeCondition fcond), fpos, fneg, fdiscrete, SOME fregime"
                "EventStepper stepper, finterp, SOME (SCondition fcond), fpos, fneg, NONE, NONE"))
   (wl:text ") =")
   (wl:nest 2
     (wl:dcat wl:hardline
       (wl:text "let") wl:hardline
       (wl:text "    val fstepper = ") (wl:text (if has-regime? "adaptive_regime_stepper" "adaptive_stepper"))
       (wl:text " stepper") wl:hardline
       (wl:text "    val frootval = ") (wl:text (if has-regime? "regime_rootval" "event_rootval"))
       (wl:text " (finterp, fcond)") wl:hardline
       (wl:text "    fun integral' (") (wl:text state-ctor) wl:space
       (sml-args (append (map (lambda (f) (wl:text (symbol->string f))) value-fields) (list (wl:text "root"))))
       (wl:text ") =")
       (wl:nest 6
         (wl:dcat wl:hardline
                  (wl:text "(case root of") wl:hardline
                  (wl:text "     RootBefore => ") (step-schedule-stmt->SML1 before-body) wl:hardline
                  (match-root-arm->SML step-body step-schedule-stmt->SML1) wl:hardline
                  (match-root-arm->SML found-body step-schedule-stmt->SML1) wl:hardline
                  (match-root-arm->SML after-body step-schedule-stmt->SML1) wl:hardline
                  (wl:text ")")))
       wl:hardline
       (wl:text "    | integral' _ = raise Fail \"integral: invalid state\"") wl:hardline
       (wl:text "in integral' end")))))

;; ============================================================
;; codegen-ODE/StepSchedulerSML: entry point printing a model's
;; hybrid-dynamics driver as SML, analogous to codegen-ODE/ML and
;; codegen-ODE/C. Calls codegen-ODE, selects a flat-step or
;; phase-cycle scheduler depending on whether the model has conditions
;; or regimes, and prints it with step-scheduler->SML.
;; ============================================================

;; True if v is the constant NONE.
(define (value-none? v)
  (and (value? v) (cases value v (V:C (c) (eq? c 'NONE)) (else #f))))

;; Prints a model's `<name>_integral` function as SML.
(define (codegen-ODE/StepSchedulerSML name sim #!key (out (current-output-port)) (libs '()))
  (let* ((sysdefs (codegen-ODE sim libs: libs))
         (cond-n (alist-ref 'cond-n sysdefs))
         (regime-n (alist-ref 'regime-n sysdefs))
         (has-conds? (and cond-n (> cond-n 0)))
         (has-regimes? (and regime-n (> regime-n 0))))
    (if (and has-regimes? (value-none? (alist-ref 'regfun sysdefs)))
        (error "codegen-ODE/StepSchedulerSML: has-regimes? is true but regfun is missing" name))
    (let ((m (cond (has-regimes? (make-phase-cycle-scheduler has-regime?: #t))
                   (has-conds?   (make-phase-cycle-scheduler has-regime?: #f))
                   (else         (make-flat-step-scheduler)))))
      (wl:pretty 1.0 80 out (step-scheduler->SML m name: (->string name))))))
