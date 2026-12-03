;;;; step-scheduler-codegen.scm -- printers for the step-scheduler IR
;;;; (module ode-step-scheduler, from the ode egg): SML text for the
;;;; dynamics.sml runtime and CRUNCH-compilable Scheme.  Leaf values of
;;;; the IR are converted to salt's own `value` algebra before printing,
;;;; so the expression printers in codegen.scm and crunch.scm are reused
;;;; unchanged.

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
;; step-scheduler->Crunch (Phase 3): a sibling printer over the same,
;; already-trusted step-scheduler IR, targeting CRUNCH-compilable
;; Scheme instead of SML text (see crunch.scm and
;; hybrid-machine-ir-plan.md section 10 for the CRUNCH platform
;; constraints this works within: no closures, no sum types, struct
;; field names must be underscore-only and untyped, enum values are
;; plain integers).
;;
;; `root` encoding: the plan originally sketched a `define-struct-type
;; root-state` (tag/i/hs/hs_top fields). This printer instead encodes
;; `root` as two flat (pointer float) arrays, `root_meta` (length 3:
;; tag, i, hs_top) and `root_hs` (length crunch-maxiter) -- the same
;; "flat array, no shared struct" convention already used for `cst`
;; (crk_cst_t was likewise abandoned in favor of a flat array) and for
;; detect-events' tag/index outputs in crunch-shim.scm (already written
;; through a plain `double *ev_out`). This sidesteps needing the
;; per-model C shim to duplicate a CRUNCH-emitted struct's exact C
;; layout, at the cost of encoding small integers as doubles -- already
;; precedented (crunch-shim.scm's ev_out[0]/[1] do the same for a
;; located crossing's tag/index).
;;
;; `hs`, the pending-substep stack (an SML `real list`), becomes one
;; persistent, fixed-capacity array (`root_hs`) plus an integer
;; top-of-stack count stored in `root_meta[2]` -- allocated once,
;; outside the generated stepping function, and mutated in place across
;; calls, never reallocated per step (mirroring `cst`/`y`/`e`). Because
;; of this, an `hs`-valued `value` node (hs-push, hs-singleton,
;; subtract-h) does not translate to a single portable CRUNCH
;; expression the way an SML list expression would: value->Crunch2
;; renders it as a plain integer (the resulting count), with hs-push/
;; hs-singleton performing their array write as a `begin`-sequenced
;; side effect ahead of producing that count -- ordinary Scheme, not a
;; language extension.
;; ============================================================

;; The pending-substep stack's fixed capacity, matching dynamics.sml's
;; own convergence-error ceiling (see hybrid-machine-ir-plan.md's still-
;; open "substep stack depth" question -- kept conservative rather than
;; independently tightened).
(define crunch-maxiter 100)

;; Renders a `value` denoting the scheduler IR's substep-stack, controller
;; -state, or threshold-array primitives (hs-push, hs-singleton,
;; hs-empty?, subtract-h, resthr, controller-h/r/cst/tevent, V:C 'none/
;; 'nil, V:Op 'some) as a CRUNCH-Scheme sexpr -- operations crunch.scm's
;; value->Crunch has no notion of, since it only ever sees rhsfun/
;; condrhsfun's plain per-point math. Delegates everything else to
;; value->Crunch.
;;
;; Arguments:
;;   v -- the value to render.
;;   hsptr -- the CRUNCH sexpr for the persistent substep-stack array
;;     (root_hs) that hs-push/hs-singleton write into.
;;   tyenv -- as in crunch.scm's value->Crunch.
(define (value->Crunch2 v0 hsptr tyenv)
  (define v (if (step-schedule-value? v0) (step-schedule-value->value v0) v0))
  (define (rec v2) (value->Crunch2 v2 hsptr tyenv))
  (cases value v
    (V:C (c) (cond ((eq? c 'none) -1)
                   ((eq? c 'nil) 0)
                   (else (value->Crunch v tyenv))))
    (V:Op (name args)
      (case name
        ((hs-push)
         (let ((h (rec (car args))) (top (rec (cadr args))))
           `(begin (set_double ,hsptr ,top ,h) (+ ,top 1))))
        ((hs-singleton)
         `(begin (set_double ,hsptr 0 ,(rec (car args))) 1))
        ((hs-empty?) `(= ,(rec (car args)) 0))
        ((subtract-h) `(crk_subtract_h ,hsptr ,(rec (cadr args)) ,(rec (car args))))
        ((resthr) `(begin (set_double ,(rec (car args)) ,(rec (cadr args)) 0.0) ,(rec (car args))))
        ((controller-h) `(pointer-index-ref ,(rec (car args)) 0))
        ((controller-cst) `(pointer-index-ref ,(rec (car args)) 1))
        ((controller-r) `(pointer-index-ref ,(rec (car args)) 2))
        ((controller-tevent) `(pointer-index-ref ,(rec (car args)) 3))
        ((some) (rec (car args)))
        (else (value->Crunch v tyenv))))
    (else (value->Crunch v tyenv))))

;; Converts a step-schedule-root tag symbol into its CRUNCH root-tag enum reference
;; (a plain integer at compile time -- see the module note on enum
;; values above).
(define (root-tag->Crunch tag)
  `(root-tag ,tag))

;; Renders a step-schedule-root as a CRUNCH statement writing it into the
;; persistent (root_meta, root_hs) pair: always sets the tag; sets `i`
;; for RootFound/RootAfter; sets the stack's top-of-stack count for
;; RootStep/RootFound/RootAfter via value->Crunch2's hs-shaped
;; expressions, which write into root_hs as needed. RootBefore's `i`/
;; hs_top are left unset -- meaningless in that phase and always
;; overwritten before they would next be read.
;;
;; Arguments:
;;   r -- the step-schedule-root to render.
;;   root-meta, root-hs -- CRUNCH sexprs for the persistent root
;;     arrays.
;;   tyenv -- as in value->Crunch.
(define (step-schedule-root->Crunch r root-meta root-hs tyenv)
  (define (v2c v) (value->Crunch2 v root-hs tyenv))
  (cases step-schedule-root r
    (S:RootBefore ()
      `(set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'before))))
    (S:RootStep (hs)
      `(begin
         (set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'step)))
         (set_double ,root-meta 2 (inexact ,(v2c hs)))))
    (S:RootFound (i hs)
      `(begin
         (set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'found)))
         (set_double ,root-meta 1 (inexact ,(v2c i)))
         (set_double ,root-meta 2 (inexact ,(v2c hs)))))
    (S:RootAfter (i hs)
      `(begin
         (set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'after)))
         (set_double ,root-meta 1 (inexact ,(v2c i)))
         (set_double ,root-meta 2 (inexact ,(v2c hs)))))))

;; ============================================================
;; step-schedule-stmt->Crunch / step-schedule-act->Crunch / step-schedule-trans->Crunch (Phase 3, Chunk 5): the
;; general per-phase-body walker, printing a step-schedule-stmt tree as a CRUNCH
;; statement -- the sibling to step-schedule-stmt->SML. This chunk implements it
;; fully only for `flat-step` (S:MatchRoot/S:Case, needed only by
;; `phase-cycle`, raise a clear "not yet" error; Chunk 6 fills them in).
;;
;; step-schedule-stmt->SML builds a fresh, fully-formed state value at each S:Trans,
;; relying on SML's array/tuple reference semantics for a cheap
;; "swap" (dynamics.sml's own y/ynext role exchange is just re-labeling
;; which array reference sits in which named slot of a new tuple, no
;; data movement). CRUNCH has neither address-of-locals nor a cheap way
;; to swap which buffer a parameter name refers to across a call
;; boundary (see the Chunk 4 section header and
;; hybrid-machine-ir-plan.md's "real blocker"), so every state field is
;; instead a FIXED, persistent buffer or cell, passed as a parameter to
;; the generated stepping function, that never changes identity across
;; calls. An S:Trans's "new value" for a field is realized one of two
;; ways:
;;
;;   - already in place: the primitive that produced it (crk_csum_xc,
;;     the per-model adapt-step! shim) wrote directly into the field's
;;     own persistent storage (x/cx's shared cell array, cst) -- no
;;     further action needed at the S:Trans itself.
;;   - copied in: for a whole-buffer field (y; from Chunk 6 on, also
;;     e), the S:Trans emits an explicit crk_copy_n into the field's
;;     own fixed buffer. This is strictly more work than dynamics.sml's
;;     zero-cost reference swap (one redundant O(n) copy per step,
;;     immaterial next to the RK stepper's own cost) but requires no
;;     new CRUNCH primitive.
;;   - never needed: a "recycle" field (ynext; from Chunk 6 on, also
;;     yrsp/enext) is, per this file's own module header, never read
;;     for its old contents -- only overwritten by the next primitive
;;     call that targets it -- so it needs no S:Trans action at all,
;;     regardless of what value the step-schedule-stmt tree nominally assigns it.
;;
;; `field-env`, threaded through every function below, is a per-scheduler
;; alist built by the specific entry point (flat-step->Crunch below;
;; phase-cycle's own is Chunk 6), mapping each state-field symbol to
;; '(skip) or '(buffer PTR-VAR N) -- the same division of labor as
;; step-schedule-stmt->SML's `state-ctor`/`value-fields` parameters.
;;
;; A phase body's `x`/`cx` field references are handled differently
;; still: since they live in one shared 2-element cell (`xc`) that a
;; primitive call mutates in place partway through the body, a plain
;; live re-read after that point would see the *new* value where the
;; step-schedule-stmt tree's own "phase-entry snapshot" semantics (this file's
;; header comment: "a value ... is evaluated against the environment at
;; phase-body entry") requires the old one. flat-step->Crunch resolves
;; this the same way CRUNCH resolves any other shadowing: it wraps the
;; whole body in an outer `(let* ((x ...) (cx ...)) ...)` capturing
;; their phase-entry values as ordinary immutable locals named exactly
;; `x`/`cx` -- every later `(V:Var 'x)`/`(V:Var 'cx)` reference lowers,
;; via the ordinary name/Crunch path, to these same shadowing locals,
;; with no extra bookkeeping required in value->Crunch2 itself.
;; ============================================================

;; Renders one S:Trans's field list as a CRUNCH statement: a (buffer
;; PTR-VAR N)-role field copies its new value (always a bare buffer
;; reference) into PTR-VAR; a (skip)-role field needs no action (see
;; this section's header comment for why).
;;
;; Arguments:
;;   fields-alist -- the S:Trans's field/value pairs.
;;   field-env -- as described in this section's header comment.
(define (step-schedule-trans->Crunch fields-alist field-env)
  `(begin
     ,@(filter-map
        (lambda (entry)
          (let* ((fname (car entry))
                 (role (cdr (or (assq fname field-env)
                                (error "step-schedule-trans->Crunch: field has no role in field-env" fname)))))
            (case (car role)
              ((skip) #f)
              ((buffer)
               (let ((ptr-var (cadr role)) (n (caddr role)))
                 `(crk_copy_n ,ptr-var ,(value->Crunch2 (cdr entry) #f '()) ,n)))
              (else (error "step-schedule-trans->Crunch: unknown field role" role)))))
        fields-alist)))

;; Renders one S:Act node. `csum` and `adapt-step!` (the only two
;; primitives `flat-step` uses) get bespoke handling, since their
;; outputs are aliases into already-persistent storage rather than
;; fresh bindings (see this section's header comment); every other
;; primitive is Chunk 6+ scope.
;;
;; Arguments:
;;   outs, prim, args, rest -- as in the S:Act node.
;;   rec -- the enclosing step-schedule-stmt->Crunch recursion, to call on `rest`.
;;   field-env -- as in step-schedule-trans->Crunch.
;;   clos -- the CRUNCH sexpr for the model's closure-array parameter.
;;   xc -- the CRUNCH sexpr for the persistent (x, cx) cell array.
;;   shim-adapt-step -- the CRUNCH identifier bound (via c-external) to
;;     this model's `<name>_adapt_step` shim (crunch-shim.scm, Chunk 3).
;;   abstol, reltol, maxstep -- CRUNCH sexprs (parameters of the
;;     generated stepping function) threaded straight through to the
;;     shim call, per the "runtime parameters" design decision.
(define (step-schedule-act->Crunch outs prim args rest rec field-env clos xc shim-adapt-step abstol reltol maxstep)
  (define (v2c v) (value->Crunch2 v #f '()))
  (case prim
    ((csum)
     ;; args: (x cx h). Writes the result directly into xc; x2/cx2 are
     ;; then plain reads back out of it, for anything later in the body
     ;; that references them (e.g. as the phase's advanced-time value).
     `(begin
        (crk_csum_xc ,(v2c (car args)) ,(v2c (cadr args)) ,(v2c (caddr args)) ,xc)
        (let* ((,(name/Crunch (car outs)) (pointer-index-ref ,xc 0))
               (,(name/Crunch (cadr outs)) (pointer-index-ref ,xc 1)))
          ,(rec rest))))
    ((adapt-step!)
     ;; flat-step's own arg order: (ext extev h x y ynext cst). ext/
     ;; extev are dropped here -- already inside `clos`, and immutable
     ;; for the duration of one call -- so this extraction is specific
     ;; to flat-step's own 7-arg shape; Chunk 6 will need a has-regime?-
     ;; aware generalization for phase-cycle's differently-shaped args.
     ;; outs: (y2 hu cst2 w). The shim records the step size it
     ;; actually used in cst[4] (the controller-state array has five
     ;; elements: h, cst, r, tevent, h used).
     (let ((h-expr (v2c (list-ref args 2)))
           (x-expr (v2c (list-ref args 3)))
           (y-expr (v2c (list-ref args 4)))
           (ynext-expr (v2c (list-ref args 5)))
           (cst-expr (v2c (list-ref args 6))))
       `(let* ((,(name/Crunch (list-ref outs 3))
                (,shim-adapt-step ,clos ,h-expr ,x-expr ,y-expr ,ynext-expr ,cst-expr ,abstol ,reltol ,maxstep))
               (,(name/Crunch (car outs)) ,ynext-expr)
               (,(name/Crunch (cadr outs)) (pointer-index-ref ,cst-expr 4))
               (,(name/Crunch (caddr outs)) ,cst-expr))
          ,(rec rest))))
    (else (error "step-schedule-act->Crunch: primitive not yet implemented (Chunk 6+)" prim))))

;; Renders one step-schedule-stmt tree as a CRUNCH statement. See this section's
;; header comment for field-env/clos/xc/shim-adapt-step/abstol/reltol/
;; maxstep. S:MatchRoot/S:Case (phase-cycle only) and an S:Trans
;; carrying a root payload are Chunk 6 scope; a `flat-step` body never
;; reaches them.
(define (step-schedule-stmt->Crunch s field-env clos xc shim-adapt-step abstol reltol maxstep)
  (define (rec s2) (step-schedule-stmt->Crunch s2 field-env clos xc shim-adapt-step abstol reltol maxstep))
  (cases step-schedule-stmt s
    (S:Let (bnds rest)
      `(let* ,(map (lambda (b) (cases step-schedule-binding b
                                 (SB:Val (name v) (list (name/Crunch name) (value->Crunch2 v #f '())))))
                   bnds)
         ,(rec rest)))
    (S:Act (outs prim args rest)
      (step-schedule-act->Crunch outs prim args rest rec field-env clos xc shim-adapt-step abstol reltol maxstep))
    (S:MatchRoot (tag outs rest) (error "step-schedule-stmt->Crunch: S:MatchRoot not yet implemented (Chunk 6)" tag))
    (S:If (test ift iff) `(if ,(value->Crunch2 test #f '()) ,(rec ift) ,(rec iff)))
    (S:Case (subject arms) (error "step-schedule-stmt->Crunch: S:Case not yet implemented (Chunk 6)" subject))
    (S:Trans (phase fields root)
      (if root (error "step-schedule-stmt->Crunch: S:Trans with a root payload not yet implemented (Chunk 6)" root))
      (step-schedule-trans->Crunch fields field-env))))

;; Prints a flat-step scheduler's stepping function as a CRUNCH function
;; definition plus its `:` type declaration -- the CRUNCH counterpart
;; to flat-step->SML-clause, mutating fixed persistent buffers/cells in
;; place rather than building a fresh state value (see this section's
;; header comment). The generated function is named "<name>_step".
;;
;; Arguments:
;;   name -- the model name.
;;   m -- a flat-step scheduler (make-flat-step-scheduler's result).
;;   n -- the model's continuous-state dimension (y's length).
;;   shim-adapt-step -- the CRUNCH identifier for this model's
;;     `<name>_adapt_step` c-external binding (crunch-shim.scm).
;;
;; Returns two values: the `:` declaration sexpr and the `define`
;; sexpr, mirroring binding->Crunch.
;;
;; Generated signature: (<name>_step clos xc y ynext cst abstol reltol
;; maxstep), all pointer args (pointer float) except clos ((pointer
;; (pointer void))) and abstol/reltol/maxstep (float); void return.
;; `xc` is the persistent 2-element (x, cx) cell array; `cst` the
;; persistent 5-element controller-state array (h, cst, r, tevent, and
;; the step size the last adaptive step used).
(define (flat-step->Crunch name m n shim-adapt-step)
  (cases step-scheduler m
    (S:Scheduler (topology has-regime? fields phases init-phase)
      (if (not (eq? topology 'flat-step))
          (error "flat-step->Crunch: expected a flat-step scheduler" topology))
      (let* ((run-body (cases step-schedule-phase (car phases) (S:Phase (nm b) b)))
             (fname (string-append (symbol->string (name/Crunch name)) "_step"))
             (field-env `((x skip) (cx skip) (ext skip) (extev skip) (cst skip)
                          (ynext skip) (y buffer y ,n)))
             (body
              `(let* ((x (pointer-index-ref xc 0))
                      (cx (pointer-index-ref xc 1)))
                 ,(step-schedule-stmt->Crunch run-body field-env 'clos 'xc shim-adapt-step 'abstol 'reltol 'maxstep))))
        (values
         `(: (,(string->symbol fname)
              (pointer (pointer void)) (pointer float) (pointer float) (pointer float) (pointer float)
              float float float)
             void)
         `(define (,(string->symbol fname) clos xc y ynext cst abstol reltol maxstep)
            ,body))))))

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
