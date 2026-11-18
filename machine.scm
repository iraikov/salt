;;;; machine.scm -- intermediate representation (IR) for
;;;; the scheduling logic of a hybrid dynamical system: an ODE
;;;; integrator that also watches a set of scalar threshold conditions
;;;; and reacts to a threshold crossing ("event") with a discrete jump
;;;; in the state, optionally switching between a small number of
;;;; discrete operating modes ("regimes") as part of that reaction.
;;;; `machine` is a scheduling-level companion to this file's
;;;; `value`/`binding`/`stmt` algebra (see codegen.scm), which computes
;;;; pure per-point numerics (rates of change, threshold values, jump
;;;; targets) from a state. `machine` decides, at a higher level, which
;;;; phase of the integration cycle runs next, which primitive fires,
;;;; and which state field receives the result.
;;;;
;;;; State fields (see make-flat-step-machine/make-phase-cycle-machine
;;;; for the exact per-topology list):
;;;;
;;;;   x, cx      -- the current time, plus a compensation term (Kahan
;;;;                 summation) that keeps it accurate over many steps.
;;;;   y          -- the continuous state vector.
;;;;   e          -- the current value of each threshold/event
;;;;                 condition (positive above threshold, negative
;;;;                 below); needed at the start of the next trial step
;;;;                 to tell whether its sign changes by the step's end.
;;;;   d, r       -- (regime machines only) discrete auxiliary state
;;;;                 and the active regime's flags, replaced directly
;;;;                 whenever an event response switches regime.
;;;;   ext, extev -- exogenous inputs, supplied from outside the
;;;;                 integrator.
;;;;   cst        -- the adaptive step-size controller's state: the
;;;;                 step size to try next, and the running error
;;;;                 estimates it is chosen from.
;;;;   ynext, yrsp, enext -- not independently meaningful: each is the
;;;;                 buffer its counterpart (y or e) last held and no
;;;;                 longer needs, recycled as the write target for the
;;;;                 next call to adapt-step!/apply-response/
;;;;                 eval-condition, so those primitives never need to
;;;;                 allocate a fresh array.
;;;;   root       -- (phase-cycle machines only) which phase of the
;;;;                 four-phase cycle below the machine is in, and that
;;;;                 phase's payload.
;;;;
;;;; Two topologies:
;;;;
;;;;  - `flat-step`: the model has no threshold conditions to watch.
;;;;    Every call takes one adaptive integration step and returns.
;;;;
;;;;  - `phase-cycle`: the model has at least one threshold condition.
;;;;    Advancing the state safely past a crossing takes more than one
;;;;    call, so the machine cycles through four phases:
;;;;
;;;;      before -> step -> found -> after -> (before or step)
;;;;
;;;;    `before` refreshes the threshold values at the current state
;;;;    and queues one full-size trial step. `step` attempts that trial
;;;;    step and classifies what happened to each threshold over it,
;;;;    using the named primitive `detect-events`: no crossing; a
;;;;    crossing already at the step's start ('near); a crossing
;;;;    exactly at its end ('far); or a crossing strictly inside it
;;;;    ('mid, located precisely by root-finding on the step's
;;;;    interpolated trajectory). A crossing sends the machine to
;;;;    `found`, which applies the model's response to it (a discrete
;;;;    jump in `y`, and for a regime machine possibly in `d`/`r`
;;;;    too), then to `after`, which takes one tiny probe step just
;;;;    past the crossing before resuming, so that a response landing
;;;;    exactly on a threshold does not immediately retrigger it, and
;;;;    so that a second threshold crossing at (or immediately after)
;;;;    the same point is still caught. No crossing sends `step`
;;;;    straight back to `before` (the trial step is accepted as-is),
;;;;    or, if an earlier crossing in the same step forced it to be cut
;;;;    short, back to `step` to finish the remainder.
;;;;
;;;;    A trial step cut short by a 'mid crossing leaves a remainder
;;;;    still to be integrated. `root`'s `RootStep`/`RootAfter` payload
;;;;    carries this remainder as a stack of step sizes still owed,
;;;;    most urgent first, normally one entry, growing only while a
;;;;    crossing is being localized. `hs-pop`/`hs-push`/`hs-empty?`/
;;;;    `subtract-h` are the named primitives that manage it.
;;;;
;;;; Semantic contract: a `value` inside an M:Trans's `fields` or
;;;; `root` is evaluated against the environment at phase-body entry,
;;;; extended by any M:Let/M:Act/M:MatchRoot bindings on the path to
;;;; that M:Trans. This is what lets a phase read both a field's old
;;;; and new value at once (for example, handing the still-needed old
;;;; `e` to the `enext` buffer slot while writing the freshly computed
;;;; value to `e`) with two plain field entries and no dedicated swap
;;;; operation.

;; `mroot`: which phase of the four-phase cycle above the machine is
;; in, and that phase's payload.
;;
;;   RootBefore       -- about to queue a fresh trial step (`before`).
;;   RootStep hs      -- attempting the trial step at the head of the
;;                       step-size stack `hs` (`step`).
;;   RootFound (i,hs) -- applying the response to threshold `i`, with
;;                       `hs` steps still owed once it is applied
;;                       (`found`).
;;   RootAfter (i,hs) -- just applied threshold `i`'s response; taking
;;                       a tiny probe step past it before resuming
;;                       (`after`).
;;
;; `hs` is always a `value` referencing the step-size stack, never
;; inspected directly -- only through hs-pop/hs-push/hs-empty?/
;; subtract-h, which the printer lowers to real list operations. An
;; empty stack is written (V:C 'nil): V:C only accepts a
;; symbol/number/boolean, so the printer special-cases 'nil into SML's
;; `[]`.

(define-datatype mroot mroot?
  (M:RootBefore)
  (M:RootFound   (i value?) (hs value?))
  (M:RootAfter   (i value?) (hs value?))
  (M:RootStep    (hs value?))
  )

(set-record-printer! mroot (lambda (x out)
  (fprintf out "~A"
           (cases mroot x
                  (M:RootBefore ()      (sprintf "(M:RootBefore)"))
                  (M:RootFound (i hs)   (sprintf "(M:RootFound ~A ~A)" i hs))
                  (M:RootAfter (i hs)   (sprintf "(M:RootAfter ~A ~A)" i hs))
                  (M:RootStep (hs)      (sprintf "(M:RootStep ~A)" hs))
                  ))))


;; `mstep` is one phase body: a small recursive statement tree. Scalar
;; and boolean values reuse `value` directly (V:Var, V:Op, V:C, V:Rsel).
;; M:Act is for primitives with more than one output or a
;; non-arithmetic effect (see the primitive glossary below); a
;; single-output pure primitive is a plain `value`, never an M:Act.

(define (symbol-list? x) (and (list? x) (every symbol? x)))

(define-datatype mstep mstep?
  ;; Pure scalar/array bookkeeping, no multi-output or opaque effect.
  ;; Reuses binding/B:Val directly.
  (M:Let    (bnds (lambda (x) (every binding? x))) (rest mstep?))

  ;; A named runtime primitive call: `let val (outs...) = prim(args...)
  ;; in rest end`. See the primitive glossary below for what each
  ;; primitive computes, and prim->SML for its SML lowering.
  (M:Act    (outs symbol-list?) (prim symbol?) (args (lambda (x) (every value? x))) (rest mstep?))

  ;; Matches the phase's incoming root against an mroot tag and binds
  ;; its payload. Pure syntax, not a primitive.
  (M:MatchRoot (tag (lambda (x) (memq x '(before step found after)))) (outs symbol-list?) (rest mstep?))

  ;; A boolean guard over bound values, not a classification dispatch.
  (M:If     (test value?) (ift mstep?) (iff mstep?))

  ;; Dispatches on a classification tag from a preceding M:Act. Each
  ;; arm is a full mstep body.
  (M:Case   (subject symbol?) (arms (lambda (x) (every (lambda (a) (and (pair? a) (symbol? (car a)) (mstep? (cdr a)))) x))))

  ;; Terminal: builds the complete next state as field/value pairs,
  ;; plus -- for phase-cycle only -- the new root (#f for flat-step).
  (M:Trans  (phase symbol?)
            (fields (lambda (x) (every (lambda (f) (and (pair? f) (symbol? (car f)) (value? (cdr f)))) x)))
            (root (lambda (x) (or (not x) (mroot? x)))))
  )

(set-record-printer! mstep (lambda (x out)
  (fprintf out "~A"
           (cases mstep x
                  (M:Let    (bnds rest)          (sprintf "(M:Let ~A ~A)" bnds rest))
                  (M:Act    (outs prim args rest) (sprintf "(M:Act ~A <- ~A~A ~A)" outs prim args rest))
                  (M:MatchRoot (tag outs rest)       (sprintf "(M:MatchRoot ~A ~A ~A)" tag outs rest))
                  (M:If     (test ift iff)        (sprintf "(M:If ~A ~A ~A)" test ift iff))
                  (M:Case   (subject arms)        (sprintf "(M:Case ~A ~A)" subject arms))
                  (M:Trans  (phase fields root)   (sprintf "(M:Trans ~A ~A ~A)" phase fields root))
                  ))))


;; One named phase of a machine. Its body is a single mstep tree.

(define-datatype mphase mphase?
  (M:Phase (name (lambda (x) (memq x '(run before step found after)))) (body mstep?))
  )

(set-record-printer! mphase (lambda (x out)
  (fprintf out "~A"
           (cases mphase x
                  (M:Phase (name body) (sprintf "(M:Phase ~A ~A)" name body))
                  ))))


;; The top-level machine value: a topology tag, the has-regime? flag
;; (meaningful only for phase-cycle; always #f for flat-step), the
;; ordered state-field list (matching the field order the generated
;; runtime's state constructor expects), the phase list, and the start
;; phase. has-regime? is a plain boolean read once by the
;; constructors below; the IR itself never branches on it.

(define-datatype machine machine?
  (M:Machine (topology (lambda (x) (memq x '(flat-step phase-cycle))))
             (has-regime? boolean?)
             (fields symbol-list?)
             (phases (lambda (x) (every mphase? x)))
             (init-phase symbol?))
  )

(set-record-printer! machine (lambda (x out)
  (fprintf out "~A"
           (cases machine x
                  (M:Machine (topology has-regime? fields phases init-phase)
                             (sprintf "(M:Machine ~A has-regime?: ~A fields: ~A phases: ~A init: ~A)"
                                      topology has-regime? fields phases init-phase))
                  ))))


;; ============================================================
;; Constructors for the two fixed machine instances. 
;; codegen-ODE/MachineSML selects between them.
;;
;; Primitive glossary -- what each M:Act primitive computes:
;;
;;   csum(x, cx, h) -> (x', cx')
;;     Advances time by h using compensated (Kahan) summation.
;;
;;   adapt-step!(..., h, x, y, ynext, cst) -> (y', h-used, cst', w)
;;     Takes one adaptive step of (approximately) size h from (x, y),
;;     internally retrying with a smaller step until the local error
;;     estimate is acceptable. Returns the new state, the step size
;;     actually used, the updated controller state, and the
;;     stage-derivative data `w` that interp-at reads from.
;;
;;   interp-at(h, w, x, y, theta) -> y-at-theta
;;     The continuous state at fraction `theta` of the step whose
;;     stage-derivative data is `w`, read off directly with no further
;;     integration.
;;
;;   eval-condition(x, y, e, ..., enext) -> e'
;;     The model's threshold/event functions, evaluated at (x, y).
;;
;;   detect-events(h, w, x, cx, y, e, x', cx', y', e', ..., exclude)
;;     -> (tag i e_x e_cx e_theta e_y) or none
;;     Compares each threshold's value at the step's start (e) and end
;;     (e'). A sign change from negative to positive is a crossing,
;;     classified by where it falls: 'near if already at the start,
;;     'far if at the end, 'mid if strictly inside (located to
;;     fraction e_theta of the step by root-finding on the
;;     interpolated trajectory; e_x/e_cx/e_y are its located
;;     time/state). When more than one threshold crosses in the same
;;     step, the earliest located crossing wins. `exclude`, when
;;     given, ignores one threshold index -- used right after that
;;     index's own response has just fired, so it is not immediately
;;     redetected.
;;
;;   apply-response(i, x, y, e, ..., yrsp) -> y' (regime: y', d', r')
;;     The model's response to threshold i: a discrete jump in the
;;     continuous state, and -- for a regime machine -- possibly a
;;     regime switch (new d, r).
;;
;;   controller-update-event(cst, e, e') -> cst'
;;     Tightens the controller's next step size after an event, from
;;     how much the threshold values changed between two recent
;;     evaluations, so a second, near-simultaneous crossing is not
;;     stepped over.
;;
;;   hs-pop(hs) -> (h, hs')
;;     Pops the next step size off the step-size stack.
;;
;;   copy(v) -> v'
;;     Copies a state buffer, since a phase transition must not alias
;;     one field with the value being read for another.
;;
;; Single-output primitives (plain `value`s, never M:Act):
;;
;;   controller-h(cst)       -- the step size to try next.
;;   controller-r(cst)       -- the most recent step's error estimate.
;;   controller-cst(cst)     -- the previous step's error estimate,
;;                              kept alongside the current one for
;;                              smoother step-size adjustment.
;;   controller-tevent(cst)  -- the shortest time-to-next-event
;;                              estimate seen so far.
;;   hs-push(h, hs)          -- pushes a step size back onto the stack.
;;   hs-singleton(h)         -- a one-entry step-size stack.
;;   hs-empty?(hs)           -- true if no more steps are owed.
;;   subtract-h(taken, hs)   -- removes an amount already taken from
;;                              the front of the stack, leaving what
;;                              is still owed.
;;   resthr(e, i)            -- forces threshold i's value to exactly
;;                              zero (it is already ~0 at a located
;;                              crossing; this clears any roundoff
;;                              residue that could register as a new
;;                              sign).
;; ============================================================

;; Wraps a symbol as a V:Var reference.
(define (rv s) (V:Var s))

;; Builds the flat-step machine: no threshold conditions to watch, so
;; each call just takes one adaptive step and returns the advanced
;; state. Returns a `machine`.
(define (make-flat-step-machine)
  (let ((run-phase
         (M:Phase 'run
           (M:Let (list (B:Val 'h (V:Op 'controller-h (list (rv 'cst)))))
             (M:Act (list 'x2 'cx2) 'csum (list (rv 'x) (rv 'cx) (rv 'h))
               (M:Act (list 'y2 'h2 'cst2 'w) 'adapt-step!
                      (list (rv 'ext) (rv 'extev) (rv 'h) (rv 'x) (rv 'y) (rv 'ynext) (rv 'cst))
                 (M:Trans 'run
                          (list (cons 'x (rv 'x2)) (cons 'cx (rv 'cx2)) (cons 'y (rv 'y2))
                                (cons 'ext (rv 'ext)) (cons 'extev (rv 'extev))
                                (cons 'ynext (rv 'y))
                                (cons 'cst (rv 'cst2)))
                          #f)))))))
    (M:Machine 'flat-step #f '(x cx y ext extev ynext cst) (list run-phase) 'run)))


;; Builds a phase-cycle machine: has-regime?=#t builds the
;; regime-carrying variant (two extra state fields, `d` and `r`, and a
;; three-output apply-response that can also switch the active
;; regime); has-regime?=#f builds the plain event variant. Both run the
;; same four-phase cycle described in the file header comment. Returns
;; a `machine`.
;;
;; The two variants differ in the following places, beyond carrying
;; d/r:
;;
;;  1. RootStep 'near arm: `ynext` is left unchanged in the regime
;;     variant, but reset to the pre-step `y` in the event variant.
;;  2. RootStep 'far arm: `cst` carries forward the freshly adapted
;;     controller state in the regime variant, but the pre-step one in
;;     the event variant.
;;  3. RootStep 'mid arm: the regime variant only recomputes the
;;     located crossing's state if it falls strictly before the trial
;;     step's endpoint (`x' > e_x`); the event variant always
;;     recomputes it.
;;  4. RootFound arm: identical apart from apply-response's output
;;     count.
;;  5. RootAfter 'near arm: the mirror of #1.
;;  6. RootAfter 'far arm: field values match, but when the step-size
;;     stack is already empty the regime variant returns to `before`
;;     (dropping the located index), while the event variant still
;;     goes to `found` for it.
;;  7. RootAfter 'mid arm: the same guarded-vs-unconditional split as
;;     #3.
;;
;; RootBefore and the two 'none arms are identical apart from d/r.

(define (make-phase-cycle-machine #!key (has-regime? #f))
  (let* ((fields (append '(x cx y e)
                          (if has-regime? '(d r) '())
                          '(ext extev ynext yrsp enext cst root)))
         ;; d/r as (name . value) pairs, or '() when !has-regime?.
         (dr-fields (lambda (d-val r-val)
                      (if has-regime? (list (cons 'd d-val) (cons 'r r-val)) '())))
         ;; d/r as trailing args, or '().
         (dr-args (lambda (d-val r-val)
                    (if has-regime? (list d-val r-val) '())))
         ;; Shared M:Trans field alist, parameterized by the fields
         ;; that vary per arm.
         (fld (lambda (x cx y e d-val r-val ext extev ynext yrsp enext cst)
                (append (list (cons 'x x) (cons 'cx cx) (cons 'y y) (cons 'e e))
                        (dr-fields d-val r-val)
                        (list (cons 'ext ext) (cons 'extev extev) (cons 'ynext ynext)
                              (cons 'yrsp yrsp) (cons 'enext enext) (cons 'cst cst)))))
         ;; Shared recompute prefix for a located 'mid crossing: hpp is
         ;; the portion of the step needed to reach it, ypp/epp its
         ;; state and (cleaned) condition value there. trans-builder
         ;; receives (xpp cxpp ypp epp hpp) and returns the completed
         ;; mstep.
         (mid-recompute
          (lambda (h-val i-val e_x-val e_cx-val e_theta-val e_y-val trans-builder)
            (M:Let (list (B:Val 'hpp (V:Op 'signal.mul (list e_theta-val h-val))))
              (M:Act (list 'ypp) 'copy (list e_y-val)
                (M:Act (list 'econd) 'eval-condition
                       (append (list e_x-val (rv 'ypp) (rv 'e)) (dr-args (rv 'd) (rv 'r))
                               (list (rv 'ext) (rv 'extev) (rv 'enext)))
                  (M:Let (list (B:Val 'epp (V:Op 'resthr (list (rv 'econd) i-val))))
                    (trans-builder e_x-val e_cx-val (rv 'ypp) (rv 'epp) (rv 'hpp))))))))
         ;; -- before: refresh the threshold values at the current
         ;; state and queue one full-size trial step.
         (before-phase
          (M:Phase 'before
            (M:Act (list 'e2) 'eval-condition
                   (append (list (rv 'x) (rv 'y) (rv 'e)) (dr-args (rv 'd) (rv 'r))
                           (list (rv 'ext) (rv 'extev) (rv 'enext)))
              (M:Trans 'step
                       (fld (rv 'x) (rv 'cx) (rv 'y) (rv 'e2) (rv 'd) (rv 'r)
                            (rv 'ext) (rv 'extev) (rv 'ynext) (rv 'yrsp) (rv 'e) (rv 'cst))
                       (M:RootStep (V:Op 'hs-singleton (list (V:Op 'controller-h (list (rv 'cst))))))))))
         ;; -- step: attempt the trial step at the head of the
         ;; step-size stack and classify what happened to each
         ;; threshold over it.
         (step-phase
          (M:Phase 'step
            (M:MatchRoot 'step (list 'hs)
              (M:Act (list 'h 'hs2) 'hs-pop (list (rv 'hs))
                (M:Act (list 'x2 'cx2) 'csum (list (rv 'x) (rv 'cx) (rv 'h))
                  (M:Act (list 'y2 'hstep 'cst2 'w) 'adapt-step!
                         (append (dr-args (rv 'd) (rv 'r))
                                 (list (rv 'ext) (rv 'extev) (rv 'h) (rv 'x) (rv 'y) (rv 'ynext) (rv 'cst)))
                    (M:Act (list 'yi) 'interp-at (list (rv 'h) (rv 'w) (rv 'x) (rv 'y) (V:C 1.0))
                      (M:Act (list 'e2) 'eval-condition
                             (append (list (rv 'x2) (rv 'yi) (rv 'e)) (dr-args (rv 'd) (rv 'r))
                                     (list (rv 'ext) (rv 'extev) (rv 'enext)))
                        (M:Act (list 'tag 'i 'e_x 'e_cx 'e_theta 'e_y) 'detect-events
                               (append (list (rv 'h) (rv 'w) (rv 'x) (rv 'cx) (rv 'y) (rv 'e)
                                             (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'ext) (rv 'extev))
                                       (dr-args (rv 'd) (rv 'r))
                                       (list (rv 'enext) (V:C 'none)))
                          (M:Case 'tag
                            (list
                             ;; 'near: the crossing was already at this
                             ;; substep's start. Nothing has actually
                             ;; been consumed, so h goes back onto the
                             ;; stack unconsumed and the located point
                             ;; is the pre-step state.
                             (cons 'near
                                   (M:Trans 'found
                                            (fld (rv 'x) (rv 'cx) (rv 'y) (rv 'e2) (rv 'd) (rv 'r)
                                                 (rv 'ext) (rv 'extev)
                                                 (if has-regime? (rv 'ynext) (rv 'y))
                                                 (rv 'yrsp) (rv 'e) (rv 'cst))
                                            (M:RootFound (rv 'i) (V:Op 'hs-push (list (rv 'h) (rv 'hs2))))))
                             ;; 'far: the crossing lands at this
                             ;; substep's end -- accept the full trial
                             ;; step, h fully consumed.
                             (cons 'far
                                   (M:Trans 'found
                                            (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                 (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e)
                                                 (if has-regime? (rv 'cst2) (rv 'cst)))
                                            (M:RootFound (rv 'i) (rv 'hs2))))
                             ;; 'mid: the crossing is strictly inside
                             ;; this substep, already located by
                             ;; detect-events. Cut the step short at
                             ;; the located point and re-queue what is
                             ;; still owed of it.
                             (cons 'mid
                                   (let ((recompute
                                          (mid-recompute (rv 'h) (rv 'i) (rv 'e_x) (rv 'e_cx) (rv 'e_theta) (rv 'e_y)
                                            (lambda (xv cxv yv ev hv)
                                              (M:Trans 'found
                                                       (fld xv cxv yv ev (rv 'd) (rv 'r)
                                                            (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst2))
                                                       (M:RootFound (rv 'i)
                                                                    (V:Op 'subtract-h
                                                                          (list hv (V:Op 'hs-push (list (rv 'h) (rv 'hs2))))))))))
                                         (fallback
                                          (M:Trans 'found
                                                   (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                        (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst2))
                                                   (M:RootFound (rv 'i) (rv 'hs2)))))
                                     (if has-regime?
                                         (M:If (V:Op 'signal.gt (list (rv 'x2) (rv 'e_x))) recompute fallback)
                                         recompute)))
                             ;; 'none: no crossing this substep --
                             ;; accept it and either finish (if nothing
                             ;; is left owed) or continue with the rest
                             ;; of the queued work.
                             (cons 'none
                                   (M:If (V:Op 'hs-empty? (list (rv 'hs2)))
                                         (M:Trans 'before
                                                  (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                       (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst2))
                                                  (M:RootBefore))
                                         (M:Trans 'step
                                                  (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                       (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst2))
                                                  (M:RootStep (rv 'hs2)))))
                             )))))))))))
         ;; -- found: apply the model's response to the located
         ;; threshold, and update the controller's event-timing
         ;; estimate from how the threshold values just changed.
         (found-phase
          (M:Phase 'found
            (M:MatchRoot 'found (list 'i 'hs)
              (M:Act (if has-regime? (list 'y2 'd2 'r2) (list 'y2)) 'apply-response
                     (append (list (rv 'i) (rv 'x) (rv 'y) (rv 'e)) (dr-args (rv 'd) (rv 'r))
                             (list (rv 'ext) (rv 'extev) (rv 'yrsp)))
                (M:Act (list 'cst2) 'controller-update-event (list (rv 'cst) (rv 'enext) (rv 'e))
                  (M:Trans 'after
                           (fld (rv 'x) (rv 'cx) (rv 'y2) (rv 'e)
                                (if has-regime? (rv 'd2) (rv 'd)) (if has-regime? (rv 'r2) (rv 'r))
                                (rv 'ext) (rv 'extev) (rv 'y) (rv 'ynext) (rv 'enext) (rv 'cst2))
                           (M:RootAfter (rv 'i) (rv 'hs))))))))
         ;; -- after: take a fixed, tiny probe step (half a floating-
         ;; point epsilon) just past the located crossing, then
         ;; re-classify, excluding that crossing's own index, so a
         ;; response landing exactly on the threshold does not
         ;; immediately retrigger it and a second, coincident crossing
         ;; is still caught.
         (after-phase
          (M:Phase 'after
            (M:MatchRoot 'after (list 'ei 'hs)
              (M:Let (list (B:Val 'hev (V:Op 'signal.mul (list (V:C 0.5) (rv 'float-eps)))))
                (M:Act (list 'x2 'cx2) 'csum (list (rv 'x) (rv 'cx) (rv 'hev))
                  (M:Act (list 'y2 'discard1 'discard2 'w) 'adapt-step!
                         (append (dr-args (rv 'd) (rv 'r))
                                 (list (rv 'ext) (rv 'extev) (rv 'hev) (rv 'x) (rv 'y) (rv 'ynext) (rv 'cst)))
                    ;; The probe step is fixed and already so small
                    ;; that the condition is evaluated directly at its
                    ;; endpoint, unlike `step`, which interpolates to
                    ;; stay consistent with a trial step size the
                    ;; adaptive controller may have adjusted.
                    (M:Act (list 'e2) 'eval-condition
                           (append (list (rv 'x2) (rv 'y2) (rv 'e)) (dr-args (rv 'd) (rv 'r))
                                   (list (rv 'ext) (rv 'extev) (rv 'enext)))
                      (M:Act (list 'tag 'i 'e_x 'e_cx 'e_theta 'e_y) 'detect-events
                             (append (list (rv 'hev) (rv 'w) (rv 'x) (rv 'cx) (rv 'y) (rv 'e)
                                           (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'ext) (rv 'extev))
                                     (dr-args (rv 'd) (rv 'r))
                                     (list (rv 'enext) (V:Op 'some (list (rv 'ei)))))
                        (M:Case 'tag
                          (list
                           ;; 'none: nothing else at this point --
                           ;; finish, or continue with any work still
                           ;; queued from before the crossing.
                           (cons 'none
                                 (M:If (V:Op 'hs-empty? (list (rv 'hs)))
                                       (M:Trans 'before
                                                (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                     (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                (M:RootBefore))
                                       (M:Trans 'step
                                                (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                     (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                (M:RootStep (V:Op 'subtract-h (list (rv 'hev) (rv 'hs)))))))
                           ;; 'near: a second threshold is coincident
                           ;; with the one just handled -- dispatch to
                           ;; it too, mirroring step's 'near arm.
                           (cons 'near
                                 (M:Trans 'found
                                          (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                               (rv 'ext) (rv 'extev)
                                               (if has-regime? (rv 'y) (rv 'ynext))
                                               (rv 'yrsp) (rv 'e) (rv 'cst))
                                          (M:RootFound (rv 'i) (V:Op 'subtract-h (list (rv 'hev) (rv 'hs))))))
                           ;; 'far: another threshold is crossed right
                           ;; at the end of the probe step; if nothing
                           ;; is left owed, the regime variant treats
                           ;; this as finished instead of dispatching
                           ;; to it.
                           (cons 'far
                                 (M:If (V:Op 'hs-empty? (list (rv 'hs)))
                                       (M:Trans (if has-regime? 'before 'found)
                                                (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                     (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                (if has-regime? (M:RootBefore) (M:RootFound (rv 'i) (V:C 'nil))))
                                       (M:Trans 'found
                                                (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                     (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                (M:RootFound (rv 'i) (V:Op 'subtract-h (list (rv 'hev) (rv 'hs)))))))
                           ;; 'mid: same located-crossing handling as
                           ;; step's 'mid arm, relative to the probe
                           ;; step.
                           (cons 'mid
                                 (let ((recompute-tail
                                        (mid-recompute (rv 'hev) (rv 'i) (rv 'e_x) (rv 'e_cx) (rv 'e_theta) (rv 'e_y)
                                          (lambda (xv cxv yv ev hv)
                                            (M:If (V:Op 'hs-empty? (list (rv 'hs)))
                                                  (M:Trans 'found
                                                           (fld xv cxv yv ev (rv 'd) (rv 'r)
                                                                (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                           (M:RootFound (rv 'i) (V:C 'nil)))
                                                  (M:Trans 'found
                                                           (fld xv cxv yv ev (rv 'd) (rv 'r)
                                                                (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                           (M:RootFound (rv 'i) (V:Op 'subtract-h (list hv (rv 'hs)))))))))
                                       (fallback
                                        (M:If (V:Op 'hs-empty? (list (rv 'hs)))
                                              (M:Trans 'found
                                                       (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                            (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                       (M:RootFound (rv 'i) (V:C 'nil)))
                                              (M:Trans 'found
                                                       (fld (rv 'x2) (rv 'cx2) (rv 'y2) (rv 'e2) (rv 'd) (rv 'r)
                                                            (rv 'ext) (rv 'extev) (rv 'y) (rv 'yrsp) (rv 'e) (rv 'cst))
                                                       (M:RootFound (rv 'i) (V:Op 'subtract-h (list (rv 'hev) (rv 'hs))))))))
                                   (if has-regime?
                                       (M:If (V:Op 'signal.gt (list (rv 'x2) (rv 'e_x))) recompute-tail fallback)
                                       recompute-tail)))
                           )))))))))))
    (M:Machine 'phase-cycle has-regime? fields
               (list before-phase step-phase found-phase after-phase)
               'before)))

;; ============================================================
;; machine->SML and helpers print a `machine` as SML source text, as a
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
;; combined pattern (tag and list-cons together); the machine IR keeps
;; these as two separate nodes (M:MatchRoot, then a separate hs-pop
;; M:Act), so this printer emits two nested `case` expressions instead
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

;; Renders a `value` as an SML document. Handles the machine IR's
;; substep-stack/controller/option operations directly (hs-push,
;; hs-singleton, hs-empty?, subtract-h, resthr, controller_*
;; accessors, some, V:C 'none), since value->ML has no real SML syntax
;; for them; everything else delegates to value->ML via frags->doc.
;;
;; Returns a wl-pprint document.
(define (value->SML v)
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

;; Renders an mroot as an SML expression, e.g. `RootFound (i, hs)`.
(define (mroot->SML r)
  (cases mroot r
    (M:RootBefore () (wl:text "RootBefore"))
    (M:RootFound (i hs) (wl:dcat (wl:text "RootFound ") (sml-args (list (value->SML i) (value->SML hs)))))
    (M:RootAfter (i hs) (wl:dcat (wl:text "RootAfter ") (sml-args (list (value->SML i) (value->SML hs)))))
    ;; Always parenthesized: a compound argument (e.g. subtract_h
    ;; (...)) would otherwise mis-parse as curried application in SML.
    ;; Harmless for the bare-variable case.
    (M:RootStep  (hs)   (wl:dcat (wl:text "RootStep ") (wl:parens (value->SML hs))))))

;; Converts a phase-output symbol into its SML name. A name starting
;; with "discard" (an unread M:Act output) becomes the wildcard `_`.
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

;; Converts an mroot tag into its SML constructor name.
(define (root-tag->SML tag)
  (wl:text (case tag
             ((before) "RootBefore")
             ((step) "RootStep")
             ((found) "RootFound")
             ((after) "RootAfter"))))

;; Renders one of M:Act's ordinary primitives -- everything except
;; detect-events, hs-pop, and copy, which mact->SML renders directly.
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
    (else (error "machine->SML: unknown primitive" prim))))

;; Renders one SML `val name = value` binding, no trailing newline --
;; callers join bindings with wl:hardline themselves.
(define (binding->SML-doc b)
  (cases binding b
    (B:Val (name v) (wl:dcat (wl:text "val ") (wl:text (symbol->string (name/ML name))) (wl:text " = ") (value->SML v)))))

;; Joins a list of documents, one per line.
(define (join-hardline docs)
  (wl:fold1 (lambda (a b) (wl:dcat a wl:hardline b)) docs))

;; An SML `let ... in ... end` block, bindings and body each on their
;; own line, indented four spaces under `let`/`in`.
(define (sml-let bindings-doc body-doc)
  (wl:dcat (wl:text "let") (wl:nest 4 (wl:dcat wl:hardline bindings-doc))
           wl:hardline (wl:text "in") (wl:nest 4 (wl:dcat wl:hardline body-doc))
           wl:hardline (wl:text "end")))

;; Renders one phase body (an mstep tree) as an SML expression.
;;
;; Arguments:
;;   state-ctor -- the SML state constructor name (e.g. "ContState").
;;   value-fields -- the machine's field list with `root` removed;
;;     orders an M:Trans's output tuple.
;;   has-regime?, posfun-name, negfun-name, dposfun-name, regfun-name --
;;     threaded through to prim->SML.
(define (mstep->SML s state-ctor value-fields has-regime? posfun-name negfun-name dposfun-name regfun-name)
  (define (rec s2) (mstep->SML s2 state-ctor value-fields has-regime? posfun-name negfun-name dposfun-name regfun-name))
  (cases mstep s
    (M:Let (bnds rest)
      (sml-let (join-hardline (map binding->SML-doc bnds)) (rec rest)))
    (M:Act (outs prim args rest)
      (mact->SML outs prim args rest rec has-regime? posfun-name negfun-name dposfun-name regfun-name))
    (M:MatchRoot (tag outs rest)
      (wl:dcat (wl:text "(case root of")
               (wl:nest 4 (wl:dcat wl:hardline (root-tag->SML tag) wl:space (sml-args (map out-name->SML outs))
                                    (wl:text " => ") (rec rest)))
               wl:hardline (wl:text " | _ => raise Fail \"integral: invalid root for phase ")
               (wl:text (symbol->string tag)) (wl:text "\")")))
    (M:If (test ift iff)
      (wl:group
        (wl:dcat (wl:text "(if ") (wl:parens (value->SML test))
                 (wl:nest 4 (wl:dcat wl:break1 (wl:text "then ") (rec ift)))
                 (wl:nest 4 (wl:dcat wl:break1 (wl:text "else ") (rec iff)))
                 (wl:text ")"))))
    (M:Case (subject arms)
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
    (M:Trans (phase fields-alist root)
      (let ((field-docs (map (lambda (fname) (value->SML (cdr (assq fname fields-alist)))) value-fields)))
        (wl:dcat (wl:text state-ctor) wl:space
                 (sml-args (if root (append field-docs (list (mroot->SML root))) field-docs)))))
    ))

;; Renders one M:Act node's primitive call. detect-events, hs-pop, and
;; copy each have their own SML shape; everything else falls back to
;; prim->SML's plain `val` binding.
(define (mact->SML outs prim args rest rec has-regime? posfun-name negfun-name dposfun-name regfun-name)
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

;; Renders a detect-events M:Act together with the M:Case that must
;; follow it, as one `case frootval (...) of ...` expression -- the
;; runtime's root-value function returns an option whose payload is
;; bound inside each SML case pattern, not by a separate val binding.
(define (detect-events->SML args rest rec)
  (cases mstep rest
    (M:Case (subject arms)
      (wl:dcat (wl:text "(case frootval ") (sml-args (map value->SML args)) (wl:text " of")
               (wl:nest 4
                 (wl:dcat wl:hardline
                          (wl:text "SOME (Near i,e_x,e_cx,e_theta,e_y) => ") (rec (cdr (assq 'near arms))) wl:hardline
                          (wl:text " | SOME (Far i,e_x,e_cx,e_theta,e_y) => ") (rec (cdr (assq 'far arms))) wl:hardline
                          (wl:text " | SOME (Mid i,e_x,e_cx,e_theta,e_y) => ") (rec (cdr (assq 'mid arms))) wl:hardline
                          (wl:text " | NONE => ") (rec (cdr (assq 'none arms)))))
               (wl:text ")")))
    (else (error "machine->SML: detect-events must be followed by M:Case"))))

;; Renders one machine's clause head and body, no trailing catch-all.
;; `fname`/`first?` (rather than a fixed "<name>_integral"/"fun ")
;; let machine->SML-combined merge several machines' clauses into one
;; SML function, one clause per topology/regime combination.
(define (machine->SML-clause m #!key
                              (fname "integral")
                              (first? #t)
                              (posfun-name "fpos")
                              (negfun-name "fneg")
                              (dposfun-name "fdiscrete")
                              (regfun-name "fregime"))
  (cases machine m
    (M:Machine (topology has-regime? fields phases init-phase)
      (let* ((value-fields (filter (lambda (f) (not (eq? f 'root))) fields))
             (state-ctor (case topology
                           ((flat-step) "ContState")
                           ((phase-cycle) (if has-regime? "RegimeState" "EventState"))))
             (find-phase (lambda (nm)
                           (car (filter (lambda (ph) (cases mphase ph (M:Phase (n b) (eq? n nm))))
                                        phases))))
             (phase-body (lambda (ph) (cases mphase ph (M:Phase (n b) b))))
             (mstep->SML1 (lambda (s)
                            (mstep->SML s state-ctor value-fields has-regime?
                                        posfun-name negfun-name dposfun-name regfun-name))))
        (case topology
          ((flat-step) (flat-step->SML-clause fname first? state-ctor value-fields
                                               (phase-body (find-phase 'run)) mstep->SML1))
          ((phase-cycle)
           (phase-cycle->SML-clause fname first? state-ctor value-fields has-regime?
                              (phase-body (find-phase 'before))
                              (phase-body (find-phase 'step))
                              (phase-body (find-phase 'found))
                              (phase-body (find-phase 'after))
                              mstep->SML1)))))))

;; Renders one machine as a self-contained SML function,
;; "<name>_integral", with its own catch-all arm.
;;
;; Returns a wl-pprint document; render it with wl:pretty.
(define (machine->SML m #!key
                       (name "model")
                       (posfun-name "fpos")
                       (negfun-name "fneg")
                       (dposfun-name "fdiscrete")
                       (regfun-name "fregime"))
  (let ((fname (string-append name "_integral")))
    (wl:dcat
     (machine->SML-clause m fname: fname first?: #t
                           posfun-name: posfun-name negfun-name: negfun-name
                           dposfun-name: dposfun-name regfun-name: regfun-name)
     wl:hardline
     (wl:text "  | ") (wl:text fname) (wl:text " _ = raise Fail \"integral: unsupported stepper configuration\""))))

;; Renders several machines' clauses as one shared SML function (all
;; using `fname`, default "integral"), in order, with one catch-all.
(define (machine->SML-combined machines #!key
                                (fname "integral")
                                (posfun-name "fpos")
                                (negfun-name "fneg")
                                (dposfun-name "fdiscrete")
                                (regfun-name "fregime"))
  (wl:dcat
   (join-hardline
    (map (lambda (m first?)
           (machine->SML-clause m fname: fname first?: first?
                                 posfun-name: posfun-name negfun-name: negfun-name
                                 dposfun-name: dposfun-name regfun-name: regfun-name))
         machines
         (cons #t (map (lambda (x) #f) (cdr machines)))))
   wl:hardline
   (wl:text "  | ") (wl:text fname) (wl:text " _ = raise Fail \"integral: unsupported stepper configuration\"")))

;; Renders a flat-step machine's clause. The parameter pattern matches
;; the linked runtime's real calling convention (`ContStepper stepper,
;; finterp, NONE, fpos, fneg, NONE, NONE`), not a bare `stepper`, so
;; the result is a drop-in replacement for it.
;;
;; Arguments:
;;   first? -- true for `fun <fname> (...)`, false for ` | <fname>
;;     (...)` with no catch-all of its own (the caller adds one).
(define (flat-step->SML-clause fname first? state-ctor value-fields run-body mstep->SML1)
  (wl:dcat
   (wl:text (if first? "fun " "  | ")) (wl:text fname)
   (wl:text " (ContStepper stepper, finterp, NONE, fpos, fneg, NONE, NONE) =")
   (wl:nest 2
     (wl:dcat wl:hardline
              (wl:text "let val fstepper = adaptive_stepper stepper") wl:hardline
              (wl:text "in fn (") (wl:text state-ctor) wl:space
              (sml-args (map (lambda (f) (wl:text (symbol->string f))) value-fields)) (wl:text ") =>")
              (wl:nest 4 (wl:dcat wl:hardline (mstep->SML1 run-body)))
              wl:hardline
              (wl:text "  | _ => raise Fail \"integral: invalid continuous state\"") wl:hardline
              (wl:text "end")))))

;; Renders one phase-cycle arm (step, found, or after), whose body
;; starts with M:MatchRoot -- handled here, not through mstep->SML's
;; own case, so the surrounding case-of-root stays one `case`
;; expression instead of nesting a second one.
(define (match-root-arm->SML body mstep->SML1)
  (cases mstep body
    (M:MatchRoot (tag outs rest)
      (wl:dcat (wl:text " | ") (root-tag->SML tag) wl:space (sml-args (map out-name->SML outs))
               (wl:text " => ") (mstep->SML1 rest)))
    (else (error "machine->SML: expected phase body to start with M:MatchRoot"))))

;; Renders a phase-cycle machine's clause. The parameter pattern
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
                           before-body step-body found-body after-body mstep->SML1)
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
                  (wl:text "     RootBefore => ") (mstep->SML1 before-body) wl:hardline
                  (match-root-arm->SML step-body mstep->SML1) wl:hardline
                  (match-root-arm->SML found-body mstep->SML1) wl:hardline
                  (match-root-arm->SML after-body mstep->SML1) wl:hardline
                  (wl:text ")")))
       wl:hardline
       (wl:text "    | integral' _ = raise Fail \"integral: invalid state\"") wl:hardline
       (wl:text "in integral' end")))))

;; ============================================================
;; machine->Crunch (Phase 3): a sibling printer over the same,
;; already-trusted mroot/mstep/machine IR, targeting CRUNCH-compilable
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

;; Renders a `value` denoting the machine IR's substep-stack, controller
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
(define (value->Crunch2 v hsptr tyenv)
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

;; Converts an mroot tag symbol into its CRUNCH root-tag enum reference
;; (a plain integer at compile time -- see the module note on enum
;; values above).
(define (root-tag->Crunch tag)
  `(root-tag ,tag))

;; Renders an mroot as a CRUNCH statement writing it into the
;; persistent (root_meta, root_hs) pair: always sets the tag; sets `i`
;; for RootFound/RootAfter; sets the stack's top-of-stack count for
;; RootStep/RootFound/RootAfter via value->Crunch2's hs-shaped
;; expressions, which write into root_hs as needed. RootBefore's `i`/
;; hs_top are left unset -- meaningless in that phase and always
;; overwritten before they would next be read.
;;
;; Arguments:
;;   r -- the mroot to render.
;;   root-meta, root-hs -- CRUNCH sexprs for the persistent root
;;     arrays.
;;   tyenv -- as in value->Crunch.
(define (mroot->Crunch r root-meta root-hs tyenv)
  (define (v2c v) (value->Crunch2 v root-hs tyenv))
  (cases mroot r
    (M:RootBefore ()
      `(set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'before))))
    (M:RootStep (hs)
      `(begin
         (set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'step)))
         (set_double ,root-meta 2 (inexact ,(v2c hs)))))
    (M:RootFound (i hs)
      `(begin
         (set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'found)))
         (set_double ,root-meta 1 (inexact ,(v2c i)))
         (set_double ,root-meta 2 (inexact ,(v2c hs)))))
    (M:RootAfter (i hs)
      `(begin
         (set_double ,root-meta 0 (inexact ,(root-tag->Crunch 'after)))
         (set_double ,root-meta 1 (inexact ,(v2c i)))
         (set_double ,root-meta 2 (inexact ,(v2c hs)))))))

;; ============================================================
;; mstep->Crunch / mact->Crunch / mtrans->Crunch (Phase 3, Chunk 5): the
;; general per-phase-body walker, printing an mstep tree as a CRUNCH
;; statement -- the sibling to mstep->SML. This chunk implements it
;; fully only for `flat-step` (M:MatchRoot/M:Case, needed only by
;; `phase-cycle`, raise a clear "not yet" error; Chunk 6 fills them in).
;;
;; mstep->SML builds a fresh, fully-formed state value at each M:Trans,
;; relying on SML's array/tuple reference semantics for a cheap
;; "swap" (dynamics.sml's own y/ynext role exchange is just re-labeling
;; which array reference sits in which named slot of a new tuple, no
;; data movement). CRUNCH has neither address-of-locals nor a cheap way
;; to swap which buffer a parameter name refers to across a call
;; boundary (see machine.scm's Chunk 4 section header and
;; hybrid-machine-ir-plan.md's "real blocker"), so every state field is
;; instead a FIXED, persistent buffer or cell, passed as a parameter to
;; the generated stepping function, that never changes identity across
;; calls. An M:Trans's "new value" for a field is realized one of two
;; ways:
;;
;;   - already in place: the primitive that produced it (crk_csum_xc,
;;     the per-model adapt-step! shim) wrote directly into the field's
;;     own persistent storage (x/cx's shared cell array, cst) -- no
;;     further action needed at the M:Trans itself.
;;   - copied in: for a whole-buffer field (y; from Chunk 6 on, also
;;     e), the M:Trans emits an explicit crk_copy_n into the field's
;;     own fixed buffer. This is strictly more work than dynamics.sml's
;;     zero-cost reference swap (one redundant O(n) copy per step,
;;     immaterial next to the RK stepper's own cost) but requires no
;;     new CRUNCH primitive.
;;   - never needed: a "recycle" field (ynext; from Chunk 6 on, also
;;     yrsp/enext) is, per this file's own module header, never read
;;     for its old contents -- only overwritten by the next primitive
;;     call that targets it -- so it needs no M:Trans action at all,
;;     regardless of what value the mstep tree nominally assigns it.
;;
;; `field-env`, threaded through every function below, is a per-machine
;; alist built by the specific entry point (flat-step->Crunch below;
;; phase-cycle's own is Chunk 6), mapping each state-field symbol to
;; '(skip) or '(buffer PTR-VAR N) -- the same division of labor as
;; mstep->SML's `state-ctor`/`value-fields` parameters.
;;
;; A phase body's `x`/`cx` field references are handled differently
;; still: since they live in one shared 2-element cell (`xc`) that a
;; primitive call mutates in place partway through the body, a plain
;; live re-read after that point would see the *new* value where the
;; mstep tree's own "phase-entry snapshot" semantics (this file's
;; header comment: "a value ... is evaluated against the environment at
;; phase-body entry") requires the old one. flat-step->Crunch resolves
;; this the same way CRUNCH resolves any other shadowing: it wraps the
;; whole body in an outer `(let* ((x ...) (cx ...)) ...)` capturing
;; their phase-entry values as ordinary immutable locals named exactly
;; `x`/`cx` -- every later `(V:Var 'x)`/`(V:Var 'cx)` reference lowers,
;; via the ordinary name/Crunch path, to these same shadowing locals,
;; with no extra bookkeeping required in value->Crunch2 itself.
;; ============================================================

;; Renders one M:Trans's field list as a CRUNCH statement: a (buffer
;; PTR-VAR N)-role field copies its new value (always a bare buffer
;; reference) into PTR-VAR; a (skip)-role field needs no action (see
;; this section's header comment for why).
;;
;; Arguments:
;;   fields-alist -- the M:Trans's field/value pairs.
;;   field-env -- as described in this section's header comment.
(define (mtrans->Crunch fields-alist field-env)
  `(begin
     ,@(filter-map
        (lambda (entry)
          (let* ((fname (car entry))
                 (role (cdr (or (assq fname field-env)
                                (error "mtrans->Crunch: field has no role in field-env" fname)))))
            (case (car role)
              ((skip) #f)
              ((buffer)
               (let ((ptr-var (cadr role)) (n (caddr role)))
                 `(crk_copy_n ,ptr-var ,(value->Crunch2 (cdr entry) #f '()) ,n)))
              (else (error "mtrans->Crunch: unknown field role" role)))))
        fields-alist)))

;; Renders one M:Act node. `csum` and `adapt-step!` (the only two
;; primitives `flat-step` uses) get bespoke handling, since their
;; outputs are aliases into already-persistent storage rather than
;; fresh bindings (see this section's header comment); every other
;; primitive is Chunk 6+ scope.
;;
;; Arguments:
;;   outs, prim, args, rest -- as in the M:Act node.
;;   rec -- the enclosing mstep->Crunch recursion, to call on `rest`.
;;   field-env -- as in mtrans->Crunch.
;;   clos -- the CRUNCH sexpr for the model's closure-array parameter.
;;   xc -- the CRUNCH sexpr for the persistent (x, cx) cell array.
;;   shim-adapt-step -- the CRUNCH identifier bound (via c-external) to
;;     this model's `<name>_adapt_step` shim (crunch-shim.scm, Chunk 3).
;;   abstol, reltol, maxstep -- CRUNCH sexprs (parameters of the
;;     generated stepping function) threaded straight through to the
;;     shim call, per the "runtime parameters" design decision.
(define (mact->Crunch outs prim args rest rec field-env clos xc shim-adapt-step abstol reltol maxstep)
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
     ;; outs: (y2 h2 cst2 w). h2 (adapt-step!'s "step size actually
     ;; used") is never bound -- confirmed dead in every existing phase
     ;; body (see this file's Constructors-section primitive glossary).
     (let ((h-expr (v2c (list-ref args 2)))
           (x-expr (v2c (list-ref args 3)))
           (y-expr (v2c (list-ref args 4)))
           (ynext-expr (v2c (list-ref args 5)))
           (cst-expr (v2c (list-ref args 6))))
       `(let* ((,(name/Crunch (list-ref outs 3))
                (,shim-adapt-step ,clos ,h-expr ,x-expr ,y-expr ,ynext-expr ,cst-expr ,abstol ,reltol ,maxstep))
               (,(name/Crunch (car outs)) ,ynext-expr)
               (,(name/Crunch (caddr outs)) ,cst-expr))
          ,(rec rest))))
    (else (error "mact->Crunch: primitive not yet implemented (Chunk 6+)" prim))))

;; Renders one mstep tree as a CRUNCH statement. See this section's
;; header comment for field-env/clos/xc/shim-adapt-step/abstol/reltol/
;; maxstep. M:MatchRoot/M:Case (phase-cycle only) and an M:Trans
;; carrying a root payload are Chunk 6 scope; a `flat-step` body never
;; reaches them.
(define (mstep->Crunch s field-env clos xc shim-adapt-step abstol reltol maxstep)
  (define (rec s2) (mstep->Crunch s2 field-env clos xc shim-adapt-step abstol reltol maxstep))
  (cases mstep s
    (M:Let (bnds rest)
      `(let* ,(map (lambda (b) (cases binding b
                                 (B:Val (name v) (list (name/Crunch name) (value->Crunch2 v #f '())))))
                   bnds)
         ,(rec rest)))
    (M:Act (outs prim args rest)
      (mact->Crunch outs prim args rest rec field-env clos xc shim-adapt-step abstol reltol maxstep))
    (M:MatchRoot (tag outs rest) (error "mstep->Crunch: M:MatchRoot not yet implemented (Chunk 6)" tag))
    (M:If (test ift iff) `(if ,(value->Crunch2 test #f '()) ,(rec ift) ,(rec iff)))
    (M:Case (subject arms) (error "mstep->Crunch: M:Case not yet implemented (Chunk 6)" subject))
    (M:Trans (phase fields root)
      (if root (error "mstep->Crunch: M:Trans with a root payload not yet implemented (Chunk 6)" root))
      (mtrans->Crunch fields field-env))))

;; Prints a flat-step machine's stepping function as a CRUNCH function
;; definition plus its `:` type declaration -- the CRUNCH counterpart
;; to flat-step->SML-clause, mutating fixed persistent buffers/cells in
;; place rather than building a fresh state value (see this section's
;; header comment). The generated function is named "<name>_step".
;;
;; Arguments:
;;   name -- the model name.
;;   m -- a flat-step machine (make-flat-step-machine's result).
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
;; persistent 4-element controller-state array (Chunk 1/3's encoding).
(define (flat-step->Crunch name m n shim-adapt-step)
  (cases machine m
    (M:Machine (topology has-regime? fields phases init-phase)
      (if (not (eq? topology 'flat-step))
          (error "flat-step->Crunch: expected a flat-step machine" topology))
      (let* ((run-body (cases mphase (car phases) (M:Phase (nm b) b)))
             (fname (string-append (symbol->string (name/Crunch name)) "_step"))
             (field-env `((x skip) (cx skip) (ext skip) (extev skip) (cst skip)
                          (ynext skip) (y buffer y ,n)))
             (body
              `(let* ((x (pointer-index-ref xc 0))
                      (cx (pointer-index-ref xc 1)))
                 ,(mstep->Crunch run-body field-env 'clos 'xc shim-adapt-step 'abstol 'reltol 'maxstep))))
        (values
         `(: (,(string->symbol fname)
              (pointer (pointer void)) (pointer float) (pointer float) (pointer float) (pointer float)
              float float float)
             void)
         `(define (,(string->symbol fname) clos xc y ynext cst abstol reltol maxstep)
            ,body))))))

;; ============================================================
;; codegen-ODE/MachineSML: entry point printing a model's
;; hybrid-dynamics driver as SML, analogous to codegen-ODE/ML and
;; codegen-ODE/C. Calls codegen-ODE, selects a flat-step or
;; phase-cycle machine depending on whether the model has conditions
;; or regimes, and prints it with machine->SML.
;; ============================================================

;; True if v is the constant NONE.
(define (value-none? v)
  (and (value? v) (cases value v (V:C (c) (eq? c 'NONE)) (else #f))))

;; Prints a model's `<name>_integral` function as SML.
(define (codegen-ODE/MachineSML name sim #!key (out (current-output-port)) (libs '()))
  (let* ((sysdefs (codegen-ODE sim libs: libs))
         (cond-n (alist-ref 'cond-n sysdefs))
         (regime-n (alist-ref 'regime-n sysdefs))
         (has-conds? (and cond-n (> cond-n 0)))
         (has-regimes? (and regime-n (> regime-n 0))))
    (if (and has-regimes? (value-none? (alist-ref 'regfun sysdefs)))
        (error "codegen-ODE/MachineSML: has-regimes? is true but regfun is missing" name))
    (let ((m (cond (has-regimes? (make-phase-cycle-machine has-regime?: #t))
                   (has-conds?   (make-phase-cycle-machine has-regime?: #f))
                   (else         (make-flat-step-machine)))))
      (wl:pretty 1.0 80 out (machine->SML m name: (->string name))))))
