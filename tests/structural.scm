;;;; tests/structural.scm
;;;;
;;;; Structural tests of the step-scheduler IR and its SML printer, and of
;;;; the CRUNCH helpers used by the kernel printer.  Included from run.scm, where assert
;;;; reports through the test egg.

;; ------------------------------------------------------------
;; The step-scheduler IR: construction, field threading, and landmarks of
;; the SML text printed from it (text only; nothing is compiled).
;; ------------------------------------------------------------

(define (sched-fields m)
  (cases step-scheduler m (S:Scheduler (t h f p i) f)))

(define (sched-phases-list m)
  (cases step-scheduler m (S:Scheduler (t h f p i) p)))

(define (find-sched-phase m name)
  (car (filter (lambda (ph) (cases step-schedule-phase ph (S:Phase (n b) (eq? n name))))
               (sched-phases-list m))))

(define (sched-phase-body ph)
  (cases step-schedule-phase ph (S:Phase (n b) b)))

(define (contains-substring? s sub)
  (let ((slen (string-length s)) (sublen (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i sublen) slen) #f)
            ((string=? (substring s i (+ i sublen)) sub) #t)
            (else (loop (+ i 1)))))))

;; -- test 1: construction smoke tests
(let ((flat (make-flat-step-scheduler))
      (evt  (make-phase-cycle-scheduler has-regime?: #f))
      (reg  (make-phase-cycle-scheduler has-regime?: #t)))
  (assert (step-scheduler? flat))
  (assert (= (length (sched-phases-list flat)) 1))
  (assert (equal? (sched-fields flat) '(x cx y ext extev ynext cst)))
  (assert (step-scheduler? evt))
  (assert (= (length (sched-phases-list evt)) 4))
  (assert (equal? (sched-fields evt) '(x cx y e ext extev ynext yrsp enext cst root)))
  (assert (step-scheduler? reg))
  (assert (= (length (sched-phases-list reg)) 4))
  (assert (equal? (sched-fields reg) '(x cx y e d r ext extev ynext yrsp enext cst root)))
  #t)

;; -- test 2: has-regime? threading
(let ((evt  (make-phase-cycle-scheduler has-regime?: #f))
      (reg  (make-phase-cycle-scheduler has-regime?: #t)))
  (define (found-apply-response-outs m)
    (cases step-schedule-stmt (sched-phase-body (find-sched-phase m 'found))
      (S:MatchRoot (tag outs rest)
        (cases step-schedule-stmt rest
          (S:Act (outs2 prim args rest2) outs2)
          (else (error "expected S:Act"))))
      (else (error "expected S:MatchRoot"))))
  (assert (= (length (found-apply-response-outs evt)) 1))
  (assert (= (length (found-apply-response-outs reg)) 3))
  #t)

;; -- test 3: structural fidelity (the crux)
(let ((reg (make-phase-cycle-scheduler has-regime?: #t))
      (evt (make-phase-cycle-scheduler has-regime?: #f)))
  (define (walk-to-case s)
    (cases step-schedule-stmt s
      (S:Act (outs prim args rest) (walk-to-case rest))
      (S:Case (subject arms) arms)
      (else (error "unexpected node walking to S:Case"))))
  (cases step-schedule-stmt (sched-phase-body (find-sched-phase reg 'step))
    (S:MatchRoot (tag outs rest)
      (assert (eq? tag 'step))
      (let ((arms (walk-to-case rest)))
        (assert (= (length arms) 4))
        (assert (equal? (map car arms) '(near far mid none)))
        (cases step-schedule-stmt (cdr (assq 'near arms))
          (S:Trans (phase flds root)
            (assert (equal? (cdr (assq 'enext flds)) (SV:Var 'e)))
            (assert (equal? (cdr (assq 'e flds)) (SV:Var 'e2))))
          (else (error "expected S:Trans in near arm")))
        (cases step-schedule-stmt (cdr (assq 'mid arms))
          (S:If (test ift iff) (assert #t))
          (else (error "expected S:If in regime mid arm")))))
    (else (error "expected S:MatchRoot at top of regime step phase")))
  (cases step-schedule-stmt (sched-phase-body (find-sched-phase evt 'step))
    (S:MatchRoot (tag outs rest)
      (let ((arms (walk-to-case rest)))
        (cases step-schedule-stmt (cdr (assq 'mid arms))
          (S:If (test ift iff) (error "event mid arm should not be S:If"))
          (S:Let (bnds rest2) (assert #t))
          (else (error "unexpected shape for event mid arm")))))
    (else (error "expected S:MatchRoot at top of event step phase")))
  #t)

;; -- test 4: step-scheduler->SML fragment tests
(define (scheduler-sml-string name model)
  (let* ((elab (elaborate model))
         (sim (simcreate elab))
         (out (open-output-string)))
    (codegen-ODE/StepSchedulerSML name sim out: out)
    (get-output-string out)))

(let* ((vdp-text (scheduler-sml-string 'vdp vdp))
       (iaf-text (scheduler-sml-string 'iaf iaf))
       (iafrefr-text (scheduler-sml-string 'iafrefr iafrefr)))
  (assert (contains-substring? vdp-text "ContState"))
  (assert (not (contains-substring? vdp-text "RootFound")))
  (assert (not (contains-substring? vdp-text "RootStep")))
  (assert (contains-substring? iaf-text "EventState"))
  (assert (contains-substring? iaf-text "RootBefore"))
  (assert (contains-substring? iaf-text "RootStep"))
  (assert (contains-substring? iaf-text "RootFound"))
  (assert (contains-substring? iaf-text "RootAfter"))
  (assert (contains-substring? iafrefr-text "RegimeState"))
  (assert (contains-substring? iafrefr-text "evresponse_regime"))
  (assert (contains-substring? iaf-text "RootFound (i, (hu::hs2))"))
  (assert (contains-substring? iaf-text "val (x2, cx2) = csum (x, cx, hu)"))
  #t)

;; -- test 5: value-none? correctness (backs codegen-ODE/StepSchedulerSML's
;; regfun defensive guard) plus a negative control -- codegen-ODE/
;; SchedulerSML must not raise for any of the three real shapes.
(let ()
  (assert (value-none? (V:C 'NONE)))
  (assert (not (value-none? (V:Op 'SOME (list (V:C 1))))))
  (assert (not (value-none? (V:Var 'x))))
  (scheduler-sml-string 'vdp vdp)
  (scheduler-sml-string 'iaf iaf)
  (scheduler-sml-string 'iafrefr iafrefr)
  #t)


;; ------------------------------------------------------------
;; CRUNCH helpers shared by the kernel printer
;; ------------------------------------------------------------

;; name/Crunch never emits a hyphen or any other character a C/CRUNCH
;; identifier can't carry safely
(let ()
  (assert (eq? (name/Crunch 'foo-bar) 'foo_bar))
  (assert (eq? (name/Crunch 'plain) 'plain))
  (assert (eq? (name/Crunch 'a.b?c) 'a_b_c))
  #t)

;; mathop->crunch maps signal.gt to >, and defines heaviside and cube
(let ()
  (assert (equal? (mathop->crunch 'signal.gt) '(native >)))
  (assert (equal? ((cadr (mathop->crunch 'signal.heaviside)) 'x) '(if (< x 0.0) 0.0 1.0)))
  (assert (equal? ((cadr (mathop->crunch 'signal.cube)) 'x) '(* x (* x x))))
  #t)

;; codegen-ODE/Kernels rejects 'random, which the kernel ABI does not cover
(let ()
  (assert (condition-case
           (begin (codegen-ODE/Kernels 'vdp (simcreate (elaborate vdp)) libs: '(random))
                  #f)
           (exn () #t)))
  #t)
