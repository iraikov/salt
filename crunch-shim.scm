;;;; crunch-shim.scm -- generates the small, per-model, plain C shim
;;;; that step-scheduler->Crunch's adapt-step! and detect-events primitives
;;;; call into. Plain C, not CRUNCH-compiled: crk_crunch_scheduler.c's
;;;; Brent's-method refinement and the RK stepper both need a raw C
;;;; function pointer to this specific model's own RHS/condition
;;;; functions, and CRUNCH crashes if a Scheme procedure value ever
;;;; crosses a c-external call boundary (confirmed in the Phase 0
;;;; spike). Binding the model's function address happens here, at
;;;; C-compile time, entirely outside CRUNCH's view.
;;;;
;;;; Two boundary-crossing conventions this file's generated C sticks
;;;; to throughout, chosen to avoid any risk of CRUNCH and hand-written
;;;; C disagreeing about a shared struct's memory layout:
;;;;   - the controller state ("cst") is a plain (pointer float) of
;;;;     length 4 -- [h, cst, r, tevent] -- read and written with
;;;;     ordinary indexed float access on both sides, never a struct.
;;;;   - detect-events' scalar outputs (tag, index, and the located
;;;;     crossing's time/state) are packed into a caller-provided
;;;;     (pointer float) buffer the same way, plus a separate (pointer
;;;;     float) buffer for the located state vector.
;;;; Every RK stepper scratch buffer (k1..k7, t1..t12, yscal, err) is
;;;; private to this file's shim: allocated once, lazily, into a static
;;;; sml-lib/rk/crk_crunch_scheduler.h `crk_rk_scratch_t`, and handed
;;;; back to CRUNCH only as an opaque `pointer` (needed so a later
;;;; interp-at call, model-independent, can read it back) -- CRUNCH
;;;; never inspects it.

;; True if the value v is a bare V:Var with the given name -- used to
;; recognize the vestigial "h2"/"hstep" adapt-step! output, which
;; step-scheduler.scm's own two constructors bind but never read downstream
;; (confirmed directly against both make-flat-step-scheduler and
;; make-phase-cycle-scheduler).

;; The C type this project's rk stepper needs for a model's own RHS
;; function pointer, matching sml-lib/rk/crklib.c's Dormand_Prince_5_4.
(define crk-rhs-fn-ptr-type "void (*)(double, double *, double *, void **)")

;; Renders the per-model shim's prototype header: the two functions
;; every generated CRUNCH module declares via c-external, so the
;; compiler gets real prototypes rather than an implicit, silently
;; pointer-truncating declaration (the same lesson the Phase 0 spike
;; already learned once).
;;
;; Arguments:
;;   name -- the model name (already sanitized by name/Crunch).
;;   n -- the model's continuous-state dimension (ode-n).
;;
;; Returns a string.
(define (crunch-shim-header name n)
  (string-append
   "#pragma once\n\n"
   "void *" (symbol->string name) "_adapt_step(void **clos, double h, double x,\n"
   "    double *y, double *ynext, double *cst,\n"
   "    double abstol, double reltol, double maxstep);\n\n"
   "int " (symbol->string name) "_detect_events(void **clos, void *w, double h,\n"
   "    double x, double cx, const double *y, const double *e,\n"
   "    double x2, double cx2, const double *y2, const double *e2,\n"
   "    const double *ext, const double *extev, const double *enext, int exclude,\n"
   "    double *ev_out, double *ey_out);\n"))

;; Renders the per-model shim's plain C source. Not part of the
;; value/stmt algebra -- built as string text, the same way
;; codegen.scm's own prelude/C is, since none of this is per-point
;; model math (it belongs to the scheduling/runtime layer, not the
;; value->Crunch printer).
;;
;; Arguments:
;;   name -- the model name (already sanitized by name/Crunch).
;;   n -- the model's continuous-state dimension (ode-n).
;;   cond-name -- the model's condition function name (already
;;     sanitized), or #f if the model has no condition function.
;;   nev -- the model's number of threshold conditions (cond-n), used
;;     to size the classification scratch; ignored if cond-name is #f.
;;
;; Returns a string.
(define (crunch-shim-source name n cond-name nev)
  (let ((nm (symbol->string name)))
    (string-append
     "#include <stdio.h>\n"
     "#include <stdlib.h>\n"
     "#include \"crklib.h\"\n"
     "#include \"crk_crunch_scheduler.h\"\n"
     "#include \"" nm "_shim.h\"\n\n"

     ;; extern declarations for this model's own CRUNCH-exported
     ;; functions (from codegen-ODE/Crunch's own output) -- calling
     ;; them by their literal top-level name is an ordinary C call, not
     ;; a value crossing any CRUNCH boundary.
     "extern void " nm "(double, double *, double *, void **);\n"
     ;; condiaf-style signature: (t, p, fld, y, c, ext, extev, c_out) --
     ;; eight parameters, matching codegen.scm's condrhsfun exactly
     ;; (codegen.scm:990-1013), not the four-parameter rhsfun shape.
     (if cond-name (string-append "extern void " (symbol->string cond-name)
                                   "(double, double *, double *, double *, double *, double *, double *, double *);\n")
         "")
     "\n"

     "static crk_rk_scratch_t *" nm "_scratch = NULL;\n\n"

     "void *" nm "_adapt_step(void **clos, double h, double x,\n"
     "    double *y, double *ynext, double *cst,\n"
     "    double abstol, double reltol, double maxstep)\n"
     "{\n"
     "  if (!" nm "_scratch) " nm "_scratch = crk_rk_scratch_alloc(" (number->string n) ");\n"
     "  crk_cst_t prev;\n"
     "  prev.h = cst[0]; prev.cst = cst[1]; prev.r = cst[2]; prev.tevent = cst[3]; prev.accepted = 1;\n"
     "  double h_try = h;\n"
     "  for (int iter = 0; iter < 100; iter++) {\n"
     "    Dormand_Prince_5_4(" (number->string n) ", &" nm ", clos, abstol, reltol,\n"
     "                        y, x, h_try, ynext, " nm "_scratch->err, " nm "_scratch->yscal,\n"
     "                        " nm "_scratch->k1, " nm "_scratch->k2, " nm "_scratch->k3, " nm "_scratch->k4,\n"
     "                        " nm "_scratch->k5, " nm "_scratch->k6, " nm "_scratch->k7,\n"
     "                        " nm "_scratch->t1, " nm "_scratch->t2, " nm "_scratch->t3, " nm "_scratch->t4,\n"
     "                        " nm "_scratch->t5, " nm "_scratch->t6, " nm "_scratch->t7, " nm "_scratch->t8,\n"
     "                        " nm "_scratch->t9, " nm "_scratch->t10, " nm "_scratch->t11, " nm "_scratch->t12);\n"
     "    crk_cst_t next = crk_controller(" nm "_scratch->err, " (number->string n) ", h_try, maxstep, prev);\n"
     "    if (next.accepted) {\n"
     "      cst[0] = next.h; cst[1] = next.cst; cst[2] = next.r; cst[3] = next.tevent; cst[4] = h_try;\n"
     "      return " nm "_scratch;\n"
     "    }\n"
     "    h_try = next.h;\n"
     "    prev = next;\n"
     "  }\n"
     "  fprintf(stderr, \"" nm "_adapt_step: convergence error in adaptive stepper\\n\");\n"
     "  abort();\n"
     "}\n\n"

     (if (not cond-name)
         ""
         (string-append
          ;; The Brent-refinement callback context and the callback
          ;; itself. A file-scope static, not a per-call heap
          ;; allocation, mirroring dynamics.sml's own evtest closure --
          ;; this shim is never reentered while a Brent refinement is
          ;; in progress, since detect-events is only ever called once
          ;; per phase-body execution.
          "typedef struct {\n"
          "  void **clos;\n"
          "  void *w;\n"
          "  double h, x, cx;\n"
          "  const double *y, *e, *ext, *extev, *enext;\n"
          "  int i;\n"
          "  double y_theta[" (number->string n) "];\n"
          "  double econd[" (number->string nev) "];\n"
          "} " nm "_evtest_ctx_t;\n\n"

          "static double " nm "_evtest(double theta, void *ctxp)\n"
          "{\n"
          "  " nm "_evtest_ctx_t *ctx = (" nm "_evtest_ctx_t *) ctxp;\n"
          "  double *p = (double *) ctx->clos[0];\n"
          "  double *fld = (double *) ctx->clos[1];\n"
          "  double e_x, e_cx;\n"
          "  crk_csum(ctx->x, ctx->cx, theta * ctx->h, &e_x, &e_cx);\n"
          "  crk_interp_at(ctx->w, " (number->string n) ", theta, ctx->y, ctx->x, ctx->h, ctx->y_theta);\n"
          "  " (symbol->string cond-name) "(e_x, p, fld, ctx->y_theta, (double *) ctx->e,\n"
          "               (double *) ctx->ext, (double *) ctx->extev, ctx->econd);\n"
          "  return ctx->econd[ctx->i];\n"
          "}\n\n"

          "int " nm "_detect_events(void **clos, void *w, double h,\n"
          "    double x, double cx, const double *y, const double *e,\n"
          "    double x2, double cx2, const double *y2, const double *e2,\n"
          "    const double *ext, const double *extev, const double *enext, int exclude,\n"
          "    double *ev_out, double *ey_out)\n"
          "{\n"
          "  crk_crossing_t crossings[" (number->string nev) "];\n"
          "  int n_found = crk_posdetect(" (number->string nev) ", x, e, x2, e2, exclude, crossings);\n"
          "  int have = 0;\n"
          "  int win_tag = 0, win_i = 0, win_is_mid = 0;\n"
          "  double win_x = 0.0, win_cx = 0.0, win_theta = 0.0;\n"
          "  const double *win_y = NULL; /* used verbatim for near/far, per dynamics.sml's\n"
          "                                 event_rootval/regime_rootval -- only a 'mid\n"
          "                                 winner is re-interpolated (win_is_mid). */\n"
          "  for (int k = 0; k < n_found; k++) {\n"
          "    int tag = crossings[k].tag, i = crossings[k].index;\n"
          "    if (tag == 0) {\n"
          "      /* near: located exactly at this substep's start -- always the\n"
          "         earliest possible crossing, so it wins outright. */\n"
          "      have = 1; win_tag = 0; win_i = i; win_x = x; win_cx = cx; win_theta = 0.0;\n"
          "      win_y = y; win_is_mid = 0;\n"
          "    } else if (tag == 2) {\n"
          "      /* far: located exactly at this substep's end -- the latest\n"
          "         possible crossing, so it only wins if nothing else has yet. */\n"
          "      if (!have) {\n"
          "        have = 1; win_tag = 2; win_i = i; win_x = x2; win_cx = cx2; win_theta = 1.0;\n"
          "        win_y = y2; win_is_mid = 0;\n"
          "      }\n"
          "    } else {\n"
          "      /* mid: located strictly inside, by root-finding. Compared by\n"
          "         actual location against whatever has been found so far. */\n"
          "      " nm "_evtest_ctx_t ctx;\n"
          "      ctx.clos = clos; ctx.w = w; ctx.h = h; ctx.x = x; ctx.cx = cx;\n"
          "      ctx.y = y; ctx.e = e; ctx.ext = ext; ctx.extev = extev; ctx.enext = enext; ctx.i = i;\n"
          "      double theta = crk_brent(1E-15, " nm "_evtest, &ctx, 0.0, 1.0);\n"
          "      double e_x, e_cx;\n"
          "      crk_csum(x, cx, theta * h, &e_x, &e_cx);\n"
          "      if (!have || e_x < win_x) {\n"
          "        have = 1; win_tag = 1; win_i = i; win_x = e_x; win_cx = e_cx; win_theta = theta;\n"
          "        win_y = NULL; win_is_mid = 1;\n"
          "      }\n"
          "    }\n"
          "  }\n"
          "  if (!have) return 0;\n"
          "  ev_out[0] = (double) win_tag; ev_out[1] = (double) win_i;\n"
          "  ev_out[2] = win_x; ev_out[3] = win_cx; ev_out[4] = win_theta;\n"
          "  if (win_is_mid) {\n"
          "    crk_interp_at(w, " (number->string n) ", win_theta, y, x, h, ey_out);\n"
          "  } else {\n"
          "    for (int j = 0; j < " (number->string n) "; j++) ey_out[j] = win_y[j];\n"
          "  }\n"
          "  return 1;\n"
          "}\n")))))
