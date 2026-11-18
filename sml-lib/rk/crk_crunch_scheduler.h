#pragma once

/* Shared, model-independent numeric runtime for a CRUNCH-generated
   hybrid-dynamics driver (see machine.scm's machine->Crunch and
   crunch-shim.scm). Every function here is a plain, callback-free C
   port of the corresponding sml-lib/dynamics/dynamics.sml function
   (crk_brent excepted, ported from sml-lib/findroot/findroot.sml), safe
   to call directly from CRUNCH-compiled code via c-external, or from a
   per-model shim's plain C. None of these need a per-model shim
   themselves -- only adapt-step! and detect-events do, because only
   those two need to call back into a *specific* model's own generated
   RHS/condition functions, which this file has no notion of. */

#include <stddef.h>

/* The adaptive step-size controller's persistent state. Mirrors
   dynamics.sml's controller_state (a 2-constructor sum with identical
   payload) as one struct plus a bool tag, per this project's own
   SML->CRUNCH encoding notes: `accepted` true is the SML `Right`
   (step accepted) case, false is `Left` (step rejected). */
typedef struct {
  double h;       /* the step size to try next */
  double cst;     /* the local error estimate this step produced */
  double r;       /* same value as cst; dynamics.sml carries both under
                      separate names (its own inner record field happens
                      to also be called `cst`) -- kept as two fields
                      here only to mirror that shape exactly, not
                      because they can differ */
  double tevent;  /* shortest time-to-next-event estimate seen so far */
  int accepted;
} crk_cst_t;

/* Advances time by h using compensated (Kahan) summation.
   dynamics.sml's csum. */
void crk_csum(double x, double cx, double h, double *x_out, double *cx_out);

/* crk_csum, restated for a CRUNCH caller: CRUNCH has no address-of-
   locals, so a CRUNCH-generated stepping function cannot pass `&x_out`
   for a freshly computed scalar the way a plain C caller can. This
   variant takes x/cx as plain scalar inputs (read by the CRUNCH caller
   from its own persistent (x, cx) cell array *before* calling this)
   and writes the result into xc_out[0]/xc_out[1] -- ordinarily the very
   same persistent array the caller read from, updated in place. */
void crk_csum_xc(double x, double cx, double h, double *xc_out);

/* Copies src[0..n-1] into dst[0..n-1]. A model-independent helper for
   machine->Crunch's buffer-recycling state fields (see machine.scm):
   CRUNCH's per-call parameters are fixed, persistent buffers whose
   *identity* never changes, unlike dynamics.sml's own array-reference
   "swap" between a state's y and ynext slots -- so realizing the same
   swap here means copying the freshly computed contents into the
   field's own buffer instead, at the cost of one redundant O(n) copy
   per step (immaterial next to the RK stepper's own cost). */
void crk_copy_n(double *dst, const double *src, int n);

/* The PI step-size controller. Only the local error array `es` (length
   n) and the previous controller state matter -- dynamics.sml's own
   `controller` takes an `h`/`ys`/`yps` parameter tuple that its body
   never actually reads (confirmed by direct inspection), and its
   curried `abstol`/`reltol` arguments are used only in a
   compile-time-disabled debug trace, not in the computation itself; both
   omissions are intentional fidelity to the real behavior, not
   simplification. `maxstep` bounds how large a step the controller will
   propose next -- dynamics.sml reads this from a mutable global
   (default 0.5); the CRUNCH driver threads it through explicitly
   instead, the same way it threads abstol/reltol. */
crk_cst_t crk_controller(const double *es, int n, double maxstep, crk_cst_t prev);

/* Snaps every element of v (length n) whose magnitude is at or below
   float_eps to exactly 0.0, in place. dynamics.sml's fixthr. */
void crk_fixthr(double *v, int n);

/* Forces v[i] to exactly 0.0. dynamics.sml's resthr. */
void crk_resthr(double *v, int i);

/* Reduces the pending-substep stack hs[0..hs_top-1] (most urgent entry
   at hs[hs_top-1], matching machine.scm's root-state encoding) by an
   amount h already taken: pops entries fully consumed by h, then leaves
   the newly-front entry holding what of it is still owed (floored at
   CRK_FLOAT_EPS). Mutates hs in place and returns the new hs_top.
   dynamics.sml's subtract_h. */
int crk_subtract_h(double *hs, int hs_top, double h);

/* A single threshold's classification, dynamics.sml's thr2: compares
   the sign of a threshold's value at a step's start (v1) and end (v2).
   Returns 0 (no crossing) or 1 (crossing found, with *tag_out set to
   0=near, 1=mid, 2=far -- matching machine.scm's detect-events tags). */
int crk_thr2(double v1, double v2, int *tag_out);

/* One detected crossing, as classified by crk_posdetect -- deliberately
   NOT yet resolved to a winner (a 'mid crossing's exact location isn't
   known until a per-model shim runs Brent's method on it), matching
   dynamics.sml's posdetect, which also just classifies every threshold
   before regime_rootval/event_rootval picks a winner. */
typedef struct {
  int index;
  int tag;   /* 0=near, 1=mid, 2=far */
} crk_crossing_t;

/* Classifies every threshold's crossing between a step's start (x, e)
   and end (x2, e2), except index `exclude` (pass -1 for none).
   dynamics.sml's posdetect: when `exclude` is -1, no crossing is
   reported at all unless x2 is meaningfully later than x (this guard is
   skipped when `exclude` is given -- posdetect only applies it in the
   NONE-exclusion case, an asymmetry confirmed directly against the
   source, not a simplification). Writes up to n entries into `out`
   (caller-allocated, length >= n) and returns the count written. */
int crk_posdetect(int n, double x, const double *e, double x2, const double *e2,
                  int exclude, crk_crossing_t *out);

/* Standard Brent's method (bisection + secant + inverse quadratic
   interpolation), a direct port of sml-lib/findroot/findroot.sml's
   brent/brent_int/brent_int_swap. f/ctx is the generic callback shape a
   per-model shim's crossing-location refinement plugs into: f(theta,
   ctx) should return the threshold's (signed) value at fractional
   position theta. Requires f(a,ctx) and f(b,ctx) to have opposite
   signs. */
double crk_brent(double delta, double (*f)(double, void *), void *ctx, double a, double b);

/* The Dormand-Prince 5(4) stepper's scratch buffers (sml-lib/rk/crklib.c's
   Dormand_Prince_5_4/Dormand_Prince_5_4_hinterp), sized to one model's
   state dimension n and allocated once. Mirrors sml-lib/rk/crk.sml's own
   make_crkdp, which already hides this allocation inside a closure
   invisible to dynamics.sml's `integral` -- machine.scm's IR has no
   field for these buffers, and does not need one: the value they back
   (`w`) is produced by adapt-step! and consumed by the very next
   interp-at within the same phase body, never carried across a phase
   transition. Each per-model shim owns one lazily-initialized instance
   of this pool; there is no cross-model sharing and no need for one. */
typedef struct {
  double *k1, *k2, *k3, *k4, *k5, *k6, *k7;
  double *t1, *t2, *t3, *t4, *t5, *t6, *t7, *t8, *t9, *t10, *t11, *t12;
  double *yscal, *err, *yout;
} crk_rk_scratch_t;

/* Allocates one scratch pool sized for an n-dimensional state. Returns
   NULL on allocation failure. */
crk_rk_scratch_t *crk_rk_scratch_alloc(int n);

void crk_rk_scratch_free(crk_rk_scratch_t *s);

/* interp-at: the continuous state at fraction theta of the step whose
   stage-derivative data is in `w` (as produced by the immediately
   preceding adapt-step! call), read off with no further integration --
   sml-lib/rk/crklib.c's Dormand_Prince_5_4_hinterp, confirmed to need no
   RHS callback at all, wrapped here only to keep `w`'s field layout out
   of CRUNCH's view (CRUNCH holds `w` as an opaque `pointer` and never
   unpacks it itself). Model-independent: every model links against this
   same function directly, with no per-model shim. */
void crk_interp_at(crk_rk_scratch_t *w, int n, double theta,
                    const double *y, double x0, double h, double *yout);
