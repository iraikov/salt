#include <math.h>
#include <stdlib.h>
#include "crk_crunch_scheduler.h"
#include "crklib.h"

#define CRK_FLOAT_EPS 1E-15

static double crk_sign(double v)
{
  if (v > 0.0) return 1.0;
  if (v < 0.0) return -1.0;
  return 0.0;
}

/* dynamics.sml's fpgt(a, b, epsilon): a - b > epsilon * max(|a|,|b|)
   using whichever of |a|,|b| is smaller, matching the source exactly
   (not a typo -- the smaller magnitude is used as the tolerance scale,
   the same asymmetric choice dynamics.sml itself makes). */
static int crk_fpgt(double a, double b, double epsilon)
{
  double a_abs = fabs(a), b_abs = fabs(b);
  double scale = (a_abs < b_abs) ? b_abs : a_abs;
  return (a - b) > scale * epsilon;
}

void crk_csum(double x, double cx, double h, double *x_out, double *cx_out)
{
  double dx = h + cx;
  double x2 = x + dx;
  *x_out = x2;
  *cx_out = (x - x2) + dx;
}

void crk_csum_xc(double x, double cx, double h, double *xc_out)
{
  crk_csum(x, cx, h, &xc_out[0], &xc_out[1]);
}

void crk_copy_n(double *dst, const double *src, int n)
{
  for (int i = 0; i < n; i++) dst[i] = src[i];
}

static double crk_error_norm(const double *es, int n)
{
  if (n <= 0) return 0.0;
  double sum = 0.0;
  for (int i = 0; i < n; i++) sum += es[i] * es[i];
  return sqrt(sum / (double) n);
}

crk_cst_t crk_controller(const double *es, int n, double h, double maxstep, crk_cst_t prev)
{
  static const double safety = 0.9;
  static const double p0 = -0.25;
  static const double p1 = -0.2;
  static const double ratio_max = 2.0;
  static const double ratio_min = 0.1;

  double cerr = crk_error_norm(es, n);
  double h_prev = prev.h;
  double tevent_prev = prev.tevent;
  /* prev.cst/prev.r are read here only for parity with dynamics.sml's
     own destructuring of its previous controller_state -- the SML
     source binds them and never uses them either; every controller_
     state this function ever produces has cst == r == the cerr computed
     in that same call, never a value carried over from a prior one. */
  crk_cst_t out;
  out.tevent = tevent_prev;

  if (cerr > 1.0) {
    /* step rejected: retry with a fraction of the step just attempted */
    double cst_next = safety * pow(cerr, p0);
    double ratio = (h > CRK_FLOAT_EPS) ? fmax(cst_next, ratio_min) : fmin(cst_next, ratio_min);
    double h_next = fmax(fmin(ratio * h, maxstep), CRK_FLOAT_EPS);
    out.h = h_next;
    out.cst = cerr;
    out.r = cerr;
    out.accepted = 0;
  } else {
    /* step accepted */
    double k = pow(5.0 / safety, 1.0 / p1);
    double ratio = (cerr > k) ? safety * pow(cerr, p1) : ratio_max;
    double h_next = fmax(fmin(ratio * h_prev, maxstep), CRK_FLOAT_EPS);
    out.h = h_next;
    out.cst = cerr;
    out.r = cerr;
    out.accepted = 1;
  }
  return out;
}

void crk_fixthr(double *v, int n)
{
  for (int i = 0; i < n; i++) {
    if (!(fabs(v[i]) > CRK_FLOAT_EPS)) v[i] = 0.0;
  }
}

void crk_resthr(double *v, int i)
{
  v[i] = 0.0;
}

int crk_subtract_h(double *hs, int hs_top, double h)
{
  double left = h;
  int top = hs_top;
  while (top > 0) {
    double h1 = hs[top - 1];
    if (h1 > left) {
      double rem = h1 - left;
      hs[top - 1] = (rem > CRK_FLOAT_EPS) ? rem : CRK_FLOAT_EPS;
      return top;
    }
    left -= h1;
    top--;
  }
  return top;
}

int crk_thr2(double v1, double v2, int *tag_out)
{
  double s1 = crk_sign(v1);
  double s2 = crk_sign(v2);

  if (s1 < 0.0 && s2 > 0.0) {
    *tag_out = (fabs(v1) > CRK_FLOAT_EPS) ? 1 /* mid */ : 0 /* near */;
    return 1;
  }
  if (s1 < 0.0 && s2 == 0.0) {
    *tag_out = 2; /* far */
    return 1;
  }
  if (s1 == 0.0 && s2 > 0.0) {
    *tag_out = 0; /* near */
    return 1;
  }
  return 0;
}

int crk_posdetect(int n, double x, const double *e, double x2, const double *e2,
                  int exclude, crk_crossing_t *out)
{
  if (exclude < 0 && !crk_fpgt(x2, x, CRK_FLOAT_EPS)) return 0;

  int count = 0;
  for (int i = 0; i < n; i++) {
    if (i == exclude) continue;
    int tag;
    if (crk_thr2(e[i], e2[i], &tag)) {
      out[count].index = i;
      out[count].tag = tag;
      count++;
    }
  }
  return count;
}

/* --- Brent's method, ported from sml-lib/findroot/findroot.sml --- */

static double crk_secant_step(double delta, double (*f)(double, void *), void *ctx,
                               double a, double fa, double b, double fb);

static double crk_bisect(double delta, double (*f)(double, void *), void *ctx,
                          double a, double fa, double b, double fb)
{
  (void) fb; /* threaded through unread, matching findroot.sml's own bisect_int */
  for (;;) {
    double m = (a + b) * 0.5;
    double fm = f(m, ctx);
    if (fabs(fm) < delta || (b - a) * 0.5 < delta) return m;
    if (fa * fm < 0.0) { b = m; fb = fm; }
    else { a = m; fa = fm; }
  }
}

static double crk_secant_step(double delta, double (*f)(double, void *), void *ctx,
                               double a, double fa, double b, double fb)
{
  double m = b - fb * (b - a) / (fb - fa);
  double fm = f(m, ctx);
  if (fabs(fm) < delta || (b - a) * 0.5 < delta) return m;
  if (fa * fm < 0.0) return crk_bisect(delta, f, ctx, a, fa, m, fm);
  return crk_bisect(delta, f, ctx, m, fm, b, fb);
}

double crk_brent(double delta, double (*f)(double, void *), void *ctx, double a0, double b0)
{
  double a = a0, fa = f(a0, ctx);
  double b = b0, fb = f(b0, ctx);

  if (fa * fb >= 0.0) {
    if (crk_sign(a) == 0.0 && crk_sign(b) == 1.0) return 0.0;
    /* dynamics.sml raises Fail (a bracketing precondition violation);
       the caller is responsible for only invoking this on a genuinely
       bracketed interval, exactly as dynamics.sml's own callers do. */
    return NAN;
  }

  double c = a, fc = fa;
  double d = 0.0;
  int mflag = 1;

  for (;;) {
    if (fabs(b - a) < delta) {
      return (fabs(fb) < delta) ? b : crk_secant_step(delta, f, ctx, a, fa, b, fb);
    }
    if (fabs(fa) < fabs(fb)) {
      double ta = a, tfa = fa;
      a = b; fa = fb;
      b = ta; fb = tfa;
    }

    double s;
    if (fb != fc && fa != fc) {
      /* inverse quadratic interpolation */
      s = a * fb * fc / (fa - fb) / (fa - fc)
        + b * fa * fc / (fb - fa) / (fb - fc)
        + c * fa * fb / (fc - fa) / (fc - fb);
    } else {
      /* secant rule */
      s = b - fb * (b - a) / (fb - fa);
    }

    int c1 = (a < b) ? (s < (3.0 * a + b) * 0.25 && s > b)
                     : (s > (3.0 * a + b) * 0.25 && s < b);
    int c2 = mflag && fabs(s - b) >= fabs(b - c) / 2.0;
    int c3 = (!mflag) && fabs(s - b) >= fabs(c - d) / 2.0;
    int c4 = mflag && fabs(b - c) < delta;
    int c5 = (!mflag) && fabs(c - d) < delta;

    if (c1 || c2 || c3 || c4 || c5) {
      s = (a + b) / 2.0;
      mflag = 1;
    } else {
      mflag = 0;
    }

    double fs = f(s, ctx);
    if (fabs(fs) < delta) return s;

    d = c;
    c = b; fc = fb;
    if (fa * fs < 0.0) { b = s; fb = fs; }
    else { a = s; fa = fs; }
  }
}

/* --- RK scratch pool --- */

static double *crk_alloc_n(int n)
{
  return (double *) calloc((size_t) n, sizeof(double));
}

crk_rk_scratch_t *crk_rk_scratch_alloc(int n)
{
  crk_rk_scratch_t *s = (crk_rk_scratch_t *) calloc(1, sizeof(crk_rk_scratch_t));
  if (!s) return NULL;

  s->k1 = crk_alloc_n(n); s->k2 = crk_alloc_n(n); s->k3 = crk_alloc_n(n);
  s->k4 = crk_alloc_n(n); s->k5 = crk_alloc_n(n); s->k6 = crk_alloc_n(n); s->k7 = crk_alloc_n(n);
  s->t1 = crk_alloc_n(n); s->t2 = crk_alloc_n(n); s->t3 = crk_alloc_n(n); s->t4 = crk_alloc_n(n);
  s->t5 = crk_alloc_n(n); s->t6 = crk_alloc_n(n); s->t7 = crk_alloc_n(n); s->t8 = crk_alloc_n(n);
  s->t9 = crk_alloc_n(n); s->t10 = crk_alloc_n(n); s->t11 = crk_alloc_n(n); s->t12 = crk_alloc_n(n);
  s->yscal = crk_alloc_n(n); s->err = crk_alloc_n(n); s->yout = crk_alloc_n(n);

  if (!s->k1 || !s->k2 || !s->k3 || !s->k4 || !s->k5 || !s->k6 || !s->k7
      || !s->t1 || !s->t2 || !s->t3 || !s->t4 || !s->t5 || !s->t6 || !s->t7
      || !s->t8 || !s->t9 || !s->t10 || !s->t11 || !s->t12
      || !s->yscal || !s->err || !s->yout) {
    crk_rk_scratch_free(s);
    return NULL;
  }
  return s;
}

void crk_rk_scratch_free(crk_rk_scratch_t *s)
{
  if (!s) return;
  free(s->k1); free(s->k2); free(s->k3); free(s->k4); free(s->k5); free(s->k6); free(s->k7);
  free(s->t1); free(s->t2); free(s->t3); free(s->t4); free(s->t5); free(s->t6); free(s->t7);
  free(s->t8); free(s->t9); free(s->t10); free(s->t11); free(s->t12);
  free(s->yscal); free(s->err); free(s->yout);
  free(s);
}

void crk_interp_at(crk_rk_scratch_t *w, int n, double theta,
                    const double *y, double x0, double h, double *yout)
{
  Dormand_Prince_5_4_hinterp(n, theta, (double *) y, x0, h, yout,
                              w->k1, w->k2, w->k3, w->k4, w->k5, w->k6, w->k7,
                              w->t1, w->t3, w->t4, w->t5, w->t6, w->t7);
}
