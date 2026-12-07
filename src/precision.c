#include <math.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <float.h>
#include "rle.h"

/*
 * Decimal places of results which depend on the values (significant figure
 * rules), for op_dp() in R/arith.R. Decimal places only rules (+, -, sums) use
 * the run kernels of rle.c instead.
 *
 * Significant figures are found from values rounded by round_dp(), as they are
 * displayed. An operand with dp NA is exact, with infinitely many significant
 * figures. An operand displayed as zero has no significant figures: its
 * uncertainty is absolute. If a value involved isn't finite the result has the
 * coarsest dp of the operands.
 *
 * All kernels take values of size 1 or n and dp of size 1 or n (any integer,
 * including RLEs), and return dp of size n through the run builder.
 */

#define MAX_DP 1100
#define SF_EXACT INT_MAX

static R_INLINE int clamp_dp(double p) {
  if (p > MAX_DP) return MAX_DP;
  if (p < -MAX_DP) return -MAX_DP;
  return (int) p;
}

static R_INLINE int coarsest(int a, int b) {
  if (a == NA_INTEGER) return b;
  if (b == NA_INTEGER) return a;
  return a < b ? a : b;
}

/* Powers of ten 10^k for k in [-P10_MAX, P10_MAX], the closest doubles to
 * their decimal representations (0 and Inf beyond the range of doubles) */
#define P10_MAX 340
static double p10_tab[2 * P10_MAX + 1];
#define P10(k) p10_tab[(k) + P10_MAX]

void precision_init(void) {
  char buf[16];
  for (int k = -P10_MAX; k <= P10_MAX; k++) {
    snprintf(buf, sizeof(buf), "1e%d", k);
    P10(k) = strtod(buf, NULL);
  }
}

/* floor(log10(|x|)) for finite non-zero x. Values given by round_dp() are the
 * closest doubles to decimals, for which this equals R's floor(log10(abs(x))).
 * Others may differ within an ulp of a power of ten, where sf_to_dp() gives
 * the same result either way. */
static R_INLINE int mag(double x) {
  double a = fabs(x);
  uint64_t bits;
  memcpy(&bits, &a, sizeof(bits));
  int e = (int) (bits >> 52);
  if (e == 0) {
    frexp(a, &e);
    e--;
  } else {
    e -= 1023;
  }
  /* a is in [2^e, 2^(e + 1)), so its magnitude is floor(e log10(2)) or one
   * more. 78913 / 2^18 is log10(2) to within 2e-7, which is exact for
   * |e| < 1100 (and the shift floors negative numbers). */
  int m = (e * 78913) >> 18;
  /* Without a branch, as magnitudes are often unpredictable */
  return m + (a >= P10(m + 1));
}

#define ROUNDS_TO_ZERO INT_MIN

/* Magnitude of round_dp(x, p) for finite x and p not NA, or ROUNDS_TO_ZERO.
 * Rounding only changes the magnitude of x when it is within half a unit of
 * the next power of ten, or below one unit, so most values skip rounding. */
static R_INLINE int rounded_mag_m(double x, int p, int m) {
  /* x / 10^-p is in [10^d, 10^(d + 1)) */
  int d = m + p;
  if (d >= 0 && d <= 14 && p >= -P10_MAX && p <= P10_MAX) {
    double q = fabs(x) * P10(p);
    /* Margin for the inexact scaling */
    if (q < (P10(d + 1) - 0.5) * (1 - 1e-12)) return m;
  }
  double r = round_dp(x, p);
  if (r == 0) return ROUNDS_TO_ZERO;
  /* Rounded values have at most 15 digits, so are at least 1e-15 apart (in
   * relative terms). Those within an ulp or two below a power of ten (as
   * 10 * 1e105 is) are that power, as R's log10() and display agree. */
  return isfinite(r) ? mag(r * (1 + 2 * DBL_EPSILON)) : m;
}

static R_INLINE int rounded_mag(double x, int p) {
  return x == 0 ? ROUNDS_TO_ZERO : rounded_mag_m(x, p, mag(x));
}

/* Significant figures of x at p (not NA) decimal places, given the magnitude
 * mr of its rounded value (not zero) */
static R_INLINE int sf_at(int p, int mr) {
  int s = p + mr + 1;
  return s < 1 ? 1 : s;
}

/* Decimal places of w (finite) to s significant figures, from the magnitude of
 * the rounded value so that 9.96 to 2 figures is 10 (dp 0). Fewer than 1 is 1,
 * zero has s - 1 decimal places (as sigfig(0, sf = s)), and SF_EXACT is NA. */
static int sf_to_dp(double w, int s) {
  if (s == SF_EXACT) return NA_INTEGER;
  if (s < 1) s = 1;
  if (w == 0) return clamp_dp((double) s - 1);
  int m = mag(w);
  int p = clamp_dp((double) s - 1 - m);
  int mr = rounded_mag_m(w, p, m);
  if (mr != ROUNDS_TO_ZERO && mr > m) p = clamp_dp((double) p - 1);
  return p;
}

/* A zero's absolute uncertainty (half a unit in decimal place p) scaled by
 * |f|, given log10(|f|): the finest dp whose half unit covers it. */
static R_INLINE int scale_zero(int p, double log_f) {
  return clamp_dp(floor((double) p - log_f));
}

/* Decimal places of w = x * y (div = 0) or x / y (div = 1) */
static int product_dp(double x, int px, double y, int py, double w, int div) {
  if (px == NA_INTEGER && py == NA_INTEGER) return NA_INTEGER;
  if (!isfinite(x) || !isfinite(y) || !isfinite(w)) return coarsest(px, py);
  /* An exact zero factor (or numerator) makes the result exactly zero */
  if ((px == NA_INTEGER && x == 0) || (!div && py == NA_INTEGER && y == 0))
    return NA_INTEGER;
  int mx = px == NA_INTEGER ? 0 : rounded_mag(x, px);
  int my = py == NA_INTEGER ? 0 : rounded_mag(y, py);
  int zx = mx == ROUNDS_TO_ZERO, zy = my == ROUNDS_TO_ZERO;
  /* The product of two uncertain zeros: no useful rule (dividing by zero isn't
   * finite, as R treats a displayed zero divisor as zero) */
  if (zx && zy) return coarsest(px, py);
  if (zx || zy) {
    /* Scale the zero's uncertainty by the other operand (as rounded) */
    int pz = zx ? px : py;
    double other = zx ? y : x;
    int po = zx ? py : px;
    if (po != NA_INTEGER) other = round_dp(other, po);
    /* x * exact 0 is 0 (division by exact 0 isn't finite) */
    if (other == 0) return pz;
    double log_f = log10(fabs(other));
    return scale_zero(pz, div ? -log_f : log_f);
  }
  int sx = px == NA_INTEGER ? SF_EXACT : sf_at(px, mx);
  int sy = py == NA_INTEGER ? SF_EXACT : sf_at(py, my);
  return sf_to_dp(w, sx < sy ? sx : sy);
}

/* Unary rules */
enum { KEEP_SF = 1, LOG = 2, LOG1P = 3, EXP = 4, EXPM1 = 5 };

static int math_dp(int code, double x, int p, double w) {
  if (p == NA_INTEGER) return NA_INTEGER;
  if (!isfinite(x) || !isfinite(w)) return p;
  switch (code) {
  case KEEP_SF:
  case LOG: {
    int mr = rounded_mag(x, p);
    /* Zero has no significant figures: keep its decimal places */
    if (mr == ROUNDS_TO_ZERO) return p;
    int s = sf_at(p, mr);
    return code == LOG ? clamp_dp(s) : sf_to_dp(w, s);
  }
  case LOG1P: {
    /* 1 + x has the decimal places of x */
    int mr = rounded_mag(1 + x, p);
    if (mr == ROUNDS_TO_ZERO) return p;
    return clamp_dp(sf_at(p, mr));
  }
  case EXP:
    return sf_to_dp(w, p);
  case EXPM1: {
    /* exp(x), then subtracting exact 1 keeps its decimal places */
    double e = exp(x);
    if (!isfinite(e)) return p;
    return sf_to_dp(e, p);
  }
  }
  error("unknown function");
}

/* Decimal places of w = x ^ y */
static int power_dp(double x, int px, double y, int py, double w) {
  if (px == NA_INTEGER && py == NA_INTEGER) return NA_INTEGER;
  /* x^0 and 1^y are exactly 1, and 0^y (y > 0) exactly 0 */
  if (py == NA_INTEGER && y == 0) return NA_INTEGER;
  if (px == NA_INTEGER && (x == 1 || (x == 0 && w == 0))) return NA_INTEGER;
  if (!isfinite(x) || !isfinite(y) || !isfinite(w)) return coarsest(px, py);
  /* Exact exponent: the significant figures of the base */
  if (py == NA_INTEGER) return math_dp(KEEP_SF, x, px, w);
  /* Exact base: as exp(), significant figures from the exponent's dp */
  if (px == NA_INTEGER) return sf_to_dp(w, py);
  /* Both known: exp(y * log(x)), with log() and * by their rules */
  int mr = rounded_mag(x, px);
  if (mr == ROUNDS_TO_ZERO) return px;
  double l = log(fabs(x));
  int pl = clamp_dp(sf_at(px, mr));
  int pe = product_dp(y, py, l, pl, y * l, 0);
  return sf_to_dp(w, pe);
}

/* Results are collected in blocks, as the builder finds the runs of a block
 * faster than those of single elements */
#define BLOCK 1024
typedef struct {
  rle_builder b;
  int buf[BLOCK];
  R_xlen_t nb;
} dp_out;

static R_INLINE void out_flush(dp_out *o) {
  builder_add_block(&o->b, o->buf, o->nb);
  o->nb = 0;
}

static R_INLINE void out_put(dp_out *o, int v) {
  o->buf[o->nb++] = v;
  if (o->nb == BLOCK) out_flush(o);
}

static R_INLINE void out_run(dp_out *o, int v, R_xlen_t len) {
  out_flush(o);
  builder_add(&o->b, v, len);
}

/* Leaves one object on the protect stack, as builder_init() */
static R_INLINE void out_init(dp_out *o, R_xlen_t n) {
  o->nb = 0;
  builder_init(&o->b, n, 0);
}

static R_INLINE SEXP out_finish(dp_out *o) {
  out_flush(o);
  return builder_finish(&o->b, 0);
}

static void check_double(SEXP x, const char *arg) {
  if (TYPEOF(x) != REALSXP) error("`%s` must be a double vector", arg);
}

static void check_dp(SEXP dp, R_xlen_t n, const char *arg) {
  if (TYPEOF(dp) != INTSXP) error("`%s` must be an integer vector", arg);
  if (XLENGTH(dp) != n && XLENGTH(dp) != 1) error("can't recycle `%s`", arg);
}

static void check_size(SEXP x, R_xlen_t n, const char *arg) {
  if (XLENGTH(x) != n && XLENGTH(x) != 1) error("can't recycle `%s`", arg);
}

/* *, /, %/% and ^ (codes 1 to 4), giving the dp of each element of `value` */
SEXP sigfig_dp_binary(SEXP op, SEXP x, SEXP dpx, SEXP y, SEXP dpy, SEXP value) {
  check_double(x, "x");
  check_double(y, "y");
  check_double(value, "value");
  R_xlen_t n = XLENGTH(value);
  check_size(x, n, "x");
  check_size(y, n, "y");
  check_dp(dpx, n, "dpx");
  check_dp(dpy, n, "dpy");
  int code = asInteger(op);
  if (code < 1 || code > 4) error("unknown operator");

  const double *vx = REAL_RO(x), *vy = REAL_RO(y), *vw = REAL_RO(value);
  R_xlen_t sx = XLENGTH(x) == 1 ? 0 : 1, sy = XLENGTH(y) == 1 ? 0 : 1;

  rle_iter ix, iy;
  rle_iter_init(&ix, dpx);
  rle_iter_init(&iy, dpy);
  dp_out o;
  out_init(&o, n);

  R_xlen_t pos = 0, endx = 0, endy = 0;
  int px = NA_INTEGER, py = NA_INTEGER;
  if (XLENGTH(dpx) == 1) { px = INTEGER_ELT(dpx, 0); endx = n; }
  if (XLENGTH(dpy) == 1) { py = INTEGER_ELT(dpy, 0); endy = n; }
  while (pos < n) {
    if (endx == pos) { rle_iter_next(&ix, &px); endx = ix.pos; }
    if (endy == pos) { rle_iter_next(&iy, &py); endy = iy.pos; }
    R_xlen_t end = endx < endy ? endx : endy;
    if (px == NA_INTEGER && py == NA_INTEGER) {
      out_run(&o, NA_INTEGER, end - pos);
      pos = end;
      continue;
    }
    for (R_xlen_t i = pos; i < end; i++) {
      if ((i & 0xFFFF) == 0) R_CheckUserInterrupt();
      double a = vx[i * sx], c = vy[i * sy];
      int p;
      switch (code) {
      case 1: p = product_dp(a, px, c, py, vw[i], 0); break;
      case 2: p = product_dp(a, px, c, py, vw[i], 1); break;
      case 3:
        /* floor(x / y) */
        p = product_dp(a, px, c, py, a / c, 1);
        if (p != NA_INTEGER && p > 0) p = 0;
        break;
      default: p = power_dp(a, px, c, py, vw[i]);
      }
      out_put(&o, p);
    }
    pos = end;
  }
  SEXP out = out_finish(&o);
  UNPROTECT(1);
  return out;
}

/* Elementwise functions of x (see math_dp), giving the dp of `value` */
SEXP sigfig_dp_math(SEXP op, SEXP x, SEXP dp, SEXP value) {
  check_double(x, "x");
  check_double(value, "value");
  R_xlen_t n = XLENGTH(value);
  if (XLENGTH(x) != n) error("`x` and `value` must be the same size");
  check_dp(dp, n, "dp");
  int code = asInteger(op);
  if (code < KEEP_SF || code > EXPM1) error("unknown function");

  const double *vx = REAL_RO(x), *vw = REAL_RO(value);
  rle_iter it;
  rle_iter_init(&it, dp);
  dp_out o;
  out_init(&o, n);
  R_xlen_t pos = 0;
  int p = XLENGTH(dp) == 1 ? INTEGER_ELT(dp, 0) : NA_INTEGER;
  while (pos < n) {
    R_xlen_t end = n;
    if (XLENGTH(dp) != 1) { rle_iter_next(&it, &p); end = it.pos; }
    if (p == NA_INTEGER) {
      out_run(&o, NA_INTEGER, end - pos);
    } else {
      for (R_xlen_t i = pos; i < end; i++) {
        if ((i & 0xFFFF) == 0) R_CheckUserInterrupt();
        out_put(&o, math_dp(code, vx[i], p, vw[i]));
      }
    }
    pos = end;
  }
  SEXP out = out_finish(&o);
  UNPROTECT(1);
  return out;
}

/* Cumulative products `value` of x: each is the previous product times the
 * next element, by the rule for * */
SEXP sigfig_dp_cumprod(SEXP x, SEXP dp, SEXP value) {
  check_double(x, "x");
  check_double(value, "value");
  R_xlen_t n = XLENGTH(x);
  if (XLENGTH(value) != n) error("`x` and `value` must be the same size");
  if (TYPEOF(dp) != INTSXP || XLENGTH(dp) != n)
    error("`dp` must be an integer vector the size of `x`");

  const double *vx = REAL_RO(x), *vw = REAL_RO(value);
  rle_iter it;
  rle_iter_init(&it, dp);
  dp_out o;
  out_init(&o, n);
  R_xlen_t i = 0;
  int p, acc = NA_INTEGER;
  while (rle_iter_next(&it, &p)) {
    for (; i < it.pos; i++) {
      if ((i & 0xFFFF) == 0) R_CheckUserInterrupt();
      acc = i == 0 ? p : product_dp(vw[i - 1], acc, vx[i], p, vw[i], 0);
      out_put(&o, acc);
    }
  }
  SEXP out = out_finish(&o);
  UNPROTECT(1);
  return out;
}

/* 1-based index of the minimum (or maximum) of x, as pmin() (pmax()) finds it
 * one element at a time: a later element replaces the extreme so far only if
 * it is smaller (larger) when both are rounded to their coarsest decimal
 * places, as `<` and `>` compare. So equal displayed values keep the first.
 * NA if a value is missing. With `cumulative`, the index for each prefix. */
SEXP sigfig_extreme(SEXP x, SEXP dp, SEXP is_max, SEXP cumulative) {
  check_double(x, "x");
  R_xlen_t n = XLENGTH(x);
  if (TYPEOF(dp) != INTSXP || XLENGTH(dp) != n)
    error("`dp` must be an integer vector the size of `x`");
  int mx = asLogical(is_max) == TRUE, cum = asLogical(cumulative) == TRUE;
  SEXP out = PROTECT(allocVector(INTSXP, cum ? n : (n ? 1 : 0)));
  int *po = INTEGER(out);
  const double *px = REAL_RO(x);
  rle_iter it;
  rle_iter_init(&it, dp);
  R_xlen_t i = 0, best = -1;
  int p, pbest = NA_INTEGER, na = 0;
  double vbest = 0;
  while (rle_iter_next(&it, &p)) {
    for (; i < it.pos; i++) {
      if ((i & 0xFFFF) == 0) R_CheckUserInterrupt();
      double xi = px[i];
      if (!na) {
        if (ISNAN(xi)) {
          na = 1;
        } else if (best < 0) {
          best = i; pbest = p; vbest = xi;
        } else {
          int c = coarsest(pbest, p);
          double a = round_dp(vbest, c), b = round_dp(xi, c);
          if (mx ? a < b : a > b) {
            best = i; pbest = p; vbest = xi;
          }
        }
      }
      if (cum) po[i] = na ? NA_INTEGER : (int) (best + 1);
    }
  }
  if (!cum && n) po[0] = na ? NA_INTEGER : (int) (best + 1);
  UNPROTECT(1);
  return out;
}
