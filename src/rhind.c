#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>

#define MAX_WHOLE 9007199254740992.0 /* 2^53 */

/* Integers ----------------------------------------------------------------- */

/* Stored values are at most 2^53, so with 128-bit integers any product of two
 * is exact (< 2^107). Without them (such as on 32-bit platforms), 64-bit
 * integers are used, with overflow checks: results which need intermediate
 * values beyond 2^63 are missing, with a warning. Results are otherwise the
 * same. Define RHIND_NO_INT128 to use 64-bit integers for testing. */
#if defined(__SIZEOF_INT128__) && !defined(RHIND_NO_INT128)
#define HAVE_INT128 1
__extension__ typedef __int128 wide;
__extension__ typedef unsigned __int128 uwide;
#define WIDE_MIN (-(wide) (~(uwide) 0 >> 1) - 1)

/* Operands of mul() and add() are small enough not to overflow */
static inline wide mul(wide a, wide b, int *lost) {
  (void) lost;
  return a * b;
}
static inline wide add(wide a, wide b, int *lost) {
  (void) lost;
  return a + b;
}
#define ckd_mul(r, a, b) ((int) __builtin_mul_overflow(a, b, r))
#define ckd_add(r, a, b) ((int) __builtin_add_overflow(a, b, r))
#else
#define HAVE_INT128 0
typedef int64_t wide;
typedef uint64_t uwide;
#define WIDE_MIN INT64_MIN

/* Sets *lost if the result is beyond +/-(2^63 - 1), so it can be negated */
static inline wide mul(wide a, wide b, int *lost) {
  uwide ua = a < 0 ? -(uwide) a : (uwide) a;
  uwide ub = b < 0 ? -(uwide) b : (uwide) b;
  if (ua != 0 && ub > (uwide) INT64_MAX / ua) {
    *lost = 1;
    return 0;
  }
  return a * b;
}
static inline wide add(wide a, wide b, int *lost) {
  if (b > 0 ? a > INT64_MAX - b : a <= INT64_MIN - b) {
    *lost = 1;
    return 0;
  }
  return a + b;
}
static inline int ckd_mul(wide *r, wide a, wide b) {
  int lost = 0;
  *r = mul(a, b, &lost);
  return lost;
}
static inline int ckd_add(wide *r, wide a, wide b) {
  int lost = 0;
  *r = add(a, b, &lost);
  return lost;
}
#endif

/* Set when a result is missing because 64-bit integers were too small */
static int degraded = 0;

/* Reading ------------------------------------------------------------------ */

typedef struct {
  const int *in, *id;
  const double *dn, *dd;
  R_xlen_t len;
} fracs;

static fracs read_fracs(SEXP n, SEXP d) {
  fracs f = {NULL, NULL, NULL, NULL, XLENGTH(n)};
  if (TYPEOF(n) != TYPEOF(d) || XLENGTH(d) != f.len)
    Rf_error("Internal error: fields must have the same type and size.");
  if (TYPEOF(n) == INTSXP) {
    f.in = INTEGER_RO(n);
    f.id = INTEGER_RO(d);
  } else if (TYPEOF(n) == REALSXP) {
    f.dn = REAL_RO(n);
    f.dd = REAL_RO(d);
  } else {
    Rf_error("Internal error: fields must be integer or double.");
  }
  return f;
}

/* Wide enough for running totals */
typedef struct {
  wide n, d;
  int na;
} frac;

static const frac FRAC_NA = {0, 0, 1};

static inline frac get(const fracs *f, R_xlen_t i) {
  frac out = FRAC_NA;
  if (f->in) {
    if (f->in[i] != NA_INTEGER && f->id[i] != NA_INTEGER) {
      out.n = f->in[i];
      out.d = f->id[i];
      out.na = 0;
    }
  } else if (!ISNAN(f->dn[i]) && !ISNAN(f->dd[i])) {
    out.n = (int64_t) f->dn[i];
    out.d = (int64_t) f->dd[i];
    out.na = 0;
  }
  return out;
}

/* Arithmetic --------------------------------------------------------------- */

static uwide gcd(uwide a, uwide b) {
  while (b) {
    if (a <= UINT64_MAX && b <= UINT64_MAX) {
      uint64_t x = (uint64_t) a, y = (uint64_t) b;
      while (y) {
        uint64_t t = x % y;
        x = y;
        y = t;
      }
      return x;
    }
    uwide t = a % b;
    a = b;
    b = t;
  }
  return a;
}

/* Lowest terms, with the sign in the numerator. n/0 becomes the sign of n. */
static frac make(wide n, wide d) {
  if (d < 0) {
    n = -n;
    d = -d;
  }
  frac out = {n, d, 0};
  uwide g = gcd((uwide) (n < 0 ? -n : n), (uwide) d);
  if (g > 1) {
    out.n = n / (wide) g;
    out.d = d / (wide) g;
  }
  return out;
}

/* Operations with infinite fractions only give special values and zero */
static frac from_special(double x) {
  if (ISNAN(x)) return make(0, 0);
  if (!R_FINITE(x)) return make(x > 0 ? 1 : -1, 0);
  return make((wide) x, 1);
}

static double to_double(frac x) {
  if (x.na) return NA_REAL;
  if (x.d == 0) return x.n > 0 ? R_PosInf : x.n < 0 ? R_NegInf : R_NaN;
  return (double) x.n / (double) x.d;
}

static wide floor_div(wide a, wide b) {
  wide q = a / b;
  if (a % b != 0 && ((a < 0) != (b < 0))) q--;
  return q;
}

enum { OP_ADD = 1, OP_SUB, OP_MUL, OP_DIV, OP_MOD, OP_IDIV, OP_POW };

static int too_large(wide x) {
  return x > (wide) 1 << 53 || x < -((wide) 1 << 53);
}

/* y is whole, *overflow is set if not representable */
static frac power(frac x, frac y, int *overflow) {
  if (!y.na && y.n == 0 && y.d != 0) return make(1, 1);
  if (!x.na && x.n == x.d && x.d != 0) return make(1, 1);
  if (x.na || y.na) return FRAC_NA;
  if (x.d == 0) return from_special(pow(to_double(x), to_double(y)));
  x = make(x.n, x.d);
  wide k = y.n / y.d;
  if (k < 0) {
    x = make(x.d, x.n); /* 0/1 becomes 1/0 */
    k = -k;
    if (x.d == 0) return x;
  }
  if (x.n >= -1 && x.n <= 1 && x.d == 1) {
    return make(x.n < 0 && k % 2 == 0 ? 1 : x.n, 1);
  }
  if (k > 53) {
    *overflow = 1;
    return FRAC_NA;
  }
  frac out = make(1, 1);
  for (int i = 0; i < (int) k; i++) {
    /* Without 128-bit integers, a product which is lost is also too large */
    int lost = 0;
    out.n = mul(out.n, x.n, &lost);
    out.d = mul(out.d, x.d, &lost);
    if (lost || too_large(out.n) || too_large(out.d)) {
      *overflow = 1;
      return FRAC_NA;
    }
  }
  return out;
}

#if !HAVE_INT128
static frac lost_value(void) {
  degraded = 1;
  return FRAC_NA;
}

/* Finite fractions, with 64-bit integers. The same results as arith(), with
 * smaller intermediate values: products of fractions in lowest terms are
 * exact, while sums and remainders need the least common denominator. */
static frac arith_narrow(int op, frac x, frac y, int *overflow) {
  int lost = 0, lost_d = 0;
  x = make(x.n, x.d);
  y = make(y.n, y.d);
  if (op == OP_DIV) {
    if (y.n == 0) return make(x.n, 0);
    y = make(y.d, y.n);
    op = OP_MUL;
  }
  if (op == OP_MUL) {
    frac p = make(x.n, y.d), q = make(y.n, x.d);
    wide n = mul(p.n, q.n, &lost), d = mul(p.d, q.d, &lost);
    if (lost) {
      *overflow = 1;
      return FRAC_NA;
    }
    return make(n, d);
  }
  /* x = a / d and y = b / d */
  wide g = (wide) gcd((uwide) x.d, (uwide) y.d);
  wide a = mul(x.n, y.d / g, &lost), b = mul(y.n, x.d / g, &lost);
  wide d = mul(x.d, y.d / g, &lost_d);
  if (lost) return lost_value();
  switch (op) {
  case OP_ADD:
  case OP_SUB: {
    wide n = add(a, op == OP_ADD ? b : -b, &lost);
    if (lost || lost_d) return lost_value();
    return make(n, d);
  }
  case OP_MOD: {
    if (b == 0) return make(0, 0);
    wide r = a % b;
    if (r != 0 && (r < 0) != (b < 0)) r += b;
    if (lost_d) return lost_value();
    return make(r, d);
  }
  default:
    if (b == 0) return make(a, 0);
    return make(floor_div(a, b), 1);
  }
}
#endif

/* Operands are stored values (<= 2^53), so products don't overflow */
static frac arith(int op, frac x, frac y, int *overflow) {
  if (op == OP_POW) return power(x, y, overflow);
  if (x.na || y.na) return FRAC_NA;

  if (x.d == 0 || y.d == 0) {
    double a = to_double(x), b = to_double(y);
    switch (op) {
    case OP_ADD: return from_special(a + b);
    case OP_SUB: return from_special(a - b);
    case OP_MUL: return from_special(a * b);
    case OP_DIV:
      if (y.n == 0 && y.d != 0) return make(x.n, 0); /* Inf / 0 */
      return from_special(a / b);
    case OP_MOD:
      if (x.d == 0 || ISNAN(b)) return make(0, 0);
      if (x.n == 0 || (x.n > 0) == (y.n > 0)) return make(x.n, x.d);
      return y;
    default:
      if (x.d == 0) return from_special(y.n == 0 && y.d != 0 ? a / 0.0 : a / b);
      if (ISNAN(b)) return make(0, 0);
      return make(x.n == 0 || (x.n > 0) == (y.n > 0) ? 0 : -1, 1);
    }
  }

#if !HAVE_INT128
  return arith_narrow(op, x, y, overflow);
#else
  wide a = x.n * y.d, b = y.n * x.d;
  switch (op) {
  case OP_ADD: return make(a + b, x.d * y.d);
  case OP_SUB: return make(a - b, x.d * y.d);
  case OP_MUL: return make(x.n * y.n, x.d * y.d);
  case OP_DIV:
    if (b == 0) return make(a, 0);
    return make(a, b);
  case OP_MOD:
    if (b == 0) return make(0, 0);
    return make(a - floor_div(a, b) * b, x.d * y.d);
  default:
    if (b == 0) return make(a, 0);
    return make(floor_div(a, b), 1);
  }
#endif
}

/* Writing ------------------------------------------------------------------ */

typedef struct {
  SEXP n, d;
  double *pn, *pd;
  int fits;     /* in integers */
  int overflow; /* of doubles */
} writer;

/* Leaves 2 objects protected */
static writer new_writer(R_xlen_t len) {
  writer w;
  w.n = PROTECT(Rf_allocVector(REALSXP, len));
  w.d = PROTECT(Rf_allocVector(REALSXP, len));
  w.pn = REAL(w.n);
  w.pd = REAL(w.d);
  w.fits = 1;
  w.overflow = 0;
  degraded = 0;
  return w;
}

static inline void put(writer *w, R_xlen_t i, frac x) {
  if (!x.na && (too_large(x.n) || too_large(x.d))) {
    w->overflow = 1;
    x.na = 1;
  }
  if (x.na) {
    w->pn[i] = w->pd[i] = NA_REAL;
    return;
  }
  if (x.n > INT_MAX || x.n < -INT_MAX || x.d > INT_MAX) w->fits = 0;
  w->pn[i] = (double) x.n;
  w->pd[i] = (double) x.d;
}

static SEXP finish(writer *w, int integer) {
  const char *names[] = {"n", "d", ""};
  SEXP out = PROTECT(Rf_mkNamed(VECSXP, names));
  if (integer && w->fits) {
    SET_VECTOR_ELT(out, 0, Rf_coerceVector(w->n, INTSXP));
    SET_VECTOR_ELT(out, 1, Rf_coerceVector(w->d, INTSXP));
  } else {
    SET_VECTOR_ELT(out, 0, w->n);
    SET_VECTOR_ELT(out, 1, w->d);
  }
  if (w->overflow)
    Rf_warningcall(R_NilValue, "NAs produced by fractions too large to store exactly");
  if (degraded) {
    degraded = 0;
    Rf_warningcall(R_NilValue,
                   "NAs produced by calculations too large for 64-bit integers");
  }
  UNPROTECT(3);
  return out;
}

/* Kernels ------------------------------------------------------------------ */

#define CHECK_INTERRUPT(i) if (((i) & 0xFFFFF) == 0xFFFFF) R_CheckUserInterrupt()

static R_xlen_t recycled(const fracs *x, const fracs *y) {
  if (x->len == y->len || y->len == 1) return x->len;
  if (x->len != 1) Rf_error("Internal error: incompatible sizes.");
  return y->len;
}

SEXP frac_arith(SEXP op_, SEXP n1, SEXP d1, SEXP n2, SEXP d2) {
  int op = Rf_asInteger(op_);
  fracs x = read_fracs(n1, d1), y = read_fracs(n2, d2);
  R_xlen_t len = recycled(&x, &y);
  writer w = new_writer(len);
  for (R_xlen_t i = 0; i < len; i++) {
    CHECK_INTERRUPT(i);
    put(&w, i, arith(op, get(&x, x.len == 1 ? 0 : i),
                     get(&y, y.len == 1 ? 0 : i), &w.overflow));
  }
  return finish(&w, x.in && y.in);
}

#if !HAVE_INT128
/* Compares a/b with c/d (b, d > 0) exactly with 64-bit integers, by their
 * continued fractions if the cross products are too large */
static int compare_narrow(wide a, wide b, wide c, wide d) {
  int lost = 0;
  wide l = mul(a, d, &lost), r = mul(c, b, &lost);
  if (!lost) return (l > r) - (l < r);
  if ((a < 0) != (c < 0)) return a < 0 ? -1 : 1;
  int sign = 1;
  if (a < 0) {
    a = -a;
    c = -c;
    sign = -1;
  }
  while (1) {
    wide p = a / b, q = c / d;
    if (p != q) return p > q ? sign : -sign;
    a -= p * b;
    c -= q * d;
    if (a == 0 || c == 0) return sign * ((a > 0) - (c > 0));
    /* a/b < c/d if and only if b/a > d/c */
    wide t = a;
    a = b;
    b = t;
    t = c;
    c = d;
    d = t;
    sign = -sign;
  }
}
#endif

/* -1, 0, 1 or NA_INTEGER */
static int compare(frac x, frac y) {
  if (x.na || y.na) return NA_INTEGER;
  if (x.d == 0 || y.d == 0) {
    double a = to_double(x), b = to_double(y);
    if (ISNAN(a) || ISNAN(b)) return NA_INTEGER;
    return (a > b) - (a < b);
  }
#if HAVE_INT128
  wide a = x.n * y.d, b = y.n * x.d;
  return (a > b) - (a < b);
#else
  return compare_narrow(x.n, x.d, y.n, y.d);
#endif
}

SEXP frac_compare(SEXP n1, SEXP d1, SEXP n2, SEXP d2) {
  fracs x = read_fracs(n1, d1), y = read_fracs(n2, d2);
  R_xlen_t len = recycled(&x, &y);
  SEXP out = PROTECT(Rf_allocVector(INTSXP, len));
  int *p = INTEGER(out);
  for (R_xlen_t i = 0; i < len; i++) {
    CHECK_INTERRUPT(i);
    p[i] = compare(get(&x, x.len == 1 ? 0 : i), get(&y, y.len == 1 ? 0 : i));
  }
  UNPROTECT(1);
  return out;
}

SEXP frac_reduce(SEXP n, SEXP d) {
  fracs x = read_fracs(n, d);
  writer w = new_writer(x.len);
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    put(&w, i, v.na ? v : make(v.n, v.d));
  }
  return finish(&w, x.in != NULL);
}

/* The same values with denominators `to`, or the position (from 1) of the first
 * which isn't exact */
SEXP frac_rescale(SEXP n, SEXP d, SEXP to_) {
  fracs x = read_fracs(n, d), to = read_fracs(to_, to_);
  R_xlen_t len = recycled(&x, &to);
  writer w = new_writer(len);
  for (R_xlen_t i = 0; i < len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, x.len == 1 ? 0 : i), t = get(&to, to.len == 1 ? 0 : i);
    if (v.na || t.na) v = FRAC_NA;
    else if (v.d != 0) {
      v = make(v.n, v.d);
      if (t.d % v.d != 0) {
        UNPROTECT(2);
        return Rf_ScalarReal((double) (i + 1));
      }
      /* Without 128-bit integers, a product which is lost is also too large */
      int lost = 0;
      v.n = mul(v.n, t.d / v.d, &lost);
      v.d = t.d;
      if (lost) {
        w.overflow = 1;
        v = FRAC_NA;
      }
    }
    put(&w, i, v);
  }
  return finish(&w, x.in && to.in);
}

/* Least common denominator in lowest terms, or NA if not representable */
SEXP frac_lcd(SEXP n, SEXP d) {
  fracs x = read_fracs(n, d);
  wide out = 1;
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    if (v.na || v.d == 0) continue;
    v = make(v.n, v.d);
    int lost = 0;
    out = mul(out, v.d / (wide) gcd((uwide) out, (uwide) v.d), &lost);
    if (lost || too_large(out)) return Rf_ScalarReal(NA_REAL);
  }
  return Rf_ScalarReal((double) out);
}

/* One step of a sum or product with a wide running total */
static frac accumulate(int op, frac s, frac v, int *overflow) {
  if (s.na || v.na) return FRAC_NA;
  if (s.d == 0 || v.d == 0) {
    double a = to_double(s), b = to_double(v);
    return from_special(op == OP_ADD ? a + b : a * b);
  }
  wide n, d, a, b;
  int bad;
  if (op == OP_ADD) {
    wide g = (wide) gcd((uwide) s.d, (uwide) v.d);
    wide sd = s.d / g, vd = v.d / g;
    bad = ckd_mul(&a, s.n, vd) | ckd_mul(&b, v.n, sd) | ckd_mul(&d, s.d, vd);
    bad = bad || ckd_add(&n, a, b);
  } else {
#if !HAVE_INT128
    v = make(v.n, v.d);
#endif
    frac p = make(s.n, v.d), q = make(v.n, s.d);
    bad = ckd_mul(&n, p.n, q.n) | ckd_mul(&d, p.d, q.d);
  }
  /* Most negative number can't be negated. Without 128-bit integers, totals
   * which are too large for 64 bits may still give results that fit. */
  if (bad || n == WIDE_MIN) {
    if (HAVE_INT128) *overflow = 1;
    else degraded = 1;
    return FRAC_NA;
  }
  return make(n, d);
}

/* Cumulative, or a single value divided by `by` */
SEXP frac_accumulate(SEXP op_, SEXP n, SEXP d, SEXP cumulative_, SEXP by_) {
  int op = Rf_asInteger(op_), cumulative = Rf_asLogical(cumulative_);
  fracs x = read_fracs(n, d);
  writer w = new_writer(cumulative ? x.len : 1);
  frac s = op == OP_ADD ? make(0, 1) : make(1, 1);
  /* A total which is too large stays NA, as do missing values */
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    s = accumulate(op, s, get(&x, i), &w.overflow);
    if (cumulative) put(&w, i, s);
  }
  if (!cumulative) {
    double by = Rf_asReal(by_);
    if (by != 1 && !s.na) {
      if (by == 0) s = make(0, 0);
      else {
        frac inv = {1, (wide) by, 0};
        s = accumulate(OP_MUL, s, inv, &w.overflow);
      }
    }
    put(&w, 0, s);
  }
  return finish(&w, x.in != NULL);
}

/* Totals of the numerators and denominators, as stored (so they don't overflow) */
SEXP frac_pool(SEXP n, SEXP d) {
  fracs x = read_fracs(n, d);
  writer w = new_writer(1);
  frac s = {0, 0, 0};
  int pos = 0, neg = 0, lost = 0;
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    if (v.na) {
      s = FRAC_NA;
      break;
    }
    if (v.d == 0) {
      pos |= v.n > 0;
      neg |= v.n < 0;
    }
    /* Without 128-bit integers, a total which is lost is also too large */
    s.n = add(s.n, v.n, &lost);
    s.d = add(s.d, v.d, &lost);
  }
  if (!s.na && (pos || neg)) s = make(pos - neg, 0);
  else if (!s.na && lost) {
    w.overflow = 1;
    s = FRAC_NA;
  }
  put(&w, 0, s);
  return finish(&w, x.in != NULL);
}

/* Positions (from 1) of the smallest (sign = 1) or largest (sign = -1)
 * elements so far. Missing values (or NaN) are selected once seen. */
SEXP frac_extreme(SEXP n, SEXP d, SEXP sign_, SEXP cumulative_) {
  int sign = Rf_asInteger(sign_), cumulative = Rf_asLogical(cumulative_);
  fracs x = read_fracs(n, d);
  SEXP out = PROTECT(Rf_allocVector(REALSXP, cumulative ? x.len : x.len > 0));
  double *p = REAL(out);
  R_xlen_t best = 0;
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac b = get(&x, best), v = get(&x, i);
    int b_nan = b.na || (b.n == 0 && b.d == 0);
    int v_nan = v.na || (v.n == 0 && v.d == 0);
    if (b_nan) {
      if (v.na && !b.na && !cumulative) best = i; /* NA over NaN */
    } else if (v_nan || sign * compare(v, b) < 0) {
      best = i;
    }
    if (cumulative) p[i] = (double) (best + 1);
  }
  if (!cumulative && x.len) p[0] = (double) (best + 1);
  UNPROTECT(1);
  return out;
}

enum { R_FLOOR = 1, R_CEILING, R_TRUNC, R_HALF_EVEN };

/* Round to multiples of 10^-digits, for digits between -17 and 15 */
SEXP frac_round(SEXP n, SEXP d, SEXP mode_, SEXP digits_) {
  int mode = Rf_asInteger(mode_);
  fracs x = read_fracs(n, d);
  const int *digits = INTEGER_RO(digits_);
  R_xlen_t nd = XLENGTH(digits_);
  writer w = new_writer(x.len);
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    if (v.na || v.d == 0) {
      put(&w, i, v.na ? v : make(v.n, 0));
      continue;
    }
    int k = digits[nd == 1 ? 0 : i];
    wide ten = 1;
    for (int j = 0; j < (k < 0 ? -k : k); j++) ten *= 10;
    wide a = v.n, b = v.d;
#if !HAVE_INT128
    /* Already a multiple of 10^-k */
    if (k >= 0 && ten % b == 0) {
      put(&w, i, make(a, b));
      continue;
    }
    int lost = 0;
    if (k > 0) a = mul(a, ten, &lost); else b = mul(b, ten, &lost);
    if (lost) {
      degraded = 1;
      put(&w, i, FRAC_NA);
      continue;
    }
#else
    if (k > 0) a *= ten; else b *= ten;
#endif
    wide q = floor_div(a, b), r = a - q * b;
    switch (mode) {
    case R_CEILING: q += r > 0; break;
    case R_TRUNC: q += r > 0 && a < 0; break;
    case R_HALF_EVEN:
      if (r > b - r || (r == b - r && q % 2 != 0)) q++;
      break;
    }
    /* Without 128-bit integers, a product which is lost is also too large */
    int lost_q = 0;
    if (k <= 0) q = mul(q, ten, &lost_q);
    if (lost_q) {
      w.overflow = 1;
      put(&w, i, FRAC_NA);
    } else {
      put(&w, i, k > 0 ? make(q, ten) : make(q, 1));
    }
  }
  return finish(&w, x.in != NULL);
}

/* The rounded value and its remainder, which order exactly */
SEXP frac_order(SEXP n, SEXP d) {
  fracs x = read_fracs(n, d);
  const char *names[] = {"q", "r", ""};
  SEXP out = PROTECT(Rf_mkNamed(VECSXP, names));
  SEXP q = Rf_allocVector(REALSXP, x.len);
  SET_VECTOR_ELT(out, 0, q);
  SEXP r = Rf_allocVector(REALSXP, x.len);
  SET_VECTOR_ELT(out, 1, r);
  double *pq = REAL(q), *pr = REAL(r);
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    double value = to_double(v);
    pq[i] = value;
    if (ISNAN(value)) pr[i] = value;
    else if (v.d == 0) pr[i] = 0;
    else pr[i] = fma(-value, (double) v.d, (double) v.n) / (double) v.d;
  }
  UNPROTECT(1);
  return out;
}

/* The first continued fraction convergent within a relative tolerance */
SEXP frac_convergent(SEXP x_, SEXP tol_, SEXP max_d_) {
  const double *x = REAL_RO(x_);
  double tol = Rf_asReal(tol_), max_d = Rf_asReal(max_d_);
  R_xlen_t len = XLENGTH(x_);
  writer w = new_writer(len);
  for (R_xlen_t i = 0; i < len; i++) {
    CHECK_INTERRUPT(i);
    if (ISNAN(x[i]) || !R_FINITE(x[i])) {
      put(&w, i, R_IsNA(x[i]) ? FRAC_NA : from_special(x[i]));
      continue;
    }
    double v = fabs(x[i]), rest = v;
    if (v > MAX_WHOLE) {
      w.overflow = 1;
      put(&w, i, FRAC_NA);
      continue;
    }
    double n0 = 0, d0 = 1, n1 = 1, d1 = 0;
    for (int j = 0; j < 64; j++) {
      double a = floor(rest);
      double n2 = a * n1 + n0, d2 = a * d1 + d0;
      if (j > 0 && (d2 > max_d || n2 > MAX_WHOLE)) break;
      n0 = n1; d0 = d1; n1 = n2; d1 = d2;
      if (fabs(v - n1 / d1) <= tol * v || rest == a) break;
      rest = 1 / (rest - a);
    }
    put(&w, i, make((wide) (x[i] < 0 ? -n1 : n1), (wide) d1));
  }
  return finish(&w, 0);
}

/* Closest to x (in lowest terms, with x.d > max_d >= 1) of denominators up to
 * max_d. Ties are the smaller denominator, then (if both are whole) towards zero. */
static frac closest(frac x, wide max_d) {
  wide a = x.n < 0 ? -x.n : x.n, b = x.d;
  wide n0 = 0, d0 = 1, n1 = 1, d1 = 0;
  /* Ends before b = 0, since the last convergent is x */
  while (1) {
    wide q = a / b, r = a - q * b;
    if (d0 + q * d1 > max_d) break;
    wide n2 = n0 + q * n1, d2 = d0 + q * d1;
    n0 = n1; d0 = d1; n1 = n2; d1 = d2;
    a = b; b = r;
  }
  /* The last convergent is b / (d1 * x.d) from x, on the other side to the
   * largest semiconvergent, and they are 1 / (d1 * d2) apart */
  wide k = (max_d - d0) / d1, n2 = n0 + k * n1, d2 = d0 + k * d1;
  if (d2 > x.d / (2 * b)) { /* 2 * b * d2 > x.d, without overflow */
    n1 = n2;
    d1 = d2;
  }
  frac out = {x.n < 0 ? -n1 : n1, d1, 0};
  return out;
}

SEXP frac_approx(SEXP n, SEXP d, SEXP max_d_) {
  fracs x = read_fracs(n, d);
  wide max_d = (wide) Rf_asReal(max_d_);
  writer w = new_writer(x.len);
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    if (!v.na) {
      v = make(v.n, v.d);
      if (v.d > max_d) v = closest(v, max_d);
    }
    put(&w, i, v);
  }
  return finish(&w, x.in != NULL);
}

/* Missing values are NA, and d = 1 is omitted */
SEXP frac_format(SEXP n, SEXP d) {
  fracs x = read_fracs(n, d);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, x.len));
  char buf[64];
  for (R_xlen_t i = 0; i < x.len; i++) {
    CHECK_INTERRUPT(i);
    frac v = get(&x, i);
    if (v.na) {
      SET_STRING_ELT(out, i, NA_STRING);
      continue;
    }
    if (v.d == 1) snprintf(buf, sizeof buf, "%lld", (long long) v.n);
    else snprintf(buf, sizeof buf, "%lld/%lld", (long long) v.n, (long long) v.d);
    SET_STRING_ELT(out, i, Rf_mkChar(buf));
  }
  UNPROTECT(1);
  return out;
}

// Checks the fields of a new fraction, of the same type and size, in one pass:
// 0 if valid, 1 if not whole numbers up to 2^53, 2 if not missing together, 3
// if the denominator is negative
SEXP frac_validate(SEXP n, SEXP d) {
  R_xlen_t len = XLENGTH(n);
  if (TYPEOF(n) == INTSXP) {
    const int *pn = INTEGER_RO(n), *pd = INTEGER_RO(d);
    for (R_xlen_t i = 0; i < len; i++) {
      if ((pn[i] == NA_INTEGER) != (pd[i] == NA_INTEGER)) return Rf_ScalarInteger(2);
      if (pd[i] != NA_INTEGER && pd[i] < 0) return Rf_ScalarInteger(3);
    }
  } else {
    const double *pn = REAL_RO(n), *pd = REAL_RO(d);
    const double max = 9007199254740992.0; // 2^53
    for (R_xlen_t i = 0; i < len; i++) {
      double a = pn[i], b = pd[i];
      int na = ISNA(a), nb = ISNA(b);
      if ((!na && !(fabs(a) <= max && a == trunc(a))) ||
          (!nb && !(fabs(b) <= max && b == trunc(b)))) {
        return Rf_ScalarInteger(1);
      }
      if (na != nb) return Rf_ScalarInteger(2);
      if (!nb && b < 0) return Rf_ScalarInteger(3);
    }
  }
  return Rf_ScalarInteger(0);
}

SEXP frac_has_int128(void) {
  return Rf_ScalarLogical(HAVE_INT128);
}

#define CALLDEF(name, n) {#name, (DL_FUNC) &name, n}

static const R_CallMethodDef call_entries[] = {
  CALLDEF(frac_arith, 5),
  CALLDEF(frac_compare, 4),
  CALLDEF(frac_reduce, 2),
  CALLDEF(frac_rescale, 3),
  CALLDEF(frac_lcd, 2),
  CALLDEF(frac_accumulate, 5),
  CALLDEF(frac_pool, 2),
  CALLDEF(frac_extreme, 4),
  CALLDEF(frac_round, 4),
  CALLDEF(frac_order, 2),
  CALLDEF(frac_convergent, 3),
  CALLDEF(frac_approx, 3),
  CALLDEF(frac_format, 2),
  CALLDEF(frac_validate, 2),
  CALLDEF(frac_has_int128, 0),
  {NULL, NULL, 0}
};

void R_init_rhind(DllInfo *dll) {
  R_registerRoutines(dll, NULL, call_entries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
