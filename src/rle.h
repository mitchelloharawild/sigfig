#ifndef SIGFIG_RLE_H
#define SIGFIG_RLE_H

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

/* A view of the run table of a compact (non-stale) RLE vector. */
typedef struct {
  R_xlen_t k;          /* number of runs */
  const int *values;
  const int *iends;    /* cumulative run ends: one of iends / dends is NULL */
  const double *dends;
} rle_table;

static R_INLINE R_xlen_t rle_end(const rle_table *t, R_xlen_t j) {
  return t->iends ? (R_xlen_t) t->iends[j] : (R_xlen_t) t->dends[j];
}

/* Is x an RLE vector whose run table can be trusted? */
Rboolean rle_is_compact(SEXP x);

/* Iterates over the runs of *any* integer vector: compact RLEs by their run
 * table, all other integers by scanning. The vector must stay protected. */
typedef struct {
  R_xlen_t n, pos;     /* total size, and start of the next run */
  rle_table tab;
  R_xlen_t j;
  const int *dense;    /* NULL when iterating over a run table */
} rle_iter;

void rle_iter_init(rle_iter *it, SEXP x);

/* Obtains the next run. Its end (exclusive) is it->pos. FALSE if finished. */
static R_INLINE Rboolean rle_iter_next(rle_iter *it, int *value) {
  if (it->pos >= it->n) return FALSE;
  if (it->dense) {
    R_xlen_t i = it->pos;
    int v = it->dense[i++];
    while (i < it->n && it->dense[i] == v) i++;
    *value = v;
    it->pos = i;
  } else {
    *value = it->tab.values[it->j];
    it->pos = rle_end(&it->tab, it->j);
    it->j++;
  }
  return TRUE;
}

/*
 * Accumulates runs of a vector of known size (see rle.c). builder_init()
 * leaves one object on the protect stack, and builder_finish() returns the
 * result (unprotected: that slot remains on the stack).
 */
typedef struct {
  R_xlen_t n, pos, k, cap, max_k;
  int *val;
  R_xlen_t *end;
  int *dense;
  SEXP out;
  PROTECT_INDEX ipx;
  const void *vmax;
} rle_builder;

void builder_init(rle_builder *b, R_xlen_t n, int force);
void builder_to_dense(rle_builder *b);
void builder_grow(rle_builder *b);
SEXP builder_finish(rle_builder *b, int force);
void builder_add_block(rle_builder *b, const int *buf, R_xlen_t len);

static R_INLINE void builder_add(rle_builder *b, int v, R_xlen_t len) {
  if (len <= 0) return;
  if (len > b->n - b->pos) error("internal error: run table exceeds its size");
  if (!b->dense) {
    if (b->k && b->val[b->k - 1] == v) {
      b->end[b->k - 1] = (b->pos += len);
      return;
    }
    if (b->k < b->max_k) {
      if (b->k == b->cap) builder_grow(b);
      b->val[b->k] = v;
      b->end[b->k] = (b->pos += len);
      b->k++;
      return;
    }
    builder_to_dense(b);
  }
  int *d = b->dense + b->pos;
  for (R_xlen_t i = 0; i < len; i++) d[i] = v;
  b->pos += len;
}

void rle_init_class(DllInfo *dll);

SEXP rle_compress(SEXP x);
SEXP rle_make(SEXP values, SEXP lengths, SEXP force);
SEXP rle_runs(SEXP x);
SEXP rle_expand(SEXP x);
SEXP rle_fresh(SEXP x);
SEXP rle_state(SEXP x);
SEXP rle_touch(SEXP x, SEXP i, SEXP value);
SEXP rle_peek(SEXP x);
SEXP rle_coarsest2(SEXP x, SEXP y, SEXP size);
SEXP rle_coarsest(SEXP x);
SEXP rle_cumcoarsest(SEXP x);
SEXP rle_cap(SEXP x, SEXP cap);

void round_init(void);
/* x rounded to p decimal places (NA: unchanged), as displayed */
double round_dp(double x, int p);
SEXP sigfig_round(SEXP x, SEXP dp, SEXP size);
SEXP sigfig_format(SEXP x, SEXP dp);
SEXP sigfig_arith(SEXP op, SEXP x, SEXP y, SEXP size);
SEXP sigfig_add_round(SEXP op, SEXP x, SEXP y, SEXP dp, SEXP size);
SEXP sigfig_displayed_at(SEXP x, SEXP dp, SEXP kind, SEXP value);
SEXP sigfig_is_na(SEXP x);
SEXP sigfig_any_na(SEXP x);

void precision_init(void);
SEXP sigfig_dp_binary(SEXP op, SEXP x, SEXP dpx, SEXP y, SEXP dpy, SEXP value);
SEXP sigfig_dp_math(SEXP op, SEXP x, SEXP dp, SEXP value);
SEXP sigfig_dp_cumprod(SEXP x, SEXP dp, SEXP value);
SEXP sigfig_extreme(SEXP x, SEXP dp, SEXP is_max, SEXP cumulative);

#endif
