#include "rle.h"
#include <R_ext/Rdynload.h>

#define CALLDEF(name, n) {#name, (DL_FUNC) &name, n}

static const R_CallMethodDef call_entries[] = {
  CALLDEF(rle_compress, 1),
  CALLDEF(rle_make, 3),
  CALLDEF(rle_runs, 1),
  CALLDEF(rle_expand, 1),
  CALLDEF(rle_fresh, 1),
  CALLDEF(rle_state, 1),
  CALLDEF(rle_touch, 3),
  CALLDEF(rle_peek, 1),
  CALLDEF(rle_coarsest2, 3),
  CALLDEF(rle_coarsest, 1),
  CALLDEF(rle_cumcoarsest, 1),
  CALLDEF(rle_cap, 2),
  CALLDEF(sigfig_round, 3),
  CALLDEF(sigfig_format, 2),
  CALLDEF(sigfig_arith, 4),
  CALLDEF(sigfig_add_round, 5),
  CALLDEF(sigfig_displayed_at, 4),
  CALLDEF(sigfig_is_na, 1),
  CALLDEF(sigfig_any_na, 1),
  CALLDEF(sigfig_dp_binary, 6),
  CALLDEF(sigfig_dp_math, 4),
  CALLDEF(sigfig_dp_cumprod, 3),
  CALLDEF(sigfig_extreme, 4),
  {NULL, NULL, 0}
};

void R_init_sigfig(DllInfo *dll) {
  rle_init_class(dll);
  round_init();
  precision_init();
  R_registerRoutines(dll, NULL, call_entries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
