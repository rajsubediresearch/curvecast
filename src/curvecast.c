/* The compiled parts, registered for R: growth curves (engine of growthpredict-r), lasso and boosted trees */
#include "growth.h"
#include "learn.h"
#include <R_ext/Rdynload.h>
static const R_CallMethodDef calls[] = {
  {"new", (DL_FUNC) &qe_new, 1}, {"from_u", (DL_FUNC) &qe_from_u, 2}, {"to_u", (DL_FUNC) &qe_to_u, 2},
  {"obj", (DL_FUNC) &qe_obj, 2}, {"lm", (DL_FUNC) &qe_lm, 5}, {"curve", (DL_FUNC) &qe_curve, 3},
  {"lasso", (DL_FUNC) &c_lasso, 3}, {"boost", (DL_FUNC) &c_boost, 8}, {NULL, NULL, 0}};
void R_init_curvecast(DllInfo *dll) { R_registerRoutines(dll, NULL, calls, NULL, NULL); R_useDynamicSymbols(dll, FALSE); }
