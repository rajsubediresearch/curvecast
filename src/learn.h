/* Small learners for forecasting: the lasso by coordinate descent, and boosted regression trees. */
#include <float.h>
#include <string.h>

/* min 1/(2n) |y - b0 - X b|^2 + lambda |b|, on standardised columns, for a decreasing vector of lambda.
   Returns (p + 1) x length(lambda): intercept first, coefficients on the original scale. */
static SEXP c_lasso(SEXP X_, SEXP y_, SEXP lam_) {
  int n = nrows(X_), p = ncols(X_), L = length(lam_);
  SEXP out = PROTECT(allocMatrix(REALSXP, p + 1, L));
  double *Z = (double *) R_alloc((size_t) n * p, sizeof(double)), *G = (double *) R_alloc((size_t) p * p, sizeof(double));
  double *m = (double *) R_alloc(4 * (size_t) p, sizeof(double)), *s = m + p, *b = s + p, *g = b + p, ym = 0, yy = 0;
  for (int i = 0; i < n; i++) ym += REAL(y_)[i] / n;
  for (int i = 0; i < n; i++) yy += (REAL(y_)[i] - ym) * (REAL(y_)[i] - ym) / n;
  for (int j = 0; j < p; j++) {
    double *x = REAL(X_) + (size_t) n * j, *z = Z + (size_t) n * j; m[j] = s[j] = b[j] = g[j] = 0;
    for (int i = 0; i < n; i++) m[j] += x[i] / n;
    for (int i = 0; i < n; i++) s[j] += (x[i] - m[j]) * (x[i] - m[j]) / n;
    s[j] = sqrt(s[j]);
    for (int i = 0; i < n; i++) { z[i] = s[j] > 1e-10 ? (x[i] - m[j]) / s[j] : 0; g[j] += z[i] * (REAL(y_)[i] - ym) / n; }
    for (int k = 0; k <= j; k++) { double u = 0, *w = Z + (size_t) n * k; for (int i = 0; i < n; i++) u += z[i] * w[i]; G[(size_t) p * j + k] = G[(size_t) p * k + j] = u / n; }
  }
  /* g holds Z'(y - Zb)/n, kept up to date from the cross-products G */
  for (int l = 0; l < L; l++) {
    double lam = REAL(lam_)[l], *o = REAL(out) + (size_t) (p + 1) * l;
    for (int it = 0; it < 20000; it++) {
      double big = 0;
      for (int j = 0; j < p; j++) if (s[j] > 1e-10) {
        double u = g[j] + b[j], d; u = u > lam ? u - lam : u < -lam ? u + lam : 0; d = u - b[j];
        if (d != 0) { double *c = G + (size_t) p * j; b[j] = u; for (int k = 0; k < p; k++) g[k] -= d * c[k]; if (d * d > big) big = d * d; }
      }
      if (big <= 1e-10 * yy) break;
    }
    R_CheckUserInterrupt(); o[0] = ym;
    for (int j = 0; j < p; j++) { o[j + 1] = s[j] > 1e-10 ? b[j] / s[j] : 0; o[0] -= o[j + 1] * m[j]; }
  }
  UNPROTECT(1); return out;
}

/* Boosted trees for squared error: grows `trees` trees of the given depth, each fitted to the current residuals and shrunk.
   ord: for every column of X, the row numbers (from 0) in increasing order. Returns predictions for the rows of Xnew. */
static SEXP c_boost(SEXP X_, SEXP y_, SEXP ord_, SEXP new_, SEXP trees_, SEXP depth_, SEXP rate_, SEXP min_) {
  int n = nrows(X_), p = ncols(X_), q = nrows(new_), D = asInteger(depth_), M = 1 << D, min = asInteger(min_), *ord = INTEGER(ord_);
  double *X = REAL(X_), *N = REAL(new_), rate = asReal(rate_), ym = 0;
  SEXP out = PROTECT(allocVector(REALSXP, q));
  double *r = (double *) R_alloc(n, sizeof(double)), *S = (double *) R_alloc(6 * M, sizeof(double)), *sl = S + M, *last = S + 2 * M, *gain = S + 3 * M, *cut = S + 4 * M, *val = S + 5 * M;
  int *a = (int *) R_alloc(n + q + 3 * M, sizeof(int)), *an = a + n, *c = an + q, *cl = c + M, *var = c + 2 * M;
  for (int i = 0; i < n; i++) ym += REAL(y_)[i] / n;
  for (int i = 0; i < n; i++) r[i] = REAL(y_)[i] - ym;
  for (int i = 0; i < q; i++) REAL(out)[i] = ym;
  for (int t = 0; t < asInteger(trees_); t++) {
    memset(a, 0, (n + q) * sizeof(int));
    for (int d = 0; d <= D; d++) {
      for (int k = 0; k < M; k++) { S[k] = gain[k] = 0; c[k] = 0; var[k] = -1; }
      for (int i = 0; i < n; i++) { S[a[i]] += r[i]; c[a[i]]++; }
      if (d == D) break;
      for (int j = 0; j < p; j++) {
        double *x = X + (size_t) n * j; for (int k = 0; k < M; k++) { sl[k] = 0; cl[k] = 0; }
        for (int u = 0; u < n; u++) {
          int i = ord[(size_t) n * j + u], k = a[i];
          if (cl[k] >= min && c[k] - cl[k] >= min && x[i] > last[k]) {
            double sr = S[k] - sl[k], g = sl[k] * sl[k] / cl[k] + sr * sr / (c[k] - cl[k]) - S[k] * S[k] / c[k];
            if (g > gain[k] + 1e-12) { gain[k] = g; var[k] = j; cut[k] = (x[i] + last[k]) / 2; }
          }
          sl[k] += r[i]; cl[k]++; last[k] = x[i];
        }
      }
      for (int i = 0; i < n; i++) { int k = a[i]; a[i] = 2 * k + (var[k] >= 0 && X[(size_t) n * var[k] + i] > cut[k]); }
      for (int i = 0; i < q; i++) { int k = an[i]; an[i] = 2 * k + (var[k] >= 0 && N[(size_t) q * var[k] + i] > cut[k]); }
    }
    for (int k = 0; k < M; k++) val[k] = c[k] ? rate * S[k] / c[k] : 0;
    for (int i = 0; i < n; i++) r[i] -= val[a[i]];
    for (int i = 0; i < q; i++) REAL(out)[i] += val[an[i]];
  }
  UNPROTECT(1); return out;
}
