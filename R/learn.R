# Models that learn from the whole history up to the forecast date, and not only from the window: the lasso on a series'
# own lags, the same with the lags of every series in the data (VAR lasso), and boosted trees trained on all series together.
# Each predicts the change from the latest value, with a separate model for every step ahead.

LEARN <- c("Lasso", "VAR lasso", "Boosted trees")
MIN_HISTORY <- 30

boost <- function(X, v, new, trees = 150, depth = 2, rate = 0.05, min = 10)
  .Call(C_boost, X + 0, as.double(v), apply(X, 2, order) - 1L, new + 0, as.integer(trees), as.integer(depth), rate, as.integer(min))

# Lasso. The penalty is the one that would have predicted best, each time learning from earlier rows and predicting later ones.
lasso <- function(X, v, new) {
  X <- X + 0; n <- nrow(X); cut <- unique(round(seq(max(12, n %/% 2), n, length.out = 5)))
  top <- max(abs(crossprod(scale(X), v - mean(v))), na.rm = TRUE) / n; lam <- top * 10^seq(0, -3, length.out = 40)
  at <- function(b, X) cbind(1, X) %*% b
  err <- do.call(rbind, lapply(seq_len(length(cut) - 1), function(i) { tr <- seq_len(cut[i]); te <- (cut[i] + 1):cut[i + 1]; v[te] - at(.Call(C_lasso, X[tr, , drop = FALSE], as.double(v[tr]), lam), X[te, , drop = FALSE]) }))
  k <- which.min(colMeans(err^2)); b <- .Call(C_lasso, X, as.double(v), lam[seq_len(k)])[, k]
  list(mu = drop(at(b, new)), r = err[, k], b = b[-1])
}

# hist: matrix of all series up to the forecast date, the one to forecast first. n: length of the window, for the fitted values.
fit_learn <- function(model, hist, n, h, freq) {
  hist <- hist[(lead_na(hist[, 1]) + 1):nrow(hist), , drop = FALSE]; N <- nrow(hist)
  if (N < MIN_HISTORY) stop("needs at least ", MIN_HISTORY, " values up to the forecast date")
  if (model == "Lasso") hist <- hist[, 1, drop = FALSE]
  hist <- hist[, seq_len(ncol(hist)) == 1 | (colMeans(is.na(hist)) < 0.5 & apply(hist, 2, function(x) length(unique(x)) > 2)), drop = FALSE]
  if (model == "VAR lasso" && ncol(hist) < 2) stop("needs at least two series in the data")
  tr <- if (all(hist >= 0, na.rm = TRUE)) list(f = sqrt, g = function(z) pmax(z, 0)^2) else list(f = identity, g = identity)
  Z <- apply(tr$f(hist), 2, function(z) { i <- which(!is.na(z)); stats::approx(i, z[i], seq_len(N), rule = 2)$y })
  sc <- apply(Z, 2, stats::sd) + 1e-9; Z <- Z / rep(sc, each = N)
  p <- if (freq == "day") 8 else 4; d <- rbind(0, diff(Z)); K <- ncol(Z)      # the latest value and the last p - 1 changes
  X <- do.call(cbind, c(list(Z), lapply(seq_len(p - 1) - 1, function(k) rbind(matrix(0, k, K), d[seq_len(N - k), , drop = FALSE]))))
  W <- if (season_ok(freq, N)) {      # a smooth cycle (yearly, or weekly for daily data) once two of them have been seen
    a <- 2 * pi * seq_len(N) / FREQ_SEASON[[freq]]; cbind(sin(a), cos(a), sin(2 * a), cos(2 * a)) }
  rows <- p:N; win <- (N - n + 1):N; q <- matrix(NA, h, length(QL)); used <- 0
  for (k in seq_len(h)) {
    i <- p:(N - k)
    if (model == "Boosted trees") {
      own <- function(j, i) cbind(X[i, j + K * (seq_len(p) - 1), drop = FALSE], W[i, , drop = FALSE]); t <- rep(i, K)
      A <- do.call(rbind, lapply(seq_len(K), own, i)); v <- as.numeric(Z[i + k, ] - Z[i, ]); cut <- stats::quantile(i, 0.7); a <- t <= cut - k; te <- t > cut
      r <- v[te] - boost(A[a, , drop = FALSE], v[a], A[te, , drop = FALSE]); now <- own(1, if (k == 1) pmax(win, p) else N); mu <- boost(A, v, now)
    } else { A <- cbind(X, W); m <- lasso(A[i, , drop = FALSE], Z[i + k, 1] - Z[i, 1], A[if (k == 1) pmax(win, p) else N, , drop = FALSE]); mu <- m$mu; r <- m$r; used <- max(used, sum(m$b != 0)) }
    if (k == 1) fitted <- tr$g((Z[pmax(win, p), 1] + mu) * sc[1])
    q[k, ] <- tr$g((Z[N, 1] + mu[length(mu)] + stats::quantile(c(r, -r), QL, names = FALSE)) * sc[1])
  }
  fitted <- c(NA, fitted[-n])      # the forecast for a date is made one step before it
  list(q = q, fitted = fitted, k = NA, aicc = NA, learned = list(N = N, used = used, of = ncol(X) + NCOL(W) * !is.null(W), season = !is.null(W)),
       spec = paste0(switch(model, Lasso = "Lasso on its own ", `VAR lasso` = paste("Lasso on", K, "series and their "), paste("150 small trees on", K, "series and their ")), p, " latest values, ", N, " dates"))
}

# All series of a data set as a matrix, the chosen one first
all_series <- function(d, series) { M <- as.matrix(as.data.frame(d$y, check.names = FALSE, optional = TRUE)); colnames(M) <- names(d$y); M[, c(series, setdiff(names(d$y), series)), drop = FALSE] }

explain_learn <- function(f) { w <- f$learned
  how <- switch(f$model, Lasso = "A regression of the coming change on the series' own latest values. The lasso sets coefficients that do not help to zero.",
    `VAR lasso` = "A regression of the coming change on the latest values of every series in the data, so one place can help to predict another. The lasso sets coefficients that do not help to zero.",
    "Many small decision trees, each correcting the ones before it, trained on all series together.")
  paste0(how, if (f$model != "Boosted trees") paste0(" It kept at most ", w$used, " of ", w$of, " here."), " It learned from ", w$N, " dates, not only from the window", if (w$season) ", and includes a seasonal pattern", ". Its intervals come from errors on later dates than those it learned from.") }
