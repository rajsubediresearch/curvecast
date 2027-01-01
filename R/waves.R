# Several overlapping waves. The expected value is a sum of logistic growth curves, each with its own size and midpoint and
# one shared growth rate, after the sub-epidemic idea of Chowell and colleagues. Fits with 1 to 4 waves are combined by AICc.
# Parameters p: log sizes, midpoints, log growth rate.

MAX_WAVES <- 4

# Expected new cases at times t from each wave (columns), or their sum with its derivatives
wave_parts <- function(p, t) { K <- (length(p) - 1) / 2; z <- exp(p[2 * K + 1]) * outer(c(t[1] - 1, t), p[K + 1:K], "-")
  list(K = K, z = z, n = length(t), S = exp(p[1:K]), r = exp(p[2 * K + 1]), step = function(a) a[-1, , drop = FALSE] - a[-nrow(a), , drop = FALSE]) }
waves_by <- function(p, t) { w <- wave_parts(p, t); w$step(stats::plogis(w$z)) * rep(w$S, each = w$n) }
wave_mean <- function(p, t) rowSums(waves_by(p, t))
wave_jac <- function(p, t) { w <- wave_parts(p, t); E <- rep(w$S, each = w$n); d <- stats::dlogis(w$z)
  cbind(w$step(stats::plogis(w$z)) * E, -w$step(d) * E * w$r, rowSums(w$step(w$z * d) * E)) }

# Least squares (normal) or Poisson likelihood, by damped Gauss-Newton steps inside bounds. A weak prior keeps the size of a
# wave that has barely begun from running away: log size ~ N(prior$m, 1 / prior$w).
wave_fit <- function(p, y, t, pois, box, prior, maxit = 40) {
  ok <- !is.na(y); Y <- y[ok]; eps <- 1e-3 * mean(Y) + 1e-9; K <- (length(p) - 1) / 2; W <- c(rep(prior$w, K), rep(0, K + 1)); lo <- box$lo; hi <- box$hi
  mean_at <- function(p) wave_mean(p, t)[ok] + eps
  obj <- function(p, mu) sum(W * (p - prior$m)^2) + if (pois) 2 * sum(mu - Y - ifelse(Y > 0, Y * log(mu / Y), 0)) else sum((Y - mu)^2)
  p <- pmin(pmax(p, lo), hi); mu <- mean_at(p); o <- obj(p, mu); lam <- 0.01
  for (i in seq_len(maxit)) {
    J <- wave_jac(p, t)[ok, , drop = FALSE]; v <- if (pois) 1 / mu else rep(1, length(Y))
    g <- drop(crossprod(J, v * (Y - mu))) - W * (p - prior$m); H <- crossprod(J, v * J) + diag(W, length(p))
    free <- !((p <= lo & g < 0) | (p >= hi & g > 0)); if (!any(free)) break
    better <- FALSE
    for (k in 1:12) {
      A <- H[free, free, drop = FALSE]; s <- tryCatch(solve(A + diag(lam * (diag(A) + 1e-8 * max(diag(A))) + 1e-12, sum(free)), g[free]), error = function(e) NULL)
      if (!is.null(s)) { q <- p; q[free] <- p[free] + pmin(pmax(s, -3), 3); q <- pmin(pmax(q, lo), hi); m <- mean_at(q); new <- obj(q, m); if (is.finite(new) && new < o) { better <- TRUE; break } }
      lam <- lam * 5
    }
    if (!better) break
    gain <- (o - new) / (o + 1e-9); p <- q; mu <- m; o <- new; lam <- max(lam / 10, 1e-7); if (gain < 1e-6) break
  }
  list(p = p, obj = o)
}

fit_waves <- function(y, h, freq, o) {
  if (any(y < 0, na.rm = TRUE)) stop("growth curves need values of 0 or more")
  if (sum(y > 0, na.rm = TRUE) < 4) stop("too few values above zero for a growth curve")
  fam <- o$family; pois <- fam != "normal"; if (pois) y <- round(y)
  n <- length(y); t <- seq_len(n); ok <- !is.na(y); Y <- y[ok]; N <- length(Y); s <- sum(Y); floor <- 1e-3 * mean(Y) + 1e-9
  mu_at <- function(p, t) pmax(wave_mean(p, t), floor)
  # spread: a in variance = mean * (1 + a) for counts, the variance itself for normal errors
  draw <- function(mu, a) { N <- length(mu); switch(fam, nb = stats::rnbinom(N, mu = mu, size = mu / a), poisson = stats::rpois(N, mu), normal = stats::rnorm(N, mu, sqrt(a))) }
  nll <- function(a, mu) -sum(switch(fam, nb = stats::dnbinom(Y, mu = mu, size = mu / a, log = TRUE), poisson = stats::dpois(Y, mu, log = TRUE), normal = stats::dnorm(Y, mu, sqrt(a), log = TRUE)))
  fits <- list(); p <- NULL; phi <- if (pois) 1 else stats::var(Y)
  for (K in seq_len(MAX_WAVES)) {
    k <- 2 * K + 1 + (fam != "poisson"); if (N - k - 1 < 3) break
    box <- list(lo = c(rep(log(s / 1e3), K), rep(-n / 2, K), log(1 / n)), hi = c(rep(log(50 * s), K), rep(1.5 * n, K), log(1.5)))
    prior <- function(phi) list(w = phi / 1.5^2, m = c(rep(log(s / K), K), rep(0, K + 1)))
    # the previous fit plus one more wave, tried at several places
    starts <- if (K == 1) lapply(seq(1, n, length.out = 5), function(m) c(log(s), m, log(4 / n))) else
      lapply(seq(0, n + 2, length.out = 8), function(m) c(p[1:(K - 1)], log(s / 4), p[K:(2 * K - 2)], m, p[2 * K - 1]))
    tries <- lapply(starts, wave_fit, y, t, pois, box, prior(phi), 12); p <- tries[[which.min(vapply(tries, `[[`, 0, "obj"))]]$p
    for (i in 1:2) { mu <- mu_at(p, t)[ok]; phi <- sum((Y - mu)^2 / if (pois) mu else 1) / (N - k + 1); if (pois) phi <- max(1, phi); p <- wave_fit(p, y, t, pois, box, prior(phi))$p }
    mu <- mu_at(p, t); a <- switch(fam, nb = exp(stats::optimize(function(u) nll(exp(u), mu[ok]), log(c(1e-4, 1e4)))$minimum), poisson = 0, normal = mean((Y - mu[ok])^2) + 1e-12)
    fits[[K]] <- list(p = p, a = a, mu = mu, k = k, box = box, prior = prior(if (pois) 1 + a else a), aicc = 2 * nll(a, mu[ok]) + 2 * k + 2 * k * (k + 1) / (N - k - 1))
  }
  if (!length(fits)) stop("too few values for a growth curve")
  a <- vapply(fits, `[[`, 0, "aicc"); w <- exp(-(a - min(a)) / 2); w <- w / sum(w); best <- fits[[which.max(w)]]
  # Refit to simulated copies, as many from each number of waves as its weight, and draw 20 futures from each
  nb <- round(w * o$B); nb[which.max(w)] <- max(1, nb[which.max(w)])
  sims <- do.call(cbind, lapply(which(nb > 0), function(j) { f <- fits[[j]]
    do.call(cbind, lapply(seq_len(nb[j]), function(b) { yb <- draw(f$mu, f$a); yb[!ok] <- NA
      matrix(draw(rep(mu_at(wave_fit(f$p, yb, t, pois, f$box, f$prior, 8)$p, n + seq_len(h)), 20), f$a), h) })) }))
  # Evidence for a new wave: the weight of fits where one wave has yet to peak while an earlier one is past its peak
  rising <- vapply(fits, function(f) { K <- (length(f$p) - 1) / 2; m <- f$p[K + 1:K]; now <- waves_by(f$p, t)[n, ]; any(m > n & now > 0.1 * sum(now)) && any(m < n - 1) }, NA)
  fitted <- drop(vapply(fits, `[[`, numeric(n), "mu") %*% w)
  list(q = sim_q(sims), fitted = fitted, resid = (y - fitted) / switch(fam, normal = 1, sqrt(fitted * (1 + best$a))), k = best$k, aicc = best$aicc,
       spec = paste0("Sum of ", plural(which.max(w), "logistic wave"), ", ", c(nb = "negative binomial", poisson = "Poisson", normal = "normal")[[fam]], " counts"),
       waves = list(p = best$p, weights = w, new = sum(w[rising])))
}

NEW_WAVE <- 0.5      # in simulations without a second wave this raised a false alarm about 2% of the time

explain_waves <- function(f, u) {
  w <- f$waves; K <- seq_along(w$weights); use <- w$weights >= 0.01; K1 <- which.max(w$weights); m <- sort(w$p[K1 + seq_len(K1)]); n <- length(f$fitted)
  at <- function(d) if (d < 0.5 && d > -0.5) "now" else if (d < 0) paste(plural(round(-d), u), "ago") else paste("about", plural(round(d), u), "ahead")
  paste0("Adds up overlapping waves that share one growth rate. Weight of the evidence: ", paste0(vapply(K[use], function(k) plural(k, "wave"), ""), " ", round(100 * w$weights[use]), "%", collapse = ", "),
         ". In the best fit, ", if (K1 == 1) "the wave peaks " else "the waves peak ", paste(vapply(m - n, at, ""), collapse = ", "), ".",
         if (w$new >= NEW_WAVE) " Possible new wave: part of the recent rise is not explained by the earlier wave. How large it will get is very uncertain." else " No clear sign of a new wave, but a wave can be missed early on.")
}
