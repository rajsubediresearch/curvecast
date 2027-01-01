# Fits the growth curves: many starting points, then a local search in C (src/core.h).
# Taken from growthpredict-r 0.3.1, an R version of GrowthPredict (Chowell et al. 2024).

# One fitting problem. LB, UB, z0: full parameter vectors. logs: parameters searched in log10.
# couple = c(K, I0) positions keeps K above I0 when both are estimated.
.problem <- function(LB, UB, z0, logs, t, y, method, cond, ia, couple = NULL, gap = 0, model = list()) {
  y <- as.matrix(y)
  lg <- logs & UB > LB & LB > 0
  m <- modifyList(list(nstate = 1L, flag = 0L, idx = 0L, dif = 1L, y0 = 0, prior = 0, rtol = 1e-9, atol = 1e-11), model)
  joint <- !is.null(couple) && UB[couple[1]] > LB[couple[1]] && UB[couple[2]] > LB[couple[2]]
  L <- c(list(LB = as.double(LB), UB = as.double(UB), z0 = as.double(z0), lg = as.integer(lg), free = which(unname(UB > LB)) - 1L,
              lo = as.double(ifelse(lg, log10(pmax(LB, 1e-300)), LB)), hi = as.double(ifelse(lg, log10(pmax(UB, 1e-300)), UB)),
              jk = if (joint) couple[1] - 1L else -1L, ji = if (joint) couple[2] - 1L else -1L, gap = as.double(gap),
              t = as.double(t), y = as.double(y), ns = ncol(y), method = as.integer(method), cond = as.integer(cond), ia = as.integer(ia)),
         m[c("nstate", "flag", "idx", "dif", "y0", "prior", "rtol", "atol")])
  for (k in c("idx", "dif", "nstate", "flag")) L[[k]] <- as.integer(L[[k]])
  for (k in c("y0", "prior")) L[[k]] <- as.double(L[[k]])
  list(ptr = .Call(C_new, L), nfree = sum(UB > LB), method = method, names = names(LB), ia = ia,
       free = which(unname(UB > LB)), LB = LB, UB = UB)
}
.z <- function(pb, u) setNames(.Call(C_from_u, pb$ptr, as.double(u)), pb$names)
.u <- function(pb, z) .Call(C_to_u, pb$ptr, as.double(z))
.obj <- function(pb, u) .Call(C_obj, pb$ptr, as.double(u))
.curve <- function(pb, z, t) { x <- .Call(C_curve, pb$ptr, as.double(z), as.double(t)); if (!is.null(x)) names(x) <- c("curve", "states"); x }

# Latin hypercube, best of 50 by the maximin criterion
.lhs <- function(n, p) {
  best <- NULL; score <- -Inf
  for (k in 1:50) {
    X <- matrix(vapply(seq_len(p), function(j) (sample.int(n) - runif(n)) / n, numeric(n)), n, p)
    if (n < 2) return(X)
    s <- min(dist(X)); if (s > score) { best <- X; score <- s }
  }
  best
}

# Local fit from one point, in C. Least squares: Levenberg-Marquardt. Likelihoods: the same optimizer on
# Poisson deviance residuals, then Fisher scoring with the full likelihood. Absolute errors: Nelder-Mead at the end.
.local <- function(pb, u, step, direct = FALSE, maxit = 200L) {
  if (direct && pb$method %in% 3:5) {                # start in the full likelihood, to reach other optima too
    r <- .Call(C_lm, pb$ptr, as.double(u), 2L, step, maxit); if (is.finite(r$f)) return(r)
  }
  if (pb$method %in% c(0, 6) || length(setdiff(pb$free, pb$ia + 1:2)))
    w <- .Call(C_lm, pb$ptr, as.double(u), if (pb$method %in% c(0, 6)) 0L else 1L, step, maxit) else w <- list(u = u, f = 0, ok = TRUE)
  if (pb$method == 0 || !is.finite(w$f)) return(w)
  if (pb$method != 6) return(.Call(C_lm, pb$ptr, as.double(w$u), 2L, step, maxit))
  r <- list(u = w$u, f = .obj(pb, w$u), ok = FALSE); f <- function(v) if (any(v < 0 | v > 1)) 1e300 else min(.obj(pb, v), 1e300)
  for (k in 1:12) {                                  # restarted until a restart gains nothing more
    if (pb$nfree == 1) { d <- c(0.02, 0.005, 0.001, 2e-4)[k]; o <- optimize(f, c(max(0, r$u - d), min(1, r$u + d)), tol = 1e-9); o <- list(par = o$minimum, value = o$objective) }
    else o <- optim(r$u, f, method = "Nelder-Mead", control = list(maxit = 2 * maxit * pb$nfree, reltol = 1e-10))
    gain <- r$f - o$value; if (gain > 0) r[1:2] <- list(o$par, o$value)
    if (if (pb$nfree == 1) k == 4 else o$convergence == 0 && gain <= 1e-7 * abs(r$f)) { r$ok <- TRUE; break }
  }
  r
}

# The best k of n random points, by the starting misfit. With wide bounds most of the box is hopeless.
.screen <- function(pb, n, k) {
  X <- matrix(runif(n * pb$nfree), n); kind <- if (pb$method %in% c(0, 6)) 0L else 1L
  f <- apply(X, 1, function(u) .Call(C_lm, pb$ptr, as.double(u), kind, 1e-6, 0L)$f)
  X[order(f)[seq_len(k)], , drop = FALSE]
}

# How far above the best point a fit may end: 0.01 in the log-likelihood for counts, 1e-4 relative otherwise.
.fit_tol <- function(f, method) if (method %in% c(0, 6)) 1e-4 * max(1, abs(f)) else 0.01 + 100 * .Machine$double.eps * max(1, abs(f))

# nstarts points spread over the box, half as many screened ones, up to 3 near the seed, and the seed itself.
# Bootstrap refits (nstarts = 1) use one screened point, one near the seed and the seed.
# A converged fit counts only if no start, converged or not, found a point better by more than the tolerance.
# Otherwise the search is repeated from that point, up to 3 times.
.multistart <- function(pb, seed, nstarts, step = 1e-6, maxit = 200L) {
  q <- pb$nfree; best <- list(z = seed, f = NA, ok = TRUE)
  if (q == 0) { best$f <- .obj(pb, numeric(0)); best$agreement <- best$conv <- 1; return(best) }
  best <- list(z = seed, f = Inf, ok = FALSE, agreement = NA, conv = 0)
  for (attempt in 1:3) {
    U <- .u(pb, best$z); nj <- min(3, nstarts)
    ns <- ceiling(nstarts / 2)
    S <- rbind(if (nstarts > 0) .screen(pb, 30 * ns, ns), if (nstarts > 1) .lhs(nstarts, q),
               if (nj > 0) pmin(pmax(matrix(U, nj, q, byrow = TRUE) + 0.05 * rnorm(nj * q), 0), 1), U)
    both <- nstarts > 1 && pb$method %in% 3:5        # negative binomial: two routes from every point
    R <- lapply(seq_len(nrow(S)), function(i) .local(pb, S[i, ], step, i %% 2 == nrow(S) %% 2, maxit))
    if (both) R <- c(R, lapply(seq_len(nrow(S)), function(i) .local(pb, S[i, ], step, i %% 2 != nrow(S) %% 2, maxit)))
    f <- vapply(R, `[[`, 0, "f"); ok <- vapply(R, `[[`, NA, "ok") & is.finite(f); b <- which.min(f)
    if (is.finite(f[b]) && f[b] <= best$f) { best$f <- f[b]; best$z <- .z(pb, R[[b]]$u) }
    tol <- .fit_tol(best$f, pb$method); best$conv <- mean(ok)
    if (any(ok) && min(f[ok]) <= best$f + tol) { best$ok <- TRUE; if (sum(ok) > 1) best$agreement <- sum(ok & f <= best$f + tol) / sum(ok); break }
  }
  best
}

# One refit: up to 3 attempts on the same simulated data, with 1, 5 and 10 starts and more iterations in the last.
# fit(starts, step, maxit) fits, finish(r) returns what to keep. A refit that is not accepted gives its reason as text.
.refit <- function(fit, finish) {
  why <- ""
  for (k in 1:3) {
    r <- tryCatch({
      r <- fit(c(1, 5, 10)[k], c(1e-6, 1e-7, 1e-7)[k], c(200L, 200L, 400L)[k])
      if (!r$converged) "did not converge" else if (!all(is.finite(c(r$fval, r$P, r$curve)))) "non-finite curve" else c(finish(r), attempt = k)
    }, error = conditionMessage)
    if (is.list(r)) return(r)
    why <- r
  }
  why
}
.condition <- function(class, message, ...) structure(class = c(class, "error", "condition"), list(message = message, call = NULL, ...))
