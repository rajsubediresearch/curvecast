# Growth curves as forecast models. They describe one epidemic wave: growth, a peak and a final size.

GROWTH <- c(GGM = 0, Logistic = 3, Richards = 4, Gompertz = 5, `Gen. logistic` = 1, `Gen. Richards` = 2)

# Fit, then refit to B simulated copies of the data and draw 20 future observations from each (parametric bootstrap).
# The model describes cumulative counts; it is fitted to the counts per time step.
fit_growth_curve <- function(model, y, h, freq, o) {
  n <- length(y); flag <- GROWTH[[model]]
  if (anyNA(y)) stop("growth curves need a window without missing values")
  if (any(y < 0)) stop("growth curves need values of 0 or more")
  if (sum(y > 0) < 4) stop("too few values above zero for a growth curve")
  method <- c(normal = 0, poisson = 1, nb = 3)[[o$family]]; if (method > 0) y <- round(y)
  d <- cbind(seq_len(n) - 1, y); fixed <- y[1] > 0                  # the curve starts at the first value unless that is zero
  fit <- fit_growth(d, flag, method, fixI0 = fixed, horizon = h)
  if (!fit$converged) stop("the fit did not converge")
  cond <- fit$conditioned; alpha <- fit$P[["alpha"]]
  s2 <- if (method == 0) sum((y - fit$fitcurve)^2) / (n - cond - fit$nfree) else NA
  draw <- function(mu, a) { N <- length(mu); switch(o$family, normal = mu + stats::rnorm(N, 0, sqrt(s2)), poisson = stats::rpois(N, mu),
                                                     nb = stats::rnbinom(N, size = pmax(mu, 1e-12) / a, mu = mu)) }          # variance = mean * (1 + alpha)
  boot <- lapply(seq_len(o$B), function(j) {
    b <- draw(fit$fitcurve, alpha); if (cond) b[1] <- y[1]
    .refit(function(k, step, maxit) fit_growth(cbind(d[, 1], b), flag, method, cond, k, h, seed = fit$P, LB = fit$LB, UB = fit$UB, step = step, maxit = maxit),
           function(r) { mu <- rep(r$curve[n + seq_len(h)], 20); list(P = r$P, sims = matrix(draw(mu, r$P[["alpha"]]), h)) })
  })
  ok <- vapply(boot, is.list, NA)
  if (mean(ok) < 0.95) stop("only ", sum(ok), " of ", o$B, " bootstrap refits worked")
  P <- do.call(rbind, lapply(boot[ok], `[[`, "P")); free <- fit$UB > fit$LB
  ci <- apply(P, 2, stats::quantile, c(0.025, 0.975), names = FALSE)
  size <- function(p) switch(as.character(flag), "0" = Inf, "5" = p[["I0"]] * exp(p[["r"]] / p[["a"]]), p[["K"]])
  sz <- c(size(fit$P), stats::quantile(apply(P, 1, size), c(0.025, 0.975), names = FALSE))
  a <- tryCatch(growth_aicc(fit$fval, n, fit$nfree, method, cond)[["AICc"]], error = function(e) NA_real_)
  res <- (y - fit$fitcurve) / switch(o$family, normal = 1, poisson = sqrt(pmax(fit$fitcurve, 1e-9)), nb = sqrt(pmax(fit$fitcurve, 1e-9) * (1 + alpha)))
  if (cond) res[1] <- NA
  top <- which.max(fit$curve)
  list(q = sim_q(do.call(cbind, lapply(boot[ok], `[[`, "sims"))), fitted = fit$fitcurve, resid = res, k = fit$nfree + (method == 0), aicc = a,
       spec = paste0(c(GGM = "Generalized growth", Logistic = "Logistic", Richards = "Richards", Gompertz = "Gompertz", `Gen. logistic` = "Generalized logistic",
                       `Gen. Richards` = "Generalized Richards")[[model]], " curve, ", c(nb = "negative binomial", poisson = "Poisson", normal = "normal")[[o$family]], " counts"),
       note = if (flag == 0 && mean(y[n - 0:2]) < 0.75 * max(stats::filter(y, rep(1 / 3, 3)), na.rm = TRUE)) "The data have already turned down and this curve cannot, so do not use it here." else
         if (any(fit$atUB[c(1, 3, 4)] & free[c(1, 3, 4)])) "An estimate sits at the edge of its allowed range, so the data do not pin this curve down.",
       curve = list(params = data.frame(parameter = PARAM_NAMES, estimate = fit$P, lower = ci[1, ], upper = ci[2, ], row.names = NULL)[free, ],
                    size = sz, so_far = sum(y), peak = if (flag > 0) if (top < n + h) top - n else Inf))
}

explain_growth <- function(f, u) {
  g <- f$curve; num <- function(x) ifelse(x >= 1e9, "over a billion", format(signif(x, 2), big.mark = ",", scientific = FALSE, trim = TRUE)); p <- g$params
  if (is.null(g$peak)) {
    v <- p$estimate[p$parameter == "p"]
    return(paste0("Early growth without a peak, so use it only while counts are rising. Its growth scaling is ", sprintf("%.2f", v), " (1 = exponential, below 1 = slower), and it never turns down."))
  }
  when <- if (g$peak <= 0) { if (g$peak == 0) paste("at the last", u, "of the window") else paste(plural(-g$peak, u), "before the end of the window") } else
    if (is.finite(g$peak)) paste("about", plural(g$peak, u), "ahead") else "after the end of the forecast"
  wide <- g$size[3] > 10 * g$size[2]
  paste0("One wave that rises, peaks and ends. The fitted curve peaks ", when, ". It expects ", num(g$size[1]), " in total since the start of the window (95% interval ", num(g$size[2]), " to ", num(g$size[3]),
         "), of which ", num(g$so_far), " have been seen.", if (wide) " That range is very wide: the data do not yet show how this wave will end.", " A second wave would not be foreseen.")
}
