# The models. Every model returns the same thing: a horizon x 23 matrix of
# predictive quantiles, plus fitted values and a few facts about the fit.

QL <- c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)
STAT_MODELS <- c("Baseline", "ARIMA", "ETS", "GLM", "GAM", "Prophet")
MODELS <- c(STAT_MODELS, names(GROWTH), "Multi-wave", LEARN, "Ensemble")

default_options <- function() list(
  family = "nb",          # GLM/GAM: nb, poisson, normal
  degree = 1,             # GLM: 1 = steady growth or decline, 2 = one bend
  k = NA,                 # GAM: number of basis functions; NA = chosen from the window
  gam_end = "slope",      # GAM beyond the data: "slope" = keeps its last slope, "level" = trend levels off
  transform = "sqrt",     # ARIMA/ETS: none, sqrt, log
  max_p = 5, max_q = 5, max_d = 2,
  season = FALSE,         # include a seasonal pattern
  ensemble = "median",    # median or mean of the members' quantiles
  B = 100,                # growth curves: number of bootstrap refits
  nsim = 4000, seed = 1)

transforms <- list(
  none = list(f = identity, g = identity, f_txt = "y", g_txt = "%s"),
  sqrt = list(f = sqrt, g = function(z) pmax(z, 0)^2, f_txt = "sqrt(y)", g_txt = "pmax(%s, 0)^2"),
  log  = list(f = log1p, g = expm1, f_txt = "log1p(y)", g_txt = "expm1(%s)"))

tidy_q <- function(q, nonneg) {
  q <- matrix(q, ncol = length(QL))
  if (nonneg) q <- pmax(q, 0)
  t(apply(q, 1, sort))
}
sim_q <- function(sims) t(apply(sims, 1, stats::quantile, probs = QL, names = FALSE))

with_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit(if (is.null(old)) suppressWarnings(rm(".Random.seed", envir = globalenv()))
          else assign(".Random.seed", old, globalenv()))
  set.seed(seed)
  expr
}

# The forecast models can be used from R as well:
#   d <- read_series("cases.csv"); f <- run_models(c("ARIMA", "Richards", "Ensemble"), d$y[[1]], h = 4, freq = d$freq)

# Can this window support a seasonal pattern?
season_ok <- function(freq, n) FREQ_SEASON[[freq]] > 1 && n >= 2 * FREQ_SEASON[[freq]]

# Seasonal columns for GLM/GAM (and ARIMA with weekly data): day of week for
# daily data, otherwise sine and cosine waves
season_x <- function(t, freq) {
  s <- FREQ_SEASON[[freq]]
  if (freq == "day") return(stats::model.matrix(~ factor(t %% 7, levels = 0:6))[, -1, drop = FALSE] |>
                              `colnames<-`(paste0("dow", 1:6)))
  K <- if (freq == "quarter") 1 else 2
  x <- do.call(cbind, lapply(seq_len(K), function(k) cbind(sin(2 * pi * k * t / s), cos(2 * pi * k * t / s))))
  colnames(x) <- paste0(rep(c("sin", "cos"), K), rep(seq_len(K), each = 2))
  x
}

aicc_of <- function(ll, k, n) if (n - k - 1 > 0) -2 * ll + 2 * k + 2 * k * (k + 1) / (n - k - 1) else NA_real_

# ---- one function per model: (y, h, freq, o) ----------------------------------

# Flat line at the last value; spread from past one-step changes, taken in both
# directions (the baseline used by US forecast hubs). With a seasonal pattern,
# the last cycle repeats instead, so the baseline is not beaten just for
# ignoring weekends. Weekly data keep the flat line.
fit_baseline <- function(y, h, freq, o) {
  n <- length(y); s <- if (o$season && FREQ_SEASON[[freq]] <= 24) FREQ_SEASON[[freq]] else 1
  phase <- (seq_len(h) - 1) %% s + 1; cyc <- (seq_len(h) - 1) %/% s + 1
  last <- vapply(seq_len(s), function(j) { v <- y[seq(n - s + j, 1, by = -s)]; v[!is.na(v)][1] }, 0)
  d <- diff(y, lag = s); d <- d[!is.na(d)]
  if (!length(d) || anyNA(last)) stop("too few data points for a baseline")
  steps <- c(d, -d)
  sims <- matrix(steps[sample.int(length(steps), max(cyc) * o$nsim, TRUE)], max(cyc))
  paths <- matrix(apply(sims, 2, cumsum), max(cyc))
  q <- sim_q(paths)
  q <- (q - q[, 23:1]) / 2          # exactly symmetric around zero
  list(q = q[cyc, , drop = FALSE] + last[phase], fitted = c(rep(NA, s), y[seq_len(n - s)]),
       spec = if (s == 1) "Last value carried forward" else paste0("Last ", s, " values repeated"), k = NA, aicc = NA, cycle = s)
}

fit_arima <- function(y, h, freq, o) {
  tr <- transforms[[o$transform]]
  s <- if (o$season) FREQ_SEASON[[freq]] else 1
  n <- length(y); xr <- xf <- NULL
  if (s > 24) { xr <- season_x(seq_len(n), freq); xf <- season_x(n + seq_len(h), freq); s <- 1 }
  z <- stats::ts(tr$f(y), frequency = s)
  # do.call puts the values themselves in the stored call; forecast() looks there
  # for xreg again and would not find a local variable
  m <- do.call(forecast::auto.arima, c(list(z, max.p = o$max_p, max.q = o$max_q, max.d = o$max_d, seasonal = s > 1),
                                       if (!is.null(xr)) list(xreg = xr)))
  lv <- (1 - 2 * QL[1:11]) * 100
  fc <- do.call(forecast::forecast, c(list(m, h = h, level = rev(lv)), if (!is.null(xf)) list(xreg = xf)))
  lo <- matrix(fc$lower, h)[, 11:1, drop = FALSE]; up <- matrix(fc$upper, h)
  q <- tr$g(cbind(lo, as.numeric(fc$mean), up))
  a <- forecast::arimaorder(m)
  spec <- paste0("ARIMA(", paste(a[1:3], collapse = ","), ")",
                 if (length(a) > 3) paste0("(", paste(a[4:6], collapse = ","), ")[", a[7], "]"),
                 if ("drift" %in% names(stats::coef(m))) " with drift",
                 if (!is.null(xr)) " + yearly waves")
  list(q = q, fitted = tr$g(as.numeric(stats::fitted(m))), resid = as.numeric(stats::residuals(m)),
       spec = spec, k = length(stats::coef(m)), aicc = m$aicc, order = a)
}

fit_ets <- function(y, h, freq, o) {
  tr <- transforms[[o$transform]]
  s <- if (o$season) FREQ_SEASON[[freq]] else 1
  if (s > 24) s <- 1
  z <- stats::ts(tr$f(y), frequency = s)
  if (anyNA(z)) z <- forecast::na.interp(z)
  m <- forecast::ets(z, additive.only = TRUE)
  lv <- (1 - 2 * QL[1:11]) * 100
  fc <- forecast::forecast(m, h = h, level = rev(lv))
  lo <- matrix(fc$lower, h)[, 11:1, drop = FALSE]; up <- matrix(fc$upper, h)
  list(q = tr$g(cbind(lo, as.numeric(fc$mean), up)), fitted = tr$g(as.numeric(stats::fitted(m))),
       resid = as.numeric(stats::residuals(m)), spec = m$method, k = length(m$par), aicc = m$aicc)
}

# Future observations from a regression: draw coefficients from their sampling
# distribution, then draw observations around each mean. Leaving out the second
# step gives an interval for the average, not for what will be observed.
sim_obs <- function(X, beta, V, family, nsim, theta = NA, sigma2 = NA, df = Inf) {
  R <- tryCatch(chol(V), error = function(e) { ev <- eigen(V, symmetric = TRUE); t(ev$vectors %*% (sqrt(pmax(ev$values, 0)) * t(ev$vectors))) })
  scale <- if (is.finite(df)) sqrt(df / stats::rchisq(nsim, df)) else rep(1, nsim)
  z <- t(matrix(stats::rnorm(length(beta) * nsim), nsim) %*% R)
  eta <- X %*% (beta + sweep(z, 2, scale, "*"))
  n <- length(eta)
  out <- switch(family,
    normal  = eta + stats::rnorm(n) * rep(sqrt(sigma2) * scale, each = nrow(X)),
    poisson = stats::rpois(n, pmin(exp(eta), 1e9)),
    nb      = stats::rnbinom(n, mu = pmin(exp(eta), 1e9), size = theta))
  matrix(out, nrow(X))
}

fit_glm <- function(y, h, freq, o) {
  n <- length(y); t <- seq_len(n + h)
  X <- cbind(t = t / n, if (o$degree == 2) cbind(t2 = (t / n)^2), if (o$season) season_x(t, freq))
  d <- data.frame(y = if (o$family == "normal") y else round(y), X[seq_len(n), , drop = FALSE])
  fam <- o$family; note <- NULL
  engine <- "glm.nb"
  if (fam == "nb") {
    # Poisson only if the counts really show no extra spread
    p <- suppressWarnings(stats::glm(y ~ ., stats::poisson(), d))
    if (sum(stats::residuals(p, "pearson")^2) <= p$df.residual) { fam <- "poisson"
      note <- "The counts vary no more than Poisson, so the Poisson model was used."
    } else {
      m <- tryCatch(suppressWarnings(MASS::glm.nb(y ~ ., d)), error = function(e) NULL)
      # glm.nb often fails on large counts; gam() without smooths fits the same model
      if (is.null(m) || !isTRUE(m$converged) || !is.null(m$th.warn) || !is.finite(m$theta)) { engine <- "gam"
        m <- mgcv::gam(stats::reformulate(setdiff(names(d), "y"), "y"), family = mgcv::nb(), data = d, method = "ML") }
    }
  }
  theta <- if (fam != "nb") NA else if (engine == "gam") m$family$getTheta(TRUE) else m$theta
  if (fam == "poisson") m <- stats::glm(y ~ ., stats::poisson(), d)
  if (fam == "normal") m <- stats::glm(y ~ ., stats::gaussian(), d)
  if (fam != "normal" && !isTRUE(m$converged)) stop("the fit did not converge")
  s2 <- if (fam == "normal") summary(m)$dispersion else NA
  V <- if (fam == "nb" && engine == "glm.nb") summary(m, dispersion = 1)$cov.scaled else stats::vcov(m)
  if (anyNA(stats::coef(m))) stop("too few data points for this many terms")
  sims <- sim_obs(cbind(1, X[n + seq_len(h), , drop = FALSE]), stats::coef(m), V, fam, o$nsim,
                  theta = theta, sigma2 = s2, df = if (fam == "normal") m$df.residual else Inf)
  fitted <- rep(NA_real_, n); fitted[!is.na(y)] <- stats::fitted(m)
  res <- rep(NA_real_, n); res[!is.na(y)] <- stats::residuals(m, "pearson")
  ll <- stats::logLik(m)
  growth <- if (o$degree == 1 && fam != "normal") {
    b <- stats::coef(m)[["t"]] / n; se <- sqrt(V["t", "t"]) / n
    c(rate = b, lower = b - 1.96 * se, upper = b + 1.96 * se) }
  list(q = sim_q(sims), fitted = fitted, resid = res, note = note, growth = growth,
       spec = paste0(c(nb = "Negative binomial", poisson = "Poisson", normal = "Normal")[[fam]], ", ",
                     if (o$degree == 1) "straight" else "curved", if (fam == "normal") " trend" else " trend on the log scale",
                     if (o$season) " + seasonal pattern"),
       k = attr(ll, "df"), aicc = aicc_of(as.numeric(ll), attr(ll, "df"), sum(!is.na(y))), theta = theta, engine = engine)
}

gam_k <- function(n) max(4, min(10, floor(n / 3)))

fit_gam <- function(y, h, freq, o) {
  n <- length(y); t <- seq_len(n + h)
  S <- if (o$season) season_x(t, freq)
  k <- if (is.na(o$k)) gam_k(sum(!is.na(y))) else min(o$k, sum(!is.na(y)) - 1 - NCOL(S) * o$season)
  if (k < 3) stop("too few data points for a smooth curve")
  d <- data.frame(y = if (o$family == "normal") y else round(y), t = t[seq_len(n)])
  if (o$season) d <- cbind(d, S[seq_len(n), , drop = FALSE])
  # The penalty order decides what happens beyond the data: order 1 levels off,
  # order 2 continues the last slope
  pen <- if (o$gam_end == "level") 1 else 2
  f <- stats::as.formula(paste0("y ~ s(t, k = ", k, ", m = ", pen, ")", if (o$season) paste0(" + ", paste(colnames(S), collapse = " + "))))
  fam <- switch(o$family, nb = mgcv::nb(), poisson = stats::poisson(), normal = stats::gaussian())
  m <- mgcv::gam(f, family = fam, data = d, method = "REML")
  nd <- data.frame(t = n + seq_len(h)); if (o$season) nd <- cbind(nd, S[n + seq_len(h), , drop = FALSE])
  Xp <- stats::predict(m, nd, type = "lpmatrix")
  theta <- if (o$family == "nb") m$family$getTheta(TRUE) else NA
  sims <- sim_obs(Xp, stats::coef(m), stats::vcov(m, unconditional = TRUE), o$family, o$nsim, theta = theta,
                  sigma2 = m$sig2, df = if (o$family == "normal") m$df.residual else Inf)
  fitted <- rep(NA_real_, n); fitted[!is.na(y)] <- stats::fitted(m)
  res <- rep(NA_real_, n); res[!is.na(y)] <- stats::residuals(m, "pearson")
  ll <- stats::logLik(m)
  list(q = sim_q(sims), fitted = fitted, resid = res,
       spec = paste0(c(nb = "Negative binomial", poisson = "Poisson", normal = "Normal")[[o$family]],
                     ", smooth trend (", sprintf("%.1f", sum(m$edf[grepl("s(t)", names(stats::coef(m)), fixed = TRUE)])), " effective df of ", k - 1, ")",
                     if (o$season) " + seasonal pattern"),
       k = attr(ll, "df"), aicc = aicc_of(as.numeric(ll), attr(ll, "df"), sum(!is.na(y))), basis = k)
}

# Prophet has no WebAssembly build. Its name is assembled here so that shinylive
# does not try to bundle it; it is used only if installed on this computer.
PROPHET <- paste0("pro", "phet")
has_prophet <- function() R.version$os != "emscripten" && requireNamespace(PROPHET, quietly = TRUE)

fit_prophet <- function(y, h, freq, o, time) {
  if (freq == "year" && !inherits(time, "Date")) time <- as.Date(paste0(time, "-01-01"))
  if (!inherits(time, "Date")) stop("Prophet needs calendar dates")
  n <- length(y); future <- step_time(time[n], seq_len(h), freq)
  m <- suppressMessages(getExportedValue(PROPHET, "prophet")(data.frame(ds = time, y = y), uncertainty.samples = o$nsim,
    yearly.seasonality = o$season && freq != "day", weekly.seasonality = o$season && freq == "day", daily.seasonality = FALSE))
  s <- getExportedValue(PROPHET, "predictive_samples")(m, data.frame(ds = future))$yhat
  fit <- stats::predict(m, data.frame(ds = time))$yhat
  list(q = sim_q(matrix(s, h)), fitted = fit, resid = y - fit, spec = "Piecewise trend, normal errors", k = NA, aicc = NA)
}

# ---- running them -------------------------------------------------------------

check_window <- function(y) {
  if (sum(!is.na(y)) < 8) stop("fewer than 8 values in the window", call. = FALSE)
  if (is.na(y[length(y)])) stop("the last value of the window is missing", call. = FALSE)
}

# How many missing values the window starts with (a series that begins later)
lead_na <- function(y) { k <- which(!is.na(y)); if (length(k)) k[1] - 1 else length(y) }

# Fit one model to the window y. Never stops: a failure comes back as $error.
# hist: for the learning models, a matrix of every series up to the forecast date, this one first (default: only y).
fit_model <- function(model, y, h, freq, o = default_options(), time = NULL, hist = NULL) {
  out <- tryCatch({
    check_window(y)
    # Leave out missing values at the start: models treat them differently
    pad <- lead_na(y); if (pad > 0) { y <- y[-seq_len(pad)]; time <- time[-seq_len(pad)] }
    nonneg <- all(y >= 0, na.rm = TRUE)
    if (o$season && !season_ok(freq, length(y))) o$season <- FALSE
    if (!nonneg) { if (model %in% c("GLM", "GAM", "Multi-wave", names(GROWTH))) o$family <- "normal"; o$transform <- "none" }
    r <- with_seed(o$seed, switch(model,
      Baseline = fit_baseline(y, h, freq, o), ARIMA = fit_arima(y, h, freq, o), ETS = fit_ets(y, h, freq, o),
      GLM = fit_glm(y, h, freq, o), GAM = fit_gam(y, h, freq, o), Prophet = fit_prophet(y, h, freq, o, time),
      `Multi-wave` = fit_waves(y, h, freq, o), Lasso = , `VAR lasso` = , `Boosted trees` = fit_learn(model, if (is.null(hist)) cbind(y) else hist, length(y), h, freq),
      fit_growth_curve(model, y, h, freq, o)))
    r$q <- tidy_q(r$q, nonneg)
    if (any(!is.finite(r$q))) stop("the forecast is not finite")
    if (max(r$q[, 12]) > 1e3 * max(abs(y), 1, na.rm = TRUE)) stop("the forecast grows without limit")
    if (is.null(r$resid)) r$resid <- y - r$fitted
    stopifnot(length(r$fitted) == length(y), length(r$resid) == length(y))
    r$fitted <- c(rep(NA, pad), r$fitted); r$resid <- c(rep(NA, pad), r$resid)
    r$options <- o
    r
  }, error = function(e) list(error = conditionMessage(e)))
  out$model <- model
  out
}

# Quantile by quantile, the median (or mean) of the member forecasts
combine <- function(fits, how = "median") {
  ok <- Filter(function(f) is.null(f$error) && !(f$model %in% c("Baseline", "Ensemble")), fits)
  if (length(ok) < 2) return(list(model = "Ensemble", error = "needs at least two working models besides the baseline"))
  a <- simplify2array(lapply(ok, `[[`, "q"))
  dim(a) <- c(nrow(ok[[1]]$q), length(QL), length(ok))
  fa <- vapply(ok, `[[`, numeric(length(ok[[1]]$fitted)), "fitted")
  list(model = "Ensemble", q = tidy_q(apply(a, 1:2, how), FALSE), fitted = apply(fa, 1, how, na.rm = TRUE), resid = NULL,
       spec = paste0(toupper(substr(how, 1, 1)), substr(how, 2, 9), " of ", paste(vapply(ok, `[[`, "", "model"), collapse = ", ")),
       k = NA, aicc = NA)
}

run_models <- function(models, y, h, freq, o = default_options(), time = NULL, hist = NULL) {
  models <- MODELS[MODELS %in% models]
  fits <- lapply(setdiff(models, "Ensemble"), fit_model, y = y, h = h, freq = freq, o = o, time = time, hist = hist)
  if ("Ensemble" %in% models) fits <- c(fits, list(combine(fits, o$ensemble)))
  stats::setNames(fits, vapply(fits, `[[`, "", "model"))
}

# Long table of quantile forecasts, in the layout used by forecast hubs
to_long <- function(fits, series, origin, freq) {
  do.call(rbind, lapply(fits, function(f) if (is.null(f$error)) {
    h <- nrow(f$q)
    data.frame(model = f$model, series = series, origin_date = fmt_time(origin), horizon = rep(seq_len(h), length(QL)),
               target_end_date = fmt_time(rep(step_time(origin, seq_len(h), freq), length(QL))),
               output_type = "quantile", output_type_id = rep(QL, each = h), value = signif(as.numeric(f$q), 7), row.names = NULL)
  })) |> `rownames<-`(NULL)
}
