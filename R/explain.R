# Plain-language notes and R code for each fitted model.

explain <- function(f, freq) {
  u <- FREQ_WORD[[freq]]; o <- f$options
  txt <- if (!is.null(f$curve)) explain_growth(f, u) else if (!is.null(f$waves)) explain_waves(f, u) else if (!is.null(f$learned)) explain_learn(f) else switch(sub(" .*", "", f$model),
    Baseline = paste0("Assumes nothing changes: the forecast ", if (f$cycle == 1) "is the last value" else paste0("repeats the last ", f$cycle, " values"),
                      ", and the interval comes from how much the series usually moves in ", if (f$cycle == 1) paste("one", u) else plural(f$cycle, u), ". A model that cannot beat this is not adding information."),
    ARIMA = {
      a <- f$order
      paste0("Uses ", if (a[1]) paste("the last", plural(a[1], "value")) else "no past values",
             if (a[3]) paste0(" and the last ", plural(a[3], "forecast error")), " to predict the next one",
             if (a[2]) paste0(", after taking differences ", if (a[2] == 1) "once" else "twice", " to remove the trend"),
             if (length(a) > 3) paste0(", with a pattern that repeats every ", a[7], " ", u, "s"), ".")
    },
    ETS = {
      p <- strsplit(gsub("[ETS()]", "", f$spec), ",")[[1]]
      paste0("Averages past values, giving recent ones more weight. ",
             c(N = "It found no trend", A = "It includes a trend", Ad = "It includes a trend that fades out")[[p[2]]],
             if (p[3] != "N") " and a repeating seasonal pattern", ".")
    },
    GLM = if (!is.null(f$growth)) {
      g <- f$growth; pc <- function(r) sprintf("%+.1f%%", 100 * (exp(r) - 1))
      t2 <- log(2) / abs(g[["rate"]])
      paste0("One constant rate of change: ", pc(g[["rate"]]), " per ", u, " (95% CI ", pc(g[["lower"]]), " to ", pc(g[["upper"]]), "). ",
             if (g[["lower"]] <= 0 && g[["upper"]] >= 0) "The interval includes no change." else
               paste0("That is ", if (g[["rate"]] > 0) "doubling" else "halving", " about every ", signif(t2, 2), " ", u, "s, if it continued."))
    } else if (o$degree == 2) "A trend with one bend. Beyond the data the bend keeps going, so use it only for short horizons."
      else "A straight line through the values.",
    GAM = paste0("A smooth curve that follows the data as closely as it can justify. Beyond the data, ",
                 if (o$gam_end == "level") "the trend levels off." else "it continues the slope it ended with, which can go wrong quickly near a peak."),
    Prophet = "A trend made of straight pieces joined at change points. It assumes normal errors, so it can do poorly with small counts.",
    Weighted = "The middle of the other models, where a model that forecast well on past dates counts for more.",
    Stacked = "The average of the other models whose weights would have scored best on past dates. Members far from the rest are pulled in first.",
    Ensemble = "Combines the other models, quantile by quantile. Ensembles are often more reliable than any one member.", "")
  paste(c(txt, f$note), collapse = " ")
}

r_vec <- function(x) paste(strwrap(paste0("c(", paste(ifelse(is.na(x), "NA", format(x, trim = TRUE, digits = 15, scientific = FALSE, drop0trailing = TRUE)), collapse = ", "), ")"), 78, exdent = 2), collapse = "\n")

# A script that runs on its own and gives the same forecast
r_code <- function(f, y, h, freq) {
  if (f$model %in% c("Ensemble", LEARNED, LEARN, "Prophet") || !is.null(f$error)) return(NULL)
  if (lead_na(y) > 0) y <- y[-seq_len(lead_na(y))]
  o <- f$options; tr <- transforms[[o$transform]]; n <- length(y); s <- if (o$season) FREQ_SEASON[[freq]] else 1
  head <- c(paste0("# ", f$model, ": ", f$spec), paste0("y <- ", r_vec(y)), paste("h <- ", h), "")
  probs <- "c(0.025, 0.25, 0.5, 0.75, 0.975)"
  ts_y <- if (s > 1 && s <= 24) sprintf("ts(%s, frequency = %d)", tr$f_txt, s) else sprintf("ts(%s)", tr$f_txt)
  wave <- function(t) sprintf("cbind(sin1 = sin(2*pi*(%1$s)/52), cos1 = cos(2*pi*(%1$s)/52), sin2 = sin(4*pi*(%1$s)/52), cos2 = cos(4*pi*(%1$s)/52))", t)
  back <- c("fc <- forecast(%s)", paste0("back <- function(z) ", sprintf(if (all(y >= 0, na.rm = TRUE) && o$transform != "sqrt") paste0("pmax(", tr$g_txt, ", 0)") else tr$g_txt, "z")),
            'data.frame(median = back(as.numeric(fc$mean)),\n           lower95 = back(as.numeric(fc$lower[, "95%"])), upper95 = back(as.numeric(fc$upper[, "95%"])))')
  seas_cols <- function() if (freq == "day") c("dow <- factor((1:(n + h)) %% 7, levels = 0:6)", "d$dow <- dow") else {
    K <- if (freq == "quarter") 1 else 2
    c(sprintf("for (k in 1:%d) { d[[paste0('sin', k)]] <- sin(2*pi*k*(1:(n + h))/%d); d[[paste0('cos', k)]] <- cos(2*pi*k*(1:(n + h))/%d) }", K, s, s)) }
  seas_f <- if (!o$season) "" else if (freq == "day") " + dow" else if (freq == "quarter") " + sin1 + cos1" else " + sin1 + cos1 + sin2 + cos2"
  fam <- if (grepl("^Poisson", f$spec)) "poisson" else o$family
  draw <- c(
    "# Draw coefficients, then draw observations around each mean",
    sprintf("set.seed(%d); S <- %d", o$seed, o$nsim),
    if (fam == "normal") "scale <- sqrt(m$df.residual / rchisq(S, m$df.residual))" else "scale <- rep(1, S)",
    "z <- MASS::mvrnorm(S, rep(0, length(coef(m))), V)",
    "eta <- X %*% (coef(m) + t(z * scale))",
    switch(fam, nb = "obs <- matrix(rnbinom(length(eta), mu = exp(eta), size = theta), h)",
           poisson = "obs <- matrix(rpois(length(eta), exp(eta)), h)",
           normal = "obs <- eta + rnorm(length(eta)) * rep(sqrt(sigma2) * scale, each = h)"),
    if (fam == "normal" && all(y >= 0, na.rm = TRUE)) "obs <- pmax(obs, 0)",
    sprintf("t(apply(obs, 1, quantile, probs = %s))", probs))
  yy <- if (fam == "normal") "y" else "round(y)"
  if (!is.null(f$curve) || !is.null(f$waves)) return(paste(c(head[-4], "", "library(curvecast)   # github.com/rajsubediresearch/curvecast",
    sprintf("o <- modifyList(default_options(), list(family = \"%s\", B = %d, seed = %d))", o$family, o$B, o$seed),
    sprintf("f <- fit_model(\"%s\", y, h, \"%s\", o)", f$model, freq),
    if (is.null(f$waves)) "f$curve$params   # estimates with 95% intervals" else "f$waves$weights   # evidence for 1, 2, ... waves",
    "round(f$q[, c(2, 7, 12, 17, 22), drop = FALSE])   # 2.5%, 25%, 50%, 75%, 97.5%"), collapse = "\n"))
  body <- switch(f$model,
    Baseline = c(sprintf("s <- %d  # length of the repeating cycle; 1 = carry the last value forward", f$cycle),
                 "d <- diff(y, lag = s); d <- d[!is.na(d)]; steps <- c(d, -d)", sprintf("set.seed(%d); S <- %d", o$seed, o$nsim),
                 "cycle <- (1:h - 1) %/% s + 1", "paths <- matrix(apply(matrix(sample(steps, max(cycle) * S, TRUE), max(cycle)), 2, cumsum), max(cycle))",
                 "obs <- rep_len(tail(y, s), h) + paths[cycle, , drop = FALSE]",
                 sprintf("pmax(t(apply(obs, 1, quantile, probs = %s)), 0)", probs)),
    ARIMA = c("library(forecast)", if (s > 24) c("n <- length(y)", paste0("X  <- ", wave("1:n")), paste0("Xf <- ", wave("n + 1:h"))),
              sprintf("m <- auto.arima(%s, max.p = %d, max.q = %d, max.d = %d,\n                seasonal = %s%s)", ts_y, o$max_p, o$max_q, o$max_d, s > 1 && s <= 24, if (s > 24) ", xreg = X" else ""),
              "m", sprintf(back[1], paste0("m, h = h, level = c(50, 95)", if (s > 24) ", xreg = Xf")), back[-1]),
    ETS = c("library(forecast)", sprintf("m <- ets(%s, additive.only = TRUE)", if (anyNA(y)) paste0("na.interp(", ts_y, ")") else ts_y), "m",
            sprintf(back[1], "m, h = h, level = c(50, 95)"), back[-1]),
    GLM = c("n <- length(y)", sprintf("d <- data.frame(y = c(%s, rep(NA, h)), t = (1:(n + h)) / n)", yy), if (o$season) seas_cols(),
            sprintf("f <- y ~ t%s%s", if (o$degree == 2) " + I(t^2)" else "", seas_f),
            switch(fam, nb = if (f$engine == "gam") c("# glm.nb() does not converge here; gam() without smooth terms fits the same model", "library(mgcv)",
                     "m <- gam(f, family = nb(), data = d, method = \"ML\"); theta <- m$family$getTheta(TRUE); V <- vcov(m)")
                     else "m <- MASS::glm.nb(f, d); theta <- m$theta; V <- summary(m, dispersion = 1)$cov.scaled",
                   poisson = "m <- glm(f, poisson, d); V <- vcov(m)", normal = "m <- glm(f, gaussian, d); V <- vcov(m); sigma2 <- summary(m)$dispersion"),
            "summary(m)", "X <- model.matrix(delete.response(terms(m)), d[n + 1:h, ], xlev = m$xlevels)", draw),
    GAM = c("library(mgcv)", "n <- length(y)", sprintf("d <- data.frame(y = c(%s, rep(NA, h)), t = 1:(n + h))", yy), if (o$season) seas_cols(),
            sprintf("m <- gam(y ~ s(t, k = %d, m = %d)%s, family = %s, data = d, method = \"REML\")", f$basis, if (o$gam_end == "level") 1 else 2, seas_f,
                    switch(fam, nb = "nb()", poisson = "poisson()", normal = "gaussian()")),
            "summary(m)", "V <- vcov(m, unconditional = TRUE)", switch(fam, nb = "theta <- m$family$getTheta(TRUE)", normal = "sigma2 <- m$sig2"),
            "X <- predict(m, d[n + 1:h, ], type = \"lpmatrix\")", draw))
  paste(c(head, body), collapse = "\n")
}

# Are the residuals free of leftover pattern?
residual_check <- function(f, freq) {
  r <- f$resid[!is.na(f$resid)]; n <- length(r)
  if (n < 10 || stats::sd(r) == 0) return(NULL)
  p <- if (f$model == "ARIMA") sum(f$order[c(1, 3)], if (length(f$order) > 3) f$order[c(4, 6)]) else 0
  lag <- max(p + 3, min(10, floor(n / 5)))
  if (lag >= n) return(NULL)
  b <- stats::Box.test(r, lag = lag, type = "Ljung-Box", fitdf = p)
  list(p = b$p.value, stat = unname(b$statistic), df = unname(b$parameter), lag = lag,
       text = if (b$p.value < 0.05) "Leftover pattern: residuals close in time are related, so the model is missing something and its intervals may be too narrow."
              else "No clear leftover pattern in the residuals.")
}
