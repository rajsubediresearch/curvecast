# R CMD check runs this file, or: Rscript tests/tests.R (after installing the package; about 2 minutes)
library(curvecast)
for (f in ls(asNamespace("curvecast"))) assign(f, get(f, asNamespace("curvecast")))
app_file <- function(...) system.file("app", "data", ..., package = "curvecast")
n_ok <- n_bad <- 0
check <- function(what, ok) { ok <- isTRUE(tryCatch(ok, error = function(e) { message(conditionMessage(e)); FALSE }))
  if (ok) n_ok <<- n_ok + 1 else n_bad <<- n_bad + 1; cat(if (ok) "ok    " else "FAIL  ", what, "\n", sep = "") }
fails <- function(expr, pattern) { m <- tryCatch({ expr; "" }, error = conditionMessage); grepl(pattern, m) }
o <- default_options(); OLD <- c("Baseline", "ARIMA", "ETS", "GLM", "GAM", "Ensemble")

# ---- data
csv <- function(t, y) paste(c("Date,A", paste(t, y, sep = ",")), collapse = "\n")
wk <- seq(as.Date("2025-01-04"), by = "week", length.out = 30)
r <- read_series(text = csv(format(wk, "%m/%d/%Y"), 1:30))
check("US dates, weekly", r$freq == "week" && all(r$time == wk))
r <- read_series(text = csv(format(wk, "%d/%m/%Y"), 1:30))
check("day-first dates recognised", all(r$time == wk))
r <- read_series(text = csv(wk[-27], (1:30)[-27]))
check("a gap near the end is found and filled with NA", length(r$time) == 30 && is.na(r$y$A[27]) && any(grepl("missing from the file", r$notes$text)))
check("duplicate dates stop", fails(read_series(text = csv(wk[c(1:10, 10)], 1:11)), "more than once"))
check("off-grid date stops", fails(read_series(text = csv(c(wk[1:20], wk[20] + 9), 1:21)), "off the regular"))
mo <- seq(as.Date("2020-01-01"), by = "month", length.out = 40)
r <- read_series(text = csv(mo, 1:40)); check("monthly", r$freq == "month" && step_time(mo[40], 2, "month") == as.Date("2023-06-01"))
check("month ends stay month ends", all(step_time(as.Date("2024-01-31"), 1:3, "month") == as.Date(c("2024-02-29", "2024-03-31", "2024-04-30"))))
r <- read_series(text = csv(2001:2020, 1:20)); check("years", r$freq == "year" && step_time(2020, 1:2, "year")[2] == 2022)
long <- paste(c("date,place,cases", paste(rep(wk, 2), rep(c("X-1", "Y"), each = 30), 1:60, sep = ",")), collapse = "\n")
r <- read_series(text = long); check("long layout, names with dashes", identical(names(r$y), c("X-1", "Y")) && r$y$Y[1] == 31)
r <- read_series(text = "Date\tA\n2001\t1,200\n2002\t5\n2003\tNA\n2004\t1\n2005\t1\n2006\t1\n2007\t1\n2008\t1"); check("tabs, thousands commas, NA", r$y$A[1] == 1200 && is.na(r$y$A[3]))

# ---- examples
for (nm in names(EXAMPLES)) { e <- EXAMPLES[[nm]]; check(paste("example runs:", nm), {
  d <- read_series(app_file(e$file)); i <- match(e$origin, fmt_time(d$time)); y <- d$y[[e$series]]
  f <- run_models(OLD, y[(i - e$window + 1):i], e$h, d$freq, modifyList(o, list(season = e$season)))
  bad <- Filter(function(x) !is.null(x$error), f); for (b in bad) message(b$model, ": ", b$error)
  !length(bad) && i + e$h <= length(y) && all(vapply(d$y, function(v) sum(!is.na(v)) >= 20, TRUE)) }) }

# ---- scoring
q <- qnorm(QL, 10, 3); pin <- function(y) 2 * mean(ifelse(y >= q, QL * (y - q), (1 - QL) * (q - y)))
check("WIS equals the mean pinball form", all(abs(sapply(c(2, 10, 19), function(y) wis(q, QL, y)[["wis"]] - pin(y))) < 1e-10))
s <- wis(q, QL, 19); check("WIS parts add up; miss below is 'too low'", abs(sum(s[2:4]) - s[1]) < 1e-12 && s[["over"]] == 0 && s[["under"]] > 0)

# ---- models
set.seed(42); y <- rnbinom(40, mu = exp(3 + 0.04 * 1:40), size = 8)
fits <- run_models(OLD, y, 4, "week", o)
check("every model runs, quantiles ordered, no negatives", all(sapply(fits, function(f) is.null(f$error) && all(apply(f$q, 1, diff) >= 0) && all(f$q >= 0) && identical(dim(f$q), c(4L, 23L)))))
check("same seed, same answer; caller's random numbers untouched", { set.seed(9); a <- runif(1); set.seed(9); f <- fit_model("GLM", y, 4, "week", o); identical(f$q, fits$GLM$q) && runif(1) == a })
check("missing value inside the window is fine", { z <- y; z[20] <- NA; all(sapply(run_models(OLD, z, 4, "week", o), function(f) is.null(f$error))) })
check("a series that starts late is trimmed, and fitted values stay lined up", { z <- c(rep(NA, 9), y); f <- run_models(OLD, z, 4, "week", o)
  all(sapply(f, function(m) is.null(m$error) && length(m$fitted) == 49 && all(is.na(m$fitted[1:9])))) && identical(f$ARIMA$q, fits$ARIMA$q) && identical(f$GLM$q, fits$GLM$q) })
check("missing last value is refused", { z <- y; z[40] <- NA; grepl("last value", fit_model("GLM", z, 4, "week", o)$error) })
dec <- c(60, 48, 35, 30, 22, 17, 14, 10, 8, 6, 5, 3, 3, 2, 1, 1, 1, 0, 1, 0)
check("a fading outbreak can be forecast at zero", { f <- fit_model("GLM", dec, 4, "week", o); all(f$q[, 12] == 0) && all(f$q[, 22] >= 1) })
big <- c(18785, 24393, 22124, 27767, 30045, 33247, 40789, 38305, 2146, 82893, 100871, 141839, 193243, 260858, 312815, 386367)
check("large, scattered counts keep the negative binomial", { f <- fit_model("GLM", big, 4, "week", o); grepl("Negative", f$spec) && is.null(f$note) && f$q[1, 22] > 2 * f$q[1, 2] })
check("Poisson replaces it only when the counts show no extra spread", { bad <- 0
  for (fl in unique(sapply(EXAMPLES, `[[`, "file"))) { dd <- read_series(app_file(fl)); for (z in dd$y) for (k in seq(16, length(z), by = 29)) { v <- z[(k - 15):k]; if (anyNA(v) || !sum(v)) next
    f <- fit_model("GLM", v, 2, dd$freq, modifyList(o, list(nsim = 50))); if (is.null(f$error) && grepl("Poisson", f$spec)) { p <- glm(v ~ seq_along(v), poisson); bad <- bad + (sum(residuals(p, "pearson")^2) / 14 > 1.01) } } }
  bad == 0 })
check("all zeros do not crash anything", all(sapply(run_models(OLD, rep(0, 20), 4, "week", o), function(f) !is.null(f$error) || all(is.finite(f$q)))))
check("negative values use the normal model", { f <- fit_model("GLM", rnorm(30), 2, "index", o); grepl("Normal", f$spec) && min(f$q) < 0 })

# Interval coverage when the model is right: simulated, so allow for noise
cover <- function(model, fam, gen, S = 250) { oo <- modifyList(o, list(family = fam, nsim = 1000))
  mean(sapply(seq_len(S), function(s) { set.seed(s); y <- gen(34); f <- fit_model(model, y[1:30], 4, "week", oo); if (is.null(f$error)) mean(y[31:34] >= f$q[, 2] & y[31:34] <= f$q[, 22]) else NA }), na.rm = TRUE) }
nbg <- function(n) rnbinom(n, mu = exp(4 + 0.03 * 1:n), size = 10)
for (m in c("GLM", "GAM")) { v <- cover(m, "nb", nbg); check(sprintf("%s 95%% interval covers 90-98%% (negative binomial): %.1f%%", m, 100 * v), v > 0.9 && v < 0.98) }
v <- cover("GLM", "normal", function(n) 200 + 2 * (1:n) + rnorm(n, 0, 20)); check(sprintf("GLM 95%% interval covers 92-98%% (normal): %.1f%%", 100 * v), v > 0.92 && v < 0.98)

# ---- growth curves
cdc <- c(1, 2, 8, 9, 10, 17, 28, 41, 85, 113, 195, 290, 401, 535, 680, 790, 870, 905)
ref <- list(`GGM` = c(43790.75357, 79.79690499), `Logistic` = c(36475.77118, 85.93188269), `Richards` = c(416.8388767, 63.65789814), `Gompertz` = c(18533.48561, 74.22514842), `Gen. logistic` = c(577.9986274, 60.81623941), `Gen. Richards` = c(367.0382184, 60.75725917))
for (m in names(GROWTH)) check(paste("same best fit as growthpredict-r:", m), { set.seed(1); max(abs(c(fit_growth(cbind(0:17, cdc), GROWTH[[m]], 0)$fval / ref[[m]][1], fit_growth(cbind(0:17, cdc), GROWTH[[m]], 3)$fval / ref[[m]][2]) - 1)) < 1e-6 })
one_wave <- function(n, size = 15) { t <- 0:(n - 1); C <- 5 * exp(1.05 / 0.15 * (1 - exp(-0.15 * t))); rnbinom(n, mu = c(5, diff(C)), size = size) + (t == 0) }
set.seed(3); w <- one_wave(20); gf <- run_models(c(names(GROWTH), "Ensemble"), w, 4, "week", modifyList(o, list(B = 20)))
check("every growth curve runs; quantiles ordered, none below zero", all(sapply(gf, function(f) is.null(f$error) && all(apply(f$q, 1, diff) >= 0) && all(f$q >= 0) && identical(dim(f$q), c(4L, 23L)) && length(f$fitted) == 20)))
check("explanations read well", all(sapply(gf[1:6], function(f) nchar(explain(f, "week")) > 60 && !grepl("NA|Inf|NULL", explain(f, "week")))))
check("the same seed gives the same forecast", identical(gf$Gompertz$q, fit_model("Gompertz", w, 4, "week", modifyList(o, list(B = 20)))$q))
check("gaps and negative values are refused with a reason", grepl("missing", fit_model("Richards", replace(w, 5, NA), 4, "week", o)$error) && grepl("0 or more", fit_model("Richards", w - 50, 4, "week", o)$error))
check("GGM warns once the data have turned down, and only then", grepl("turned down", fit_model("GGM", w, 4, "week", modifyList(o, list(B = 20)))$note) && is.null(fit_model("GGM", cdc, 4, "week", modifyList(o, list(B = 20)))$note))
check("a window that starts at zero works", is.null(fit_model("Gompertz", c(0, 0, w), 4, "week", modifyList(o, list(B = 20)))$error))
for (fam in c("poisson", "normal")) check(paste("growth curve with", fam, "errors"), is.null(fit_model("Richards", w, 4, "week", modifyList(o, list(B = 20, family = fam)))$error))
check("R code for a growth curve gives the same forecast", { f <- fit_model("Gompertz", w, 3, "week", modifyList(o, list(B = 20))); txt <- sub("round\\((.*)\\)   #.*$", "\\1", r_code(f, w, 3, "week")); max(abs(eval(parse(text = txt), new.env()) - f$q[, c(2, 7, 12, 17, 22)])) < 1e-9 })
cv <- mean(sapply(1:80, function(s) { set.seed(s); y <- rnbinom(24, mu = c(5, diff(5 * exp(1.05 / 0.15 * (1 - exp(-0.15 * 0:23))))), size = 1e6); y[1] <- 5; f <- fit_model("Gompertz", y[1:20], 4, "week", modifyList(o, list(B = 40, family = "poisson")))
  if (is.null(f$error)) mean(y[21:24] >= f$q[, 2] & y[21:24] <= f$q[, 22]) else NA }), na.rm = TRUE)
check(sprintf("Gompertz 95%% interval covers 90-99%%: %.1f%%", 100 * cv), cv > 0.9 && cv < 0.99)

# ---- the R code shown to the user gives the same forecast
run_code <- function(txt) { e <- new.env(parent = globalenv()); r <- NULL; for (x in parse(text = txt)) r <- eval(x, e); as.matrix(r) }
yd <- round(200 + 60 * sin(2 * pi * (1:60) / 7) + rnorm(60, 0, 8)); ym <- round(200 + 40 * sin(2 * pi * (1:48) / 12) + rnorm(48, 0, 9)); yw <- round(200 + 40 * sin(2 * pi * (1:110) / 52) + rnorm(110, 0, 9))
cases <- list(list(y, "week", list()), list(big, "week", list()), list(y, "week", list(family = "poisson", transform = "log", gam_end = "level")), list(y, "week", list(family = "normal", degree = 2, transform = "none")),
              list(yd, "day", list(season = TRUE)), list(ym, "month", list(season = TRUE, family = "normal")), list(yw, "week", list(season = TRUE)))
for (i in seq_along(cases)) for (m in c("Baseline", "ARIMA", "ETS", "GLM", "GAM")) {
  cs <- cases[[i]]; f <- fit_model(m, cs[[1]], 3, cs[[2]], modifyList(o, cs[[3]]))
  if (!is.null(f$error)) { check(paste("code", i, m, f$error), FALSE); next }
  r <- run_code(r_code(f, cs[[1]], 3, cs[[2]])); exact <- m %in% c("ARIMA", "ETS")
  mine <- if (exact) f$q[, c(12, 2, 22)] else f$q[, c(2, 7, 12, 17, 22)]
  tol <- if (exact) 1e-6 else 0.12 * (f$q[, 22] - f$q[, 2] + 1)     # simulation noise
  check(paste("R code matches, case", i, m), all(abs(unname(r) - mine) <= tol))
}

# ---- rolling evaluation
tm <- wk[1] + 7 * (0:39)
ro <- rolling(tm, y, "week", c("Baseline", "GLM", "ETS", "Ensemble"), 20, 3, 6, 2, o)
sc <- score_long(ro$forecasts, tm, y)
check("future data never reach the fit", { y2 <- y; y2[36:40] <- 9999; r2 <- rolling(tm, y2, "week", "GLM", 20, 3, 6, 2, o)$forecasts
  k <- r2$origin_date <= fmt_time(tm[35]); identical(r2$value[k], ro$forecasts$value[ro$forecasts$model == "GLM"][k]) })
check("baseline scores 1 against itself", with(summarise_scores(common_tasks(sc)), rel_wis[model == "Baseline"] == 1))
check("coverage columns filled", !anyNA(sc[c("in50", "in80", "in95")]))
f1 <- file.path(tempdir(), "x.csv"); write.csv(ro$forecasts, f1, row.names = FALSE)
ex <- read_external(f1, "x.csv", "Series", "week"); check("exported forecasts can be loaded again", nrow(ex) == nrow(ro$forecasts) && all(ex$horizon == ro$forecasts$horizon))
f2 <- file.path(tempdir(), "A-B-horizon-2-calibration-10-Series-01-04-2025.csv")
write.csv(data.frame(Date = c("2025-01-04", "2025-01-11", "2025-01-18"), data = 1, median = 5, LB = 2, UB = 9), f2, row.names = FALSE)
ex <- read_external(f2, basename(f2), "Series", "week"); check("one-file-per-forecast layout loads", nrow(ex) == 6 && all(ex$horizon %in% 1:2))
check("mixed quantile sets are scored on shared levels", { ex$model <- "Other"; z <- rbind(ro$forecasts, transform(ex, origin_date = fmt_time(tm[21]), target_end_date = fmt_time(tm[21 + horizon]))); identical(attr(score_long(z, tm, y), "levels"), c(0.025, 0.5, 0.975)) })

# ---- learned ensembles and the test between models
check("equal weights give the ordinary median", { x <- rnorm(6); abs(wmedian(x, rep(1/6, 6)) - median(x)) < 1e-12 && abs(wmedian(1:5, rep(.2, 5)) - 3) < 1e-12 })
set.seed(8); obs <- rpois(60, 50); base <- outer(rep(1, 60), qnorm(QL, 50, 7)); arr <- simplify2array(list(base, base + 15, base * 1.3))
check("the better model gets more weight, and weights add up to 1", all(sapply(names(LEARNED), function(m) { w <- learn_weights(arr, QL, obs, 15, m); which.max(w) == 1 && abs(sum(w) - 1) < 1e-9 && all(w > 0) })))
check("equal weights while there are few past dates", all(learn_weights(arr, QL, obs, 2, "score") == 1/3))
check("stacking finds the best average", { w <- learn_weights(arr, QL, obs, 15, "stack", 0); L <- limit(arr); s <- function(v) pinball(matrix(matrix(L, ncol = 3) %*% v, 60), QL, obs); g <- expand.grid(a = seq(0, 1, .05), b = seq(0, 1, .05)); g <- g[g$a + g$b <= 1, ]
  s(w) <= min(apply(g, 1, function(v) s(c(v, 1 - sum(v))))) * 1.001 })
check("one runaway member does not move the learned ensembles far", { a <- arr; a[, , 3] <- 1e6; all(mix(a, rep(1/3, 3), "score") < 100) && all(mix(a, rep(1/3, 3), "stack") < 130) })
al <- add_learned(ro$forecasts, tm, y)
check("learned ensembles forecast every date, quantiles ordered", { a <- al[al$model %in% LEARNED, ]; nrow(a) == 2 * sum(al$model == "GLM") && all(tapply(a$value[order(a$output_type_id)], paste(a$model, a$origin_date, a$horizon)[order(a$output_type_id)], function(v) all(diff(v) >= 0))) })
check("weights never use outcomes after the forecast date", { y2 <- y; cut <- match(unique(al$origin_date)[4], fmt_time(tm)); y2[(cut + 1):40] <- 9999; b <- add_learned(ro$forecasts, tm, y2); i <- al$model %in% LEARNED & match(al$origin_date, fmt_time(tm)) <= cut; identical(al$value[i], b$value[i]) })
fl <- run_models(c("Baseline", "GLM", "ETS", "Ensemble"), y[21:40], 3, "week", o); cl <- combine_learned(fl, ro$forecasts, tm, y, 40)
check("a new forecast can use the learned weights", all(LEARNED %in% names(cl)) && grepl("6 past dates", cl[["Weighted ensemble"]]$note) && nchar(explain(cl[["Stacked ensemble"]], "week")) > 50)
check("learned weights are refused without enough past dates", fails(combine_learned(fl, ro$forecasts, tm, y, 22), "at least 3"))
S <- function(n, shift, h = 1) { o <- as.character(as.Date("2024-01-06") + 7 * seq_len(n)); rbind(data.frame(model = "A", origin_date = o, horizon = h, wis = rnorm(n, 10 + shift)), data.frame(model = "Baseline", origin_date = o, horizon = h, wis = rnorm(n, 10))) }
set.seed(9); d <- dm_test(S(40, -2)); check("a clearly better model is found", d$p < 0.01 && d$upper < 0 && d$diff < -1.5)
pv <- replicate(400, dm_test(S(20, 0))$p); check(sprintf("equal models are rarely called different: %.1f%%", 100 * mean(pv < .05)), mean(pv < .05) < 0.08)
check("no test with too few dates", is.na(dm_test(S(11, -2))$p) && is.na(dm_test(S(20, -2, 8))$p) && !is.na(dm_test(S(24, -2, 8))$p))
check("dates and years sort in time order", { s <- S(15, 0); i <- rep(seq_len(15), 2); s$origin_date <- as.character(2000 + i); a <- dm_test(s); identical(a, dm_test(s[sample(30), ])) })
check("quantile curve of perfect forecasts is the diagonal", { k <- as.Date("2024-01-01") + 1:4000; v <- rnorm(4000); q <- data.frame(model = "A", target_end_date = rep(as.character(k), 3), output_type_id = rep(c(.1, .5, .9), each = 4000), value = rep(qnorm(c(.1, .5, .9)), each = 4000)); all(abs(quantile_curve(q, k, v)$actual - c(.1, .5, .9)) < .03) })

# ---- several waves
p <- c(log(c(500, 900)), 5, 14, log(0.6)); num <- sapply(1:5, function(i) { q <- p; q[i] <- q[i] + 1e-6; (wave_mean(q, 1:20) - wave_mean(p, 1:20)) / 1e-6 })
check("wave derivatives are right", max(abs(num - wave_jac(p, 1:20))) < 1e-3)
check("one wave gives the logistic curve", max(abs(wave_mean(c(log(800), 9, log(.5)), 1:20) - diff(800 * plogis(.5 * (0:20 - 9))))) < 1e-9)
W <- function(K) wave_mean(c(log(c(2000, 3000, 2500)[1:K]), c(7, 20, 33)[1:K], log(.6)), 1:c(16, 30, 42)[K]); ob <- modifyList(o, list(B = 30)); best <- function(f) which.max(f$waves$weights)
set.seed(4); mw <- lapply(1:3, function(K) { mu <- W(K) + 2; fit_model("Multi-wave", rnbinom(length(mu), mu = mu, size = mu / 2), 4, "week", ob) })
check("finds 1, 2 and 3 waves when they are there", identical(vapply(mw, best, 1L), 1:3))
check("finds where the waves are", max(abs(sort(mw[[3]]$waves$p[4:6]) - c(7, 20, 33))) < 1.5)
check("multi-wave forecast is a proper forecast", all(sapply(mw, function(f) all(apply(f$q, 1, diff) >= 0) && all(f$q >= 0) && nchar(explain(f, "week")) > 80 && !grepl("NA|Inf", explain(f, "week")))))
check("waves cope with gaps, zeros, and every error type", { z <- round(W(2)); z[c(4, 11)] <- NA; z[1:2] <- 0; all(sapply(c("nb", "poisson", "normal"), function(m) { f <- fit_model("Multi-wave", z, 3, "week", modifyList(ob, list(family = m))); is.null(f$error) && best(f) >= 2 })) })
set.seed(6); fa <- replicate(60, { mu <- pmax(wave_mean(c(log(4000), 12, log(.5)), 1:24), .05); fit_waves(rnbinom(24, mu = mu, size = mu / 3), 1, "week", modifyList(ob, list(B = 1)))$waves$new >= NEW_WAVE })
check(sprintf("no new wave, few alarms: %.0f%%", 100 * mean(fa)), mean(fa) < 0.06)
set.seed(7); al2 <- replicate(40, { mu <- wave_mean(c(log(c(3000, 6000)), 8, 25, log(.6)), 1:24); fit_waves(rnbinom(24, mu = mu, size = mu / 2), 1, "week", modifyList(ob, list(B = 1)))$waves$new >= NEW_WAVE })
check(sprintf("a strong new wave is noticed: %.0f%%", 100 * mean(al2)), mean(al2) > 0.8)
check("the wave plot draws, also with gaps at the start", { f <- fit_model("Multi-wave", c(NA, NA, round(W(2))), 4, "week", ob); inherits(ggplot2::ggplot_build(plot_waves(f, as.Date("2024-01-06") + 7 * 0:31, c(NA, NA, round(W(2))), 4, "week", "x")), "ggplot_built") })
check("R code for waves gives the same forecast", { f <- mw[[1]]; set.seed(4); mu <- W(1) + 2; yy <- rnbinom(length(mu), mu = mu, size = mu / 2); txt <- sub("round\\((.*)\\)   #.*$", "\\1", r_code(f, yy, 4, "week")); max(abs(eval(parse(text = txt), new.env()) - f$q[, c(2, 7, 12, 17, 22)])) < 1e-9 })

# ---- learning models
set.seed(11); X <- matrix(rnorm(120 * 12), 120); X[, 2] <- X[, 1] + 0.3 * X[, 2]; v <- X[, 1] - 0.5 * X[, 5] + rnorm(120); lam <- c(0.8, 0.2, 0.05, 0.005); b <- .Call(C_lasso, X, v, lam)
S <- scale(X) * sqrt(120 / 119); check("lasso solves its problem (optimality conditions)", all(sapply(1:4, function(l) { bs <- b[-1, l] * apply(X, 2, function(x) sqrt(mean((x - mean(x))^2))); g <- crossprod(S, v - cbind(1, X) %*% b[, l]) / 120
  on <- bs != 0; all(abs(g[on] - lam[l] * sign(bs[on])) < 1e-4) && all(abs(g[!on]) <= lam[l] + 1e-4) })))
if (requireNamespace("glmnet", quietly = TRUE)) check("lasso agrees with glmnet", max(abs(b - as.matrix(stats::coef(glmnet::glmnet(X, v, lambda = lam, thresh = 1e-14))))) < 2e-3)
check("one tree finds the best split", { x <- cbind(c(1:20)); z <- rep(c(0, 5), c(12, 8)); all(abs(boost(x, z, cbind(c(12, 13)), trees = 1, depth = 1, rate = 1, min = 2) - c(0, 5)) < 1e-12) })
if (requireNamespace("gbm", quietly = TRUE)) check("boosted trees agree with gbm", { D <- data.frame(X[, 1:3], v); m <- gbm::gbm(v ~ ., data = D, distribution = "gaussian", n.trees = 100, interaction.depth = 1, shrinkage = 0.1, n.minobsinnode = 10, bag.fraction = 1)
  max(abs(predict(m, D, n.trees = 100) - boost(X[, 1:3], v, X[, 1:3], trees = 100, depth = 1, rate = 0.1))) < 1e-9 })
check("boosted trees learn an interaction", { A <- matrix(runif(900, -1, 1), 300); z <- A[, 1] * (A[, 2] > 0); cor(boost(A[1:200, ], z[1:200], A[201:300, ]), z[201:300]) > 0.9 })
# one series leads the other by two steps
set.seed(12); lead <- 200 + 80 * sin(1:122 / 5) + 40 * sin(1:122 / 2.3); two <- cbind(follow = rpois(120, lead[1:120]), lead = rpois(120, lead[3:122]))
lf <- lapply(stats::setNames(LEARN, LEARN), function(m) fit_model(m, two[85:104, 1], 4, "index", o, hist = two[1:104, ]))
check("learning models give proper forecasts", all(sapply(lf, function(f) is.null(f$error) && all(apply(f$q, 1, diff) >= 0) && all(f$q >= 0) && length(f$fitted) == 20 && nchar(explain(f, "week")) > 100)))
check("VAR lasso uses the leading series", { e <- function(m) mean(sapply(90:112, function(i) abs(fit_model(m, two[(i - 19):i, 1], 2, "index", o, hist = two[1:i, ])$q[2, 12] - two[i + 2, 1]))); e("VAR lasso") < 0.9 * e("Lasso") })
check("learning models never see past the forecast date", { A <- two; A[105:120, ] <- 1e6; h1 <- rolling(1:120, two[, 1], "index", LEARN, 20, 2, 4, 1, o, last = 105, hist = two)$forecasts; A2 <- rolling(1:120, two[, 1], "index", LEARN, 20, 2, 4, 1, o, last = 105, hist = A)$forecasts; identical(h1, A2) })
check("learning models say why they cannot run", grepl("at least 30", fit_model("Lasso", y[1:20], 2, "week", o)$error) && grepl("two series", fit_model("VAR lasso", two[85:104, 1], 2, "week", o, hist = two[1:104, 1, drop = FALSE])$error))
check("they cope with gaps, a late start and negative values", { A <- two; A[c(50, 51, 90), ] <- NA; A[1:15, 1] <- NA; all(sapply(LEARN, function(m) is.null(fit_model(m, A[85:104, 1], 3, "week", o, hist = A[1:104, ])$error) && is.null(fit_model(m, two[85:104, 1] - 200, 3, "week", o, hist = two[1:104, ] - 200)$error))) })

# ---- interval correction
set.seed(13); mk <- function(sd, n = 30) do.call(rbind, lapply(1:n, function(i) data.frame(model = "A", origin_date = as.character(i), target_end_date = as.character(i + 1), horizon = 1, output_type_id = QL, value = qnorm(QL, 100, sd)))); yn <- rnorm(31, 100, 10)
inside <- function(d) mean(sapply(16:30, function(i) { e <- d[d$origin_date == i, ]; yn[i + 1] >= e$value[2] && yn[i + 1] <= e$value[22] }))
wid <- function(d) { e <- d[d$origin_date == "30", ]; e$value[22] - e$value[2] }
check("too narrow intervals are widened, too wide ones narrowed", { n <- calibrate(mk(4), 1:31, yn); w <- calibrate(mk(30), 1:31, yn); wid(n) > 1.5 * wid(mk(4)) && wid(w) < 0.8 * wid(mk(30)) && inside(n) > inside(mk(4)) })
check("the median stays, quantiles stay ordered", { n <- calibrate(mk(4), 1:31, yn); all(abs(n$value[n$output_type_id == 0.5] - 100) < 1e-4) && all(tapply(n$value, n$origin_date, function(v) all(diff(v) >= 0))) })
check("the correction never uses later outcomes", { y2 <- yn; y2[21:31] <- 1e5; a <- calibrate(mk(4), 1:31, yn); b <- calibrate(mk(4), 1:31, y2); i <- as.numeric(a$origin_date) <= 20; identical(a$value[i], b$value[i]) && !identical(a$value, b$value) })
check("a new forecast is corrected the same way", { q <- rbind(qnorm(QL, 100, 4)); f <- calibrate(mk(4), 1:31, yn, list(A = list(model = "A", q = q)), 30)$A; d <- calibrate(mk(4), 1:31, yn); max(abs(f$q - d$value[d$origin_date == "30"])) < 1e-3 && grepl("past errors", f$note) })
check("no correction with too few past dates", { f <- calibrate(mk(4), 1:31, yn, list(A = list(model = "A", q = rbind(QL))), 3)$A; identical(f$q, rbind(QL)) })

# ---- one row per case, and model suggestions
ll <- data.frame(id = 1:7, onset = c("2025-01-01", "2025-01-04", "2025-01-05", "", "2025-01-30", "2025-03-01", "2025-03-10"), district = c("A", "B", "A", "A", "B", "", "A"), stringsAsFactors = FALSE)
cw <- count_cases(ll, "onset", "week", "district")
check("cases are counted in weeks ending Saturday, with empty weeks as 0", fmt_time(cw$time)[1] == "2025-01-04" && all(format(cw$time, "%u") == "6") && identical(cw$y[["All cases"]][1:5], c(2, 1, 0, 0, 1)) && cw$freq == "week")
check("groups add up to the total", all(rowSums(cw$y[-1]) == cw$y[["All cases"]]) && setequal(names(cw$y)[-1], c("A", "B", "Unknown")))
check("an unfinished last week is dropped and every omission is reported", max(cw$time) == as.Date("2025-03-08") && sum(cw$y[["All cases"]]) == 5 && any(grepl("before it ended", cw$notes$text)) && any(grepl("1 row without a date", cw$notes$text)))
check("counting per day and month", { set.seed(2); D <- data.frame(d = format(as.Date("2024-01-15") + sort(sample(0:400, 300, TRUE)), "%m/%d/%Y"), stringsAsFactors = FALSE); a <- count_cases(D, "d", "day"); b <- count_cases(D, "d", "month"); a$freq == "day" && b$freq == "month" && sum(a$y[[1]]) == 300 && all(fmt_time(b$time)[1:2] == c("2024-01-31", "2024-02-29")) && sum(b$y[[1]]) < 300 })
check("bad line lists are refused with a reason", fails(count_cases(transform(ll, onset = "soon"), "onset"), "does not hold dates") && fails(count_cases(transform(ll, onset = replace(onset, 1, "1825-01-01")), "onset"), "typing error"))
sm <- function(...) suggest_models(...)$models
check("suggestions leave out only what cannot run", identical(setdiff(c("ARIMA", "ETS", "GAM", "Richards", "Multi-wave", LEARN), sm(rpois(20, 50), 60, 3)), character()) && !any(LEARN %in% sm(rpois(20, 50), 20, 3)) && !"VAR lasso" %in% sm(rpois(20, 50), 60, 1) && !"Richards" %in% sm(c(5, NA, 9:20), 60, 2) && !"Multi-wave" %in% sm(-5:20, 60, 2))
check("every suggested model runs", { set.seed(3); H <- cbind(a = rpois(60, 40 + 30 * sin(1:60 / 6)), b = rpois(60, 50)); all(sapply(list(H, H[41:60, ], { G <- H; G[50, 1] <- NA; G }), function(M) { N <- nrow(M); y <- M[(N - 19):N, 1]; all(sapply(run_models(sm(y, N, 2), y, 3, "week", o, NULL, M), function(f) is.null(f$error))) })) })

# ---- search for the best growth curve
check("generalized Richards never fits worse than the curves inside it", { x <- cbind(0:29, c(4, 0, 2, 3, 2, 2, 2, 1, 1, 1, 1, 1, 79, 46, 63, 103, 185, 228, 276, 405, 530, 705, 1181, 2086, 2526, 2054, 2445, 3319, 4729, 4261)); all(vapply(1:6, function(s) { set.seed(s); f <- vapply(c(2, 1, 4), function(m) fit_growth(x, m, 1)$fval, 0); f[1] <= min(f[2:3]) + 0.01 }, NA)) })

cat("\n", n_ok, " passed, ", n_bad, " failed\n", sep = ""); if (n_bad) quit(status = 1)
