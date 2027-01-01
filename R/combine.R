# Ensembles with weights learned from past forecasts, and a test of whether one model really beats another.

LEARNED <- c(score = "Weighted ensemble", stack = "Stacked ensemble")
MIN_PAST <- 3      # equal weights until this many past dates have outcomes

# Weighted median. With equal weights it is the ordinary median.
wmedian <- function(x, w) { o <- order(x); w <- w[o]; stats::approx(cumsum(w) - w / 2, x[o], 0.5, rule = 2, ties = "ordered")$y }

# Arrays below are forecast x quantile x model. One runaway member would ruin an average, so stacking first
# limits every member to between half and twice the middle one.
limit <- function(a) { m <- apply(a, 1:2, stats::median); for (j in seq_len(dim(a)[3])) a[, , j] <- pmin(pmax(a[, , j], m - abs(m) / 2), m + abs(m)); a }
mix <- function(a, w, method) { q <- if (method == "score") apply(a, 1:2, wmedian, w) else apply(limit(a), 1:2, function(v) sum(v * w)); matrix(q, dim(a)[1]) }

# Mean pinball loss (half the WIS) of a forecast x quantile matrix
pinball <- function(q, l, y) { e <- y - q; L <- rep(l, each = length(y)); mean(pmax(L * e, (L - 1) * e)) }

# score: weights proportional to 1 / WIS. stack: the average that would have scored best on the past dates.
# Both are pulled towards equal weights, as if 5 more dates had favoured no model. n: past dates.
learn_weights <- function(a, l, y, n, method, pull = 5) {
  M <- dim(a)[3]; eq <- rep(1 / M, M)
  if (n < MIN_PAST || !length(y)) return(eq)
  if (method == "stack") a <- limit(a)
  loss <- apply(a, 3, pinball, l, y); w <- 1 / pmax(loss, 1e-9); w <- w / sum(w)
  if (method == "stack") {
    X <- matrix(a, ncol = M); L <- rep(l, each = length(y)); s <- mean(loss) + 1e-12
    soft <- function(b) { z <- exp(b - max(b)); z / sum(z) }
    f <- function(b) { e <- y - X %*% soft(b); mean(pmax(L * e, (L - 1) * e)) / s }
    g <- function(b) { w <- soft(b); d <- -colMeans(X * as.numeric(L - (y < X %*% w))) / s; w * (d - sum(w * d)) }
    w <- soft(stats::optim(log(w), f, g, method = "BFGS", control = list(maxit = 200))$par)
  }
  (n * w + pull * eq) / (n + pull)
}

# Weights for a forecast from row `origin`, using only past forecasts whose outcomes were known by then
weights_at <- function(fc, time, y, origin, members) {
  t <- fmt_time(time); k <- match(fc$target_end_date, t)
  p <- fc[fc$model %in% members & !is.na(k) & k <= origin & !is.na(y[k]), ]
  w <- matrix(1 / length(members), length(members), length(LEARNED), dimnames = list(members, LEARNED)); n <- 0
  if (nrow(p)) {
    a <- tapply(p$value, list(paste(p$origin_date, p$target_end_date), p$output_type_id, factor(p$model, members)), sum)
    a <- a[apply(!is.na(a), 1, all), , , drop = FALSE]
    key <- strsplit(as.character(rownames(a)), " "); n <- length(unique(vapply(key, `[`, "", 1))); obs <- y[match(vapply(key, `[`, "", 2), t)]
    for (m in names(LEARNED)) w[, LEARNED[[m]]] <- learn_weights(a, as.numeric(colnames(a)), obs, n, m)
  }
  list(w = w, n = n)
}

# Add learned ensembles to past forecasts. Members are those of the plain ensemble: every model except the baseline.
add_learned <- function(fc, time, y, which = LEARNED) {
  out <- lapply(unique(fc$origin_date), function(d) {
    now <- fc[fc$origin_date == d & !(fc$model %in% c("Baseline", "Ensemble", LEARNED)), ]; members <- unique(now$model)
    if (length(members) < 2) return(NULL)
    e <- weights_at(fc, time, y, match(d, fmt_time(time)), members); r <- now[now$model == members[1], ]
    a <- array(now$value, c(nrow(r), 1, length(members)))
    do.call(rbind, lapply(names(LEARNED)[LEARNED %in% which], function(m) { r$model <- LEARNED[[m]]; r$value <- signif(mix(a, e$w[, LEARNED[[m]]], m)[, 1], 7); r }))
  })
  rbind(fc, do.call(rbind, out))
}

# The same for a new forecast. fits: from run_models(); fc: past forecasts from rolling().
combine_learned <- function(fits, fc, time, y, origin, which = LEARNED) {
  ok <- Filter(function(f) is.null(f$error) && f$model %in% setdiff(fc$model, c("Baseline", "Ensemble", LEARNED)), fits)
  if (length(ok) < 2) stop("needs at least two working models that were also evaluated")
  nm <- vapply(ok, `[[`, "", "model"); e <- weights_at(fc, time, y, origin, nm)
  if (e$n < MIN_PAST) stop("needs forecasts from at least ", MIN_PAST, " earlier dates with known outcomes")
  a <- simplify2array(lapply(ok, `[[`, "q")); fa <- vapply(ok, `[[`, numeric(length(ok[[1]]$fitted)), "fitted"); dim(fa) <- c(dim(fa)[1], 1, length(ok))
  out <- lapply(names(LEARNED)[LEARNED %in% which], function(m) { w <- e$w[, LEARNED[[m]]]; o <- order(-w)
    list(model = LEARNED[[m]], q = tidy_q(mix(a, w, m), FALSE), fitted = mix(fa, w, m)[, 1], resid = NULL, k = NA, aicc = NA,
         spec = paste0(if (m == "score") "Weighted median: " else "Weighted average: ", paste0(nm[o], " ", round(100 * w[o]), "%", collapse = ", ")),
         note = paste0("Its weights were learned from ", e$n, " past dates.")) })
  c(fits, stats::setNames(out, vapply(out, `[[`, "", "model")))
}

# Conformal correction of the intervals. For each central interval, how many half-widths from the median did past outcomes
# fall? The matching quantile of those distances stretches (or narrows) the interval. It is pulled towards no change while
# there are few past dates and limited to 5 times. A, N: forecast x quantile matrices, past and new; y: past outcomes.
conformal <- function(A, y, N, dates, pull = 5, most = 5) {
  mid <- 12; d <- y - A[, mid]; k <- length(y); c <- rep(1, length(QL))
  for (j in 1:11) { half <- ifelse(d > 0, A[, 24 - j] - A[, mid], A[, mid] - A[, j]) + 1e-9
    c[c(j, 24 - j)] <- sort(abs(d) / half)[min(k, ceiling((k + 1) * (1 - 2 * QL[j])))] }
  c <- pmin(pmax(c, 1 / most), most)^(dates / (dates + pull)); Q <- N[, mid] + (N - N[, mid]) * rep(c, each = nrow(N))
  for (j in 11:1) { Q[, j] <- pmin(Q[, j], Q[, j + 1]); Q[, 24 - j] <- pmax(Q[, 24 - j], Q[, 23 - j]) }      # wider intervals hold narrower ones
  Q
}

# Correct past forecasts (rows of a table like rolling()$forecasts), each date from outcomes known by then.
# new: optionally, fits from run_models() made at row `origin`, to correct instead.
calibrate <- function(fc, time, y, new = NULL, origin = NULL) {
  t <- fmt_time(time); low <- if (all(y >= 0, na.rm = TRUE)) 0 else -Inf
  known <- function(d, o) { k <- match(d$target_end_date, t); d[!is.na(k) & k <= o & !is.na(y[k]), ] }
  wide <- function(d) matrix(d$value[order(d$origin_date, d$horizon, d$output_type_id)], ncol = length(QL), byrow = TRUE)
  fix <- function(past, N) { n <- length(unique(past$origin_date)); if (n < MIN_PAST) return(NULL)
    obs <- past[past$output_type_id == 0.5, ]; obs <- obs[order(obs$origin_date, obs$horizon), ]
    pmax(conformal(wide(past), y[match(obs$target_end_date, t)], N, n), low) }
  if (!is.null(new)) return(lapply(new, function(f) { q <- if (is.null(f$error)) fix(known(fc[fc$model == f$model, ], origin), f$q); if (!is.null(q)) { f$q <- q; f$note <- c(f$note, "Intervals corrected from its own past errors.") }; f }))
  do.call(rbind, lapply(split(fc, fc$model), function(d) { raw <- d; for (o in unique(raw$origin_date)) { i <- which(raw$origin_date == o); i <- i[order(raw$horizon[i], raw$output_type_id[i])]
    q <- fix(known(raw, match(o, t)), wide(raw[i, ])); if (!is.null(q)) d$value[i] <- signif(as.numeric(t(q)), 7) }; d }))
}

# Diebold-Mariano test on the WIS of each model against a reference. Forecasts from neighbouring dates share
# outcomes, so the variance uses a few slow cosine waves and a t distribution, which stays honest with few dates
# (equal-weighted cosine: Lazarus et al. 2018; for forecasts: Coroneo & Iacone 2020).
dm_test <- function(s, ref = "Baseline", every = 1) {
  s <- common_tasks(s); h <- ceiling(max(s$horizon) / every)
  d <- tapply(s$wis, list(s$origin_date, s$model), mean); d <- d[order(parse_time(rownames(d))), , drop = FALSE]; n <- nrow(d)
  ok <- n >= max(12, 3 * h); b <- max(2, floor(min(0.4 * n^(2 / 3), n / (2 * h))))
  out <- do.call(rbind, lapply(setdiff(colnames(d), ref), function(m) { x <- d[, m] - d[, ref]
    se <- if (ok) sqrt(mean(vapply(seq_len(b), function(j) sqrt(2 / n) * sum(x * cos(pi * j * (seq_len(n) - 0.5) / n)), 0)^2) / n) else NA
    data.frame(model = m, diff = mean(x), lower = mean(x) - stats::qt(0.975, b) * se, upper = mean(x) + stats::qt(0.975, b) * se, p = 2 * stats::pt(-abs(mean(x) / se), b)) }))
  out <- out[order(out$diff), ]; rownames(out) <- NULL
  attr(out, "n") <- n; attr(out, "need") <- max(12, 3 * h); out
}

# For each quantile level, the share of observations at or below that quantile (ties count half)
quantile_curve <- function(fc, time, y) {
  fc$y <- y[match(fc$target_end_date, fmt_time(time))]; fc <- fc[!is.na(fc$y), ]
  fc$actual <- ((fc$y < fc$value) + (fc$y <= fc$value)) / 2
  a <- stats::aggregate(actual ~ output_type_id + model, fc, mean); names(a)[1] <- "nominal"; a
}
