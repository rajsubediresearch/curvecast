# Scoring and rolling evaluation.

# Weighted interval score for one forecast, any symmetric set of quantile levels
# that includes the median (Bracher et al. 2021), split into its three parts
wis <- function(q, levels, y) {
  o <- order(levels); q <- q[o]; levels <- levels[o]
  K <- (length(levels) - 1) / 2; mid <- K + 1
  lo <- q[seq_len(K)]; up <- q[length(q) + 1 - seq_len(K)]; a <- 2 * levels[seq_len(K)]
  w <- 1 / (K + 0.5)
  med <- 0.5 * abs(y - q[mid])
  c(wis = NA, spread = w * sum(a / 2 * (up - lo)),
    under = w * (sum(pmax(y - up, 0)) + med * (y > q[mid])),
    over = w * (sum(pmax(lo - y, 0)) + med * (y < q[mid]))) |> (\(v) { v[1] <- sum(v[-1]); v })()
}

symmetric_levels <- function(l) {
  l <- sort(unique(round(l, 4)))
  l[round(1 - l, 4) %in% l]
}

# Score a long table against the observed series. obs: list(time = character, y).
# All models are scored on the quantile levels they share.
score_long <- function(fc, time, y, log_scale = FALSE) {
  fc$y <- y[match(fc$target_end_date, fmt_time(time))]
  fc <- fc[!is.na(fc$y), ]
  if (!nrow(fc)) return(NULL)
  fc$output_type_id <- round(fc$output_type_id, 4)
  shared <- symmetric_levels(Reduce(intersect, split(fc$output_type_id, fc$model)))
  if (!0.5 %in% shared) stop("Every model needs a median (quantile 0.5).")
  fc <- fc[fc$output_type_id %in% shared, ]
  key <- interaction(fc$model, fc$origin_date, fc$horizon, drop = TRUE, lex.order = TRUE)
  out <- do.call(rbind, lapply(split(fc, key), function(d) {
    if (nrow(d) != length(shared)) return(NULL)
    d <- d[order(d$output_type_id), ]; q <- d$value; obs <- d$y[1]; l <- d$output_type_id
    at <- function(p) { i <- match(round(p, 4), l); if (is.na(i)) NA else q[i] }
    inside <- function(p) { a <- at((1 - p) / 2); b <- at((1 + p) / 2); as.numeric(obs >= a & obs <= b) }
    med <- at(0.5)
    s <- if (log_scale) wis(log1p(pmax(q, 0)), l, log1p(max(obs, 0))) else wis(q, l, obs)
    data.frame(model = d$model[1], origin_date = d$origin_date[1], horizon = d$horizon[1],
               target_end_date = d$target_end_date[1], observed = obs, median = med,
               wis = s[["wis"]], spread = s[["spread"]], under = s[["under"]], over = s[["over"]],
               ae = abs(obs - med), se = (obs - med)^2, in50 = inside(0.5), in80 = inside(0.8), in95 = inside(0.95))
  }))
  rownames(out) <- NULL
  attr(out, "levels") <- shared
  out
}

# Average over the tasks (origin x horizon) that every model forecast, so no
# model looks good by skipping the hard weeks
common_tasks <- function(s) {
  id <- paste(s$origin_date, s$horizon)
  n <- table(id)
  s[id %in% names(n)[n == length(unique(s$model))], ]
}

summarise_scores <- function(s, by = NULL) {
  g <- s[c("model", by)]
  a <- stats::aggregate(s[c("wis", "spread", "under", "over", "ae", "se", "in50", "in80", "in95")], g, mean, na.action = NULL)
  a$n <- stats::aggregate(s["wis"], g, length)$wis
  a$rmse <- sqrt(a$se); a$se <- NULL
  base <- a[a$model == "Baseline", c(by, "wis"), drop = FALSE]
  a$rel_wis <- if (!nrow(base)) NA else if (is.null(by)) a$wis / base$wis else
    a$wis / base$wis[match(do.call(paste, a[by]), do.call(paste, base[by]))]
  a[if (is.null(by)) order(a$wis) else order(a[[by[1]]], a$wis), ]
}

# How often observations fell inside each central interval
coverage_curve <- function(fc, time, y) {
  fc$y <- y[match(fc$target_end_date, fmt_time(time))]
  fc <- fc[!is.na(fc$y), ]
  l <- symmetric_levels(fc$output_type_id); l <- l[l < 0.5]
  do.call(rbind, lapply(split(fc, fc$model), function(d) do.call(rbind, lapply(l, function(a) {
    id <- paste(d$origin_date, d$horizon)
    lo <- d[abs(d$output_type_id - a) < 1e-6, ]; up <- d[abs(d$output_type_id - (1 - a)) < 1e-6, ]
    if (!nrow(lo) || !nrow(up)) return(NULL)
    up <- up[match(paste(lo$origin_date, lo$horizon), paste(up$origin_date, up$horizon)), ]
    data.frame(model = d$model[1], nominal = 1 - 2 * a, actual = mean(lo$y >= lo$value & lo$y <= up$value))
  })))) |> `rownames<-`(NULL)
}

# Re-forecast from many past dates, each time using only data up to that date
rolling <- function(time, y, freq, models, window, h, n_origins = 12, every = 1,
                    o = default_options(), series = "Series", last = length(y), progress = function(i, n) NULL, hist = cbind(y)) {
  ends <- rev(seq(last - 1, by = -every, length.out = n_origins))
  ends <- ends[ends >= window]
  if (!length(ends)) stop("The series is too short for this window. Use a shorter fitting window.")
  out <- fails <- list()
  for (i in seq_along(ends)) {
    progress(i, length(ends))
    e <- ends[i]; idx <- (e - window + 1):e
    fits <- run_models(models, y[idx], h, freq, o, time[idx], hist[seq_len(e), , drop = FALSE])
    out[[i]] <- to_long(fits, series, time[e], freq)
    bad <- Filter(function(f) !is.null(f$error), fits)
    if (length(bad)) fails[[i]] <- data.frame(model = names(bad), origin_date = fmt_time(time[e]), reason = vapply(bad, `[[`, "", "error"))
  }
  if (is.null(do.call(rbind, out))) stop("No model could be fitted at any of the dates.")
  list(forecasts = do.call(rbind, out), failures = do.call(rbind, fails))
}

# Forecasts made elsewhere. Two layouts: the long quantile table this app
# exports, or one file per forecast (Date, data, median, LB, UB; 95% interval)
# named <framework>-<model>-horizon-<h>-calibration-<n>-<location>-<date>.csv
read_external <- function(path, name, series, freq) {
  d <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  long <- c("model", "origin_date", "target_end_date", "output_type_id", "value")
  if ("target_date" %in% names(d) && !"target_end_date" %in% names(d)) d$target_end_date <- d$target_date
  iso <- function(x) { t <- parse_time(x); if (is.null(t)) stop(name, ": dates could not be read."); fmt_time(t) }
  if (all(long %in% names(d))) {
    if ("series" %in% names(d)) d <- d[d$series == series, ]
    if ("output_type" %in% names(d)) d <- d[d$output_type == "quantile", ]
    if (!nrow(d)) stop(name, ": no quantile forecasts for '", series, "'.")
    d$output_type_id <- as.numeric(d$output_type_id)
    d$origin_date <- iso(d$origin_date); d$target_end_date <- iso(d$target_end_date)
  } else if (all(c("Date", "median", "LB", "UB") %in% names(d))) {
    m <- regmatches(name, regexec("^(.*)-horizon-([0-9]+)-calibration-([0-9]+)-(.*?)-([0-9]{4}|[0-9]{2}-[0-9]{2}-[0-9]{4}|[0-9]{4}-[0-9]{2}-[0-9]{2})\\.csv$", name, perl = TRUE))[[1]]
    if (!length(m)) stop(name, ": the file name must follow <framework>-<model>-horizon-<h>-calibration-<n>-<location>-<date>.csv")
    if (m[5] != series) stop(name, ": is for '", m[5], "', not '", series, "'.")
    t <- parse_time(d$Date); o <- parse_time(m[6])
    if (is.null(t)) stop(name, ": dates could not be read.")
    keep <- t > o; v <- d[keep, ]
    d <- data.frame(model = m[2], origin_date = fmt_time(o), target_end_date = rep(fmt_time(t[keep]), 3),
                    output_type_id = rep(c(0.025, 0.5, 0.975), each = sum(keep)), value = as.numeric(c(v$LB, v$median, v$UB)))
  } else stop(name, ": needs the columns ", paste(long, collapse = ", "), " (or Date, median, LB, UB).")
  # Horizon: steps from origin to target
  a <- parse_time(d$origin_date); b <- parse_time(d$target_end_date)
  per <- c(day = 1, week = 7, month = 30.44, quarter = 91.3, year = if (inherits(a, "Date")) 365.25 else 1, index = 1)[[freq]]
  d$horizon <- ceiling(as.numeric(b - a) / per - 0.1)
  d <- d[d$horizon >= 1, ]
  d$model <- ifelse(d$model %in% c(MODELS, LEARNED), paste(d$model, "(uploaded)"), d$model)
  data.frame(model = d$model, series = series, origin_date = d$origin_date, horizon = d$horizon,
             target_end_date = d$target_end_date, output_type = "quantile", output_type_id = d$output_type_id, value = d$value)
}
