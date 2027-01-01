# Plots. Each model keeps one colour everywhere.
utils::globalVariables(c("k", "l", "l50", "l95", "m", "model", "part", "q25", "q500", "q975", "r", "u50", "u95", "v", "w"))      # columns used inside aes()

MODEL_COLS <- c(Baseline = "#7a7a7a", ARIMA = "#257de0", ETS = "#f47230", GLM = "#00b894", GAM = "#f2a600", Prophet = "#ee7fac",
  GGM = "#0a7d8c", Logistic = "#c23b5a", Richards = "#8c5a2b", Gompertz = "#3b4cc0", `Gen. logistic` = "#5b8c2a", `Gen. Richards` = "#8a4b9e", `Multi-wave` = "#d1495b", Lasso = "#008a8a", `VAR lasso` = "#00658f", `Boosted trees` = "#7c9a00", Ensemble = "#6a4ce2",
  `Weighted ensemble` = "#b0157a", `Stacked ensemble` = "#4a4a9c")
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e7e7e7"

model_cols <- function(m) {
  m <- unique(as.character(m)); extra <- setdiff(m, names(MODEL_COLS))
  c(MODEL_COLS[intersect(names(MODEL_COLS), m)], stats::setNames(rep_len(c("#008a17", "#ec4647", "#7a4a1e"), length(extra)), extra))
}
model_order <- function(m) { all <- c(MODELS, LEARNED); factor(m, c(intersect(all, unique(m)), sort(setdiff(unique(m), all)))) }

theme_fw <- function() ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(
  text = ggplot2::element_text(colour = INK), axis.text = ggplot2::element_text(colour = INK2), axis.title = ggplot2::element_text(colour = INK2),
  panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_line(colour = GRID, linewidth = 0.4),
  axis.line.x = ggplot2::element_line(colour = "#c2c2c2", linewidth = 0.4), strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = 13),
  plot.title.position = "plot", plot.caption.position = "plot", plot.caption = ggplot2::element_text(hjust = 0, colour = INK2), legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_blank(), panel.spacing = ggplot2::unit(1.2, "lines"))

num_lab <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
y_scale <- function(log) if (log) ggplot2::scale_y_continuous(trans = "log1p", labels = num_lab, breaks = function(l) { b <- c(0, 1, 3, 10, 30, 100, 300, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5, 1e6, 1e7); b[b <= max(l)] }) else
  ggplot2::scale_y_continuous(labels = num_lab, expand = ggplot2::expansion(c(0.02, 0.05)))
x_scale <- function(t) if (inherits(t, "Date")) ggplot2::scale_x_date(date_labels = if (diff(range(as.numeric(t))) > 720) "%Y" else "%b %d\n%Y", breaks = function(l) pretty(l, 4)) else
  ggplot2::scale_x_continuous(breaks = function(l) { b <- pretty(l, 4); b[b == round(b)] })

# The whole series, with the fitting window and forecast period marked
plot_series <- function(time, y, origin, window, h, name) {
  n <- length(y); a <- max(1, origin - window + 1); d <- data.frame(t = time, y = y)
  ggplot2::ggplot(d, ggplot2::aes(t, y)) +
    ggplot2::annotate("rect", xmin = time[a], xmax = time[origin], ymin = -Inf, ymax = Inf, fill = "#257de0", alpha = 0.12) +
    ggplot2::geom_line(colour = INK, linewidth = 0.5, na.rm = TRUE) + ggplot2::labs(x = NULL, y = name) +
    y_scale(FALSE) + x_scale(time) + theme_fw()
}

fc_cols <- function(n, narrow = FALSE) if (narrow) 1 else if (n > 4) 3 else min(2, n)

plot_forecast <- function(fits, time, y, origin, window, h, freq, name, log = FALSE, narrow = FALSE) {
  ok <- Filter(function(f) is.null(f$error), fits)
  a <- max(1, origin - window + 1); idx <- a:origin
  lev <- vapply(ok, `[[`, "", "model")
  fut <- step_time(time[origin], seq_len(h), freq)
  fan <- do.call(rbind, lapply(ok, function(f) data.frame(model = f$model, t = fut, m = f$q[, 12], l95 = f$q[, 2], u95 = f$q[, 22], l50 = f$q[, 7], u50 = f$q[, 17])))
  # start each fan at the last observation so it reads as one picture
  fan <- rbind(fan, data.frame(model = lev, t = time[origin], m = y[origin], l95 = y[origin], u95 = y[origin], l50 = y[origin], u50 = y[origin]))
  fit <- do.call(rbind, lapply(ok, function(f) data.frame(model = f$model, t = time[idx], m = f$fitted)))
  obs <- data.frame(t = time[idx], y = y[idx], k = "Used for fitting")
  after <- if (origin < length(y)) seq(origin + 1, min(origin + h, length(y)))
  if (length(after)) obs <- rbind(obs, data.frame(t = time[after], y = y[after], k = "Held back"))
  obs$k <- factor(obs$k, c("Used for fitting", "Held back"))
  fan$model <- model_order(fan$model); fit$model <- model_order(fit$model)
  # Do not let one runaway interval flatten every panel
  top <- max(obs$y, fan$m, na.rm = TRUE); lim <- max(fan$u95, na.rm = TRUE)
  cut <- !log && lim > 2.2 * top
  cols <- model_cols(lev)
  p <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = fan, ggplot2::aes(t, ymin = l95, ymax = u95, fill = model), alpha = 0.18) +
    ggplot2::geom_ribbon(data = fan, ggplot2::aes(t, ymin = l50, ymax = u50, fill = model), alpha = 0.35) +
    ggplot2::geom_line(data = fit, ggplot2::aes(t, m, colour = model), linewidth = 0.6, na.rm = TRUE) +
    ggplot2::geom_line(data = fan, ggplot2::aes(t, m, colour = model), linewidth = 1) +
    ggplot2::geom_point(data = obs, ggplot2::aes(t, y, shape = k), colour = INK, fill = "white", size = 1.9, na.rm = TRUE) +
    ggplot2::scale_shape_manual(values = c("Used for fitting" = 16, "Held back" = 21), drop = TRUE) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") + ggplot2::scale_fill_manual(values = cols, guide = "none") +
    ggplot2::facet_wrap(~model, ncol = fc_cols(length(lev), narrow)) + ggplot2::labs(x = NULL, y = name) +
    y_scale(log) + x_scale(c(time[idx], fut)) + theme_fw()
  if (cut) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1.6 * top)) + ggplot2::labs(caption = "Some intervals run off the top; see the table.")
  p
}

plot_rolling <- function(fc, time, y, name, horizon, ncol = 2) {
  d <- fc[fc$horizon == horizon, ]
  w <- function(p) { x <- d[abs(d$output_type_id - p) < 1e-6, ]; stats::setNames(x[c("model", "target_end_date", "value")], c("model", "t", paste0("q", p * 1000))) }
  m <- Reduce(function(a, b) merge(a, b, by = c("model", "t"), all = TRUE), lapply(c(0.025, 0.5, 0.975), w))
  m$t <- if (inherits(time, "Date")) as.Date(m$t) else as.numeric(m$t)
  k <- time >= min(m$t) & time <= max(m$t); obs <- data.frame(t = time[k], y = y[k])
  m$model <- model_order(m$model); cols <- model_cols(m$model)
  top <- 3 * max(obs$y, m$q500, na.rm = TRUE)
  ggplot2::ggplot(m, ggplot2::aes(t)) +
    ggplot2::geom_linerange(ggplot2::aes(ymin = q25, ymax = q975, colour = model), linewidth = 1.6, alpha = 0.35, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(y = q500, colour = model), size = 2, na.rm = TRUE) +
    ggplot2::geom_line(data = obs, ggplot2::aes(y = y), colour = INK, linewidth = 0.6, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") + ggplot2::facet_wrap(~model, ncol = ncol) +
    ggplot2::coord_cartesian(ylim = c(min(0, obs$y, na.rm = TRUE), min(top, max(m$q975, obs$y, na.rm = TRUE)))) +
    ggplot2::labs(x = NULL, y = name) + y_scale(FALSE) + x_scale(m$t) + theme_fw()
}

plot_wis <- function(a) {
  m <- a[order(-a$wis), ]
  d <- do.call(rbind, lapply(c("spread", "over", "under"), function(k) data.frame(model = m$model, part = k, v = m[[k]])))
  d$model <- factor(d$model, m$model)
  lab <- c(spread = "Interval width", over = "Too high", under = "Too low")
  d$part <- factor(lab[d$part], rev(lab))
  ggplot2::ggplot(d, ggplot2::aes(v, model, fill = part)) + ggplot2::geom_col(width = 0.6, colour = "white", linewidth = 0.7) +
    ggplot2::geom_text(data = m, ggplot2::aes(wis, model, label = num_lab(signif(wis, 3))), inherit.aes = FALSE, hjust = -0.2, colour = INK, size = 4.2) +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#84b9f3", "#f47230", "#6a4ce2"), lab), breaks = unname(lab)) +
    ggplot2::scale_x_continuous(labels = num_lab, expand = ggplot2::expansion(c(0, 0.25))) + ggplot2::labs(x = "Mean WIS (lower is better)", y = NULL) +
    theme_fw() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_line(colour = GRID, linewidth = 0.4))
}

lines_by_model <- function(d, x, y) {
  d$model <- model_order(d$model); cols <- model_cols(d$model)
  short <- function(m) sub("(Weighted|Stacked) ensemble", "\\1", m)
  sh <- stats::setNames(rep_len(c(16, 17, 15, 18, 1, 2, 0, 5, 6, 3, 4, 7, 8), length(cols)), names(cols))
  ggplot2::ggplot(d, ggplot2::aes(.data[[x]], .data[[y]], colour = model, shape = model)) +
    ggplot2::scale_colour_manual(values = cols, labels = short) + ggplot2::scale_shape_manual(values = sh, labels = short) + theme_fw() +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 3, byrow = TRUE), shape = ggplot2::guide_legend(ncol = 3, byrow = TRUE)) +
    ggplot2::theme(legend.text = ggplot2::element_text(size = 11), legend.key.height = ggplot2::unit(0.9, "lines"))
}
plot_horizon <- function(b, freq) lines_by_model(b, "horizon", "wis") + ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 2.6) +
  ggplot2::scale_x_continuous(breaks = function(l) { p <- pretty(l, 6); p[p == round(p) & p >= 1] }) + ggplot2::scale_y_continuous(labels = num_lab, limits = c(0, NA)) +
  ggplot2::labs(x = paste0("Horizon (", FREQ_WORD[[freq]], "s ahead)"), y = "Mean WIS")

plot_coverage <- function(cv, labels = c("Interval", "Observations inside")) {
  pc <- function(x) paste0(round(100 * x), "%")
  lines_by_model(cv, "nominal", "actual") + ggplot2::annotate("segment", x = 0, y = 0, xend = 1, yend = 1, colour = "#9c9c9c", linewidth = 0.6, linetype = 2) +
    ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 2.4) + ggplot2::scale_x_continuous(labels = pc, limits = c(0, 1)) + ggplot2::scale_y_continuous(labels = pc, limits = c(0, 1)) +
    ggplot2::labs(x = labels[1], y = labels[2])
}

plot_fit <- function(f, time, y, name) {
  d <- data.frame(t = time, y = y, m = f$fitted)
  ggplot2::ggplot(d, ggplot2::aes(t)) + ggplot2::geom_point(ggplot2::aes(y = y), colour = INK, size = 2, na.rm = TRUE) +
    ggplot2::geom_line(ggplot2::aes(y = m), colour = model_cols(f$model)[[1]], linewidth = 1, na.rm = TRUE) + ggplot2::labs(x = NULL, y = name) + y_scale(FALSE) + x_scale(time) + theme_fw()
}
plot_resid <- function(f, time) ggplot2::ggplot(data.frame(t = time, r = f$resid), ggplot2::aes(t, r)) + ggplot2::geom_hline(yintercept = 0, colour = "#9c9c9c") +
  ggplot2::geom_segment(ggplot2::aes(xend = t, yend = 0), colour = "#c2c2c2", na.rm = TRUE) + ggplot2::geom_point(colour = model_cols(f$model)[[1]], size = 2, na.rm = TRUE) +
  ggplot2::labs(x = NULL, y = "Residual") + x_scale(time) + theme_fw()
plot_acf <- function(f) {
  r <- f$resid[!is.na(f$resid)]; a <- stats::acf(r, plot = FALSE, lag.max = min(20, length(r) - 2)); d <- data.frame(l = as.numeric(a$lag)[-1], a = as.numeric(a$acf)[-1]); b <- 1.96 / sqrt(length(r))
  ggplot2::ggplot(d, ggplot2::aes(l, a)) + ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = -b, ymax = b, fill = "#efefef") + ggplot2::geom_hline(yintercept = 0, colour = "#9c9c9c") +
    ggplot2::geom_segment(ggplot2::aes(xend = l, yend = 0), colour = model_cols(f$model)[[1]], linewidth = 1.6) + ggplot2::scale_y_continuous(limits = c(-1, 1) * max(0.5, 1.2 * b, abs(d$a))) +
    ggplot2::labs(x = "Lag", y = "Autocorrelation") + theme_fw()
}

# The separate waves of a multi-wave fit, stacked, continued over the forecast period. f: a fit from fit_model("Multi-wave", ...)
plot_waves <- function(f, time, y, h, freq, name) {
  n <- length(y); k <- seq_len(n + h) - lead_na(y); all <- c(time, step_time(time[n], seq_len(h), freq)); p <- f$waves$p; K <- (length(p) - 1) / 2; use <- k >= 1; o <- order(p[K + 1:K])
  a <- waves_by(p, k[use])[, o, drop = FALSE]; d <- data.frame(t = rep(all[use], K), v = as.numeric(a), w = factor(rep(paste("Wave", seq_len(K)), each = sum(use)), rev(paste("Wave", seq_len(K)))))
  ggplot2::ggplot(d, ggplot2::aes(t, v)) + ggplot2::annotate("rect", xmin = time[n], xmax = all[n + h], ymin = -Inf, ymax = Inf, fill = "#efefef") +
    ggplot2::geom_area(ggplot2::aes(fill = w), colour = "white", linewidth = 0.5, alpha = 0.85) +
    ggplot2::geom_point(data = data.frame(t = time, v = y), colour = INK, size = 1.9, na.rm = TRUE) +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#257de0", "#f2a600", "#d1495b", "#00b894")[seq_len(K)], paste("Wave", seq_len(K))), breaks = paste("Wave", seq_len(K))) +
    ggplot2::labs(x = NULL, y = name) + y_scale(FALSE) + x_scale(all[use]) + theme_fw()
}
