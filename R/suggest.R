# Which models suit a series? It leaves out only what cannot work, and says why: in tests on 77 series, dropping more
# models than that did not make the ensemble better.
# y: the window; n: values up to the forecast date; series: how many series the data hold.
suggest_models <- function(y, n = length(y), series = 1, freq = "week") {
  v <- y[!is.na(y)]; why <- character(); use <- c("Baseline", "ARIMA", "ETS"); say <- function(...) why[length(why) + 1] <<- paste0(...)
  neg <- any(v < 0); curves <- !neg && sum(v > 0) >= 4; whole <- FREQ_SEASON[[freq]]
  say("Baseline, ARIMA and ETS work for almost any series.")
  if (length(v) >= 12) { use <- c(use, "GAM"); say("GAM: ", length(v), " values are enough to follow a bend.") } else say("No GAM: ", length(v), " values are too few for a smooth curve. Fit more points if you can.")
  if (neg) say("No growth curves: they need values of 0 or more.") else if (!curves) say("No growth curves: too few values above zero.") else {
    use <- c(use, "Multi-wave"); say("Multi-wave: for series that rise and fall, once or several times.")
    if (anyNA(y)) say("No single-wave curves: the window has missing values.") else { use <- c(use, "Richards"); say("Richards: for one wave that began inside the window.") }
    m <- stats::filter(v, rep(1 / 3, 3)); now <- mean(utils::tail(v, 3)); top <- max(m, na.rm = TRUE)
    if (now < 0.75 * top) say("The window ends below its peak. Growth curves are at their best here, unless a new wave follows.") else
      if (now > 1.25 * mean(utils::head(v, 3))) say("The series has not clearly turned down yet. Growth curves often call the peak too early, so look at several models.")
  }
  if (n >= MIN_HISTORY) { use <- c(use, "Lasso", if (series > 1) "VAR lasso", "Boosted trees"); say("Learning models: ", n, " values to learn from", if (series > 1) paste0(", and ", series, " series that may help each other.") else ". VAR lasso needs a second series.") } else
    say("No learning models: they need ", MIN_HISTORY, " values up to the forecast date, and there are ", n, ".")
  if (!neg && stats::median(v) < 5) say("Counts are small, so every forecast will be rough. Do not rely on a single model.")
  if (any(v != round(v))) say("The values are not whole numbers. Under Model options, 'Normal' may suit better than a count model.")
  if (whole > 1 && length(y) < 2 * whole && n >= 2 * whole) say("If this series repeats every ", if (freq == "day") "week" else "year", ", try fitting ", 2 * whole, " points or more with the seasonal pattern ticked.")
  list(models = MODELS[MODELS %in% use], why = why)
}
