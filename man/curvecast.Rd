\name{curvecast}
\alias{curvecast}\alias{run_app}\alias{read_series}\alias{default_options}\alias{fit_model}\alias{run_models}\alias{rolling}
\alias{to_long}\alias{score_long}\alias{common_tasks}\alias{summarise_scores}\alias{plot_forecast}\alias{MODELS}\alias{plot_waves}\alias{read_table}\alias{count_cases}\alias{suggest_models}\alias{calibrate}\alias{all_series}\alias{add_learned}\alias{combine_learned}\alias{dm_test}
\title{Forecast any time series with many models}
\description{\code{run_app()} opens the app. The other functions do the same work from R.}
\usage{
run_app(...)
read_series(file = NULL, text = NULL)
default_options()
read_table(file = NULL, text = NULL)
count_cases(d, date, by = "week", group = NULL)
suggest_models(y, n = length(y), series = 1, freq = "week")
fit_model(model, y, h, freq, o = default_options(), time = NULL, hist = NULL)
run_models(models, y, h, freq, o = default_options(), time = NULL, hist = NULL)
rolling(time, y, freq, models, window, h, n_origins = 12, every = 1, o = default_options(),
  series = "Series", last = length(y), progress = function(i, n) NULL,
  hist = cbind(y))
to_long(fits, series, origin, freq)
score_long(fc, time, y, log_scale = FALSE)
common_tasks(s)
summarise_scores(s, by = NULL)
add_learned(fc, time, y, which)
combine_learned(fits, fc, time, y, origin, which)
calibrate(fc, time, y, new = NULL, origin = NULL)
all_series(d, series)
dm_test(s, ref = "Baseline", every = 1)
plot_forecast(fits, time, y, origin, window, h, freq, name, log = FALSE, narrow = FALSE)
plot_waves(f, time, y, h, freq, name)
MODELS
}
\arguments{
\item{...}{Passed to \code{shiny::runApp}.}
\item{file, text}{A delimited file, or its text: dates, years or steps in the first column, then one column per series.}
\item{model, models}{Names from \code{MODELS}.}
\item{y}{Values, oldest first.}
\item{h}{Steps ahead.}
\item{freq}{"day", "week", "month", "quarter", "year" or "index".}
\item{o}{Options, a changed copy of \code{default_options()}.}
\item{time}{Dates or numbers belonging to \code{y}.}
\item{window}{Number of points to fit.}
\item{n_origins, every, last}{Number of past dates to forecast from, their spacing, and the last usable row.}
\item{series, name}{Name of the series.}
\item{progress}{Called after each date with its number and the total.}
\item{f}{Result of \code{fit_model("Multi-wave", ...)}.}
\item{hist}{Matrix of every series from its start, the one to forecast in the first column, as \code{all_series} makes. Used by the lasso and the boosted trees. In \code{rolling} it covers all of \code{time}, otherwise it ends at the forecast date.}
\item{new}{Fits from \code{run_models} to correct instead of the past forecasts.}
\item{d}{Data from \code{read_series}; for \code{count_cases}, a table from \code{read_table} with one row per case.}
\item{date, group}{For \code{count_cases}: the column with the date to count by (with \code{by} one of "day", "week", ending Saturday, or "month"), and optionally a column that splits the cases into series.}
\item{n}{For \code{suggest_models}: number of values up to the forecast date; there \code{series} is the number of series in the data.}
\item{fits}{Result of \code{run_models}.}
\item{origin}{Last date used (\code{to_long}) or its row (\code{plot_forecast}, \code{combine_learned}).}
\item{which}{"Weighted ensemble", "Stacked ensemble" or both (the default).}
\item{ref}{Model to compare the others with.}
\item{fc}{Forecasts from \code{to_long} or \code{rolling()$forecasts}.}
\item{log_scale, log}{Score or plot on the log scale.}
\item{s}{Scores from \code{score_long}.}
\item{by}{Extra column to summarise by, such as "horizon".}
\item{narrow}{One panel per row.}
}
\value{\code{fit_model} returns a list with \code{q}, a matrix of 23 predictive quantiles (columns) for each step ahead (rows), the fitted values,
residuals and facts about the fit, or \code{error}. \code{run_models} returns one such list per model.
\code{add_learned} adds ensembles whose weights come only from outcomes known at each date; \code{combine_learned} does so for a new forecast.
\code{calibrate} corrects the intervals of each model from its own past errors (conformal prediction), using only outcomes known at each date.
\code{dm_test} gives the mean difference in WIS from \code{ref}, its 95\% interval and p-value, or \code{NA} with too few dates.}
\examples{
y <- c(3, 5, 9, 14, 30, 41, 66, 90, 102, 131, 120, 118, 84, 70)
f <- run_models(c("Baseline", "Gompertz", "GLM", "Ensemble"), y, h = 4, freq = "week")
round(f$Gompertz$q[, c(2, 12, 22)])   # 2.5\%, 50\% and 97.5\%
}
