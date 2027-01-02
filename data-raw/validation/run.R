# The test on new series reported in the Guide. All settings below were fixed before any result was seen.
# From this folder:  Rscript run.R      (about 40 minutes on 2 cores; change CORES below)
# Needs curvecast. The two WHO files are not in data/; see README.md.
library(curvecast); library(parallel)
CORES <- 2; WINDOW <- 16; H <- 4; DATES <- 40
LEARN <- c("Lasso", "VAR lasso", "Boosted trees"); OLD <- c("ARIMA", "ETS", "GLM", "GAM", "Richards", "Gompertz", "Gen. logistic")
SETS <- list(Default = c("ARIMA", "ETS", "GAM", "Richards", "Multi-wave", LEARN), `V3 ensemble` = c(OLD, "Multi-wave"), `V2 ensemble (no waves)` = OLD, `All 11` = c(OLD, "Multi-wave", LEARN))

files <- list.files("data", "csv$", full.names = TRUE)
jobs <- do.call(rbind, lapply(files, function(f) data.frame(file = f, series = names(read_series(f)$y))))
jobs <- rbind(cbind(jobs, stretch = "busiest"), cbind(jobs, stretch = "random"))
# A fixed number for each run, so that the random stretches stay the same when a file is missing
ORDER <- c("covid_world", "flu_states", "flunet", "mpox", "nndss_us", "pneumonia_deaths", "rsv_states")
jobs$id <- 6 * (match(sub(".csv", "", basename(jobs$file)), ORDER) - 1) + ave(seq_len(nrow(jobs)), jobs$file, jobs$stretch, FUN = seq_along) + 42 * (jobs$stretch == "random")

median_of <- function(fc, members, name) do.call(rbind, lapply(split(fc[fc$model %in% members, ], ~ origin_date + target_end_date, drop = TRUE), function(d) {
  v <- tapply(d$value, d$output_type_id, median); k <- d[d$model == d$model[1], ]; k$model <- name; k$value <- as.numeric(v[as.character(k$output_type_id)]); k }))

run <- function(i) {
  j <- jobs[i, ]; d <- read_series(j$file); y <- d$y[[j$series]]; n <- length(y); set.seed(1000 + j$id)
  last <- if (j$stretch == "busiest") min(n, max(which.max(replace(y, is.na(y), 0)) + 25, 65)) else sample(max(65, WINDOW + DATES + 1):n, 1)
  roll <- function(models, B) rolling(d$time, y, d$freq, models, WINDOW, H, DATES, 1, modifyList(default_options(), list(nsim = 600, B = B)), j$series, last = last, hist = all_series(d, j$series))$forecasts
  fc <- rbind(roll(c("Baseline", OLD, LEARN), 20), subset(roll(c("Baseline", "Multi-wave"), 50), model == "Multi-wave"))
  w <- add_learned(fc[fc$model %in% SETS$Default, ], d$time, y, "Weighted ensemble"); w <- w[w$model == "Weighted ensemble", ]
  fc <- rbind(fc, do.call(rbind, lapply(names(SETS), function(s) median_of(fc, SETS[[s]], s))), w)
  corrected <- calibrate(fc, d$time, y); corrected$model <- paste(corrected$model, "(corrected)")
  s <- common_tasks(score_long(rbind(fc, corrected), d$time, y))
  cbind(data = sub(".csv", "", basename(j$file)), series = j$series, stretch = j$stretch, aggregate(cbind(wis, in50, in95) ~ model, s, mean), row.names = NULL)
}
scores <- do.call(rbind, mclapply(seq_len(nrow(jobs)), run, mc.cores = CORES, mc.preschedule = FALSE))
write.csv(scores, "scores_new.csv", row.names = FALSE)
source("summary.R")
