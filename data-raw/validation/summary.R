# Tables from the saved scores:  Rscript summary.R      (scores_new.csv if run.R has made it, otherwise scores.csv)
s <- read.csv(if (file.exists("scores_new.csv")) "scores_new.csv" else "scores.csv", check.names = FALSE)
W <- tapply(s$wis, list(paste(s$data, s$series, s$stretch), s$model), mean); W <- W[complete.cases(W), ]
# geometric mean without the 9% best and 9% worst runs
middle <- function(v) { v <- sort(log(v)); k <- floor(length(v) * 0.09); exp(mean(v[(k + 1):(length(v) - k)])) }
against <- function(a, b) { r <- W[, a] / W[, b]; data.frame(model = a, against = b, wis_ratio = round(middle(r), 3), better_in = paste0(round(100 * mean(r < 1)), "%"), worst = round(max(r), 2)) }
cat(nrow(W), "complete runs of", length(unique(paste(s$data, s$series))), "series\n\n")
print(rbind(against("Default", "Baseline"), against("Default", "ARIMA"), against("Default", "Boosted trees"), against("Default", "Lasso"), against("Default", "V3 ensemble"), against("Default", "All 11"),
            against("V3 ensemble", "V2 ensemble (no waves)"), against("Weighted ensemble", "Default")), row.names = FALSE)
cat("\nShare of observations inside the 95% interval\n")
for (m in c("Default", "Multi-wave", "Richards")) cat(sprintf("%-12s %.0f%%, corrected %.0f%%\n", m, 100 * mean(s$in95[s$model == m]), 100 * mean(s$in95[s$model == paste(m, "(corrected)")])))
