# CurveCast

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25885227.svg)](https://doi.org/10.5281/zenodo.25885227)

Fit, compare and combine forecasts for any time series: cases, deaths, admissions, sales, visits. CurveCast is an app that
runs in your browser and an R package that does the same work from code. It is built for students and researchers.

**Open the app:** https://rajsubediresearch.github.io/curvecast/

There is nothing to install, and the data stay on your computer. Version 1.0.1.

## Models

| Group | Models |
| --- | --- |
| Statistical | Baseline, ARIMA, ETS, GLM, GAM (Prophet when run locally with the prophet package) |
| Growth curves | GGM, logistic, Richards, Gompertz, generalized logistic, generalized Richards; multi-wave (1 to 4 overlapping waves, with a hint when a new one may be starting) |
| Learning | Lasso on own lags, VAR lasso on the lags of every series, boosted trees trained on all series |
| Combined | Ensemble (median or mean of the chosen models), weighted ensemble and stacked ensemble (weights learned from past scores) |

Every model gives a full forecast with 50% and 95% intervals and a plain-language summary. Statistical models and growth
curves also come with R code that reproduces them. The
Evaluate page re-forecasts from many past dates, scores each model (WIS, error, coverage), checks calibration and tests
whether a model really beats another.

The intervals can be corrected from each model's own past errors (conformal prediction).

Mechanistic models such as SIR are left out on purpose.

On 42 real series that played no part in building the app, the default ensemble's WIS was 19% lower than that of a
no-change baseline and 22% lower than ARIMA's, 4 weeks ahead. The Guide page says how this was tested and where it fails, and `data-raw/validation/` has the scripts and scores.

## Use it from R

```r
install.packages("remotes")
remotes::install_github("rajsubediresearch/curvecast")     # needs a C compiler
library(curvecast)

run_app()

y <- c(3, 5, 9, 14, 30, 41, 66, 90, 102, 131, 120, 118, 84, 70)
f <- run_models(c("Baseline", "Gompertz", "GLM", "Ensemble"), y, h = 4, freq = "week")
round(f$Gompertz$q[, c(2, 12, 22)])                         # 2.5%, 50% and 97.5%
```

## Files

```
R/models.R       statistical models and ensemble        R/score.R    WIS, coverage, rolling evaluation
R/growth.R       growth curves as forecast models       R/plots.R    plots
R/waves.R        several overlapping waves
R/growth_fit.R   fitting the growth curves (calls src/, in C)        R/explain.R  summaries and R code
R/learn.R        lasso, VAR lasso, boosted trees (calls src/, in C)
R/combine.R      learned ensembles, interval correction, test between models
inst/app/        the app, its guide and example data    tests/       Rscript tests/tests.R
R/suggest.R      which models suit a series             data-raw/    example data, test on 42 series
tools/browser.R  prepares the browser version
```

On each push to `main`, a GitHub Action runs the tests, compiles the C engine for the web and publishes the app.

## Credits

The growth curves follow the GrowthPredict toolbox of Gerardo Chowell and colleagues, through
[growthpredict-r](https://github.com/rajsubediresearch/growthpredict-r). If you use them, please also cite:

> Chowell G, Bleichrodt A, Dahal S, et al. GrowthPredict: a toolbox and tutorial-based primer for fitting and forecasting
> growth trajectories using phenomenological growth models. *Scientific Reports* 2024;14:1630.
> doi:[10.1038/s41598-024-51852-8](https://doi.org/10.1038/s41598-024-51852-8)

The multi-wave model is a simplified version of their idea of overlapping sub-epidemics, written from scratch:

> Chowell G, Tariq A, Hyman JM. A novel sub-epidemic modeling framework for short-term forecasting epidemic waves.
> *BMC Medicine* 2019;17:164. doi:[10.1186/s12916-019-1406-6](https://doi.org/10.1186/s12916-019-1406-6)

The statistical models and the app come from [StatFitForecast](https://github.com/rajsubediresearch/StatFitForecast).
The Guide page lists the sources and terms of the example data.

## How to cite

> Subedi RK. CurveCast: fit, compare and combine forecasts for any time series. Zenodo; 2027. doi:[10.5281/zenodo.25885227](https://doi.org/10.5281/zenodo.25885227)

This DOI always leads to the newest version. Each release also has its own DOI on Zenodo.

## Author and license

Raj Kumar Subedi. GPL-3.0.
