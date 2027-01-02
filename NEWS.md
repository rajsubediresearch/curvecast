# curvecast 1.0.1

* The search for the best generalized Richards curve is more reliable: it also starts from the simpler curves inside it. Before, it
  missed the best fit now and then. The other models do not change.

# curvecast 1.0.0

* Reads files with one row per case and counts them per day, week or month, in total and by group.
* "Which models suit my data?" lists the models that can work for the chosen window, and why.
* A project file saves the data and every setting, and gives the same forecasts when opened again.
* The Guide has a walk-through for students.
* The test on 42 new series can be repeated from data-raw/validation.

# curvecast 0.4.1

* The Guide reports a test on 42 new series, run once with all settings fixed. The default ensemble beat the baseline in 96%
  of the runs. Learned weights gave no gain over the plain ensemble there.

# curvecast 0.4.0

* Three learning models that use the whole history and not only the window: lasso on a series' own lags, VAR lasso on the
  lags of every series, and boosted trees trained on all series together. Written in C, without extra packages. On 34 real
  series they made the plain ensemble's WIS about 11% lower, and lower in 79% of them.
* Conformal correction: intervals can be corrected from each model's own past errors.
* New default models: ARIMA, ETS, GAM, Richards, Multi-wave and the three learning models. On the same series their
  ensemble did slightly better than one of all eleven models.

# curvecast 0.3.0

* Multi-wave model: 1 to 4 overlapping logistic waves with one shared growth rate, weighted by AICc. Copes with gaps in the
  data. As a member it made the plain ensemble's WIS about 6% lower on 35 real series, and lower in 74% of them.
* A plot of the separate waves and a note when a new wave may be under way.

# curvecast 0.2.0

* Weighted ensemble: a weighted median whose weights come from each model's past scores. On 35 real series its WIS was on
  average 2.5% lower than the plain median's, and lower in 63% of them.
* Stacked ensemble, optional: on the same series it did no better than the plain median on average.
* Diebold-Mariano test between models, in a version that stays honest with few past dates.
* A calibration plot that shows whether forecasts run too high or too low.
* "Preview the data" shows the table as the app reads it.

# curvecast 0.1.0

First version.

* The models, scoring, plots and app of StatFitForecast 0.2.1, now an R package.
* Six growth curves from growthpredict-r, with their C engine: GGM, logistic, Richards, Gompertz, generalized logistic and
  generalized Richards.
