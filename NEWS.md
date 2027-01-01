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
