## Start here

1. **Data.** Pick an example or upload a CSV file. The app finds the dates and their spacing, and tells you about gaps.
2. **What to forecast.** Choose the last date the models may see, how many points they fit, and how far ahead they go. If you pick a date before the end of the data, the real values appear as open dots.
3. **Models.** Leave them all on to begin. Press **Run forecast**.
4. Open **Evaluate** before you trust any of them.

Your data stay in this browser. Nothing is sent to a server.

## The models

| Model | Idea | Good to know |
|---|---|---|
| Baseline | Nothing changes | The bar every other model has to clear |
| ARIMA | Predicts from recent values and recent errors | Order chosen automatically (AICc) |
| ETS | Weighted average of the past, recent values count most | Trend may be damped; good all-rounder |
| GLM | One constant rate of growth or decline | Gives a growth rate and doubling time; misses turning points |
| GAM | Smooth curve | Follows bends well; what it does beyond the data is an assumption you choose |
| Prophet | Trend in straight pieces | Only when run in R on your computer with the prophet package |
| GGM | Growth that can be slower than exponential | Never peaks; for the early phase only |
| Logistic | S-shaped total, symmetric wave | Simple; its forecast often ends too soon |
| Richards | Logistic with an asymmetric wave | Good once the peak is near or past |
| Gompertz | Growth that slows steadily | Long tail after the peak; only two shape parameters |
| Gen. logistic | Logistic with slower-than-exponential growth | Flexible, still fairly stable |
| Gen. Richards | Both extensions | Most flexible; needs the most data |
| Ensemble | Middle of the other models | Often the safest choice |

**Growth curves** describe one wave that rises, peaks and ends. They suit an outbreak whose window starts near its beginning. They cannot foresee a second wave, and seasonal or endemic series with several waves are not their job. They need a window without missing values.

None of these models knows about immunity, contacts or interventions. They extend patterns, so they suit short horizons.

## Reading the scores

**WIS**, the weighted interval score, works like absolute error for a whole forecast with its uncertainty. It is in the units of your data, and lower is better. It has three parts: the width of the intervals, and penalties for being too low or too high.

**Against baseline** divides a model's WIS by the baseline's. 0.80 means 20% better; above 1 means worse than assuming nothing changes.

**Coverage** checks honesty. About 95% of observations should fall inside 95% intervals. Forecasts from neighbouring dates overlap, so with few dates coverage jumps around by chance.

A good fit to the past does not mean a good forecast. A model can follow every wiggle in the window and still miss next week.

## How the intervals are made

* **GLM and GAM:** the app draws 4,000 sets of coefficients from their estimated uncertainty, then a new observation around each one. The interval is for what will be *observed*, not for the average.
* **ARIMA and ETS:** the standard intervals on the chosen scale, converted back. They leave out uncertainty in the fitted coefficients, so they can be a little narrow in short windows.
* **Baseline:** past one-step changes, in both directions, added up at random. When a seasonal pattern is on (daily, monthly or quarterly data), it repeats the last cycle instead of the last value, so other models get no credit just for knowing about weekends.
* **Growth curves:** the app refits the curve to 100 simulated copies of the data (50 on the Evaluate page) and draws 20 new observations from each.
* **Ensemble:** the median or mean of the members' quantiles, one quantile at a time.
* For data without negative values, forecasts stop at zero.

The random draws use a fixed seed, so the same settings give the same answer.

## Good to know

* ARIMA and ETS are fitted on the square-root scale unless you change it. This suits counts and keeps forecasts from going below zero.
* The app does not smooth the data. For daily data, include the day-of-week pattern instead; scoring raw data against a smoothed forecast is misleading.
* Missing dates are kept as gaps, not skipped over, so the spacing of the series stays right.

## Using forecasts made elsewhere

On **Evaluate**, upload CSV files in either layout:

* **Long:** the columns `model`, `origin_date`, `target_end_date`, `output_type_id` (the quantile) and `value`. This is what the app exports, and it is close to the US forecast hub format. If there is a `series` column, only the chosen series is used.
* **One file per forecast:** the columns `Date`, `data`, `median`, `LB` and `UB`, with a 95% interval. Name the file `<framework>-<model>-horizon-<h>-calibration-<n>-<series>-<date>.csv`, where the date is the last one used for fitting.

Every model is then scored on the dates, horizons and quantiles they all share.

## Example data

| Data | Source | Terms |
|---|---|---|
| Influenza and COVID-19 hospital admissions, US | CDC National Healthcare Safety Network, from the FluSight and COVID-19 forecast hubs | Hub files: MIT (FluSight), Apache 2.0 (COVID-19) |
| Measles, US, weekly and yearly | CDC, Measles Cases and Outbreaks | Public domain |
| COVID-19 deaths | Johns Hopkins University CSSE | CC BY 4.0 |
| Mpox | WHO, processed by Our World in Data | See Our World in Data |
| Ebola, Sierra Leone | R package outbreaks | MIT |
| Dengue | OpenDengue V1.4 | CC BY 4.0 |

Downloaded on 28 December 2026. Changes made: daily mpox cases were added up to weeks, and Ebola cases were counted by week of symptom onset. Cumulative COVID-19 deaths were turned into daily ones, with negative corrections set to missing. The three newest weeks of measles were left out, because recent cases are still being reported. For dengue, each year uses the more detailed OpenDengue file only when its total agrees with the national one within 10%. Nepal starts in 2022 for that reason. In the weekly dengue data, six year-end weeks with implausibly low counts were set to missing.

Recent counts are provisional. The CDC data are free on CDC's website, and using them here does not mean that CDC or the US government endorses this app.

## References

* Chowell G, Bleichrodt A, Dahal S, et al. GrowthPredict: a toolbox and tutorial-based primer for fitting and forecasting growth trajectories using phenomenological growth models. *Sci Rep* 2024;14:1630. [doi:10.1038/s41598-024-51852-8](https://doi.org/10.1038/s41598-024-51852-8)
* Bracher J, Ray EL, Gneiting T, Reich NG. Evaluating epidemic forecasts in an interval format. *PLoS Comput Biol* 2021;17(2):e1008618. [doi:10.1371/journal.pcbi.1008618](https://doi.org/10.1371/journal.pcbi.1008618)
* Clarke J, Lim A, Gupte P, Pigott DM, van Panhuis WG, Brady OJ. A global dataset of publicly available dengue case count data. *Sci Data* 2024;11:296. [doi:10.1038/s41597-024-03120-7](https://doi.org/10.1038/s41597-024-03120-7)
* Hyndman RJ, Khandakar Y. Automatic time series forecasting: the forecast package for R. *J Stat Softw* 2008;27(3):1-22. [doi:10.18637/jss.v027.i03](https://doi.org/10.18637/jss.v027.i03)
* Wood SN. *Generalized Additive Models: An Introduction with R*. 2nd ed. CRC Press; 2017.
