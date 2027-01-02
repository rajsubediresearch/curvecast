## Start here

1. **Data.** Pick an example or upload a CSV file. The app finds the dates and their spacing, and tells you about gaps.
2. **What to forecast.** Choose the last date the models may see, how many points they fit, and how far ahead they go. If you pick a date before the end of the data, the real values appear as open dots.
3. **Models.** Keep the ones already ticked to begin. Press **Run forecast**.
4. Open **Evaluate** before you trust any of them.

Your data stay in this browser. Nothing is sent to a server.

## A walk-through: forecasting the Omicron wave

It takes about 15 minutes. Write down your answer to each question before you go on.

1. **Look first.** Choose the example *COVID-19 hospital admissions, US, weekly*. The app hides everything after 5 February 2022, when admissions had been falling for a few weeks. Cover the open dots and sketch the next 4 weeks yourself. *How sure are you?*
2. **Run the forecast.** The open dots show what happened. *Which models saw the fall coming? Which ones assumed that nothing changes?* Look at **Waves found in this window**: Multi-wave sees the end of the Delta wave under Omicron.
3. **Do not pick a winner yet.** One forecast can be lucky. Open **Evaluate**, set *Ending at* to *The date chosen on the left*, and run it. The app goes back to 12 earlier dates and forecasts from each.
4. **Read the scores.** Boosted trees come first, with a WIS a little over 40% below the baseline, and the ensemble is about 25% below it. GAM scores twice as badly as the baseline, although its forecast on the first page looked fine. *Why might a model that bends easily do badly around a sharp peak?*
5. **Is it real?** In the table below the scores the test cannot rule out chance, even for a gap of 40%. *Why are 12 neighbouring dates less evidence than they seem?*
6. **Are the intervals honest?** The ensemble's 95% intervals held fewer than 80% of the observations. Tick **Correct the intervals** and run it again. They improve, but stay below 95%. *What does that say about forecasting a wave unlike any before it?*
7. **Use it.** Press **Use in the forecast** and compare the bands with your sketch from step 1.

Now try *Ebola, Sierra Leone* (one long wave) and *Dengue, 5 countries in Asia* (a yearly pattern). *Do the same models win?* Then use your own data.

## Your own data

* **Counts:** one row per date, with dates in the first column and one column per place. A long table (date, place, count) works too.
* **One row per case:** choose *One case*, then the date to count by. Date of symptom onset describes the outbreak best, but the newest weeks are always incomplete. The app counts cases per day, week (ending Saturday) or month, fills empty weeks with zero, and can split the cases by a column such as district. It tells you about every row it leaves out.
* **Which models suit my data?** lists the models that can work for the window you chose, and why.
* **Save project** keeps the data and every setting in one file. Opening it gives the same forecasts again. It contains your data, so share it with the same care.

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
| Multi-wave | Several overlapping waves added up | For outbreaks that surge again; also copes with gaps |
| Lasso | The latest values of the series itself, keeping only those that help | Uses all earlier data, at least 30 points |
| VAR lasso | The same with the latest values of every series in the data | Helps when one place leads another |
| Boosted trees | Many small decision trees, trained on all series together | Can learn shapes the others miss; needs the most history |
| Ensemble | Middle of the other models | Often the safest choice |
| Weighted ensemble | The same, but models that forecast well before count for more | Needs a run on the Evaluate page |
| Stacked ensemble | The average that would have worked best on past dates | Needs more past dates to be steady |

**Growth curves**, except Multi-wave, describe one wave that rises, peaks and ends. They suit an outbreak whose window starts near its beginning. They cannot foresee a second wave, and seasonal or endemic series with several waves are not their job. They need a window without missing values.

None of these models knows about immunity, contacts or interventions. They extend patterns, so they suit short horizons.

## Several waves

**Multi-wave** adds up one to four logistic waves. Each has its own size and timing, and they share one growth rate, which keeps the model small. AICc weighs the evidence for one, two, three or four waves, and the forecast mixes them by that weight. The idea that an epidemic can be a sum of overlapping sub-epidemics comes from Chowell and colleagues.

The app says **Possible new wave** when most of the evidence has one wave still growing next to an earlier one that has passed its peak. How far to trust it:

* **Simulations:** with no second wave, it raised a false alarm about 2% of the time. It noticed about half of the new waves that already made up more than three quarters of cases, and fewer of the smaller ones.
* **Real data:** on 42 new series, the next 4 points averaged more than 10% above recent levels after 73% of the alarms, and after 26% of the windows without one. Among windows that were already rising it was 81% against 44%.

So an alarm is worth a look, and silence proves nothing. It cannot foresee a wave that has not begun, and nobody can tell from early counts how large one will get. Its 95% intervals held only about two thirds of observations in those busy periods, like the other growth curves, so read them as too narrow. For series that rise and fall every year, use a yearly pattern instead.

Its main value is in the ensemble: see **How well does it work?** below.

## Models that learn from history

The lasso, VAR lasso and boosted trees do not use 'Points to fit'. They learn from every value up to the forecast date, and VAR lasso and the trees also from the other series in your file. They predict the change from the latest value, with a separate model for each step ahead. Once two years of data are available they include a yearly pattern (for daily data, a weekly one).

Two things keep them honest. The strength of the lasso penalty is chosen by learning from earlier dates and predicting later ones, never the other way round. And their intervals come from errors on dates later than those used for learning.

Each can fail badly when something happens that the past has never shown, or when counts are mostly small: on mpox in other countries, boosted trees were up to six times worse than the older ensemble. They know nothing about how epidemics work.

Why are GLM, Gompertz and the generalized logistic model not ticked at the start? The ensemble does better without them (WIS 6% lower on new series). They are still useful for learning and for single outbreaks.

## Correcting the intervals

Most models are too sure of themselves. Tick **Correct the intervals** on the Evaluate page, and at each past date the app looks at how far earlier outcomes fell from the middle forecast, measured in interval widths, and stretches or narrows each interval to match. This is called conformal prediction. Press **Use in the forecast** to apply it to a new forecast.

On 42 new series the 95% intervals of Multi-wave then held 84% of observations instead of 62%, those of the Richards curve 80% instead of 54%, and those of the default ensemble 91% instead of 87%. The ensemble's score did not improve. With few past dates the correction is kept small. The usual guarantee of conformal prediction assumes that past and future errors are alike, which an epidemic does not promise, so 95% is still a goal and not a fact.

## How well does it work?

The models and settings were chosen on 35 series. To judge them fairly we then fixed everything and ran it once on 42 series that had played no part: influenza admissions in other US states, RSV admissions of children, notifiable infections in the US, COVID-19 cases in other countries, influenza tests around the world, pneumonia deaths, and mpox in other countries. Each was forecast 4 weeks ahead from 40 past dates, twice: around its busiest time and in a stretch picked at random.

| Default ensemble against | WIS | Better in |
| --- | --- | --- |
| Baseline (nothing changes) | 19% lower | 96% of the runs |
| ARIMA | 22% lower | 95% |
| Boosted trees, the best single model | 4% lower | 59% |
| The version 0.3.0 ensemble, without learning models | 18% lower | 93% |

Averages leave out the best and worst tenth or so. Adding Multi-wave to the older ensemble lowered its WIS by 7% and helped in 78% of the runs. Two lessons for practice:

* **Trust the ensemble more than any one model.** At worst it was 6% behind the baseline. Single models had much worse days.
* **Be careful with sparse counts.** On mpox in other countries the learning models did not help the ensemble.

These are still mostly respiratory infections after 2020, with weekly data, and some share years and diseases with the first 35. The scripts, scores and most of the data are in the folder [data-raw/validation](https://github.com/rajsubediresearch/curvecast/tree/main/data-raw/validation). For your own series, run the Evaluate page.

## Reading the scores

**WIS**, the weighted interval score, works like absolute error for a whole forecast with its uncertainty. It is in the units of your data, and lower is better. It has three parts: the width of the intervals, and penalties for being too low or too high.

**Against baseline** divides a model's WIS by the baseline's. 0.80 means 20% better; above 1 means worse than assuming nothing changes.

**Coverage** checks honesty. About 95% of observations should fall inside 95% intervals. Forecasts from neighbouring dates overlap, so with few dates coverage jumps around by chance.

**Is the difference real?** One model can score better by luck. The Diebold-Mariano test asks whether the gap in WIS is larger than chance would give. Forecasts from neighbouring dates share outcomes, so they are not independent evidence. The usual version of the test ignores much of this when there are few dates: in our simulations with 12 dates and 4 steps ahead it called equal models different 16 to 19% of the time instead of 5%. The app uses a version built for few dates, which did so about 6 to 7% of the time. It needs at least 12 past dates, and three times the number of steps ahead. A large p-value does not show that two models are equally good; often there are just too few dates to tell.

**Too high or too low** shows, for every quantile, the share of observations that fell below it. Above the dashed line the forecasts run too high, below it too low.

A good fit to the past does not mean a good forecast. A model can follow every wiggle in the window and still miss next week.

## Ensembles that learn

Run an evaluation with the ensemble ticked, and the app also scores a **weighted ensemble**. At each past date it looks only at forecasts whose outcomes were already known, gives each model a weight proportional to 1 / WIS, and takes the weighted median. Weights start equal and move away from equal slowly, because a few dates say little. Press **Use in the forecast** to add it to the Forecast page.

It uses a median because one model that goes wrong badly can ruin an average. Do not expect much from the weights. On the series used to build the app they helped a little (WIS 2.5% lower), but on 42 new series, with the default models, the weighted and the plain ensemble scored the same. Learning good weights takes more past dates than most outbreaks offer. They are worth trying when one of your models is clearly poor.

The **stacked ensemble** searches for the weights whose average would have scored best. It first pulls in models that are more than twice, or less than half, the middle one. On the series used to build the app it did no better than the plain median.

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

## How to cite CurveCast

Subedi RK. CurveCast: fit, compare and combine forecasts for any time series. Zenodo; 2027. [doi:10.5281/zenodo.25885227](https://doi.org/10.5281/zenodo.25885227)

## References

* Friedman J, Hastie T, Tibshirani R. Regularization paths for generalized linear models via coordinate descent. *J Stat Softw* 2010;33(1):1-22. [doi:10.18637/jss.v033.i01](https://doi.org/10.18637/jss.v033.i01)
* Friedman JH. Greedy function approximation: a gradient boosting machine. *Ann Stat* 2001;29(5):1189-1232. [doi:10.1214/aos/1013203451](https://doi.org/10.1214/aos/1013203451)
* Romano Y, Patterson E, Candès E. Conformalized quantile regression. *Adv Neural Inf Process Syst* 2019;32. [arXiv:1905.03222](https://arxiv.org/abs/1905.03222)
* Chowell G, Tariq A, Hyman JM. A novel sub-epidemic modeling framework for short-term forecasting epidemic waves. *BMC Med* 2019;17:164. [doi:10.1186/s12916-019-1406-6](https://doi.org/10.1186/s12916-019-1406-6)
* Coroneo L, Iacone F. Comparing predictive accuracy in small samples using fixed-smoothing asymptotics. *J Appl Econometrics* 2020;35:391-409. [doi:10.1002/jae.2756](https://doi.org/10.1002/jae.2756)
* Lazarus E, Lewis DJ, Stock JH, Watson MW. HAR inference: recommendations for practice. *J Bus Econ Stat* 2018;36:541-559. [doi:10.1080/07350015.2018.1506926](https://doi.org/10.1080/07350015.2018.1506926)
* Chowell G, Bleichrodt A, Dahal S, et al. GrowthPredict: a toolbox and tutorial-based primer for fitting and forecasting growth trajectories using phenomenological growth models. *Sci Rep* 2024;14:1630. [doi:10.1038/s41598-024-51852-8](https://doi.org/10.1038/s41598-024-51852-8)
* Bracher J, Ray EL, Gneiting T, Reich NG. Evaluating epidemic forecasts in an interval format. *PLoS Comput Biol* 2021;17(2):e1008618. [doi:10.1371/journal.pcbi.1008618](https://doi.org/10.1371/journal.pcbi.1008618)
* Clarke J, Lim A, Gupte P, Pigott DM, van Panhuis WG, Brady OJ. A global dataset of publicly available dengue case count data. *Sci Data* 2024;11:296. [doi:10.1038/s41597-024-03120-7](https://doi.org/10.1038/s41597-024-03120-7)
* Hyndman RJ, Khandakar Y. Automatic time series forecasting: the forecast package for R. *J Stat Softw* 2008;27(3):1-22. [doi:10.18637/jss.v027.i03](https://doi.org/10.18637/jss.v027.i03)
* Wood SN. *Generalized Additive Models: An Introduction with R*. 2nd ed. CRC Press; 2017.
