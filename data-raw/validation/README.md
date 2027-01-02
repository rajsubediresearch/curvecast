# Test on 42 new series

The models, default choices and settings of CurveCast were chosen on 35 series. This test used 42 others, with everything
fixed beforehand, and was run once (version 0.4.0, January 2027). The Guide in the app reports the results.

Each series is forecast 4 weeks ahead from 40 past dates, fitting 16 points, twice: around its busiest time and in a stretch
picked at random. Two of the 84 runs (mpox in Uganda and in Sierra Leone, random stretch) had too few cases for some models
and are left out of the comparisons.

| File | Use |
| --- | --- |
| `scores.csv` | Mean WIS and coverage of every model in every run |
| `summary.R` | The tables in the Guide, from `scores.csv` (a second) |
| `run.R` | The whole test again (about 40 minutes) |
| `extract.py` | Cuts the series out of the public source files |
| `data/` | The series that may be shared |

## Data

| Series | Source | Terms |
| --- | --- | --- |
| Influenza admissions, 6 US states | CDC NHSN, [FluSight forecast hub](https://github.com/cdcepi/FluSight-forecast-hub) | Public domain data |
| RSV admissions of children, 6 US states | CDC NHSN, [ua7e-t2fy](https://data.cdc.gov/d/ua7e-t2fy) | Public domain |
| Notifiable infections, US | CDC NNDSS, [x9gk-5huc](https://data.cdc.gov/d/x9gk-5huc) | Public domain |
| Pneumonia deaths, 6 US states | CDC NCHS, [r8kw-7aab](https://data.cdc.gov/d/r8kw-7aab) | Public domain |
| Mpox, 6 countries | WHO, processed by [Our World in Data](https://github.com/owid/monkeypox) | CC BY 4.0 |
| COVID-19 cases, 6 countries | [WHO COVID-19 dashboard](https://data.who.int/dashboards/covid19/data) | Not included: get it from WHO |
| Influenza tests, 6 countries | [WHO FluNet](https://www.who.int/tools/flunet) | Not included: get it from WHO |

Downloaded on 29 November 2026. Without the two WHO files, `run.R` tests the other 30 series. WHO and CDC revise their data,
so new downloads can give slightly different numbers.

## Limits

Most series are respiratory infections after 2020, and some share years and diseases with the first 35. Runs are not
independent: neighbouring dates share outcomes, and places share epidemics.
