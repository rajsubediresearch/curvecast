# The example data: file, starting settings and source. origin is the last date
# the models may see. data-raw/build_data.R rebuilds the files.
ex_item <- function(group, file, series, origin, window, h, about, by, url, season = FALSE) as.list(environment())
EXAMPLES <- list(
  "Influenza hospital admissions, US, weekly" = ex_item("Respiratory", "flu_hospital_us_weekly.csv", "United States", "2025-03-08", 14, 4,
    "New hospital admissions with influenza, 2022-26. Reporting was voluntary from May to October 2024.", "CDC NHSN, FluSight hub", "https://github.com/cdcepi/FluSight-forecast-hub"),
  "COVID-19 hospital admissions, US, weekly" = ex_item("Respiratory", "covid_hospital_us_weekly.csv", "United States", "2022-02-05", 12, 4,
    "New hospital admissions with COVID-19, 2020-26. Reporting was voluntary from May to October 2024.", "CDC NHSN, COVID-19 hub", "https://github.com/CDCgov/covid19-forecast-hub"),
  "COVID-19 deaths, 5 countries, daily" = ex_item("Respiratory", "covid_deaths_daily.csv", "United States", "2021-01-21", 56, 14,
    "Deaths by day of report, 2020-23. Shows a strong day-of-week pattern.", "Johns Hopkins CSSE", "https://github.com/CSSEGISandData/COVID-19", TRUE),
  "Measles, US, weekly" = ex_item("Outbreaks", "measles_us_weekly.csv", "United States", "2026-10-31", 16, 4,
    "Confirmed cases by week of rash onset, 2022-26. The newest weeks may still rise as reports arrive.", "CDC", "https://www.cdc.gov/measles/data-research/index.html"),
  "Mpox, 5 countries and world, weekly" = ex_item("Outbreaks", "mpox_weekly.csv", "United States", "2022-09-17", 15, 4,
    "Confirmed cases by week of report, 2022-26.", "WHO, Our World in Data", "https://github.com/owid/monkeypox"),
  "Ebola, Sierra Leone 2014-15, weekly" = ex_item("Outbreaks", "ebola_sierra_leone_weekly.csv", "Sierra Leone", "2014-12-20", 16, 4,
    "Confirmed cases by week of symptom onset. A complete epidemic, by district.", "R package outbreaks", "https://github.com/reconhub/outbreaks"),
  "Dengue, 5 countries in Asia, monthly" = ex_item("Seasonal", "dengue_asia_monthly.csv", "Bangladesh", "2025-06-01", 60, 6,
    "Reported cases, 2016-26 (Nepal from 2022). A yearly pattern that varies in size.", "OpenDengue", "https://opendengue.org", TRUE),
  "Dengue, 4 countries, weekly" = ex_item("Seasonal", "dengue_weekly.csv", "Brazil", "2024-02-11", 16, 4,
    "Reported cases, 2016-25.", "OpenDengue", "https://opendengue.org"),
  "Measles, US, yearly since 1962" = ex_item("Long term", "measles_us_yearly.csv", "United States", "2010", 15, 3,
    "Confirmed cases per year, from before the vaccine to 2025.", "CDC", "https://www.cdc.gov/measles/data-research/index.html"))
example_choices <- function() c(lapply(split(names(EXAMPLES), factor(vapply(EXAMPLES, `[[`, "", "group"), unique(vapply(EXAMPLES, `[[`, "", "group")))), as.list),
                                list("Your data" = list("Upload my own file" = "own")))
