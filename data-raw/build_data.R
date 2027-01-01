# Rebuilds the example files in inst/app/data from their original public sources.
# Rscript data-raw/build_data.R   (from the repository folder; needs internet)
# Only base R. Downloads are kept in data-raw/cache, which git ignores.

options(timeout = 600)
GH <- "https://raw.githubusercontent.com/"
cache <- "data-raw/cache"; dir.create(cache, showWarnings = FALSE, recursive = TRUE)
get_file <- function(path, name) { f <- file.path(cache, name); if (!file.exists(f)) utils::download.file(paste0(GH, path), f, mode = "wb", quiet = TRUE); f }
rd <- function(f, ...) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, ...)

# rows: data frame(place, date, n) -> one column per place, in the given order
wide <- function(d, places) {
  t <- sort(unique(d$date[d$place %in% places]))
  m <- sapply(places, function(p) { x <- d[d$place == p, ]; stopifnot(!anyDuplicated(x$date), nrow(x) > 0); x$n[match(t, x$date)] })
  data.frame(Date = t, m, check.names = FALSE)
}
save <- function(d, name) { utils::write.csv(d, file.path("inst/app/data", name), row.names = FALSE, quote = FALSE, na = "")
  cat(sprintf("%-28s %4d rows, %s to %s, %s\n", name, nrow(d), d[1, 1], d[nrow(d), 1], paste(names(d)[-1], collapse = ", "))) }

STATES <- c(US = "United States", CA = "California", FL = "Florida", GA = "Georgia", NY = "New York", TX = "Texas")
FIPS <- c(US = "US", CA = "06", FL = "12", GA = "13", NY = "36", TX = "48")

# 1. Influenza hospital admissions (CDC NHSN, from the FluSight forecast hub)
d <- rd(get_file("cdcepi/FluSight-forecast-hub/main/target-data/target-hospital-admissions.csv", "flu.csv"), colClasses = c(location = "character"))
d <- data.frame(place = STATES[match(d$location, FIPS)], date = d$date, n = d$value)
save(wide(d[!is.na(d$place), ], unname(STATES)), "flu_hospital_us_weekly.csv")

# 2. COVID-19 hospital admissions (CDC NHSN, from the COVID-19 forecast hub)
d <- rd(get_file("CDCgov/covid19-forecast-hub/main/target-data/covid-hospital-admissions.csv", "covid_hosp.csv"), colClasses = c(location = "character"))
d <- data.frame(place = STATES[match(d$location, FIPS)], date = d$target_end_date, n = d$value)
save(wide(d[!is.na(d$place), ], unname(STATES)), "covid_hospital_us_weekly.csv")

# 3. Measles by week of rash onset (CDC). The latest three weeks are dropped:
# cases with recent onset are still being reported, so those counts are too low
d <- rd(get_file("datasets/us-measles-cases/main/data/weekly-cases.csv", "measles_week.csv"))
d <- utils::head(d, -3)
save(data.frame(Date = d$week_end, `United States` = d$cases, check.names = FALSE), "measles_us_weekly.csv")

# 4. Measles by year (CDC), without the current, unfinished year
d <- rd(get_file("datasets/us-measles-cases/main/data/annual-cases.csv", "measles_year.csv"))
d <- d[d$year <= 2025, ]
save(data.frame(Year = d$year, `United States` = d$cases, check.names = FALSE), "measles_us_yearly.csv")

# 5, 6. Dengue (OpenDengue V1.4). Its "national" extract has whole years missing
# at monthly or weekly resolution; its "temporal" extract fills most of them but
# is sometimes far below the official total (Nepal 2022: 22,965 against 54,784).
# So each year comes from the temporal extract if its total is within 10% of the
# national one, otherwise from the national extract, otherwise it stays missing.
OD <- "OpenDengue/master-repo/main/data/releases/V1.4/"
read_od <- function(name, places) {      # keeps matching lines only: the file is over 500 MB
  con <- unz(get_file(paste0(OD, name, ".zip"), paste0(name, ".zip")), paste0(name, ".csv")); open(con, "r"); on.exit(close(con))
  head <- readLines(con, 1); keep <- character(); pat <- paste(places, collapse = "|")
  while (length(x <- readLines(con, 5e5, warn = FALSE))) keep <- c(keep, x[grepl(pat, x) & grepl("Admin0", x, fixed = TRUE)])
  rd(text = c(head, keep))
}
ASIA <- c(NEPAL = "Nepal", BANGLADESH = "Bangladesh", `SRI LANKA` = "Sri Lanka", THAILAND = "Thailand", INDONESIA = "Indonesia")
WEEK <- c(BRAZIL = "Brazil", MEXICO = "Mexico", COLOMBIA = "Colombia", SINGAPORE = "Singapore")
nat <- read_od("National_extract_V1_4", names(c(ASIA, WEEK))); tem <- read_od("Temporal_extract_V1_4", names(c(ASIA, WEEK)))
yr <- function(d) substr(d$calendar_start_date, 1, 4)
pick <- function(res, places, from) {
  wide(do.call(rbind, lapply(names(places), function(p) {
    a <- tem[tem$adm_0_name == p & tem$T_res == res, ]; b <- nat[nat$adm_0_name == p, ]
    do.call(rbind, lapply(sort(unique(c(yr(a), yr(b)))), function(y) {
      A <- a[yr(a) == y, ]; B <- b[yr(b) == y, ]; off <- abs(sum(A$dengue_total) / sum(B$dengue_total) - 1)
      use <- if (nrow(A) && isTRUE(off <= 0.1)) A else B[B$T_res == res, ]
      if (y >= from && !nrow(use)) cat("  ", places[[p]], y, ": left missing\n")
      if (y >= from && nrow(use)) data.frame(place = places[[p]], date = use$calendar_start_date, n = use$dengue_total)
    }))
  })), unname(places))
}
save(pick("Month", ASIA, "2016"), "dengue_asia_monthly.csv")
w <- pick("Week", WEEK, "2016")
# In some years the last week of December holds only a small part of its cases
# (an artefact of the source, which reports running totals): set those to missing
for (p in WEEK) { y <- w[[p]]; n <- length(y); k <- 2:(n - 1); mo <- substr(w$Date[k], 6, 10)
  bad <- k[mo >= "12-24" & y[k] < 0.35 * pmin(y[k - 1], y[k + 1])]
  if (length(bad)) { cat("  ", p, "set to missing:", w$Date[bad], "\n"); w[[p]][bad] <- NA } }
save(w, "dengue_weekly.csv")

# 7. Mpox (WHO, processed by Our World in Data), daily counts summed to weeks
# ending Saturday; unfinished weeks at either end are dropped
d <- rd(get_file("owid/monkeypox/main/owid-monkeypox-data.csv", "mpox.csv"))
MP <- c("World", "United States", "Brazil", "Spain", "United Kingdom", "Democratic Republic of Congo")
d <- d[d$location %in% MP, ]; day <- as.Date(d$date); end <- day + (6 - as.POSIXlt(day)$wday)
a <- stats::aggregate(list(n = d$new_cases, k = 1), list(place = d$location, date = end), sum)
a <- a[a$date <= max(day), ]; a <- a[a$k == 7, ]
a$date <- format(a$date); save(wide(a, MP), "mpox_weekly.csv")

# 8. Ebola in Sierra Leone, 2014-15: confirmed cases by week of symptom onset
d <- rd(get_file("reconhub/outbreaks/master/raw/ebola_sierraleone_2014/ebola_sierraleone_2014_confirmed.csv", "ebola.csv"))
invisible(Sys.setlocale("LC_TIME", "C")); day <- as.Date(d[[5]], "%d-%b-%y"); stopifnot(!anyNA(day))
end <- day + (6 - as.POSIXlt(day)$wday); wk <- seq(min(end), max(end), by = 7)
DI <- c("Western Urban", "Port Loko", "Western Rural", "Bombali", "Kailahun", "Kenema")
cnt <- function(k) as.integer(table(factor(as.character(end[k]), as.character(wk))))
m <- data.frame(Date = format(wk), `Sierra Leone` = cnt(TRUE), sapply(DI, function(p) cnt(trimws(d$District) == p)), check.names = FALSE)
save(m, "ebola_sierra_leone_weekly.csv")

# 9. COVID-19 deaths by day (Johns Hopkins CSSE). Cumulative counts turned into
# daily ones; negative days (corrections to old counts) become missing
d <- rd(get_file("CSSEGISandData/COVID-19/master/csse_covid_19_data/csse_covid_19_time_series/time_series_covid19_deaths_global.csv", "jhu.csv"))
CO <- c(US = "United States", India = "India", `United Kingdom` = "United Kingdom", Brazil = "Brazil", Nepal = "Nepal")
t <- as.Date(names(d)[-(1:4)], "%m/%d/%y")
m <- sapply(names(CO), function(p) { x <- diff(colSums(d[d[["Country/Region"]] == p, -(1:4)])); neg <- x < 0; if (any(neg)) cat("  ", p, ":", sum(neg), "negative days set to missing\n"); x[neg] <- NA; x })
colnames(m) <- CO; k <- t[-1] >= as.Date("2020-03-01")
save(data.frame(Date = format(t[-1][k]), m[k, ], check.names = FALSE), "covid_deaths_daily.csv")
