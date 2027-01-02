# Reading and checking the data.
`%||%` <- function(a, b) if (is.null(a)) b else a      # part of R since version 4.4

FREQ_STEP <- c(day = 1, week = 7)
FREQ_WORD <- c(day = "day", week = "week", month = "month", quarter = "quarter",
               year = "year", index = "step")
# Length of one seasonal cycle, in time steps
FREQ_SEASON <- c(day = 7, week = 52, month = 12, quarter = 4, year = 1, index = 1)

plural <- function(n, w) paste0(n, " ", w, if (n == 1) "" else "s")

# Time column -> Date (day, week, month, quarter) or number (year, index).
# When day/month order is ambiguous, the order giving evenly spaced dates wins.
parse_time <- function(x) {
  x <- trimws(as.character(x))
  if (!length(x) || anyNA(x) || any(!nzchar(x))) return(NULL)
  if (all(grepl("^[0-9]{1,4}$", x))) return(as.numeric(x))
  if (all(grepl("^[0-9]{4}[-/][0-9]{1,2}$", x))) x <- paste0(gsub("/", "-", x), "-01")
  x <- sub("[T ][0-9]{2}:[0-9]{2}.*$", "", x)
  shapes <- list(
    "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$" = "%Y-%m-%d",
    "^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}$" = "%Y/%m/%d",
    "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$" = c("%m/%d/%Y", "%d/%m/%Y"),
    "^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$" = c("%m-%d-%Y", "%d-%m-%Y"),
    "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2}$" = c("%m/%d/%y", "%d/%m/%y"),
    "^[0-9]{1,2}[- ][A-Za-z]{3}[- ][0-9]{4}$" = c("%d-%b-%Y", "%d %b %Y"))
  for (s in names(shapes)) if (all(grepl(s, x))) {
    tries <- lapply(shapes[[s]], function(f) as.Date(x, format = f))
    tries <- Filter(function(d) !anyNA(d), tries)
    if (!length(tries)) return(NULL)
    uneven <- vapply(tries, function(d) {
      g <- diff(sort(unique(as.numeric(d))))
      if (length(g)) mean(g != stats::median(g)) else 0
    }, 0)
    return(tries[[which.min(uneven)]])
  }
  NULL
}

detect_freq <- function(t) {
  g <- diff(sort(unique(as.numeric(t))))
  if (!length(g)) return(NA_character_)
  if (!inherits(t, "Date")) return(if (min(t) >= 1500 && max(t) <= 2200) "year" else "index")
  m <- stats::median(g)
  if (m == 1) "day" else if (m == 7) "week" else if (m >= 28 && m <= 31) "month"
  else if (m >= 89 && m <= 92) "quarter" else if (m >= 365 && m <= 366) "year" else NA_character_
}

# n steps after `last`
step_time <- function(last, n, freq) {
  if (!length(n)) return(last[0])
  if (!inherits(last, "Date")) return(last + n)
  if (freq %in% names(FREQ_STEP)) return(last + n * FREQ_STEP[[freq]])
  k <- c(month = 1, quarter = 3, year = 12)[[freq]] * n
  p <- as.POSIXlt(last)
  mon <- p$mon + k
  first <- as.Date(sprintf("%04d-%02d-01", as.integer(p$year + 1900 + mon %/% 12), as.integer(mon %% 12 + 1)))
  after <- as.Date(vapply(first, function(f) as.numeric(seq(as.Date(f, origin = "1970-01-01"), by = "month", length.out = 2)[2]), 0),
                   origin = "1970-01-01")
  last_day <- as.numeric(after - first)
  month_end <- as.numeric(format(last + 1, "%d")) == 1
  first + (if (month_end) last_day else pmin(p$mday, last_day)) - 1
}

fmt_time <- function(t) if (inherits(t, "Date")) format(t, "%Y-%m-%d") else as.character(t)

# Read delimited text. Returns list(time, y = data frame of series, freq, notes)
# or stops with a message written for the person who uploaded the file.
# notes: data frame(level = "ok" | "warn", text)
read_series <- function(file = NULL, text = NULL) clean_series(read_table(file, text))

read_table <- function(file = NULL, text = NULL) {
  lines <- if (is.null(text)) readLines(file, warn = FALSE) else strsplit(text, "\r?\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]
  lines[1] <- sub("^\ufeff", "", lines[1])
  if (length(lines) < 2) stop("The data need a header row and at least one row of values.")
  sep <- c(",", "\t", ";")
  n_sep <- vapply(sep, function(s) lengths(regmatches(lines[1], gregexpr(s, lines[1], fixed = TRUE))), 0L)
  if (max(n_sep) == 0) stop("Could not find columns. Separate them with commas, tabs or semicolons.")
  utils::read.csv(text = lines, sep = sep[which.max(n_sep)], check.names = FALSE,
                  stringsAsFactors = FALSE, colClasses = "character", strip.white = TRUE)
}

# One row per case (a line list): count the cases per day, week (ending Saturday) or month. d: from read_table();
# date: the column to count by; group: optionally a column, for one series per place or age group next to the total.
count_cases <- function(d, date, by = "week", group = NULL) {
  x <- trimws(d[[date]]); has <- !is.na(x) & !(x %in% c("", "NA", "N/A", "na", ".", "-", "NULL")); t <- parse_time(x[has])
  if (!inherits(t, "Date")) stop("Column '", date, "' does not hold dates in one format throughout, such as 2025-01-31.")
  if (max(t) - min(t) > 36600) stop("The dates in '", date, "' span more than 100 years. Look for a typing error.")
  last <- function(t) switch(by, day = t, week = t + (6 - as.POSIXlt(t)$wday) %% 7, month = as.Date(format(as.Date(format(t, "%Y-%m-01")) + 31, "%Y-%m-01")) - 1)
  end <- last(t); grid <- unique(last(seq(min(t), max(t), by = "day"))); cut <- max(t) < max(grid)
  tab <- function(i) as.numeric(table(factor(as.numeric(end[i]), as.numeric(grid))))
  y <- data.frame(`All cases` = tab(TRUE), check.names = FALSE)
  if (!is.null(group)) { g <- trimws(d[[group]][has]); g[is.na(g) | !nzchar(g)] <- "Unknown"
    if (length(unique(g)) > 30) stop("Column '", group, "' has ", length(unique(g)), " different values. Choose one with 30 or fewer.")
    for (k in names(sort(table(g), decreasing = TRUE))) y[[k]] <- tab(g == k) }
  lost <- if (cut) y[nrow(y), 1]
  if (cut) { y <- y[-nrow(y), , drop = FALSE]; grid <- grid[-length(grid)] }
  out <- clean_series(data.frame(date = fmt_time(grid), lapply(y, as.character), check.names = FALSE, stringsAsFactors = FALSE))
  add <- function(level, ...) out$notes <<- rbind(out$notes, data.frame(level = level, text = paste0(...)))
  add("ok", plural(sum(y[[1]]), "case"), " counted by '", date, "'.")
  if (any(!has)) add("warn", plural(sum(!has), "row"), " without a date left out.")
  if (cut) add("warn", plural(lost, "case"), " in the last ", by, " left out, because the file stops on ", fmt_time(max(t)), ", before it ended.")
  add("warn", "Recent cases may still be missing if reports arrive late. Choose an earlier last date if so.")
  out
}

as_count <- function(x) {
  x <- trimws(x)
  x[x %in% c("", "NA", "N/A", "na", ".", "-", "NULL", "NaN")] <- NA
  suppressWarnings(as.numeric(gsub("(?<=[0-9]),(?=[0-9]{3})", "", x, perl = TRUE)))
}

clean_series <- function(d) {
  notes <- list()
  note <- function(level, ...) notes[[length(notes) + 1]] <<- data.frame(level = level, text = paste0(...))
  d <- d[, !(names(d) %in% c("", NA) & vapply(d, function(v) all(is.na(v) | !nzchar(v)), TRUE)), drop = FALSE]

  # Time column: a real date column if there is one, otherwise the first column
  parsed <- lapply(d, parse_time)
  is_date <- vapply(parsed, inherits, TRUE, what = "Date")
  tc <- if (any(is_date)) which(is_date)[1] else 1L
  time <- parsed[[tc]]
  if (is.null(time)) stop("Could not read the dates in column '", names(d)[tc],
    "'. Use one format throughout, such as 2025-01-31, 1/31/2025, 2025 (years) or 1, 2, 3 (steps).")
  rest <- d[, -tc, drop = FALSE]
  if (!ncol(rest)) stop("There is only a time column. Add at least one column of values.")
  num <- lapply(rest, as_count)
  is_num <- vapply(seq_along(rest), function(i) {
    filled <- !is.na(rest[[i]]) & nzchar(rest[[i]]) & !(rest[[i]] %in% c("NA", "N/A", "na", ".", "-", "NULL", "NaN"))
    any(filled) && !anyNA(num[[i]][filled])
  }, TRUE)

  # Long layout: one text column naming the place, one numeric column
  if (anyDuplicated(time) && sum(is_num) == 1 && sum(!is_num) >= 1) {
    g <- rest[[which(!is_num)[1]]]
    v <- num[[which(is_num)]]
    if (anyDuplicated(paste(g, as.numeric(time)))) stop("Some places have two rows for the same date. Keep one row per place and date.")
    ut <- sort(unique(time)); ug <- unique(g)
    m <- matrix(NA_real_, length(ut), length(ug), dimnames = list(NULL, ug))
    m[cbind(match(time, ut), match(g, ug))] <- v
    y <- as.data.frame(m, check.names = FALSE); time <- ut
    note("ok", "Long layout recognised: one series per '", names(rest)[which(!is_num)[1]], "'.")
  } else {
    if (!any(is_num)) stop("No numeric column found. Check for text mixed into the counts.")
    if (any(!is_num)) note("warn", "Skipped (contains text): ", paste(names(rest)[!is_num], collapse = ", "), ".")
    y <- as.data.frame(num[is_num], check.names = FALSE)
    names(y) <- names(rest)[is_num]
    names(y)[!nzchar(names(y))] <- "Series"
    if (anyDuplicated(time)) stop("The date ", fmt_time(time[duplicated(time)][1]), " appears more than once.")
    if (is.unsorted(time)) { o <- order(time); time <- time[o]; y <- y[o, , drop = FALSE]
      note("ok", "Rows were put in time order.") }
  }
  names(y) <- make.unique(names(y))

  if (length(time) < 8) stop("Only ", length(time), " time points. At least 8 are needed to fit anything.")
  freq <- detect_freq(time)
  if (is.na(freq)) stop("The dates are not daily, weekly, monthly, quarterly or yearly.")

  # Put every time step on the grid, so gaps become visible missing values.
  # Months and quarters are matched by calendar month, others by exact date.
  if (freq %in% c("month", "quarter") || (freq == "year" && inherits(time, "Date"))) {
    mi <- as.POSIXlt(time)$year * 12 + as.POSIXlt(time)$mon
    by <- c(month = 1, quarter = 3, year = 12)[[freq]]
    k <- (mi - mi[1]) / by
  } else k <- as.numeric(time - time[1]) / (if (freq %in% names(FREQ_STEP)) FREQ_STEP[[freq]] else 1)
  off <- which(abs(k - round(k)) > 1e-9)
  if (length(off)) stop("The date ", fmt_time(time[off[1]]), " is off the regular ", freq, "ly spacing.")
  k <- round(k)
  if (anyDuplicated(k)) stop("Two rows fall in the same ", FREQ_WORD[[freq]], " (", fmt_time(time[duplicated(k)][1]), ").")
  if (max(k) + 1 > length(k)) {
    if (max(k) + 1 > 5 * length(k)) stop("The dates have very large gaps.")
    grid <- step_time(time[1], 0:max(k), freq)
    grid[k + 1] <- time
    miss <- setdiff(0:max(k), k) + 1
    y <- y[match(0:max(k), k), , drop = FALSE]
    time <- grid
    note("warn", plural(length(miss), FREQ_WORD[[freq]]), " missing from the file, treated as missing values: ",
         paste(utils::head(fmt_time(grid[miss]), 6), collapse = ", "), if (length(miss) > 6) ", ...", ".")
  }
  row.names(y) <- NULL
  holes <- vapply(y, function(v) sum(is.na(v)), 0)
  gone <- holes == nrow(y)
  if (any(gone)) { y <- y[, !gone, drop = FALSE]; holes <- holes[!gone] }
  if (any(holes > 0)) note("warn", "Missing values in ", paste0(names(holes)[holes > 0], " (", holes[holes > 0], ")", collapse = ", "),
                           ". Models skip them; ETS fills them by interpolation.")
  if (any(y < 0, na.rm = TRUE)) note("warn", "Some values are negative. Poisson and negative binomial models are not available for those series.")
  if (any(y != round(y), na.rm = TRUE)) note("warn", "Some values are not whole numbers (rates?). Count models round them; the normal option may suit better.")
  note("ok", plural(ncol(y), "series"), ", ", length(time), " ", FREQ_WORD[[freq]], "s, ",
       fmt_time(time[1]), " to ", fmt_time(time[length(time)]), ".")
  notes <- do.call(rbind, rev(notes))
  notes$text <- sub("([0-9]+) seriess", "\\1 series", notes$text)
  list(time = time, y = y, freq = freq, notes = notes)
}
