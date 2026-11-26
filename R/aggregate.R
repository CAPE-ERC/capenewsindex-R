#' Country z-scores, weighting, and group indices
#'
#' Four steps: standardise each country's index against its own scaling
#' period, weight by within-group share (GDP by default, or any table or
#' custom weighting function -- see [aggregate_index()]), take the weighted
#' average of the country z-scores, and rescale the result to a
#' scaling-period mean of 100 and standard deviation of 10.
#'
#' @name aggregate
#' @keywords internal
NULL

#' The frequencies a GDP file can have, and the months each period spans
#' @export
GDP_FREQUENCIES <- c(annual = 12L, quarterly = 3L, monthly = 1L)

.ni_freq_aliases <- c(auto = "auto", annual = "annual", a = "annual", y = "annual",
                      yearly = "annual", year = "annual", quarterly = "quarterly", q = "quarterly",
                      quarter = "quarterly", monthly = "monthly", m = "monthly", month = "monthly")

.ni_resolve_freq_alias <- function(key) {
  if (!nzchar(key)) return("auto")
  unname(.ni_freq_aliases[key])
}
.ni_months_lookup <- setNames(1:12, c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"))
.ni_month_name_re <- "(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]*\\.?"
.ni_kind_freq <- c(A = "annual", Q = "quarterly", M = "monthly")
.ni_unit <- c(annual = "year", quarterly = "quarter", monthly = "month")

#' Accepted GDP/population period label formats
#'
#' A one-line description of every period label [read_periodic()] and
#' [aggregate_monthly_gdp()] accept, used in their error messages.
#' @export
FORMATS_HELP <- paste(
  "annual 2015; quarterly 2015Q1, 2015-Q1, 2015 Q1, Q1 2015; monthly 201501, 2015-01, 2015/01,",
  "2015M01, 01/2015, Jan 2015; a full date such as 2015-01-01 or 1/1/2015; or separate",
  "Year + Quarter (1-4 or Q1) or Year + Month (1-12 or Jan) columns"
)

.ni_period_text <- function(value) {
  if (is.numeric(value) && !is.na(value) && value == round(value)) value <- as.integer(value)
  tolower(trimws(as.character(value)))
}

#' @keywords internal
.ni_parse_label <- function(value) {
  if (is.null(value) || (length(value) == 1 && is.na(value))) return(NULL)
  text <- .ni_period_text(value)
  if (!nzchar(text)) return(NULL)

  m <- regmatches(text, regexec("^(\\d{4})$", text))[[1]]
  if (length(m) == 2) return(list(kind = "A", year = as.integer(m[2]), sub = NA_integer_))

  m <- regmatches(text, regexec("^(\\d{4})\\s*[-_/. ]?\\s*q([1-4])$", text))[[1]]
  if (length(m) == 3) return(list(kind = "Q", year = as.integer(m[2]), sub = as.integer(m[3])))

  m <- regmatches(text, regexec("^q([1-4])\\s*[-_/. ]?\\s*(\\d{4})$", text))[[1]]
  if (length(m) == 3) return(list(kind = "Q", year = as.integer(m[3]), sub = as.integer(m[2])))

  m <- regmatches(text, regexec("^(\\d{4})(\\d{2})$", text))[[1]]
  if (length(m) == 3) {
    sub <- as.integer(m[3]); if (sub >= 1 && sub <= 12) return(list(kind = "M", year = as.integer(m[2]), sub = sub))
  }

  m <- regmatches(text, regexec("^(\\d{4})\\s*(?:[-/.]|m)\\s*(\\d{1,2})$", text))[[1]]
  if (length(m) == 3) {
    sub <- as.integer(m[3]); if (sub >= 1 && sub <= 12) return(list(kind = "M", year = as.integer(m[2]), sub = sub))
  }

  m <- regmatches(text, regexec("^(\\d{1,2})\\s*[-/.]\\s*(\\d{4})$", text))[[1]]
  if (length(m) == 3) {
    sub <- as.integer(m[2]); if (sub >= 1 && sub <= 12) return(list(kind = "M", year = as.integer(m[3]), sub = sub))
  }

  m <- regmatches(text, regexec(paste0("^", .ni_month_name_re, "\\s*[-_/., ]?\\s*(\\d{4})$"), text))[[1]]
  if (length(m) == 3) return(list(kind = "M", year = as.integer(m[3]), sub = unname(.ni_months_lookup[m[2]])))

  m <- regmatches(text, regexec(paste0("^(\\d{4})\\s*[-_/., ]?\\s*", .ni_month_name_re, "$"), text))[[1]]
  if (length(m) == 3) return(list(kind = "M", year = as.integer(m[2]), sub = unname(.ni_months_lookup[m[3]])))

  if (grepl("\\d{4}", text) || grepl("\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{2,4}", text)) {
    stamp <- .ni_parse_date_month_first(text)
    if (!is.null(stamp)) return(list(kind = "D", year = stamp$year, sub = stamp$month))
    return(NULL)
  }
  NULL
}

#' @keywords internal
.ni_parse_date_month_first <- function(text) {
  m <- regmatches(text, regexec("^(\\d{4})-(\\d{1,2})-(\\d{1,2})$", text))[[1]]
  if (length(m) == 4) {
    mo <- as.integer(m[3]); if (mo >= 1 && mo <= 12) return(list(year = as.integer(m[2]), month = mo))
  }
  m <- regmatches(text, regexec("^(\\d{1,2})[/.](\\d{1,2})[/.](\\d{4})$", text))[[1]]
  if (length(m) == 4) {
    mo <- as.integer(m[2]); if (mo >= 1 && mo <= 12) return(list(year = as.integer(m[4]), month = mo))
    da <- as.integer(m[2]); mo2 <- as.integer(m[3])
    if (mo2 >= 1 && mo2 <= 12) return(list(year = as.integer(m[4]), month = mo2))
  }
  tryCatch({
    d <- as.Date(text)
    list(year = as.integer(format(d, "%Y")), month = as.integer(format(d, "%m")))
  }, error = function(e) NULL, warning = function(w) NULL)
}

#' @keywords internal
.ni_parse_part <- function(value, kind) {
  text <- .ni_period_text(value)
  if (identical(kind, "Q")) {
    m <- regmatches(text, regexec("^q?([1-4])$", text))[[1]]
    return(if (length(m) == 2) as.integer(m[2]) else NA_integer_)
  }
  if (grepl("^\\d+$", text)) {
    n <- as.integer(text); if (n >= 1 && n <= 12) return(n)
  }
  m <- regmatches(text, regexec(paste0("^", .ni_month_name_re, "$"), text))[[1]]
  if (length(m) == 2) return(unname(.ni_months_lookup[m[2]]))
  NA_integer_
}

.ni_norm_name <- function(name) gsub("[^a-z]", "", tolower(as.character(name)))

.ni_find_col <- function(columns, wanted, given, what) {
  if (!is.null(given)) {
    if (!(given %in% columns)) stop(sprintf("The %s column %s is not in the file. Columns found: %s",
                                            what, deparse(given), paste(columns, collapse = ", ")), call. = FALSE)
    return(given)
  }
  norm <- .ni_norm_name(columns)
  hit <- columns[norm %in% wanted]
  if (length(hit)) hit[1] else NULL
}

.ni_read_periodic_table <- function(source) {
  if (is.data.frame(source)) return(source)
  path <- as.character(source)
  if (!file.exists(path)) stop(sprintf("GDP file not found: %s", path), call. = FALSE)
  if (tolower(tools::file_ext(path)) %in% c("xlsx", "xls")) {
    if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Reading .xlsx files requires the openxlsx package.", call. = FALSE)
    return(openxlsx::read.xlsx(path))
  }
  .ni_read_csv_utf8(path)
}

#' Read an annual, quarterly or monthly by-country table
#'
#' Long files have a country column, a period column and a value column.
#' Wide files have a period column and one column per country. Columns are
#' found by name unless named explicitly. See [FORMATS_HELP] for accepted
#' period labels.
#'
#' @param source A path to a `.csv`/`.xlsx` file, or a data frame.
#' @param country_col,period_col,value_col Optional explicit column names.
#' @param frequency `"auto"` (default), `"annual"`, `"quarterly"` or `"monthly"`.
#' @param prefer Preferred substring for the value column name (default `"gdp"`).
#' @return A list with `table` (columns `country`, `start`, `label`, `value`)
#'   and `frequency`.
#' @export
read_periodic <- function(source, country_col = NULL, period_col = NULL, value_col = NULL,
                           frequency = "auto", prefer = "gdp") {
  freq <- .ni_resolve_freq_alias(tolower(trimws(as.character(frequency))))
  if (is.null(freq) || is.na(freq)) stop(sprintf('frequency must be "auto", "annual", "quarterly" or "monthly", not %s.', deparse(frequency)), call. = FALSE)
  raw <- .ni_read_periodic_table(source)
  if (!nrow(raw)) stop("The GDP file is empty.", call. = FALSE)
  cols <- names(raw)

  country <- .ni_find_col(cols, c("country", "countries", "countryname", "name", "economy"), country_col, "country")
  if (is.null(country) && is.null(country_col)) {
    hit <- cols[grepl("country", tolower(cols)) & !grepl("code", tolower(cols))]
    if (length(hit)) country <- hit[1]
  }
  year <- qcol <- mcol <- NULL
  period <- .ni_find_col(cols, c("date", "period", "time", "yearmonth", "ym", "yearquarter", "yq",
                                 "monthyear", "quarteryear", "datetime", "yyyymm"), period_col, "period")
  if (!is.null(period)) {
    vals <- raw[[period]]; vals <- vals[!is.na(vals)]
    all_annual <- length(vals) > 0 && all(vapply(vals, function(v) { p <- .ni_parse_label(v); !is.null(p) && p$kind == "A" }, logical(1)))
    if (all_annual) { year <- period; period <- NULL }
  }
  if (is.null(period)) {
    if (is.null(year)) year <- .ni_find_col(cols, c("year", "yr", "years"), NULL, "year")
    if (is.null(year)) { hit <- cols[grepl("year", tolower(cols))]; if (length(hit)) year <- hit[1] }
    qcol <- .ni_find_col(cols, c("quarter", "qtr", "q"), NULL, "quarter")
    mcol <- .ni_find_col(cols, c("month", "mon", "m"), NULL, "month")
    sub <- if (!is.null(qcol)) qcol else mcol
    if (!is.null(sub) && !is.null(year)) {
      kind <- if (identical(sub, qcol)) "Q" else "M"
      vals <- raw[[sub]]; vals <- vals[!is.na(vals)]
      all_ok <- length(vals) > 0 && all(vapply(vals, function(v) !is.na(.ni_parse_part(v, kind)), logical(1)))
      if (!all_ok) { period <- sub; year <- NULL; qcol <- NULL; mcol <- NULL }
    } else if (!is.null(sub)) {
      period <- sub; qcol <- NULL; mcol <- NULL
    } else {
      period <- year; year <- NULL
    }
  }
  if (is.null(period) && is.null(year)) {
    stop(sprintf("The GDP file needs a period column (year, quarter, month, date or period). Columns found: %s. Accepted periods: %s.",
                paste(cols, collapse = ", "), FORMATS_HELP), call. = FALSE)
  }

  used <- unique(c(country, period, year, qcol, mcol))
  used <- used[!is.null(used)]
  numeric_cols <- cols[!(cols %in% used) & vapply(cols, function(c) is.numeric(raw[[c]]), logical(1))]

  if (is.null(country)) {
    if (!is.null(value_col)) stop("value_col is for long files (a country column, a period column, a value column).", call. = FALSE)
    if (!length(numeric_cols)) stop(sprintf("The GDP file needs a country column or one numeric column per country. Columns: %s", paste(cols, collapse = ", ")), call. = FALSE)
    keys <- c(period, year, qcol, mcol); keys <- keys[!is.null(keys)]
    other <- setdiff(cols, c(keys, numeric_cols))
    if (length(other)) {
      stop(sprintf("No country column found (columns: %s). Name it with country_col=..., or use a wide file: a period column and one numeric column per country.",
                  paste(cols, collapse = ", ")), call. = FALSE)
    }
    long <- do.call(rbind, lapply(numeric_cols, function(cn) {
      data.frame(raw[keys], `__country` = cn, `__value` = raw[[cn]], check.names = FALSE)
    }))
    raw <- long
    country <- "__country"; value <- "__value"
  } else {
    if (!is.null(value_col)) {
      if (!(value_col %in% cols)) stop(sprintf("The value column %s is not in the file. Columns found: %s", deparse(value_col), paste(cols, collapse = ", ")), call. = FALSE)
      value <- value_col
    } else {
      preferred <- numeric_cols[grepl(prefer, tolower(numeric_cols), fixed = TRUE)]
      value <- if (length(preferred)) preferred[1] else if (length(numeric_cols)) numeric_cols[1] else NULL
    }
    if (is.null(value)) {
      stop(sprintf("The GDP file needs a country column, a period column and one numeric GDP column (e.g. Country, Year, GDP). Columns found: %s", paste(cols, collapse = ", ")), call. = FALSE)
    }
  }

  n <- nrow(raw)
  if (!is.null(period)) {
    labels <- raw[[period]]
    parsed <- lapply(labels, .ni_parse_label)
    bad <- labels[vapply(parsed, is.null, logical(1)) & !is.na(labels)]
    if (length(bad)) stop(sprintf("Can't read these periods in column %s: %s. Accepted: %s.",
                                  deparse(period), paste(utils::head(unique(bad), 5), collapse = ", "), FORMATS_HELP), call. = FALSE)
    shown <- trimws(as.character(labels))
  } else {
    kind <- if (!is.null(qcol)) "Q" else "M"
    sub_col <- if (!is.null(qcol)) qcol else mcol
    y_parsed <- lapply(raw[[year]], .ni_parse_label)
    bad_year <- any(vapply(y_parsed, function(p) !is.null(p) && p$kind != "A", logical(1)))
    if (bad_year) stop(sprintf("The %s column should hold years like 2015.", deparse(year)), call. = FALSE)
    parts <- vapply(raw[[sub_col]], function(v) .ni_parse_part(v, kind), integer(1))
    parsed <- lapply(seq_len(n), function(i) {
      p <- y_parsed[[i]]; s <- parts[i]
      if (is.null(p) || is.na(s)) NULL else list(kind = kind, year = p$year, sub = s)
    })
    shown <- vapply(seq_len(n), function(i) {
      p <- parsed[[i]]
      if (is.null(p)) NA_character_ else if (kind == "Q") sprintf("%dQ%d", p$year, p$sub) else sprintf("%d-%02d", p$year, p$sub)
    }, character(1))
  }

  table <- data.frame(country = as.character(raw[[country]]), label = shown,
                      value = suppressWarnings(as.numeric(raw[[value]])), stringsAsFactors = FALSE)
  table$key <- parsed
  keep <- !is.na(table$country) & !vapply(table$key, is.null, logical(1)) & !is.na(table$value)
  table <- table[keep, , drop = FALSE]
  if (!nrow(table)) stop("The GDP file has no rows with a country, a period and a number.", call. = FALSE)
  table$country <- trimws(table$country)

  kinds <- sort(unique(vapply(table$key, function(k) k$kind, character(1))))
  if (length(kinds) > 1) {
    names_map <- c(A = "annual", Q = "quarterly", M = "monthly", D = "full dates")
    examples <- vapply(kinds, function(k) table$label[vapply(table$key, function(x) x$kind == k, logical(1))][1], character(1))
    stop(paste0("The GDP file mixes frequencies (",
               paste(sprintf("%s e.g. %s", names_map[kinds], deparse(examples)), collapse = ", "),
               "). Use one frequency for every row and country."), call. = FALSE)
  }
  kind <- kinds[1]
  if (kind == "D") {
    found <- if (identical(freq, "auto")) .ni_date_frequency(table) else freq
  } else {
    found <- .ni_kind_freq[[kind]]
    if (!(freq %in% c("auto", found))) {
      stop(sprintf('frequency="%s" but the periods look %s (e.g. %s).', freq, found, deparse(table$label[1])), call. = FALSE)
    }
  }

  span <- GDP_FREQUENCIES[[found]]
  table$start <- vapply(table$key, function(k) {
    first_month <- .ni_first_month(k)
    k$year * 12L + (first_month - 1L) %/% span * span
  }, integer(1))
  dup_idx <- duplicated(table[c("country", "start")]) | duplicated(table[c("country", "start")], fromLast = TRUE)
  if (any(dup_idx)) {
    dup <- table[dup_idx, , drop = FALSE]
    groups <- split(dup, interaction(dup$country, dup$start, drop = TRUE))
    conflicting <- groups[vapply(groups, function(g) length(unique(g$value)) > 1, logical(1))]
    if (length(conflicting)) {
      g <- conflicting[[1]]
      stop(sprintf("Two different values for %s in the same %s (%s). Keep one row per country and period%s",
                  g$country[1], .ni_unit[[found]], paste(g$label, collapse = ", "),
                  if (kind == "D") " -- or give frequency=\"monthly\"/\"quarterly\" if these are finer periods." else "."),
          call. = FALSE)
    }
  }
  table <- table[!duplicated(table[c("country", "start")]), , drop = FALSE]
  table <- table[order(table$country, table$start), , drop = FALSE]
  list(table = table[c("country", "start", "label", "value")], frequency = found)
}

.ni_first_month <- function(key) {
  if (identical(key$kind, "A")) 1L
  else if (identical(key$kind, "Q")) (key$sub - 1L) * 3L + 1L
  else key$sub
}

.ni_date_frequency <- function(table) {
  t <- table$start %/% 1L  # placeholder; recomputed below from key
  t <- vapply(table$key, function(k) k$year * 12L + (k$sub %||% 1L) - 1L, integer(1))
  df <- data.frame(country = table$country, t = t)
  df <- df[!duplicated(df), , drop = FALSE]
  df <- df[order(df$country, df$t), , drop = FALSE]
  gaps <- unlist(lapply(split(df$t, df$country), diff))
  if (!length(gaps)) {
    stop('Can\'t tell the frequency from a single date per country: give frequency="annual", "quarterly" or "monthly".', call. = FALSE)
  }
  gap <- stats::median(gaps)
  if (gap >= 10) return("annual")
  if (gap >= 2.5 && gap <= 4) return("quarterly")
  if (gap <= 1.5) return("monthly")
  stop(sprintf('The dates are about %g months apart -- not annual, quarterly or monthly. Give frequency="annual", "quarterly" or "monthly".', gap), call. = FALSE)
}

.ni_month_label <- function(t) sprintf("%d-%02d", t %/% 12L, t %% 12L + 1L)

.ni_gdp_period_label <- function(t, frequency) {
  if (identical(frequency, "annual")) return(as.character(t %/% 12L))
  if (identical(frequency, "quarterly")) return(sprintf("%dQ%d", t %/% 12L, (t %% 12L) %/% 3L + 1L))
  .ni_month_label(t)
}

.ni_to_monthly <- function(source, country_col, period_col, value_col, scale, end, aliases,
                           output_col, frequency = "auto", prefer = "gdp") {
  parsed <- read_periodic(source, country_col = country_col, period_col = period_col, value_col = value_col,
                          frequency = frequency, prefer = prefer)
  table <- parsed$table; found <- parsed$frequency
  if (length(aliases)) {
    table$country <- unname(ifelse(table$country %in% names(aliases), unlist(aliases[table$country]), table$country))
    table <- table[!duplicated(table[c("country", "start")]), , drop = FALSE]
  }
  span <- GDP_FREQUENCIES[[found]]
  last_month <- NULL
  if (!is.null(end)) {
    ym <- strsplit(substr(as.character(end), 1, 7), "-")[[1]]
    last_month <- as.integer(ym[1]) * 12L + as.integer(ym[2]) - 1L
  }

  out_country <- character(0); out_month <- character(0); out_value <- numeric(0)
  for (country in sort(unique(table$country))) {
    group <- table[table$country == country, , drop = FALSE]
    group <- group[order(group$start), , drop = FALSE]
    pts_t <- group$start; pts_v <- group$value * scale
    n <- length(pts_t)
    for (i in seq_len(n)) {
      t0 <- pts_t[i]; v0 <- pts_v[i]
      if (i < n) {
        t1 <- pts_t[i + 1]; v1 <- pts_v[i + 1]
        ts <- seq(t0, t1 - 1)
        for (t in ts) {
          frac <- (t - t0) / (t1 - t0)
          v <- if (v0 > 0 && v1 > 0) exp(log(v0) + frac * (log(v1) - log(v0))) else v0
          out_country <- c(out_country, country); out_month <- c(out_month, .ni_month_label(t)); out_value <- c(out_value, v)
        }
      } else {
        stop_t <- t0 + span - 1
        if (!is.null(last_month)) stop_t <- max(stop_t, last_month)
        ts <- seq(t0, stop_t)
        out_country <- c(out_country, rep(country, length(ts)))
        out_month <- c(out_month, vapply(ts, .ni_month_label, character(1)))
        out_value <- c(out_value, rep(v0, length(ts)))
      }
    }
  }
  result <- data.frame(country = out_country, year_month = out_month, stringsAsFactors = FALSE)
  result[[output_col]] <- out_value
  result <- result[order(result$country, result$year_month), , drop = FALSE]
  rownames(result) <- NULL
  attr(result, "frequency") <- found
  attr(result, "periods") <- c(.ni_gdp_period_label(min(table$start), found), .ni_gdp_period_label(max(table$start), found))
  attr(result, "countries") <- length(unique(table$country))
  result
}

#' Turn annual, quarterly or monthly GDP into one value per country-month
#'
#' Each value is placed at its period's first month and interpolated linearly
#' in logarithms to the next value, so weights move smoothly. After a
#' country's last figure the value is held flat to the end of that period,
#' and then, with `end`, through `end`.
#'
#' @param source A path to a `.csv`/`.xlsx` GDP file, or a data frame.
#' @param country_col,year_col,value_col,period_col Optional explicit column names.
#' @param frequency `"auto"` (default), `"annual"`, `"quarterly"` or `"monthly"`.
#' @param scale Multiplies every value (e.g. `1000` for billions to millions).
#' @param end Optional `"YYYY-MM"`: hold the last value flat through this month.
#' @param aliases Optional named character vector/list renaming countries,
#'   e.g. `c("Burkina Faso" = "Burkina-Faso")`.
#' @return A data frame with `country`, `year_month`, `gdp`, carrying
#'   `attr(, "frequency")` and `attr(, "periods")`.
#' @export
aggregate_monthly_gdp <- function(source, country_col = NULL, year_col = NULL, value_col = NULL,
                                   frequency = "auto", scale = 1.0, end = NULL, aliases = NULL, period_col = NULL) {
  if (!is.null(year_col) && !is.null(period_col) && !identical(year_col, period_col)) {
    stop("Give period_col or year_col, not both.", call. = FALSE)
  }
  .ni_to_monthly(source, country_col = country_col, period_col = period_col %||% year_col, value_col = value_col,
                scale = scale, end = end, aliases = aliases, output_col = "gdp", frequency = frequency, prefer = "gdp")
}

#' Weights for later months frozen at an earlier month's value
#'
#' The CAPE EPU index keeps GDP weights at their value in the history's last
#' month for every later month; countries without a weight in `month` drop
#' out after it.
#'
#' @param weights A weights table (e.g. from [aggregate_monthly_gdp()]).
#' @param month The `"YYYY-MM"` month to freeze at.
#' @param weight_col Weight-value column (default `"gdp"`).
#' @return A copy of `weights` with later months' weights frozen.
#' @export
aggregate_freeze_weights_after <- function(weights, month, weight_col = "gdp") {
  out <- weights
  at <- stats::setNames(out[[weight_col]][out$year_month == month], out$country[out$year_month == month])
  later <- out$year_month > month
  out[[weight_col]][later] <- unname(at[out$country[later]])
  out <- out[!is.na(out[[weight_col]]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.ni_population_stats <- function(values) c(mean = mean(values), sd = .ni_sd_pop(values))

#' Weighted group indices for blocks of countries you define
#'
#' `country_index` has `country`, `year_month` and the index column (`EPU`,
#' `TPU`, ... -- found automatically, or name it with `value`).
#'
#' `groups` is `list("Block name" = c(countries), ...)`; a country may be in
#' several blocks. Without `groups`, all countries form one block, "All
#' countries".
#'
#' `weights` controls how countries are combined within each group, and is
#' either a data frame with `country`, `year_month` and a weight-value column
#' (`weight_col`, default `"gdp"`), or a function `function(month_rows,
#' group_name)` returning a non-negative weight per row of `month_rows`.
#'
#' `missing` -- a country of the group with a weight that month but no index
#' value: `"neutral"` (default, as the CAPE EPU index) counts it as z = 0
#' with its usual weight; `"drop"` leaves it out (library before 18 Nov 2026).
#'
#' @param country_index A country index table.
#' @param weights A weights data frame or weighting function.
#' @param groups Optional named list of country vectors.
#' @param weight_col Weight-value column (default `"gdp"`).
#' @param value Optional index column name (auto-detected by default).
#' @param history Optional `ni_history` object, to reuse its scaling window.
#' @param history_start,history_end Optional explicit scaling window.
#' @param missing `"neutral"` (default) or `"drop"`.
#' @return A data frame with `group`, `year_month`, `z`, `index`,
#'   `n_countries`, `n_neutral`, `weight_covered`.
#' @export
aggregate_index <- function(country_index, weights, groups = NULL, weight_col = "gdp", value = NULL,
                            history = NULL, history_start = NULL, history_end = NULL, missing = "neutral") {
  if (!missing %in% c("neutral", "drop")) stop(sprintf('missing must be "neutral" or "drop", not %s.', deparse(missing)), call. = FALSE)
  value <- value %||% index_value_column(country_index)
  if (!is.null(history)) { history_start <- history$start; history_end <- history$end }
  months <- as.character(country_index$year_month)
  history_start <- history_start %||% min(months)
  history_end <- history_end %||% max(months)
  if (is.null(groups)) groups <- list("All countries" = sort(unique(country_index$country)))
  is_fun <- is.function(weights)
  merged <- if (is_fun) country_index else merge(country_index, weights, by = c("country", "year_month"))

  history_window <- merged[merged$year_month >= history_start & merged$year_month <= history_end, , drop = FALSE]
  country_stats <- list()
  for (country in unique(history_window$country)) {
    rows <- history_window[history_window$country == country, , drop = FALSE]
    if (nrow(rows) >= 2) country_stats[[country]] <- .ni_population_stats(rows[[value]])
  }

  merged <- merged[merged$country %in% names(country_stats), , drop = FALSE]
  merged$m_c <- vapply(merged$country, function(c) country_stats[[c]]["mean"], numeric(1))
  merged$s_c <- vapply(merged$country, function(c) country_stats[[c]]["sd"], numeric(1))
  merged <- merged[merged$s_c > 0, , drop = FALSE]
  merged$z <- (merged[[value]] - merged$m_c) / merged$s_c

  month_weights <- list()
  if (identical(missing, "neutral") && !is_fun) {
    for (ym in unique(weights$year_month)) {
      g <- weights[weights$year_month == ym, , drop = FALSE]
      month_weights[[as.character(ym)]] <- stats::setNames(as.numeric(g[[weight_col]]), g$country)
    }
  }

  group_rows <- list()
  for (group_name in names(groups)) {
    member_set <- groups[[group_name]]
    group_data <- merged[merged$country %in% member_set, , drop = FALSE]
    for (year_month in sort(unique(group_data$year_month))) {
      month_rows <- group_data[group_data$year_month == year_month, , drop = FALSE]
      raw_weight <- if (is_fun) as.numeric(weights(month_rows, group_name)) else as.numeric(month_rows[[weight_col]])
      present <- unique(month_rows$country)
      mw <- month_weights[[as.character(year_month)]]
      neutral <- if (!is.null(mw)) mw[names(mw) %in% member_set & !(names(mw) %in% present) & mw > 0] else numeric(0)
      total_weight <- sum(raw_weight) + sum(neutral)
      if (total_weight <= 0) next
      z_weighted <- sum(raw_weight * month_rows$z) / total_weight
      group_rows[[length(group_rows) + 1]] <- data.frame(
        group = group_name, year_month = year_month, Z = z_weighted,
        n_countries = length(unique(month_rows$country)), n_neutral = length(neutral),
        weight_covered = total_weight, stringsAsFactors = FALSE
      )
    }
  }

  if (!length(group_rows)) {
    return(data.frame(group = character(0), year_month = character(0), z = numeric(0), index = numeric(0),
                      n_countries = integer(0), n_neutral = integer(0), weight_covered = numeric(0)))
  }
  regional <- do.call(rbind, group_rows)

  output_rows <- list()
  for (group_name in unique(regional$group)) {
    rows <- regional[regional$group == group_name, , drop = FALSE]
    window <- rows[rows$year_month >= history_start & rows$year_month <= history_end, , drop = FALSE]
    if (nrow(window) < 2) next
    stats_r <- .ni_population_stats(window$Z)
    m_r <- stats_r["mean"]; s_r <- stats_r["sd"]
    if (s_r <= 0) next
    for (i in seq_len(nrow(rows))) {
      row <- rows[i, ]
      output_rows[[length(output_rows) + 1]] <- data.frame(
        group = group_name, year_month = row$year_month, z = row$Z,
        index = 100.0 + 10.0 * (row$Z - m_r) / s_r, n_countries = row$n_countries,
        n_neutral = row$n_neutral, weight_covered = row$weight_covered, stringsAsFactors = FALSE
      )
    }
  }
  if (!length(output_rows)) {
    return(data.frame(group = character(0), year_month = character(0), z = numeric(0), index = numeric(0),
                      n_countries = integer(0), n_neutral = integer(0), weight_covered = numeric(0)))
  }
  result <- do.call(rbind, output_rows)
  result[order(result$group, result$year_month), , drop = FALSE]
}
