#' The simple way to use capenewsindex: one call, readable output, everything checked for you
#'
#' ```r
#' library(capenewsindex)
#'
#' result <- build_index(
#'   archive = "C:/path/to/Scrapped_Top_Articles",
#'   keywords = "my_keywords.xlsx",      # your keywords: country, group, term
#'   countries = c("Nigeria", "Ghana"),
#'   start = "2024-01",
#'   end = "2026-09"
#' )
#' result_show(result)                   # summary per country + latest months
#' result_plot(result)                   # one line per country
#' result_save(result, "my_results")     # Excel workbook (+ CSV/chart on request)
#' ```
#'
#' Add `history = c("2015-01", "2024-12")` to scale the index on that history
#' period and score `start`..`end` against it (you get the no-history version
#' too), and `gdp = "my_gdp.csv"` with `groups = list(Block = c(countries))`
#' to also get GDP-weighted indices for blocks of countries you define.
#'
#' @name simple
#' @keywords internal
NULL

.ni_month_re <- "^\\d{4}-(0[1-9]|1[0-2])$"

#' @keywords internal
.ni_index_spec <- function(index, name = NULL) {
  if (!is.character(index) || length(index) < 2) {
    stop(sprintf('index must be a character vector of keyword groups, e.g. c("economic", "policy", "uncertainty") or c("policy", "uncertainty") (got %s).', deparse(index)), call. = FALSE)
  }
  groups <- unique(vapply(index, group_name, character(1)))
  if (length(groups) < 2) stop('An index needs at least two keyword groups, e.g. c("policy", "uncertainty").', call. = FALSE)
  label <- if (!is.null(name) && nzchar(trimws(name))) trimws(name) else paste(toupper(substr(groups, 1, 1)), collapse = "")
  if (!grepl("^[A-Za-z0-9_-]+$", label)) stop(sprintf('name must be letters and digits, e.g. "EgPU" (got %s).', deparse(name)), call. = FALSE)
  list(label = label, title = sprintf("%s index (%s)", label, paste(groups, collapse = " + ")), groups = groups)
}

.ni_say <- function(verbose, msg = "") if (verbose) message(msg)

.ni_check_month <- function(value, name) {
  text <- trimws(as.character(value))
  if (!grepl(.ni_month_re, text)) stop(sprintf('%s must be a month written as "YYYY-MM", e.g. "2024-01" (got %s).', name, deparse(value)), call. = FALSE)
  text
}

.ni_did_you_mean <- function(name, options) {
  if (!length(options)) return("")
  close <- options[utils::adist(name, options)[1, ] <= pmax(1, floor(nchar(options) * 0.4))]
  close <- utils::head(close, 3)
  if (!length(close)) {
    hit <- grepl(tolower(name), tolower(options), fixed = TRUE) |
      vapply(tolower(options), function(o) grepl(o, tolower(name), fixed = TRUE), logical(1))
    close <- utils::head(options[hit], 3)
  }
  if (length(close)) paste0(" Did you mean ", paste(sprintf('"%s"', close), collapse = ", "), "?") else ""
}

.ni_resolve_run_countries <- function(archive, countries, kw, groups = EPU_GROUPS) {
  shared <- kw$countries[["*"]]
  folders <- sort(list.dirs(archive, full.names = FALSE, recursive = FALSE))
  if (!length(folders)) stop(sprintf("The archive folder has no country folders inside it: %s", archive), call. = FALSE)
  wanted <- if (is.null(countries) || (length(countries) == 1 && tolower(countries) == "all")) folders else as.character(countries)
  by_lower <- setNames(folders, tolower(folders))
  resolved <- character(0); problems <- character(0)
  for (name in wanted) {
    folder <- .ni_vlookup(by_lower, tolower(trimws(name)))
    if (is.null(folder)) {
      problems <- c(problems, sprintf("  - %s: no folder with this name in the archive.%s", deparse(name), .ni_did_you_mean(name, folders)))
      next
    }
    if (is.null(kw$countries[[folder]]) && is.null(shared)) {
      match_name <- names(kw$countries)[tolower(names(kw$countries)) == tolower(folder)]
      hint <- if (length(match_name)) sprintf(" Your keywords spell it %s; use the folder name %s there.", deparse(match_name[1]), deparse(folder)) else .ni_did_you_mean(folder, names(kw$countries))
      problems <- c(problems, sprintf("  - %s: has no keywords.%s", deparse(folder), hint))
      next
    }
    if (!(folder %in% resolved)) resolved <- c(resolved, folder)
  }
  for (folder in resolved) {
    entry <- if (!is.null(kw$countries[[folder]])) kw$countries[[folder]] else shared
    empty <- groups[!vapply(groups, function(g) length(country_dictionary_terms(entry, g)) > 0, logical(1))]
    if (length(empty)) {
      problems <- c(problems, sprintf("  - %s: no %s keywords (an article must match every group: %s).",
                                      deparse(folder), paste(empty, collapse = " / "), paste(groups, collapse = ", ")))
    }
  }
  if (length(problems)) stop(paste0("Some countries can't be used:\n", paste(problems, collapse = "\n")), call. = FALSE)
  resolved
}

.ni_dictionary_for_selected <- function(kw, countries, groups) {
  shared <- kw$countries[["*"]]
  picked <- list()
  for (c in countries) {
    entry <- if (!is.null(kw$countries[[c]])) kw$countries[[c]] else shared
    picked[[c]] <- .ni_country_dictionary(c, stats::setNames(lapply(groups, function(g) country_dictionary_terms(entry, g)), groups), entry$languages)
  }
  structure(list(countries = picked, schema = kw$schema %||% "", source = kw$source, meta = kw$meta %||% list()), class = "ni_dictionary")
}

.ni_first_last_month <- function(archive, countries, which = c("first", "last")) {
  which <- match.arg(which)
  out <- NULL
  for (c in countries) {
    sites <- list.dirs(file.path(archive, c), full.names = TRUE, recursive = FALSE)
    for (site in sites) {
      months <- basename(list.dirs(site, full.names = FALSE, recursive = FALSE))
      months <- months[grepl(.ni_month_re, months)]
      if (!length(months)) next
      candidate <- if (which == "first") min(months) else max(months)
      if (is.null(out) || (which == "first" && candidate < out) || (which == "last" && candidate > out)) out <- candidate
    }
  }
  out
}

.ni_gdp_how <- c(annual = "each year's value at January, log-linear to the next year",
                 quarterly = "each quarter's value at its first month, log-linear to the next quarter",
                 monthly = "used as is (missing months filled log-linearly)")

#' Everything one [build_index()] call produced
#'
#' An object of class `ni_index_result`, a list with:
#' * `country` -- the country index (one row per country and month); with
#'   `history`, this is the version scored against the history period.
#' * `no_history` -- with `history`: the same months scaled on `start`..`end`
#'   only.
#' * `groups`/`groups_no_history` -- GDP-weighted index for each block of
#'   countries (only if `gdp` was given).
#' * `history` -- the fixed scaling from the history period (only if
#'   `history` was given).
#' * `counts` -- articles and matching articles per newspaper and month.
#' * `keywords` -- the exact keywords used.
#' * `skipped_files` -- article files that could not be read, if any.
#'
#' Use [result_show()], [result_plot()], [result_table()] and [result_save()]
#' to work with it.
#'
#' @name index_result
#' @keywords internal
NULL

#' @export
print.ni_index_result <- function(x, ...) {
  n <- if (nrow(x$country)) length(unique(x$country$country)) else 0
  versions <- if (!is.null(x$history)) " + no history" else ""
  cat(sprintf("<ni_index_result: %d countr%s, %s, %s%s -- use result_show(), result_plot(), result_save(result, folder)>\n",
             n, if (n == 1) "y" else "ies", x$settings$period, x$settings$mode, versions))
  invisible(x)
}

.ni_result_versions <- function(result, version = "both") {
  key <- tolower(gsub("[_-]", " ", trimws(version)))
  if (!key %in% c("both", "all", "history", "with history", "no history", "without history")) {
    stop('version must be "history", "no history" or "both".', call. = FALSE)
  }
  period <- result$settings$period
  if (is.null(result$history)) {
    if (key %in% c("history", "with history")) stop("This result has no history version: run build_index with history=c(start, end).", call. = FALSE)
    return(list(list(key = "no_history", label = sprintf("no history (scaled on %s)", period),
                    data = result$country, groups = result$groups)))
  }
  out <- list()
  if (key %in% c("both", "all", "history", "with history")) {
    out[[length(out) + 1]] <- list(key = "history", label = sprintf("with history %s..%s", result$history$start, result$history$end),
                                   data = result$country, groups = result$groups)
  }
  if (key %in% c("both", "all", "no history", "without history")) {
    out[[length(out) + 1]] <- list(key = "no_history", label = sprintf("no history (scaled on %s)", period),
                                   data = result$no_history, groups = result$groups_no_history)
  }
  out
}

.ni_result_wide <- function(result, table) {
  if (is.null(table) || !nrow(table)) return(data.frame())
  value <- result$measure
  wide <- stats::reshape(table[c("year_month", "country", value)], idvar = "year_month", timevar = "country", direction = "wide")
  names(wide) <- sub(paste0("^", value, "\\."), "", names(wide))
  wide <- wide[order(wide$year_month), , drop = FALSE]
  rownames(wide) <- wide$year_month
  wide$year_month <- NULL
  round(wide, 2)
}

#' The country index as one column per country
#' @param result An `ni_index_result`.
#' @param which `"history"` (default if present) or `"no_history"`.
#' @return A wide data frame, one row per month, one column per country.
#' @export
result_wide <- function(result, which = NULL) {
  which <- which %||% if (!is.null(result$history)) "history" else "no_history"
  table <- if (identical(which, "history")) result$country else (result$no_history %||% result$country)
  .ni_result_wide(result, table)
}

#' One row per country (and version): months, latest value, average, highest month
#' @param result An `ni_index_result`.
#' @param version `"history"`, `"no history"` or `"both"` (default).
#' @return A data frame.
#' @export
result_table <- function(result, version = "both") {
  versions <- .ni_result_versions(result, version)
  v <- result$measure
  rows <- list()
  for (item in versions) {
    data <- item$data
    if (is.null(data) || !nrow(data)) next
    for (name in sort(unique(data$country))) {
      g <- data[data$country == name, , drop = FALSE]
      g <- g[order(g$year_month), , drop = FALSE]
      peak <- g[which.max(g[[v]]), ]
      row <- data.frame(country = name, stringsAsFactors = FALSE)
      if (length(versions) > 1) row$version <- strsplit(item$label, " \\(")[[1]][1]
      row$months <- nrow(g); row$from <- g$year_month[1]; row$to <- g$year_month[nrow(g)]
      row[[paste0("latest_", v)]] <- round(g[[v]][nrow(g)], 1)
      row$average <- round(mean(g[[v]]), 1)
      row$highest <- round(peak[[v]], 1)
      row$highest_in <- peak$year_month
      rows[[length(rows) + 1]] <- row
    }
  }
  if (!length(rows)) return(data.frame())
  out <- do.call(rbind, rows)
  out[order(out$country), , drop = FALSE]
}

#' Print a short summary and the latest months of the index
#' @param result An `ni_index_result`.
#' @param months Number of trailing months to show (default 6).
#' @param version `"history"`, `"no history"` or `"both"` (default).
#' @return `result`, invisibly.
#' @export
result_show <- function(result, months = 6, version = "both") {
  cat(sprintf("%s index | %s | %s\n", result$measure, result$settings$period, paste(result$settings$countries, collapse = ", ")))
  for (item in .ni_result_versions(result, version)) {
    cat(sprintf("\n=== %s ===\n", toupper(item$label)))
    if (is.null(item$data) || !nrow(item$data)) {
      cat("No index values: no newspaper had enough months to be scaled.\n")
      next
    }
    print(result_table(result, sub("_", " ", item$key)), row.names = FALSE)
    cat(sprintf("\nLast %d months:\n", months))
    wide <- .ni_result_wide(result, item$data)
    print(utils::tail(wide, months))
    if (!is.null(item$groups) && !nrow(item$groups)) {
      cat(sprintf("\nGroup %s: none (each country needs 2+ months with a changing index in the scaling period).\n", result$measure))
    } else if (!is.null(item$groups)) {
      latest <- item$groups[order(item$groups$year_month), ]
      latest <- do.call(rbind, lapply(split(latest, latest$group), utils::tail, 1))
      cat(sprintf("\nGroup %s (latest month):\n", result$measure))
      print(latest[c("group", "year_month", "index", "n_countries")], row.names = FALSE)
    }
  }
  if (nrow(result$skipped_files)) {
    cat(sprintf("\nNote: %d article file(s) could not be read and were skipped (see result$skipped_files).\n", nrow(result$skipped_files)))
  }
  invisible(result)
}

#' Line chart, one colour per country
#' @param result An `ni_index_result`.
#' @param version `"history"`, `"no history"` or `"both"` (default).
#' @return A `ggplot` object.
#' @export
result_plot <- function(result, version = "both") {
  .ni_require_ggplot2("result_plot")
  versions <- .ni_result_versions(result, version)
  parts <- list()
  for (item in versions) {
    if (is.null(item$data) || !nrow(item$data)) next
    d <- item$data
    d$.version <- strsplit(item$label, " \\(")[[1]][1]
    parts[[length(parts) + 1]] <- d
  }
  combined <- do.call(rbind, parts)
  v <- result$measure
  p <- ggplot2::ggplot(combined, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[[v]],
                                              color = ggplot2::.data[["country"]], group = interaction(ggplot2::.data[["country"]], ggplot2::.data[[".version"]])))
  if (length(versions) > 1) p <- p + ggplot2::geom_line(ggplot2::aes(linetype = ggplot2::.data[[".version"]]))
  else p <- p + ggplot2::geom_line()
  p + ggplot2::geom_hline(yintercept = 100, color = "grey50", linetype = "dotted") +
    ggplot2::labs(x = NULL, y = sprintf("%s index", v), title = result$settings$dashboard_title %||% result$settings$title) +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#: What result_save() can write; the default is the first two.
.ni_result_files <- c("excel", "csv", "chart", "dashboard", "history")

#' Save the results to a folder
#'
#' `files` -- what to write (default: Excel): `"excel"` one workbook, one
#' sheet per table; `"csv"` the same tables as separate CSV files; `"chart"`
#' the main chart as a PNG image; `"dashboard"` a self-contained offline
#' HTML dashboard. `"all"` writes all of them. `version`:
#' `"history"` also writes `history.json`.
#'
#' Use [dashboard_build()] or [dashboard_write()] for an offline HTML dashboard.
#'
#' @param result An `ni_index_result`.
#' @param folder Output directory (default `"<prefix>_results"`).
#' @param files Character vector, or `"all"` (default `c("excel")`).
#' @param version `"history"`, `"no history"` or `"both"` (default).
#' @return `folder`, invisibly.
#' @export
result_save <- function(result, folder = NULL, files = "excel", version = "both") {
  choice <- if (identical(files, "all")) setdiff(.ni_result_files, "history") else files
  unknown <- setdiff(choice, .ni_result_files)
  if (length(unknown)) stop(sprintf("files can be %s or 'all' (got %s).", paste(sprintf('"%s"', .ni_result_files), collapse = ", "), paste(unknown, collapse = ", ")), call. = FALSE)
  out <- folder %||% sprintf("%s_results", tolower(result$measure))
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  pre <- tolower(result$measure)
  written <- character(0)
  versions <- .ni_result_versions(result, version)

  tables <- list(summary = result_table(result, version))
  for (item in versions) {
    tables[[paste0(pre, "_", item$key)]] <- .ni_result_wide(result, item$data)
    tables[[paste0(pre, "_", item$key, "_long")]] <- item$data
    if (!is.null(item$groups)) tables[[paste0("groups_", item$key)]] <- item$groups
  }
  tables$newspaper_counts <- result$counts
  tables$keywords_used <- result$keywords
  tables$settings <- .ni_settings_table(result)
  if (nrow(result$skipped_files)) tables$skipped_files <- result$skipped_files

  if ("excel" %in% choice) {
    if (requireNamespace("openxlsx", quietly = TRUE)) {
      path <- file.path(out, sprintf("%s_results.xlsx", pre))
      openxlsx::write.xlsx(tables, path, overwrite = TRUE)
      written <- c(written, basename(path))
    } else {
      message("Excel needs the openxlsx package (install.packages(\"openxlsx\")); writing CSV files instead.")
      choice <- c(choice, "csv")
    }
  }
  if ("csv" %in% choice) {
    for (name in names(tables)) {
      path <- file.path(out, paste0(name, ".csv"))
      utils::write.csv(tables[[name]], path, row.names = grepl(paste0("^", pre, "_"), name) && !grepl("_long$", name))
      written <- c(written, basename(path))
    }
  }
  if ("chart" %in% choice) {
    if (requireNamespace("ggplot2", quietly = TRUE)) {
      path <- file.path(out, sprintf("%s_chart.png", pre))
      ggplot2::ggsave(path, plot = result_plot(result, version), width = 10, height = 5, dpi = 150)
      written <- c(written, basename(path))
    } else {
      message("The chart needs the ggplot2 package (install.packages(\"ggplot2\")).")
    }
  }
  if ("dashboard" %in% choice) {
    path <- file.path(out, sprintf("%s_dashboard.html", pre))
    dashboard_write(result, path, version = version)
    written <- c(written, basename(path))
  }
  if ("history" %in% choice && !is.null(result$history)) {
    path <- file.path(out, "history.json")
    history_save(result$history, path)
    written <- c(written, basename(path))
  }
  message(sprintf("Saved to %s:", normalizePath(out, mustWork = FALSE)))
  for (name in unique(written)) message(sprintf("  %s", name))
  invisible(out)
}

.ni_settings_table <- function(result) {
  s <- result$settings
  rows <- list(
    c("capenewsindex version", as.character(utils::packageVersion("capenewsindex"))),
    c("index", s$index %||% ""),
    c("keyword groups", paste(s$keyword_groups %||% character(0), collapse = ", ")),
    c("period", s$period %||% ""),
    c("mode", s$mode %||% ""),
    c("rules", s$rules_detail %||% s$rules %||% "legacy"),
    c("GDP", if (!is.null(s$gdp_frequency)) sprintf("%s, %s", s$gdp_frequency, s$gdp_periods %||% "") else "none"),
    c("countries", paste(s$countries %||% character(0), collapse = ", ")),
    c("archive", s$archive %||% "")
  )
  for (g in names(s$groups %||% list())) rows[[length(rows) + 1]] <- c(paste0("group: ", g), paste(s$groups[[g]], collapse = ", "))
  out <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(out) <- c("setting", "value")
  out
}

.ni_blocks <- function(groups, selected, with_gdp, verbose) {
  wanted <- if (is.null(groups)) list(`All countries` = selected) else stats::setNames(lapply(groups, as.character), names(groups))
  in_run <- setNames(selected, tolower(trimws(selected)))
  blocks <- list(); not_in_run <- character(0); no_gdp <- character(0)
  for (name in names(wanted)) {
    members <- wanted[[name]]
    kept <- character(0)
    for (c in members) {
      folder <- .ni_vlookup(in_run, tolower(trimws(c)))
      if (is.null(folder)) not_in_run <- union(not_in_run, c)
      else if (!(folder %in% with_gdp)) no_gdp <- union(no_gdp, folder)
      else kept <- c(kept, folder)
    }
    if (length(kept)) blocks[[name]] <- kept
  }
  no_gdp <- union(no_gdp, setdiff(selected, with_gdp))
  if (length(no_gdp)) {
    .ni_say(verbose, sprintf("  Note: no GDP for %s -- left out of the group index.", paste(sort(no_gdp), collapse = ", ")))
  }
  if (length(not_in_run)) {
    .ni_say(verbose, sprintf("  Note: not in this run, so left out of the groups: %s.", paste(sort(not_in_run), collapse = ", ")))
  }
  if (!length(blocks)) stop("None of the group countries are in this run with GDP data, so no group index can be built.", call. = FALSE)
  list(blocks = blocks, no_gdp = sort(no_gdp))
}

#' Build an EPU-type index from a scraped-article archive in one call
#'
#' Uses Python's CAPEnewsindex to calculate the index and write any requested
#' output. Install it with `python -m pip install CAPEnewsindex`. Set
#' `options(capenewsindex.python = "path/to/python")` to select the interpreter.
#' For the standalone R implementation, set `options(capenewsindex.engine = "r")`.
#'
#' @param archive Path to the archive (`<archive>/<country>/<newspaper>/<YYYY-MM>/articles_*.csv(.gz)`).
#' @param keywords Your keywords: an `.xlsx`/`.csv` sheet, a `.txt`/`.json`
#'   file, or an R list. [keywords_template()] writes a template to start from.
#' @param countries One country, a character vector, or `"all"` (default).
#' @param start,end First and last month, `"YYYY-MM"`. Left out, they are the
#'   first and latest month found in the archive.
#' @param history Leave out for an index scaled on `start`..`end` itself (no
#'   history). Give `c(start, end)` to scale on that period and score
#'   `start`..`end` against it (both versions are returned); or reuse a
#'   history `.json` file (a path), or an already-fitted `ni_history` object.
#' @param index The keyword groups an article must all contain, 2+ (default
#'   `c("economic", "policy", "uncertainty")`, i.e. EPU).
#' @param name Your acronym for the index (default: initials of the groups).
#' @param gdp Your GDP file (CSV/Excel path) or data frame: needed for group
#'   indices (`result$groups`).
#' @param gdp_names Named character vector renaming countries to match the archive.
#' @param gdp_frequency `"auto"` (default), `"annual"`, `"quarterly"` or `"monthly"`.
#' @param groups The blocks to build: `list("Block" = c(countries))`. Needs `gdp`.
#' @param title The dashboard/chart heading (default: automatic).
#' @param output A folder to save the results in straight away. The Python
#'   engine resolves relative output folders next to the running R script,
#'   or in the working directory for an interactive session.
#' @param files What to write to `output` (Python default: dashboard and Excel).
#' @param verbose Print progress to the console (default `TRUE`).
#' @param rules `"cape"` (default) or `"legacy"` (see [rules]).
#' @param workers Number of parallel file-reading workers. `NULL` lets Python
#'   use the available cores. The R engine defaults to one worker.
#' @param cache `TRUE` for the default Python cache, `FALSE` to disable it,
#'   or a cache path. The R engine defaults to `FALSE`.
#' @return An `ni_index_result` object.
#' @export
build_index <- function(archive, keywords, countries = "all", start = NULL, end = NULL, history = NULL,
                        index = c("economic", "policy", "uncertainty"), name = NULL, gdp = NULL,
                        gdp_names = NULL, gdp_frequency = "auto", groups = NULL, title = NULL,
                        output = NULL, files = c("dashboard", "excel"), verbose = TRUE, rules = "cape",
                        workers = NULL, cache = TRUE) {
  args <- list(
    archive = archive, keywords = keywords, countries = countries, start = start, end = end,
    history = history, index = index, name = name, gdp = gdp, gdp_names = gdp_names,
    gdp_frequency = gdp_frequency, groups = groups, title = title, output = output,
    files = files, verbose = verbose, rules = rules, workers = workers, cache = cache
  )
  engine <- match.arg(getOption("capenewsindex.engine", "python"), c("python", "r"))
  if (engine == "r") {
    if (missing(files)) args$files <- "excel"
    if (missing(cache)) args$cache <- FALSE
    return(do.call(.ni_build_index_r, args))
  }
  .ni_build_index_python(args)
}

.ni_build_index_r <- function(archive, keywords, countries, start, end, history, index, name,
                              gdp, gdp_names, gdp_frequency, groups, title, output, files,
                              verbose, rules, workers, cache) {
  t0 <- Sys.time()
  rules <- rules_check(rules)

  if (!is.null(groups) && is.null(gdp)) {
    .ni_say(verbose, "Note: groups need a GDP file (gdp=...), so the group index is skipped.")
    groups <- NULL
  }
  if (!is.null(groups) && (!is.list(groups) || !length(groups) || !all(vapply(groups, function(v) length(v) > 0, logical(1))))) {
    stop('groups must be a named list of country vectors, e.g. list(`Euro area` = c("Germany", "France")).', call. = FALSE)
  }

  if (!dir.exists(archive)) stop(sprintf("Archive folder not found: %s\nCheck the path.", archive), call. = FALSE)
  name <- if (!is.null(name) && nzchar(trimws(name))) name else NULL
  spec <- .ni_index_spec(index, name)
  measure <- spec$label; auto_title <- spec$title; required <- spec$groups

  kw <- dictionary_read(keywords)
  selected <- .ni_resolve_run_countries(archive, countries, kw, required)
  kw <- .ni_dictionary_for_selected(kw, selected, required)

  if (is.null(start)) {
    start <- .ni_first_last_month(archive, selected, "first")
    if (is.null(start)) stop(sprintf("No YYYY-MM month folders found for %s under %s", paste(selected, collapse = ", "), archive), call. = FALSE)
  }
  start <- .ni_check_month(start, "start")
  if (is.null(end)) {
    end <- .ni_first_last_month(archive, selected, "last")
    if (is.null(end)) stop(sprintf("No YYYY-MM month folders found for %s under %s", paste(selected, collapse = ", "), archive), call. = FALSE)
  }
  end <- .ni_check_month(end, "end")

  weights_tbl <- NULL; gdp_info <- NULL
  if (!is.null(gdp)) {
    weights_tbl <- aggregate_monthly_gdp(gdp, end = end, aliases = gdp_names, frequency = gdp_frequency)
    periods <- attr(weights_tbl, "periods")
    gdp_info <- list(frequency = attr(weights_tbl, "frequency"), first = periods[1], last = periods[2],
                     countries = attr(weights_tbl, "countries"))
  }
  if (start > end) stop(sprintf("start (%s) is after end (%s).", start, end), call. = FALSE)

  fixed <- NULL
  windows <- list(c(start, end))
  if (inherits(history, "ni_history")) {
    fixed <- history
  } else if (is.character(history) && length(history) == 1 && grepl("\\.json$", history, ignore.case = TRUE)) {
    if (!file.exists(history)) stop(sprintf("History file not found: %s", history), call. = FALSE)
    fixed <- history_load(history)
  } else if (!is.null(history)) {
    if (length(history) != 2) stop('history must be a period like c("2015-01", "2024-12") or a saved history .json file.', call. = FALSE)
    b_start <- .ni_check_month(history[1], "history start"); b_end <- .ni_check_month(history[2], "history end")
    if (b_start > b_end) stop(sprintf("history start (%s) is after history end (%s).", b_start, b_end), call. = FALSE)
    windows[[2]] <- c(b_start, b_end)
  }

  mode <- if (is.null(history)) "no history" else if (!is.null(fixed) && (inherits(history, "ni_history") || grepl("\\.json$", as.character(history)[1], ignore.case = TRUE))) {
    sprintf("history %s..%s (saved)", fixed$start, fixed$end)
  } else sprintf("history %s..%s", windows[[2]][1], windows[[2]][2])

  .ni_say(verbose, sprintf("capenewsindex %s | %s | %d countr%s | %s..%s | %s",
                           utils::packageVersion("capenewsindex"), measure, length(selected),
                           if (length(selected) == 1) "y" else "ies", start, end, mode))
  .ni_say(verbose, sprintf("Rules: %s", rules_describe(rules)))
  source_note <- if (!is.null(kw$source)) sprintf(" from %s", basename(kw$source)) else ""
  .ni_say(verbose, sprintf("Keywords%s (%s):", source_note, paste(required, collapse = " / ")))
  for (c in selected) {
    e <- kw$countries[[c]]
    sizes <- paste(sprintf("%4d", vapply(required, function(g) length(country_dictionary_terms(e, g)), integer(1))), collapse = " / ")
    .ni_say(verbose, sprintf("  %-24s %s", c, sizes))
  }
  if (!is.null(gdp_info)) {
    .ni_say(verbose, sprintf("GDP: %s, %s..%s, %d countries -- %s; last value held flat to %s",
                             gdp_info$frequency, gdp_info$first, gdp_info$last, gdp_info$countries,
                             .ni_gdp_how[[gdp_info$frequency]], end))
  }
  .ni_say(verbose, "Reading articles ...")

  progress <- if (verbose) function(msg) message(paste0("  ", msg)) else NULL
  read_windows <- windows
  if (!is.null(fixed) && !is.null(gdp)) read_windows <- c(read_windows, list(c(fixed$start, fixed$end)))

  counts <- index_count_archive(archive, kw, countries = selected, windows = read_windows,
                                progress = progress, groups = required, rules = rules,
                                workers = workers, cache = cache)
  counts_window <- index_count_archive(archive, kw, countries = selected, windows = list(c(start, end)),
                                       progress = NULL, groups = required, rules = rules,
                                       workers = workers, cache = cache)

  no_history <- index_compute_index(counts_window, start, end)
  country <- no_history; scored_all <- NULL
  if (!is.null(history)) {
    if (is.null(fixed)) {
      fresh <- index_count_archive(archive, kw, countries = selected, windows = windows, groups = required,
                                   rules = rules, workers = workers, cache = cache)
      fixed <- index_fit_history(fresh, windows[[2]][1], windows[[2]][2], dictionary_fingerprint = dictionary_fingerprint(kw))
      scoring_counts <- fresh
    } else {
      if (nzchar(fixed$dictionary_fingerprint) && !identical(fixed$dictionary_fingerprint, dictionary_fingerprint(kw))) {
        .ni_say(verbose, "  Note: this history was fitted with different keywords than the ones used now.")
      }
      scoring_counts <- counts_window
    }
    country <- index_score(scoring_counts, fixed)
    country <- country[country$year_month >= start & country$year_month <= end, , drop = FALSE]
    rownames(country) <- NULL
    scored_all <- index_score(counts, fixed)
  }

  for (c in selected) {
    cw <- counts_window[counts_window$country == c, , drop = FALSE]
    e <- country[country$country == c, , drop = FALSE]
    .ni_say(verbose, sprintf("  %-24s %3d newspapers  %10s articles  %8s %s  %4d months",
                             c, length(unique(cw$site)), format(sum(cw$all_articles), big.mark = ","),
                             format(sum(cw$epu_articles), big.mark = ","), measure, nrow(e)))
  }
  no_index <- setdiff(selected, unique(country$country))
  if (length(no_index)) {
    .ni_say(verbose, sprintf("  Note: no index for %s -- no newspaper had 2+ months with a changing %s share in the scaling period.",
                             paste(no_index, collapse = ", "), measure))
  }

  group_out <- NULL; group_nb <- NULL; blocks <- list(); no_gdp <- character(0)
  if (!is.null(weights_tbl)) {
    bl <- .ni_blocks(groups, selected, unique(weights_tbl$country), verbose)
    blocks <- bl$blocks; no_gdp <- bl$no_gdp
    missing_rule <- if (identical(rules, "cape")) "neutral" else "drop"
    grouped <- function(series, a, b, w) {
      series_named <- series; series_named[[measure]] <- series_named$EPU
      r <- aggregate_index(series_named, w, groups = blocks, value = measure, history_start = a, history_end = b, missing = missing_rule)
      r[r$year_month >= start & r$year_month <= end, , drop = FALSE]
    }
    group_nb <- grouped(no_history, start, end, weights_tbl)
    if (!is.null(fixed)) {
      w_hist <- if (identical(rules, "cape")) aggregate_freeze_weights_after(weights_tbl, fixed$end) else weights_tbl
      group_out <- grouped(scored_all, fixed$start, fixed$end, w_hist)
    } else {
      group_out <- group_nb
    }
  }

  hint <- sprintf("  Next: result_show(result), result_plot(result)%s", if (is.null(output)) ', result_save(result, "folder")' else "")
  .ni_say(verbose, sprintf("Done in %.1fs%s.\n%s", as.numeric(difftime(Sys.time(), t0, units = "secs")),
                           if (!is.null(history)) " (with and without history)" else "", hint))

  rename_measure <- function(table) {
    if (is.null(table)) return(NULL)
    names(table)[names(table) == "EPU"] <- measure
    table
  }

  result <- structure(list(
    country = rename_measure(country),
    no_history = if (!is.null(history)) rename_measure(no_history) else NULL,
    groups = group_out,
    groups_no_history = if (!is.null(history)) group_nb else NULL,
    counts = { cn <- counts; names(cn)[names(cn) == "epu_articles"] <- paste0(tolower(measure), "_articles"); cn },
    settings = list(archive = archive, countries = selected, period = sprintf("%s..%s", start, end), mode = mode,
                    index = measure, title = auto_title, keyword_groups = required, groups = blocks, no_gdp = no_gdp,
                    rules = rules, rules_detail = rules_describe(rules),
                    gdp_frequency = if (!is.null(gdp_info)) gdp_info$frequency else NULL,
                    gdp_periods = if (!is.null(gdp_info)) sprintf("%s..%s", gdp_info$first, gdp_info$last) else NULL,
                    dashboard_title = if (!is.null(title) && nzchar(trimws(title))) trimws(title) else NULL),
    history = fixed,
    keywords = dictionary_to_table(kw, groups = required),
    skipped_files = data.frame(country = character(0), year_month = character(0), file = character(0), error = character(0)),
    measure = measure
  ), class = "ni_index_result")

  if (!is.null(output)) result_save(result, output, files = files)
  result
}
