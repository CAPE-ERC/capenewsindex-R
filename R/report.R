#' Turn a result table into something a reader can act on without opening R
#'
#' Operates on a result table as returned by [run_index()], [index_score()],
#' [index_compute_index()] or [index_score_windows()]: `country`,
#' `year_month`, an index column (`EPU`, `TPU`, ... -- detected via
#' [index_value_column()]), plus `M_t`, `mu`, `n_sites` (optionally `window`).
#'
#' @name report
#' @keywords internal
NULL

.ni_biggest_move <- function(rows, value) {
  if (nrow(rows) < 2) return(list(value = NA_real_, month = NA_character_))
  diffs <- abs(diff(rows[[value]]))
  idx <- which.max(diffs)
  list(value = diffs[idx], month = rows$year_month[idx + 1])
}

#' Plain-English multi-line summary, one block per country
#'
#' For each country: first and last index value+month, percent change
#' first-to-last, and the single month with the largest month-over-month
#' absolute change.
#'
#' @param result A result table.
#' @return A single character string (one line per country, newline-joined).
#' @export
summarize_index <- function(result) {
  value <- index_value_column(result)
  lines <- character(0)
  for (country in sort(unique(result$country))) {
    rows <- result[result$country == country, , drop = FALSE]
    rows <- rows[order(rows$year_month), , drop = FALSE]
    first_month <- rows$year_month[1]; first_value <- rows[[value]][1]
    if (nrow(rows) < 2) {
      lines <- c(lines, sprintf("%s: %s was %.1f in %s (only month available).", country, value, first_value, first_month))
      next
    }
    last_month <- rows$year_month[nrow(rows)]; last_value <- rows[[value]][nrow(rows)]
    pct_change <- if (first_value != 0) (last_value - first_value) / first_value * 100.0 else NaN
    direction <- if (last_value >= first_value) "rose" else "fell"
    move <- .ni_biggest_move(rows, value)
    line <- sprintf("%s: %s %s from %.1f (%s) to %.1f (%s), %+.1f%%.",
                    country, value, direction, first_value, first_month, last_value, last_month, pct_change)
    if (!is.na(move$month)) line <- paste0(line, sprintf(" Largest month-over-month move: %.1f points, in %s.", move$value, move$month))
    lines <- c(lines, line)
  }
  paste(lines, collapse = "\n")
}

#' Print the slice of `result` with `year_month` in `[start, end]`
#'
#' @param result A result table.
#' @param start,end Inclusive `"YYYY-MM"` bounds.
#' @return The matching rows (invisibly printed as a side effect too).
#' @export
print_period <- function(result, start, end) {
  window <- result[result$year_month >= start & result$year_month <= end, , drop = FALSE]
  if (!nrow(window)) stop(sprintf("no rows with year_month in [%s, %s] -- check for a typo in the window", start, end), call. = FALSE)
  print(window, row.names = FALSE)
  window
}

#' Per-country min/max/mean/std, plus the biggest month-over-month move
#'
#' @param result A result table.
#' @return A data frame with `country`, `min`, `max`, `mean`, `std`,
#'   `n_months`, `biggest_move`, `biggest_move_month`.
#' @export
describe_index <- function(result) {
  value <- index_value_column(result)
  rows <- list()
  for (country in sort(unique(result$country))) {
    country_rows <- result[result$country == country, , drop = FALSE]
    country_rows <- country_rows[order(country_rows$year_month), , drop = FALSE]
    v <- country_rows[[value]]
    move <- .ni_biggest_move(country_rows, value)
    rows[[length(rows) + 1]] <- data.frame(
      country = country, min = min(v), max = max(v), mean = mean(v),
      std = if (length(v) > 1) .ni_sd_pop(v) else NA_real_, n_months = nrow(country_rows),
      biggest_move = move$value, biggest_move_month = move$month, stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

#' Top-`n` rows of `result`, sorted descending by column `by`
#'
#' @param result A result table.
#' @param n Number of rows (default 5).
#' @param by Column to sort by (default: the detected index column).
#' @return The top `n` rows of `result`.
#' @export
top_index <- function(result, n = 5, by = NULL) {
  by <- by %||% index_value_column(result)
  if (!by %in% names(result)) stop(sprintf("%s is not a column of result; available columns: %s", deparse(by), paste(names(result), collapse = ", ")), call. = FALSE)
  ord <- order(-result[[by]])
  out <- result[ord, , drop = FALSE][seq_len(min(n, nrow(result))), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.ni_markdown_table <- function(table) {
  header <- paste0("| ", paste(names(table), collapse = " | "), " |")
  sep <- paste0("| ", paste(rep("---", ncol(table)), collapse = " | "), " |")
  rows <- apply(table, 1, function(r) paste0("| ", paste(ifelse(is.na(r), "", r), collapse = " | "), " |"))
  paste(c(header, sep, rows), collapse = "\n")
}

#' Reshape `result` from monthly to quarterly or annual averages
#'
#' @param result A result table.
#' @param freq `"Q"` (quarterly, default) or `"A"`/`"Y"` (annual).
#' @return A data frame with `country`, `period` (e.g. `"2024Q1"` or `"2024"`),
#'   and the averaged numeric columns.
#' @export
resample_index <- function(result, freq = "Q") {
  value <- index_value_column(result)
  freq <- toupper(freq)
  if (!freq %in% c("Q", "A", "Y")) stop(sprintf("unsupported freq %s; use 'Q', 'A', or 'Y'", deparse(freq)), call. = FALSE)
  year <- as.integer(substr(result$year_month, 1, 4))
  month <- as.integer(substr(result$year_month, 6, 7))
  period <- if (freq == "Q") sprintf("%dQ%d", year, (month - 1) %/% 3 + 1) else as.character(year)
  value_cols <- intersect(c(value, "M_t", "n_sites"), names(result))
  agg <- aggregate(result[value_cols], by = list(country = result$country, period = period), FUN = mean)
  agg[order(agg$country, agg$period), , drop = FALSE]
}

#' Recompute the 100-mean rescaling against a different reference period
#'
#' Per country, `factor = 100 / mean(value in new_history_period)`, and every
#' value for that country is multiplied by its own factor.
#'
#' @param result A result table.
#' @param new_history_period A `c(start, end)` inclusive `"YYYY-MM"` pair.
#' @return A copy of `result` with the index column replaced.
#' @export
rebase_index <- function(result, new_history_period) {
  value <- index_value_column(result)
  start <- new_history_period[1]; end <- new_history_period[2]
  working <- result
  for (country in unique(working$country)) {
    idx <- which(working$country == country)
    window_idx <- idx[working$year_month[idx] >= start & working$year_month[idx] <= end]
    if (!length(window_idx)) stop(sprintf("%s has no rows in new_history_period [%s, %s]", deparse(country), start, end), call. = FALSE)
    history_mean <- mean(working[[value]][window_idx])
    if (history_mean == 0) stop(sprintf("%s has a zero mean %s in new_history_period [%s, %s] -- cannot rebase", deparse(country), value, start, end), call. = FALSE)
    factor <- 100.0 / history_mean
    working[[value]][idx] <- working[[value]][idx] * factor
  }
  working
}

#' Add a rolling-average smoothed column, per country
#'
#' @param result A result table.
#' @param window Trailing-average window in months (default 3).
#' @return A copy of `result` with a new `<value>_smoothed` column.
#' @export
smooth_index <- function(result, window = 3) {
  if (window < 1) stop(sprintf("window must be >= 1, got %d", window), call. = FALSE)
  value <- index_value_column(result)
  working <- result[order(result$country, result$year_month), , drop = FALSE]
  smoothed <- numeric(nrow(working))
  for (country in unique(working$country)) {
    idx <- which(working$country == country)
    v <- working[[value]][idx]
    smoothed[idx] <- vapply(seq_along(v), function(i) mean(v[max(1, i - window + 1):i]), numeric(1))
  }
  working[[paste0(value, "_smoothed")]] <- smoothed
  working[order(as.integer(rownames(working))), , drop = FALSE]
}

#' Render a minimal one-page report to a file
#'
#' Format is chosen by `path`'s extension: `.html` for an HTML page,
#' `.md`/`.markdown` for Markdown. The report is a title, [summarize_index()]
#' text, and the [describe_index()] table.
#'
#' @param result A result table.
#' @param path Output path (`.html`, `.md` or `.markdown`).
#' @return `path`, invisibly.
#' @export
report_index <- function(result, path) {
  suffix <- tolower(tools::file_ext(path))
  summary_text <- summarize_index(result)
  stats <- describe_index(result)
  name <- index_value_column(result)

  if (suffix == "html") {
    summary_html <- paste(sprintf("<p>%s</p>", strsplit(summary_text, "\n")[[1]]), collapse = "\n")
    stats_html <- .ni_table_to_html(stats)
    content <- paste0(
      "<!doctype html>\n<html><head><meta charset=\"utf-8\"><title>capenewsindex report</title></head>\n",
      "<body>\n<h1>capenewsindex ", name, " report</h1>\n", summary_html, "\n",
      "<h2>Summary statistics</h2>\n", stats_html, "\n</body></html>\n"
    )
  } else if (suffix %in% c("md", "markdown")) {
    content <- paste0("# capenewsindex ", name, " report\n\n", gsub("\n", "\n\n", summary_text),
                      "\n\n## Summary statistics\n\n", .ni_markdown_table(stats), "\n")
  } else {
    stop(sprintf("unsupported report extension %s; use .html, .md, or .markdown", deparse(suffix)), call. = FALSE)
  }
  writeLines(content, path, useBytes = TRUE)
  invisible(path)
}

.ni_table_to_html <- function(table) {
  header <- paste0("<tr>", paste0("<th>", names(table), "</th>", collapse = ""), "</tr>")
  rows <- apply(table, 1, function(r) paste0("<tr>", paste0("<td>", ifelse(is.na(r), "", r), "</td>", collapse = ""), "</tr>"))
  paste0("<table border=\"1\">\n", header, "\n", paste(rows, collapse = "\n"), "\n</table>")
}
