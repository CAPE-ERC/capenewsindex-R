#' One-call charting for a result table, via ggplot2
#'
#' Operates on a result table as returned by [run_index()], [index_score()],
#' [index_compute_index()] or [index_score_windows()]: `country`,
#' `year_month`, an index column (detected via [index_value_column()]).
#'
#' \pkg{ggplot2} is this module's dependency, but only an *optional* one of
#' the package -- loading this package never requires it, only actually
#' calling one of these functions does (install with
#' `install.packages("ggplot2")`).
#'
#' @name plot
#' @keywords internal
NULL

.ni_require_ggplot2 <- function(fn_name) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop(sprintf("%s() requires the ggplot2 package -- install with: install.packages(\"ggplot2\")", fn_name), call. = FALSE)
  }
}

#' One line/bar/area per country, zero configuration
#'
#' @param result A result table.
#' @param kind `"line"` (default), `"bar"` or `"area"`.
#' @return A `ggplot` object.
#' @export
plot_index <- function(result, kind = "line") {
  .ni_require_ggplot2("plot_index")
  if (!kind %in% c("line", "bar", "area")) stop(sprintf("unknown kind %s; use 'line', 'bar', or 'area'", deparse(kind)), call. = FALSE)
  value <- index_value_column(result)
  p <- ggplot2::ggplot(result, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[[value]],
                                            color = ggplot2::.data[["country"]], group = ggplot2::.data[["country"]]))
  p <- p + if (kind == "line") ggplot2::geom_line()
  else if (kind == "area") ggplot2::geom_area(ggplot2::aes(fill = ggplot2::.data[["country"]]), alpha = 0.4, position = "identity")
  else ggplot2::geom_col(ggplot2::aes(fill = ggplot2::.data[["country"]]), position = "dodge", alpha = 0.7)
  p + ggplot2::labs(x = "year_month", y = value, title = sprintf("%s by country", value)) +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Line chart for a chosen set of countries
#'
#' @param result A result table.
#' @param countries Optional character vector limiting which countries are shown.
#' @return A `ggplot` object.
#' @export
plot_compare <- function(result, countries = NULL) {
  .ni_require_ggplot2("plot_compare")
  value <- index_value_column(result)
  data <- if (!is.null(countries)) result[result$country %in% countries, , drop = FALSE] else result
  ggplot2::ggplot(data, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[[value]],
                                     color = ggplot2::.data[["country"]], group = ggplot2::.data[["country"]])) +
    ggplot2::geom_line() + ggplot2::geom_point(size = 0.8) +
    ggplot2::labs(x = "year_month", y = value, title = sprintf("%s: country comparison", value)) +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' One line per group index (GDP-weighted blocks)
#'
#' @param groups A group index table (e.g. `result$groups` from [build_index()]).
#' @return A `ggplot` object.
#' @export
plot_regions <- function(groups) {
  .ni_require_ggplot2("plot_regions")
  ggplot2::ggplot(groups, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[["index"]],
                                       color = ggplot2::.data[["group"]], group = ggplot2::.data[["group"]])) +
    ggplot2::geom_line() +
    ggplot2::labs(x = "year_month", y = "index", title = "Group index by block") +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Country x month heatmap of the index
#'
#' @param result A result table.
#' @return A `ggplot` object.
#' @export
plot_heatmap <- function(result) {
  .ni_require_ggplot2("plot_heatmap")
  value <- index_value_column(result)
  ggplot2::ggplot(result, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[["country"]], fill = ggplot2::.data[[value]])) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_viridis_c(option = "C") +
    ggplot2::labs(x = "year_month", y = NULL, fill = value, title = sprintf("%s heatmap", value)) +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Bar chart ranking countries at one month
#'
#' @param result A result table.
#' @param month The `"YYYY-MM"` month to rank.
#' @return A `ggplot` object.
#' @export
plot_rank <- function(result, month) {
  .ni_require_ggplot2("plot_rank")
  value <- index_value_column(result)
  rows <- result[result$year_month == month, , drop = FALSE]
  rows <- rows[order(-rows[[value]]), , drop = FALSE]
  rows$country <- factor(rows$country, levels = rev(rows$country))
  ggplot2::ggplot(rows, ggplot2::aes(x = ggplot2::.data[[value]], y = ggplot2::.data[["country"]])) +
    ggplot2::geom_col(fill = "#4C78A8") +
    ggplot2::labs(x = value, y = NULL, title = sprintf("%s ranking, %s", value, month)) +
    ggplot2::theme_minimal()
}

#' Rolling-average chart, one line per country
#'
#' @param result A result table.
#' @param window Trailing-average window in months (default 3).
#' @return A `ggplot` object.
#' @export
plot_rolling <- function(result, window = 3) {
  .ni_require_ggplot2("plot_rolling")
  smoothed <- smooth_index(result, window = window)
  value <- paste0(index_value_column(result), "_smoothed")
  ggplot2::ggplot(smoothed, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[[value]],
                                        color = ggplot2::.data[["country"]], group = ggplot2::.data[["country"]])) +
    ggplot2::geom_line() +
    ggplot2::labs(x = "year_month", y = value, title = sprintf("%d-month rolling average", window)) +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Distribution of the index across months, one box/violin per country
#'
#' @param result A result table.
#' @param kind `"box"` (default) or `"violin"`.
#' @return A `ggplot` object.
#' @export
plot_distribution <- function(result, kind = "box") {
  .ni_require_ggplot2("plot_distribution")
  if (!kind %in% c("box", "violin")) stop(sprintf("unknown kind %s; use 'box' or 'violin'", deparse(kind)), call. = FALSE)
  value <- index_value_column(result)
  p <- ggplot2::ggplot(result, ggplot2::aes(x = ggplot2::.data[["country"]], y = ggplot2::.data[[value]]))
  p <- p + if (kind == "box") ggplot2::geom_boxplot() else ggplot2::geom_violin()
  p + ggplot2::labs(x = NULL, y = value, title = sprintf("%s distribution by country", value)) +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Stacked area chart of article counts (components of the index)
#'
#' @param counts A counts table (e.g. `result$counts` from [build_index()]).
#' @return A `ggplot` object.
#' @export
plot_components <- function(counts) {
  .ni_require_ggplot2("plot_components")
  value_col <- intersect(c("epu_articles", names(counts)[grepl("_articles$", names(counts))]), names(counts))[1]
  agg <- aggregate(counts[[value_col]], by = list(country = counts$country, year_month = counts$year_month), FUN = sum)
  names(agg)[3] <- value_col
  ggplot2::ggplot(agg, ggplot2::aes(x = ggplot2::.data[["year_month"]], y = ggplot2::.data[[value_col]], fill = ggplot2::.data[["country"]])) +
    ggplot2::geom_area(position = "stack") +
    ggplot2::labs(x = "year_month", y = value_col, title = "Matching articles by country") +
    ggplot2::theme_minimal() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Plot frozen history standard deviations by newspaper
#'
#' @param history A `ni_history` object returned by [index_fit_history()].
#' @return A `ggplot` object.
#' @export
plot_history <- function(history) {
  if (is.null(history$sigma) || !length(history$sigma)) {
    stop("history must contain per-country newspaper sigma values.", call. = FALSE)
  }
  rows <- do.call(rbind, lapply(names(history$sigma), function(country) {
    sigma <- history$sigma[[country]]
    if (!length(sigma)) return(NULL)
    data.frame(country = country, site = names(sigma), sigma = as.numeric(sigma),
               stringsAsFactors = FALSE)
  }))
  if (is.null(rows) || !nrow(rows)) {
    stop("history has no retained newspaper sigma values to plot.", call. = FALSE)
  }
  .ni_require_ggplot2("plot_history")
  rows$label <- paste(rows$country, rows$site, sep = ": ")
  ggplot2::ggplot(rows, ggplot2::aes(x = stats::reorder(ggplot2::.data$label, ggplot2::.data$sigma),
                                     y = ggplot2::.data$sigma, fill = ggplot2::.data$country)) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(x = "country: site", y = "sigma",
                  title = sprintf("History sigma (%s..%s)", history$start, history$end)) +
    ggplot2::theme_minimal()
}

#' Compare one country's index with an external monthly series
#'
#' `external_series` can be a data frame whose first two columns are the
#' month (`"YYYY-MM"`) and numeric value, or a named numeric vector whose
#' names are months. The external series is linearly mapped to the index
#' scale and shown on a secondary axis.
#'
#' @param result A result table containing exactly one country.
#' @param external_series A two-column data frame or month-named numeric vector.
#' @return A `ggplot` object.
#' @export
plot_correlation <- function(result, external_series) {
  if (!"country" %in% names(result) || !"year_month" %in% names(result)) {
    stop("result must contain country and year_month columns.", call. = FALSE)
  }
  country_names <- sort(unique(as.character(result$country)))
  if (length(country_names) != 1L) {
    stop(sprintf("plot_correlation() needs a single-country result, got %d; filter result first.",
                 length(country_names)), call. = FALSE)
  }
  value <- index_value_column(result)
  if (is.data.frame(external_series) && ncol(external_series) >= 2L) {
    external <- data.frame(
      year_month = as.character(external_series[[1L]]),
      value = external_series[[2L]],
      stringsAsFactors = FALSE
    )
  } else if (is.numeric(external_series) && !is.null(names(external_series))) {
    external <- data.frame(
      year_month = names(external_series),
      value = unname(external_series),
      stringsAsFactors = FALSE
    )
  } else {
    stop("external_series must be a two-column data frame or a named numeric vector.",
         call. = FALSE)
  }
  if (!is.numeric(external$value) || anyNA(external$year_month) ||
      any(!grepl("^\\d{4}-(0[1-9]|1[0-2])$", external$year_month))) {
    stop("external_series must contain YYYY-MM months and numeric values.", call. = FALSE)
  }
  rows <- result[order(result$year_month), , drop = FALSE]
  external <- external[order(external$year_month), , drop = FALSE]
  if (!nrow(rows) || !nrow(external) || any(!is.finite(rows[[value]])) ||
      any(!is.finite(external$value))) {
    stop("result and external_series must each contain finite numeric values.", call. = FALSE)
  }
  .ni_require_ggplot2("plot_correlation")

  index_range <- range(rows[[value]])
  external_range <- range(external$value)
  if (diff(index_range) == 0) index_range <- index_range + c(-0.5, 0.5)
  scale <- if (diff(external_range) == 0) 1 else diff(index_range) / diff(external_range)
  offset <- mean(index_range) - mean(external_range) * scale
  plot_rows <- data.frame(
    year_month = rows$year_month,
    series = country_names,
    plotted_value = rows[[value]],
    stringsAsFactors = FALSE
  )
  external_rows <- data.frame(
    year_month = external$year_month,
    series = "External",
    plotted_value = external$value * scale + offset,
    stringsAsFactors = FALSE
  )
  combined <- rbind(plot_rows, external_rows)
  ggplot2::ggplot(combined, ggplot2::aes(x = ggplot2::.data$year_month,
                                         y = ggplot2::.data$plotted_value,
                                         color = ggplot2::.data$series,
                                         group = ggplot2::.data$series)) +
    ggplot2::geom_line() +
    ggplot2::scale_y_continuous(
      name = value,
      sec.axis = ggplot2::sec_axis(~ (. - offset) / scale, name = "External")
    ) +
    ggplot2::labs(x = "year_month", color = NULL,
                  title = sprintf("%s %s vs. external series", country_names, value)) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Compose trend, latest-month ranking, and distribution charts
#'
#' Requires the optional `patchwork` package in addition to `ggplot2`.
#'
#' @param result A result table.
#' @return A one-row `patchwork` composition of three `ggplot` objects.
#' @export
plot_dashboard <- function(result) {
  if (!nrow(result) || !"year_month" %in% names(result)) {
    stop("result must contain at least one row and a year_month column.", call. = FALSE)
  }
  .ni_require_ggplot2("plot_dashboard")
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    stop("plot_dashboard() requires the patchwork package -- install with: install.packages(\"patchwork\")",
         call. = FALSE)
  }
  latest_month <- sort(unique(as.character(result$year_month)))[
    length(unique(as.character(result$year_month)))
  ]
  patchwork::wrap_plots(
    plot_index(result),
    plot_rank(result, latest_month),
    plot_distribution(result),
    nrow = 1
  )
}

#' Save a `ggplot` object to a file
#'
#' @param plot A `ggplot` object.
#' @param path Output path (format from the extension, e.g. `.png`, `.pdf`).
#' @param ... Passed through to [ggplot2::ggsave()].
#' @return `path`, invisibly.
#' @export
save_plot <- function(plot, path, ...) {
  .ni_require_ggplot2("save_plot")
  ggplot2::ggsave(path, plot = plot, ...)
  invisible(path)
}

#' A minimal theme tweak applied to the current ggplot2 default
#'
#' @param name `"default"` (minimal theme) or `"dark"`.
#' @return Nothing; called for its side effect on `ggplot2::theme_set()`.
#' @export
theme_index <- function(name = "default") {
  .ni_require_ggplot2("theme_index")
  if (identical(name, "dark")) {
    ggplot2::theme_set(ggplot2::theme_dark())
  } else {
    ggplot2::theme_set(ggplot2::theme_minimal())
  }
  invisible(NULL)
}
