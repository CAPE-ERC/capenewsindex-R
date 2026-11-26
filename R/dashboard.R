.ni_dashboard_escape <- function(value) {
  value <- ifelse(is.na(value), "", as.character(value))
  value <- gsub("&", "&amp;", value, fixed = TRUE)
  value <- gsub("<", "&lt;", value, fixed = TRUE)
  value <- gsub(">", "&gt;", value, fixed = TRUE)
  value <- gsub("\"", "&quot;", value, fixed = TRUE)
  gsub("'", "&#39;", value, fixed = TRUE)
}

.ni_dashboard_table <- function(table, floats = 2L) {
  if (is.null(table) || !is.data.frame(table) || !nrow(table)) {
    return('<p class="note">No data available.</p>')
  }
  cell <- function(value) {
    if (length(value) == 0L || is.na(value)) return("")
    if (is.numeric(value)) value <- format(round(value, floats), trim = TRUE, scientific = FALSE)
    .ni_dashboard_escape(value)
  }
  header <- paste0("<th>", .ni_dashboard_escape(names(table)), "</th>", collapse = "")
  rows <- vapply(seq_len(nrow(table)), function(i) {
    values <- vapply(table, function(column) cell(column[i]), character(1))
    paste0("<tr>", paste0("<td>", values, "</td>", collapse = ""), "</tr>")
  }, character(1))
  paste0('<div class="table-scroll"><table><thead><tr>', header, "</tr></thead><tbody>",
         paste0(rows, collapse = ""), "</tbody></table></div>")
}

.ni_dashboard_series <- function(table, key, value) {
  if (is.null(table) || !is.data.frame(table) || !nrow(table) ||
      !all(c(key, "year_month", value) %in% names(table))) {
    return(list())
  }
  names_found <- sort(unique(as.character(table[[key]])))
  out <- lapply(names_found, function(name) {
    rows <- table[as.character(table[[key]]) == name, , drop = FALSE]
    rows <- rows[order(as.character(rows$year_month)), , drop = FALSE]
    keep <- !is.na(rows[[value]]) & is.finite(rows[[value]])
    lapply(which(keep), function(i) list(as.character(rows$year_month[i]), as.numeric(rows[[value]][i])))
  })
  names(out) <- names_found
  out
}

.ni_dashboard_asset <- function(name) {
  path <- system.file("dashboard", name, package = "capenewsindex")
  if (!nzchar(path)) {
    path <- file.path("inst", "dashboard", name)
  }
  if (!file.exists(path)) {
    stop(sprintf("dashboard asset is missing: %s", name), call. = FALSE)
  }
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

#' Build a self-contained HTML dashboard for an index result
#'
#' The returned page embeds all series and uses local JavaScript and CSS
#' assets, so it can be opened offline without a server.
#'
#' @param result An `ni_index_result` returned by [build_index()].
#' @param months Number of recent months shown in summary tables.
#' @param version `"both"`, `"history"` or `"no history"`.
#' @param title Optional dashboard heading.
#' @return A character string containing the complete HTML document.
#' @export
dashboard_build <- function(result, months = 12L, version = "both", title = NULL) {
  if (!inherits(result, "ni_index_result")) {
    stop("result must be an ni_index_result returned by build_index().", call. = FALSE)
  }
  if (length(months) != 1L || is.na(months) || months < 1 || months != as.integer(months)) {
    stop("months must be a positive whole number.", call. = FALSE)
  }
  versions <- .ni_result_versions(result, version)
  versions <- lapply(versions, function(item) {
    item$label <- paste0(toupper(substr(item$label, 1L, 1L)), substring(item$label, 2L))
    item
  })
  data <- lapply(versions, function(item) {
    list(
      countries = .ni_dashboard_series(item$data, "country", result$measure),
      groups = .ni_dashboard_series(item$groups, "group", "index")
    )
  })
  names(data) <- vapply(versions, `[[`, character(1), "key")

  country_names <- sort(unique(unlist(lapply(data, function(x) names(x$countries)), use.names = FALSE)))
  group_names <- sort(unique(unlist(lapply(data, function(x) names(x$groups)), use.names = FALSE)))
  chart <- function(kind, name) {
    paste0('<article class="chart" data-kind="', kind, '" data-name="',
           .ni_dashboard_escape(name), '"><h3>', .ni_dashboard_escape(name),
           '</h3><div class="latest"></div><div class="line-chart"></div></article>')
  }
  country_charts <- paste0(vapply(country_names, function(name) chart("country", name), character(1)),
                           collapse = "")
  group_charts <- paste0(vapply(group_names, function(name) chart("group", name), character(1)),
                         collapse = "")
  recent_counts <- result$counts
  if (is.data.frame(recent_counts) && nrow(recent_counts) &&
      "year_month" %in% names(recent_counts)) {
    recent_months <- utils::tail(sort(unique(as.character(recent_counts$year_month))), as.integer(months))
    recent_counts <- recent_counts[recent_counts$year_month %in% recent_months, , drop = FALSE]
  }
  pages <- c("overview", if (length(group_names)) "groups", "countries", "newspapers", "keywords", "about")
  labels <- c(overview = "Overview", groups = "Groups", countries = "Countries",
              newspapers = "Newspapers", keywords = "Keywords", about = "About")
  nav <- paste0(vapply(pages, function(page) {
    paste0('<button class="nav-button" data-page="', page, '">', labels[[page]], "</button>")
  }, character(1)), collapse = "")
  page_sections <- c(
    paste0('<section class="page active" id="page-overview"><div id="latest-countries" class="cards"></div>',
           if (length(group_names)) '<h2>Country groups</h2><div id="latest-groups" class="cards"></div>' else "",
           '<h2>Latest country values</h2><div class="table-scroll"><table id="rankings"></table></div></section>'),
    if (length(group_names)) paste0('<section class="page" id="page-groups"><div class="charts">',
                                    group_charts, "</div></section>"),
    paste0('<section class="page" id="page-countries"><label class="filter-label">Find a country ',
           '<input id="country-filter" type="search" placeholder="Country name"></label>',
           '<div class="charts" id="country-charts">', country_charts,
           '</div><p class="note">Charts include all available months; article counts below cover the latest ',
           as.integer(months), " months.</p></section>"),
    paste0('<section class="page" id="page-newspapers"><h2>Article counts</h2>',
           .ni_dashboard_table(recent_counts), "</section>"),
    paste0('<section class="page" id="page-keywords"><h2>Keywords used</h2>',
           .ni_dashboard_table(result$keywords), "</section>"),
    paste0('<section class="page" id="page-about"><h2>Run settings</h2>',
           .ni_dashboard_table(.ni_settings_table(result)), "</section>")
  )

  payload <- list(
    versions = lapply(versions, function(item) list(key = item$key, label = item$label)),
    data = data,
    measure = result$measure
  )
  json <- as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null",
                                        na = "null", digits = NA))
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  selected_title <- title %||% result$settings$dashboard_title %||%
    sprintf("%s dashboard", result$settings$title %||% result$measure)
  period <- result$settings$period %||% ""
  subtitle <- sprintf("%d countr%s | %s | %s", length(result$settings$countries),
                      if (length(result$settings$countries) == 1L) "y" else "ies", period,
                      result$settings$mode %||% "")
  version_controls <- if (length(versions) > 1L) {
    paste0('<div class="versions">', paste0(vapply(versions, function(item) {
      paste0('<button data-version="', item$key, '">',
             if (item$key == "history") "With history" else "No history", "</button>")
    }, character(1)), collapse = ""), "</div>")
  } else ""

  paste0(
    "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">",
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>", .ni_dashboard_escape(selected_title), "</title><style>",
    .ni_dashboard_asset("dashboard.css"), "</style></head><body>",
    "<header><h1>", .ni_dashboard_escape(selected_title), "</h1><p>",
    .ni_dashboard_escape(subtitle), "</p><nav>", nav, "</nav></header>",
    '<div class="toolbar">', version_controls, '<span id="version-label">',
    .ni_dashboard_escape(versions[[1L]]$label), '</span></div>',
    "<main>", paste0(page_sections, collapse = ""), "</main>",
    '<footer>CAPE Economic Research and Consulting | capenewsindex</footer>',
    '<script type="application/json" id="dashboard-data">', json, "</script><script>",
    .ni_dashboard_asset("dashboard.js"), "</script></body></html>"
  )
}

#' Write a self-contained HTML dashboard
#'
#' @param result An `ni_index_result` returned by [build_index()].
#' @param path Output HTML file.
#' @param months Number of recent months shown in summary tables.
#' @param version `"both"`, `"history"` or `"no history"`.
#' @param title Optional dashboard heading.
#' @return `path`, invisibly.
#' @export
dashboard_write <- function(result, path, months = 12L, version = "both", title = NULL) {
  html <- dashboard_build(result, months = months, version = version, title = title)
  writeLines(html, path, useBytes = TRUE)
  invisible(path)
}
