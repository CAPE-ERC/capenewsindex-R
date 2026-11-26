#' Which conventions the library follows when it reads, counts and groups articles
#'
#' `rules = "cape"` (the default) follows CAPE's own EPU index, so the same
#' archive, keywords and GDP give the same numbers in both: the newspaper is
#' the newspaper folder and the month is the month folder (not a `site`
#' column or an article's `date`); text is matched as stored (HTML entities
#' are not decoded); duplicates within a country-month are the same link (or,
#' without a link, the same title and text), first copy kept, newspapers in
#' name order; a country of a group with GDP but no index that month counts
#' as neutral (z = 0); GDP weights after a history period stay frozen at the
#' history's last month.
#'
#' `rules = "legacy"` gives the library's results before 18 Nov 2026: HTML
#' entities decoded, newspaper/month from `site`/`date` columns, a country
#' without an index left out of its group, and each month's own GDP weights
#' after the history.
#'
#' @name rules
#' @keywords internal
NULL

.ni_rules_values <- c("cape", "legacy")
.ni_rules_default <- "cape"

#' Validate a `rules` argument
#'
#' @param rules `NULL`, `"cape"` or `"legacy"`.
#' @return `"cape"` or `"legacy"`.
#' @keywords internal
rules_check <- function(rules) {
  value <- if (is.null(rules)) .ni_rules_default else tolower(trimws(as.character(rules)))
  if (!value %in% .ni_rules_values) {
    stop(sprintf('rules must be "cape" (the default) or "legacy", not %s.', deparse(rules)), call. = FALSE)
  }
  value
}

#' One line describing a `rules` value, for printouts and saved settings
#'
#' @inheritParams rules_check
#' @return A single character string.
#' @keywords internal
rules_describe <- function(rules) {
  if (rules_check(rules) == "cape") {
    paste("cape (same as the CAPE EPU index: text as stored, newspaper and month from the folders,",
          "link/text duplicates, missing country neutral, GDP frozen after the history)")
  } else {
    paste("legacy (library rules before 18 Nov 2026: HTML decoded, site/date columns,",
          "missing country left out, GDP of each month)")
  }
}
