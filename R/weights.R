#' Ready-made weight sources for [aggregate_index()]
#'
#' Each of these matches [aggregate_index()]'s `weights` parameter contract
#' directly: either a data frame with `country`/`year_month`/a value column,
#' or a function `function(month_rows, group_name)` aligned to
#' `month_rows`'s rows. None of these add a new weighting *mechanism* --
#' they're just common cases that would otherwise mean writing the same
#' small table or function by hand every time.
#'
#' @name weights
#' @keywords internal
NULL

#' Equal weighting: every country in the group counts the same
#'
#' Matches [aggregate_index()]'s function-weights signature directly -- pass
#' `weights_equal` itself as `weights`, no call needed.
#'
#' @param month_rows A data frame of one month's rows for a group.
#' @param group_name The group's name (unused).
#' @return A numeric vector of 1s, length `nrow(month_rows)`.
#' @export
weights_equal <- function(month_rows, group_name) rep(1.0, nrow(month_rows))

#' Thin wrapper around [aggregate_monthly_gdp()]
#' @param path A path to a `.csv`/`.xlsx` GDP file, or a data frame.
#' @param ... Passed to [aggregate_monthly_gdp()].
#' @return A data frame as from [aggregate_monthly_gdp()].
#' @export
weights_gdp <- function(path, ...) aggregate_monthly_gdp(path, ...)

#' Turn annual, quarterly or monthly population into monthly values
#'
#' Same layouts, period labels and interpolation as [aggregate_monthly_gdp()]
#' -- just a different output column. Without `value_col`, the numeric
#' column whose name contains "pop" is used (else the first numeric column).
#'
#' @param path A path to a `.csv`/`.xlsx` file, or a data frame.
#' @inheritParams aggregate_monthly_gdp
#' @return A data frame with `country`, `year_month`, `population`.
#' @export
weights_population <- function(path, country_col = NULL, year_col = NULL, value_col = NULL,
                               frequency = "auto", scale = 1.0, end = NULL, aliases = NULL, period_col = NULL) {
  if (!is.null(year_col) && !is.null(period_col) && !identical(year_col, period_col)) {
    stop("Give period_col or year_col, not both.", call. = FALSE)
  }
  .ni_to_monthly(path, country_col = country_col, period_col = period_col %||% year_col, value_col = value_col,
                scale = scale, end = end, aliases = aliases, output_col = "population",
                frequency = frequency, prefer = "pop")
}

#' Weight by an existing column of `country_index` itself
#'
#' For the case where the weighting value is already present on
#' `country_index` passed into [aggregate_index()].
#'
#' @param column A column name already present on `country_index`.
#' @return A function `function(month_rows, group_name)`.
#' @export
weights_custom <- function(column) {
  function(month_rows, group_name) month_rows[[column]]
}

#' Derive a composite weight from the first principal component
#'
#' `table` has one row per country-month and several numeric indicator
#' columns (e.g. GDP, population, trade volume). Each indicator is
#' standardised to zero mean, unit standard deviation, then the first
#' principal component's loadings combine them into one composite score per
#' row. The component's sign is fixed so its largest-magnitude loading is
#' positive, and the composite is shifted so its minimum is zero (weights
#' must be non-negative).
#'
#' @param table A data frame with `country_col`, `month_col` and 2+ numeric indicator columns.
#' @param columns Optional character vector of indicator columns (default: all but `country_col`/`month_col`).
#' @param country_col,month_col Column names (defaults `"country"`, `"year_month"`).
#' @param verbose Print the loadings used (default `FALSE`).
#' @return A data frame with `country_col`, `month_col`, `pca_weight`.
#' @export
weights_pca <- function(table, columns = NULL, country_col = "country", month_col = "year_month", verbose = FALSE) {
  if (is.null(columns)) columns <- setdiff(names(table), c(country_col, month_col))
  if (length(columns) < 2) stop(sprintf("need at least 2 indicator columns for PCA, got %s; pass columns=... to pick which ones, or add more indicators to table", deparse(columns)), call. = FALSE)
  if (nrow(table) < 3) stop(sprintf("need at least 3 rows for PCA, got %d", nrow(table)), call. = FALSE)

  data <- as.matrix(table[columns])
  means <- colMeans(data)
  sds <- apply(data, 2, .ni_sd_pop)
  if (any(sds == 0)) {
    constant <- columns[sds == 0]
    stop(sprintf("indicator column(s) %s are constant across table -- cannot standardise", deparse(constant)), call. = FALSE)
  }
  standardized <- sweep(sweep(data, 2, means, "-"), 2, sds, "/")

  cov_mat <- stats::cov(standardized)
  eig <- eigen(cov_mat, symmetric = TRUE)
  loadings <- eig$vectors[, 1]  # eigen() returns descending eigenvalues; first column is the largest
  if (loadings[which.max(abs(loadings))] < 0) loadings <- -loadings

  composite <- as.numeric(standardized %*% loadings)
  composite <- composite - min(composite)
  if (max(composite) == 0) stop("composite PCA score is constant across all rows -- cannot use as a differentiating weight", call. = FALSE)

  if (verbose) {
    message(sprintf("PCA weights: %s", paste(sprintf("%s=%.2f", columns, loadings), collapse = ", ")))
  }

  out <- table[c(country_col, month_col)]
  out$pca_weight <- composite
  out
}
