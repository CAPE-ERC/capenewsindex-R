#' Save/load a result table in the format a team actually uses
#'
#' Every function that needs a package beyond this package's hard
#' dependencies (`openxlsx` for `.xlsx`, `arrow` for `.parquet`) requires it
#' lazily and raises a clear error naming the package to install if it's
#' missing. Loading this package itself never requires either of them.
#'
#' @name save
#' @keywords internal
NULL

.ni_savers_by_suffix <- c(csv = "save_csv", xlsx = "save_excel", json = "save_json", parquet = "save_parquet")

#' Save a result table in the format implied by `path`'s extension
#'
#' `.csv` -> [save_csv()], `.xlsx` -> [save_excel()], `.json` -> [save_json()],
#' `.parquet` -> [save_parquet()].
#'
#' @param result A data frame.
#' @param path Output path.
#' @param ... Passed through to the dispatched function.
#' @return `path`, invisibly.
#' @export
save_result <- function(result, path, ...) {
  suffix <- tolower(tools::file_ext(path))
  name <- .ni_vlookup(.ni_savers_by_suffix, suffix)
  if (is.null(name)) stop(sprintf("unsupported extension %s for %s; supported: %s", deparse(suffix), path,
                                  paste(sort(names(.ni_savers_by_suffix)), collapse = ", ")), call. = FALSE)
  get(name)(result, path, ...)
}

#' Save a result table as CSV
#' @param result A data frame.
#' @param path Output path.
#' @param ... Passed through to [utils::write.csv()].
#' @return `path`, invisibly.
#' @export
save_csv <- function(result, path, ...) {
  utils::write.csv(result, path, row.names = FALSE, ...)
  invisible(path)
}

.ni_sanitize_sheet_name <- function(name) {
  cleaned <- gsub("[\\[\\]:\\*\\?/\\\\]", "_", as.character(name), perl = TRUE)
  if (!nzchar(cleaned)) "Sheet1" else substr(cleaned, 1, 31)
}

#' Save a result table as a formatted `.xlsx` workbook
#'
#' If `sheet_by` is given (a column name, e.g. `"country"`), writes one sheet
#' per distinct value of that column; otherwise everything goes on a single
#' sheet named `"result"`. Requires the `openxlsx` package.
#'
#' @param result A data frame.
#' @param path Output path.
#' @param sheet_by Optional column name to split sheets by.
#' @param ... Passed through to [openxlsx::write.xlsx()].
#' @return `path`, invisibly.
#' @export
save_excel <- function(result, path, sheet_by = NULL, ...) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("save_excel() requires the openxlsx package -- install with: install.packages(\"openxlsx\")", call. = FALSE)
  }
  if (is.null(sheet_by)) {
    openxlsx::write.xlsx(list(result = result), path, overwrite = TRUE, ...)
    return(invisible(path))
  }
  seen <- character(0)
  sheets <- list()
  for (value in unique(result[[sheet_by]])) {
    sheet_name <- .ni_sanitize_sheet_name(value)
    if (sheet_name %in% seen) sheet_name <- .ni_sanitize_sheet_name(paste0(sheet_name, "_", sum(seen == sheet_name)))
    seen <- c(seen, sheet_name)
    sheets[[sheet_name]] <- result[result[[sheet_by]] == value, , drop = FALSE]
  }
  openxlsx::write.xlsx(sheets, path, overwrite = TRUE, ...)
  invisible(path)
}

#' Save a result table as tidy records-oriented JSON
#' @param result A data frame.
#' @param path Output path.
#' @param ... Passed through to [jsonlite::toJSON()].
#' @return `path`, invisibly.
#' @export
save_json <- function(result, path, ...) {
  writeLines(jsonlite::toJSON(result, dataframe = "rows", pretty = TRUE, digits = NA, ...), path, useBytes = TRUE)
  invisible(path)
}

#' Save a result table as `.parquet`
#'
#' Requires the `arrow` package.
#'
#' @param result A data frame.
#' @param path Output path.
#' @param ... Passed through to [arrow::write_parquet()].
#' @return `path`, invisibly.
#' @export
save_parquet <- function(result, path, ...) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("save_parquet() requires the arrow package -- install with: install.packages(\"arrow\")", call. = FALSE)
  }
  arrow::write_parquet(result, path, ...)
  invisible(path)
}

#' Batch-save several result tables in several formats at once
#'
#' Writes `folder/<name>.<fmt>` for every (name, table) in `results` and
#' every `fmt` in `formats`, creating `folder` if needed.
#'
#' @param results A named list of data frames.
#' @param folder Output directory.
#' @param formats Character vector of formats (default `"csv"`).
#' @return The paths written (character vector).
#' @export
save_all <- function(results, folder, formats = "csv") {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  written <- character(0)
  for (name in names(results)) {
    for (fmt in formats) {
      path <- file.path(folder, paste0(name, ".", fmt))
      save_result(results[[name]], path)
      written <- c(written, path)
    }
  }
  written
}

#' Timestamped save so a re-run never silently overwrites the last one
#'
#' Writes `folder/<base_name>_<timestamp>.<fmt>`, creating `folder` if needed.
#'
#' @param result A data frame.
#' @param folder Output directory.
#' @param base_name Filename prefix (default `"result"`).
#' @param fmt Format (default `"csv"`).
#' @param ... Passed through to [save_result()].
#' @return The path written.
#' @export
save_versioned <- function(result, folder, base_name = "result", fmt = "csv", ...) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  timestamp <- format(Sys.time(), "%Y%m%dT%H%M%S")
  path <- file.path(folder, paste0(base_name, "_", timestamp, ".", fmt))
  save_result(result, path, ...)
  path
}

.ni_loaders_by_suffix <- c("csv", "xlsx", "json", "parquet")

#' Read back a table saved by [save_result()]
#'
#' @param path Input path; format auto-detected from the extension.
#' @param ... Passed through to the underlying reader.
#' @return A data frame.
#' @export
load_result <- function(path, ...) {
  suffix <- tolower(tools::file_ext(path))
  if (!suffix %in% .ni_loaders_by_suffix) {
    stop(sprintf("unsupported extension %s for %s; supported: %s", deparse(suffix), path,
                paste(.ni_loaders_by_suffix, collapse = ", ")), call. = FALSE)
  }
  if (suffix == "csv") return(.ni_read_csv_utf8(path, ...))
  if (suffix == "json") return(as.data.frame(jsonlite::fromJSON(path, ...), stringsAsFactors = FALSE))
  if (suffix == "xlsx") {
    if (!requireNamespace("openxlsx", quietly = TRUE)) stop("load() of .xlsx files requires the openxlsx package.", call. = FALSE)
    return(openxlsx::read.xlsx(path, ...))
  }
  if (!requireNamespace("arrow", quietly = TRUE)) stop("load() of .parquet files requires the arrow package.", call. = FALSE)
  as.data.frame(arrow::read_parquet(path, ...))
}

#' Render a one-page report to a file (`.html`/`.md`/`.markdown`)
#'
#' A thin alias for [report_index()], kept for naming parity with the
#' `save_*` family.
#'
#' @param result A data frame.
#' @param path Output path.
#' @return `path`, invisibly.
#' @export
save_report <- function(result, path) report_index(result, path)
