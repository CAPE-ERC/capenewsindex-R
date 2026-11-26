#' Catch problems in an archive or dictionary before a long run
#'
#' These operate on the archive/dictionary directly -- not on a result table
#' -- so they're cheap to run before committing to a full [run_index()]/
#' [run_index_with_history()] call.
#'
#' @name diagnostics
#' @keywords internal
NULL

#' Which (country, year-month) combinations have article files
#'
#' One row per (country, year-month) that has at least one file, with
#' `n_files` and `n_articles`.
#'
#' @param root Path to the archive directory.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @return A data frame with `country`, `year_month`, `n_files`, `n_articles`.
#' @export
coverage <- function(root, countries = NULL) {
  rows <- articles_for_each_batch(root, countries = countries, fn = function(batch) {
    if (!nrow(batch)) return(NULL)
    country <- as.character(batch$country[1])
    out <- list()
    for (ym in unique(as.character(batch$year_month))) {
      month_rows <- batch[batch$year_month == ym, , drop = FALSE]
      out[[length(out) + 1]] <- data.frame(country = country, year_month = ym,
                                           n_files = length(unique(month_rows$site)),
                                           n_articles = nrow(month_rows), stringsAsFactors = FALSE)
    }
    do.call(rbind, out)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) {
    return(data.frame(country = character(0), year_month = character(0), n_files = integer(0), n_articles = integer(0)))
  }
  result <- do.call(rbind, rows)
  result[order(result$country, result$year_month), , drop = FALSE]
}

.ni_validate_file <- function(file, country) {
  year_month_folder <- basename(dirname(file))
  frame <- tryCatch(.ni_read_one_article_file(file, country, "UTF-8"), error = function(e) e)
  if (inherits(frame, "error")) {
    return(data.frame(country = country, year_month = year_month_folder, file = file,
                      issue = sprintf("failed to parse: %s", conditionMessage(frame)), stringsAsFactors = FALSE))
  }
  missing <- setdiff(.ni_required_columns, names(frame))
  if (length(missing)) {
    return(data.frame(country = country, year_month = year_month_folder, file = file,
                      issue = sprintf("missing column(s): %s", paste(missing, collapse = ", ")), stringsAsFactors = FALSE))
  }
  if (!nrow(frame)) {
    return(data.frame(country = country, year_month = year_month_folder, file = file,
                      issue = "empty file (no data rows)", stringsAsFactors = FALSE))
  }
  mismatched <- !startsWith(as.character(frame$date), year_month_folder)
  if (any(mismatched)) {
    return(data.frame(country = country, year_month = year_month_folder, file = file,
                      issue = sprintf("%d row(s) with date not matching folder %s", sum(mismatched), deparse(year_month_folder)),
                      stringsAsFactors = FALSE))
  }
  NULL
}

#' Sanity-check every file under an archive, without any EPU classification
#'
#' Checks, per file: missing required columns, zero data rows, and a `date`
#' value that doesn't start with the year-month folder it's stored in. Never
#' raises on a malformed file.
#'
#' @param root Path to the archive directory.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @return A data frame of issue rows (zero rows if the archive is clean).
#' @export
validate_archive <- function(root, countries = NULL) {
  selected <- .ni_resolve_countries(root, countries)
  issues <- list()
  for (country in selected) {
    for (file in .ni_list_article_files(file.path(root, country))) {
      issue <- .ni_validate_file(file, country)
      if (!is.null(issue)) issues[[length(issues) + 1]] <- issue
    }
  }
  if (!length(issues)) {
    return(data.frame(country = character(0), year_month = character(0), file = character(0), issue = character(0)))
  }
  result <- do.call(rbind, issues)
  result[order(result$country, result$year_month, result$file), , drop = FALSE]
}

#' Which countries have an archive folder, a dictionary entry, or both
#'
#' With `countries = NULL`/`"all"`: one row per country in the union of every
#' archive folder and every dictionary country. A country with
#' `in_archive = TRUE, in_dictionary = FALSE` would fail at [index_count()]
#' -- catch it here first.
#'
#' @param dictionary A dictionary.
#' @param root Path to the archive directory.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @return A data frame with `country`, `in_archive`, `in_dictionary`.
#' @export
dictionary_coverage <- function(dictionary, root, countries = NULL) {
  archive_countries <- .ni_resolve_countries(root, countries)
  if ("*" %in% names(dictionary$countries)) {
    dictionary <- dictionary_for_countries(dictionary, union(archive_countries, setdiff(names(dictionary$countries), "*")))
  }
  dictionary_countries <- names(dictionary$countries)

  if (is.null(countries) || identical(countries, "all")) {
    all_countries <- sort(union(archive_countries, dictionary_countries))
  } else {
    all_countries <- sort(archive_countries)
  }

  data.frame(country = all_countries,
            in_archive = all_countries %in% archive_countries,
            in_dictionary = all_countries %in% dictionary_countries,
            stringsAsFactors = FALSE)
}

#' One-call "is everything wired up correctly" smoke test before a big run
#'
#' Loads your keywords, compares them against the archive
#' ([dictionary_coverage()]), measures what's actually present
#' ([coverage()]), and validates a bounded sample of files per country
#' ([validate_archive()], capped at `sample_files_per_country` files per
#' country).
#'
#' @param root Path to the archive directory.
#' @param keywords Keywords: a file path, an R list, or a dictionary.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @param sample_files_per_country Max files validated per country (default 50).
#' @param verbose Print progress to the console (default `TRUE`).
#' @return A list: `ok`, `countries_in_archive_not_dictionary`,
#'   `countries_in_dictionary_not_archive`, `n_country_months`, `n_issues`, `issues`.
#' @export
health_check <- function(root, keywords, countries = NULL, sample_files_per_country = 50, verbose = TRUE) {
  .ni_log(verbose, "Loading keywords ...")
  kw <- dictionary_read(keywords)

  .ni_log(verbose, "Checking dictionary coverage against the archive ...")
  dict_cov <- dictionary_coverage(kw, root, countries = countries)
  missing_from_dictionary <- sort(dict_cov$country[dict_cov$in_archive & !dict_cov$in_dictionary])
  missing_from_archive <- sort(dict_cov$country[dict_cov$in_dictionary & !dict_cov$in_archive])

  .ni_log(verbose, "Measuring archive coverage ...")
  cov <- coverage(root, countries = countries)

  .ni_log(verbose, sprintf("Validating up to %d file(s) per country ...", sample_files_per_country))
  selected <- .ni_resolve_countries(root, countries)
  sampled_issues <- list()
  for (country in selected) {
    files <- utils::head(.ni_list_article_files(file.path(root, country)), sample_files_per_country)
    for (file in files) {
      issue <- .ni_validate_file(file, country)
      if (!is.null(issue)) sampled_issues[[length(sampled_issues) + 1]] <- issue
    }
  }
  issues <- if (length(sampled_issues)) do.call(rbind, sampled_issues) else
    data.frame(country = character(0), year_month = character(0), file = character(0), issue = character(0))

  ok <- !length(missing_from_dictionary) && !length(missing_from_archive) && !nrow(issues)
  summary <- list(ok = ok, countries_in_archive_not_dictionary = missing_from_dictionary,
                  countries_in_dictionary_not_archive = missing_from_archive,
                  n_country_months = nrow(cov), n_issues = nrow(issues), issues = issues)

  if (verbose) {
    .ni_log(verbose, sprintf("health_check: ok=%s, %d country-month(s) found, %d issue(s) in sample.",
                             ok, summary$n_country_months, summary$n_issues))
    if (length(missing_from_dictionary)) .ni_log(verbose, sprintf("  archive countries with no dictionary entry: %s", paste(missing_from_dictionary, collapse = ", ")))
    if (length(missing_from_archive)) .ni_log(verbose, sprintf("  dictionary countries with no archive folder: %s", paste(missing_from_archive, collapse = ", ")))
  }
  summary
}
