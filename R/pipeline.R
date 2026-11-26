#' Simple wrappers around [index_count_archive()] and [index_compute_index()]/[index_score_windows()]
#'
#' `run_index()` and `run_index_with_history()` wrap the building blocks in
#' [dictionary_read()] and [index_count_archive()] into a single call. Anyone
#' who needs read/dedupe/count as separate, in-memory steps should call
#' [read_articles()], [dedup_dedupe()] and [index_count()] directly instead --
#' these two exist only to remove the boilerplate around the common case.
#'
#' @name pipeline
#' @keywords internal
NULL

.ni_log <- function(verbose, msg) if (verbose) message(msg)

.ni_load_dictionary <- function(keywords, verbose) {
  if (is.null(keywords)) {
    stop(paste("keywords are required: pass your keyword file (.xlsx, .csv, .txt or .json) or a list.",
              "To start from a template: keywords_template('my_keywords.xlsx')."), call. = FALSE)
  }
  if (inherits(keywords, "ni_dictionary")) return(keywords)
  dictionary_read(keywords)
}

.ni_read_and_count <- function(root, keywords, countries, verbose, start = NULL, end = NULL,
                               windows = NULL, rules = "cape", workers = 1L, cache = FALSE) {
  kw <- .ni_load_dictionary(keywords, verbose)
  .ni_log(verbose, sprintf("Reading articles from %s ...", root))
  progress <- if (verbose) function(msg) message(paste0("  ", msg)) else NULL
  t0 <- Sys.time()
  counts <- index_count_archive(root, kw, countries = countries, progress = progress, start = start,
                                end = end, windows = windows, rules = rules,
                                workers = workers, cache = cache)
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  .ni_log(verbose, sprintf("Counted %s articles (%s EPU) across %d countr(y/ies) in %.1fs.",
                           format(sum(counts$all_articles), big.mark = ","),
                           format(sum(counts$epu_articles), big.mark = ","),
                           length(unique(counts$country)), elapsed))
  counts
}

#' Read an article archive and compute a single-window EPU index in one call
#'
#' `start`/`end` are the inclusive `"YYYY-MM"` window: `sigma`/`mu` are fit
#' from it and used to score that same window -- this is the no-history
#' variant (see [index_compute_index()]). Only this window's month folders
#' are ever read.
#'
#' @param root Path to the archive directory.
#' @param keywords Keywords: a file path, an R list, or a dictionary (required).
#' @param start,end Inclusive `"YYYY-MM"` window.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @param verbose Print progress to the console (default `TRUE`).
#' @param rules `"cape"` (default) or `"legacy"` (see [rules]).
#' @param workers Number of parallel file-reading workers (default 1).
#' @param cache `FALSE` (default), `TRUE` for the user cache directory, or a cache path.
#' @return A data frame as from [index_compute_index()].
#' @export
run_index <- function(root, keywords, start, end, countries = NULL, verbose = TRUE, rules = "cape",
                      workers = 1L, cache = FALSE) {
  counts <- .ni_read_and_count(root, keywords, countries, verbose, start = start, end = end,
                               rules = rules, workers = workers, cache = cache)
  .ni_log(verbose, sprintf("Computing index for %s..%s ...", start, end))
  result <- index_compute_index(counts, start, end)
  .ni_log(verbose, sprintf("Done: %d country-month rows.", nrow(result)))
  result
}

#' Read an article archive and score it against a frozen history in one call
#'
#' Either pass an already-fitted `history` (e.g. from [history_load()]) to
#' reuse it, or pass `history_start`/`history_end` to fit a new one from this
#' archive -- exactly one of the two must be given. `windows` is a list of
#' inclusive `c(start, end)` pairs scored against that history (see
#' [index_score_windows()]); this is the with-history variant.
#'
#' @param root Path to the archive directory.
#' @param keywords Keywords: a file path, an R list, or a dictionary (required).
#' @param windows A list of inclusive `c(start, end)` `"YYYY-MM"` pairs.
#' @param history Optional already-fitted `ni_history` object.
#' @param history_start,history_end Optional window to fit a new history from.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @param verbose Print progress to the console (default `TRUE`).
#' @param rules `"cape"` (default) or `"legacy"` (see [rules]).
#' @param workers Number of parallel file-reading workers (default 1).
#' @param cache `FALSE` (default), `TRUE` for the user cache directory, or a cache path.
#' @return A list with `result` (as from [index_score_windows()]) and `history`.
#' @export
run_index_with_history <- function(root, keywords, windows, history = NULL, history_start = NULL,
                                    history_end = NULL, countries = NULL, verbose = TRUE, rules = "cape",
                                    workers = 1L, cache = FALSE) {
  if (is.null(history) && (is.null(history_start) || is.null(history_end))) {
    stop("pass either history, or both history_start and history_end, to fit one", call. = FALSE)
  }
  if (!is.null(history) && (!is.null(history_start) || !is.null(history_end))) {
    stop("pass history on its own, not alongside history_start/history_end", call. = FALSE)
  }

  required_windows <- windows
  if (is.null(history)) required_windows <- c(required_windows, list(c(history_start, history_end)))

  counts <- .ni_read_and_count(root, keywords, countries, verbose, windows = required_windows,
                               rules = rules, workers = workers, cache = cache)

  fitted_fresh <- is.null(history)
  if (fitted_fresh) {
    .ni_log(verbose, sprintf("Fitting history %s..%s ...", history_start, history_end))
    history <- index_fit_history(counts, history_start, history_end)
  } else {
    .ni_log(verbose, sprintf("Using provided history (%s..%s).", history$start, history$end))
  }

  .ni_log(verbose, sprintf("Scoring %d window(s) against the history ...", length(windows)))
  result <- index_score_windows(counts, history, windows)
  .ni_log(verbose, sprintf("Done: %d country-month rows.", nrow(result)))

  list(result = result, history = history)
}
