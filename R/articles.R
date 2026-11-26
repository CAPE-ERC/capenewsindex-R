#' Read scraped article archives into tables
#'
#' Expects the on-disk layout produced by CAPE's scraper:
#' `<root>/<country>/<newspaper>/<year-month>/articles_<newspaper>_<year-month>.csv(.gz)`,
#' each file holding the columns `site`, `date`, `title`, `url`, `text`.
#'
#' @name articles
#' @keywords internal
NULL

.ni_required_columns <- c("site", "date", "title", "url", "text")

#' @keywords internal
.ni_resolve_countries <- function(root, countries = NULL) {
  entries <- list.files(root, full.names = FALSE, no.. = TRUE, include.dirs = TRUE)
  available <- sort(entries[dir.exists(file.path(root, entries))])
  if (is.null(countries) || identical(countries, "all")) return(available)
  if (is.character(countries) && length(countries) == 1 && !identical(countries, "all")) countries <- countries
  by_lower <- setNames(available, tolower(available))
  selected <- character(0); missing <- character(0)
  for (name in as.character(countries)) {
    match <- .ni_vlookup(by_lower, tolower(name))
    if (is.null(match)) missing <- c(missing, name) else selected <- c(selected, match)
  }
  if (length(missing)) {
    stop(sprintf("country folder(s) not found under %s: %s. Available: %s",
                 root, paste(missing, collapse = ", "), paste(available, collapse = ", ")), call. = FALSE)
  }
  selected
}

.ni_html_entities <- c(
  amp = "&", lt = "<", gt = ">", quot = "\"", apos = "'", nbsp = "\u00a0",
  rsquo = "\u2019", lsquo = "\u2018", rdquo = "\u201d", ldquo = "\u201c",
  mdash = "\u2014", ndash = "\u2013", hellip = "\u2026", copy = "\u00a9",
  reg = "\u00ae", trade = "\u2122"
)

#' @keywords internal
.ni_html_unescape_one <- function(x) {
  if (is.na(x) || !grepl("&", x, fixed = TRUE)) return(x)
  m <- gregexpr("&(#x[0-9A-Fa-f]+|#[0-9]+|[a-zA-Z]+);", x, perl = TRUE)[[1]]
  if (m[1] == -1) return(x)
  lens <- attr(m, "match.length")
  out <- character(0)
  pos <- 1
  for (i in seq_along(m)) {
    start <- m[i]; len <- lens[i]
    out <- c(out, substr(x, pos, start - 1))
    token <- substr(x, start + 1, start + len - 2)  # strip & and ;
    repl <- if (startsWith(token, "#x") || startsWith(token, "#X")) {
      intToUtf8(strtoi(substr(token, 3, nchar(token)), base = 16))
    } else if (startsWith(token, "#")) {
      intToUtf8(strtoi(substr(token, 2, nchar(token)), base = 10))
    } else {
      .ni_vlookup(.ni_html_entities, token) %||% paste0("&", token, ";")
    }
    out <- c(out, repl)
    pos <- start + len
  }
  out <- c(out, substr(x, pos, nchar(x)))
  paste(out, collapse = "")
}

#' @keywords internal
.ni_html_unescape <- function(x) {
  vapply(as.character(x), .ni_html_unescape_one, character(1), USE.NAMES = FALSE)
}

#' @keywords internal
.ni_read_one_article_file <- function(file, country, encoding) {
  con <- if (grepl("\\.gz$", file, ignore.case = TRUE)) gzfile(file, encoding = encoding) else file(file, encoding = encoding)
  on.exit(try(close(con), silent = TRUE))
  frame <- utils::read.csv(con, stringsAsFactors = FALSE, check.names = FALSE)
  missing <- setdiff(.ni_required_columns, names(frame))
  if (length(missing)) stop(sprintf("%s: missing column(s) %s", file, paste(missing, collapse = ", ")), call. = FALSE)
  frame$country <- country
  frame[["_folder_site"]] <- basename(dirname(dirname(file)))
  frame[["_folder_month"]] <- basename(dirname(file))
  frame
}

#' @keywords internal
.ni_finalize_articles <- function(frame, rules = "cape") {
  if (rules_check(rules) == "cape") {
    frame$site <- frame[["_folder_site"]]
    frame$year_month <- frame[["_folder_month"]]
  } else {
    frame$title <- .ni_html_unescape(frame$title)
    frame$text <- .ni_html_unescape(frame$text)
    frame$year_month <- substr(as.character(frame$date), 1, 7)
  }
  frame[c("country", "site", "year_month", "date", "title", "url", "text")]
}

#' @keywords internal
.ni_list_article_files <- function(country_root) {
  all <- list.files(country_root, recursive = TRUE, full.names = TRUE, pattern = "\\.csv(\\.gz)?$", ignore.case = TRUE)
  all
}

.ni_normalize_workers <- function(workers) {
  if (is.null(workers)) workers <- 1L
  if (length(workers) != 1L || !is.numeric(workers) || is.na(workers) ||
      !is.finite(workers) || workers < 1 || workers != floor(workers)) {
    stop("workers must be a positive whole number.", call. = FALSE)
  }
  as.integer(workers)
}

.ni_read_batch_files <- function(descriptor, encoding, rules) {
  frames <- lapply(
    descriptor$files,
    function(file) .ni_read_one_article_file(file, descriptor$country, encoding)
  )
  .ni_finalize_articles(do.call(rbind, frames), rules)
}

#' Read every article file under `root` into one table
#'
#' Adds `country` (the top-level folder name) and `year_month` columns.
#' `countries` restricts which top-level country folders are read: `NULL` or
#' `"all"` (the default) reads every folder; a character vector reads only
#' the named folders (matched case-insensitively). An unmatched name raises
#' an error listing the folders that were found.
#'
#' With `rules = "cape"` (the default) `site` is the newspaper folder,
#' `year_month` the month folder, and titles/text are kept as stored. With
#' `rules = "legacy"`, `site`/`year_month` come from the `site`/`date`
#' columns and titles/text are HTML-unescaped.
#'
#' @param root Path to the archive directory.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @param encoding File encoding (default `"UTF-8"`).
#' @param rules `"cape"` (default) or `"legacy"` (see [rules]).
#' @return A data frame with columns `country`, `site`, `year_month`, `date`,
#'   `title`, `url`, `text`.
#' @export
read_articles <- function(root, countries = NULL, encoding = "UTF-8", rules = "cape") {
  selected <- .ni_resolve_countries(root, countries)
  by_country <- lapply(selected, function(country) .ni_list_article_files(file.path(root, country)))
  files <- unlist(by_country, use.names = FALSE)
  rules <- rules_check(rules)
  if (!length(files)) stop(sprintf("no article files found under %s", root), call. = FALSE)
  file_countries <- setNames(rep(selected, lengths(by_country)), files)
  files <- unique(files)
  if (rules == "cape") {
    key <- vapply(files, function(f) {
      parts <- strsplit(f, "[/\\\\]")[[1]]
      n <- length(parts)
      tolower(paste(parts[n - 2], parts[n - 1], f, sep = "\u0001"))
    }, character(1))
    files <- files[order(key)]
  } else {
    files <- sort(files)
  }
  frames <- Map(function(file, country) .ni_read_one_article_file(file, country, encoding),
                files, unname(file_countries[files]))
  combined <- do.call(rbind, frames)
  .ni_finalize_articles(combined, rules)
}

#' Yield one small table per (country, year-month folder)
#'
#' Unlike [read_articles()], groups and processes one (country, year-month)
#' folder at a time via a callback. Parallel reads retain at most one batch
#' per worker.
#'
#' @param root Path to the archive directory.
#' @param fn A function of one argument, called once per batch (a data frame)
#'   in (country, year-month) order; its return value is collected into a list.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @param encoding File encoding (default `"UTF-8"`).
#' @param start,end Optional inclusive `"YYYY-MM"` bounds on which month
#'   folders are visited at all.
#' @param windows Optional list of `c(start, end)` pairs; a month folder is
#'   visited if it falls in any of them.
#' @param workers Number of parallel file-reading workers (default 1).
#' @param rules `"cape"` (default) or `"legacy"` (see [rules]).
#' @return A list of `fn`'s return values, one per batch.
#' @export
articles_for_each_batch <- function(root, fn, countries = NULL, encoding = "UTF-8",
                                     start = NULL, end = NULL, windows = NULL, rules = "cape",
                                     workers = 1L) {
  workers <- .ni_normalize_workers(workers)
  selected <- .ni_resolve_countries(root, countries)
  batches <- list()
  for (country in selected) {
    country_root <- file.path(root, country)
    files <- .ni_list_article_files(country_root)
    if (!length(files)) next
    month_of <- basename(dirname(files))
    wanted <- rep(TRUE, length(files))
    if (!is.null(start)) wanted <- wanted & month_of >= start
    if (!is.null(end)) wanted <- wanted & month_of <= end
    if (!is.null(windows)) {
      in_window <- rep(FALSE, length(files))
      for (w in windows) in_window <- in_window | (month_of >= w[1] & month_of <= w[2])
      wanted <- wanted & in_window
    }
    files <- files[wanted]; month_of <- month_of[wanted]
    if (!length(files)) next
    for (ym in sort(unique(month_of))) {
      month_files <- files[month_of == ym]
      if (rules_check(rules) == "cape") {
        site_of <- basename(dirname(dirname(month_files)))
        month_files <- month_files[order(tolower(site_of), tolower(month_files))]
      } else {
        month_files <- sort(month_files)
      }
      batches[[length(batches) + 1L]] <- list(country = country, month = ym, files = month_files)
    }
  }
  if (!length(batches)) stop(sprintf("no article files found under %s", root), call. = FALSE)
  out <- vector("list", length(batches))
  if (workers == 1L || length(batches) == 1L) {
    for (i in seq_along(batches)) {
      out[[i]] <- fn(.ni_read_batch_files(batches[[i]], encoding, rules))
    }
    return(out)
  }

  worker_names <- c(
    ".ni_required_columns", ".ni_read_one_article_file", ".ni_finalize_articles",
    ".ni_html_unescape", ".ni_html_unescape_one", ".ni_html_entities", ".ni_vlookup",
    ".ni_rules_values", ".ni_rules_default", "rules_check", "%||%",
    ".ni_read_batch_files"
  )
  worker_objects <- mget(worker_names, envir = environment(articles_for_each_batch),
                         inherits = TRUE)
  for (name in names(worker_objects)) {
    if (is.function(worker_objects[[name]])) {
      environment(worker_objects[[name]]) <- .GlobalEnv
    }
  }
  worker_environment <- list2env(worker_objects, parent = emptyenv())
  cluster <- parallel::makeCluster(workers)
  on.exit(parallel::stopCluster(cluster), add = TRUE)
  parallel::clusterExport(cluster, varlist = worker_names, envir = worker_environment)

  for (first in seq.int(1L, length(batches), by = workers)) {
    indices <- first:min(first + workers - 1L, length(batches))
    batch_tables <- parallel::parLapply(
      cluster, batches[indices], .ni_read_batch_files,
      encoding = encoding, rules = rules
    )
    for (i in seq_along(indices)) {
      out[[indices[i]]] <- fn(batch_tables[[i]])
    }
  }
  out
}
