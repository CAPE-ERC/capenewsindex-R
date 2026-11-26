#' Count matching articles, fit the frozen history scaling, and score new months
#'
#' Implements the Baker, Bloom and Davis (2016) scaling method: for newspaper
#' *i* in month *t*, `S_it` is the share of articles matching every keyword
#' group of the index (EPU, TPU, ...), `N_it = S_it / sigma_i` standardises it
#' against the newspaper's history standard deviation, `M_t` is the mean of
#' `N_it` across newspapers, and `EPU_t = 100 * M_t / mu` rescales to a
#' history mean of 100. `sigma_i`, `mu` and the retained newspapers are
#' frozen once at [index_fit_history()] time; [index_score()] never
#' recomputes them.
#'
#' @name index
#' @keywords internal
NULL

.ni_not_index_cols <- c("country", "year_month", "M_t", "mu", "n_sites", "window", "group", "z",
                       "n_countries", "weight_covered", "version", "site", "year", "month", "quarter")

#' The index column of a result table
#'
#' @param table A result table (e.g. from [index_score()] or [build_index()]).
#' @return The column name (e.g. `"EPU"`, `"TPU"`; `"index"` for a group table).
#' @export
index_value_column <- function(table) {
  is_num <- vapply(table, is.numeric, logical(1))
  candidates <- names(table)[
    !names(table) %in% .ni_not_index_cols &
      !grepl("_articles$|_smoothed$|share %$", names(table)) &
      is_num
  ]
  if (length(candidates) == 1) return(candidates)
  if ("EPU" %in% candidates) return("EPU")
  if ("index" %in% names(table)) return("index")
  stop(paste0("Could not tell which column holds the index values",
              if (length(candidates)) paste0(" (candidates: ", paste(candidates, collapse = ", "), ")") else "",
              ". Name it, e.g. value=\"TPU\"."), call. = FALSE)
}

#' Count matching and total articles per country-site-month
#'
#' `groups` are the keyword groups an article must all contain (default
#' economic, policy, uncertainty); e.g. `c("trade", "policy", "uncertainty")`
#' counts TPU articles.
#'
#' @param articles A data frame of articles.
#' @param dictionary A dictionary; every article's country must be present
#'   (an error names any that is not).
#' @param country_col,site_col,month_col,title_col,text_col Column names.
#' @param groups Keyword groups required for a match (default [EPU_GROUPS]).
#' @return A data frame with `country`, `site`, `year_month`, `epu_articles`, `all_articles`.
#' @export
index_count <- function(articles, dictionary, country_col = "country", site_col = "site",
                         month_col = "year_month", title_col = "title", text_col = "text",
                         groups = EPU_GROUPS) {
  countries_present <- sort(unique(as.character(articles[[country_col]])))
  dictionary <- dictionary_for_countries(dictionary, countries_present)
  missing <- setdiff(countries_present, names(dictionary$countries))
  if (length(missing)) stop(sprintf("countries missing from dictionary: %s", paste(missing, collapse = ", ")), call. = FALSE)

  working <- articles
  if (!(month_col %in% names(working)) && "date" %in% names(working)) {
    working[[month_col]] <- substr(as.character(working$date), 1, 7)
  }
  title_v <- working[[title_col]]; text_v <- working[[text_col]]
  raw_text <- paste(ifelse(is.na(title_v), "", title_v), ifelse(is.na(text_v), "", text_v))

  is_epu_flags <- logical(nrow(working))
  country_v <- as.character(working[[country_col]])
  for (country in unique(country_v)) {
    rows <- which(country_v == country)
    entry <- dictionary$countries[[country]]
    term_groups <- lapply(groups, function(g) country_dictionary_terms(entry, g))
    is_epu_flags[rows] <- index_matches(term_groups, raw_text[rows])
  }

  grouped <- aggregate(
    list(epu_articles = as.integer(is_epu_flags), all_articles = rep(1L, nrow(working))),
    by = list(country = country_v, site = as.character(working[[site_col]]),
              year_month = as.character(working[[month_col]])),
    FUN = sum
  )
  grouped[order(grouped$country, grouped$site, grouped$year_month), , drop = FALSE]
}

#' Count matching and total articles directly from an article archive
#'
#' Equivalent to `index_count(dedup_dedupe(read_articles(root, countries =
#' countries)), dictionary)` with the default `dedupe = TRUE`, computed one
#' (country, year-month folder) batch at a time (see
#' [articles_for_each_batch()]), so article text is never held for more than
#' one batch at once.
#'
#' @param root Path to the archive directory.
#' @param dictionary A dictionary.
#' @param countries `NULL`/`"all"` for every folder, or a character vector.
#' @param encoding File encoding (default `"UTF-8"`).
#' @param dedupe Deduplicate within each batch before counting (default `TRUE`).
#' @param country_col,site_col,month_col,title_col,text_col Column names.
#' @param progress Optional function of one string argument, called after each batch.
#' @param start,end,windows As in [articles_for_each_batch()].
#' @param groups Keyword groups required for a match (default [EPU_GROUPS]).
#' @param rules `"cape"` (default) or `"legacy"` (see [rules]).
#' @param workers Number of parallel file-reading workers (default 1).
#' @param cache `FALSE` (default), `TRUE` for the user cache directory, or a cache path.
#' @return A data frame with `country`, `site`, `year_month`, `epu_articles`, `all_articles`.
#' @export
index_count_archive <- function(root, dictionary, countries = NULL, encoding = "UTF-8", dedupe = TRUE,
                                 country_col = "country", site_col = "site", month_col = "year_month",
                                 title_col = "title", text_col = "text", progress = NULL,
                                 start = NULL, end = NULL, windows = NULL, groups = EPU_GROUPS,
                                 rules = "cape", workers = 1L, cache = FALSE) {
  workers <- .ni_normalize_workers(workers)
  selected <- .ni_resolve_countries(root, countries)
  if ("*" %in% names(dictionary$countries)) {
    dictionary <- dictionary_for_countries(dictionary, selected)
  }
  cache_file <- .ni_index_counts_cache_file(
    root, selected, dictionary, groups, encoding, dedupe, rules, country_col,
    site_col, month_col, title_col, text_col, start, end, windows, cache
  )
  if (!is.null(cache_file) && file.exists(cache_file)) {
    cached <- .ni_read_csv_utf8(cache_file)
    required <- c("country", "site", "year_month", "epu_articles", "all_articles")
    if (!all(required %in% names(cached))) {
      stop(sprintf("invalid article-count cache file: %s", cache_file), call. = FALSE)
    }
    if (!is.null(progress)) progress(sprintf("Using cached article counts from %s", cache_file))
    cached <- cached[order(cached$country, cached$site, cached$year_month), , drop = FALSE]
    rownames(cached) <- NULL
    return(cached)
  }
  parts <- articles_for_each_batch(
    root, countries = selected, encoding = encoding, start = start, end = end,
    windows = windows, rules = rules, workers = workers,
    fn = function(batch) {
      country <- if (nrow(batch)) as.character(batch[[country_col]][1]) else "?"
      months <- if (nrow(batch)) sort(unique(as.character(batch[[month_col]]))) else character(0)
      n_read <- nrow(batch)
      if (dedupe) batch <- dedup_dedupe(batch, url_col = "url", title_col = title_col, text_col = text_col, rules = rules)
      n_deduped <- nrow(batch)
      batch_counts <- index_count(batch, dictionary, country_col = country_col, site_col = site_col,
                                   month_col = month_col, title_col = title_col, text_col = text_col, groups = groups)
      if (!is.null(progress)) {
        epu_total <- sum(batch_counts$epu_articles)
        month_label <- if (length(months)) paste(months, collapse = ",") else "?"
        progress(sprintf("%s %s: %s articles (%s after dedup), %s EPU",
                         country, month_label, format(n_read, big.mark = ","),
                         format(n_deduped, big.mark = ","), format(epu_total, big.mark = ",")))
      }
      batch_counts
    }
  )
  combined <- do.call(rbind, parts)
  result <- aggregate(combined[c("epu_articles", "all_articles")],
                       by = list(country = combined$country, site = combined$site, year_month = combined$year_month),
                       FUN = sum)
  result <- result[order(result$country, result$site, result$year_month), , drop = FALSE]
  rownames(result) <- NULL
  if (!is.null(cache_file)) {
    dir.create(dirname(cache_file), recursive = TRUE, showWarnings = FALSE)
    temp_file <- tempfile(pattern = "index-counts-", tmpdir = dirname(cache_file), fileext = ".csv")
    on.exit(unlink(temp_file), add = TRUE)
    utils::write.csv(result, temp_file, row.names = FALSE)
    if (!file.copy(temp_file, cache_file, overwrite = TRUE)) {
      stop(sprintf("could not write article-count cache: %s", cache_file), call. = FALSE)
    }
  }
  result
}

.ni_index_counts_cache_file <- function(root, countries, dictionary, groups, encoding,
                                         dedupe, rules, country_col, site_col, month_col,
                                         title_col, text_col, start, end, windows, cache) {
  if (is.null(cache) || identical(cache, FALSE)) return(NULL)
  if (identical(cache, TRUE)) {
    cache_path <- file.path(tools::R_user_dir("capenewsindex", "cache"),
                            "index-count-cache")
  } else if (is.character(cache) && length(cache) == 1L && nzchar(cache)) {
    cache_path <- path.expand(cache)
  } else {
    stop("cache must be FALSE, TRUE, or a non-empty cache path.", call. = FALSE)
  }
  if (dir.exists(cache_path) || !nzchar(tools::file_ext(cache_path))) {
    cache_dir <- cache_path
    cache_stem <- "index-counts"
  } else {
    cache_dir <- dirname(cache_path)
    cache_stem <- tools::file_path_sans_ext(basename(cache_path))
  }

  files <- unlist(lapply(countries, function(country) {
    .ni_list_article_files(file.path(root, country))
  }), use.names = FALSE)
  if (!length(files)) return(NULL)
  month <- basename(dirname(files))
  wanted <- rep(TRUE, length(files))
  if (!is.null(start)) wanted <- wanted & month >= start
  if (!is.null(end)) wanted <- wanted & month <= end
  if (!is.null(windows)) {
    inside <- rep(FALSE, length(files))
    for (window in windows) {
      inside <- inside | (month >= window[1] & month <= window[2])
    }
    wanted <- wanted & inside
  }
  files <- files[wanted]
  if (!length(files)) return(NULL)
  info <- file.info(files)
  file_table <- data.frame(
    path = normalizePath(files, winslash = "/", mustWork = TRUE),
    size = info$size,
    modified = as.numeric(info$mtime),
    stringsAsFactors = FALSE
  )
  file_table <- file_table[order(file_table$path), , drop = FALSE]
  key <- digest::digest(
    list(
      root = normalizePath(root, winslash = "/", mustWork = TRUE),
      files = file_table,
      dictionary = dictionary_fingerprint(dictionary),
      groups = groups,
      encoding = encoding,
      dedupe = dedupe,
      rules = rules_check(rules),
      columns = c(country_col, site_col, month_col, title_col, text_col),
      start = start, end = end, windows = windows
    ),
    algo = "sha256"
  )
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  file.path(cache_dir, paste0(cache_stem, "-", key, ".csv"))
}

#' Frozen history scaling parameters for a country index
#'
#' @param start,end The `"YYYY-MM"` history window.
#' @param mu A named numeric vector (country -> mu).
#' @param sigma A named list of named numeric vectors (country -> site -> sigma).
#' @param dictionary_fingerprint Optional fingerprint (see [dictionary_fingerprint()]).
#' @return An object of class `ni_history`.
#' @export
new_history <- function(start, end, mu, sigma, dictionary_fingerprint = "") {
  structure(list(start = start, end = end, mu = mu, sigma = sigma,
                 dictionary_fingerprint = dictionary_fingerprint,
                 library_version = as.character(utils::packageVersion("capenewsindex"))),
            class = "ni_history")
}

#' Newspapers retained for a country's history
#' @param history A `ni_history` object.
#' @param country A country name.
#' @return A sorted character vector of site names.
#' @export
history_retained_sites <- function(history, country) {
  sort(names(history$sigma[[country]]))
}

#' @export
print.ni_history <- function(x, ...) {
  countries <- sort(names(x$mu))
  if (!length(countries)) {
    cat(sprintf("<ni_history %s..%s, 0 countries>\n", x$start, x$end))
    return(invisible(x))
  }
  shown <- utils::head(countries, 5)
  details <- paste(sprintf("%s (%d sites)", shown, vapply(shown, function(c) length(history_retained_sites(x, c)), integer(1))), collapse = ", ")
  more <- if (length(countries) > length(shown)) sprintf(", ... +%d more", length(countries) - length(shown)) else ""
  cat(sprintf("<ni_history %s..%s, %d countries, e.g. %s%s>\n", x$start, x$end, length(countries), details, more))
  invisible(x)
}

#' Save/load a history to/from JSON
#' @param history A `ni_history` object.
#' @param path File path.
#' @name history_io
#' @export
history_save <- function(history, path) {
  payload <- list(start = history$start, end = history$end,
                   dictionary_fingerprint = history$dictionary_fingerprint,
                   library_version = history$library_version, countries = stats::setNames(list(), character()))
  for (country in sort(names(history$mu))) {
    payload$countries[[country]] <- list(mu = history$mu[[country]], sites = as.list(history$sigma[[country]]))
  }
  writeLines(jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, digits = 17), path, useBytes = TRUE)
  invisible(path)
}

#' @rdname history_io
#' @export
history_load <- function(path) {
  payload <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  countries <- payload$countries
  mu <- setNames(vapply(countries, function(c) as.numeric(c$mu), numeric(1)), names(countries))
  sigma <- lapply(countries, function(c) {
    s <- c$sites
    if (is.list(s)) unlist(s) else s
  })
  names(sigma) <- names(countries)
  new_history(payload$start, payload$end, mu, sigma,
              dictionary_fingerprint = payload$dictionary_fingerprint %||% "")
}

.ni_sd_pop <- function(x) {
  if (length(x) < 1) return(NA_real_)
  m <- mean(x)
  sqrt(mean((x - m)^2))
}

#' Fit newspaper standard deviations and country means over `[start, end]`
#'
#' A newspaper is retained for a country's history if it has at least two
#' monthly observations in the window and a nonzero population standard
#' deviation of its EPU article share; a newspaper with constant or
#' single-month coverage cannot be standardised and is dropped.
#'
#' @param counts A counts table (as from [index_count()]/[index_count_archive()]).
#' @param start,end The inclusive `"YYYY-MM"` history window.
#' @param dictionary_fingerprint Optional fingerprint to record.
#' @return A `ni_history` object.
#' @export
index_fit_history <- function(counts, start, end, dictionary_fingerprint = "") {
  window <- counts[counts$year_month >= start & counts$year_month <= end & counts$all_articles > 0, , drop = FALSE]
  window$S_it <- window$epu_articles / window$all_articles

  sigma <- list()
  if (nrow(window)) {
    for (country in unique(window$country)) {
      for (site in unique(window$site[window$country == country])) {
        values <- window$S_it[window$country == country & window$site == site]
        if (length(values) < 2) next
        sd <- .ni_sd_pop(values)
        if (sd > 0) sigma[[country]][[site]] <- sd
      }
    }
  }

  mu <- list()
  for (country in names(sigma)) {
    site_sigma <- sigma[[country]]
    country_rows <- window[window$country == country & window$site %in% names(site_sigma), , drop = FALSE]
    if (!nrow(country_rows)) next
    country_rows$N_it <- country_rows$S_it / unlist(site_sigma[country_rows$site])
    m_t <- tapply(country_rows$N_it, country_rows$year_month, mean)
    if (length(m_t)) mu[[country]] <- mean(m_t)
  }

  countries_with_mu <- names(mu)
  sigma <- sigma[names(sigma) %in% countries_with_mu]
  mu_vec <- unlist(mu)
  new_history(start, end, mu_vec, sigma, dictionary_fingerprint = dictionary_fingerprint)
}

#' Score every country-month in `counts` against a frozen history
#'
#' @param counts A counts table.
#' @param history A `ni_history` object (from [index_fit_history()]).
#' @return A data frame with `country`, `year_month`, `EPU`, `M_t`, `mu`, `n_sites`.
#' @export
index_score <- function(counts, history) {
  working <- counts[counts$all_articles > 0, , drop = FALSE]
  working$S_it <- working$epu_articles / working$all_articles

  rows <- list()
  for (country in names(history$mu)) {
    mu <- history$mu[[country]]
    site_sigma <- history$sigma[[country]]
    country_rows <- working[working$country == country & working$site %in% names(site_sigma), , drop = FALSE]
    if (!nrow(country_rows)) next
    country_rows$N_it <- country_rows$S_it / unlist(site_sigma[country_rows$site])
    for (ym in sort(unique(country_rows$year_month))) {
      month_rows <- country_rows[country_rows$year_month == ym, , drop = FALSE]
      m_t <- mean(month_rows$N_it)
      rows[[length(rows) + 1]] <- data.frame(
        country = country, year_month = ym, EPU = 100.0 * m_t / mu, M_t = m_t, mu = mu,
        n_sites = length(unique(month_rows$site)), stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) {
    return(data.frame(country = character(0), year_month = character(0), EPU = numeric(0),
                       M_t = numeric(0), mu = numeric(0), n_sites = integer(0), stringsAsFactors = FALSE))
  }
  result <- do.call(rbind, rows)
  result[order(result$country, result$year_month), , drop = FALSE]
}

#' Compute an in-sample index over a single window (no-history variant)
#'
#' Fits `sigma`/`mu` from `[start, end]` and scores that same window against
#' them; nothing is frozen or reused for a later period.
#'
#' @param counts A counts table.
#' @param start,end The inclusive `"YYYY-MM"` window.
#' @return A data frame as from [index_score()].
#' @export
index_compute_index <- function(counts, start, end) {
  window <- counts[counts$year_month >= start & counts$year_month <= end, , drop = FALSE]
  history <- index_fit_history(window, start, end)
  index_score(window, history)
}

#' Score one or more later windows against a frozen history (with-history variant)
#'
#' @param counts A counts table.
#' @param history A `ni_history` object.
#' @param windows A list of `c(start, end)` inclusive `"YYYY-MM"` pairs.
#' @return A data frame as from [index_score()], with an added `window` column (`"start:end"`).
#' @export
index_score_windows <- function(counts, history, windows) {
  parts <- list()
  for (w in windows) {
    start <- w[1]; end <- w[2]
    window_counts <- counts[counts$year_month >= start & counts$year_month <= end, , drop = FALSE]
    scored <- index_score(window_counts, history)
    scored$window <- paste0(start, ":", end)
    parts[[length(parts) + 1]] <- scored
  }
  cols <- c("window", "country", "year_month", "EPU", "M_t", "mu", "n_sites")
  if (!length(parts)) {
    empty <- data.frame(window = character(0), country = character(0), year_month = character(0),
                        EPU = numeric(0), M_t = numeric(0), mu = numeric(0), n_sites = integer(0))
    return(empty)
  }
  result <- do.call(rbind, parts)[cols]
  result[order(result$window, result$country, result$year_month), , drop = FALSE]
}
