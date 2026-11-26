#' Article deduplication within a country-month
#'
#' Articles are deduplicated primarily by their link. When the link is
#' missing, the title and text stand in for it, so two copies of the same
#' story with no link still collapse to one row.
#'
#' Two rule sets (see [rules]): `"cape"` (the default) uses the keys of
#' CAPE's EPU index -- [dedup_cape_canonical_url()], or `title + text`
#' (stripped, lower case) for an article without a link; an article with
#' neither is never treated as a duplicate. `"legacy"` uses
#' [dedup_canonical_url()] and the normalized title and text.
#'
#' @name dedup
#' @keywords internal
NULL

.ni_tracking_params <- c("utm_source", "utm_medium", "utm_campaign", "utm_term", "utm_content",
                        "fbclid", "gclid", "mc_cid", "mc_eid")

#' @keywords internal
.ni_url_parts <- function(url) {
  m <- regexpr("^(?:([a-zA-Z][a-zA-Z0-9+.-]*):)?(?://([^/?#]*))?([^?#]*)(?:\\?([^#]*))?(?:#(.*))?$",
               url, perl = TRUE)
  if (m == -1) return(list(scheme = "", netloc = "", path = "", query = "", fragment = ""))
  starts <- attr(m, "capture.start")[1, ]
  lens <- attr(m, "capture.length")[1, ]
  parts <- lapply(seq_len(5), function(i) if (lens[i] <= 0) "" else substr(url, starts[i], starts[i] + lens[i] - 1))
  list(scheme = parts[[1]], netloc = parts[[2]], path = parts[[3]], query = parts[[4]], fragment = parts[[5]])
}

.ni_url_hostname <- function(netloc) {
  host <- sub("^[^@]*@", "", netloc)
  host <- sub(":\\d*$", "", host)
  tolower(host)
}

#' @keywords internal
.ni_parse_qsl <- function(query) {
  if (!nzchar(query)) return(list(keys = character(0), values = character(0), raw = character(0)))
  items <- strsplit(query, "&", fixed = TRUE)[[1]]
  items <- items[nzchar(items)]
  keys <- character(length(items)); values <- character(length(items))
  for (i in seq_along(items)) {
    kv <- items[i]
    eq <- regexpr("=", kv, fixed = TRUE)[1]
    if (eq == -1) { keys[i] <- utils::URLdecode(kv); values[i] <- "" } else {
      keys[i] <- utils::URLdecode(substr(kv, 1, eq - 1))
      values[i] <- utils::URLdecode(substr(kv, eq + 1, nchar(kv)))
    }
  }
  list(keys = keys, values = values, raw = items)
}

.ni_url_unsplit <- function(scheme, netloc, path, query) {
  prefix <- if (nzchar(scheme)) paste0(scheme, ":") else ""
  if (nzchar(netloc) || identical(scheme, "")) prefix <- paste0(prefix, "//", netloc)
  out <- paste0(prefix, path)
  if (nzchar(query)) out <- paste0(out, "?", query)
  out
}

#' Normalize a URL for deduplication (`rules = "legacy"`)
#'
#' Lower-cased scheme/host, no fragment, no tracking query parameters, no
#' trailing slash.
#'
#' @param url A URL (character scalar), or `NA`/empty for "no link".
#' @return A single character string (`""` for a missing or empty URL).
#' @export
dedup_canonical_url <- function(url) {
  text <- if (match_is_missing(url)) "" else trimws(as.character(url))
  if (!nzchar(text)) return("")
  parts <- .ni_url_parts(text)
  scheme <- tolower(parts$scheme)
  netloc <- tolower(parts$netloc)
  path <- sub("/+$", "", parts$path)
  qsl <- .ni_parse_qsl(parts$query)
  keep <- !tolower(qsl$keys) %in% .ni_tracking_params
  keys <- qsl$keys[keep]; values <- qsl$values[keep]
  if (length(keys)) {
    ord <- order(keys, values)
    pairs <- paste0(utils::URLencode(keys[ord], reserved = TRUE), "=", utils::URLencode(values[ord], reserved = TRUE))
    query <- paste(pairs, collapse = "&")
  } else query <- ""
  .ni_url_unsplit(scheme, netloc, path, query)
}

.ni_ignored_query <- "^(utm_.*|fbclid|gclid|msclkid|mc_[a-z]+|amp|output|ref|ref_src|share|shared|source|from|via|replytocom|fb_.*|igshid|s|cn-reloaded|doing_wp_cron|lang|hl)$"
.ni_script_path <- "(^/$|\\.(php\\d?|aspx?|jsp|cfm|cgi|pl|html?)$|/index$)"

.ni_article_query <- function(path, query) {
  if (!nzchar(query) || !grepl(.ni_script_path, path, ignore.case = TRUE, perl = TRUE)) return("")
  items <- strsplit(query, "&", fixed = TRUE)[[1]]
  items <- items[nzchar(items)]
  parts <- character(0)
  for (item in items) {
    eq <- regexpr("=", item, fixed = TRUE)[1]
    if (eq == -1) { k <- item; v <- ""; has_eq <- FALSE } else { k <- substr(item, 1, eq - 1); v <- substr(item, eq + 1, nchar(item)); has_eq <- TRUE }
    if (!grepl(.ni_ignored_query, k, ignore.case = TRUE, perl = TRUE)) {
      parts <- c(parts, if (nzchar(v) || has_eq) paste0(k, "=", v) else k)
    }
  }
  if (!length(parts)) return("")
  paste0("?", paste(sort(parts), collapse = "&"))
}

#' The CAPE EPU index's link key (`rules = "cape"`)
#'
#' Host without `www`, path without repeated or trailing slashes, plus the
#' query only where it identifies the article -- all lower case.
#'
#' @param url A URL (character scalar), or `NA`/empty for "no link".
#' @return A single character string (`""` for a missing or unreadable link).
#' @export
dedup_cape_canonical_url <- function(url) {
  if (match_is_missing(url)) return("")
  text <- trimws(as.character(url))
  parts <- .ni_url_parts(text)
  host <- .ni_url_hostname(parts$netloc)
  if (startsWith(host, "www.")) host <- substr(host, 5, nchar(host))
  if (!nzchar(host)) return("")
  path <- gsub("/{2,}", "/", if (nzchar(parts$path)) parts$path else "/")
  if (!identical(path, "/")) {
    path <- sub("/+$", "", path)
    if (!nzchar(path)) path <- "/"
  }
  tolower(paste0(host, path, .ni_article_query(path, parts$query)))
}

#' The duplicate key of one article
#'
#' @param url,title,text Scalars (or `NA`) for one article.
#' @param rules `"cape"` or `"legacy"` (see [rules]).
#' @return A single character string; `""` means "never a duplicate".
#' @export
dedup_article_key <- function(url, title, text, rules = "cape") {
  if (rules_check(rules) == "cape") {
    key <- dedup_cape_canonical_url(url)
    if (nzchar(key)) return(paste0("u", key))
    t <- if (match_is_missing(title)) "" else tolower(trimws(as.character(title)))
    x <- if (match_is_missing(text)) "" else tolower(trimws(as.character(text)))
    fallback <- paste0(t, "\n", x)
    if (nzchar(trimws(fallback))) return(paste0("t", fallback))
    return("")
  }
  key <- dedup_canonical_url(url)
  if (nzchar(key)) return(paste0("u", key))
  paste0("t", match_normalize(title), "\x1f", match_normalize(text))
}

#' Drop duplicate articles within each group
#'
#' A row is a duplicate of an earlier row in the same `group_cols` group if
#' they have the same [dedup_article_key()]: the same link, or, for articles
#' without a link, the same title and text. The first occurrence in the
#' input is kept. With `rules = "cape"` an article with no link, title or
#' text is never dropped.
#'
#' @param articles A data frame with `url`, `title`, `text` and the grouping columns.
#' @param group_cols Columns defining a group (default `c("country", "year_month")`).
#' @param url_col,title_col,text_col Column names (defaults `"url"`, `"title"`, `"text"`).
#' @param rules `"cape"` (default) or `"legacy"`.
#' @return A copy of `articles` with duplicate rows removed.
#' @export
dedup_dedupe <- function(articles, group_cols = c("country", "year_month"),
                          url_col = "url", title_col = "title", text_col = "text", rules = "cape") {
  if (!nrow(articles)) return(articles)
  rules <- rules_check(rules)
  working <- articles
  if ("year_month" %in% group_cols && !("year_month" %in% names(working)) && "date" %in% names(working)) {
    working$year_month <- substr(as.character(working$date), 1, 7)
  }
  missing_cols <- setdiff(group_cols, names(working))
  if (length(missing_cols)) stop(sprintf("missing grouping column(s): %s", paste(missing_cols, collapse = ", ")), call. = FALSE)

  n <- nrow(working)
  keys <- character(n)
  url_v <- working[[url_col]]; title_v <- working[[title_col]]; text_v <- working[[text_col]]
  for (i in seq_len(n)) keys[i] <- dedup_article_key(url_v[i], title_v[i], text_v[i], rules)
  hashed <- ifelse(nzchar(keys), paste0("sha256:", vapply(keys, digest_sha256, character(1))), "")

  working[["._orig_order"]] <- seq_len(n)
  working[["._dedup_key"]] <- hashed
  no_key <- hashed == ""
  kept <- if (rules == "cape") working[no_key, , drop = FALSE] else working[0, , drop = FALSE]
  rest <- if (rules == "cape") working[!no_key, , drop = FALSE] else working
  key_cols <- rest[c(group_cols, "._dedup_key")]
  rest <- rest[!duplicated(key_cols), , drop = FALSE]

  out <- rbind(kept, rest)
  out <- out[order(out[["._orig_order"]]), , drop = FALSE]
  out[["._orig_order"]] <- NULL
  out[["._dedup_key"]] <- NULL
  rownames(out) <- NULL
  out
}
