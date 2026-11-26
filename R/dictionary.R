#' Keyword dictionaries: one set of keyword groups per country
#'
#' A dictionary maps each country to named keyword groups -- `economic`,
#' `policy`, `uncertainty`, `trade`, `energy`, or any group you name
#' yourself. An index is defined by the groups it requires: an article counts
#' when it contains at least one term from *every* required group (EPU =
#' economic + policy + uncertainty; TPU = trade + policy + uncertainty; ...).
#'
#' Keywords can be read from Excel/CSV (columns `country`, `group`, `term`), a
#' plain-text file, JSON (simple or the EPTU schema with `ECONOMY_TERMS`-style
#' keys), or an R list -- see [dictionary_read()].
#'
#' @name dictionary
#' @keywords internal
NULL

#' The groups used by the EPU index
#' @export
EPU_GROUPS <- c("economic", "policy", "uncertainty")

.ni_group_aliases <- c(economy = "economic", econ = "economic", e = "economic", p = "policy",
                       u = "uncertainty", t = "trade", eg = "energy")

#' Normalise a keyword-group name
#'
#' Lower-cases, collapses whitespace/underscores, drops a trailing `" terms"`
#' (so `"ECONOMY_TERMS"` becomes `"economic"`), and expands short aliases.
#'
#' @param name A group name (character scalar).
#' @return The normalised group name.
#' @export
group_name <- function(name) {
  key <- tolower(trimws(gsub("_", " ", as.character(name))))
  key <- gsub("\\s+", " ", key)
  key <- trimws(key)
  if (grepl("\\sterms$", key)) key <- sub("\\sterms$", "", key)
  key <- unname(ifelse(key %in% names(.ni_group_aliases), .ni_group_aliases[key], key))
  key <- gsub(" ", "_", key)
  if (!nzchar(key) || !grepl("^[^\\W\\d][\\w \\-]{0,40}$", key, perl = TRUE)) {
    stop(sprintf("%s is not a usable keyword group name (use words like economic, policy, uncertainty).",
                 deparse(name)), call. = FALSE)
  }
  key
}

.ni_clean_terms <- function(values) {
  values <- values[!is.na(values)]
  values <- trimws(as.character(values))
  values <- values[nzchar(values) & tolower(values) != "nan"]
  unique(values)
}

#' Build a country dictionary entry
#' @keywords internal
.ni_country_dictionary <- function(country, groups = list(), languages = character(0)) {
  structure(list(country = country, groups = groups, languages = languages),
            class = "ni_country_dictionary")
}

#' Terms of one group for a country entry
#'
#' @param entry A country dictionary entry (from `dictionary$countries[[country]]`).
#' @param group A group name.
#' @return A character vector of terms (empty if the country has none).
#' @export
country_dictionary_terms <- function(entry, group) {
  key <- group_name(group)
  if (is.null(entry) || is.null(entry$groups[[key]])) character(0) else entry$groups[[key]]
}

.ni_build_dictionary <- function(rows, source = NULL, schema = "", meta = list()) {
  countries_list <- list()
  for (country in names(rows)) {
    groups <- rows[[country]]
    languages <- groups[["languages"]]
    if (is.null(languages)) languages <- character(0)
    groups[["languages"]] <- NULL
    cleaned <- lapply(groups, .ni_clean_terms)
    cleaned <- cleaned[vapply(cleaned, length, integer(1)) > 0]
    countries_list[[trimws(country)]] <- .ni_country_dictionary(trimws(country), cleaned, languages)
  }
  structure(list(countries = countries_list, schema = schema, source = source, meta = meta),
            class = "ni_dictionary")
}

.ni_add_shared <- function(rows, shared) {
  if (!length(shared)) return(rows)
  for (country in names(rows)) {
    for (g in names(shared)) {
      rows[[country]][[g]] <- c(rows[[country]][[g]], shared[[g]])
    }
  }
  rows
}

#' Get one country's entry from a dictionary
#'
#' @param dictionary A dictionary (from [dictionary_read()] or similar).
#' @param country A country name.
#' @return A country dictionary entry, or `NULL` if absent.
#' @export
dictionary_get <- function(dictionary, country) {
  dictionary$countries[[country]]
}

#' Keywords for a set of countries, expanding the shared `"*"` entry
#'
#' @param dictionary A dictionary.
#' @param names A character vector of country names.
#' @return A dictionary restricted to `names`, using the `"*"` (every
#'   country) entry for any name without its own entry.
#' @export
dictionary_for_countries <- function(dictionary, names) {
  shared <- dictionary$countries[["*"]]
  if (is.null(shared)) return(dictionary)
  picked <- list()
  for (n in as.character(names)) {
    picked[[n]] <- if (!is.null(dictionary$countries[[n]])) dictionary$countries[[n]] else shared
  }
  dictionary$countries <- picked
  dictionary
}

#' Every group name used by any country, in first-seen order
#'
#' @param dictionary A dictionary.
#' @return A character vector of group names.
#' @export
dictionary_group_names <- function(dictionary) {
  names <- character(0)
  for (entry in dictionary$countries) {
    names <- c(names, names(entry$groups))
  }
  unique(names)
}

#: The keyword template shipped with the package (CAPE's production
#: dictionary): 54 African countries; economic, policy, uncertainty and trade
#: terms. Only used when asked for via dictionary_load(TEMPLATE_PATH) /
#: keywords_template() -- never as a silent default.
.ni_template_path <- function() {
  system.file("extdata", "eptu_country_keywords.json", package = "capenewsindex")
}

#' Load an EPTU-schema JSON keyword file
#'
#' Every `*_TERMS` list (e.g. `ECONOMY_TERMS`, `ENERGY_TERMS`) becomes a
#' group. The bundled template is `dictionary_load(TEMPLATE_PATH)`.
#'
#' @param path Path to a JSON file.
#' @return A dictionary.
#' @export
dictionary_load <- function(path) {
  raw <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  entries <- if (!is.null(raw[["countries"]])) raw[["countries"]] else raw
  entries <- entries[!startsWith(names(entries), "_")]
  entries <- entries[vapply(entries, is.list, logical(1))]
  rows <- list()
  for (country in names(entries)) {
    payload <- entries[[country]]
    term_keys <- names(payload)[grepl("_TERMS$", toupper(names(payload)))]
    groups <- list()
    for (k in term_keys) groups[[group_name(k)]] <- unlist(payload[[k]], use.names = FALSE)
    languages <- payload[["languages"]]
    groups[["languages"]] <- if (is.null(languages)) character(0) else unlist(languages, use.names = FALSE)
    rows[[country]] <- groups
  }
  meta <- raw[["_meta"]]
  meta <- if (is.null(meta)) list() else meta
  schema <- if (!is.null(meta[["schema"]])) meta[["schema"]] else ""
  .ni_build_dictionary(rows, source = path, schema = schema, meta = meta)
}

#' Audit a dictionary for empty groups and cross-group overlaps
#'
#' A term that normalises to the same text in two of `groups` would let one
#' word satisfy two requirements, which the index method does not allow.
#'
#' @param dictionary A dictionary.
#' @param groups Groups to check (default [EPU_GROUPS]).
#' @return A data frame of issue rows (zero rows if clean), columns `country`,
#'   `issue`, `component`/`components`, `terms`.
#' @export
dictionary_validate <- function(dictionary, groups = EPU_GROUPS) {
  groups <- vapply(groups, group_name, character(1))
  rows <- list()
  for (country in names(dictionary$countries)) {
    entry <- dictionary$countries[[country]]
    normalized <- lapply(groups, function(g) {
      terms <- country_dictionary_terms(entry, g)
      unique(match_normalize(terms[nzchar(trimws(terms))]))
    })
    names(normalized) <- groups
    for (g in groups) {
      if (!length(country_dictionary_terms(entry, g))) {
        rows[[length(rows) + 1]] <- data.frame(country = country, issue = "empty_component",
                                                component = g, terms = NA_character_,
                                                stringsAsFactors = FALSE)
      }
    }
    if (length(groups) >= 2) {
      for (i in seq_len(length(groups) - 1)) {
        for (j in seq(i + 1, length(groups))) {
          overlap <- intersect(normalized[[groups[i]]], normalized[[groups[j]]])
          if (length(overlap)) {
            rows[[length(rows) + 1]] <- data.frame(
              country = country, issue = "cross_component_overlap",
              component = paste(groups[i], groups[j], sep = "/"),
              terms = paste(sort(overlap), collapse = ", "), stringsAsFactors = FALSE)
          }
        }
      }
    }
  }
  if (!length(rows)) {
    return(data.frame(country = character(0), issue = character(0), component = character(0),
                       terms = character(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

#' A stable hash of the exact dictionary contents
#'
#' Same countries, languages and terms (in any order) give the same value;
#' any change gives a different one. Saved histories record it so a later,
#' differently worded dictionary is noticed.
#'
#' @param dictionary A dictionary.
#' @return A single character string (a SHA-256 hex digest).
#' @export
dictionary_fingerprint <- function(dictionary) {
  canonical <- list()
  for (country in sort(names(dictionary$countries))) {
    entry <- dictionary$countries[[country]]
    row <- list(languages = sort(entry$languages))
    for (g in sort(names(entry$groups))) {
      row[[g]] <- sort(match_normalize(entry$groups[[g]]))
    }
    canonical[[country]] <- row
  }
  blob <- jsonlite::toJSON(canonical, auto_unbox = TRUE)
  digest_sha256(as.character(blob))
}

# ---------------------------------------------------------------------------
# Plain formats: a sheet, an R list, a text file, JSON
# ---------------------------------------------------------------------------

#' Keywords from a table with `country`, `group` and `term` columns
#'
#' One term per row. A row whose country is `"*"` (or `"all"`) applies to
#' every country in the table.
#'
#' @param table A data frame with columns `country`, `group` (or `component`/
#'   `category`/`type`) and `term` (or `keyword`/`word`/`phrase`), matched by
#'   name case-insensitively.
#' @param source Optional path recorded on the result.
#' @return A dictionary.
#' @export
dictionary_from_table <- function(table, source = NULL) {
  cols <- tolower(trimws(names(table)))
  country_col <- which(cols == "country")[1]
  group_col <- which(cols %in% c("group", "component", "category", "type"))[1]
  term_col <- which(cols %in% c("term", "keyword", "word", "phrase"))[1]
  if (is.na(country_col) || is.na(group_col) || is.na(term_col)) {
    stop(paste0("The keyword sheet needs three columns: country, group, term ",
                "(group = economic / policy / uncertainty / ...). Columns found: ",
                paste(names(table), collapse = ", ")), call. = FALSE)
  }
  country_v <- as.character(table[[country_col]])
  group_v <- as.character(table[[group_col]])
  term_v <- as.character(table[[term_col]])
  rows <- list()
  shared <- list()
  for (i in seq_along(term_v)) {
    term <- term_v[i]
    group <- group_v[i]
    if (is.na(term) || is.na(group) || !nzchar(trimws(term))) next
    name <- if (is.na(country_v[i])) "" else trimws(country_v[i])
    g <- group_name(group)
    if (tolower(name) %in% c("*", "all", "")) {
      shared[[g]] <- c(shared[[g]], term)
    } else {
      if (is.null(rows[[name]])) rows[[name]] <- list()
      rows[[name]][[g]] <- c(rows[[name]][[g]], term)
    }
  }
  if (!length(rows)) {
    stop("The keyword sheet has no country rows (country = * only applies to named countries).", call. = FALSE)
  }
  rows <- .ni_add_shared(rows, shared)
  .ni_build_dictionary(rows, source = source)
}

#' Keywords from an R list
#'
#' Either per country -- `list(Nigeria = list(economic = c(...), policy =
#' c(...), uncertainty = c(...)))` -- or one set of groups for every country
#' -- `list(economic = c(...), ...)` (stored under the country `"*"`).
#'
#' @param data A named list.
#' @return A dictionary.
#' @export
dictionary_from_dict <- function(data) {
  if (!is.list(data) || !length(data)) stop("Keywords must be a non-empty list.", call. = FALSE)
  same_for_all <- all(vapply(data, function(v) is.character(v) || is.numeric(v), logical(1)))
  if (same_for_all) {
    groups <- list()
    for (k in names(data)) groups[[group_name(k)]] <- as.character(data[[k]])
    return(.ni_build_dictionary(list("*" = groups)))
  }
  rows <- list()
  for (country in names(data)) {
    groups <- data[[country]]
    if (!is.list(groups)) {
      stop(sprintf("Keywords for %s must be a list like list(economic = c(...), policy = c(...), uncertainty = c(...)).",
                   deparse(country)), call. = FALSE)
    }
    renamed <- list()
    for (k in names(groups)) {
      key <- if (identical(k, "languages")) "languages" else group_name(k)
      renamed[[key]] <- groups[[k]]
    }
    rows[[country]] <- renamed
  }
  .ni_build_dictionary(rows)
}

.ni_known_groups <- c(EPU_GROUPS, "trade", "energy")

#' Keywords from the plain-text format
#'
#' One term per line:
#'
#' ```
#' # Lines starting with # are comments.
#' [Nigeria]
#' economic:
#' economy
#' exchange rate
#'
#' policy:
#' central bank
#'
#' uncertainty:
#' risk
#'
#' [*]                 <- terms here are added to every country
#' uncertainty:
#' volatility
#' ```
#'
#' A group starts with its name and a colon (`economic:`, `trade:`,
#' `energy:`, or any name of your own). `policy: central bank` on one line
#' also works for a single term.
#'
#' @param text The file's text (character scalar).
#' @param source Optional path recorded on the result.
#' @return A dictionary.
#' @export
dictionary_from_text <- function(text, source = NULL) {
  lines <- strsplit(text, "\r?\n")[[1]]
  rows <- list()
  country <- NULL
  group <- NULL
  for (number in seq_along(lines)) {
    line <- trimws(lines[number])
    if (!nzchar(line) || startsWith(line, "#")) next
    if (startsWith(line, "[") && endsWith(line, "]")) {
      country <- trimws(substr(line, 2, nchar(line) - 1))
      group <- NULL
      if (!nzchar(country)) stop(sprintf("Line %d: empty country name in brackets.", number), call. = FALSE)
      if (is.null(rows[[country]])) rows[[country]] <- list()
      next
    }
    header <- regmatches_header(line)
    is_known <- !is.null(header) && (!nzchar(trimws(header$rest)) || group_name(header$name) %in% .ni_known_groups)
    if (is_known) {
      if (is.null(country)) stop(sprintf("Line %d: put a [Country] line before %s.", number, deparse(header$name)), call. = FALSE)
      group <- group_name(header$name)
      if (is.null(rows[[country]][[group]])) rows[[country]][[group]] <- character(0)
      if (nzchar(trimws(header$rest))) rows[[country]][[group]] <- c(rows[[country]][[group]], trimws(header$rest))
      next
    }
    if (is.null(country) || is.null(group)) {
      stop(sprintf("Line %d: %s comes before a [Country] line and a group line such as 'economic:'.",
                   number, deparse(line)), call. = FALSE)
    }
    rows[[country]][[group]] <- c(rows[[country]][[group]], line)
  }
  shared <- rows[["*"]]
  if (is.null(shared)) shared <- rows[["all"]]
  rows[["*"]] <- NULL
  rows[["all"]] <- NULL
  if (!length(rows)) stop("The keyword file has no [Country] sections.", call. = FALSE)
  rows <- .ni_add_shared(rows, shared)
  .ni_build_dictionary(rows, source = source)
}

#' @keywords internal
regmatches_header <- function(line) {
  m <- regexpr("^\\s*([^\\W\\d][\\w \\-]{0,40}?)\\s*:\\s*(.*)$", line, perl = TRUE)
  if (m == -1) return(NULL)
  g <- attr(m, "capture.start")
  len <- attr(m, "capture.length")
  name <- substr(line, g[1], g[1] + len[1] - 1)
  rest <- substr(line, g[2], g[2] + len[2] - 1)
  list(name = name, rest = rest)
}

#' Keywords as plain text
#'
#' @param dictionary A dictionary.
#' @param countries Optional character vector limiting which countries are written.
#' @param groups Optional character vector limiting which groups are written.
#' @return A single character string (the file's text).
#' @export
dictionary_to_text <- function(dictionary, countries = NULL, groups = NULL) {
  lines <- c(
    "# Keywords: one [Country] section each, then one line per group ('economic:',",
    "# 'policy:', 'uncertainty:', 'trade:', ...), each followed by its terms, one per line.",
    "# A [*] section adds its terms to every country.",
    ""
  )
  for (country in names(dictionary$countries)) {
    if (!is.null(countries) && !(country %in% countries)) next
    entry <- dictionary$countries[[country]]
    lines <- c(lines, paste0("[", country, "]"))
    use_groups <- if (!is.null(groups)) groups else names(entry$groups)
    for (g in use_groups) {
      lines <- c(lines, paste0(g, ":"), country_dictionary_terms(entry, g), "")
    }
  }
  paste(lines, collapse = "\n")
}

.ni_read_json_dict <- function(path) {
  raw <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  rows <- if (!is.null(raw[["countries"]])) raw[["countries"]] else raw
  rows <- rows[!startsWith(names(rows), "_")]
  is_eptu <- any(vapply(rows, function(v) is.list(v) && any(grepl("_TERMS$", toupper(names(v)))), logical(1)))
  if (is_eptu) return(dictionary_load(path))
  data <- lapply(rows, function(v) lapply(v, function(x) unlist(x, use.names = FALSE)))
  d <- dictionary_from_dict(data)
  d$source <- path
  d
}

#' Read keywords from any supported form
#'
#' @param keywords A dictionary, an R list, a data frame, or a path to a
#'   `.xlsx`/`.xls`, `.csv`, `.txt` or `.json` keyword file.
#' @return A dictionary.
#' @export
dictionary_read <- function(keywords) {
  if (inherits(keywords, "ni_dictionary")) return(keywords)
  if (is.data.frame(keywords)) return(dictionary_from_table(keywords))
  if (is.list(keywords) && is.null(attr(keywords, "class"))) return(dictionary_from_dict(keywords))
  path <- as.character(keywords)
  if (!file.exists(path)) stop(sprintf("Keyword file not found: %s", path), call. = FALSE)
  suffix <- tolower(tools::file_ext(path))
  if (suffix == "json") return(.ni_read_json_dict(path))
  if (suffix %in% c("xlsx", "xls")) {
    if (!requireNamespace("openxlsx", quietly = TRUE)) {
      stop("Reading .xlsx keyword files requires the openxlsx package.", call. = FALSE)
    }
    return(dictionary_from_table(openxlsx::read.xlsx(path), source = path))
  }
  if (suffix == "csv") return(dictionary_from_table(.ni_read_csv_utf8(path), source = path))
  if (suffix == "txt") return(dictionary_from_text(.ni_read_text_utf8(path), source = path))
  stop(sprintf("Keyword file must be .xlsx, .csv, .txt or .json (got %s).", basename(path)), call. = FALSE)
}

#' All keywords as one readable table
#'
#' @param dictionary A dictionary.
#' @param countries Optional character vector limiting which countries are included.
#' @param groups Optional character vector limiting which groups are included.
#' @return A data frame with columns `country`, `group`, `term`.
#' @export
dictionary_to_table <- function(dictionary, countries = NULL, groups = NULL) {
  out_country <- character(0)
  out_group <- character(0)
  out_term <- character(0)
  for (country in names(dictionary$countries)) {
    if (!is.null(countries) && !(country %in% countries)) next
    entry <- dictionary$countries[[country]]
    use_groups <- if (!is.null(groups)) groups else names(entry$groups)
    for (g in use_groups) {
      terms <- country_dictionary_terms(entry, g)
      if (length(terms)) {
        out_country <- c(out_country, rep(country, length(terms)))
        out_group <- c(out_group, rep(g, length(terms)))
        out_term <- c(out_term, terms)
      }
    }
  }
  data.frame(country = out_country, group = out_group, term = out_term, stringsAsFactors = FALSE)
}

#: Keyword file formats dictionary_save_keywords()/keywords_template() can
#: write, and dictionary_read() can read.
.ni_keyword_formats <- c("xlsx", "csv", "txt", "json")

#' Write keywords to a file
#'
#' The format follows `path`'s extension (`.xlsx`, `.csv`, `.txt` or `.json`).
#'
#' @param dictionary A dictionary.
#' @param path Output path.
#' @param countries Optional character vector limiting which countries are written.
#' @param groups Optional character vector limiting which groups are written.
#' @return `path`, invisibly.
#' @export
dictionary_save_keywords <- function(dictionary, path, countries = NULL, groups = NULL) {
  suffix <- tolower(tools::file_ext(path))
  if (!suffix %in% .ni_keyword_formats) {
    stop(sprintf("Choose a keyword file format: %s (got %s).",
                 paste(.ni_keyword_formats, collapse = ", "), basename(path)), call. = FALSE)
  }
  groups <- if (!is.null(groups)) vapply(groups, group_name, character(1)) else NULL
  table <- dictionary_to_table(dictionary, countries = countries, groups = groups)
  if (suffix == "csv") {
    .ni_write_csv_utf8(table, path)
  } else if (suffix == "xlsx") {
    if (!requireNamespace("openxlsx", quietly = TRUE)) {
      stop("Writing .xlsx keyword files requires the openxlsx package.", call. = FALSE)
    }
    openxlsx::write.xlsx(table, path, sheetName = "keywords", overwrite = TRUE)
  } else if (suffix == "txt") {
    writeLines(dictionary_to_text(dictionary, countries = countries, groups = groups), path, useBytes = TRUE)
  } else {
    data <- list()
    for (c in names(dictionary$countries)) {
      if (!is.null(countries) && !(c %in% countries)) next
      entry <- dictionary$countries[[c]]
      use_groups <- if (!is.null(groups)) groups else names(entry$groups)
      g_list <- list()
      for (g in use_groups) g_list[[g]] <- country_dictionary_terms(entry, g)
      data[[c]] <- g_list
    }
    writeLines(jsonlite::toJSON(data, auto_unbox = TRUE, pretty = TRUE), path, useBytes = TRUE)
  }
  invisible(path)
}

#' Write the bundled keyword template as an editable file
#'
#' Pick the format with the extension: `.xlsx` (Excel), `.csv`, `.txt` or
#' `.json`. The template is CAPE's production dictionary (54 African
#' countries; economic, policy, uncertainty and trade terms): replace or add
#' countries and groups (e.g. energy) for your own work.
#'
#' @param path Output path (default `"my_keywords.xlsx"`).
#' @param countries Optional character vector limiting which countries are written.
#' @param groups Optional character vector limiting which groups are written.
#' @return `path`, invisibly.
#' @export
keywords_template <- function(path = "my_keywords.xlsx", countries = NULL, groups = NULL) {
  template <- dictionary_load(.ni_template_path())
  out <- dictionary_save_keywords(template, path, countries = countries, groups = groups)
  n <- nrow(dictionary_to_table(template, countries = countries,
                                 groups = if (!is.null(groups)) vapply(groups, group_name, character(1)) else NULL))
  message(sprintf("Keyword template written to %s (%s terms). Edit it, then pass it as keywords=.",
                  tools::file_path_as_absolute(out), format(n, big.mark = ",")))
  invisible(out)
}
