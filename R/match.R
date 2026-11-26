#' Unicode-aware literal term matching
#'
#' Terms are matched as complete lexical units, not arbitrary substrings, so
#' abbreviations such as "EU" or "EAC" cannot match inside a longer word, while
#' whole phrases, apostrophes, hyphens and non-Latin scripts are matched
#' correctly. Word boundaries are determined from the Unicode character
#' category of each character (letters, numbers and combining marks count as
#' word characters), via \pkg{stringi}'s ICU-backed regular expressions, so
#' the same logic works for scripts that do not use ASCII word-boundary
#' conventions.
#'
#' @name match
#' @keywords internal
NULL

.ni_apostrophes <- c("\u2019", "\u2018", "`", "\u00b4")
.ni_dashes <- c("\u2010", "\u2011", "\u2012", "\u2013", "\u2014", "\u2212")

#' Is a value missing?
#'
#' `TRUE` for `NA` and for `NULL`, the two ways "no value" shows up in article
#' data read into R.
#'
#' @param value A scalar value.
#' @return A single logical.
#' @export
match_is_missing <- function(value) {
  is.null(value) || (length(value) == 1 && is.na(value))
}

#' Normalize text for matching
#'
#' Applies Unicode NFKC normalization, folds apostrophe and dash variants to a
#' single form, collapses whitespace, and case-folds the result. Used for both
#' dictionary terms and article text, so the two are compared on equal footing.
#'
#' @param value A character vector (or a scalar coercible to one).
#' @return A character vector of normalized text, same length as `value`.
#' @export
match_normalize <- function(value) {
  text <- ifelse(is.na(value), "", as.character(value))
  text <- stringi::stri_trans_nfkc(text)
  for (ch in .ni_apostrophes) text <- stringi::stri_replace_all_fixed(text, ch, "'")
  for (ch in .ni_dashes) text <- stringi::stri_replace_all_fixed(text, ch, "-")
  text <- stringi::stri_trim_both(stringi::stri_replace_all_regex(text, "\\s+", " "))
  stringi::stri_trans_tolower(text)
}

#' `light_normalize`: normalize without collapsing whitespace
#'
#' Everything [match_normalize()] does except collapsing whitespace runs,
#' which cannot change whether a term matches (whitespace is already a
#' non-word character for boundary checks, and a term's separators already
#' accept any run of whitespace/dashes). Kept as a distinct, cheaper function
#' for the hot path ([index_count()], [index_count_archive()]).
#'
#' @inheritParams match_normalize
#' @return A character vector of normalized text, same length as `value`.
#' @export
match_light_normalize <- function(value) {
  text <- ifelse(is.na(value), "", as.character(value))
  text <- stringi::stri_trans_nfkc(text)
  for (ch in .ni_apostrophes) text <- stringi::stri_replace_all_fixed(text, ch, "'")
  for (ch in .ni_dashes) text <- stringi::stri_replace_all_fixed(text, ch, "-")
  stringi::stri_trans_tolower(text)
}

.ni_is_word_char <- function(ch) {
  if (identical(ch, "")) return(FALSE)
  stringi::stri_detect_regex(ch, "^[\\p{L}\\p{N}\\p{M}]$")
}

#' Compile one term into an ICU regular expression
#'
#' The term's words are joined so a dash and a space are interchangeable
#' between them (matching how [match_normalize()] already folds dash variants
#' and whitespace runs), with a leading/trailing word-boundary assertion added
#' only on the side that starts/ends on a word character.
#'
#' @param term A single term (character scalar).
#' @return A single regular expression pattern (character scalar), ICU
#'   syntax, intended for `stringi`'s `*_regex` functions.
#' @keywords internal
.ni_compile_term <- function(term) {
  normalized <- match_normalize(term)
  if (!nzchar(normalized)) return("(?!x)x")
  seps <- stringi::stri_locate_all_regex(normalized, "[\\s-]+")[[1]]
  body_parts <- character(0)
  if (nrow(seps) == 1 && is.na(seps[1, 1])) {
    body_parts <- .ni_escape_regex(normalized)
  } else {
    pos <- 1
    for (i in seq_len(nrow(seps))) {
      start <- seps[i, 1]; end <- seps[i, 2]
      if (start > pos) body_parts <- c(body_parts, .ni_escape_regex(stringi::stri_sub(normalized, pos, start - 1)))
      body_parts <- c(body_parts, "(?:-|\\s)+")
      pos <- end + 1
    }
    if (pos <= stringi::stri_length(normalized)) {
      body_parts <- c(body_parts, .ni_escape_regex(stringi::stri_sub(normalized, pos, stringi::stri_length(normalized))))
    }
  }
  body <- paste(body_parts, collapse = "")
  first_char <- stringi::stri_sub(normalized, 1, 1)
  last_char <- stringi::stri_sub(normalized, -1, -1)
  left <- if (.ni_is_word_char(first_char)) "(?<![^\\W_])" else ""
  right <- if (.ni_is_word_char(last_char)) "(?![^\\W_])" else ""
  paste0(left, body, right)
}

.ni_escape_regex <- function(x) {
  special <- c("\\", ".", "+", "*", "?", "[", "^", "]", "$", "(", ")", "{", "}",
               "=", "!", "<", ">", "|", ":", "#", "/", "-")
  chars <- strsplit(x, "", fixed = TRUE)[[1]]
  escaped <- vapply(chars, function(ch) if (ch %in% special) paste0("\\", ch) else ch, character(1))
  paste(escaped, collapse = "")
}

#' Does one term occur in already-normalized text?
#'
#' @param normalized_text Text already passed through [match_normalize()] (or
#'   [match_light_normalize()]).
#' @param term A single term (not pre-normalized).
#' @return A logical vector, same length as `normalized_text`.
#' @export
match_term_matches <- function(normalized_text, term) {
  pattern <- .ni_compile_term(term)
  stringi::stri_detect_regex(normalized_text, pattern)
}

#' Find which dictionary terms occur in a piece of text
#'
#' @param text A character scalar (article title, body, or both).
#' @param terms A character vector of dictionary terms.
#' @return The distinct terms of `terms` found in `text`, in input order.
#' @export
match_find_terms <- function(text, terms) {
  normalized <- match_normalize(text)
  terms <- trimws(as.character(terms))
  terms <- terms[nzchar(terms)]
  if (!length(terms)) return(character(0))
  keys <- match_normalize(terms)
  keep <- !duplicated(keys) & vapply(terms, function(t) match_term_matches(normalized, t), logical(1))
  terms[keep]
}

#' Does any of `terms` occur in `text`?
#'
#' @inheritParams match_find_terms
#' @return A single logical.
#' @export
match_any_term_matches <- function(text, terms) {
  normalized <- match_normalize(text)
  terms <- trimws(as.character(terms))
  terms <- terms[nzchar(terms)]
  if (!length(terms)) return(FALSE)
  any(vapply(terms, function(t) match_term_matches(normalized, t), logical(1)))
}

#' One compiled alternation matching normalized text that contains any of `terms`
#'
#' Equivalent to `any(match_term_matches(text, term) for term in terms)` but
#' as a single pattern, so a whole vector of articles can be tested against a
#' keyword group in one vectorized call instead of one call per term.
#'
#' @inheritParams match_find_terms
#' @return A single ICU regular expression pattern (character scalar).
#' @export
match_component_pattern <- function(terms) {
  terms <- trimws(as.character(terms))
  terms <- terms[nzchar(terms)]
  if (!length(terms)) return("(?!x)x")
  keys <- match_normalize(terms)
  terms <- terms[!duplicated(keys)]
  bodies <- vapply(terms, .ni_compile_term, character(1))
  bodies <- bodies[bodies != "(?!x)x"]
  if (!length(bodies)) return("(?!x)x")
  paste0("(?:", bodies, ")", collapse = "|")
}

#' Baker, Bloom and Davis (2016) classification rule
#'
#' `TRUE` if the article contains at least one Economic, Policy, and
#' Uncertainty term.
#'
#' @param title Article title (character scalar).
#' @param body Article body/text (character scalar).
#' @param economic_terms,policy_terms,uncertainty_terms Character vectors of
#'   dictionary terms for each component.
#' @return A single logical.
#' @export
match_is_epu <- function(title, body, economic_terms, policy_terms, uncertainty_terms) {
  index_matches(
    list(economic_terms, policy_terms, uncertainty_terms),
    paste(ifelse(match_is_missing(title), "", title), ifelse(match_is_missing(body), "", body))
  )
}

#' Build an index matcher for two or more keyword groups
#'
#' `index_matcher(groups)` returns a predicate function: call it with text
#' already passed through [match_light_normalize()], and it returns `TRUE`
#' when the text has at least one term from *every* group. This is the EPU
#' rule generalised to any number of groups (TPU, ETU, a 4-group index, ...).
#'
#' @param groups A list of two or more character vectors of terms.
#' @return A function of one argument (normalized text) returning a logical.
#' @export
index_matcher <- function(groups) {
  if (length(groups) < 2) stop("An index needs at least two keyword groups.", call. = FALSE)
  patterns <- lapply(groups, match_component_pattern)
  empty <- any(vapply(groups, function(g) !length(trimws(as.character(g))[nzchar(trimws(as.character(g)))]), logical(1)))
  function(normalized_text) {
    if (empty) return(FALSE)
    for (p in patterns) {
      if (!stringi::stri_detect_regex(normalized_text, p)) return(FALSE)
    }
    TRUE
  }
}

#' Match many texts against an index matcher at once
#'
#' @param groups A list of two or more character vectors of terms.
#' @param text A character vector of raw (not yet normalized) text; title and
#'   body should already be concatenated by the caller.
#' @return A logical vector, same length as `text`.
#' @export
index_matches <- function(groups, text) {
  if (length(groups) < 2) stop("An index needs at least two keyword groups.", call. = FALSE)
  normalized <- match_light_normalize(text)
  patterns <- lapply(groups, match_component_pattern)
  hit <- rep(TRUE, length(normalized))
  for (p in patterns) {
    hit <- hit & stringi::stri_detect_regex(normalized, p)
  }
  hit
}
