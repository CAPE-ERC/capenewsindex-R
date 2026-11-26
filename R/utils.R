#' @keywords internal
`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x

#' SHA-256 hex digest of a string
#' @keywords internal
digest_sha256 <- function(text) {
  digest::digest(text, algo = "sha256", serialize = FALSE)
}

#' Read a CSV file that may start with a UTF-8 BOM (Excel's "utf-8-sig")
#' @keywords internal
.ni_read_csv_utf8 <- function(path, ...) {
  raw <- readBin(path, "raw", n = file.info(path)$size)
  if (length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) raw <- raw[-(1:3)]
  text <- rawToChar(raw)
  Encoding(text) <- "UTF-8"
  con <- textConnection(text)
  on.exit(close(con))
  utils::read.csv(con, stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE, ...)
}

#' Read a text file that may start with a UTF-8 BOM, as one string
#' @keywords internal
.ni_read_text_utf8 <- function(path) {
  raw <- readBin(path, "raw", n = file.info(path)$size)
  if (length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) raw <- raw[-(1:3)]
  rawToChar(raw)
}

#' Write a CSV file with a UTF-8 BOM (so Excel opens it correctly)
#' @keywords internal
.ni_write_csv_utf8 <- function(table, path, row.names = FALSE, ...) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  utils::write.csv(table, con, row.names = row.names, ...)
}

#' First and last characters of a string
#' @keywords internal
.ni_month_ok <- function(x) grepl("^\\d{4}-(0[1-9]|1[0-2])$", x)

#' Safe lookup on a named atomic vector, returning NULL (not an error) for a missing key
#' @keywords internal
.ni_vlookup <- function(vec, key) {
  if (key %in% names(vec)) unname(vec[[key]]) else NULL
}
