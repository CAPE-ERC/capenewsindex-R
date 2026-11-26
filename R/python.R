.ni_python_input <- function(value, script_dir) {
  if (!is.character(value) || length(value) != 1L || is.na(value) ||
      !nzchar(trimws(value))) return(value)
  path <- path.expand(value)
  if (!.ni_absolute_path(path) && !file.exists(path)) {
    beside_script <- file.path(script_dir, path)
    if (file.exists(beside_script)) return(beside_script)
  }
  path
}

.ni_absolute_path <- function(path) grepl("^(?:[/\\\\]|[A-Za-z]:)", path, perl = TRUE)

.ni_script_directory <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  args <- utils::head(args, match("--args", args, nomatch = length(args) + 1L) - 1L)
  script <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(script) && file.exists(script[1])) {
    return(dirname(normalizePath(script[1], winslash = "/")))
  }
  getwd()
}

.ni_python_keyword_lists <- function(value) {
  if (is.list(value) && !is.null(names(value))) {
    return(lapply(value, .ni_python_keyword_lists))
  }
  as.list(unname(value))
}

.ni_python_frame <- function(table) {
  if (is.null(table)) return(NULL)
  columns <- lapply(table, function(column) {
    convert <- switch(column$type, integer = as.integer, number = as.numeric,
                      logical = as.logical, as.character)
    if (!length(column$values)) return(convert(vector()))
    if (column$type == "integer" &&
        any(vapply(column$values, function(value) {
          !is.null(value) && abs(value) > .Machine$integer.max
        }, logical(1)))) convert <- as.numeric
    vapply(column$values, function(x) convert(x %||% NA), FUN.VALUE = convert(NA))
  })
  as.data.frame(columns, check.names = FALSE, stringsAsFactors = FALSE)
}

.ni_build_index_python <- function(args) {
  python <- getOption("capenewsindex.python", Sys.which("python"))
  if (!nzchar(python)) {
    stop("Python was not found. Set options(capenewsindex.python = 'path/to/python').",
         call. = FALSE)
  }
  script_dir <- .ni_script_directory()
  for (name in c("archive", "keywords", "gdp", "history")) {
    args[name] <- list(.ni_python_input(args[[name]], script_dir))
  }
  output <- args$output
  if (is.character(output) && length(output) == 1L && !is.na(output) && nzchar(trimws(output))) {
    output <- path.expand(output)
    args$output <- if (.ni_absolute_path(output)) output else file.path(script_dir, output)
  }

  # Preserve the R container types that have Python counterparts.
  frames <- intersect(c("keywords", "gdp"), names(Filter(is.data.frame, args)))
  for (name in frames) args[[name]] <- lapply(args[[name]], as.list)
  dictionary <- inherits(args$keywords, "ni_dictionary")
  if (dictionary) {
    entries <- lapply(args$keywords$countries, function(entry) {
      c(entry$groups, list(languages = entry$languages))
    })
    args$keywords <- entries
  }
  if (is.list(args$keywords) && !"keywords" %in% frames) {
    args$keywords <- .ni_python_keyword_lists(args$keywords)
  }
  if (is.list(args$groups)) args$groups <- lapply(args$groups, as.list)
  if (!is.null(args$gdp_names)) args$gdp_names <- as.list(args$gdp_names)
  saved_history <- inherits(args$history, "ni_history")
  if (saved_history) {
    args$history$mu <- as.list(args$history$mu)
    args$history$sigma <- lapply(args$history$sigma, as.list)
    class(args$history) <- NULL
  }

  input <- tempfile(fileext = ".json")
  output <- tempfile(fileext = ".json")
  on.exit(unlink(c(input, output)), add = TRUE)
  jsonlite::write_json(list(args = args, frames = as.list(frames), history = saved_history),
                       input, auto_unbox = TRUE, digits = 17, na = "null", null = "null")
  bridge <- system.file("python", "build_index.py", package = "capenewsindex", mustWork = TRUE)
  status <- system2(python, c("-X", "utf8", shQuote(c(bridge, input, output))))
  if (status != 0L || !file.exists(output)) {
    stop(sprintf("Python CAPEnewsindex did not return a result (exit status %d).", status),
         call. = FALSE)
  }
  response <- jsonlite::fromJSON(output, simplifyVector = FALSE)
  if (!is.null(response$error)) stop(response$error, call. = FALSE)
  result <- response$result
  for (name in c("country", "no_history", "groups", "groups_no_history",
                 "counts", "keywords", "skipped_files")) {
    result[name] <- list(.ni_python_frame(result[[name]]))
  }
  for (name in c("countries", "keyword_groups", "no_gdp")) {
    result$settings[[name]] <- as.character(unlist(result$settings[[name]], use.names = FALSE))
  }
  result$settings$groups <- lapply(result$settings$groups, unlist, use.names = FALSE)
  if (!is.null(result$history)) {
    result$history$mu <- unlist(result$history$mu)
    result$history$sigma <- lapply(result$history$sigma, unlist)
    class(result$history) <- "ni_history"
  }
  structure(result, class = "ni_index_result")
}
