xml_attribute_or <- function(node, name, default = "") {
  value <- xml2::xml_attr(node, name)
  if (length(value) == 0L || is.na(value)) default else value
}

build_spreadsheet_from_xml <- function(
  xml_path = "test_results.xml",
  output_xlsx = "test_results.xlsx"
) {
  if (!requireNamespace("xml2", quietly = TRUE)) {
    stop("This script requires xml2: install.packages(\"xml2\").", call. = FALSE)
  }
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("This script requires openxlsx: install.packages(\"openxlsx\").", call. = FALSE)
  }
  if (!file.exists(xml_path)) {
    stop(sprintf("XML test report not found: %s", xml_path), call. = FALSE)
  }

  document <- xml2::read_xml(xml_path)
  root <- xml2::xml_root(document)
  suite <- if (identical(xml2::xml_name(root), "testsuite")) {
    root
  } else {
    xml2::xml_find_first(root, ".//testsuite")
  }
  if (inherits(suite, "xml_missing")) suite <- root
  suite_time <- suppressWarnings(as.numeric(xml2::xml_attr(suite, "time")))
  if (is.na(suite_time)) suite_time <- 0

  cases <- xml2::xml_find_all(root, ".//testcase")
  records <- lapply(cases, function(test_case) {
    classname <- xml_attribute_or(test_case, "classname")
    name <- xml_attribute_or(test_case, "name")
    duration <- suppressWarnings(as.numeric(xml2::xml_attr(test_case, "time")))
    if (is.na(duration)) duration <- 0
    file <- xml_attribute_or(test_case, "file")
    module <- if (nzchar(classname)) tail(strsplit(classname, ".", fixed = TRUE)[[1]], 1L) else "general"
    if (!startsWith(module, "test_") && nzchar(file)) {
      module <- tools::file_path_sans_ext(basename(file))
    }

    outcome_node <- NULL
    outcome <- "PASSED"
    for (tag in c("failure", "error", "skipped")) {
      node <- xml2::xml_find_first(test_case, tag)
      if (!inherits(node, "xml_missing")) {
        outcome_node <- node
        outcome <- if (tag == "skipped") "SKIPPED" else "FAILED"
        break
      }
    }
    detail <- ""
    if (!is.null(outcome_node)) {
      detail <- xml_attribute_or(outcome_node, "message", xml2::xml_text(outcome_node))
      detail <- substr(trimws(detail), 1L, 500L)
    }
    parameter <- ""
    function_name <- name
    if (grepl("\\]$", name) && grepl("\\[", name)) {
      split <- regexpr("\\[", name)
      function_name <- substr(name, 1L, split - 1L)
      parameter <- substr(name, split + 1L, nchar(name) - 1L)
    }
    record <- data.frame(
      module = module, classname = classname, parameter = parameter,
      outcome = outcome, duration = round(duration, 4), details = detail,
      stringsAsFactors = FALSE
    )
    record[["function"]] <- function_name
    record[c("module", "classname", "function", "parameter", "outcome", "duration", "details")]
  })
  columns <- c("module", "classname", "function", "parameter", "outcome", "duration", "details")
  details <- if (length(records)) do.call(rbind, records) else {
    as.data.frame(setNames(replicate(length(columns), logical(0), simplify = FALSE), columns),
                  stringsAsFactors = FALSE)
  }
  total <- nrow(details)
  passed <- sum(details$outcome == "PASSED")
  failed <- sum(details$outcome == "FAILED")
  skipped <- sum(details$outcome == "SKIPPED")
  pass_rate <- if (total) passed / total * 100 else 0
  total_duration <- if (suite_time > 0) suite_time else sum(details$duration)

  module_names <- unique(details$module)
  modules <- if (length(module_names)) {
    do.call(rbind, lapply(module_names, function(module) {
      rows <- details[details$module == module, , drop = FALSE]
      data.frame(
        module = module,
        total = nrow(rows),
        passed = sum(rows$outcome == "PASSED"),
        failed = sum(rows$outcome == "FAILED"),
        skipped = sum(rows$outcome == "SKIPPED"),
        duration = sum(rows$duration),
        stringsAsFactors = FALSE
      )
    }))
  } else {
    data.frame(module = character(), total = integer(), passed = integer(),
               failed = integer(), skipped = integer(), duration = numeric())
  }
  modules <- modules[order(modules$module), , drop = FALSE]

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "Executive Summary")
  openxlsx::addWorksheet(workbook, "Module Statistics")
  openxlsx::addWorksheet(workbook, "Test Details")
  navy <- openxlsx::createStyle(fgFill = "#102A43", fontColour = "#FFFFFF",
                                textDecoration = "bold", halign = "center")
  title_style <- openxlsx::createStyle(fontSize = 16, textDecoration = "bold",
                                       fontColour = "#102A43")
  subtitle_style <- openxlsx::createStyle(fontSize = 10, textDecoration = "italic",
                                          fontColour = "#627D98")
  summary <- data.frame(
    metric = c("Total tests", "Passed", "Failed", "Skipped", "Pass rate", "Duration (seconds)"),
    value = c(total, passed, failed, skipped, sprintf("%.1f%%", pass_rate),
              sprintf("%.2f", total_duration)),
    stringsAsFactors = FALSE
  )
  openxlsx::writeData(workbook, "Executive Summary", "CAPEnewsindex Test Execution Report",
                      startRow = 1, startCol = 1)
  openxlsx::addStyle(workbook, "Executive Summary", title_style, rows = 1, cols = 1)
  openxlsx::writeData(workbook, "Executive Summary",
                      sprintf("Generated %s | R %s | %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                              getRversion(), R.version$platform),
                      startRow = 2, startCol = 1)
  openxlsx::addStyle(workbook, "Executive Summary", subtitle_style, rows = 2, cols = 1)
  openxlsx::writeData(workbook, "Executive Summary", summary, startRow = 4)
  openxlsx::addStyle(workbook, "Executive Summary", navy, rows = 4, cols = 1:2,
                     gridExpand = TRUE)
  openxlsx::writeData(workbook, "Executive Summary", "Module statistics",
                      startRow = 13, startCol = 1)
  openxlsx::writeData(workbook, "Executive Summary", modules, startRow = 14)
  openxlsx::addStyle(workbook, "Executive Summary", navy, rows = 14,
                     cols = seq_len(ncol(modules)), gridExpand = TRUE)
  openxlsx::setColWidths(workbook, "Executive Summary", cols = 1:8, widths = "auto")

  openxlsx::writeData(workbook, "Module Statistics", modules)
  openxlsx::addStyle(workbook, "Module Statistics", navy, rows = 1,
                     cols = seq_len(ncol(modules)), gridExpand = TRUE)
  openxlsx::setColWidths(workbook, "Module Statistics", cols = seq_len(ncol(modules)),
                         widths = "auto")
  openxlsx::freezePane(workbook, "Module Statistics", firstRow = TRUE)

  openxlsx::writeData(workbook, "Test Details", details)
  openxlsx::addStyle(workbook, "Test Details", navy, rows = 1,
                     cols = seq_len(ncol(details)), gridExpand = TRUE)
  openxlsx::setColWidths(workbook, "Test Details", cols = seq_len(ncol(details)),
                         widths = "auto")
  openxlsx::freezePane(workbook, "Test Details", firstRow = TRUE)
  if (nrow(details)) {
    failed_rows <- which(details$outcome == "FAILED") + 1L
    skipped_rows <- which(details$outcome == "SKIPPED") + 1L
    if (length(failed_rows)) {
      openxlsx::addStyle(workbook, "Test Details",
                         openxlsx::createStyle(fgFill = "#F8D7DA", fontColour = "#842029"),
                         rows = failed_rows, cols = 1:ncol(details), gridExpand = TRUE,
                         stack = TRUE)
    }
    if (length(skipped_rows)) {
      openxlsx::addStyle(workbook, "Test Details",
                         openxlsx::createStyle(fgFill = "#FFF3CD", fontColour = "#664D03"),
                         rows = skipped_rows, cols = 1:ncol(details), gridExpand = TRUE,
                         stack = TRUE)
    }
  }

  openxlsx::saveWorkbook(workbook, output_xlsx, overwrite = TRUE)
  normalizePath(output_xlsx, mustWork = TRUE)
}

.ni_excel_report_main <- function(arguments = commandArgs(trailingOnly = TRUE)) {
  xml_path <- if (length(arguments) >= 1L) arguments[[1L]] else "test_results.xml"
  output_path <- if (length(arguments) >= 2L) arguments[[2L]] else "test_results.xlsx"
  build_spreadsheet_from_xml(xml_path, output_path)
}

if (sys.nframe() == 0L) .ni_excel_report_main()
