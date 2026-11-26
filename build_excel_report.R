.report_cli <- sys.nframe() == 0L
.report_file <- if (.report_cli) {
  sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
} else {
  local({
    source_files <- Filter(Negate(is.null), lapply(sys.frames(), function(frame) frame$ofile))
    if (length(source_files)) source_files[[length(source_files)]] else "build_excel_report.R"
  })
}
.report_script <- file.path(dirname(.report_file), "inst", "scripts", "build_excel_report.R")
if (!file.exists(.report_script)) {
  .report_script <- file.path("inst", "scripts", "build_excel_report.R")
}
source(.report_script, local = TRUE)
if (.report_cli) .ni_excel_report_main()
rm(.report_cli, .report_file, .report_script)
