test_that("the JUnit workbook builder writes summary, modules, and testcase sheets", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("openxlsx")
  script <- system.file("scripts", "build_excel_report.R", package = "capenewsindex",
                        mustWork = TRUE)
  source(script, local = TRUE)

  xml <- tempfile(fileext = ".xml")
  output <- tempfile(fileext = ".xlsx")
  writeLines(c(
    '<testsuites><testsuite tests="3" failures="1" errors="0" skipped="1" time="1.5">',
    '<testcase classname="tests.test_index" name="test_pass" time="0.5"/>',
    '<testcase classname="tests.test_index" name="test_fail" time="1.0">',
    '<failure message="assertion failed">details</failure></testcase>',
    '<testcase classname="tests.test_index" name="test_skipped" time="0"><skipped/></testcase>',
    '</testsuite></testsuites>'
  ), xml)
  on.exit(unlink(c(xml, output)), add = TRUE)

  path <- build_spreadsheet_from_xml(xml, output)
  expect_true(file.exists(path))
  expect_equal(
    openxlsx::getSheetNames(path),
    c("Executive Summary", "Module Statistics", "Test Details")
  )
  details <- openxlsx::read.xlsx(path, sheet = "Test Details")
  expect_identical(details$outcome, c("PASSED", "FAILED", "SKIPPED"))
})
