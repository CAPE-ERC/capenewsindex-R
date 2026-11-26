test_that("dashboard_build embeds result series and escapes its title", {
  result <- structure(list(
    country = data.frame(
      country = c("Ghana", "Ghana"),
      year_month = c("2020-01", "2020-02"),
      EPU = c(100, 110),
      stringsAsFactors = FALSE
    ),
    no_history = NULL,
    groups = NULL,
    groups_no_history = NULL,
    counts = data.frame(country = "Ghana", site = "Paper", year_month = "2020-02",
                        epu_articles = 2L, all_articles = 4L),
    settings = list(period = "2020-01..2020-02", mode = "no history",
                    countries = "Ghana", index = "EPU", title = "Economic Policy Uncertainty",
                    keyword_groups = c("economic", "policy", "uncertainty"), groups = list(),
                    rules = "cape", archive = "archive"),
    history = NULL,
    keywords = data.frame(country = "Ghana", group = "policy", term = "public policy"),
    skipped_files = data.frame(country = character(), year_month = character(),
                               file = character(), error = character()),
    measure = "EPU"
  ), class = "ni_index_result")

  html <- dashboard_build(result, title = "EPU <demo>")
  expect_match(html, "EPU &lt;demo&gt;")
  expect_match(html, "Ghana")
  expect_match(html, "dashboard-data")
  expect_match(html, "No history")
})

test_that("dashboard_write writes a complete HTML file", {
  result <- structure(list(
    country = data.frame(country = "Ghana", year_month = "2020-01", EPU = 100),
    no_history = NULL, groups = NULL, groups_no_history = NULL,
    counts = data.frame(), settings = list(period = "2020-01..2020-01",
      mode = "no history", countries = "Ghana", index = "EPU", title = "EPU",
      keyword_groups = character(), groups = list(), rules = "cape", archive = "archive"),
    history = NULL, keywords = data.frame(), skipped_files = data.frame(),
    measure = "EPU"
  ), class = "ni_index_result")
  path <- withr::local_tempfile(fileext = ".html")

  expect_identical(dashboard_write(result, path), path)
  expect_true(grepl("<!doctype html>", paste(readLines(path), collapse = "")))
})

test_that("result_save can export the offline dashboard", {
  result <- structure(list(
    country = data.frame(country = "Ghana", year_month = "2020-01", EPU = 100),
    no_history = NULL, groups = NULL, groups_no_history = NULL,
    counts = data.frame(), settings = list(period = "2020-01..2020-01",
      mode = "no history", countries = "Ghana", index = "EPU", title = "EPU",
      keyword_groups = character(), groups = list(), rules = "cape", archive = "archive"),
    history = NULL, keywords = data.frame(), skipped_files = data.frame(),
    measure = "EPU"
  ), class = "ni_index_result")
  folder <- withr::local_tempdir()

  expect_invisible(result_save(result, folder, files = "dashboard"))
  expect_true(file.exists(file.path(folder, "epu_dashboard.html")))
})
