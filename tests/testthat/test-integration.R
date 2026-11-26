.ni_write_article_csv <- function(path, rows) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(rows, path, row.names = FALSE)
}

.ni_make_archive <- function(root) {
  months <- sprintf("2024-%02d", 1:6)
  set.seed(42)
  for (country in c("Nigeria", "Ghana")) {
    for (site in c("Daily Times", "Punch")) {
      for (m in months) {
        n <- 20
        is_epu <- rep(FALSE, n)
        n_epu <- sample(2:8, 1)
        is_epu[sample(n, n_epu)] <- TRUE
        titles <- ifelse(is_epu, "economic policy uncertainty rises amid tax reform", "local football match ends in draw")
        dates <- paste0(m, "-15")
        rows <- data.frame(
          site = site, date = dates, title = titles, url = paste0("https://example.com/", country, "/", site, "/", m, "/", seq_len(n)),
          text = "", stringsAsFactors = FALSE
        )
        path <- file.path(root, country, site, m, sprintf("articles_%s_%s.csv", gsub(" ", "_", site), m))
        .ni_write_article_csv(path, rows)
      }
    }
  }
}

test_that("build_index runs end-to-end on a synthetic archive (no history)", {
  root <- withr::local_tempdir()
  .ni_make_archive(root)
  kw <- list(
    "*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty")
  )
  result <- suppressMessages(build_index(root, kw, countries = c("Nigeria", "Ghana"),
                                         start = "2024-01", end = "2024-06", verbose = FALSE))
  expect_s3_class(result, "ni_index_result")
  expect_true(all(c("Nigeria", "Ghana") %in% result$country$country))
  expect_true(all(result$country$EPU >= 0))
  expect_equal(round(mean(result$country$EPU[result$country$country == "Nigeria"])), 100)
})

test_that("build_index with a history period returns both versions", {
  root <- withr::local_tempdir()
  .ni_make_archive(root)
  kw <- list("*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty"))
  result <- suppressMessages(build_index(root, kw, countries = "Nigeria", start = "2024-04", end = "2024-06",
                                         history = c("2024-01", "2024-03"), verbose = FALSE))
  expect_false(is.null(result$no_history))
  expect_false(is.null(result$history))
  expect_true(all(result$country$year_month >= "2024-04"))
})

test_that("build_index rejects an unknown country with a helpful message", {
  root <- withr::local_tempdir()
  .ni_make_archive(root)
  kw <- list("*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty"))
  expect_error(
    suppressMessages(build_index(root, kw, countries = "Mali", start = "2024-01", end = "2024-02", verbose = FALSE)),
    "no folder"
  )
})

test_that("result_table, result_show and result_wide work on a built result", {
  root <- withr::local_tempdir()
  .ni_make_archive(root)
  kw <- list("*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty"))
  result <- suppressMessages(build_index(root, kw, countries = "Nigeria", start = "2024-01", end = "2024-06", verbose = FALSE))
  tbl <- result_table(result)
  expect_equal(tbl$country, "Nigeria")
  wide <- result_wide(result)
  expect_true("Nigeria" %in% names(wide))
  expect_output(result_show(result), "EPU")
})
