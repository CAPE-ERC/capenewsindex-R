.ni_write_article_csv <- function(path, rows) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(rows, path, row.names = FALSE)
}

.ni_make_archive <- function(root, countries = c("Nigeria", "Ghana")) {
  months <- sprintf("2024-%02d", 1:6)
  set.seed(42)
  for (country in countries) {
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
  withr::local_options(capenewsindex.engine = "r")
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

test_that("read_articles takes the country from the archive folder", {
  root <- file.path(withr::local_tempdir(), "archive [2024]")
  .ni_make_archive(root, c("Nigeria", "Morocco"))

  articles <- read_articles(root, countries = c("nigeria", "MOROCCO", "Nigeria"))

  expect_setequal(articles$country, c("Nigeria", "Morocco"))
  expect_equal(nrow(articles), 480L)
  expect_true(all(startsWith(articles$url, paste0("https://example.com/", articles$country, "/"))))
})

test_that("standalone legacy builds count titles when every article body is blank", {
  withr::local_options(capenewsindex.engine = "r")
  root <- withr::local_tempdir()
  .ni_make_archive(root, "Nigeria")
  kw <- list(economic = "economic", policy = "policy", uncertainty = "uncertainty")

  legacy <- build_index(root, kw, "Nigeria", rules = "legacy", verbose = FALSE)
  cape <- build_index(root, kw, "Nigeria", rules = "cape", verbose = FALSE)

  expect_equal(nrow(legacy$country), 6L)
  expect_equal(legacy$counts, cape$counts)
  expect_equal(legacy$country, cape$country)
})

test_that("build_index runs for Nigeria and Morocco", {
  python <- getOption("capenewsindex.python", Sys.which("python"))
  skip_if(!nzchar(python), "Python interpreter is unavailable")
  status <- system2(python, c("-c", shQuote("import CAPEnewsindex")), stdout = FALSE, stderr = FALSE)
  skip_if(status != 0L, "Python CAPEnewsindex is unavailable")
  withr::local_options(capenewsindex.engine = "python")
  root <- withr::local_tempdir()
  .ni_make_archive(root, c("Nigeria", "Morocco"))
  kw <- list(
    "*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty")
  )

  result <- suppressMessages(build_index(
    root, kw, countries = c("Nigeria", "Morocco"),
    start = "2024-01", end = "2024-06", verbose = FALSE, workers = 1L, cache = FALSE
  ))

  expect_s3_class(result, "ni_index_result")
  expect_setequal(unique(result$country$country), c("Nigeria", "Morocco"))
  expect_true(all(result$country$EPU >= 0))
  expect_equal(nrow(result$country), 12L)
  expect_setequal(result_table(result)$country, c("Nigeria", "Morocco"))
})

test_that("build_index with a history period returns both versions", {
  withr::local_options(capenewsindex.engine = "r")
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
  withr::local_options(capenewsindex.engine = "r")
  root <- withr::local_tempdir()
  .ni_make_archive(root)
  kw <- list("*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty"))
  expect_error(
    suppressMessages(build_index(root, kw, countries = "Mali", start = "2024-01", end = "2024-02", verbose = FALSE)),
    "no folder"
  )
})

test_that("result_table, result_show and result_wide work on a built result", {
  withr::local_options(capenewsindex.engine = "r")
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

test_that("parallel archive reads and persistent counts match the sequential result", {
  root <- withr::local_tempdir()
  .ni_make_archive(root)
  dictionary <- dictionary_from_dict(list(
    "*" = list(economic = "economic", policy = "policy", uncertainty = "uncertainty")
  ))
  sequential <- index_count_archive(root, dictionary, countries = c("Nigeria", "Ghana"))
  cache <- file.path(root, "counts.sqlite")
  parallel <- index_count_archive(
    root, dictionary, countries = c("Nigeria", "Ghana"), workers = 2L, cache = cache
  )
  cached <- index_count_archive(
    root, dictionary, countries = c("Nigeria", "Ghana"), workers = 2L, cache = cache
  )

  expect_equal(parallel, sequential)
  expect_equal(cached, sequential)
  expect_true(length(list.files(root, pattern = "^counts-.*\\.csv$")) > 0L)
})
