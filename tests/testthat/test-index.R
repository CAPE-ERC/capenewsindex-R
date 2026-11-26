test_that("index_value_column finds the single numeric candidate", {
  table <- data.frame(country = "Nigeria", year_month = "2024-01", EPU = 100, stringsAsFactors = FALSE)
  expect_equal(index_value_column(table), "EPU")
  table2 <- data.frame(country = "Nigeria", year_month = "2024-01", TPU = 95, stringsAsFactors = FALSE)
  expect_equal(index_value_column(table2), "TPU")
})

test_that("index_count counts matching and total articles per country-site-month", {
  articles <- data.frame(
    country = c("Nigeria", "Nigeria", "Nigeria", "Nigeria"),
    site = c("Paper A", "Paper A", "Paper A", "Paper A"),
    year_month = c("2024-01", "2024-01", "2024-01", "2024-01"),
    title = c("economic policy uncertainty rises", "nothing relevant", "economic policy uncertainty again", "sports news"),
    text = c("", "", "", ""),
    stringsAsFactors = FALSE
  )
  dict <- dictionary_from_dict(list(Nigeria = list(economic = "economic", policy = "policy", uncertainty = "uncertainty")))
  counts <- index_count(articles, dict)
  expect_equal(counts$all_articles, 4)
  expect_equal(counts$epu_articles, 2)
})

test_that("index_count raises for a country missing from the dictionary", {
  articles <- data.frame(country = "Mali", site = "A", year_month = "2024-01", title = "x", text = "y", stringsAsFactors = FALSE)
  dict <- dictionary_from_dict(list(Nigeria = list(economic = "a", policy = "b", uncertainty = "c")))
  expect_error(index_count(articles, dict), "missing from dictionary")
})

test_that("fit_history/score reproduce a 100-mean history scaling", {
  counts <- data.frame(
    country = rep("Nigeria", 8),
    site = rep(c("A", "B"), each = 4),
    year_month = rep(sprintf("2024-%02d", 1:4), 2),
    epu_articles = c(2, 4, 6, 8, 1, 3, 5, 7),
    all_articles = c(20, 20, 20, 20, 20, 20, 20, 20),
    stringsAsFactors = FALSE
  )
  history <- index_fit_history(counts, "2024-01", "2024-04")
  expect_true("Nigeria" %in% names(history$mu))
  scored <- index_score(counts, history)
  expect_equal(round(mean(scored$EPU), 1), 100)
})

test_that("compute_index is equivalent to fit_history+score on the same window", {
  counts <- data.frame(
    country = rep("Nigeria", 8),
    site = rep(c("A", "B"), each = 4),
    year_month = rep(sprintf("2024-%02d", 1:4), 2),
    epu_articles = c(2, 4, 6, 8, 1, 3, 5, 7),
    all_articles = rep(20, 8),
    stringsAsFactors = FALSE
  )
  a <- index_compute_index(counts, "2024-01", "2024-04")
  history <- index_fit_history(counts, "2024-01", "2024-04")
  b <- index_score(counts, history)
  expect_equal(a$EPU, b$EPU)
})

test_that("score_windows adds a window label column", {
  counts <- data.frame(
    country = rep("Nigeria", 8),
    site = rep(c("A", "B"), each = 4),
    year_month = rep(sprintf("2024-%02d", 1:4), 2),
    epu_articles = c(2, 4, 6, 8, 1, 3, 5, 7),
    all_articles = rep(20, 8),
    stringsAsFactors = FALSE
  )
  history <- index_fit_history(counts, "2024-01", "2024-02")
  out <- index_score_windows(counts, history, list(c("2024-03", "2024-04")))
  expect_true(all(out$window == "2024-03:2024-04"))
})
