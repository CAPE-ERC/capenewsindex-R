test_that("history_save/history_load round-trips mu and sigma", {
  counts <- data.frame(
    country = rep(c("Nigeria", "Ghana"), each = 8),
    site = rep(rep(c("A", "B"), each = 4), 2),
    year_month = rep(sprintf("2024-%02d", 1:4), 4),
    epu_articles = c(2, 4, 6, 8, 1, 3, 5, 7, 3, 5, 7, 9, 2, 4, 6, 8),
    all_articles = rep(20, 16),
    stringsAsFactors = FALSE
  )
  history <- index_fit_history(counts, "2024-01", "2024-04", dictionary_fingerprint = "abc123")
  path <- tempfile(fileext = ".json")
  history_save(history, path)
  loaded <- history_load(path)
  expect_equal(loaded$start, history$start)
  expect_equal(loaded$end, history$end)
  expect_equal(loaded$dictionary_fingerprint, "abc123")
  expect_equal(sort(names(loaded$mu)), sort(names(history$mu)))
  for (c in names(history$mu)) {
    expect_equal(unname(loaded$mu[[c]]), unname(history$mu[[c]]), tolerance = 1e-9)
    expect_equal(sort(names(loaded$sigma[[c]])), sort(names(history$sigma[[c]])))
  }
  unlink(path)
})

test_that("a loaded history scores the same as the original", {
  counts <- data.frame(
    country = rep("Nigeria", 8),
    site = rep(c("A", "B"), each = 4),
    year_month = rep(sprintf("2024-%02d", 1:4), 2),
    epu_articles = c(2, 4, 6, 8, 1, 3, 5, 7),
    all_articles = rep(20, 8),
    stringsAsFactors = FALSE
  )
  history <- index_fit_history(counts, "2024-01", "2024-04")
  path <- tempfile(fileext = ".json")
  history_save(history, path)
  loaded <- history_load(path)
  expect_equal(index_score(counts, history)$EPU, index_score(counts, loaded)$EPU, tolerance = 1e-9)
  unlink(path)
})
