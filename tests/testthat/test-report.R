test_that("summarize_index and describe_index work on a simple EPU table", {
  result <- data.frame(
    country = rep(c("Nigeria", "Ghana"), each = 3),
    year_month = rep(c("2024-01", "2024-02", "2024-03"), 2),
    EPU = c(100, 110, 90, 80, 85, 95),
    stringsAsFactors = FALSE
  )
  summary <- summarize_index(result)
  expect_true(grepl("Nigeria", summary))
  stats <- describe_index(result)
  expect_equal(sort(stats$country), c("Ghana", "Nigeria"))
  expect_equal(stats$min[stats$country == "Nigeria"], 90)
})

test_that("top_index sorts descending by the detected value column", {
  result <- data.frame(country = c("A", "B", "C"), year_month = "2024-01", EPU = c(1, 3, 2), stringsAsFactors = FALSE)
  out <- top_index(result, n = 2)
  expect_equal(out$country, c("B", "C"))
})

test_that("rebase_index rescales each country to a 100 mean over the new period", {
  result <- data.frame(
    country = rep("Nigeria", 4), year_month = c("2023-01", "2023-02", "2024-01", "2024-02"),
    EPU = c(50, 50, 100, 200), stringsAsFactors = FALSE
  )
  out <- rebase_index(result, c("2023-01", "2023-02"))
  expect_equal(out$EPU[1:2], c(100, 100))
})

test_that("smooth_index adds a trailing rolling average per country", {
  result <- data.frame(country = rep("Nigeria", 3), year_month = c("2024-01", "2024-02", "2024-03"), EPU = c(90, 100, 110), stringsAsFactors = FALSE)
  out <- smooth_index(result, window = 2)
  expect_equal(out$EPU_smoothed, c(90, 95, 105))
})

test_that("resample_index averages monthly values into quarters", {
  result <- data.frame(country = "Nigeria", year_month = sprintf("2024-%02d", 1:3), EPU = c(90, 100, 110), stringsAsFactors = FALSE)
  out <- resample_index(result, "Q")
  expect_equal(out$period, "2024Q1")
  expect_equal(out$EPU, 100)
})
