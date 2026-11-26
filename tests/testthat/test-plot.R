test_that("plot_correlation requires one country", {
  result <- data.frame(
    country = c("Ghana", "Nigeria"),
    year_month = c("2020-01", "2020-01"),
    EPU = c(100, 100)
  )
  expect_error(
    plot_correlation(result, c("2020-01" = 1)),
    "single-country"
  )
})

test_that("plot_correlation validates the external series shape", {
  result <- data.frame(
    country = "Ghana",
    year_month = "2020-01",
    EPU = 100
  )
  expect_error(plot_correlation(result, c(1, 2)), "two-column data frame")
})

test_that("plot_history rejects empty scaling data", {
  expect_error(plot_history(list(sigma = list())), "sigma values")
})

test_that("plot_dashboard rejects empty data before composing plots", {
  expect_error(plot_dashboard(data.frame()), "at least one row")
})
