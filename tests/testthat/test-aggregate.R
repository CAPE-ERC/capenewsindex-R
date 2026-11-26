test_that("read_periodic parses annual labels", {
  df <- data.frame(country = c("Nigeria", "Nigeria", "Ghana"), Year = c(2015, 2016, 2015), GDP = c(100, 110, 50))
  out <- read_periodic(df)
  expect_equal(out$frequency, "annual")
  expect_equal(sort(out$table$country), sort(c("Ghana", "Nigeria", "Nigeria")))
})

test_that("read_periodic parses quarterly labels", {
  df <- data.frame(country = c("Nigeria", "Nigeria"), Quarter = c("2015Q1", "2015Q2"), GDP = c(100, 200))
  out <- read_periodic(df)
  expect_equal(out$frequency, "quarterly")
})

test_that("read_periodic parses monthly labels", {
  df <- data.frame(country = c("Nigeria", "Nigeria"), Month = c("2015-01", "2015-02"), GDP = c(100, 110))
  out <- read_periodic(df)
  expect_equal(out$frequency, "monthly")
})

test_that("read_periodic rejects mixed frequencies", {
  df <- data.frame(country = c("Nigeria", "Nigeria"), Period = c("2015", "2016Q1"), GDP = c(1, 2))
  expect_error(read_periodic(df), "mixes frequencies")
})

test_that("monthly_gdp interpolates log-linearly between quarters", {
  df <- data.frame(country = "Nigeria", Quarter = c("2015Q1", "2015Q2"), GDP = c(100, 200))
  out <- aggregate_monthly_gdp(df)
  jan <- out$gdp[out$year_month == "2015-01"]
  feb <- out$gdp[out$year_month == "2015-02"]
  mar <- out$gdp[out$year_month == "2015-03"]
  apr <- out$gdp[out$year_month == "2015-04"]
  expect_equal(round(jan), 100)
  expect_equal(round(apr), 200)
  expect_true(feb > jan && feb < mar && mar < apr)
})

test_that("monthly_gdp holds the last value flat to `end`", {
  df <- data.frame(country = "Nigeria", Year = 2015, GDP = 100)
  out <- aggregate_monthly_gdp(df, end = "2016-03")
  expect_true("2016-03" %in% out$year_month)
  expect_equal(unique(out$gdp), 100)
})

test_that("aggregate_index produces a group index with mean ~100 over the scaling period", {
  country_index <- data.frame(
    country = rep(c("Nigeria", "Ghana"), each = 6),
    year_month = rep(sprintf("2024-%02d", 1:6), 2),
    EPU = c(90, 95, 100, 105, 110, 115, 80, 90, 100, 110, 120, 130),
    stringsAsFactors = FALSE
  )
  weights <- data.frame(
    country = rep(c("Nigeria", "Ghana"), each = 6),
    year_month = rep(sprintf("2024-%02d", 1:6), 2),
    gdp = 100,
    stringsAsFactors = FALSE
  )
  out <- aggregate_index(country_index, weights)
  expect_equal(round(mean(out$index)), 100)
})

test_that("freeze_weights_after holds a country's weight constant after a month", {
  weights <- data.frame(country = c("Nigeria", "Nigeria", "Nigeria"), year_month = c("2024-01", "2024-02", "2024-03"), gdp = c(10, 20, 30))
  out <- aggregate_freeze_weights_after(weights, "2024-01")
  expect_equal(out$gdp, c(10, 10, 10))
})
