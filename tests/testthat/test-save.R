test_that("save_csv / load_result round-trips a result table", {
  result <- data.frame(
    country = c("Nigeria", "Nigeria", "Ghana"),
    year_month = c("2020-01", "2020-02", "2020-01"),
    EPU = c(100, 103.2541, 98.1234),
    stringsAsFactors = FALSE
  )
  path <- withr::local_tempfile(fileext = ".csv")
  save_csv(result, path)
  back <- load_result(path)
  expect_equal(back, result)
})

test_that("save_result dispatches on extension and rejects unknown ones", {
  result <- data.frame(country = "Nigeria", year_month = "2020-01", EPU = 100, stringsAsFactors = FALSE)
  path <- withr::local_tempfile(fileext = ".json")
  save_result(result, path)
  expect_true(file.exists(path))
  expect_error(save_result(result, "result.txt"), "unsupported extension")
})

test_that("save_versioned writes distinct timestamped files", {
  result <- data.frame(country = "Nigeria", year_month = "2020-01", EPU = 100, stringsAsFactors = FALSE)
  folder <- withr::local_tempdir()
  v1 <- save_versioned(result, folder, base_name = "snapshot")
  Sys.sleep(1.1)
  v2 <- save_versioned(result, folder, base_name = "snapshot")
  expect_true(file.exists(v1))
  expect_true(file.exists(v2))
  expect_false(identical(v1, v2))
})
