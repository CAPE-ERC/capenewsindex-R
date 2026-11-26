test_that("countries() loads the bundled reference table", {
  table <- countries()
  expect_true(all(c("name", "iso2", "iso3", "continent", "sub_region", "intermediate_region") %in% names(table)))
  expect_gt(nrow(table), 240)
  expect_true("Nigeria" %in% table$name)
})
