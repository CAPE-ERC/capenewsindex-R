test_that("rules_check validates and defaults", {
  expect_equal(rules_check(NULL), "cape")
  expect_equal(rules_check("LEGACY"), "legacy")
  expect_error(rules_check("nope"), "cape")
})

test_that("rules_describe mentions the key behavioural differences", {
  expect_match(rules_describe("cape"), "frozen")
  expect_match(rules_describe("legacy"), "HTML decoded")
})
