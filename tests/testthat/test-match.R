test_that("normalize folds apostrophes, dashes, whitespace and case", {
  expect_equal(match_normalize("Exchange-Rate"), "exchange-rate")
  expect_equal(match_normalize("exchange–rate"), "exchange-rate")
  expect_equal(match_normalize("don’t   stop"), "don't stop")
  expect_equal(match_normalize("  HELLO  "), "hello")
  expect_equal(match_normalize(NA), "")
})

test_that("term_matches respects word boundaries", {
  expect_true(match_term_matches(match_normalize("the European Union is here"), "union"))
  expect_false(match_term_matches(match_normalize("reunion island"), "union"))
  expect_true(match_term_matches(match_normalize("a trade-policy issue"), "trade policy"))
  expect_true(match_term_matches(match_normalize("a trade policy issue"), "trade-policy"))
})

test_that("find_terms returns distinct matches in input order", {
  found <- match_find_terms("exchange rate and inflation and exchange rate", c("inflation", "exchange rate", "gdp"))
  expect_equal(found, c("inflation", "exchange rate"))
})

test_that("any_term_matches works", {
  expect_true(match_any_term_matches("some risk here", c("uncertainty", "risk")))
  expect_false(match_any_term_matches("nothing relevant", c("uncertainty", "risk")))
})

test_that("index_matcher requires a term from every group", {
  groups <- list(c("economic", "economy"), c("policy"), c("uncertainty", "risk"))
  matcher <- index_matcher(groups)
  text <- match_light_normalize("the economy faces policy uncertainty")
  expect_true(matcher(text))
  expect_false(matcher(match_light_normalize("the economy faces policy stability")))
})

test_that("index_matcher needs at least two groups", {
  expect_error(index_matcher(list(c("a"))), "at least two")
})

test_that("index_matches is vectorized", {
  groups <- list(c("economic"), c("policy"), c("uncertainty"))
  texts <- c("economic policy uncertainty rose", "economic growth only", "policy uncertainty only")
  expect_equal(index_matches(groups, texts), c(TRUE, FALSE, FALSE))
})

test_that("abbreviations do not match inside longer words", {
  expect_false(match_term_matches(match_normalize("European Union"), "eu"))
  expect_true(match_term_matches(match_normalize("the EU today"), "eu"))
})
