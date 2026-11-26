test_that("group_name normalises common spellings", {
  expect_equal(group_name("ECONOMY_TERMS"), "economic")
  expect_equal(group_name("Policy"), "policy")
  expect_equal(group_name("e"), "economic")
  expect_equal(group_name("uncertainty_terms"), "uncertainty")
})

test_that("dictionary_from_dict builds a per-country dictionary", {
  d <- dictionary_from_dict(list(
    Nigeria = list(economic = c("economy", "inflation"), policy = c("central bank"), uncertainty = c("risk"))
  ))
  expect_true(inherits(d, "ni_dictionary"))
  expect_equal(sort(names(d$countries)), "Nigeria")
  expect_equal(country_dictionary_terms(d$countries[["Nigeria"]], "economic"), c("economy", "inflation"))
})

test_that("dictionary_from_dict builds a shared dictionary under *", {
  d <- dictionary_from_dict(list(economic = c("economy"), policy = c("tax"), uncertainty = c("risk")))
  expect_true("*" %in% names(d$countries))
})

test_that("dictionary_for_countries expands the shared entry", {
  d <- dictionary_from_dict(list(economic = c("economy"), policy = c("tax"), uncertainty = c("risk")))
  expanded <- dictionary_for_countries(d, c("Nigeria", "Ghana"))
  expect_equal(sort(names(expanded$countries)), c("Ghana", "Nigeria"))
  expect_equal(country_dictionary_terms(expanded$countries[["Ghana"]], "economic"), "economy")
})

test_that("dictionary_from_table reads country/group/term columns", {
  table <- data.frame(
    country = c("Nigeria", "Nigeria", "Ghana", "*"),
    group = c("economic", "policy", "economic", "uncertainty"),
    term = c("inflation", "central bank", "cedi", "risk"),
    stringsAsFactors = FALSE
  )
  d <- dictionary_from_table(table)
  expect_equal(country_dictionary_terms(d$countries[["Nigeria"]], "economic"), "inflation")
  expect_equal(country_dictionary_terms(d$countries[["Nigeria"]], "uncertainty"), "risk")
  expect_equal(country_dictionary_terms(d$countries[["Ghana"]], "uncertainty"), "risk")
})

test_that("dictionary_from_text parses the plain-text format", {
  text <- paste(
    "[Nigeria]", "economic:", "economy", "exchange rate", "", "policy:", "central bank", "",
    "uncertainty:", "risk", "", "[*]", "uncertainty:", "volatility", "",
    sep = "\n"
  )
  d <- dictionary_from_text(text)
  expect_equal(sort(country_dictionary_terms(d$countries[["Nigeria"]], "uncertainty")), sort(c("risk", "volatility")))
  expect_equal(sort(country_dictionary_terms(d$countries[["Nigeria"]], "economic")), sort(c("economy", "exchange rate")))
})

test_that("dictionary_validate flags empty groups and overlaps", {
  d <- dictionary_from_dict(list(Nigeria = list(economic = c("risk"), policy = c("tax"), uncertainty = c("risk"))))
  issues <- dictionary_validate(d)
  expect_true("cross_component_overlap" %in% issues$issue)
})

test_that("dictionary_fingerprint is stable under reordering", {
  d1 <- dictionary_from_dict(list(Nigeria = list(economic = c("a", "b"), policy = c("c"), uncertainty = c("d"))))
  d2 <- dictionary_from_dict(list(Nigeria = list(economic = c("b", "a"), policy = c("c"), uncertainty = c("d"))))
  expect_equal(dictionary_fingerprint(d1), dictionary_fingerprint(d2))
})

test_that("dictionary_to_table round-trips with dictionary_from_table", {
  d <- dictionary_from_dict(list(Nigeria = list(economic = c("a", "b"), policy = c("c"), uncertainty = c("d"))))
  table <- dictionary_to_table(d)
  d2 <- dictionary_from_table(table)
  expect_equal(country_dictionary_terms(d2$countries[["Nigeria"]], "economic"), c("a", "b"))
})

test_that("dictionary_read dispatches on type", {
  d <- dictionary_read(list(Nigeria = list(economic = c("a"), policy = c("b"), uncertainty = c("c"))))
  expect_true(inherits(d, "ni_dictionary"))
  expect_error(dictionary_read("no_such_file.json"), "not found")
})

test_that("keywords_template writes a readable file", {
  path <- tempfile(fileext = ".json")
  out <- suppressMessages(keywords_template(path, countries = "Nigeria"))
  expect_true(file.exists(out))
  d <- dictionary_read(out)
  expect_true("Nigeria" %in% names(d$countries))
  unlink(path)
})
