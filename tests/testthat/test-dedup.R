test_that("cape_canonical_url strips www, trailing slashes and tracking query", {
  expect_equal(dedup_cape_canonical_url("https://www.Example.com/News/Story/?utm_source=x"), "example.com/news/story")
  expect_equal(dedup_cape_canonical_url("http://example.com//a//b/"), "example.com/a/b")
  expect_equal(dedup_cape_canonical_url(NA), "")
})

test_that("cape_canonical_url keeps an article-identifying query on a script path", {
  expect_equal(dedup_cape_canonical_url("http://example.com/index.php?p=48834&utm_source=x"), "example.com/index.php?p=48834")
})

test_that("article_key falls back to title+text when there is no link", {
  k1 <- dedup_article_key(NA, "Some Title", "Some text", rules = "cape")
  k2 <- dedup_article_key("", "some title", "some text", rules = "cape")
  expect_equal(k1, k2)
  expect_equal(dedup_article_key(NA, NA, NA, rules = "cape"), "")
})

test_that("dedup_dedupe drops duplicates within a group, keeping the first", {
  articles <- data.frame(
    country = c("Nigeria", "Nigeria", "Nigeria", "Ghana"),
    year_month = c("2024-01", "2024-01", "2024-01", "2024-01"),
    url = c("https://a.com/x", "https://a.com/x", "https://a.com/y", "https://a.com/x"),
    title = c("A", "A dup", "B", "C"),
    text = c("a", "a dup", "b", "c"),
    stringsAsFactors = FALSE
  )
  out <- dedup_dedupe(articles)
  expect_equal(nrow(out), 3)
  expect_equal(out$title, c("A", "B", "C"))
})

test_that("dedup_dedupe never drops articles with no link, title or text (rules=cape)", {
  articles <- data.frame(
    country = c("Nigeria", "Nigeria"), year_month = c("2024-01", "2024-01"),
    url = c(NA, NA), title = c(NA, NA), text = c(NA, NA), stringsAsFactors = FALSE
  )
  out <- dedup_dedupe(articles, rules = "cape")
  expect_equal(nrow(out), 2)
})
