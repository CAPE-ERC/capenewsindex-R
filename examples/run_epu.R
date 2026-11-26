# Example: build a country EPU index with history, and a GDP-weighted
# group index, from a scraped-article archive.
#
# Run with: Rscript examples/run_epu.R
# (edit the paths below to point at your own archive, keywords and GDP file)

library(capenewsindex)

archive <- "C:/data/Scrapped_Top_Articles"
keywords <- "my_keywords.xlsx"
gdp <- "my_gdp.csv"

regions <- list(
  West = c("Nigeria", "Ghana", "Senegal"),
  East = c("Kenya", "Ethiopia")
)

result <- build_index(
  archive = archive,
  keywords = keywords,
  countries = "all",
  start = "2015-01",
  end = "2026-10",
  history = c("2015-01", "2025-12"),
  gdp = gdp,
  groups = regions,
  output = "epu_results",
  files = "all"
)

result_show(result, months = 12)
print(result_plot(result))
